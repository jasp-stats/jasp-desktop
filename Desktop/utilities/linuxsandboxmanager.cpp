//
// Copyright (C) 2013-2026 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as
// published by the Free Software Foundation, either version 3 of the
// License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General Public License
// along with this program.  If not, see <http://www.gnu.org/licenses/>.
//

#ifdef __linux__

#include "linuxsandboxmanager.h"
#include "log.h"
#include "qutils.h"

#include <QDir>
#include <QFileInfo>
#include <QTemporaryDir>

#include <cerrno>
#include <csignal>
#include <cstring>
#include <fcntl.h>
#include <filesystem>
#include <fstream>
#include <linux/audit.h>
#include <linux/seccomp.h>
#include <set>
#include <sys/prctl.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/syscall.h>
#include <tuple>
#include <unistd.h>

#ifndef SECCOMP_RET_KILL_PROCESS
#define SECCOMP_RET_KILL_PROCESS 0x80000000U
#endif

namespace
{

// Syscall numbers identical on x86_64 and aarch64 (asm-generic/unistd.h)
constexpr long     kSysLandlockCreateRuleset = 444;
constexpr long     kSysLandlockAddRule       = 445;
constexpr long     kSysLandlockRestrictSelf  = 446;
constexpr uint32_t kNrIoUringSetup           = 425;

constexpr uint32_t kLandlockCreateRulesetVersion = 1u << 0;
constexpr uint32_t kLandlockRulePathBeneath      = 1u;

// Landlock FS access rights (linux/landlock.h)
constexpr uint64_t LL_FS_EXECUTE     = 1ULL << 0;
constexpr uint64_t LL_FS_WRITE_FILE  = 1ULL << 1;
constexpr uint64_t LL_FS_READ_FILE   = 1ULL << 2;
constexpr uint64_t LL_FS_READ_DIR    = 1ULL << 3;
constexpr uint64_t LL_FS_REMOVE_DIR  = 1ULL << 4;
constexpr uint64_t LL_FS_REMOVE_FILE = 1ULL << 5;
constexpr uint64_t LL_FS_MAKE_CHAR   = 1ULL << 6;
constexpr uint64_t LL_FS_MAKE_DIR    = 1ULL << 7;
constexpr uint64_t LL_FS_MAKE_REG    = 1ULL << 8;
constexpr uint64_t LL_FS_MAKE_SOCK   = 1ULL << 9;
constexpr uint64_t LL_FS_MAKE_FIFO   = 1ULL << 10;
constexpr uint64_t LL_FS_MAKE_BLOCK  = 1ULL << 11;
constexpr uint64_t LL_FS_MAKE_SYM    = 1ULL << 12;
constexpr uint64_t LL_FS_REFER       = 1ULL << 13; // ABI v2 (kernel 5.19)
constexpr uint64_t LL_FS_TRUNCATE    = 1ULL << 14; // ABI v3 (kernel 6.2)
constexpr uint64_t LL_FS_IOCTL_DEV   = 1ULL << 15; // ABI v5 (kernel 6.10)

// Landlock IPC/signal scoping (ABI v6, kernel 6.12)
constexpr uint64_t LL_SCOPE_ABSTRACT_UNIX_SOCKET = 1ULL << 0;
constexpr uint64_t LL_SCOPE_SIGNAL               = 1ULL << 1;

// Regular-file allowed subset (passing dir-only bits on a non-dir fd fails with EINVAL)
constexpr uint64_t kFsFileRightsMask =
	LL_FS_EXECUTE | LL_FS_WRITE_FILE | LL_FS_READ_FILE | LL_FS_TRUNCATE | LL_FS_IOCTL_DEV;

constexpr uint64_t kFsRoDirRights =
	LL_FS_EXECUTE | LL_FS_READ_FILE | LL_FS_READ_DIR;

constexpr uint64_t kFsRwDirRights =
	LL_FS_READ_FILE | LL_FS_READ_DIR | LL_FS_WRITE_FILE |
	LL_FS_REMOVE_DIR | LL_FS_REMOVE_FILE | LL_FS_MAKE_REG |
	LL_FS_MAKE_DIR | LL_FS_MAKE_SYM | LL_FS_MAKE_FIFO |
	LL_FS_MAKE_SOCK | LL_FS_REFER | LL_FS_TRUNCATE;

constexpr uint64_t kFsDevRwFileRights =
	LL_FS_READ_FILE | LL_FS_WRITE_FILE | LL_FS_TRUNCATE | LL_FS_IOCTL_DEV;

constexpr uint64_t kFsDevRoFileRights =
	LL_FS_READ_FILE | LL_FS_IOCTL_DEV;

constexpr uint64_t kFsShmFileRights =
	LL_FS_READ_FILE | LL_FS_WRITE_FILE | LL_FS_TRUNCATE;

struct LandlockRulesetAttr
{
	uint64_t handled_access_fs;
	uint64_t handled_access_net;
	uint64_t scoped;
};

struct __attribute__((packed)) LandlockPathBeneathAttr
{
	uint64_t allowed_access;
	int32_t  parent_fd;
};

// Offsets inside struct seccomp_data
constexpr uint32_t kOffNr     = 0;
constexpr uint32_t kOffArch   = 4;
constexpr uint32_t kOffArg0Lo = 16;

#if defined(__x86_64__)
constexpr uint32_t kAuditArchCurrent = AUDIT_ARCH_X86_64;
#elif defined(__aarch64__)
constexpr uint32_t kAuditArchCurrent = AUDIT_ARCH_AARCH64;
#else
#error "Unsupported Linux architecture for seccomp-BPF audit arch check"
#endif

uint64_t handledFsForAbi(int abi)
{
	uint64_t m =
		LL_FS_EXECUTE | LL_FS_WRITE_FILE | LL_FS_READ_FILE | LL_FS_READ_DIR |
		LL_FS_REMOVE_DIR | LL_FS_REMOVE_FILE | LL_FS_MAKE_CHAR | LL_FS_MAKE_DIR |
		LL_FS_MAKE_REG | LL_FS_MAKE_SOCK | LL_FS_MAKE_FIFO | LL_FS_MAKE_BLOCK |
		LL_FS_MAKE_SYM;
	if (abi >= 2) m |= LL_FS_REFER;
	if (abi >= 3) m |= LL_FS_TRUNCATE;
	if (abi >= 5) m |= LL_FS_IOCTL_DEV;
	return m;
}

size_t rulesetAttrSizeForAbi(int abi)
{
	if (abi >= 6) return 24;
	if (abi >= 4) return 16;
	return 8;
}

bool startsWithPathPrefix(const std::string & path, const char * prefix)
{
	const size_t n = std::strlen(prefix);
	if (path.size() < n)
		return false;
	if (path.compare(0, n, prefix) != 0)
		return false;
	return path.size() == n || path[n] == '/';
}

bool isForbiddenAutoTarget(const std::string & resolved)
{
	if (resolved.empty() || resolved == "/")
		return true;

	static const char * kForbidden[] = {
		"/home", "/root", "/tmp", "/var/tmp",
		"/media", "/mnt", "/run", "/dev", "/proc"
	};
	for (const char * p : kForbidden)
	{
		if (startsWithPathPrefix(resolved, p))
			return true;
	}
	return false;
}

bool isForbiddenFlatpakHostTarget(const std::string & resolved)
{
	if (resolved.empty() || resolved == "/")
		return true;

	static const char * kForbidden[] = {
		"/home", "/root", "/tmp", "/run/user", "/run/media"
	};
	for (const char * p : kForbidden)
	{
		if (startsWithPathPrefix(resolved, p))
			return true;
	}
	return false;
}

std::vector<sock_filter> buildSeccompFilter(bool allowNetwork)
{
	std::vector<sock_filter> f;
	f.reserve(16);

	// 0..2: Verify architecture (blocks 32-bit compat syscall-table bypass)
	f.push_back(BPF_STMT(BPF_LD | BPF_W | BPF_ABS, kOffArch));
	f.push_back(BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, kAuditArchCurrent, 1, 0));
	f.push_back(BPF_STMT(BPF_RET | BPF_K, SECCOMP_RET_KILL_PROCESS));

	// 3..9: Load syscall number and deny ptrace / process_vm_* / io_uring_setup with EPERM
	f.push_back(BPF_STMT(BPF_LD | BPF_W | BPF_ABS, kOffNr));
	f.push_back(BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, static_cast<uint32_t>(SYS_ptrace),            4, 0));
	f.push_back(BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, static_cast<uint32_t>(SYS_process_vm_readv),  3, 0));
	f.push_back(BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, static_cast<uint32_t>(SYS_process_vm_writev), 2, 0));
	f.push_back(BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, kNrIoUringSetup,                              1, 0));
	f.push_back(BPF_STMT(BPF_JMP | BPF_JA, 1));
	f.push_back(BPF_STMT(BPF_RET | BPF_K, SECCOMP_RET_ERRNO | (static_cast<uint32_t>(EPERM) & SECCOMP_RET_DATA)));

	if (!allowNetwork)
	{
		// 10..14: Allow AF_UNIX sockets only; deny all other socket domains with EACCES
		f.push_back(BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, static_cast<uint32_t>(SYS_socket),     1, 0));
		f.push_back(BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, static_cast<uint32_t>(SYS_socketpair), 0, 3));
		f.push_back(BPF_STMT(BPF_LD | BPF_W | BPF_ABS, kOffArg0Lo));
		f.push_back(BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, static_cast<uint32_t>(AF_UNIX), 1, 0));
		f.push_back(BPF_STMT(BPF_RET | BPF_K, SECCOMP_RET_ERRNO | (static_cast<uint32_t>(EACCES) & SECCOMP_RET_DATA)));
	}

	// 15 (or 10): Allow everything else
	f.push_back(BPF_STMT(BPF_RET | BPF_K, SECCOMP_RET_ALLOW));
	return f;
}

// Strictly async-signal-safe! Runs inside child between fork() and execve().
// No heap allocation, no mutexes, no Qt APIs, no Log::log().
void applyInChild(const PreparedLinuxSandbox & prepared, pid_t parentPid) noexcept
{
	// 1. Prevent orphaned engines if Desktop crashes / is SIGKILL'd
	if (::prctl(PR_SET_PDEATHSIG, SIGKILL, 0, 0, 0) == 0 && ::getppid() != parentPid)
		::_exit(1);

	// 2. Mandatory NO_NEW_PRIVS (required by both Landlock and unprivileged seccomp)
	if (::prctl(PR_SET_NO_NEW_PRIVS, 1, 0, 0, 0) != 0)
		::_exit(126);

	// 3. Landlock LSM confinement
	if (prepared.abi > 0)
	{
		LandlockRulesetAttr attr{};
		attr.handled_access_fs  = prepared.handledFs;
		attr.handled_access_net = 0; // Networking handled by seccomp-BPF
		attr.scoped             = prepared.scoped;

		const long rulesetFdLong = ::syscall(
			kSysLandlockCreateRuleset,
			&attr,
			rulesetAttrSizeForAbi(prepared.abi),
			static_cast<uint32_t>(0));
		if (rulesetFdLong < 0)
			::_exit(126);

		const int rulesetFd = static_cast<int>(rulesetFdLong);

		for (const LinuxLandlockRule & rule : prepared.rules)
		{
			const int flags = O_PATH | O_CLOEXEC | (rule.isDir ? O_DIRECTORY : 0);
			const int fd = ::open(rule.path.c_str(), flags);
			if (fd < 0)
				continue;

			LandlockPathBeneathAttr pathAttr{};
			pathAttr.allowed_access = rule.access;
			pathAttr.parent_fd      = static_cast<int32_t>(fd);

			const long rc = ::syscall(
				kSysLandlockAddRule,
				rulesetFd,
				kLandlockRulePathBeneath,
				&pathAttr,
				static_cast<uint32_t>(0));
			::close(fd);
			if (rc != 0)
			{
				::close(rulesetFd);
				::_exit(126);
			}
		}

		// Post-fork /proc/self rule: resolves to /proc/<child_pid> so Dirs::exeDir() works
		// while keeping /proc/<desktop_pid>/environ strictly denied.
		const int procSelfFd = ::open("/proc/self", O_PATH | O_CLOEXEC | O_DIRECTORY);
		if (procSelfFd >= 0)
		{
			LandlockPathBeneathAttr procAttr{};
			procAttr.allowed_access = kFsRoDirRights & prepared.handledFs;
			procAttr.parent_fd      = static_cast<int32_t>(procSelfFd);
			const long rc = ::syscall(
				kSysLandlockAddRule,
				rulesetFd,
				kLandlockRulePathBeneath,
				&procAttr,
				static_cast<uint32_t>(0));
			::close(procSelfFd);
			if (rc != 0)
			{
				::close(rulesetFd);
				::_exit(126);
			}
		}

		const long restrictRc = ::syscall(kSysLandlockRestrictSelf, rulesetFd, static_cast<uint32_t>(0));
		::close(rulesetFd);
		if (restrictRc != 0)
			::_exit(126);
	}

	// 4. Seccomp-BPF filter (installed LAST so Landlock syscalls above are unaffected)
	if (!prepared.seccomp.empty())
	{
		sock_fprog prog{};
		prog.len    = static_cast<unsigned short>(prepared.seccomp.size());
		prog.filter = const_cast<sock_filter *>(prepared.seccomp.data());
		if (::prctl(PR_SET_SECCOMP, SECCOMP_MODE_FILTER, &prog) != 0)
			::_exit(126);
	}
}

void nudgeOomScoreAdj(qint64 pid)
{
	if (pid <= 0)
		return;
	std::ofstream ofs("/proc/" + std::to_string(pid) + "/oom_score_adj");
	if (ofs.is_open())
		ofs << "500\n";
}

} // namespace

int LinuxSandboxManager::landlockAbiVersion()
{
	const long ret = ::syscall(kSysLandlockCreateRuleset, nullptr, static_cast<size_t>(0), kLandlockCreateRulesetVersion);
	return ret > 0 ? static_cast<int>(ret) : 0;
}

std::shared_ptr<PreparedLinuxSandbox> LinuxSandboxManager::prepareSandbox(const SandboxPolicy & policy, int abiOverride)
{
	auto prepared = std::make_shared<PreparedLinuxSandbox>();
	prepared->abi       = (abiOverride >= 0) ? abiOverride : landlockAbiVersion();
	prepared->handledFs = (prepared->abi > 0) ? handledFsForAbi(prepared->abi) : 0;
	prepared->scoped    = (prepared->abi >= 6) ? (LL_SCOPE_ABSTRACT_UNIX_SOCKET | LL_SCOPE_SIGNAL) : 0;
	prepared->seccomp   = buildSeccompFilter(policy.allowNetwork);

	if (prepared->abi <= 0)
		return prepared;

	std::set<std::tuple<std::string, uint64_t, bool>> seen;

	auto pushRule = [&](const std::string & rawPath, uint64_t access, bool autoDiscovered, bool flatpakHostCheck = false)
	{
		if (rawPath.empty())
			return;

		std::error_code ec;
		std::filesystem::path canon = std::filesystem::canonical(rawPath, ec);
		const std::string resolved = ec ? rawPath : canon.string();

		// Hard safety invariant: NEVER emit a rule for "/"
		if (resolved.empty() || resolved == "/")
			return;

		if (autoDiscovered && isForbiddenAutoTarget(resolved))
			return;

		if (flatpakHostCheck && isForbiddenFlatpakHostTarget(resolved))
			return;

		struct stat st{};
		if (::stat(resolved.c_str(), &st) != 0)
			return;

		const bool isDir = S_ISDIR(st.st_mode);
		const uint64_t masked = isDir
			? (access & prepared->handledFs)
			: (access & prepared->handledFs & kFsFileRightsMask);
		if (masked == 0)
			return;

		const auto key = std::make_tuple(resolved, masked, isDir);
		if (seen.insert(key).second)
			prepared->rules.push_back({ resolved, masked, isDir });
	};

	// 1. Root auto-RO+Exec ("Option C: auto-root-minus-user-dirs")
	{
		static const std::set<std::string> kSkipRoot = {
			"home", "root", "tmp", "media", "mnt", "var", "run", "dev", "proc"
		};
		std::error_code ec;
		for (const auto & entry : std::filesystem::directory_iterator("/", ec))
		{
			const std::string name = entry.path().filename().string();
			if (kSkipRoot.count(name) > 0)
				continue;
			pushRule(entry.path().string(), kFsRoDirRights, /*autoDiscovered=*/true);
		}
	}

	// 2. /var auto-RO+Exec (skip tmp, run, lock so we never follow /var/run -> ../run)
	{
		static const std::set<std::string> kSkipVar = { "tmp", "run", "lock" };
		std::error_code ec;
		for (const auto & entry : std::filesystem::directory_iterator("/var", ec))
		{
			const std::string name = entry.path().filename().string();
			if (kSkipVar.count(name) > 0)
				continue;
			pushRule(entry.path().string(), kFsRoDirRights, /*autoDiscovered=*/true);
		}
	}

	// 3. Safe /proc global files (RO; /proc/self is added post-fork in child)
	static const char * kSafeProc[] = {
		"/proc/cpuinfo", "/proc/meminfo", "/proc/stat", "/proc/loadavg",
		"/proc/uptime", "/proc/version", "/proc/filesystems", "/proc/sys"
	};
	for (const char * p : kSafeProc)
		pushRule(p, kFsRoDirRights, /*autoDiscovered=*/false);

	// 4. Flatpak host fonts (/run/host/... subpaths ONLY — never /run/host itself)
	static const char * kFlatpakFonts[] = {
		"/run/host/fonts", "/run/host/local-fonts", "/run/host/user-fonts",
		"/run/host/font-dirs.xml", "/run/host/etc/fonts"
	};
	for (const char * p : kFlatpakFonts)
		pushRule(p, kFsRoDirRights, /*autoDiscovered=*/false, /*flatpakHostCheck=*/true);

	// 5. Minimal /dev devices
	pushRule("/dev/null",    kFsDevRwFileRights, /*autoDiscovered=*/false);
	pushRule("/dev/zero",    kFsDevRoFileRights, /*autoDiscovered=*/false);
	pushRule("/dev/urandom", kFsDevRoFileRights, /*autoDiscovered=*/false);
	pushRule("/dev/random",  kFsDevRoFileRights, /*autoDiscovered=*/false);

	// 6. Explicit RO+Exec paths (allowed even under /home or /tmp on developer machines)
	if (!policy.rHome.isEmpty())
		pushRule(policy.rHome.toStdString(), kFsRoDirRights, /*autoDiscovered=*/false);
	for (const QString & p : policy.roPaths)
		pushRule(p.toStdString(), kFsRoDirRights, /*autoDiscovered=*/false);
	for (const QString & p : policy.execPaths)
		pushRule(p.toStdString(), kFsRoDirRights, /*autoDiscovered=*/false);

	// 7. Strict RW directories
	for (const QString & p : policy.rwPaths)
		pushRule(p.toStdString(), kFsRwDirRights, /*autoDiscovered=*/false);
	if (!policy.runnerTmp.isEmpty())
		pushRule(policy.runnerTmp.toStdString(), kFsRwDirRights, /*autoDiscovered=*/false);
	if (!policy.runnerHome.isEmpty())
		pushRule(policy.runnerHome.toStdString(), kFsRwDirRights, /*autoDiscovered=*/false);

	// 8. Exact file-level RW+Truncate rules (Boost Interprocess /dev/shm IPC segments)
	for (const QString & f : policy.rwFiles)
		pushRule(f.toStdString(), kFsShmFileRights, /*autoDiscovered=*/false);

	return prepared;
}

bool LinuxSandboxManager::launchSandboxedEngine(QProcess * engineProcess,
												const QString & engineExe,
												const QStringList & args,
												const SandboxPolicy & policy)
{
	if (!engineProcess)
		return false;

	std::shared_ptr<PreparedLinuxSandbox> prepared = prepareSandbox(policy);
	const pid_t parentPid = ::getpid();

	engineProcess->setChildProcessModifier([prepared, parentPid]() noexcept
	{
		applyInChild(*prepared, parentPid);
	});

	engineProcess->start(engineExe, args);

	if (engineProcess->state() == QProcess::NotRunning && !engineProcess->waitForStarted(5000))
	{
		Log::log() << "LinuxSandboxManager: failed to start '" << fq(engineExe)
				   << "': " << fq(engineProcess->errorString()) << std::endl;
		return false;
	}

	nudgeOomScoreAdj(engineProcess->processId());

	Log::log() << "JASPEngine Linux containment set! (Landlock ABI=" << prepared->abi
			   << ", rules=" << prepared->rules.size()
			   << ", seccomp=" << (policy.allowNetwork ? "syscalls" : "net_deny+syscalls") << ")"
			   << std::endl;

	return true;
}

SandboxStatus LinuxSandboxManager::probe()
{
	const int abi = landlockAbiVersion();

	QString trueExe = QStringLiteral("/usr/bin/true");
	if (!QFileInfo::exists(trueExe))
		trueExe = QStringLiteral("/bin/true");

	QTemporaryDir tmpDir;
	if (!tmpDir.isValid())
	{
		return {
			SandboxState::Degraded,
			QStringLiteral("linux_landlock_seccomp"),
			{},
			QStringLiteral("Failed to create temporary probe directory")
		};
	}

	SandboxPolicy policy;
	policy.allowNetwork = false;
	policy.runnerTmp    = tmpDir.path();
	policy.runnerHome   = tmpDir.path();
	policy.cwd          = tmpDir.path();
	policy.rwPaths      = { tmpDir.path() };

	std::shared_ptr<PreparedLinuxSandbox> prepared = prepareSandbox(policy, abi);
	const pid_t parentPid = ::getpid();

	QProcess probeProc;
	probeProc.setWorkingDirectory(tmpDir.path());
	probeProc.setChildProcessModifier([prepared, parentPid]() noexcept
	{
		applyInChild(*prepared, parentPid);
	});
	probeProc.start(trueExe, {});

	if (!probeProc.waitForFinished(5000))
	{
		probeProc.kill();
		probeProc.waitForFinished(1000);
		return {
			SandboxState::Degraded,
			QStringLiteral("linux_landlock_seccomp"),
			{},
			QStringLiteral("Linux sandbox probe timed out: %1").arg(probeProc.errorString())
		};
	}

	const bool ok = (probeProc.exitStatus() == QProcess::NormalExit && probeProc.exitCode() == 0);
	if (!ok)
	{
		return {
			SandboxState::Degraded,
			QStringLiteral("linux_landlock_seccomp"),
			{},
			QStringLiteral("Linux sandbox probe failed (exitStatus=%1, exitCode=%2, error=%3)")
				.arg(probeProc.exitStatus() == QProcess::NormalExit ? QStringLiteral("normal") : QStringLiteral("crash"))
				.arg(probeProc.exitCode())
				.arg(probeProc.errorString())
		};
	}

	if (abi >= 6)
	{
		return {
			SandboxState::Active,
			QStringLiteral("linux_landlock_seccomp"),
			{ QStringLiteral("fs_allowlist"), QStringLiteral("net_deny"), QStringLiteral("ipc_scope"), QStringLiteral("signal_scope") },
			QString()
		};
	}

	if (abi >= 1)
	{
		return {
			SandboxState::Active,
			QStringLiteral("linux_landlock_seccomp"),
			{ QStringLiteral("fs_allowlist"), QStringLiteral("net_deny") },
			QString()
		};
	}

	return {
		SandboxState::Degraded,
		QStringLiteral("linux_landlock_seccomp"),
		{ QStringLiteral("net_deny") },
		QStringLiteral("Linux Landlock unavailable (kernel < 5.13 or LSM disabled); seccomp net_deny active")
	};
}

#endif // __linux__
