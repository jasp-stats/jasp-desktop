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

#include "enginesandbox.h"
#include "processhelper.h"
#include "gui/preferencesmodel.h"
#include "utilities/appdirs.h"
#include "utilities/messageforwarder.h"
#include "dirs.h"
#include "log.h"
#include "processinfo.h"
#include "qutils.h"

#ifdef __linux__
#include "linuxsandboxmanager.h"
#elif defined(_WIN32)
#include "wincontainermanager.h"
#include <windows.h>
#elif defined(__APPLE__)
#include "macsandboxmanager.h"
#endif

#ifndef _WIN32
#include <cerrno>
#include <csignal>
#include <sys/stat.h>
#endif

#include <QApplication>
#include <QCoreApplication>
#include <QCryptographicHash>
#include <QDir>
#include <QFileInfo>
#include <QLibraryInfo>
#include <QMutex>
#include <QMutexLocker>
#include <QObject>
#include <QRegularExpression>
#include <QSet>

#include <atomic>
#include <cstdint>
#include <cstdlib>
#include <filesystem>
#include <map>

namespace
{

QMutex g_stateMutex;
bool g_probed = false;
bool g_degradedWarned = false;
bool g_sessionDisabledAfterDegraded = false;
SandboxStatus g_cachedStatus;

QMutex g_scratchMutex;
std::map<QProcess *, QString> g_processScratchDirs;
std::atomic<uint64_t> g_scratchSeq{0};

bool keepRunnerTmp()
{
	return qEnvironmentVariable("JASP_KEEP_RUNNER_TMP") == QStringLiteral("1");
}

bool isProcessAlive(qint64 pid)
{
	if (pid <= 0)
		return false;
#ifdef _WIN32
	HANDLE h = ::OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, FALSE, static_cast<DWORD>(pid));
	if (!h)
		return ::GetLastError() == ERROR_ACCESS_DENIED;
	DWORD exitCode = 0;
	const bool alive = (::GetExitCodeProcess(h, &exitCode) && exitCode == STILL_ACTIVE);
	::CloseHandle(h);
	return alive;
#else
	if (::kill(static_cast<pid_t>(pid), 0) == 0)
		return true;
	return errno == EPERM;
#endif
}

void appendUniqueNonEmpty(QStringList & list, const QString & path)
{
	if (path.isEmpty())
		return;
	const QString clean = QDir::cleanPath(path);
	if (!clean.isEmpty() && !list.contains(clean))
		list.append(clean);
}

bool isHeadlessOrTestProcess()
{
	if (!qobject_cast<QApplication *>(QCoreApplication::instance()))
		return true;
	const QString appName = QCoreApplication::applicationName();
	return appName.startsWith(QStringLiteral("JASPTest")) || appName == QStringLiteral("JASPQuickTest");
}

void pushStatusToPreferences(const SandboxStatus & status)
{
	if (auto * prefs = PreferencesModel::prefs())
		prefs->setSandboxStatus(status.stateString(), status.backend, status.reason);
}

void warnDegradedOnce(const SandboxStatus & status, SandboxMode mode)
{
	{
		QMutexLocker lock(&g_stateMutex);
		if (g_degradedWarned)
			return;
		g_degradedWarned = true;
	}

	Log::log() << "WARNING: Engine sandbox is degraded (" << fq(status.backend) << "): " << fq(status.reason) << std::endl;

	if (isHeadlessOrTestProcess())
		return;

	// If no confinement at all is enforced and mode is Required, offer explicit Continue / Exit.
	if (mode == SandboxMode::Required && status.enforced.isEmpty())
	{
		const QString msg = QObject::tr(
			"Failed to activate the Security Sandbox (%1).\n\n%2\n\n"
			"Do you wish to continue without sandboxing?")
			.arg(status.backend, status.reason);

		const bool cont = MessageForwarder::showYesNo(
			QObject::tr("Security Sandbox Failure"),
			msg,
			QObject::tr("Continue"),
			QObject::tr("Exit"));

		if (cont)
		{
			Log::log() << "User chose to continue without engine sandbox for this session." << std::endl;
			QMutexLocker lock(&g_stateMutex);
			g_sessionDisabledAfterDegraded = true;
			g_cachedStatus = {
				SandboxState::Disabled,
				QStringLiteral("none"),
				{},
				QObject::tr("Disabled for this session after sandbox failure: %1").arg(status.reason)
			};
			pushStatusToPreferences(g_cachedStatus);
		}
		else
		{
			Log::log() << "Sandbox failure: user selected exit." << std::endl;
			std::exit(13);
		}
	}
	else
	{
		// Partial confinement (e.g. Linux kernel < 5.13 where seccomp net_deny still works) or BestEffort mode.
		MessageForwarder::showWarning(
			QObject::tr("Engine sandbox degraded"),
			QObject::tr("JASP engine sandboxing is running in degraded mode (%1): %2")
				.arg(status.backend, status.reason));
	}
}

} // namespace

QString SandboxStatus::stateString() const
{
	switch (state)
	{
	case SandboxState::Active:   return QStringLiteral("active");
	case SandboxState::Degraded: return QStringLiteral("degraded");
	case SandboxState::Disabled: return QStringLiteral("disabled");
	}
	return QStringLiteral("disabled");
}

QString SandboxStatus::summaryString() const
{
	switch (state)
	{
	case SandboxState::Active:
		return QObject::tr("Sandbox status: Active (%1)").arg(backend);
	case SandboxState::Degraded:
		return reason.isEmpty()
			? QObject::tr("Sandbox status: Degraded (%1)").arg(backend)
			: QObject::tr("Sandbox status: Degraded (%1) — %2").arg(backend, reason);
	case SandboxState::Disabled:
		return QObject::tr("Sandbox status: Disabled");
	}
	return QObject::tr("Sandbox status: Disabled");
}

SandboxMode EngineSandbox::effectiveMode()
{
	{
		QMutexLocker lock(&g_stateMutex);
		if (g_sessionDisabledAfterDegraded)
			return SandboxMode::Disabled;
	}

	const QString envOverride = qEnvironmentVariable("JASP_ENGINE_SANDBOX").trimmed().toLower();
	if (!envOverride.isEmpty())
	{
		if (envOverride == QStringLiteral("off") || envOverride == QStringLiteral("0") || envOverride == QStringLiteral("false") || envOverride == QStringLiteral("disabled"))
			return SandboxMode::Disabled;
		if (envOverride == QStringLiteral("auto") || envOverride == QStringLiteral("best-effort") || envOverride == QStringLiteral("besteffort"))
			return SandboxMode::BestEffort;
		if (envOverride == QStringLiteral("required") || envOverride == QStringLiteral("on") || envOverride == QStringLiteral("1") || envOverride == QStringLiteral("true"))
			return SandboxMode::Required;
	}

	if (auto * prefs = PreferencesModel::prefs())
		return prefs->engineSandbox() ? SandboxMode::Required : SandboxMode::Disabled;

	return SandboxMode::Required;
}

SandboxStatus EngineSandbox::probeOnce()
{
	{
		QMutexLocker lock(&g_stateMutex);
		if (g_probed)
			return g_cachedStatus;
	}

	cleanupOrphanedScratch();

	const SandboxMode mode = effectiveMode();
	SandboxStatus status;

	if (mode == SandboxMode::Disabled)
	{
		status = {
			SandboxState::Disabled,
			QStringLiteral("none"),
			{},
			QStringLiteral("disabled in preferences or environment")
		};
	}
	else
	{
#ifdef __linux__
		status = LinuxSandboxManager::probe();
#elif defined(_WIN32)
		status = WinContainerManager::probe();
#elif defined(__APPLE__)
		status = MacSandboxManager::probe();
#else
		status = {
			SandboxState::Degraded,
			QStringLiteral("none"),
			{},
			QStringLiteral("no engine sandbox backend on this platform")
		};
#endif
	}

	{
		QMutexLocker lock(&g_stateMutex);
		g_cachedStatus = status;
		g_probed = true;
	}

	Log::log() << "Engine sandbox: state=" << fq(status.stateString())
			   << " backend=" << fq(status.backend)
			   << " enforced=[" << fq(status.enforced.join(QStringLiteral(", "))) << "]"
			   << (status.reason.isEmpty() ? "" : (" (" + fq(status.reason) + ")"))
			   << std::endl;

	pushStatusToPreferences(status);

	if (status.state == SandboxState::Degraded)
		warnDegradedOnce(status, mode);

	QMutexLocker lock(&g_stateMutex);
	return g_cachedStatus;
}

SandboxStatus EngineSandbox::currentStatus()
{
	{
		QMutexLocker lock(&g_stateMutex);
		if (g_probed)
			return g_cachedStatus;
	}
	return probeOnce();
}

void EngineSandbox::resetStateForTests()
{
	QMutexLocker lock(&g_stateMutex);
	g_probed = false;
	g_degradedWarned = false;
	g_sessionDisabledAfterDegraded = false;
	g_cachedStatus = {};
}

EngineScratch EngineSandbox::allocEngineScratch(int channel)
{
	const uint64_t seq = ++g_scratchSeq;
	const QString base = QDir(tq(Dirs::tempDir())).absoluteFilePath(QStringLiteral("engine_rtmp"));
	const QString tag = QStringLiteral("e-%1-%2-%3")
							.arg(ProcessInfo::currentPID())
							.arg(channel)
							.arg(seq);

	EngineScratch scratch;
	scratch.rootDir = QDir(base).absoluteFilePath(tag);
	scratch.tmpDir  = QDir(scratch.rootDir).absoluteFilePath(QStringLiteral("tmp"));
	scratch.homeDir = QDir(scratch.rootDir).absoluteFilePath(QStringLiteral("home"));

	QDir().mkpath(scratch.tmpDir);
	QDir().mkpath(scratch.homeDir);

#ifndef _WIN32
	::chmod(scratch.rootDir.toLocal8Bit().constData(), 0700);
	::chmod(scratch.tmpDir.toLocal8Bit().constData(),  0700);
	::chmod(scratch.homeDir.toLocal8Bit().constData(), 0700);
#endif

	return scratch;
}

void EngineSandbox::trackScratchForProcess(QProcess * proc, const QString & scratchRoot)
{
	if (!proc || scratchRoot.isEmpty())
		return;

	{
		QMutexLocker lock(&g_scratchMutex);
		g_processScratchDirs[proc] = scratchRoot;
	}

	QObject::connect(proc, QOverload<int, QProcess::ExitStatus>::of(&QProcess::finished), proc, [proc](int, QProcess::ExitStatus)
	{
		EngineSandbox::releaseScratchForProcess(proc);
	});

	QObject::connect(proc, &QObject::destroyed, [proc]()
	{
		EngineSandbox::releaseScratchForProcess(proc);
	});
}

void EngineSandbox::releaseScratchForProcess(QProcess * proc)
{
	if (!proc)
		return;

	QString rootDir;
	{
		QMutexLocker lock(&g_scratchMutex);
		auto it = g_processScratchDirs.find(proc);
		if (it == g_processScratchDirs.end())
			return;
		rootDir = it->second;
		g_processScratchDirs.erase(it);
	}

	if (rootDir.isEmpty() || keepRunnerTmp())
		return;

	QDir dir(rootDir);
	if (dir.exists())
		dir.removeRecursively();
}

void EngineSandbox::cleanupOrphanedScratch()
{
	if (keepRunnerTmp())
		return;

	const QDir base(QDir(tq(Dirs::tempDir())).absoluteFilePath(QStringLiteral("engine_rtmp")));
	if (!base.exists())
		return;

	static const QRegularExpression re(QStringLiteral("^e-(\\d+)-"));
	const QStringList entries = base.entryList(QDir::Dirs | QDir::NoDotAndDotDot);
	for (const QString & entry : entries)
	{
		const QRegularExpressionMatch m = re.match(entry);
		if (!m.hasMatch())
			continue;

		bool ok = false;
		const qint64 pid = m.captured(1).toLongLong(&ok);
		if (!ok || pid == ProcessInfo::currentPID())
			continue;

		if (!isProcessAlive(pid))
		{
			QDir stale(base.absoluteFilePath(entry));
			stale.removeRecursively();
		}
	}
}

SandboxPolicy EngineSandbox::buildPolicyForEngine(int channel, const QString & engineExe, const EngineScratch & scratch)
{
	SandboxPolicy policy;
	policy.rHome        = QDir(AppDirs::rHome()).absolutePath();
	policy.allowNetwork = false;
	policy.runnerTmp    = scratch.tmpDir;
	policy.runnerHome   = scratch.homeDir;
	policy.cwd          = scratch.tmpDir;

	// ---- RW directories ----
	appendUniqueNonEmpty(policy.rwPaths, tq(Dirs::tempDir()));
	appendUniqueNonEmpty(policy.rwPaths, scratch.tmpDir);
	appendUniqueNonEmpty(policy.rwPaths, scratch.homeDir);
	appendUniqueNonEmpty(policy.rwPaths, AppDirs::logDir());
	appendUniqueNonEmpty(policy.rwPaths, AppDirs::sandboxedDocuments());
#ifdef _WIN32
	appendUniqueNonEmpty(policy.rwPaths, AppDirs::RtmpDir());
#endif
	if (!Dirs::reportingDir().empty())
		appendUniqueNonEmpty(policy.rwPaths, tq(Dirs::reportingDir()));

	// ---- Linux Boost Interprocess /dev/shm IPC segments (file-level RW + Truncate) ----
#ifdef __linux__
	const QString ipcPrefix = QStringLiteral("/dev/shm/JASP-IPC-%1").arg(ProcessInfo::currentPID());
	policy.rwFiles.append(QStringLiteral("%1_%2").arg(ipcPrefix).arg(channel));
	policy.rwFiles.append(ipcPrefix + QStringLiteral("_MasterToSlave"));
	policy.rwFiles.append(ipcPrefix + QStringLiteral("_SlaveToMaster"));
#else
	Q_UNUSED(channel);
#endif

	// ---- RO + Exec directories ----
	const QDir programDir = AppDirs::programDir();
	appendUniqueNonEmpty(policy.roPaths, programDir.absolutePath());
#ifdef __APPLE__
	// Inside JASP.app/Contents/MacOS, grant JASP.app/Contents so Frameworks, Resources, Modules, PlugIns are readable.
	if (programDir.dirName() == QStringLiteral("MacOS"))
	{
		QDir contentsDir = programDir;
		if (contentsDir.cdUp())
			appendUniqueNonEmpty(policy.roPaths, contentsDir.absolutePath());
	}
	const QString devPatch = AppDirs::devModulePatchDir();
	if (!devPatch.isEmpty() && QFileInfo::exists(devPatch))
		appendUniqueNonEmpty(policy.roPaths, devPatch);
#endif

	if (!Dirs::resourcesDir().empty())
		appendUniqueNonEmpty(policy.roPaths, tq(Dirs::resourcesDir()));

	appendUniqueNonEmpty(policy.roPaths, policy.rHome);
	appendUniqueNonEmpty(policy.roPaths, AppDirs::bundledModulesDir());
	appendUniqueNonEmpty(policy.roPaths, AppDirs::userModulesDir());
	appendUniqueNonEmpty(policy.roPaths, AppDirs::userRLibrary());

	// Local build-tree R library & bundled tools (e.g., build/R/library, build/Modules)
	const QString localRLib = programDir.absoluteFilePath(QStringLiteral("R/library"));
	if (QFileInfo::exists(localRLib))
		appendUniqueNonEmpty(policy.roPaths, localRLib);
#ifdef LINUX_LOCAL_BUILD
	const QString parentRLib = programDir.absoluteFilePath(QStringLiteral("../R/library"));
	if (QFileInfo::exists(parentRLib))
		appendUniqueNonEmpty(policy.roPaths, parentRLib);
#endif

	// Qt runtime libraries & plugins (covers local/dev kits under $HOME or C:\Qt)
	appendUniqueNonEmpty(policy.roPaths, QLibraryInfo::path(QLibraryInfo::LibrariesPath));
	appendUniqueNonEmpty(policy.roPaths, QLibraryInfo::path(QLibraryInfo::PluginsPath));
	const QString qtDirEnv = qEnvironmentVariable("QTDIR");
	if (!qtDirEnv.isEmpty())
	{
		appendUniqueNonEmpty(policy.roPaths, qtDirEnv);
		appendUniqueNonEmpty(policy.roPaths, QDir(qtDirEnv).absoluteFilePath(QStringLiteral("bin")));
		appendUniqueNonEmpty(policy.roPaths, QDir(qtDirEnv).absoluteFilePath(QStringLiteral("lib")));
	}

	if (auto * prefs = PreferencesModel::prefs())
	{
		if (!prefs->directLibpathFolder().isEmpty())
			appendUniqueNonEmpty(policy.roPaths, prefs->directLibpathFolder());
	}

#ifdef JASP_DEBUG
	const QString jaspRLib = qEnvironmentVariable("JASP_R_Library");
	if (!jaspRLib.isEmpty())
		appendUniqueNonEmpty(policy.roPaths, jaspRLib);
#endif

	const QString extraRo = qEnvironmentVariable("JASP_SANDBOX_EXTRA_RO");
	if (!extraRo.isEmpty())
	{
		for (const QString & entry : extraRo.split(QDir::listSeparator(), Qt::SkipEmptyParts))
			appendUniqueNonEmpty(policy.roPaths, entry.trimmed());
	}

	// Ensure engineExe's parent directory is executable
	if (!engineExe.isEmpty())
		appendUniqueNonEmpty(policy.execPaths, QFileInfo(engineExe).absolutePath());

	policy.cleanEnv = ProcessHelper::getProcessEnvironmentForJaspEngine(false, scratch.tmpDir, scratch.homeDir);

	return policy;
}

bool EngineSandbox::launchSandboxedEngine(QProcess * engineProcess,
										  int channel,
										  const QString & engineExe,
										  const QStringList & args,
										  bool privileged,
										  EngineScratch * outScratch)
{
	if (!engineProcess || privileged)
		return false;

	const SandboxStatus status = probeOnce();
	if (status.state == SandboxState::Disabled)
		return false;

	// If degraded with zero enforced protections, fall back to unsandboxed launch
	// (user already confirmed Continue, or BestEffort mode was explicitly requested).
	if (status.state == SandboxState::Degraded && status.enforced.isEmpty())
		return false;

	const EngineScratch scratch = allocEngineScratch(channel);
	if (outScratch)
		*outScratch = scratch;

	SandboxPolicy policy = buildPolicyForEngine(channel, engineExe, scratch);

	engineProcess->setProcessEnvironment(policy.cleanEnv);
	engineProcess->setWorkingDirectory(policy.cwd);

	bool launched = false;
#ifdef __linux__
	launched = LinuxSandboxManager::launchSandboxedEngine(engineProcess, engineExe, args, policy);
#elif defined(_WIN32)
	launched = WinContainerManager::launchSandboxedEngine(engineProcess, engineExe, args, policy);
#elif defined(__APPLE__)
	launched = MacSandboxManager::launchSandboxedEngine(engineProcess, engineExe, args, policy);
#else
	Q_UNUSED(args);
#endif

	if (launched)
	{
		trackScratchForProcess(engineProcess, scratch.rootDir);
	}
	else if (!keepRunnerTmp())
	{
		QDir(scratch.rootDir).removeRecursively();
	}

	return launched;
}

QString EngineSandbox::canonicalOrAbsolutePath(const QString & path)
{
	if (path.isEmpty())
		return {};

	std::error_code ec;
	const std::filesystem::path fsPath = std::filesystem::path(path.toStdString());
	const std::filesystem::path canon = std::filesystem::canonical(fsPath, ec);
	if (!ec)
		return QString::fromStdString(canon.string());

	return QDir::cleanPath(QFileInfo(path).absoluteFilePath());
}

QString EngineSandbox::deriveAppContainerSidString(const QString & containerName)
{
	const QString lower = containerName.toLower();
	const QChar * chars = lower.constData();
	const int len = lower.size();

	QByteArray utf16le;
	utf16le.reserve(len * 2);
	for (int i = 0; i < len; ++i)
	{
		const uint16_t codeUnit = chars[i].unicode();
		utf16le.append(static_cast<char>(codeUnit & 0xFFu));
		utf16le.append(static_cast<char>((codeUnit >> 8) & 0xFFu));
	}

	const QByteArray digest = QCryptographicHash::hash(utf16le, QCryptographicHash::Sha256);
	const auto * h = reinterpret_cast<const unsigned char *>(digest.constData());

	QString sid = QStringLiteral("S-1-15-2");
	for (int i = 0; i < 7; ++i)
	{
		const uint32_t sub =
			static_cast<uint32_t>(h[4 * i]) |
			(static_cast<uint32_t>(h[4 * i + 1]) << 8) |
			(static_cast<uint32_t>(h[4 * i + 2]) << 16) |
			(static_cast<uint32_t>(h[4 * i + 3]) << 24);
		sid += QLatin1Char('-') + QString::number(sub);
	}
	return sid;
}

QString EngineSandbox::escapeSbplString(const QString & raw)
{
	QString out;
	out.reserve(raw.size() + 8);
	for (const QChar c : raw)
	{
		if (c == QLatin1Char('\\'))
			out += QStringLiteral("\\\\");
		else if (c == QLatin1Char('"'))
			out += QStringLiteral("\\\"");
		else if (c == QLatin1Char('\n') || c == QLatin1Char('\r'))
			continue;
		else
			out += c;
	}
	return out;
}

QString EngineSandbox::renderMacSeatbeltProfile(const SandboxPolicy & policy,
												const QString & engineExe,
												const QStringList & extraExecLiterals)
{
	auto collectUniqueCanonical = [](const QStringList & rawPaths) -> QStringList
	{
		QStringList result;
		QSet<QString> seen;
		for (const QString & p : rawPaths)
		{
			if (p.isEmpty())
				continue;
			const QString c = canonicalOrAbsolutePath(p);
			if (!c.isEmpty() && !seen.contains(c))
			{
				seen.insert(c);
				result.append(c);
			}
		}
		return result;
	};

	const QString engineCanon = canonicalOrAbsolutePath(engineExe);
	const QString rHomeCanon  = canonicalOrAbsolutePath(policy.rHome);

	QStringList execSubpathsRaw = policy.execPaths;
	execSubpathsRaw.append(policy.roPaths);
	const QStringList execSubpaths = collectUniqueCanonical(execSubpathsRaw);

	QStringList roSubpathsRaw = policy.roPaths;
	if (!rHomeCanon.isEmpty())
		roSubpathsRaw.prepend(rHomeCanon);
	const QStringList roSubpaths = collectUniqueCanonical(roSubpathsRaw);

	QStringList rwSubpathsRaw = policy.rwPaths;
	if (!policy.runnerTmp.isEmpty())
		rwSubpathsRaw.append(policy.runnerTmp);
	if (!policy.runnerHome.isEmpty())
		rwSubpathsRaw.append(policy.runnerHome);
	const QStringList rwSubpaths = collectUniqueCanonical(rwSubpathsRaw);

	QString sb;
	sb.reserve(4096);

	sb += QStringLiteral("(version 1)\n");
	sb += QStringLiteral("(deny default)\n\n");

	sb += QStringLiteral(";; Process lifecycle & self-only signaling\n");
	sb += QStringLiteral("(allow process-fork)\n");
	sb += QStringLiteral("(allow signal (target same-sandbox))\n\n");

	sb += QStringLiteral(";; Strict process-exec allowlist\n");
	sb += QStringLiteral("(allow process-exec\n");
	sb += QStringLiteral("  (literal \"/bin/sh\")\n");
	sb += QStringLiteral("  (literal \"/bin/bash\")\n");
	sb += QStringLiteral("  (literal \"/usr/bin/env\")\n");
	sb += QStringLiteral("  (literal \"/usr/bin/uname\")\n");
	sb += QStringLiteral("  (literal \"/usr/bin/which\")\n");
	for (const QString & lit : extraExecLiterals)
	{
		const QString c = canonicalOrAbsolutePath(lit);
		if (!c.isEmpty())
			sb += QStringLiteral("  (literal \"%1\")\n").arg(escapeSbplString(c));
	}
	if (!engineCanon.isEmpty())
		sb += QStringLiteral("  (literal \"%1\")\n").arg(escapeSbplString(engineCanon));
	if (!rHomeCanon.isEmpty())
		sb += QStringLiteral("  (subpath \"%1\")\n").arg(escapeSbplString(rHomeCanon));
	for (const QString & p : execSubpaths)
		sb += QStringLiteral("  (subpath \"%1\")\n").arg(escapeSbplString(p));
	sb += QStringLiteral(")\n\n");

	sb += QStringLiteral(";; Network: total deny (unfiltered due to macOS 15.6 Seatbelt bug)\n");
	sb += QStringLiteral("(deny network*)\n\n");

	sb += QStringLiteral(";; Minimal sysctl-read for dyld, libSystem, R, CoreText/ragg\n");
	sb += QStringLiteral("(allow sysctl-read\n");
	sb += QStringLiteral("  (sysctl-name-prefix \"hw.\")\n");
	sb += QStringLiteral("  (sysctl-name-prefix \"kern.ostype\")\n");
	sb += QStringLiteral("  (sysctl-name-prefix \"kern.osrelease\")\n");
	sb += QStringLiteral("  (sysctl-name-prefix \"kern.osversion\")\n");
	sb += QStringLiteral("  (sysctl-name-prefix \"kern.version\")\n");
	sb += QStringLiteral("  (sysctl-name-prefix \"kern.maxproc\")\n");
	sb += QStringLiteral("  (sysctl-name-prefix \"kern.argmax\")\n");
	sb += QStringLiteral("  (sysctl-name-prefix \"kern.hostname\")\n");
	sb += QStringLiteral("  (sysctl-name-prefix \"kern.bootargs\")\n");
	sb += QStringLiteral("  (sysctl-name-prefix \"kern.osvariant_status\")\n");
	sb += QStringLiteral("  (sysctl-name-prefix \"kern.osproductversion\")\n");
	sb += QStringLiteral("  (sysctl-name-prefix \"kern.secure_kernel\")\n");
	sb += QStringLiteral("  (sysctl-name-prefix \"kern.usrstack\")\n");
	sb += QStringLiteral("  (sysctl-name-prefix \"machdep.cpu.\")\n");
	sb += QStringLiteral("  (sysctl-name-prefix \"machdep.ptrauth_enabled\")\n");
	sb += QStringLiteral("  (sysctl-name-prefix \"vm.pagesize\")\n");
	sb += QStringLiteral("  (sysctl-name \"security.mac.lockdown_mode_state\"))\n\n");

	sb += QStringLiteral(";; Strictly minimal Mach services\n");
	sb += QStringLiteral("(allow mach-lookup\n");
	sb += QStringLiteral("  (global-name \"com.apple.system.logger\")\n");
	sb += QStringLiteral("  (global-name \"com.apple.system.notification_center\")\n");
	sb += QStringLiteral("  (global-name \"com.apple.fonts\")\n");
	sb += QStringLiteral("  (global-name \"com.apple.FontObjectsServer\")\n");
	sb += QStringLiteral("  (global-name \"com.apple.CoreServices.coreservicesd\"))\n\n");

	sb += QStringLiteral(";; Metadata traversal & executable mapping (required by dyld/realpath/dlopen on macOS 14/15)\n");
	sb += QStringLiteral("(allow file-read-metadata)\n");
	sb += QStringLiteral("(allow file-map-executable)\n\n");

	sb += QStringLiteral(";; Read-Only system + R + JASP bundle + modules + RW paths\n");
	sb += QStringLiteral("(allow file-read*\n");
	sb += QStringLiteral("  (literal \"/\")\n");
	sb += QStringLiteral("  (literal \"/bin/sh\")\n");
	sb += QStringLiteral("  (literal \"/bin/bash\")\n");
	sb += QStringLiteral("  (literal \"/usr/bin/env\")\n");
	sb += QStringLiteral("  (literal \"/usr/bin/uname\")\n");
	sb += QStringLiteral("  (literal \"/usr/bin/which\")\n");
	for (const QString & lit : extraExecLiterals)
	{
		const QString c = canonicalOrAbsolutePath(lit);
		if (!c.isEmpty())
			sb += QStringLiteral("  (literal \"%1\")\n").arg(escapeSbplString(c));
	}
	if (!engineCanon.isEmpty())
		sb += QStringLiteral("  (literal \"%1\")\n").arg(escapeSbplString(engineCanon));
	sb += QStringLiteral("  (subpath \"/System/Library\")\n");
	sb += QStringLiteral("  (subpath \"/System/Cryptexes\")\n");
	sb += QStringLiteral("  (subpath \"/System/Volumes/Preboot/Cryptexes\")\n");
	sb += QStringLiteral("  (subpath \"/usr/lib\")\n");
	sb += QStringLiteral("  (subpath \"/usr/share\")\n");
	sb += QStringLiteral("  (subpath \"/Library/Fonts\")\n");
	sb += QStringLiteral("  (subpath \"/Library/Frameworks/R.framework\")\n");
	sb += QStringLiteral("  (subpath \"/private/var/db/timezone\")\n");
	sb += QStringLiteral("  (subpath \"/private/etc\")\n");
	sb += QStringLiteral("  (literal \"/dev/null\")\n");
	sb += QStringLiteral("  (literal \"/dev/zero\")\n");
	sb += QStringLiteral("  (literal \"/dev/urandom\")\n");
	sb += QStringLiteral("  (literal \"/dev/random\")\n");
	QSet<QString> emittedRead;
	for (const QString & p : roSubpaths)
	{
		if (!emittedRead.contains(p))
		{
			emittedRead.insert(p);
			sb += QStringLiteral("  (subpath \"%1\")\n").arg(escapeSbplString(p));
		}
	}
	for (const QString & p : rwSubpaths)
	{
		if (!emittedRead.contains(p))
		{
			emittedRead.insert(p);
			sb += QStringLiteral("  (subpath \"%1\")\n").arg(escapeSbplString(p));
		}
	}
	sb += QStringLiteral(")\n\n");

	sb += QStringLiteral(";; Read-Write strictly confined to session temp, Logs, JASP_Sandbox, and private scratch\n");
	sb += QStringLiteral("(allow file-write*\n");
	sb += QStringLiteral("  (literal \"/dev/null\")\n");
	for (const QString & p : rwSubpaths)
		sb += QStringLiteral("  (subpath \"%1\")\n").arg(escapeSbplString(p));
	sb += QStringLiteral(")\n\n");

	sb += QStringLiteral(";; POSIX shared memory (Boost IPCChannel + OpenMP/BLAS)\n");
	sb += QStringLiteral("(allow ipc-posix-shm-read-data)\n");
	sb += QStringLiteral("(allow ipc-posix-shm-read-metadata)\n");
	sb += QStringLiteral("(allow ipc-posix-shm-write-data)\n");
	sb += QStringLiteral("(allow ipc-posix-shm-write-create)\n");

	return sb;
}
