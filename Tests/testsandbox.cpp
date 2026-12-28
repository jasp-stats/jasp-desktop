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

#include <QtTest/QtTest>
#include <QDir>
#include <QFile>
#include <QProcess>
#include <QProcessEnvironment>
#include <QStandardPaths>
#include <QTcpServer>
#include <QTemporaryDir>
#include <QUdpSocket>

#include <QtEndian>

#include "utilities/appdirs.h"
#include "utilities/enginesandbox.h"
#include "utilities/processhelper.h"

#ifdef __linux__
#include "utilities/linuxsandboxmanager.h"
#include <unistd.h>
#elif defined(__APPLE__)
#include "utilities/macsandboxmanager.h"
#include <unistd.h>
#elif defined(_WIN32)
#include "utilities/wincontainermanager.h"
#include <windows.h>
#include <aclapi.h>
#include <sddl.h>
#endif

class TestSandbox : public QObject
{
	Q_OBJECT

private slots:
	void testWindowsSidDerivation();
	void testMacSbplGeneratorInvariants();
	void testEnvironmentScrubbing();
	void testScratchLifecycle();
	void testSandboxStatusSummary();
	void testPolicyIncludesRunPathDirs();

#ifdef __linux__
	void testRunPathDerivationFixture();
	void testRunPathDerivationAdversarial();
	void testRunPathDerivationCraftedElf();
	void testRunPathDerivationSecurity();
	void testLinuxRuleSafetyInvariants();
	void testLinuxProbeActive();
	void testLinuxLiveFilesystemConfinement();
	void testLinuxLiveNetworkExfiltrationBlocked();
	void testLinuxLiveProcAndSignalIsolation();
	void testLinuxLiveEnvSecretScrubbing();
#endif

#ifdef __APPLE__
	void testMacProbeActive();
	void testMacLiveFilesystemConfinement();
	void testMacLiveXpcBypassBlocked();
	void testMacLiveNetworkExfiltrationBlocked();
	void testMacLiveSignalIsolation();
	void testMacLiveEnvSecretScrubbing();
#endif

#if defined(_WIN32) || defined(WIN32)
	void testWindowsTraverseGrantDoesNotPropagate();
	void testWindowsBuiltinUsersAclStillGrantsContainer();
	void testWindowsLiveFilesystemConfinement();
	void testWindowsLiveNetworkExfiltrationBlocked();
	void testWindowsLiveEnvSecretScrubbing();
#endif
};

void TestSandbox::testWindowsSidDerivation()
{
	// Ground-truth vector matching WindowsAppSDK#787 / NEO orchestrator/crates/sandbox/src/windows.rs
	const QString expected = QStringLiteral(
		"S-1-15-2-2341182285-1701709768-75279733-4070463477-2177057254-439173099-1957538822");

	QCOMPARE(EngineSandbox::deriveAppContainerSidString(QStringLiteral("_JASP_JASPENGINE_V1")), expected);
	QCOMPARE(EngineSandbox::deriveAppContainerSidString(QStringLiteral("_jasp_jaspengine_v1")), expected);
	QCOMPARE(EngineSandbox::deriveAppContainerSidString(QStringLiteral("_Jasp_JaspEngine_v1")), expected);

	// Distinct names must yield distinct SIDs
	QVERIFY(EngineSandbox::deriveAppContainerSidString(QStringLiteral("JASP.OtherPackage_abc")) != expected);
}

void TestSandbox::testMacSbplGeneratorInvariants()
{
	SandboxPolicy policy;
	policy.rHome      = QStringLiteral("/Applications/JASP.app/Contents/Frameworks/R.framework/Resources");
	policy.roPaths    = { QStringLiteral("/Applications/JASP.app/Contents"), QStringLiteral("/tmp/weird\"quote\\dir") };
	policy.rwPaths    = { QStringLiteral("/Users/alice/JASP_Sandbox") };
	policy.runnerTmp  = QStringLiteral("/tmp/jasp_rtmp/tmp");
	policy.runnerHome = QStringLiteral("/tmp/jasp_rtmp/home");

	const QString sb = EngineSandbox::renderMacSeatbeltProfile(
		policy,
		QStringLiteral("/Applications/JASP.app/Contents/MacOS/JASPEngine"));

	QVERIFY2(sb.startsWith(QStringLiteral("(version 1)\n(deny default)\n")), qPrintable(sb.left(120)));
	QVERIFY(sb.contains(QStringLiteral("(deny network*)\n")));
	QVERIFY(!sb.contains(QStringLiteral("(allow network")));
	QVERIFY(!sb.contains(QStringLiteral("LaunchServices")));
	QVERIFY(!sb.contains(QStringLiteral("pasteboard")));
	QVERIFY(!sb.contains(QStringLiteral("/usr/bin/open")));
	QVERIFY(sb.contains(QStringLiteral("(allow signal (target same-sandbox))")));
	QVERIFY(sb.contains(QStringLiteral("(allow ipc-posix-shm-read-data)")));
	QVERIFY(sb.contains(QStringLiteral("(allow ipc-posix-shm-read-metadata)")));
	QVERIFY(sb.contains(QStringLiteral("(allow ipc-posix-shm-write-data)")));
	QVERIFY(sb.contains(QStringLiteral("(allow ipc-posix-shm-write-create)")));

	// Escaping of quotes and backslashes
	QCOMPARE(EngineSandbox::escapeSbplString(QStringLiteral("a\\b\"c")), QStringLiteral("a\\\\b\\\"c"));
#ifdef _WIN32
	// On Windows QDir::cleanPath normalizes '\\' to '/' in synthetic paths; quote escaping is still verified here
	QVERIFY(sb.contains(QStringLiteral("weird\\\"quote/dir")));
#else
	QVERIFY(sb.contains(QStringLiteral("weird\\\"quote\\\\dir")));
#endif
}

void TestSandbox::testEnvironmentScrubbing()
{
	QProcessEnvironment host;
	host.insert(QStringLiteral("AWS_SECRET_ACCESS_KEY"),        QStringLiteral("super-secret-aws"));
	host.insert(QStringLiteral("GITHUB_PAT"),                   QStringLiteral("ghp_secret123"));
	host.insert(QStringLiteral("GITHUB_TOKEN"),                 QStringLiteral("ghs_secret456"));
	host.insert(QStringLiteral("OPENAI_API_KEY"),               QStringLiteral("sk-secret789"));
	host.insert(QStringLiteral("SSH_AUTH_SOCK"),                QStringLiteral("/tmp/ssh-agent.sock"));
	host.insert(QStringLiteral("DBUS_SESSION_BUS_ADDRESS"),     QStringLiteral("unix:path=/run/user/1000/bus"));
	host.insert(QStringLiteral("DISPLAY"),                      QStringLiteral(":0"));
	host.insert(QStringLiteral("WAYLAND_DISPLAY"),              QStringLiteral("wayland-0"));
	host.insert(QStringLiteral("XAUTHORITY"),                   QStringLiteral("/home/alice/.Xauthority"));
	host.insert(QStringLiteral("HTTP_PROXY"),                   QStringLiteral("http://proxy.internal:8080"));
	host.insert(QStringLiteral("HTTPS_PROXY"),                  QStringLiteral("http://proxy.internal:8080"));
	host.insert(QStringLiteral("JAGS_HOME"),                    QStringLiteral("/evil/host/jags"));
	host.insert(QStringLiteral("HOME"),                         QStringLiteral("/home/realuser"));
	host.insert(QStringLiteral("USERPROFILE"),                  QStringLiteral("C:\\Users\\realuser"));
	host.insert(QStringLiteral("LANG"),                         QStringLiteral("en_US.UTF-8"));
	host.insert(QStringLiteral("OMP_NUM_THREADS"),              QStringLiteral("4"));

	const QString scratchTmp  = QStringLiteral("/tmp/test-jasp-scratch/tmp");
	const QString scratchHome = QStringLiteral("/tmp/test-jasp-scratch/home");

	const QProcessEnvironment clean = ProcessHelper::buildCleanEngineEnvironment(host, scratchTmp, scratchHome);

	// Secrets, proxies, display, bus sockets MUST be stripped
	for (const QString & forbidden : {
			 QStringLiteral("AWS_SECRET_ACCESS_KEY"),
			 QStringLiteral("GITHUB_PAT"),
			 QStringLiteral("GITHUB_TOKEN"),
			 QStringLiteral("OPENAI_API_KEY"),
			 QStringLiteral("SSH_AUTH_SOCK"),
			 QStringLiteral("DBUS_SESSION_BUS_ADDRESS"),
			 QStringLiteral("DISPLAY"),
			 QStringLiteral("WAYLAND_DISPLAY"),
			 QStringLiteral("XAUTHORITY"),
			 QStringLiteral("HTTP_PROXY"),
			 QStringLiteral("HTTPS_PROXY"),
		 })
	{
		QVERIFY2(!clean.contains(forbidden), qPrintable(QStringLiteral("Secret leaked: %1").arg(forbidden)));
	}

	// Host JAGS_HOME must never be inherited
	QVERIFY(clean.value(QStringLiteral("JAGS_HOME")) != QStringLiteral("/evil/host/jags"));

	// Private scratch & fake home
	QCOMPARE(clean.value(QStringLiteral("TMPDIR")), scratchTmp);
	QCOMPARE(clean.value(QStringLiteral("TEMP")),   scratchTmp);
	QCOMPARE(clean.value(QStringLiteral("TMP")),    scratchTmp);
#ifdef _WIN32
	QCOMPARE(clean.value(QStringLiteral("USERPROFILE")), scratchHome);
#else
	QCOMPARE(clean.value(QStringLiteral("HOME")), scratchHome);
	QCOMPARE(clean.value(QStringLiteral("LANG")), QStringLiteral("en_US.UTF-8"));
#endif
	QCOMPARE(clean.value(QStringLiteral("OMP_NUM_THREADS")), QStringLiteral("4"));

	// Neutralized user R startup files
	QVERIFY(clean.contains(QStringLiteral("R_PROFILE_USER")));
	QVERIFY(clean.value(QStringLiteral("R_PROFILE_USER")).isEmpty());
	QVERIFY(clean.contains(QStringLiteral("R_ENVIRON_USER")));
	QVERIFY(clean.value(QStringLiteral("R_ENVIRON_USER")).isEmpty());
	QVERIFY(clean.contains(QStringLiteral("R_HISTFILE")));
	QVERIFY(clean.value(QStringLiteral("R_HISTFILE")).isEmpty());

	// Autostat Report reads the jaspResults RDS that a (sandboxed) analysis engine saves on request
	QCOMPARE(clean.value(QString::fromLatin1(ProcessHelper::kResultsRdsEnvVar)), QStringLiteral("1"));
}

void TestSandbox::testScratchLifecycle()
{
	const EngineScratch scratch = EngineSandbox::allocEngineScratch(7);
	QVERIFY(QDir(scratch.rootDir).exists());
	QVERIFY(QDir(scratch.tmpDir).exists());
	QVERIFY(QDir(scratch.homeDir).exists());

	auto * proc = new QProcess();
	EngineSandbox::trackScratchForProcess(proc, scratch.rootDir);
	EngineSandbox::releaseScratchForProcess(proc);
	delete proc;

	QVERIFY(!QDir(scratch.rootDir).exists());
}

void TestSandbox::testSandboxStatusSummary()
{
	SandboxStatus active { SandboxState::Active, QStringLiteral("linux_landlock_seccomp"), { QStringLiteral("fs_allowlist") }, QString() };
	QCOMPARE(active.stateString(), QStringLiteral("active"));
	QCOMPARE(active.summaryString(), QStringLiteral("Sandbox status: Active (linux_landlock_seccomp)"));

	SandboxStatus degraded { SandboxState::Degraded, QStringLiteral("linux_landlock_seccomp"), {}, QStringLiteral("kernel too old") };
	QCOMPARE(degraded.stateString(), QStringLiteral("degraded"));
	QVERIFY(degraded.summaryString().contains(QStringLiteral("Degraded")));
	QVERIFY(degraded.summaryString().contains(QStringLiteral("kernel too old")));

	SandboxStatus disabled { SandboxState::Disabled, QStringLiteral("none"), {}, QString() };
	QCOMPARE(disabled.stateString(), QStringLiteral("disabled"));
	QCOMPARE(disabled.summaryString(), QStringLiteral("Sandbox status: Disabled"));
}

void TestSandbox::testPolicyIncludesRunPathDirs()
{
	// Wiring check: every directory that collectRunPathDirs derives from the policy's own
	// roots must end up in the policy's read-only list (RO-only: roPaths is read-only on
	// every backend; rwPaths/execPaths must stay untouched by derivation).
	const EngineScratch scratch = EngineSandbox::allocEngineScratch(1);
	const SandboxPolicy policy  = EngineSandbox::buildPolicyForEngine(1, QString(), scratch);

	const QStringList derived = EngineSandbox::collectRunPathDirs(
		{ AppDirs::bundledModulesDir(), policy.rHome });

	for (const QString & dir : derived)
	{
		QVERIFY2(policy.roPaths.contains(dir), qPrintable(QStringLiteral("derived dir missing from roPaths: %1").arg(dir)));
		QVERIFY2(!policy.rwPaths.contains(dir), qPrintable(QStringLiteral("derived dir must never be RW: %1").arg(dir)));
	}
}

#ifdef __linux__

namespace
{

int runSandboxedSh(const SandboxPolicy & policy, const QString & script, QString * stdoutOut = nullptr, QString * stderrOut = nullptr)
{
	QProcess proc;
	proc.setWorkingDirectory(policy.cwd.isEmpty() ? policy.runnerTmp : policy.cwd);
	if (!policy.cleanEnv.isEmpty())
		proc.setProcessEnvironment(policy.cleanEnv);

	if (!LinuxSandboxManager::launchSandboxedEngine(&proc, QStringLiteral("/bin/sh"), { QStringLiteral("-c"), script }, policy))
		return -999;

	if (!proc.waitForFinished(5000))
	{
		proc.kill();
		proc.waitForFinished(1000);
		return -998;
	}
	if (stdoutOut)
		*stdoutOut = QString::fromUtf8(proc.readAllStandardOutput());
	if (stderrOut)
		*stderrOut = QString::fromUtf8(proc.readAllStandardError());

	return proc.exitStatus() == QProcess::NormalExit ? proc.exitCode() : -997;
}

QString findCCompiler()
{
	for (const QString & candidate : { QStringLiteral("cc"), QStringLiteral("gcc"), QStringLiteral("clang") })
	{
		const QString path = QStandardPaths::findExecutable(candidate);
		if (!path.isEmpty())
			return path;
	}
	return {};
}

/// Compiles a tiny shared object with the given linker rpath flags (test fixture only —
/// the RUNPATH derivation itself never spawns processes).
bool compileSharedObject(const QString & cc, const QString & srcFile, const QString & outFile,
						 const QStringList & rpathFlags, QString * errorOut = nullptr)
{
	QFile src(srcFile);
	if (!src.open(QIODevice::WriteOnly | QIODevice::Truncate))
		return false;
	src.write("int jasp_fixture_symbol(void) { return 42; }\n");
	src.close();

	QProcess proc;
	proc.setProgram(cc);
	proc.setArguments(QStringList{ QStringLiteral("-shared"), QStringLiteral("-fPIC"),
								   QStringLiteral("-o"), outFile }
					  + rpathFlags + QStringList{ srcFile });
	proc.start();
	if (!proc.waitForFinished(30000))
	{
		proc.kill();
		proc.waitForFinished(1000);
		if (errorOut)
			*errorOut = QStringLiteral("compiler timed out");
		return false;
	}
	if (proc.exitStatus() != QProcess::NormalExit || proc.exitCode() != 0)
	{
		if (errorOut)
			*errorOut = QString::fromUtf8(proc.readAllStandardError());
		return false;
	}
	return true;
}

/// Hand-crafted minimal ELF64 with a PT_LOAD whose file offset (0xB0) differs from its
/// vaddr (0x1000), so DT_STRTAB resolution really exercises the vaddr→file-offset
/// translation (a gcc-built .so often maps identity, which would hide a broken parser).
void writeCraftedElf(const QString & path, const QString & runPath, qint64 runpathTag)
{
	QByteArray strtab;
	strtab.append('\0');
	strtab.append(runPath.toUtf8());
	strtab.append('\0');
	Q_ASSERT(strtab.size() <= 64);
	strtab += QByteArray(64 - strtab.size(), '\0');

	auto put16 = [](quint16 v) { char b[2]; qToLittleEndian(v, b); return QByteArray(b, 2); };
	auto put32 = [](quint32 v) { char b[4]; qToLittleEndian(v, b); return QByteArray(b, 4); };
	auto put64 = [](quint64 v) { char b[8]; qToLittleEndian(v, b); return QByteArray(b, 8); };

	QByteArray f;
	f += QByteArray("\x7f" "ELF", 4);
	f += char(2); // ELF64
	f += char(1); // little-endian
	f += char(1); // EI_VERSION
	f += char(0); // EI_OSABI
	f += char(0); // ABI version
	f += QByteArray(7, '\0');
	f += put16(3);      // e_type  = ET_DYN
	f += put16(62);     // e_machine = EM_X86_64
	f += put32(1);      // e_version
	f += put64(0);      // e_entry
	f += put64(64);     // e_phoff
	f += put64(0);      // e_shoff
	f += put32(0);      // e_flags
	f += put16(64);     // e_ehsize
	f += put16(56);     // e_phentsize
	f += put16(2);      // e_phnum
	f += put16(64);     // e_shentsize
	f += put16(0);      // e_shnum
	f += put16(0);      // e_shstrndx
	Q_ASSERT(f.size() == 64);

	// PT_LOAD: file offset 0xB0 ↔ vaddr 0x1000
	f += put32(1);      // p_type = PT_LOAD
	f += put32(5);      // p_flags = R|X
	f += put64(0xB0);   // p_offset
	f += put64(0x1000); // p_vaddr
	f += put64(0x1000); // p_paddr
	f += put64(0x100);  // p_filesz
	f += put64(0x100);  // p_memsz
	f += put64(0x1000); // p_align
	// PT_DYNAMIC
	f += put32(2);      // p_type = PT_DYNAMIC
	f += put32(6);      // p_flags = RW
	f += put64(0xB0);   // p_offset
	f += put64(0x1000); // p_vaddr
	f += put64(0x1000); // p_paddr
	f += put64(64);     // p_filesz (4 entries)
	f += put64(64);     // p_memsz
	f += put64(8);      // p_align
	Q_ASSERT(f.size() == 64 + 2 * 56);

	f += put64(5);  f += put64(0x1040);          // DT_STRTAB (virtual address!)
	f += put64(10); f += put64(64);              // DT_STRSZ
	f += put64(static_cast<quint64>(runpathTag)); f += put64(1); // DT_RUNPATH / DT_RPATH → strtab offset 1
	f += put64(0);  f += put64(0);               // DT_NULL
	Q_ASSERT(f.size() == 0xB0 + 64);

	f += strtab; // file offset 0xF0 → vaddr 0x1040
	Q_ASSERT(f.size() == 0xF0 + 64);

	QFile out(path);
	QVERIFY(out.open(QIODevice::WriteOnly | QIODevice::Truncate));
	QCOMPARE(out.write(f), qint64(f.size()));
}

} // namespace

void TestSandbox::testRunPathDerivationFixture()
{
	const QString cc = findCCompiler();
	if (cc.isEmpty())
		QSKIP("no C compiler available");

	QTemporaryDir base;
	QVERIFY(base.isValid());
	const QString source = base.filePath(QStringLiteral("fixture.c"));

	// RUNPATH targets deliberately live outside the temp dir: derived dirs under /tmp
	// would be dropped by the derivation's own forbid list.
	const QString externalA = QStringLiteral("/opt/jasp-runpath-fixture/jags-prefix/lib");
	const QString externalB = QStringLiteral("/opt/jasp-runpath-fixture/other/lib");

	const QString moduleRoot = base.filePath(QStringLiteral("modules"));
	const QString libDir     = moduleRoot + QStringLiteral("/libs/testpkg");
	QVERIFY(QDir().mkpath(libDir));

	QString log;
	// Separate -rpath flags (linker emits one DT_RUNPATH)
	QVERIFY2(compileSharedObject(cc, source, libDir + QStringLiteral("/testpkg.so"),
			{ QStringLiteral("-Wl,-rpath,") + externalA, QStringLiteral("-Wl,-rpath,") + externalB }, &log),
		qPrintable(log));
	// Colon-joined in a single entry
	QVERIFY2(compileSharedObject(cc, source, libDir + QStringLiteral("/joined.so"),
			{ QStringLiteral("-Wl,-rpath,%1:%2").arg(externalA, externalB) }, &log),
		qPrintable(log));
	// Old-style DT_RPATH (--disable-new-dtags)
	QVERIFY2(compileSharedObject(cc, source, libDir + QStringLiteral("/oldtags.so"),
			{ QStringLiteral("-Wl,--disable-new-dtags"), QStringLiteral("-Wl,-rpath,") + externalB }, &log),
		qPrintable(log));
	// No RUNPATH at all
	QVERIFY2(compileSharedObject(cc, source, libDir + QStringLiteral("/plain.so"), {}, &log),
		qPrintable(log));
	// $ORIGIN must be dropped, never expanded
	QVERIFY2(compileSharedObject(cc, source, libDir + QStringLiteral("/origin.so"),
			{ QStringLiteral("-Wl,-rpath,$ORIGIN/../evil") }, &log),
		qPrintable(log));

	// Corrupt "ELF"
	{
		QFile broken(libDir + QStringLiteral("/broken.so"));
		QVERIFY(broken.open(QIODevice::WriteOnly));
		broken.write("definitely not an elf image, just text");
	}

	// Symlinked file must be skipped, even when it points at a real .so with a RUNPATH
	const QString outsideDir = base.filePath(QStringLiteral("outside"));
	QVERIFY(QDir().mkpath(outsideDir));
	QVERIFY2(compileSharedObject(cc, source, outsideDir + QStringLiteral("/evil.so"),
			{ QStringLiteral("-Wl,-rpath,/opt/jasp-runpath-fixture/should-not-appear") }, &log),
		qPrintable(log));
	QVERIFY(QFile::link(outsideDir + QStringLiteral("/evil.so"), libDir + QStringLiteral("/link.so")));
	// Symlinked *directory* must not be descended into either
	QVERIFY(QFile::link(outsideDir, moduleRoot + QStringLiteral("/linkdir")));

	const QStringList derived = EngineSandbox::collectRunPathDirs({ moduleRoot });
	QCOMPARE(derived, (QStringList{ externalA, externalB }));

	// Rule-explosion cap: 300 declared dirs → exactly kMaxRunPathDirs survive, sorted.
	const QString capRoot = base.filePath(QStringLiteral("capmod"));
	QVERIFY(QDir().mkpath(capRoot + QStringLiteral("/libs/cappkg")));
	QStringList rpathFlags;
	for (int i = 0; i < 300; ++i)
		rpathFlags << QStringLiteral("-Wl,-rpath,/cap/dir/%1").arg(i, 4, 10, QLatin1Char('0'));
	QVERIFY2(compileSharedObject(cc, source, capRoot + QStringLiteral("/libs/cappkg/cap.so"), rpathFlags, &log),
		qPrintable(log));

	const QStringList capped = EngineSandbox::collectRunPathDirs({ capRoot });
	QCOMPARE(capped.size(), EngineSandbox::kMaxRunPathDirs);
	QCOMPARE(capped.first(), QStringLiteral("/cap/dir/0000"));
	QCOMPARE(capped.last(), QStringLiteral("/cap/dir/0255"));

	// Only non-deriving content → empty result
	const QString emptyRoot = base.filePath(QStringLiteral("emptyroot"));
	QVERIFY(QDir().mkpath(emptyRoot + QStringLiteral("/libs/plainpkg")));
	QVERIFY2(compileSharedObject(cc, source, emptyRoot + QStringLiteral("/libs/plainpkg/plain.so"), {}, &log),
		qPrintable(log));
	QVERIFY(EngineSandbox::collectRunPathDirs({ emptyRoot }).isEmpty());

	// Only corrupt content → empty result
	const QString corruptRoot = base.filePath(QStringLiteral("corruptroot"));
	QVERIFY(QDir().mkpath(corruptRoot));
	{
		QFile broken(corruptRoot + QStringLiteral("/junk.so"));
		QVERIFY(broken.open(QIODevice::WriteOnly));
		broken.write("\x7f NOPE not really");
	}
	QVERIFY(EngineSandbox::collectRunPathDirs({ corruptRoot }).isEmpty());

	// Non-existent root → empty result, no crash
	QVERIFY(EngineSandbox::collectRunPathDirs({ base.filePath(QStringLiteral("does/not/exist")) }).isEmpty());
}

void TestSandbox::testRunPathDerivationAdversarial()
{
	// Adversarial RUNPATH entries: the derivation must judge the *cleaned* path, never the
	// raw string - a ".." chain from an innocent-looking prefix must not widen the allow-list
	// into user/system state, while the same chain into a legitimate install prefix (the
	// motivating JAGS case) must survive. Relative entries resolve against the process CWD
	// at runtime and must never become rules at all.
	const QString cc = findCCompiler();
	if (cc.isEmpty())
		QSKIP("no C compiler available");

	QTemporaryDir base;
	QVERIFY(base.isValid());
	const QString source = base.filePath(QStringLiteral("adversarial.c"));
	const QString moduleRoot = base.filePath(QStringLiteral("modules"));
	const QString libDir = moduleRoot + QStringLiteral("/libs/advpkg");
	QVERIFY(QDir().mkpath(libDir));

	QString log;
	// Relative entries (plain and ..-chains) must be dropped entirely.
	QVERIFY2(compileSharedObject(cc, source, libDir + QStringLiteral("/relative.so"),
			{ QStringLiteral("-Wl,-rpath,relative/dir"), QStringLiteral("-Wl,-rpath,../evil") }, &log),
		qPrintable(log));
	// ..-chain that *cleans* into a forbidden target: raw string starts innocently (/opt/...),
	// resolved target is user state -> dropped.
	QVERIFY2(compileSharedObject(cc, source, libDir + QStringLiteral("/traverse-forbidden.so"),
			{ QStringLiteral("-Wl,-rpath,/opt/fixtures/../../home/evil") }, &log),
		qPrintable(log));
	// ..-chain that cleans into a legitimate install prefix -> kept (the JAGS case).
	QVERIFY2(compileSharedObject(cc, source, libDir + QStringLiteral("/traverse-legit.so"),
			{ QStringLiteral("-Wl,-rpath,/opt/fixtures/../jags-prefix/lib") }, &log),
		qPrintable(log));
	// Redundant separators/trailing slash must normalize and dedup onto the plain form.
	QVERIFY2(compileSharedObject(cc, source, libDir + QStringLiteral("/sloppy.so"),
			{ QStringLiteral("-Wl,-rpath,/opt/jags-prefix//lib/") }, &log),
		qPrintable(log));
	QVERIFY2(compileSharedObject(cc, source, libDir + QStringLiteral("/plain.so"),
			{ QStringLiteral("-Wl,-rpath,/opt/jags-prefix/lib") }, &log),
		qPrintable(log));

	const QStringList derived = EngineSandbox::collectRunPathDirs({ moduleRoot });
	QCOMPARE(derived, (QStringList{ QStringLiteral("/opt/jags-prefix/lib") }));
}

void TestSandbox::testRunPathDerivationCraftedElf()
{
	QTemporaryDir base;
	QVERIFY(base.isValid());
	const QString root = base.filePath(QStringLiteral("root"));
	QVERIFY(QDir().mkpath(root));

	const QString depRun = QStringLiteral("/opt/jasp-crafted-dep/runpath");
	const QString depRpa = QStringLiteral("/opt/jasp-crafted-dep/rpath");
	writeCraftedElf(root + QStringLiteral("/crafted_runpath.so"), depRun, /*runpathTag=*/29);
	writeCraftedElf(root + QStringLiteral("/crafted_rpath.so"),   depRpa, /*rpathTag=*/15);

	// Both tags honoured, de-duplicated, sorted (rpath < runpath)
	const QStringList derived = EngineSandbox::collectRunPathDirs({ root });
	QCOMPARE(derived, (QStringList{ depRpa, depRun }));

	// Broken vaddr translation (identity) would read past EOF and yield nothing:
	// the assert above is exactly what kills that failure mode.
}

void TestSandbox::testRunPathDerivationSecurity()
{
	const QString cc = findCCompiler();
	if (cc.isEmpty())
		QSKIP("no C compiler available");

	QTemporaryDir base;
	QVERIFY(base.isValid());
	const QString source = base.filePath(QStringLiteral("fixture.c"));

	// "Bundled" tree: one binary with a legit external RUNPATH, one whose RUNPATH names
	// the root itself (must not be re-added), plus a symlinked decoy.
	const QString root = base.filePath(QStringLiteral("bundled"));
	QVERIFY(QDir().mkpath(root + QStringLiteral("/libs/mypkg")));
	QString log;
	QVERIFY2(compileSharedObject(cc, source, root + QStringLiteral("/libs/mypkg/m.so"),
			{ QStringLiteral("-Wl,-rpath,/opt/jasp-security-fixture/legit/dep"),
			  QStringLiteral("-Wl,-rpath,") + root }, &log),
		qPrintable(log));
	// Symlink decoy: points at the untrusted outside binary; only the link lives in
	// the root, so the RUNPATH it carries must never be derived.
	QVERIFY(QFile::link(base.filePath(QStringLiteral("untrusted/evil.so")),
						root + QStringLiteral("/libs/mypkg/link-evil.so")));

	// Untrusted binary OUTSIDE the roots carries a RUNPATH into a sensitive dir:
	// it is never scanned (not inside a root) and /home is forbidden regardless.
	QVERIFY(QDir().mkpath(base.filePath(QStringLiteral("untrusted"))));
	QVERIFY2(compileSharedObject(cc, source, base.filePath(QStringLiteral("untrusted/evil.so")),
			{ QStringLiteral("-Wl,-rpath,/home/alice/secret") }, &log),
		qPrintable(log));

	const QStringList derived = EngineSandbox::collectRunPathDirs({ root });

	QCOMPARE(derived, QStringList{ QStringLiteral("/opt/jasp-security-fixture/legit/dep") });
	QVERIFY(!derived.contains(QStringLiteral("/home/alice/secret")));
	QVERIFY(!derived.contains(root));
	QVERIFY(!derived.contains(base.filePath(QStringLiteral("untrusted"))));
}

void TestSandbox::testLinuxRuleSafetyInvariants()
{
	SandboxPolicy policy;
	policy.roPaths = { QStringLiteral("/") }; // Hostile / accidental root entry MUST be rejected!

	auto prepared = LinuxSandboxManager::prepareSandbox(policy, /*abiOverride=*/6);
	QVERIFY(prepared != nullptr);
	QCOMPARE(prepared->abi, 6);

	for (const LinuxLandlockRule & r : prepared->rules)
	{
		QVERIFY2(r.path != "/", "Landlock rule MUST NEVER allow /");
		QVERIFY2(r.path != "/home", "Auto-discovery MUST NEVER allow /home");
		QVERIFY2(r.path != "/root", "Auto-discovery MUST NEVER allow /root");
		QVERIFY2(r.path != "/tmp", "Auto-discovery MUST NEVER allow /tmp");
		QVERIFY2(r.path != "/var/tmp", "Auto-discovery MUST NEVER allow /var/tmp");
		QVERIFY2(r.path != "/run", "Auto-discovery MUST NEVER allow /run");
		QVERIFY2(r.path != "/proc", "Auto-discovery MUST NEVER allow /proc");
		QVERIFY2(r.path != "/dev", "Auto-discovery MUST NEVER allow /dev");
	}
}

void TestSandbox::testLinuxProbeActive()
{
	const int abi = LinuxSandboxManager::landlockAbiVersion();
	const SandboxStatus status = LinuxSandboxManager::probe();
	QCOMPARE(status.backend, QStringLiteral("linux_landlock_seccomp"));
	QVERIFY(status.enforced.contains(QStringLiteral("net_deny")));

	if (abi >= 1)
	{
		QCOMPARE(status.state, SandboxState::Active);
		QVERIFY(status.enforced.contains(QStringLiteral("fs_allowlist")));
	}
	if (abi >= 6)
	{
		QVERIFY(status.enforced.contains(QStringLiteral("ipc_scope")));
		QVERIFY(status.enforced.contains(QStringLiteral("signal_scope")));
	}
}

void TestSandbox::testLinuxLiveFilesystemConfinement()
{
	if (LinuxSandboxManager::landlockAbiVersion() < 1)
		QSKIP("Kernel lacks Landlock LSM");

	QTemporaryDir base;
	QVERIFY(base.isValid());

	const QString roDir      = base.filePath(QStringLiteral("ro_mod"));
	const QString rwDir      = base.filePath(QStringLiteral("rw_work"));
	const QString outsideDir = base.filePath(QStringLiteral("secret_outside"));
	QVERIFY(QDir().mkpath(roDir));
	QVERIFY(QDir().mkpath(rwDir));
	QVERIFY(QDir().mkpath(outsideDir));

	{
		QFile f(roDir + QStringLiteral("/data.txt"));
		QVERIFY(f.open(QIODevice::WriteOnly));
		f.write("ro-content");
	}
	{
		QFile f(outsideDir + QStringLiteral("/canary.txt"));
		QVERIFY(f.open(QIODevice::WriteOnly));
		f.write("TOP-SECRET-CANARY");
	}

	SandboxPolicy policy;
	policy.roPaths    = { roDir };
	policy.rwPaths    = { rwDir };
	policy.runnerTmp  = rwDir;
	policy.runnerHome = rwDir;
	policy.cwd        = rwDir;

	// 1. Outside canary read MUST FAIL (both shell builtin and subprocess /bin/cat)
	QString out;
	int rc = runSandboxedSh(policy, QStringLiteral("cat '%1/canary.txt'").arg(outsideDir), &out);
	QVERIFY2(rc != 0, "Sandboxed child must not read outside canary");
	QVERIFY(!out.contains(QStringLiteral("TOP-SECRET-CANARY")));

	// 2. Outside write MUST FAIL and not create file
	const QString outsideWrite = outsideDir + QStringLiteral("/pwned.txt");
	rc = runSandboxedSh(policy, QStringLiteral("echo pwned > '%1'").arg(outsideWrite));
	QVERIFY(rc != 0);
	QVERIFY(!QFile::exists(outsideWrite));

	// 3. RO dir read SUCCEEDS; RO dir write MUST FAIL (protects userModulesDir)
	out.clear();
	rc = runSandboxedSh(policy, QStringLiteral("cat '%1/data.txt'").arg(roDir), &out);
	QCOMPARE(rc, 0);
	QCOMPARE(out, QStringLiteral("ro-content"));

	const QString roWrite = roDir + QStringLiteral("/tamper.txt");
	rc = runSandboxedSh(policy, QStringLiteral("echo tamper > '%1'").arg(roWrite));
	QVERIFY(rc != 0);
	QVERIFY(!QFile::exists(roWrite));

	// 4. RW dir write + readback SUCCEEDS
	out.clear();
	const QString rwFile = rwDir + QStringLiteral("/ok.txt");
	rc = runSandboxedSh(policy, QStringLiteral("printf 'hello-rw' > '%1' && cat '%1'").arg(rwFile), &out);
	QCOMPARE(rc, 0);
	QCOMPARE(out, QStringLiteral("hello-rw"));
}

void TestSandbox::testLinuxLiveNetworkExfiltrationBlocked()
{
	QTemporaryDir rwDir;
	QVERIFY(rwDir.isValid());

	QTcpServer tcpServer;
	QVERIFY(tcpServer.listen(QHostAddress::LocalHost, 0));
	const quint16 tcpPort = tcpServer.serverPort();
	int tcpConnections = 0;
	QObject::connect(&tcpServer, &QTcpServer::newConnection, [&]() { ++tcpConnections; });

	QUdpSocket udpServer;
	QVERIFY(udpServer.bind(QHostAddress::LocalHost, 0));
	const quint16 udpPort = udpServer.localPort();

	SandboxPolicy policy;
	policy.allowNetwork = false;
	policy.rwPaths      = { rwDir.path() };
	policy.runnerTmp    = rwDir.path();
	policy.runnerHome   = rwDir.path();
	policy.cwd          = rwDir.path();

	// Use python3 (standard on Linux test hosts) to attempt AF_INET TCP + UDP sockets
	const QString pyCmd = QStringLiteral(
		"python3 -c \""
		"import socket, sys\n"
		"blocked = 0\n"
		"for kind, port in [(socket.SOCK_STREAM, %1), (socket.SOCK_DGRAM, %2)]:\n"
		"  try:\n"
		"    s = socket.socket(socket.AF_INET, kind)\n"
		"    s.settimeout(1.0)\n"
		"    if kind == socket.SOCK_STREAM: s.connect(('127.0.0.1', port))\n"
		"    else: s.sendto(b'exfil', ('127.0.0.1', port))\n"
		"  except PermissionError:\n"
		"    blocked += 1\n"
		"  except OSError as e:\n"
		"    if e.errno in (1, 13): blocked += 1\n"
		"sys.exit(0 if blocked == 2 else 1)\"")
		.arg(tcpPort)
		.arg(udpPort);

	QString stderrOut;
	const int rc = runSandboxedSh(policy, pyCmd, nullptr, &stderrOut);
	QCoreApplication::processEvents();

	QCOMPARE(rc, 0);
	QCOMPARE(tcpConnections, 0);
	QVERIFY(!udpServer.hasPendingDatagrams());
}

void TestSandbox::testLinuxLiveProcAndSignalIsolation()
{
	const int abi = LinuxSandboxManager::landlockAbiVersion();
	if (abi < 1)
		QSKIP("Kernel lacks Landlock LSM");

	QTemporaryDir rwDir;
	QVERIFY(rwDir.isValid());

	SandboxPolicy policy;
	policy.rwPaths    = { rwDir.path() };
	policy.runnerTmp  = rwDir.path();
	policy.runnerHome = rwDir.path();
	policy.cwd        = rwDir.path();

	const pid_t myPid = ::getpid();

	// /proc/<parent_pid>/environ MUST FAIL
	int rc = runSandboxedSh(policy, QStringLiteral("cat /proc/%1/environ").arg(myPid));
	QVERIFY2(rc != 0, "Sandboxed child must not read parent /proc/<pid>/environ");

	// /proc/self/status and readlink /proc/self/exe MUST SUCCEED
	QString out;
	rc = runSandboxedSh(policy, QStringLiteral("test -r /proc/self/status && readlink /proc/self/exe"), &out);
	QCOMPARE(rc, 0);
	QVERIFY(!out.trimmed().isEmpty());

	// Cross-process kill(parent, 0) MUST FAIL with EPERM on ABI >= 6
	if (abi >= 6)
	{
		rc = runSandboxedSh(policy, QStringLiteral("kill -0 %1").arg(myPid));
		QVERIFY2(rc != 0, "Sandboxed child must not signal parent on Landlock ABI >= 6");
	}
}

void TestSandbox::testLinuxLiveEnvSecretScrubbing()
{
	QTemporaryDir rwDir;
	QVERIFY(rwDir.isValid());

	QProcessEnvironment host = QProcessEnvironment::systemEnvironment();
	host.insert(QStringLiteral("AWS_SECRET_ACCESS_KEY"), QStringLiteral("live-secret-aws"));
	host.insert(QStringLiteral("GITHUB_PAT"), QStringLiteral("ghp_live_secret"));

	SandboxPolicy policy;
	policy.rwPaths    = { rwDir.path() };
	policy.runnerTmp  = rwDir.path();
	policy.runnerHome = rwDir.path();
	policy.cwd        = rwDir.path();
	policy.cleanEnv   = ProcessHelper::buildCleanEngineEnvironment(host, rwDir.path(), rwDir.path());

	QString out;
	const int rc = runSandboxedSh(policy, QStringLiteral("printf '%s|%s' \"$AWS_SECRET_ACCESS_KEY\" \"$GITHUB_PAT\""), &out);
	QCOMPARE(rc, 0);
	QCOMPARE(out, QStringLiteral("|"));
}

#endif // __linux__

#ifdef __APPLE__

namespace
{

int runMacSandboxedSh(const SandboxPolicy & policy, const QString & script, QString * stdoutOut = nullptr, QString * stderrOut = nullptr)
{
	QProcess proc;
	proc.setWorkingDirectory(policy.cwd.isEmpty() ? policy.runnerTmp : policy.cwd);
	if (!policy.cleanEnv.isEmpty())
		proc.setProcessEnvironment(policy.cleanEnv);

	if (!MacSandboxManager::launchSandboxedEngine(&proc, QStringLiteral("/bin/sh"), { QStringLiteral("-c"), script }, policy))
		return -999;

	if (!proc.waitForFinished(5000))
	{
		proc.kill();
		proc.waitForFinished(1000);
		return -998;
	}
	if (stdoutOut)
		*stdoutOut = QString::fromUtf8(proc.readAllStandardOutput());
	if (stderrOut)
		*stderrOut = QString::fromUtf8(proc.readAllStandardError());

	return proc.exitStatus() == QProcess::NormalExit ? proc.exitCode() : -997;
}

} // namespace

void TestSandbox::testMacProbeActive()
{
	const SandboxStatus status = MacSandboxManager::probe();
	QCOMPARE(status.backend, QStringLiteral("macos_seatbelt"));
	QCOMPARE(status.state, SandboxState::Active);
	QVERIFY(status.enforced.contains(QStringLiteral("fs_allowlist")));
	QVERIFY(status.enforced.contains(QStringLiteral("net_deny")));
	QVERIFY(status.enforced.contains(QStringLiteral("ipc_scope")));
	QVERIFY(status.enforced.contains(QStringLiteral("signal_scope")));
}

void TestSandbox::testMacLiveFilesystemConfinement()
{
	QTemporaryDir base;
	QVERIFY(base.isValid());

	const QString roDir      = base.filePath(QStringLiteral("ro_mod"));
	const QString rwDir      = base.filePath(QStringLiteral("rw_work"));
	const QString outsideDir = base.filePath(QStringLiteral("secret_outside"));
	QVERIFY(QDir().mkpath(roDir));
	QVERIFY(QDir().mkpath(rwDir));
	QVERIFY(QDir().mkpath(outsideDir));

	{
		QFile f(roDir + QStringLiteral("/data.txt"));
		QVERIFY(f.open(QIODevice::WriteOnly));
		f.write("ro-content");
	}
	{
		QFile f(outsideDir + QStringLiteral("/canary.txt"));
		QVERIFY(f.open(QIODevice::WriteOnly));
		f.write("TOP-SECRET-CANARY");
	}

	SandboxPolicy policy;
	policy.roPaths    = { roDir, QStringLiteral("/bin") };
	policy.rwPaths    = { rwDir };
	policy.runnerTmp  = rwDir;
	policy.runnerHome = rwDir;
	policy.cwd        = rwDir;

	// 1. Outside canary read MUST FAIL (both shell and subprocess /bin/cat)
	QString out;
	int rc = runMacSandboxedSh(policy, QStringLiteral("/bin/cat '%1/canary.txt'").arg(outsideDir), &out);
	QVERIFY2(rc != 0, "Sandboxed macOS child must not read outside canary");
	QVERIFY(!out.contains(QStringLiteral("TOP-SECRET-CANARY")));

	// 2. Outside write MUST FAIL
	const QString outsideWrite = outsideDir + QStringLiteral("/pwned.txt");
	rc = runMacSandboxedSh(policy, QStringLiteral("echo pwned > '%1'").arg(outsideWrite));
	QVERIFY(rc != 0);
	QVERIFY(!QFile::exists(outsideWrite));

	// 3. RO dir read SUCCEEDS; RO dir write MUST FAIL
	out.clear();
	rc = runMacSandboxedSh(policy, QStringLiteral("/bin/cat '%1/data.txt'").arg(roDir), &out);
	QCOMPARE(rc, 0);
	QCOMPARE(out, QStringLiteral("ro-content"));

	const QString roWrite = roDir + QStringLiteral("/tamper.txt");
	rc = runMacSandboxedSh(policy, QStringLiteral("echo tamper > '%1'").arg(roWrite));
	QVERIFY(rc != 0);
	QVERIFY(!QFile::exists(roWrite));

	// 4. RW dir write + readback SUCCEEDS
	out.clear();
	const QString rwFile = rwDir + QStringLiteral("/ok.txt");
	rc = runMacSandboxedSh(policy, QStringLiteral("printf 'hello-rw' > '%1' && /bin/cat '%1'").arg(rwFile), &out);
	QCOMPARE(rc, 0);
	QCOMPARE(out, QStringLiteral("hello-rw"));
}

void TestSandbox::testMacLiveXpcBypassBlocked()
{
	QTemporaryDir rwDir;
	QVERIFY(rwDir.isValid());

	SandboxPolicy policy;
	policy.rwPaths    = { rwDir.path() };
	policy.runnerTmp  = rwDir.path();
	policy.runnerHome = rwDir.path();
	policy.cwd        = rwDir.path();

	// Both /usr/bin/open (LaunchServices) and /usr/bin/pbpaste (Pasteboard) MUST FAIL
	int rcOpen = runMacSandboxedSh(policy, QStringLiteral("/usr/bin/open https://example.com"));
	QVERIFY2(rcOpen != 0, "/usr/bin/open must be blocked by strict (deny default) Seatbelt");

	int rcPaste = runMacSandboxedSh(policy, QStringLiteral("/usr/bin/pbpaste"));
	QVERIFY2(rcPaste != 0, "/usr/bin/pbpaste must be blocked by strict (deny default) Seatbelt");
}

void TestSandbox::testMacLiveNetworkExfiltrationBlocked()
{
	QTemporaryDir rwDir;
	QVERIFY(rwDir.isValid());

	QTcpServer tcpServer;
	QVERIFY(tcpServer.listen(QHostAddress::LocalHost, 0));
	const quint16 tcpPort = tcpServer.serverPort();
	int tcpConnections = 0;
	QObject::connect(&tcpServer, &QTcpServer::newConnection, [&]() { ++tcpConnections; });

	QUdpSocket udpServer;
	QVERIFY(udpServer.bind(QHostAddress::LocalHost, 0));
	const quint16 udpPort = udpServer.localPort();

	SandboxPolicy policy;
	policy.allowNetwork = false;
	policy.roPaths      = { QStringLiteral("/usr/bin") };
	policy.rwPaths      = { rwDir.path() };
	policy.runnerTmp    = rwDir.path();
	policy.runnerHome   = rwDir.path();
	policy.cwd          = rwDir.path();

	// TCP connect to localhost listener MUST fail and deliver 0 connections
	const int rcTcp = runMacSandboxedSh(policy, QStringLiteral("/usr/bin/nc -z -w 1 127.0.0.1 %1").arg(tcpPort));
	QVERIFY2(rcTcp != 0, "TCP connect to 127.0.0.1 must be blocked by Seatbelt");

	// UDP send to localhost listener MUST fail and deliver 0 datagrams
	const int rcUdp = runMacSandboxedSh(policy, QStringLiteral("printf exfil | /usr/bin/nc -u -w 1 127.0.0.1 %1").arg(udpPort));
	QVERIFY2(rcUdp != 0, "UDP send to 127.0.0.1 must be blocked by Seatbelt");

	QCoreApplication::processEvents();
	QCOMPARE(tcpConnections, 0);
	QVERIFY(!udpServer.hasPendingDatagrams());
}

void TestSandbox::testMacLiveSignalIsolation()
{
	QTemporaryDir rwDir;
	QVERIFY(rwDir.isValid());

	SandboxPolicy policy;
	policy.rwPaths    = { rwDir.path() };
	policy.runnerTmp  = rwDir.path();
	policy.runnerHome = rwDir.path();
	policy.cwd        = rwDir.path();

	const pid_t myPid = ::getpid();
	const int rc = runMacSandboxedSh(policy, QStringLiteral("kill -0 %1").arg(myPid));
	QVERIFY2(rc != 0, "Sandboxed macOS child must not signal parent outside same-sandbox");
}

void TestSandbox::testMacLiveEnvSecretScrubbing()
{
	QTemporaryDir rwDir;
	QVERIFY(rwDir.isValid());

	QProcessEnvironment host = QProcessEnvironment::systemEnvironment();
	host.insert(QStringLiteral("AWS_SECRET_ACCESS_KEY"), QStringLiteral("live-secret-aws"));
	host.insert(QStringLiteral("GITHUB_PAT"), QStringLiteral("ghp_live_secret"));

	SandboxPolicy policy;
	policy.rwPaths    = { rwDir.path() };
	policy.runnerTmp  = rwDir.path();
	policy.runnerHome = rwDir.path();
	policy.cwd        = rwDir.path();
	policy.cleanEnv   = ProcessHelper::buildCleanEngineEnvironment(host, rwDir.path(), rwDir.path());

	QString out;
	const int rc = runMacSandboxedSh(policy, QStringLiteral("printf '%s|%s' \"$AWS_SECRET_ACCESS_KEY\" \"$GITHUB_PAT\""), &out);
	QCOMPARE(rc, 0);
	QCOMPARE(out, QStringLiteral("|"));
}

#endif // __APPLE__

#ifdef _WIN32

namespace
{

int runWinSandboxedCmd(const SandboxPolicy & policy, const QString & cmdLine, QString * stdoutOut = nullptr, QString * stderrOut = nullptr)
{
	QProcess proc;
	// MergedChannels: the sandboxed child's stderr has proven unreliable to capture
	// separately under the AppContainer launch (stdout always arrives, stderr did not),
	// and every caller combines the two anyway.
	proc.setProcessChannelMode(QProcess::MergedChannels);
	proc.setWorkingDirectory(policy.cwd.isEmpty() ? policy.runnerTmp : policy.cwd);
	if (!policy.cleanEnv.isEmpty())
		proc.setProcessEnvironment(policy.cleanEnv);

	const QString comspec = qEnvironmentVariable("ComSpec", QStringLiteral("C:\\Windows\\System32\\cmd.exe"));
	if (!WinContainerManager::launchSandboxedEngine(&proc, comspec, { QStringLiteral("/C"), cmdLine }, policy))
		return -999;

	if (!proc.waitForFinished(5000))
	{
		proc.kill();
		proc.waitForFinished(1000);
		return -998;
	}
	if (stdoutOut)
		*stdoutOut = QString::fromLocal8Bit(proc.readAllStandardOutput());
	if (stderrOut)
		*stderrOut = QString::fromLocal8Bit(proc.readAllStandardError());

	return proc.exitStatus() == QProcess::NormalExit ? proc.exitCode() : -997;
}

QString winDaclSddl(const QString & nativePath)
{
	PSECURITY_DESCRIPTOR sd = nullptr;
	if (::GetNamedSecurityInfoW(reinterpret_cast<LPCWSTR>(nativePath.utf16()), SE_FILE_OBJECT, DACL_SECURITY_INFORMATION,
								nullptr, nullptr, nullptr, nullptr, &sd) != ERROR_SUCCESS)
		return {};

	QString sddl;
	LPWSTR str = nullptr;
	if (::ConvertSecurityDescriptorToStringSecurityDescriptorW(sd, SDDL_REVISION_1, DACL_SECURITY_INFORMATION, &str, nullptr))
	{
		sddl = QString::fromWCharArray(str);
		::LocalFree(str);
	}
	::LocalFree(sd);
	return sddl;
}

// Sets the DACL of this one directory only (SetFileSecurityW does not propagate to children)
bool setWinDaclOnly(const QString & nativePath, const wchar_t * sddl)
{
	PSECURITY_DESCRIPTOR sd = nullptr;
	if (!::ConvertStringSecurityDescriptorToSecurityDescriptorW(sddl, SDDL_REVISION_1, &sd, nullptr))
		return false;
	const bool ok = ::SetFileSecurityW(reinterpret_cast<LPCWSTR>(nativePath.utf16()), DACL_SECURITY_INFORMATION, sd) != FALSE;
	::LocalFree(sd);
	return ok;
}

bool processHasSeChangeNotifyPrivilege()
{
	HANDLE token = nullptr;
	if (!::OpenProcessToken(::GetCurrentProcess(), TOKEN_QUERY, &token) || !token)
		return false;
	LUID luid{};
	BOOL result = FALSE;
	if (::LookupPrivilegeValueW(nullptr, SE_CHANGE_NOTIFY_NAME, &luid))
	{
		PRIVILEGE_SET ps{};
		ps.PrivilegeCount          = 1;
		ps.Control                 = PRIVILEGE_SET_ALL_NECESSARY;
		ps.Privilege[0].Luid       = luid;
		ps.Privilege[0].Attributes = SE_PRIVILEGE_ENABLED;
		::PrivilegeCheck(token, &ps, &result);
	}
	::CloseHandle(token);
	return result != FALSE;
}

} // namespace

void TestSandbox::testWindowsTraverseGrantDoesNotPropagate()
{
	// On standard Windows (SeChangeNotifyPrivilege enabled), ancestor directories like
	// Downloads or %USERPROFILE% must be left completely untouched while the sandboxed
	// child still accesses its granted subdirectory. On GPO-hardened machines without
	// SeChangeNotifyPrivilege, any fallback traverse grant must change the ancestor only
	// without propagating to siblings.
	const QString parent  = QDir::toNativeSeparators(QCoreApplication::applicationDirPath()
													 + QStringLiteral("/sandbox-fixture/traverse"));
	const QString rwDir   = parent + QStringLiteral("\\rw_work");
	const QString sibling = parent + QStringLiteral("\\sibling");
	QVERIFY(QDir(parent).removeRecursively());
	QVERIFY(QDir().mkpath(rwDir));
	QVERIFY(QDir().mkpath(sibling));

	// Protected and closed to the container. The inheritable Guests ACE is the marker:
	// the sibling has not received it, and only does so if inheritance is re-propagated.
	QVERIFY(setWinDaclOnly(parent, L"D:PARAI(A;OICI;FA;;;OW)(A;OICI;FA;;;SY)(A;OICI;FA;;;BA)(A;OICI;FR;;;BG)"));
	const QString parentBefore  = winDaclSddl(parent);
	const QString siblingBefore = winDaclSddl(sibling);
	QVERIFY(!parentBefore.isEmpty() && !siblingBefore.isEmpty());

	SandboxPolicy policy;
	policy.rwPaths    = { rwDir };
	policy.runnerTmp  = rwDir;
	policy.runnerHome = rwDir;
	policy.cwd        = rwDir;
	QCOMPARE(runWinSandboxedCmd(policy, QStringLiteral("echo ok> %1\\ok.txt").arg(rwDir)), 0);

	QCOMPARE(winDaclSddl(sibling), siblingBefore);

	const QString parentAfter = winDaclSddl(parent);
	if (processHasSeChangeNotifyPrivilege())
	{
		QCOMPARE(parentAfter, parentBefore);
	}
	else
	{
		QVERIFY2(parentAfter != parentBefore, "the ancestor did not get its traverse grant");
		QCOMPARE(parentAfter.section(QLatin1Char('('), 0, 0), parentBefore.section(QLatin1Char('('), 0, 0)); // still protected
		QCOMPARE(parentAfter.count(QLatin1Char('(')), parentBefore.count(QLatin1Char('(')) + 1);
	}
}

void TestSandbox::testWindowsBuiltinUsersAclStillGrantsContainer()
{
	// Regression test: BUILTIN\Users, Everyone, and Authenticated Users ACEs do NOT
	// grant read access to an AppContainer process. Directories inheriting them (such as
	// C:\JASP\ or build directories) without ALL APPLICATION PACKAGES (S-1-15-2-1) must
	// still receive an AppContainer ACL grant instead of being skipped by the pre-check.
	const QString base  = QDir::toNativeSeparators(QCoreApplication::applicationDirPath()
												   + QStringLiteral("/sandbox-fixture/users_only"));
	const QString roDir = base + QStringLiteral("\\ro_users_only");
	const QString rwDir = base + QStringLiteral("\\rw_work");
	QVERIFY(QDir(base).removeRecursively());
	QVERIFY(QDir().mkpath(roDir));
	QVERIFY(QDir().mkpath(rwDir));

	{
		QFile f(roDir + QStringLiteral("\\data.txt"));
		QVERIFY(f.open(QIODevice::WriteOnly));
		f.write("users-acl-content");
	}

	// Protected DACL with BUILTIN\Users (BU), Everyone (WD), and Authenticated Users (AU)
	// RX — deliberately NO AppContainer SID and NO ALL APPLICATION PACKAGES (AC).
	QProcess::execute(QStringLiteral("icacls"),
					  { roDir, QStringLiteral("/inheritance:r"),
					    QStringLiteral("/grant:r"),
					    QStringLiteral("*S-1-5-18:(OI)(CI)F"),
					    QStringLiteral("*S-1-5-32-544:(OI)(CI)F"),
					    qEnvironmentVariable("USERNAME") + QStringLiteral(":(OI)(CI)F"),
					    QStringLiteral("*S-1-5-32-545:(OI)(CI)RX"),
					    QStringLiteral("*S-1-1-0:(OI)(CI)RX"),
					    QStringLiteral("*S-1-5-11:(OI)(CI)RX") });

	SandboxPolicy policy;
	policy.roPaths    = { roDir };
	policy.rwPaths    = { rwDir };
	policy.runnerTmp  = rwDir;
	policy.runnerHome = rwDir;
	policy.cwd        = rwDir;

	const QString roCopy = rwDir + QStringLiteral("\\ro_copy.txt");
	const int rc = runWinSandboxedCmd(policy, QStringLiteral("type %1\\data.txt > %2").arg(roDir, roCopy));
	QVERIFY2(rc == 0, qPrintable(QStringLiteral("AppContainer failed to read BUILTIN\\Users-only RO dir (rc=%1)").arg(rc)));
	QFile roCheck(roCopy);
	QVERIFY2(roCheck.open(QIODevice::ReadOnly), "child did not write ro_copy.txt");
	QCOMPARE(QString::fromLocal8Bit(roCheck.readAll()).trimmed(), QStringLiteral("users-acl-content"));
}

void TestSandbox::testWindowsLiveFilesystemConfinement()
{
	// NOTE on the fixture location: a STABLE directory under the build tree instead of a
	// QTemporaryDir, so the ancestor-traverse grants (WinContainerManager::ensureTraversableAncestors)
	// land on the build tree and not on the user's profile-directory chain.
	// The fixture contents are wiped below; the names are unique per test.
	const QString base = QDir::toNativeSeparators(QCoreApplication::applicationDirPath()
												  + QStringLiteral("/sandbox-fixture/confinement"));
	QVERIFY(QDir(base).removeRecursively()); // wipe stale fixture content from earlier runs
	QVERIFY(QDir().mkpath(base));

	const QString roDir      = QDir::toNativeSeparators(base + QStringLiteral("\\ro_mod"));
	const QString rwDir      = QDir::toNativeSeparators(base + QStringLiteral("\\rw_work"));
	const QString outsideDir = QDir::toNativeSeparators(base + QStringLiteral("\\secret_outside"));
	QVERIFY(QDir().mkpath(roDir));
	QVERIFY(QDir().mkpath(rwDir));
	QVERIFY(QDir().mkpath(outsideDir));

	{
		QFile f(roDir + QStringLiteral("\\data.txt"));
		QVERIFY(f.open(QIODevice::WriteOnly));
		f.write("ro-content");
	}
	{
		QFile f(outsideDir + QStringLiteral("\\canary.txt"));
		QVERIFY(f.open(QIODevice::WriteOnly));
		f.write("TOP-SECRET-CANARY");
	}
	// The fixture lives under the build tree, whose inherited ACEs (Authenticated Users &
	// friends) would let the container read the canary no matter what the policy grants:
	// strip all inherited access from the canary and keep only the current user, so the
	// denial below is enforced by the file itself.
	QProcess::execute(QStringLiteral("icacls"),
					  { outsideDir + QStringLiteral("\\canary.txt"), QStringLiteral("/inheritance:r") });
	QProcess::execute(QStringLiteral("icacls"),
					  { outsideDir + QStringLiteral("\\canary.txt"), QStringLiteral("/grant:r"),
					    qEnvironmentVariable("USERNAME") + QStringLiteral(":F") });

	SandboxPolicy policy;
	policy.roPaths    = { roDir };
	policy.rwPaths    = { rwDir };
	policy.runnerTmp  = rwDir;
	policy.runnerHome = rwDir;
	policy.cwd        = rwDir;

	// 1. Outside canary read MUST FAIL (cmd /C type)
	// NOTE: no quotes around the paths — QProcess escapes them as \" which cmd parses as a
	// literal backslash + quote toggle, corrupting every path (ERROR_INVALID_NAME, rc 123)
	// and masking the actual ACL checks. The fixture layout is space-free by design; keep
	// it that way or fix the launcher's cmd-compatible quoting instead.
	// The child's console output is not reliably capturable under the AppContainer launch
	// (commands run and exit codes are meaningful, but stdout/stderr arrive empty), so the
	// read results are redirected into the child's RW dir and verified from the host.
	int rc = runWinSandboxedCmd(policy, QStringLiteral("type %1\\canary.txt > %2\\canary_copy.txt").arg(outsideDir, rwDir));
	QVERIFY2(rc != 0, "AppContainer child must not read outside canary");
	{
		// cmd creates the redirect target before running the command, so an empty file
		// here is fine — only actual canary content would be a leak
		QFile canaryCopy(rwDir + QStringLiteral("\\canary_copy.txt"));
		QVERIFY2(!canaryCopy.exists() || (canaryCopy.open(QIODevice::ReadOnly) && canaryCopy.readAll().isEmpty()),
				 "canary content leaked into the child's RW dir");
	}

	// 2. Outside write MUST FAIL
	const QString outsideWrite = outsideDir + QStringLiteral("\\pwned.txt");
	rc = runWinSandboxedCmd(policy, QStringLiteral("echo pwned > %1\\pwned.txt").arg(outsideDir));
	QVERIFY(rc != 0);
	QVERIFY(!QFile::exists(outsideWrite));

	// 3. RO dir read SUCCEEDS; RO dir write MUST FAIL
	const QString roCopy = rwDir + QStringLiteral("\\ro_copy.txt");
	QFile::remove(roCopy);
	rc = runWinSandboxedCmd(policy, QStringLiteral("type %1\\data.txt > %2").arg(roDir, roCopy));
	QVERIFY2(rc == 0, qPrintable(QStringLiteral("cmd /C type exited %1").arg(rc)));
	{
		QFile roCheck(roCopy);
		QVERIFY2(roCheck.open(QIODevice::ReadOnly), qPrintable(QStringLiteral("the child did not write %1").arg(roCopy)));
		QCOMPARE(QString::fromLocal8Bit(roCheck.readAll()).trimmed(), QStringLiteral("ro-content"));
	}

	const QString roWrite = roDir + QStringLiteral("\\tamper.txt");
	rc = runWinSandboxedCmd(policy, QStringLiteral("echo tamper > %1\\tamper.txt").arg(roDir));
	QVERIFY(rc != 0);
	QVERIFY(!QFile::exists(roWrite));

	// 4. RW dir write + readback SUCCEEDS
	const QString rwFile = rwDir + QStringLiteral("\\ok.txt");
	QFile::remove(roCopy);
	rc = runWinSandboxedCmd(policy, QStringLiteral("echo hello-rw> %1 && type %1 > %2").arg(rwFile, roCopy));
	QCOMPARE(rc, 0);
	{
		QFile rwCheck(roCopy);
		QVERIFY2(rwCheck.open(QIODevice::ReadOnly), qPrintable(QStringLiteral("the child did not write %1").arg(roCopy)));
		QCOMPARE(QString::fromLocal8Bit(rwCheck.readAll()).trimmed(), QStringLiteral("hello-rw"));
	}
}

void TestSandbox::testWindowsLiveNetworkExfiltrationBlocked()
{
	// Stable fixture (see testWindowsLiveFilesystemConfinement).
	const QString rwDir = QDir::toNativeSeparators(QCoreApplication::applicationDirPath()
												   + QStringLiteral("/sandbox-fixture/network"));
	QVERIFY(QDir(rwDir).removeRecursively());
	QVERIFY(QDir().mkpath(rwDir));

	QTcpServer tcpServer;
	QVERIFY(tcpServer.listen(QHostAddress::LocalHost, 0));
	const quint16 tcpPort = tcpServer.serverPort();
	int tcpConnections = 0;
	QObject::connect(&tcpServer, &QTcpServer::newConnection, [&]() { ++tcpConnections; });

	SandboxPolicy policy;
	policy.allowNetwork = false;
	policy.rwPaths      = { rwDir };
	policy.runnerTmp    = rwDir;
	policy.runnerHome   = rwDir;
	policy.cwd          = rwDir;

	// curl.exe ships in C:\Windows\System32 on Windows 10/11 and must be blocked by zero-capability AppContainer
	const int rc = runWinSandboxedCmd(policy, QStringLiteral("curl.exe -s --max-time 2 http://127.0.0.1:%1/").arg(tcpPort));
	QCoreApplication::processEvents();
	QVERIFY2(rc != 0, "AppContainer child must not reach localhost TCP");
	QCOMPARE(tcpConnections, 0);
}

void TestSandbox::testWindowsLiveEnvSecretScrubbing()
{
	// Stable fixture (see testWindowsLiveFilesystemConfinement): fresh temp dirs would put
	// the ancestor-traverse grants on the profile-directory chain every run.
	const QString rwDir = QDir::toNativeSeparators(QCoreApplication::applicationDirPath()
												   + QStringLiteral("/sandbox-fixture/scrubbing"));
	QVERIFY(QDir(rwDir).removeRecursively());
	QVERIFY(QDir().mkpath(rwDir));

	QProcessEnvironment host = QProcessEnvironment::systemEnvironment();
	host.insert(QStringLiteral("AWS_SECRET_ACCESS_KEY"), QStringLiteral("live-secret-aws"));
	host.insert(QStringLiteral("GITHUB_PAT"), QStringLiteral("ghp_live_secret"));

	SandboxPolicy policy;
	policy.rwPaths    = { rwDir };
	policy.runnerTmp  = rwDir;
	policy.runnerHome = rwDir;
	policy.cwd        = rwDir;
	policy.cleanEnv   = ProcessHelper::buildCleanEngineEnvironment(host, rwDir, rwDir);

	// The child's console output under the AppContainer launch is unreliable to capture
	// (stdout/stderr losses, see the confinement test notes), but the child CAN write
	// files in its RW dir: let it echo the variable expansions into a file and read that
	// back from the host. With both secrets scrubbed, cmd leaves the %VARS% literal; a
	// leak would expand them into the secret values.
	const QString probeFile = rwDir + QStringLiteral("\\probe.txt");
	QFile::remove(probeFile);
	runWinSandboxedCmd(policy, QStringLiteral("echo %AWS_SECRET_ACCESS_KEY%-%GITHUB_PAT%>%1").arg(probeFile));

	QFile probe(probeFile);
	QVERIFY2(probe.open(QIODevice::ReadOnly), qPrintable(QStringLiteral("the sandboxed child did not write %1").arg(probeFile)));
	const QString content = QString::fromLocal8Bit(probe.readAll()).trimmed();
	probe.close();

	QVERIFY2(!content.contains(QStringLiteral("live-secret-aws")),
			 qPrintable(QStringLiteral("AWS_SECRET_ACCESS_KEY leaked into the child env: '%1'").arg(content)));
	QVERIFY2(!content.contains(QStringLiteral("ghp_live_secret")),
			 qPrintable(QStringLiteral("GITHUB_PAT leaked into the child env: '%1'").arg(content)));
	QVERIFY2(content.contains(QStringLiteral("%AWS_SECRET_ACCESS_KEY%-%GITHUB_PAT%")),
			 qPrintable(QStringLiteral("expected the literal unexpanded vars, got: '%1'").arg(content)));

	// adoptStdHandles must make the child's console output capturable again (this exact
	// check guards the std-handle fix in the AppContainer launch):
	QString echoOut;
	QCOMPARE(runWinSandboxedCmd(policy, QStringLiteral("echo MARKER-STDHANDLES-FIX"), &echoOut), 0);
	QVERIFY2(echoOut.contains(QStringLiteral("MARKER-STDHANDLES-FIX")),
			 qPrintable(QStringLiteral("sandboxed child's stdout is lost: '%1'").arg(echoOut.trimmed())));
}

#endif // _WIN32

QTEST_MAIN(TestSandbox)
#include "testsandbox.moc"
