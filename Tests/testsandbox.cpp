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
#include <QTcpServer>
#include <QTemporaryDir>
#include <QUdpSocket>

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

#ifdef __linux__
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

} // namespace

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

} // namespace

void TestSandbox::testWindowsLiveFilesystemConfinement()
{
	QTemporaryDir base;
	QVERIFY(base.isValid());

	const QString roDir      = QDir::toNativeSeparators(base.filePath(QStringLiteral("ro_mod")));
	const QString rwDir      = QDir::toNativeSeparators(base.filePath(QStringLiteral("rw_work")));
	const QString outsideDir = QDir::toNativeSeparators(base.filePath(QStringLiteral("secret_outside")));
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

	SandboxPolicy policy;
	policy.roPaths    = { roDir };
	policy.rwPaths    = { rwDir };
	policy.runnerTmp  = rwDir;
	policy.runnerHome = rwDir;
	policy.cwd        = rwDir;

	// 1. Outside canary read MUST FAIL (cmd /C type)
	QString out;
	int rc = runWinSandboxedCmd(policy, QStringLiteral("type \"%1\\canary.txt\"").arg(outsideDir), &out);
	QVERIFY2(rc != 0, "AppContainer child must not read outside canary");
	QVERIFY(!out.contains(QStringLiteral("TOP-SECRET-CANARY")));

	// 2. Outside write MUST FAIL
	const QString outsideWrite = outsideDir + QStringLiteral("\\pwned.txt");
	rc = runWinSandboxedCmd(policy, QStringLiteral("echo pwned > \"%1\"").arg(outsideWrite));
	QVERIFY(rc != 0);
	QVERIFY(!QFile::exists(outsideWrite));

	// 3. RO dir read SUCCEEDS; RO dir write MUST FAIL
	out.clear();
	rc = runWinSandboxedCmd(policy, QStringLiteral("type \"%1\\data.txt\"").arg(roDir), &out);
	QCOMPARE(rc, 0);
	QCOMPARE(out.trimmed(), QStringLiteral("ro-content"));

	const QString roWrite = roDir + QStringLiteral("\\tamper.txt");
	rc = runWinSandboxedCmd(policy, QStringLiteral("echo tamper > \"%1\"").arg(roWrite));
	QVERIFY(rc != 0);
	QVERIFY(!QFile::exists(roWrite));

	// 4. RW dir write + readback SUCCEEDS
	out.clear();
	const QString rwFile = rwDir + QStringLiteral("\\ok.txt");
	rc = runWinSandboxedCmd(policy, QStringLiteral("echo hello-rw> \"%1\" && type \"%1\"").arg(rwFile), &out);
	QCOMPARE(rc, 0);
	QCOMPARE(out.trimmed(), QStringLiteral("hello-rw"));
}

void TestSandbox::testWindowsLiveNetworkExfiltrationBlocked()
{
	QTemporaryDir rwDir;
	QVERIFY(rwDir.isValid());

	QTcpServer tcpServer;
	QVERIFY(tcpServer.listen(QHostAddress::LocalHost, 0));
	const quint16 tcpPort = tcpServer.serverPort();
	int tcpConnections = 0;
	QObject::connect(&tcpServer, &QTcpServer::newConnection, [&]() { ++tcpConnections; });

	SandboxPolicy policy;
	policy.allowNetwork = false;
	policy.rwPaths      = { rwDir.path() };
	policy.runnerTmp    = rwDir.path();
	policy.runnerHome   = rwDir.path();
	policy.cwd          = rwDir.path();

	// curl.exe ships in C:\Windows\System32 on Windows 10/11 and must be blocked by zero-capability AppContainer
	const int rc = runWinSandboxedCmd(policy, QStringLiteral("curl.exe -s --max-time 2 http://127.0.0.1:%1/").arg(tcpPort));
	QCoreApplication::processEvents();
	QVERIFY2(rc != 0, "AppContainer child must not reach localhost TCP");
	QCOMPARE(tcpConnections, 0);
}

void TestSandbox::testWindowsLiveEnvSecretScrubbing()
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
	const int rc = runWinSandboxedCmd(policy, QStringLiteral("echo [%AWS_SECRET_ACCESS_KEY%|%GITHUB_PAT%]"), &out);
	QCOMPARE(rc, 0);
	QCOMPARE(out.trimmed(), QStringLiteral("[%AWS_SECRET_ACCESS_KEY%|%GITHUB_PAT%]"));
}

#endif // _WIN32

QTEST_MAIN(TestSandbox)
#include "testsandbox.moc"
