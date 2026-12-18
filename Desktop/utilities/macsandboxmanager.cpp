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

#ifdef __APPLE__

#include "macsandboxmanager.h"
#include "log.h"
#include "qutils.h"

#include <QDir>
#include <QFile>
#include <QTemporaryDir>

#include <sys/stat.h>

SandboxStatus MacSandboxManager::probe()
{
	QTemporaryDir tmpDir;
	if (!tmpDir.isValid())
	{
		return {
			SandboxState::Degraded,
			QStringLiteral("macos_seatbelt"),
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

	const QString profile = EngineSandbox::renderMacSeatbeltProfile(
		policy,
		QString(),
		{ QStringLiteral("/usr/bin/true") });

	QProcess probeProc;
	probeProc.setWorkingDirectory(tmpDir.path());
	probeProc.start(
		QStringLiteral("/usr/bin/sandbox-exec"),
		{ QStringLiteral("-p"), profile, QStringLiteral("--"), QStringLiteral("/usr/bin/true") });

	if (!probeProc.waitForFinished(5000))
	{
		probeProc.kill();
		probeProc.waitForFinished(1000);
		return {
			SandboxState::Degraded,
			QStringLiteral("macos_seatbelt"),
			{},
			QStringLiteral("Seatbelt probe timed out: %1").arg(probeProc.errorString())
		};
	}

	const bool ok = (probeProc.exitStatus() == QProcess::NormalExit && probeProc.exitCode() == 0);
	if (!ok)
	{
		const QString errOut = QString::fromUtf8(probeProc.readAllStandardError()).trimmed();
		return {
			SandboxState::Degraded,
			QStringLiteral("macos_seatbelt"),
			{},
			QStringLiteral("Seatbelt probe failed (exitStatus=%1, exitCode=%2, stderr=%3)")
				.arg(probeProc.exitStatus() == QProcess::NormalExit ? QStringLiteral("normal") : QStringLiteral("crash"))
				.arg(probeProc.exitCode())
				.arg(errOut.isEmpty() ? probeProc.errorString() : errOut)
		};
	}

	return {
		SandboxState::Active,
		QStringLiteral("macos_seatbelt"),
		{ QStringLiteral("fs_allowlist"), QStringLiteral("net_deny"), QStringLiteral("ipc_scope"), QStringLiteral("signal_scope") },
		QString()
	};
}

bool MacSandboxManager::launchSandboxedEngine(QProcess * engineProcess,
											  const QString & engineExe,
											  const QStringList & args,
											  const SandboxPolicy & policy)
{
	if (!engineProcess || policy.runnerTmp.isEmpty())
		return false;

	const QString profileText = EngineSandbox::renderMacSeatbeltProfile(policy, engineExe);
	const QString profilePath = QDir(policy.runnerTmp).absoluteFilePath(QStringLiteral("sandbox.sb"));

	{
		QFile f(profilePath);
		if (!f.open(QIODevice::WriteOnly | QIODevice::Truncate))
		{
			Log::log() << "MacSandboxManager: failed to write Seatbelt profile '" << fq(profilePath)
					   << "': " << fq(f.errorString()) << std::endl;
			return false;
		}
		f.write(profileText.toUtf8());
		f.close();
		::chmod(profilePath.toLocal8Bit().constData(), 0600);
	}

	QStringList sandboxArgs;
	sandboxArgs << QStringLiteral("-f") << profilePath << QStringLiteral("--") << engineExe << args;

	engineProcess->start(QStringLiteral("/usr/bin/sandbox-exec"), sandboxArgs);
	if (engineProcess->state() == QProcess::NotRunning && !engineProcess->waitForStarted(5000))
	{
		Log::log() << "MacSandboxManager: failed to start sandbox-exec for '" << fq(engineExe)
				   << "': " << fq(engineProcess->errorString()) << std::endl;
		return false;
	}

	Log::log() << "JASPEngine macOS strict Seatbelt containment set! (profile=" << fq(profilePath) << ")" << std::endl;
	return true;
}

#endif // __APPLE__
