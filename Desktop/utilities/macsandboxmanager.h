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

#ifndef MAC_SANDBOX_MAN_H
#define MAC_SANDBOX_MAN_H

#include "enginesandbox.h"

class MacSandboxManager
{
public: // Keep all macOS Seatbelt details inside macsandboxmanager.cpp!

	/// Probes strict (deny default) Seatbelt confinement once by running /usr/bin/true under
	/// the rendered strict SBPL profile.
	static SandboxStatus probe();

	/// Writes the rendered strict (deny default) SBPL profile to <runnerTmp>/sandbox.sb (0600)
	/// and launches engineExe wrapped in /usr/bin/sandbox-exec -f <profile> -- <engineExe> <args>.
	static bool launchSandboxedEngine(QProcess * engineProcess,
									  const QString & engineExe,
									  const QStringList & args,
									  const SandboxPolicy & policy);

private:
	MacSandboxManager() = delete;
};

#endif // MAC_SANDBOX_MAN_H

#endif // __APPLE__
