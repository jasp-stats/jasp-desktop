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

#ifdef _WIN32

#ifndef WINCONTAINER_MAN_H
#define WINCONTAINER_MAN_H

#include "enginesandbox.h"

class WinContainerManager
{
public: // Keep all Win32 headers strictly inside wincontainermanager.cpp!

	/// Resolves the AppContainer identity (MSIX package family or unpackaged _JASP_JASPENGINE_V1),
	/// ensures minimum required ACLs, and runs ContainerFilePermissionChecker once.
	static SandboxStatus probe();

	/// Applies cached narrow RO/RW NTFS ACLs from policy, launches engineExe inside the zero-capability
	/// AppContainer (with WinSta0\Default fix and CREATE_NO_WINDOW), and assigns the child to the
	/// KILL_ON_JOB_CLOSE Job Object.
	static bool launchSandboxedEngine(QProcess * engineProcess,
									  const QString & engineExe,
									  const QStringList & args,
									  const SandboxPolicy & policy);

private:
	WinContainerManager() = delete;
};

#endif // WINCONTAINER_MAN_H

#endif // _WIN32
