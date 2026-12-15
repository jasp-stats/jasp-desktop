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

#ifndef LINUX_SANDBOX_MANAGER_H
#define LINUX_SANDBOX_MANAGER_H

#include "enginesandbox.h"

#include <linux/filter.h>

#include <cstdint>
#include <memory>
#include <string>
#include <vector>

struct LinuxLandlockRule
{
	std::string path;
	uint64_t    access = 0;
	bool        isDir  = true;
};

struct PreparedLinuxSandbox
{
	int                            abi       = 0;
	uint64_t                       handledFs = 0;
	uint64_t                       scoped    = 0;
	std::vector<LinuxLandlockRule> rules;
	std::vector<sock_filter>       seccomp;
};

class LinuxSandboxManager
{
public:
	/// Probes kernel Landlock ABI version (0 if unavailable).
	static int landlockAbiVersion();

	/// Probes the full Linux Landlock + seccomp-bpf path by executing /usr/bin/true under the modifier.
	static SandboxStatus probe();

	/// Prepares all canonicalized Landlock rules and seccomp-BPF instructions in the parent process.
	/// Exposed so unit tests can inspect rule invariants without spawning a child process.
	static std::shared_ptr<PreparedLinuxSandbox> prepareSandbox(const SandboxPolicy & policy,
																int abiOverride = -1);

	/// Configures QProcess::setChildProcessModifier with the prepared sandbox, starts engineExe,
	/// and applies best-effort oom_score_adj = 500 on the spawned PID.
	static bool launchSandboxedEngine(QProcess * engineProcess,
									  const QString & engineExe,
									  const QStringList & args,
									  const SandboxPolicy & policy);

private:
	LinuxSandboxManager() = delete;
};

#endif // LINUX_SANDBOX_MANAGER_H

#endif // __linux__
