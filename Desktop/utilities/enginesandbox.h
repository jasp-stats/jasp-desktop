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

#ifndef ENGINE_SANDBOX_H
#define ENGINE_SANDBOX_H

#include <QProcess>
#include <QProcessEnvironment>
#include <QString>
#include <QStringList>

enum class SandboxMode
{
	Required,    // Production default when engineSandbox preference is enabled
	BestEffort,  // Optional override (JASP_ENGINE_SANDBOX=auto): degrade with warning
	Disabled     // Preference off, --container=off, or JASP_ENGINE_SANDBOX=off
};

enum class SandboxState
{
	Active,
	Degraded,
	Disabled
};

struct SandboxStatus
{
	SandboxState state = SandboxState::Disabled;
	QString      backend;   // "linux_landlock_seccomp" | "windows_appcontainer" | "macos_seatbelt" | "none"
	QStringList  enforced;  // e.g. {"fs_allowlist", "net_deny", "ipc_scope", "signal_scope"}
	QString      reason;    // Human-readable explanation when state != Active

	QString stateString() const;
	QString summaryString() const;
};

struct EngineScratch
{
	QString rootDir;
	QString tmpDir;
	QString homeDir;
};

struct SandboxPolicy
{
	QString             rHome;
	QStringList         roPaths;
	QStringList         rwPaths;
	QStringList         rwFiles;     // Exact RW files (Linux /dev/shm Boost IPC segments)
	QStringList         execPaths;   // Additional exec prefixes / binaries (macOS process-exec)
	bool                allowNetwork = false;
	QString             runnerTmp;
	QString             runnerHome;
	QString             cwd;
	QProcessEnvironment cleanEnv;
};

class EngineSandbox
{
public:
	/// Determines effective sandbox mode from JASP_ENGINE_SANDBOX env override or PreferencesModel.
	static SandboxMode effectiveMode();

	/// Probes the OS sandbox backend once per process, caches the status, cleans up orphaned
	/// engine_rtmp directories, pushes status to PreferencesModel, and warns once on Degraded.
	static SandboxStatus probeOnce();

	/// Returns the cached status (calls probeOnce() if not yet probed).
	static SandboxStatus currentStatus();

	/// Resets cached probe/warning state (intended for unit tests only).
	static void resetStateForTests();

	/// Allocates a private per-engine scratch tree:
	///   <Dirs::tempDir()>/engine_rtmp/e-<desktop_pid>-<channel>-<seq>/{tmp,home}
	static EngineScratch allocEngineScratch(int channel);

	/// Associates an allocated scratch root with a QProcess so it is removed automatically when
	/// the process exits or is destroyed (unless JASP_KEEP_RUNNER_TMP=1).
	static void trackScratchForProcess(QProcess * proc, const QString & scratchRoot);

	/// Immediately removes and untracks any scratch directory associated with proc.
	static void releaseScratchForProcess(QProcess * proc);

	/// Removes orphaned engine_rtmp/e-<dead_pid>-* directories left behind by crashed JASP runs.
	static void cleanupOrphanedScratch();

	/// Builds the confinement policy (RO/RW paths, Linux /dev/shm IPC files, scrubbed environment)
	/// for a non-privileged JASPEngine on the given channel.
	static SandboxPolicy buildPolicyForEngine(int channel, const QString & engineExe, const EngineScratch & scratch);

	/// Launches engineExe inside the OS sandbox (when !privileged and sandbox is active).
	/// Returns true if the process was started under the sandbox, false if the caller should
	/// start engineExe unsandboxed (privileged, disabled, or user opted to continue degraded).
	static bool launchSandboxedEngine(QProcess * engineProcess,
									  int channel,
									  const QString & engineExe,
									  const QStringList & args,
									  bool privileged,
									  EngineScratch * outScratch = nullptr);

	// -------------------------------------------------------------------------
	// Pure cross-platform helpers (compiled & unit-tested on all three OSes)
	// -------------------------------------------------------------------------

	/// Computes the Windows AppContainer SID string S-1-15-2-<7 little-endian uint32s>
	/// from SHA-256(UTF-16LE(lowercase(containerName))). Matches WindowsAppSDK#787 fallback.
	static QString deriveAppContainerSidString(const QString & containerName);

	/// Escapes backslashes and double quotes for interpolation inside macOS SBPL string literals.
	static QString escapeSbplString(const QString & raw);

	/// Renders the strict (deny default) macOS Seatbelt SBPL profile for a sandboxed engine.
	static QString renderMacSeatbeltProfile(const SandboxPolicy & policy,
											const QString & engineExe,
											const QStringList & extraExecLiterals = {});

	/// Canonicalizes a path if it exists on disk, otherwise returns its cleaned absolute path.
	static QString canonicalOrAbsolutePath(const QString & path);

	/// Upper bound on the number of RUNPATH-derived directories added to a policy.
	static constexpr int kMaxRunPathDirs = 256;

	/// Scans the given root trees (recursively, ELF shared objects only) and derives the
	/// directories named in their DT_RUNPATH / DT_RPATH as extra read-only policy entries.
	/// Bundled module / R-home .so files legitimately carry build-time RUNPATHs to dependency
	/// prefixes outside every static allow-list entry (e.g. a JAGS built under a CI prefix);
	/// without these the engine's dlopen of such libraries fails with EACCES under the
	/// Landlock fs allow-list.
	///
	/// Trust boundary: only pass roots that are ALREADY allow-listed and whose content is
	/// developer/platform-controlled (bundled modules dir, R home) — never user-supplied
	/// trees, because derivation would then let external input extend the allow-list.
	/// Derivation itself never expands ld.so tokens ($ORIGIN et al., so "../.." chains cannot
	/// escape), never yields "/" or dirs under /home /root /tmp /var/tmp /proc /dev /sys /run,
	/// skips symlinks and unparseable files, de-duplicates and caps at kMaxRunPathDirs.
	static QStringList collectRunPathDirs(const QStringList & roots);

private:
	EngineSandbox() = delete;
};

#endif // ENGINE_SANDBOX_H
