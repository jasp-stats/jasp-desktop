# Windows sandbox, EFS and the save crash

**Status:** Phases 0 and 1 are implemented; Phases 2–4 are open. One gap in Phase 1 remains: the
final `printSnapshotContents` walk in `Desktop/data/exporters/jaspexporter.cpp` can still throw
(its `directory_entry::is_regular_file()`/`is_directory()` calls use the throwing overloads).
**Origin:** [jasp-issues#4566](https://github.com/jasp-stats/jasp-issues/issues/4566) "JASP crashed with WindowsApp EFS"
**Related:** #3562 (Security Sandbox Failure loop), #4523, #4548 (engine crashed on save), #4586 (module load failures)

For the module-loading failures (#4586) a separate fix avoids the junction farm on the engine's read
path: see [`windows-binary-pkgs-libpaths.md`](windows-binary-pkgs-libpaths.md).

## Background

On Windows the R engine runs in an AppContainer: `WinContainerManager::launchSandboxedEngine`
(`Desktop/utilities/wincontainermanager.cpp`, called from `Desktop/engine/enginesync.cpp`) creates
the custom profile `_JASP_JASPENGINE_V1`, grants it access to the temp dir, app data,
`Documents\JASP_Sandbox`, the user modules dir and the install dir, and checks that access with
`Desktop/container_permission_checker`. The desktop process (MSIX) runs full-trust with package
identity; the engine has a low-integrity token and no package identity.

EFS is a third gate besides the DACL and the integrity level: it works with keys, not access
lists, so no ACL grant can fix an EFS failure. Two kinds matter:

- **Classic EFS**, which a user turns on (Windows Pro/Enterprise editions). `Documents\JASP_Sandbox`
  can inherit it from `Documents`.
- **"Application Protected" EFS** (Windows 11 24H2/25H2 era): Windows itself encrypts MSIX package
  files (the install dir under `WindowsApps` and parts of `%LOCALAPPDATA%\Packages\<family>\LocalCache`),
  also on unmanaged personal machines. For such sources `CopyFile` fails ("The specified file could
  not be encrypted", `ERROR_ENCRYPTION_FAILED`) while plain read and write work. That is why
  everything worked until *Save As*.

The crash itself: *Save As* calls `JASPExporter::createSnapshot()`, which copied the whole session
dir (inside `LocalCache` on MSIX) with `std::filesystem::copy`, i.e. `CopyFile`. On any copy error it
threw, and the call site in `MainWindow::fileEventRequestHandler` had no try/catch, so EFS, a locked
file, antivirus or a full disk all ended in `std::terminate`. This affected every installer, not
only MSIX.

External reports of the same `CopyFile` behaviour: [openai/codex#46582](https://github.com/openai/codex/issues/46582),
[openai/codex#34764](https://github.com/openai/codex/issues/34764),
[anthropics/claude-code#83703](https://github.com/anthropics/claude-code/issues/83703).

## Implemented: Phase 0 (diagnostics)

- `Desktop/container_permission_checker/main.cpp` does real I/O instead of a metadata check:
  `-r` enumerates and reads a file, `-rw` also creates, writes, reads back and deletes a probe file.
  The exit code packs `(stage << 24) | (pathIndex << 16) | GetLastError()`: the sandboxed spawn
  does not inherit handles (`inheritHandles = false`), so there is no stderr to read.
- `checkIfAccessible` in `wincontainermanager.cpp` takes a `ProbeMode` (`ReadWrite` for the granted
  dirs, `ReadOnly` for the install dir), decodes failures into the log, and treats a timeout (5 s)
  or crash of the checker as a failure.
- Every engine launch logs any granted path that has `FILE_ATTRIBUTE_ENCRYPTED` (the "EFS check"
  lines in `launchSandboxedEngine`).
- Still open (0.4): get the WER faulting module and `cipher /c` output from the #4566 reporter.

## Implemented: Phase 1 (no more crash on save)

- `Utils::copyFileStreamed` (`Common/utils.{h,cpp}`) copies with streams, which works where
  `CopyFile` fails on Application Protected sources.
- `JASPExporter::createSnapshot` (`Desktop/data/exporters/jaspexporter.{h,cpp}`) no longer throws
  on copy errors (but see the `printSnapshotContents` gap above): it returns `false` with an error
  message when the snapshot dir cannot be created or copying the database fails, and logs and
  skips other files that fail to copy. A session dir without a database is only logged.
- The call site in `MainWindow::fileEventRequestHandler` (`Desktop/mainwindow.cpp`) reports a failed
  snapshot with `event->setComplete(false, …)` instead of crashing.
- `JASPExporter::saveDataSet` removes the snapshot dir on every exit path (`ScopedSnapshotCleanup`).
- The image save handlers (`_analysisSaveImageHandler`, `analysisImageSavedHandler` in
  `mainwindow.cpp`) also use `copyFileStreamed`.

## Experiment results (2026-09-30)

Recorded by the developers during the work, with the proof-of-concept package in
[`Tools/windows/efspoc/`](../../Tools/windows/efspoc/README.md); not something the source code can
confirm:

- With classic user EFS on `JASP_Sandbox`, the engine in its AppContainer still read and wrote
  there: classic EFS decrypts per user, so the container SID does not matter to it.
- Application Protected encryption was reproduced locally. Against it, the engine read and wrote
  the encrypted `LocalCache` both in the custom container and under the package SID, while
  `CopyFile` from the encrypted source failed and stream copying worked. So Phase 1 alone fixes
  the observed *Save As* crash on such machines.
- Running the engine under the package-family AppContainer SID works: the SID can be derived by
  hand (SHA-256 of the lower-cased family name, read as 7 little-endian DWORDs), because
  `DeriveAppContainerSidFromAppContainerName` returns a null SID for the caller's own family
  ([WindowsAppSDK#787](https://github.com/microsoft/ProjectReunion/issues/787)); spawning needs
  `CreateAppContainerProfile` for the family first; the `WIN://SYSAPPID` claims survive into the
  child.

These results make Phase 2 and Phase 3 optional (defensive) rather than required fixes.

## Open: Phases 2–4

### Phase 2 — classic EFS on `Documents\JASP_Sandbox`

At every launch, before the log is opened: if `sandboxedDocuments()` (or `Logs`/`Clipboard` in it)
is encrypted, `DecryptFile()` JASP's own subtree (ask before touching files the user put there,
skip locked files). If it stays encrypted, fall back to the existing "Security Sandbox Failure"
path. Also add `sandboxedDocuments()` to the final fatal check in `launchSandboxedEngine`.
`DecryptFile` works only if the current user's certificate can decrypt the file. Never decrypt
anything under `WindowsApps` or `Packages`: Windows then refuses the files as "not encrypted as
expected".

### Phase 3 — MSIX: the engine runs under the package identity

On MSIX builds, launch the engine with the package-family AppContainer SID instead of
`_JASP_JASPENGINE_V1`:

1. `GetCurrentPackageFamilyName`, then `DeriveAppContainerSidFromAppContainerName`; on failure or a
   null SID, derive it by hand (CNG SHA-256, as above). Log whether the SID appears in the DACL of
   `%LOCALAPPDATA%\Packages\<family>\`.
2. Register the profile with `CreateAppContainerProfile(familyName, …)`, then spawn as today;
   keep the custom profile as the fallback for MSI/ZIP/dev builds and failed derivations.
3. Once that works, test on MSIX whether the temp/app-data grants and `grantAccessToExeDir` can go
   (the `JASP_Sandbox` grant stays), each removal checked with the Phase 0 checker. That would also
   remove the slow "preparing sandbox" step on MSIX.
4. Check that the sandbox is still intact under the package SID: the engine token has low
   integrity and no capabilities, outbound network access fails, reading a user file in
   `Documents` outside `JASP_Sandbox` fails, and desktop–engine IPC still works. The EFSPoC tests
   identity, `LocalCache` I/O and reading the install tree only, not these.

Remaining before end-to-end proof: install JASP's own MSIX on a machine with Application Protected
encryption and run the real engine through this launch branch. If an engine under the package SID
cannot read the encrypted tree, plan B is to move the engine's working files out of it or to
broker its I/O through the desktop (Phase 4).

### Phase 4 — optional hardening

- On MSI/ZIP, grant the install dir to the engine's own AppContainer SID instead of
  `ALL APPLICATION PACKAGES`.
- Send engine logs over IPC, so the engine needs no write access to `JASP_Sandbox\Logs`.
- Cache `checkIfAccessible` results per session instead of per engine launch.

## What not to do

- Do not try to fix EFS with ACLs; no granted SID unwraps a key. The levers are identity (Phase 3),
  location, or who does the I/O (broker).
- Do not decrypt anything outside the `JASP_Sandbox` subtree.
- Do not remove the custom-profile path.
