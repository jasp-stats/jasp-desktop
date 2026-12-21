# JASP Desktop — Agent Guide

## Build

```bash
cmake -GNinja -S . -B build -DBUILD_TESTS=ON
cmake --build build --target CommonData    # library target only
cmake --build build                        # everything (slow)
cmake --build build --target JASP          # desktop app only
```

Add `-DINSTALL_R_MODULES=OFF` to skip building R modules (much faster build, but analyses won't run). The option that builds the tests is `BUILD_TESTS` (there is no `JASP_TEST_BUILD`).

- Use the existing `build/` directory — it is already configured.
- CMake no longer globs: source/resource file lists are enumerated explicitly (sorted lexicographically, byte order — the same order `file(GLOB)` used to produce) in the `set()` lists of `Common`, `CommonData`, `QMLComponents`, `Desktop`, `Engine`, `SyntaxInterface`, `R-Interface` and `Tools/CMake/HelpGenerator.cmake`. When adding files, add them to the lists by hand (a header that is only `#include`d needs no list entry; new sources/resources do). Editing a CMakeLists triggers ninja's auto-reconfigure, so no manual `cmake build/` is needed.
- Generated files that are compiled/enumerated anyway: `Desktop/utilities/allhelp.{h,cpp}` (generated at configure time by `HelpGenerator.cmake`, git-tracked — regenerate + commit when `ALLHELP_FILES` changes) and `Desktop/gui/githubpat.h` (generated, gitignored, listed in `HEADER_FILES`). `QMLComponents/utilities/appdirs.h` is generated *after* the lists and deliberately not enumerated.
- `librt` is auto-detected and linked by `Tools/CMake/Libraries.cmake`.
- The xlsx importer needs the jasp-stats freexl fork (`2.0.99.cci.20261210` = `0c1f159`, the conan pin): a distro freexl 2.0.0 silently returns *nothing* for `inlineStr` cells (column names and text columns vanish) and misses builtin date/time numFmts 14/22/19. Ubuntu CI builds the fork into `/usr/local` (already preferred by the find); a dev box without conan/sudo uses `-DFREEXL_ROOT=<prefix>` — configure warns when the found freexl is older than 2.1.0. The `CurrencyDateTime` golden in `Tests/TestLibrary/excel` is the canary for a mislink.
- `testDataImport` auto-creates a missing golden from current behavior — deleting a golden and committing the resulting diff is the accepted re-baseline flow, but regenerating an *existing* golden means the import changed: triage against the file's raw content (xlsx: unzip and read the sheet XML) before committing, or you commit a regression as a "refresh".
- Engine binary lands in `build/Desktop/` alongside the `JASP` executable.

## Tests

Most test targets depend on `JASPDesktopLib` (cannot build independently); `JASPTestColumnEncoderContext` depends only on `Common`.

After any QML or UI-adjacent change, run `Tests/jaspSmoke.sh` (launches the app offscreen, waits for the main window's QML, fails on any load error). The QML test suite never instantiates `DataPanel.qml`, so a broken tab bar passes every QML test while the application cannot even start — that exact failure has happened. On this box Qt 6.12.1's xcb platform aborts under `xvfb-run` (seen with unit-test binaries too) — use `QT_QPA_PLATFORM=offscreen xvfb-run -a` for everything that does not need real windowing.

Test binaries embed the qrc at link time: after a QML change, relink the suite before running it (`cmake --build build --target JASPQuickTest`), or it silently tests the OLD embedded QML against the CURRENT on-disk test files. The signature is QML API errors for functions that DO exist in the tree — `Property 'X' of object Y is not a function`, `Cannot call method 'X' of undefined` — which masquerades as "stale tests" when the binary is what went stale. (Related grep trap: some types are *inline components* declared inside a consumer file, e.g. `component ColumnSelectList` / `component RecipeFilterBar` live in `DataSetWindow.qml`, so an API search scoped to `QMLComponents/` misses them — search the whole tree before concluding an API is gone.)

A full `/tmp` breaks the sqlite-based test fixtures with misleading `no such table: main.Columns` errors — redirect `TMPDIR` or clean `/tmp` before suspecting the code. The QML suite has load-sensitive async waits (the WebEngine tests' 1s JS callback, the validator debounce). On a loaded machine (check `uptime` — this is a shared 12-user host) those time out and 2–3 tests fail with wait/verify errors while the suite runs several times slower; bump the waits temporarily to confirm before suspecting the code.

```bash
cmake --build build --target JASPTest
xvfb-run build/Tests/JASPTest                           # run all (needs xvfb)
xvfb-run build/Tests/JASPTest testSyncerStartStopFileSyncing  # single test by name
ctest -R testDataImport --output-on-failure             # or via ctest
```

Test names (use `-functions` on binary to list all). There are FOURTEEN test executables (the `qt_add_executable` targets in `Tests/CMakeLists.txt`) — verify against ALL of them:
- `JASPTest` — data import + syncer tests (slots in `Tests/testall.{h,cpp}`); also hosts the CLI sync-chain tests (`testCliSyncExportChain*`, `testCliSyncExportWaitsForAnalysesToSettle`), which construct a real `MainWindow` in backendless mode, without QML UI or R engines (set `JASP_TEST_BACKENDLESS=1` / see `_newMainWindowWithExitSpy` in Tests/testall.cpp)
- `JASPTestEditing` — the data-editing regression suite (slots in `Tests/testediting.{h,cpp}`): drives a real `MainWindow` backendless (like `JASPTest`'s CLI tests) WITH the QML data view, and pins that every editing action becomes visible and survives undo/redo
- `JASPTestParsedArgs` — command-line argument parsing (depends on `JASPDesktopLib`); PRO-only flags are exercised in both modes via `AppInfo::setProMode`, no PRO build required
- `JASPTestEngine` — engine integration tests
- `JASPTestDebugData`, `JASPTestCsvPrev`, `JASPTestDbMigration`, `JASPQuickTest`
- `JASPTestColumnEncoderContext` — encoder indirection/extra-encodings (depends only on `Common`, unlike the others)
- `JASPTestEngineImages` — resizes a plot on an engine that never ran an analysis (as after loading a .jasp file) and checks the decoded axis title; needs jaspBase and jaspGraphs from the installed jaspDescriptives module (or `JASP_TEST_MODULE_LIB`) and skips without them
- `JASPTestBatchResult`, `JASPTestBatchInputsModel` — batch-mode result handling and the File > Batch inputs model (GUI-less)
- `JASPTestJsonDiff` — the JSON comparison helpers in `jsonutilities.h`; despite "GUI-less", it still needs `QT_QPA_PLATFORM=offscreen xvfb-run -a` on this box (QApplication aborts fatally in `createEventDispatcher` without a display, empty log)
- `JASPTestSandbox` — sandbox-isolation invariants (20 slots, incl. live Linux escape tests); `QTEST_MAIN` → needs `xvfb-run` like the rest. It is in ctest (`testSandbox`) but NOT in the CI run lists yet

Known-stale failure to NOT chase: `testDataImport` (CSV+TSV data-driven) fails on its hardcoded golden-JSON comparison because trailing spaces are no longer trimmed; it fails on a clean checkout too. (Branch history: before the upstream rebase that brought in the trimming change, the two `testDataImport` CSV/TSV hardcoded-json failures long reported as pre-existing on this branch did not reproduce in a recent full run — 109 passed / 0 failed.)

`JASPTestDebugData` and `JASPTestEngine` abort *intermittently* (roughly 1 run in 2-3): core dump with a completely empty log, i.e. before the first test prints. Seen on clean HEAD builds as well, so rerun the binary before concluding your change broke it.

To build and run everything in one go (Linux; on macOS drop `xvfb-run`, `QT_QPA_PLATFORM=offscreen` suffices):

```bash
cmake --build build --target JASPEngine JASPTest JASPTestEditing JASPTestParsedArgs JASPTestEngine JASPTestEngineImages JASPTestDebugData JASPTestCsvPrev JASPTestDbMigration JASPQuickTest JASPTestColumnEncoderContext JASPTestBatchResult JASPTestBatchInputsModel JASPTestJsonDiff JASPTestSandbox
xvfb-run build/Tests/JASPTest
xvfb-run build/Tests/JASPTestEditing
xvfb-run build/Tests/JASPTestParsedArgs
xvfb-run build/Tests/JASPTestEngine
xvfb-run build/Tests/JASPTestEngineImages
xvfb-run build/Tests/JASPTestDebugData
xvfb-run build/Tests/JASPTestCsvPrev
xvfb-run build/Tests/JASPTestDbMigration
QT_QPA_PLATFORM=offscreen xvfb-run build/Tests/JASPQuickTest
xvfb-run build/Tests/JASPTestColumnEncoderContext
build/Tests/JASPTestBatchResult
build/Tests/JASPTestBatchInputsModel
xvfb-run build/Tests/JASPTestJsonDiff
xvfb-run build/Tests/JASPTestSandbox
```

Building the plain `all` target with `BUILD_TESTS=ON` also builds every test executable.

PRO-only behaviour (batch data sync/export CLI) is a *runtime* flag now: `AppInfo::proMode()`, defaulting to the compile-time `PRO` CMake option and overridable with `AppInfo::setProMode()` (used by `JASPTestParsedArgs`). The remaining `#ifdef PRO`/`#ifndef PRO` blocks are compile-time, and not only branding: only PRO builds have the File > Batch page (`resourcebuttons.cpp`) and OIDC sign-in for the AI assistant (`aiBridge.cpp`, `auth/browsertokenprovider.*`, `aiconfigmodel.cpp`); only community builds have the OSF pane (`resourcebuttons.cpp`) and the Community button (`actionbuttons.cpp`); and the Contact window differs (`mainwindow.cpp`). `git grep -n "ifn\?def PRO\b"` lists them.

For most tests on Linux, use `xvfb-run` (or combine `QT_QPA_PLATFORM=offscreen` with `xvfb-run`). `JASPQuickTest` requires both: `QT_QPA_PLATFORM=offscreen xvfb-run build/Tests/JASPQuickTest`. The test library is at `Tests/TestLibrary/`.

With `BUILD_TESTS=ON`, `gateSmoke`/`fuzzSmoke` (RPC-driven smokes from `Tests/gatetest/`, need a built `JASP` + the `Tests/gatetest/jasp-mcp` submodule, no xvfb) are also in ctest; the full `gateTest` sweep is opt-in via `-DBUILD_GATETEST=ON`. See `Tests/gatetest/README.md`.

Inside a QML `TestCase` (the `Tests/qmlTests/tst_*.qml` files) functions run in **alphabetical order**, not declaration order — a test that leaves a form/selection mutated breaks the ones that sort after it. Restore state (a `try { ... } finally { ... }` around mutating calls works) or assert against a value captured before the mutation instead of what an earlier test happened to leave behind.

## Library architecture (dependency order)

```
Common → CommonData → QMLComponents → JASPEngine / JASPDesktopLib → JASP
```

| Library | Type | Description |
|---|---|---|
| `Common` | static | Shared utilities, `ColumnEncoder`, logging, JSON |
| `CommonData` | static | Data layer: `DataSet`, `Workspace`, `Column`, `Filter`, SQLite, R bridge |
| `QMLComponents` | static QML module | QML controls, URI `JASP.Controls` |
| `Desktop/JASPDesktopLib` | static | Desktop UI logic |
| `Engine/JASPEngine` | exec | R engine process |
| `SyntaxInterface` | shared | jaspSyntax R bridge lib |

## Key classes

- `DataSet` — owns columns, filters, `ColumnEncoder`, `DataSetSyncer`
- `Workspace` — owns map of datasets, manages shown/filter state
- `DataSetSyncer` — per-dataset file watcher + DB interval syncer (created in `DataSet` ctor)
- `DatabaseConnectionInfo` — DB interval polling timer (owned by `DataSetSyncer`)
- `DataSetPackage` — singleton desktop wrapper around Workspace

**Column-name encoding architecture:** each `DataSet` owns a canonical *mint* encoder (`name → (index, type)` + reverse, `columnencoder.cpp`); every `Filter` owns a thin non-owning *view* over it that composes its own `JASPColumn_D<dsId>_F<filterId>_<i>_Encoded` prefix — encoding always goes through an explicit filter view (or the analysis' merged view over its selection hosts), never a process-global "current" encoder. Decoding goes through ONE process-global strict table (`ColumnEncoder::decode`), written only by `rebuildBlock()` (erase-then-write) and fed by the same mutation funnel in every process (desktop, engine, syntax bridge keep identical copies by deterministic minting); a token that is not in the table passes through raw. `ColumnEncoder::setCurrentEncoder` survives only as the documented legacy fallback for non-aware runs. `.meta` is generated at send time and never carries `dataSetId`/`filterId` — provenance rides the encoded names, and the transient `.filterIds` sidecar is stripped before R sees anything. User-facing qualified column references (`"Dataset"."Filter"."Column"("Type")`) are parsed/rendered C++-side by `Workspace::resolveQualifiedColumnRef`/`renderQualifiedColumnRef`; R never parses column tokens.
- `JaspRpcDispatcher`/`JaspRpcServer` (`Desktop/rpc/`) — the JSON-RPC/MCP surface the agent API and gate tests use; method specs live in `Resources/JASP_RPC.json`, server start is gated on `PreferencesModel::rpcServerEnabled()`
- `MainWindow` is NOT built in `main.cpp` — it's `new`ed inside `Application::init()`; `--rpcPort`/`--safeGraphics` style runtime overrides must be applied in `main()` before that

## Git notes

- No enforced prefix convention (`feature/`, `bugfix/` not used).
- Bot branches prefixed `bot` (e.g., `botDataSetSynch`, `botDev`).
- Base/PR branch: `development` on the upstream remote.

## Qt quirks

- Tests use `QApplication` (Widgets-based), need a display. Use `xvfb-run` on Linux; `QT_QPA_PLATFORM=offscreen` on macOS.
- **The qmltest harness is window-less and swallows `visible` writes**: items count as not-visible, so SplitView (and anything that lays out per-item visibility) skips them entirely — no layout ever applies, and a `Loader`'s height reads as its item's implicit size, which masquerades as a correct-looking layout result. SplitView/layout geometry cannot be asserted in `Tests/qmlTests/`; probe it with the standalone `qml6` runtime instead (it creates a real window) — that runtime swallows stdout too, so signal results via `Qt.exit(code)` and check `$?`.
- **A QML MouseArea drag dies when its item is hidden mid-delivery**: hiding (or unparenting) the grabber or an ancestor cancels the mouse grab, and the pooled item coming back does not restore it (`onReleased` never fires either). Anything that runs the full store/rebuild (`DataSetViewBase::calculateCellSizesAndClear` → `storeAllItems`) from inside a press/`onPositionChanged` handler must not touch the items the drag holds — column resize therefore updates layout in place (`resizeColumnLive`) during the drag and only reconciles on release. The same quirk applies to a press that *commits an edit* (commit → `dataChanged` → width change → full rebuild kills the drag it just started): while a press/drag is in flight the width-triggered rebuild defers to the release (`_pressActive`/`_rebuildQueuedForPress`).
- **QML ids do not resolve across file extraction**: an id used by a file's *outer* document (e.g. a `Shortcut` in DataTableView.qml referencing `dataFindInput` that lives in DataTableViewFind.qml) is an unresolved reference that only throws when the handler runs — never at load, easily untested. When extracting QML into its own file, route through the instantiation id (`dataFindContent.searchNow(...)`), not the inner ids.
- **A stale SortedData mapping is announced, not served**: between a structure change and its queued re-sort, `mapToSource`/`mapFromSource` serve the storage order, so the proxies above build their row mappings through that window. A rebuild that starts stale must emit the layout signals *even when the permutation came out identical* (the observers need the re-map); only a rebuild from a valid stamp with an unchanged permutation may stay silent (the churn-free scoped edit). `testPlainEditDoesNotChurnTheView` and `testSortedDeliveryOrderMatchesView` guard the two sides.
- Synthesized drag tests: `QTest::mouseMove` never moves with buttons held; send `QMouseEvent`s via `QCoreApplication::sendEvent` on the `QQuickWindow` instead (note Qt 6.12's ctor argument order: `type, local, global, button, buttons, modifiers`). See `sendWindowMouseEvent` in Tests/testediting.cpp.
- **A `QTRY_*` whose condition already holds pumps no events**: it checks first and only spins the event loop when false. To assert that *queued* work ran (a `Qt::QueuedConnection` handler, a `singleShot`), wait on a condition that is only true *after* the queued work (or use `QTest::qWait(1)`); waiting on "the item still exists" style conditions passes instantly against the stale state and the queued slot looks like it never fired.
- A fresh worktree build has no `build/Resources` (they are copied only by the `JASP` target's POST_BUILD): run `cmake -E copy_directory Resources build/Resources` before launching test binaries, or they abort with "Could not find *any* qm-files!".
- `PreferencesModel::prefs()` is still null inside the early `MainWindow` ctor (the model is constructed a few lines later in that same ctor); anything read there must be `this`-free (static `Settings`/static overrides only) — that is how the RPC server reads its host/port.
- `#ifdef NOT_IGNORING_SYNCHING` — never defined anywhere, dead code.
- `FileEvent::FileSyncData` — was dead/never existed, now added to enum.
- `DataSet::setDataFileAndTimeStamp` (overload) exists alongside `setDataFile` (single string).
- In a QML delegate, `modelData` only aliases a role value while the model exposes exactly ONE role (Qt 6): once a model grows several roles, bind the role explicitly (`model.display`) — with multiple roles `modelData` is the item (or undefined) and strings render empty. Repro tests must bind roles the same way.

## Gate test / fuzzer (`Tests/gatetest/`)

- `run_gatetest.sh` → gate test (every analysis, default options, via jasp-mcp MCP layer).
- `fuzztest.py` → schema-guided option fuzzer (optionMeta kinds: checkbox/combo/variables/number/integer/percent/string/array/table/factors/levels; chunks option names across runs so every field is mutated at least once, reports per-option coverage + "blind" options without meta, `--expected-modules` guards against silently unloaded modules).
- `gatecommon.py` → shared RPC harness (MCP-first with direct-JSON-RPC fallback), JASP process handling.
- JASP headless requires `-platform offscreen` (`-platform minimal`, used by `--hide`, crashes QtWebEngine's scene graph during blocking RPC waits). `--rpcPort=<n>` enables the RPC server at startup as a session-only runtime override (unlike `--safeGraphics` it is NOT persisted; see `PreferencesModel::setRuntimeRpcPort`).
- The fuzz/gate harness tolerates `validationError`/`rejected`/`fatalError` outcomes; crash/hang/wedge abort the run with a `.repro.json` (multiple repros get `-2`, `-3` suffixes). `-32603` internal errors and unexpected statuses are only counted as *suspicious* — they fail the run solely with `--strict`.
- RSS-watchdog kills are recorded as `rss-watchdog` (machine protection, deliberately NOT attributed to a mutation and without a repro); the watchdog survives restarts and keeps protecting the sweep.
- Run-level health fails the sweep even without a crash: nothing ran at all, a systemic `analysis_create` failure ratio (>10%), or a jasp-mcp layer that is connected but never serves a successful call.
- The `gateSmoke`/`fuzzSmoke`/`gateTest` ctest targets carry the `gatetest` label (`ctest -LE gatetest` to exclude them) and take the JASP binary from the `JASP_BIN` env var, which CMake sets to the configured build tree.
- `jaspTestModule` is always skipped (dev-only module).
- **Launch harness desktops with an isolated, pre-seeded HOME** (`XDG_CONFIG_HOME`/`XDG_DATA_HOME`): `--logToFile` is a *persistent* preference (it silently writes into the user's config and then all `Desktop:` output — including `jaspSmoke`'s ready marker — goes to the log file instead of stdout, so the smoke fails with "main window never finished loading" while the app is fine), killed instances leave autosaves that can stall the next start, and a fresh HOME blocks the `MainWindow` ctor on the modal update dialog before the RPC server comes up. Seed the isolated `JASP.conf` (note: **`.conf`**, not `.ini` — QSettings' default name on Linux) with `checkUpdates=false`, `checkUpdatesAskUser=false`, `onboardingCompleted=true`, `firstTime=false`, `instructionsShown=true`.
- **`Tests/gatetest/jasp-mcp` can vanish from a worktree** (branch operations leave it uninitialised): analyses then all run fine via direct JSON-RPC but the sweep fails the run-level health check ("jasp-mcp not connected"). Fix with `git submodule update --init Tests/gatetest/jasp-mcp` plus a venv reinstall.

## Debugging JASP desktop crashes — pitfalls learned the hard way

- **lldb batch mode ends supervision at the first stop.** Any breakpoint hit (or attach-SIGSTOP handling quirk) ends the `-k`-scripted session, leaving the target stopped/frozen. Do not use `break set -n abort` style name matching: it resolves to *all* matching symbols (e.g. `Analysis::abort`, hit constantly during fuzzing — 121 locations). Pin exact symbols per library, e.g. `break set -n exit -s libsystem_c.dylib` / `-n __abort_message -s libc++abi.dylib`, and prefer `QCoreApplication::exit` / `QGuiApplication::quit` for clean-exit tracing.
- **Silent clean `exit(0)` is a real death mode** for JASP: Qt's `quitOnLastWindowClosed` default (true) is never disabled, so anything that closes/destroys the main QML window exits the whole app with code 0 — no log output, no signal. The fuzzer's summary filters exit code 0 out (`finish()`), so a clean quit shows up only as "connection refused" transport errors. Check `jasp_proc.returncode` when chasing "process died" reports.
- Attaching lldb mid-run changes timing; crashes may become hangs or clean exits. Prefer launching JASP *under* lldb (`lldb --batch -o "process launch" ...`) and driving it from outside, and let the process run to death under supervision instead of attaching late. Note: lldb batch **attaching** ends supervision after the sourced script finishes — for guaranteed supervision, launch under lldb via a wrapper script (`exec lldb --batch -s script -- real-binary "$@"`) with `process launch` as the first script line and auto-continue breakpoint commands (`breakpoint command add N -o bt -o continue`), and check the *fuzzer's own output* for the real JASP pid (`grep "JASP pid"`); `pgrep -f rpcPort` can match stale leftovers from earlier runs.
- **DYLD_INSERT_LIBRARIES interposition of `exit`/`_exit` via `dlsym(RTLD_NEXT)` recurses into itself** (the interpose table redirects RTLD_NEXT back to the interposer) — stack-overflow SIGSEGVs that poison the experiment. Interpose with the raw `SYS_exit` syscall instead (see the pattern used while chasing the QV4 GC crash; keep the dylib out of the fuzzer's own process expectations — it inherits DYLD_* so its own exits get logged too).
- The mysterious clean-exit(0) fuzz deaths resolved into **multiple real crash modes**: EXC_BAD_ACCESS in `QV4::markDrain` (QtQml GC marking, use-after-free on the QML heap — worked around by `Desktop/utilities/qmlgcrescan.h`, see Tests/gatetest/README.md), plus one-off SIGBUS. Root cause found on Linux/Qt 6.12.0 (Docs/development/qv4-gc-crash.md): re-interning an *existing* identifier into a new `IdentifierHash` stores the key into that GC-root array **without a write barrier**, so when the previous holder hash died earlier in the same GC cycle the string is swept while the root keeps pointing at it (fixed locally with a one-barrier patch). A sibling defect in the same collector — the weak-values pass deciding keep-alive once per cycle, so QObjects rooted mid-cycle keep wrappers that get freed while in use (what `installQmlGcRescan` works around) — is fixed by a weak-pass re-run at `MarkReady`. Both patches verified against the standalone reproducer in `Docs/development/qt612-gc-repro/` (`intern`: SIGSEGV 3/3 unpatched, clean patched; `weak`: 25/25/25 missed wrappers unpatched, 0/0/0 patched). **NB: that does NOT mean the wedges are solved** — the reproducer is much smaller than the real app, and real fuzzing runs still wedge the desktop at roughly one wedge per ~10 runs on Linux/Qt 6.12.1 (e.g. 33 desktop wedges in one 288-run sweep). The Qt patches have not been proposed upstream yet; until then a wedge during a sweep is this known issue, not a new bug — `--restart-on-death` exists for exactly this. "Connection refused" transport errors usually mean the desktop process is already gone, but the GC bug has a **wedge variant**: the process stays alive with the listener open while its main thread is stuck in the GC traversal (requests time out), and only segfaults seconds later — if a transport error fires and `jasp_proc.poll()` is still `None`, keep checking instead of concluding the process died. `jasp_proc.returncode` tells the death mode (0 filtered by summaries, -6 SIGABRT, -10 SIGBUS, -11 SIGSEGV).
- The R engine processes detect parent death via heartbeat files (`temp/JASP-IPC-<pid>_heartbeat`); "no parent alive" in engine logs means the desktop process already died — check the *desktop* log and exit code.
- The IPC channel is a **single-slot mailbox** with a fixed-width id prefix (4 digits, `MsgIDWidth` in `CommonData/ipcchannel.cpp`). Overwrite is **latest-wins by design** and safe: `receive` drains the notifications, takes the newest message and guards the prefix strip (hardened in #6313) — do not diagnose a wedge as "a reply was overwritten". The real deadfall is the **idle gate** in `EngineRepresentation::processReplies`: once `_engineState == idle` it returns without reading the channel, so if the state is wrongly idle while the engine still has work outstanding, every late engine message (including an analysis completion) is never read and the pair deadlocks — the desktop re-sends the dataset forever (`Engine::sendEngineLoadingData`/`sendEngineResumed` pairs in the log, dozens of them), the engine idles after its one short burst of R, RPC stays responsive (main thread is fine, so this is **not** the GC wedge), until the desktop's heartbeat goes stale and the engine leaves with "no parent alive". One wedged analysis also poisons the whole engine queue: later runs return `empty` (never scheduled). Observed alongside such a wedge: repeated QML `TypeError: Cannot read property 'mouseAreaZone' of null` spam (cause since found and fixed: the `anchors.fill: parent.mouseAreaZone` binding in `jaspcontrol.cpp`'s inline-QML re-evaluates while the MouseArea has no visual parent — during reparenting, not at creation — and is now guarded). Which state transition wrongly lands on `idle` is still open — instrument the `_engineState` transitions to find it.
- **A module load/install can silently replace the loaded jaspBase** with the module bundle's own copy (the module's lib path is prepended, and bundles carry their own jaspBase), and *everything the engine set up during init lives in C++ statics per loaded DLL*: the inside-JASP flag, the send/poll/log callbacks, the column funcs — all reset to defaults in whichever copy runs the analysis. Symptoms of a stale instance: `runJaspResults` returns the `jaspResults` object instead of a JSON string (the C++ wrapper turns that into the bare `"error!"` marker), `jaspResults::send()` is a silent no-op, so no result and no error ever reaches the desktop and every analysis hangs while the scheduler re-dispatches forever. `jaspRCPP_runModuleCall` re-asserts the full callback set (including `setInsideJasp`) before each module call precisely because of this — **if new engine↔jaspBase wiring is added, it must be re-asserted there too**, not only in `rbridge_init`.
- **A build tree's `build/Modules/binary_pkgs` must never be a symlink into another build tree**: the engine sandbox (Landlock) follows symlinks and judges the *resolved* path, so modules whose R-library entries are relative symlinks into `binary_pkgs` silently fail to load — `modules_list` still looks healthy desktop-side (the desktop is not sandboxed) while every engine start fails with `there is no package called …` and EACCES in the engine log. Copy `binary_pkgs` for real when assembling a second build tree's module state.
- **jaspBase reaches the engine only through the module bundles**: the desktop build never compiles the `Engine/jaspBase` submodule, so engine-side jaspBase changes (e.g. `jaspTable.cpp`) reach tests and analyses only via `R CMD INSTALL` into `build/Modules/module_libs/<module>` or a rebuilt bundle. Watch for renv's dependency repair silently pulling jaspBase from GitHub master whenever some installed dependency carries a sha-less `Remotes: jasp-stats/jaspBase` — verify the installed sha after a restore.

## Hardening conventions (from the 1.0 release review)

- **Exceptions may never escape `EngineRepresentation::processReplies()`**: every caller (the `EngineSync::process()` timer, the stop/pause/resume busy-loops) runs without a try/catch up to the Qt event loop, so one malformed message aborts the whole application. The per-message try/catch lives inside `processReplies()` itself; new throw-sites are covered by it automatically — do not re-introduce a throw path that bypasses it.
- **Engine-initiated messages (the 15 s idle-reload, `sendString("")` clears) must not fire while an analysis is in flight**: they overwrite an unanswered reply in the single-slot mailbox. `processEngineResumedReply`'s guard (resend when `_analysisInProgress` is running) is the recovery for exactly this; new engine-side background traffic needs the same consideration.
- **Results content is sanitized at the C++ boundary** (`ResultsJsInterface::analysisChanged` → `sanitizeResultsJsonForWebview` + `stringUtils::sanitizeResultsHtmlFragment`), NOT in the SPA. Anything a new result type interpolates as HTML must be reachable by that walker (table cells via the `data` rows — an array of row objects keyed by column name, `.`-prefixed special keys skipped except `.footnotes` strings, mixed columns via `content.value` — plus `errorMessage`, `title`); `data.content` (markdown) and htmlNode's raw channel are intentionally untouched. The stored `.jasp` keeps the original data.
- **`saveTextToFile` only accepts paths the session handed out** (`_approvedSavePath`, set by `exportSelected`/`exportAnalysisHTML`, or the `%PREVIEW%`/`%EXPORT%` markers). Any new webview→C++ write primitive needs the same treatment at the QWebChannel boundary.
- **WebEngine scheme handlers (`jaspPersona`/`plot`/`img`) must resolve inside their root**: use `SchemeHandlerUtils::containedPathUnderRoot` (lexical + symlink containment) and `endsWith`-style extension checks on the resolved path — substring checks on the URL are not path validation.
- **Button/row models keyed by `std::map<Enum, size_t>`: `operator[]` inserts defaults.** Use `.at()`/`find` or assert, and keep enum values and `_data` rows 1:1 (the removed `SaveAsEncrypt` wrote into row 0 through this).
- **Archive entry data is untrusted**: never pre-allocate from the declared entry size (grow with actual reads, see `ArchiveReader::readAllData`), and never write an entry path outside the session dir (`TempFiles::createSpecific` enforces containment for every writer).
- **Module install/update must be non-destructive until the new version is verified**: `installJaspModuleBundle` stages+verifies hashes, repairs from the repo, and only then uninstalls the old version (manifest moved aside, not deleted).

## Conventions


- `#include` paths: Desktop headers use `data/datasetpackage.h`, CommonData/Common headers use flat `"dataset.h"`.
- When adding tests, add slots to `Tests/testall.h` and implementations to `Tests/testall.cpp` (no standalone test target needed).
- Always add `friend class DataSet;` if constructing `ColumnEncoder` directly.

---

# JASP Desktop — Agent Guide (Windows)

## Project overview

JASP desktop application with a custom-patched Qt WebEngine for
accessibility work (screen-reader support on Windows/macOS).

- **Repo**: `C:\Virtuoos\jasp-desktop` (origin: `JorisGoosen/jasp-desktop`, branch: `screenreader`)
- **Qt WebEngine repo**: `C:\Virtuoos\qt612\src\qtwebengine` (origin: `jasp-stats/qtwebengine`, branch: `accessibilityQuick`)
- **Qt install prefix**: `C:\Qt\6.12.0-dev-msvc2022` (built from dev snapshots, see "Qt stack" below)
- **Build directory**: `jasp-build-screenreader/` (Release, Ninja)
- **Old build** (reference only, different branch): `jasp-build/`

## Environment setup

```powershell
# All builds and launches need this environment:
. C:\Virtuoos\tools\qt612-env.ps1
# Adds: CMake (C:\Qt\Tools), Ninja, Python 3.12, node, perl, bison/flex/gperf
# Sets: PATH (strips Rtools), vcvars64 (MSVC 14.44)
# NOTE: Rtools is REMOVED from PATH by qt612-env.ps1 — it poisons MSVC builds
#       (MinGW headers leaking into MSVC compilations via ICU detection).
#       Add it back explicitly when building R-Interface (MinGW) or running R.
```

Helper scripts (all in `C:\Virtuoos\tools\`):

| Script | Purpose |
|---|---|
| `start-jasp.cmd` | Launch JASP detached (WMI) with correct PATH/R_HOME/QTWEBENGINE_AX_DEBUG=1 |
| `launch-jasp.ps1` | Foreground launch with output redirect |
| `jasp-build.ps1` | `configure` / `build [target]` / `install` for jasp-build-screenreader |
| `build-qtmodule.ps1` | Configure + build + install a single Qt module |
| `rebuild-webengine.ps1` | Incremental webengine rebuild + install (~2–10 min) |
| `freeze-sampler.ps1` | Detect CPU-spin freezes, capture cdb stacks |
| `uia-walker.ps1` | UIA tree walker (button listing, invocation, freeze detection) |

## Building

```powershell
# JASP (after any source change):
powershell -File C:\Virtuoos\tools\jasp-build.ps1 build JASP

# QtWebEngine (after patching src/qtwebengine):
powershell -File C:\Virtuoos\tools\rebuild-webengine.ps1
# → builds + installs into C:\Qt\6.12.0-dev-msvc2022
# Must kill JASP first (DLL is locked while running)

# JASPConfigure (R-Interface + tools libs + modules):
# Wipes and reconfigures; needed after R version changes or R 4.5.2 re-install
```

Configure command (for reference):
```
cmake -GNinja -S . -B jasp-build-screenreader -DCMAKE_BUILD_TYPE=Release
  -DCMAKE_PREFIX_PATH=C:/Qt/6.12.0-dev-msvc2022
  -DRTOOLS_PATH=C:/rtools45/ucrt64
  -DJASP_STATIC_IS_DOWN_AGAIN=ON
```

## Critical version pins

| Component | Version | Why |
|---|---|---|
| R | **4.5.2** | Windows module bundles (remote-bundles.json) are built against R 4.5.2. Loading them under 4.6.x fails: `LoadLibrary failure: The specified procedure could not be found` on rlang.dll etc. |
| Qt | **6.12.0-dev** (snapshots 2026-06-02) | The accessibilityQuick webengine fork pins `find_package(Qt6 6.12.0 REQUIRED)`. All base modules synced via each repo's `dependencies.yaml` |
| MSVC | 14.44 (VS 2022 17.14) | Qt 6.12-dev requires C++20 |
| CMake | 3.30.5 (C:\Qt\Tools) | Qt 6.12-dev minimum |
| Rtools | 45 (ucrt64) | MinGW for R-Interface + R package compilation |

**R version mismatch symptoms**: engine spawns, enters eventloop, then
`unable to load shared object .../rlang.dll: LoadLibrary failure` when
loading any analysis module. Fix: install the matching R version into
`jasp-build-screenreader\R`.

## Qt 6.12-dev base stack

Built from source (installed into `C:\Qt\6.12.0-dev-msvc2022`):
qtbase, qtshadertools, qtdeclarative, qtsvg, qtwebchannel, qthttpserver, qttools.

All pinned to the **same dev snapshot** (matching the webengine fork's
`dependencies.yaml` refs — dev branch, 2026-06-02). Sources in
`C:\Virtuoos\qt612\src\`, builds in `C:\Virtuoos\qt612\build\`.

**Do NOT mix Qt versions**: the webengine fork hard-requires
`find_package(Qt6 ${PROJECT_VERSION})` — your installed 6.8–6.11
Qt binaries won't work.

**CRITICAL**: after reinstalling/rebuilding webengine, verify the DLL
size matches the build copy. A truncated install (file locked while
JASP runs) causes instant-exit with `0xC000027B` and no error output.
```powershell
(Get-Item C:\Qt\6.12.0-dev-msvc2022\bin\Qt6WebEngineCore.dll).Length
# should be ~205 MB, not 1.5 MB
```

## Running JASP

```powershell
# Detached (survives agent session):
Invoke-CimMethod -ClassName Win32_Process -MethodName Create -Arguments @{
    CommandLine = "cmd /c C:\Virtuoos\tools\start-jasp.cmd"
}

# The engine spawns lazily when a dataset is loaded (New Data, file open).
```

Debug output goes to `C:\Virtuoos\tools\jasp-run.log` (stdout, including
Qt warnings via JASP's message handler) and `jasp-run-err.log` (stderr).
Sandbox logs: `C:\Users\<user>\Documents\JASP_Sandbox\Logs\`.

## Accessibility architecture

### WebEngine side (C:\Virtuoos\qt612\src\qtwebengine)

Branch `accessibilityQuick`. Key files:

| File | Role |
|---|---|
| `src/core/browser_accessibility_qt.cpp` | Chromium AX node ↔ QAccessible bridge (`BrowserAccessibilityInterface`) |
| `src/core/accessibility_activation_observer.cpp` | Enables AX mode on screen-reader activation |
| `src/core/web_contents_adapter.cpp` | `browserAccessible()` entry point |
| `src/core/browser_accessibility_manager_qt.cpp` | AX event dispatch to Qt |

**Rules for a11y patches** (learned the hard way — Narrator freezes):
1. **Never reload web contents from inside a screen-reader query or
   activation callback** — the AX tree is torn down under the caller.
2. **GetHypertext() must preserve embedded-object placeholders** (U+FFFC):
   AXPosition iteration advances by hypertext length; returning text
   content (or empty) for object nodes makes positions never advance.
3. **textContent() must only carry text for text-ish roles** (kStaticText,
   kInlineTextBox, kTextField, kTextFieldWithComboBox). Exposing Value/Name
   as text on containers gives them a bogus characterCount → screen readers
   iterate per-character bounds over the whole subtree.

Debug: set `QTWEBENGINE_AX_DEBUG=1` before launching; output goes to
jasp-run.log with `[AX-DEBUG]` prefix.

### Results page accessibility (Desktop/html/)

The results page is a Backbone.js SPA (qrc `:/html/`, entry
`index-jasp.html`) that templates JSON from R into HTML. All a11y
behavior lives here + one QML touch-up in MainPage.qml.

Key files:
- `js/jaspA11y.js` — enrichment + keyboard navigation engine
  (`JASPWidgets.a11y`): plot labeling (role=img; container title →
  plot title → analysis title N-of-M), block-level ArrowUp/Down
  navigation (tables included), table cell drill-in (Enter opens,
  arrows move cells, Escape exits). Blocks = `.in-toolbar` titles,
  tables, plots, notes, md_text, error boxes. The results webview is
  titled "Results" via `<title>` in index-jasp.html (Narrator announces
  "<title> Document"; the Document role itself comes from webengine).

  Keyboard contract (do not regress):
  - ArrowUp/Down: move between all blocks in document order
  - Enter: activate (table → cell drill-in, collapsible → toggle,
    note → edit mode); plain Enter NEVER opens the context menu
  - Shift+Enter / Ctrl+Enter / Shift+F10: open the governing context
    menu (anchored to the block's title element, via openMenuFor)
- `js/jaspNotes.js` — NoteBox wrapper is a button-like activator
  ("Note: <preview>. Press Enter to edit"); Quill editor + toolbar are
  tabindex=-1 (Tab can never trap in a note); Enter/Space edits,
  Escape exits. **The editor div must keep its stable class
  `jasp-note-editor`** — render() looks it up by class, not id.
- `js/jaspwidgets.js` (Toolbar) — titles are focusable headings;
  Enter/Space on collapsible containers toggles collapse (aria-expanded
  synced in object.js/collection.js setCollapsedState); Enter on the
  analysis title opens the context menu (anchored to element coords,
  no mouse needed); Shift+F10/Ctrl+Enter opens the menu anywhere.
- `js/table.js` — sr-only `<caption>`, `headers=` includes row headers,
  hover toolbar aria-hidden (it polluted the tree under the table).

Debugging DOM-level a11y: launch JASP with
`QTWEBENGINE_CHROMIUM_FLAGS=--remote-debugging-port=9223`, then
`urllib http://127.0.0.1:9223/json` → pick the `index-jasp.html` page →
`websocket` Runtime.evaluate (CDP `result.result` wraps the value;
match request ids — the page emits events between responses).
`Tests/test_accessibility_win.py`'s `run_results_a11y_checks` does all
of this; the runner sets the flags up automatically (`-FileArg
something.jasp` loads saved analyses with plots/notes/tables).

A JS exception during `analyses.render()` leaves the results page
empty forever (`initialised=true` blocks the retry) — if the page is
blank, suspect a render-path exception first (verify via CDP:
`analysesGlobal.analyses.length` is a View property, not
Backbone's `.models`).

### Test side (Tests/)

Platform-dispatched backends:
```
Tests/a11y_backends/
    __init__.py          → load_backend() dispatch (JASP_A11Y_BACKEND env or platform)
    atspi_backend.py     → Linux (AT-SPI2, existing behaviour)
    uia_backend.py       → Windows (pywinauto)
    ax_backend.py        → macOS (pyobjc, best-effort scaffold)
```

`accessibility_common.py` auto-selects the backend. Node API is duck-typed
to AT-SPI conventions: `get_role_name()`, `get_name()`, `get_child_count()`,
`get_child_at_index()`, `do_action()`, `grab_focus()`, `get_rect()`.

Windows test runner:
```powershell
powershell -File Tests\run_test_session_win.ps1 -Test Tests\test_accessibility_win.py [-Narrator] [-KeepJasp]
```

Venv: `Tests/a11y-venv` (pywinauto). Linux tests unchanged (AT-SPI path).

**Skipping the results window** (`--skip-results` flag on
`Tests/run_test_session.sh`, or `JASP_A11Y_SKIP_RESULTS=1` in the
environment): until the patched accessibilityQuick QtWebEngine is in place,
the results document never reaches the platform AX tree, so every check that
walks into it is guaranteed to fail. The flag skips those checks cleanly:
`test_07/21/24/25` in `test_accessibility.py` report `skipped`, and
`test_results_accessibility.py` exits 0 with a SKIPPED notice. Use it for
runs on stock Qt (Linux CI boxes, the macOS scaffold); on the Windows
screenreader setup the full suite runs without it.

### Windows UIA quirks (pywinauto)

- The native file dialog is an **owned popup nested inside the main
  window's UIA subtree** — `Desktop.windows()` never returns it.
  Use `win.descendants(control_type="Window")` + `class_name == "#32770"`.
- QML `Button.invoke()` sometimes only focuses without pressing.
  Use invoke → verify → focus+SPACE → real-click fallback.
- The QML accessible tree is **shallow at startup** (~20 elements for the
  main window: title bar + ribbon + welcome page group). Deeper content
  (data table, results webview) populates when accessibility is engaged
  by interaction.
- `os.kill(pid, 0)` on Windows **kills the process** — use
  `ctypes.windll.kernel32.OpenProcess` for liveness checks.
- Window titles get a `*` suffix when dirty: `JASP*` — use prefix matching.
- Menu buttons **toggle**: invoking Main menu when it's already open
  closes it. Check for expected content before toggling again.
- Sending `{ESC}` (via `close_menu()`) cancels open file dialogs —
  never call it while a dialog is open.

## R-Interface (Windows)

Built as a separate MinGW CMake subproject inside the build dir
(`R-Interface/`), using Rtools45 compilers. It links against R.dll
from `jasp-build-screenreader\R\bin\x64`.

After an R version swap: delete `jasp-build-screenreader\R-Interface\`
and rebuild — it needs recompilation against the new R headers.

Tools libs (Rcpp, RInside, jaspModuleBundleManager) are restored via
`install-renv.R` + `install-tools.R` (configure-time). If renv's
staged-install hangs, install manually:
```powershell
& R\bin\x64\R.exe --slave --no-restore --no-save --file=_scripts\install-tools.R
```
Note: `Rscript --file=` doesn't work — use `R.exe --file=` instead.

If renv fails entirely (it can hang on staged installs on Windows):
```powershell
# Install packages directly as win.binary:
install.packages(c("rlang", ...), lib = "<target_lib>", type = "win.binary")
```

## Known remaining issues

- CSV preview window can freeze (Chromium `base/` code spin, stacks in
  `C:\Virtuoos\tools\freeze-dumps\spin3-full.txt`). Avoided by loading
  `.jasp` files instead of `.csv` for automation.
- Intermittent CPU bursts during Narrator polling (subside; may warrant
  investigation).
- macOS accessibility (ax_backend.py) is scaffolded but unvalidated on
  a real mac.

## Debugging tools

| Tool | Location |
|---|---|
| cdb (WinDbg) | `"C:\Program Files (x86)\Windows Kits\10\Debuggers\x64\cdb.exe"` |
| Freeze sampler | `C:\Virtuoos\tools\freeze-sampler.ps1` (detects CPU-spin, captures stacks) |
| Stack capture | `cdb -p <pid> -c "~0 k 60; qd"` |
| Map generation | `C:\Virtuoos\tools\relink-with-map.ps1` (relink with /MAP, parse RVAs) |
| RVA resolver | `C:\Virtuoos\tools\resolve-rvas2.py` (map → function names) |
| UIA walker | `C:\Virtuoos\tools\uia-walker.ps1` |

To resolve unpatched-build addresses: relink with /MAP into a scratch dir
(same inputs = same layout), parse the map for the symbol containing the RVA.
The map's preferred base is 0x18000000; runtime RVAs = address − actual base.
