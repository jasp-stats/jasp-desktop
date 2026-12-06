# QtQml GC crash (`QV4::markDrain`): history note

**Status:** worked around in JASP. The cause is two bugs in Qt's incremental QML garbage collector
(Qt 6.8 through at least 6.12, not fixed upstream yet). The workaround is
`installQmlGcRescan` in `Desktop/utilities/qmlgcrescan.{h,cpp}`, installed on MainWindow's QML
engine in the `MainWindow` constructor (`Desktop/mainwindow.cpp`). It came in with commit
`884caf33d` and was extended in `a6363c4e5`. The header comment of `qmlgcrescan.h` is the
authoritative description of the cause, the cost, and when the workaround can be removed.

## Symptom

The desktop process dies on the main thread inside the QML garbage collector:

```
stop reason = EXC_BAD_ACCESS (code=1, address=0x10)      # or code=2, mangled addresses
frame #0: QtQml`QV4::(anonymous namespace)::markDrain(...)
frame #1: QtQml`QV4::GCStateMachine::transition()
frame #2: QtCore`QObject::event(QEvent*)
```

QtWebEngine names the main thread `CrBrowserMain`, but it does not run the collector. Depending on
timing the death shows up as SIGSEGV (`-11`), SIGBUS (`-10`) or a clean exit code `0`, with no log
output. Because the fuzzer's summaries filter out exit code 0, those deaths first looked like
unexplained "connection refused" errors. One SIGABRT (`-6`) path was a separate assert, fixed
separately.

## How to reproduce

With the option fuzzer from `Tests/gatetest/` (see its README):

```
Tests/gatetest/fuzztest.py --module jaspMetaAnalysis --runs-per-analysis 4 --seed 0 --report <scratch>/repro.json
```

Before the workaround, roughly 60–70% of such runs died, at varying points. The trigger is
`analysis_remove` followed by a fresh `analysis_create` of the same analysis type, at a high rate,
while results are still being processed. A fast user can produce the same pattern. The first full
gate sweep also died at analysis 158 of 271 this way.

To check whether the workaround is still needed, use the recipe at the end of the `qmlgcrescan.h`
comment: Qt's validator (`QV4_MM_CROSS_VALIDATE_INCREMENTAL_GC=1`, `QV4_GC_TIMELIMIT=1`) with the
`installQmlGcRescan` call removed.

## Hypotheses ruled out

The original suspicion was a JS-heap/ownership problem: wrappers already marked when their QObject
was destroyed between GC slices, during AnalysisForm teardown. That turned out not to be the cause.

| Tried | Result |
|---|---|
| `QML_DISABLE_DISK_CACHE=1` | no effect |
| `QV4_GC_TIMELIMIT=0` (non-incremental GC) | looked like a fix at first, but the crash came back in later runs |
| `deleteLater` for `Analysis` and `AnalysisForm` instead of synchronous deletes | crash persisted (the change was kept as the correct pattern) |

Two debugging traps from this investigation are in `AGENTS.md`: lldb in attach mode stops
supervising after its script ends, and interposing `exit`/`_exit` with `dlsym(RTLD_NEXT)` recurses.

## The fix

From the `qmlgcrescan.h` comment:

1. The collector decides only once per cycle, early on, which QObject wrappers their QObject keeps
   alive. A QObject that gets parented or rooted later in the cycle, as happens while big forms are
   built, keeps a wrapper that is never marked; it is freed while still in use. The hook repeats
   Qt's own pass right before marking ends (`MarkReady`), then starts a fresh time slice.
2. Identifiers in identifier hashes (the property names of every `QQmlContext`) are marked only at
   the start of a cycle. An existing, unmarked identifier that a hash takes during the cycle is
   swept. In JASP this hits `"isDynamic"`, which `RowControls` sets on every row's context. The hook
   marks all identifier hashes again at `MarkReady` and right before every sweep (`a6363c4e5`).

The hook uses Qt's private QML API, is compiled only for Qt >= 6.8, and is installed only when the
Qt version at run time matches the one it was built with. Only MainWindow's engine is hooked.

## Fixed along the way

These changes came out of the same investigation and stayed:

- A memory leak of removed analyses in the results web view (`Desktop/html/js/analyses.js`,
  `removeAnalysis`), probably behind the RAM growth during long fuzz sweeps.
- Deferred teardown (`deleteLater`) on the analysis removal path (`Desktop/analysis/analyses.cpp`).
- A null-pointer guard for stale replies in `EngineRepresentation::processAnalysisReply`.
- The fuzzer's process-tree RSS watchdog (`--max-tree-rss-mb`).
