# The JASP data layer: column types and constructed datasets

This document describes how JASP stores and interprets data columns, and how datasets can themselves be *constructed* (from R code or from the reshape/merge recipes). It complements the [R analyses guide](r-analyses-guide.md) (how an analysis reads data) and the [multi-dataset doc](multi-dataset-analyses.md) (how several datasets reach one analysis). For column-name encoding — the `JASPColumn_D<dsId>_F<filterId>_<n>_Encoded` tokens — see the note in the [R analyses guide](r-analyses-guide.md#a-note-on-column-names).

## Column types

A column has one of the types of the `columnType` enum (`Common/columntype.h`):

| type | meaning |
|------|---------|
| `scale` | numeric |
| `ordinal` | ordered labels |
| `nominal` | unordered labels |
| `nominalText` | unordered labels of text kind |
| `currency` | monetary amounts, stored as plain numbers |
| `date` | calendar days, stored as days since 1970-01-01 |
| `datetime` | moments in time, stored as seconds since 1970-01-01 UTC |

The first four are the "classic" types; `currency`/`date`/`datetime` are the newer, *self-describing* numeric family. Appending types to the enum is fine, but never insert or reorder existing ones: the icon table is indexed by these values and the column encoder mints its tokens in this order (a release that appends must pin its own legacy variant triple, see `ColumnEncoder::LEGACY_TYPED_VARIANTS`).

## Self-describing storage (storage v2)

Every numeric cell carries a `ValueMarker` (`Common/columntype.h`) saying what its double *is*: an unmarked `Plain` double (scale, currency amounts, and any legacy cell), `##N##` = days since 1970-01-01, `#N#` = epoch seconds UTC, or a `"…"`-quoted JASP string. Text rows are self-identifying.

The consequence: **a column-type change is a pure metadata flip** — the stored values do not move, and interpretation happens at read. A `date` column flipped to `scale` still holds the same doubles; requesting it back as `date` interprets them as days again. There is no lossy conversion chain to maintain.

## Requesting a type in an analysis

Analyses never read "the column as stored"; they request the type they want, exactly like the `columnName.scale` / `columnName.nominal` forms in filters and computed columns:

- With `preloadData: true` (the default) every column selected in any QML component arrives in `dataset` already converted to the requested type (the `types` of the QML control).
- With `preloadData: false`, the `readDataSet*` functions take the type overrides (`columns.as.numeric`, `columns.as.ordinal`, ... or `readDataSetByVariableTypes`).

Any column can be viewed as any type regardless of what it is in the data viewer. For the numeric family: requesting `scale` gives the raw numbers (amounts, days, seconds); `nominal`/`ordinal` give formatted strings. A `date` column requested as itself arrives as a native R `Date` vector; a `datetime` as `POSIXct` with the column's timezone set as `tzone` (zone-less columns arrive as `"UTC"`); a `currency` column as a plain numeric. Requests that would need a real conversion (a `datetime` asked for as `date`, a `nominal` asked for as `date`) fall back to the string/factor form for now.

### Currency and time identity is metadata

The money identity of a `currency` column and the timezone of a `datetime` column are *not* on the values. Use `jaspGetColumnFormat(columnName)` to get them: it returns `list(currencyCode=, timezone=)`, with empty strings where not applicable. The file's own content decides these at import; the currency preference only fills a column that has none, and changing the preference repaints already-loaded columns without touching their stored amounts.

### Display formatting

In results tables, the `format` of a column (`$addColumnInfo`) controls display: `dp:X`, `sf:X`, `p:X`, `pc`, and `monetary` / `monetary:CODE` (ISO 4217, e.g. `EUR`); without a code the user's preferred currency is used (`currency` and `currency:CODE` are accepted aliases). The actual money formatting per locale happens in the results page (`Desktop/html/js/utils.js`).

## Constructed datasets

A whole dataset can be *computed* instead of loaded from a file. The `computedDataSetType` enum (`Common/columntype.h`) says how:

- `rCode` — the dataset is defined by an R expression (a `data.frame(...)` the user wrote).
- `constructorCode` — the "easy constructor" pane generated that R code.
- `longToWide`, `wideToLong`, `merge` — the **recipes**: panes that write parameters into the dataset's `constructorJson` (`{"recipe": ..., "params": {...}}`), from which `CommonData/datasetrecipes.cpp` generates the R to evaluate.

The recipe generators emit **base R only** (`reshape` / `merge` / `paste` / `data.frame` / `names` / `c`): tidyr and dplyr live in module libraries, which are only on the engine's search path while their module is loaded — recipe code must always run. Column references inside recipe params can point at *other* datasets: a bare name means the run's own (primary) slice, and a qualified reference `"DS"."Filter"."Column"("Type")` names a column of some other dataset (with an optional on-demand type transform). The user-facing surface form is parsed/rendered by `Workspace::resolveQualifiedColumnRef` / `renderQualifiedColumnRef` (`CommonData/workspace.h`); the QML picker for it is `QualifiedColumnPicker`. Every constructed frame is renamed to literal names immediately, so downstream string arguments never touch the encoded-token namespace.

These constructed datasets participate in everything else in this document — they have columns with types, encoders and filters like any loaded file, and a multi-dataset aware analysis can reference their columns exactly like any other dataset's.

## Filter interactions: the dependency walk

A filter's **mask** (and every column delivered *through* its slice) is an input of whatever code references it: another filter's mask chain (`F.logical`), a computed column's code, a computed dataset's input or code, an analysis' qualified references. The single source of truth for "what reads what" is the reference scan (`Workspace::resolvedReferencesInCode`, built on `referenceChainCatalog`): each consumer's code is scanned with *its own* context — a filter's `rFilter` + `generatedFilter` with its own id (`referencedFilterIdsForFilter`), a computed column with its compute filter (`referencedFilterIdsForComputedColumn`), a computed dataset via `allInputFilterIds`. The dispatch side (`EngineSync::referencedFilterIdsOf`) uses the very same scanner, so the request sidecar and the dependency walks can never disagree.

Propagation has the same shape as the computed datasets':

- **T1 — invalidate on input change** (`Workspace::propagateFilterInvalidation`, hooked in `Filter::setInvalidated(true)`): the filter's own run is queued when its inputs are settled; every consumer (chained filters, computed columns, computed datasets) is marked invalidated.
- **Gate**: a consumer dispatches only when every filter it reads is *validated* (`filterInputsSettled`, `Column::iShouldBeSentAgain`, `DataSet::iShouldBeSentAgain`) — a consumer must never compute against a pending mask. References that resolve to nothing (deleted / not-materialised) count as settled: the run fails loudly on them, waiting for a ghost would stall forever.
- **T2 — settle hook** (`propagateFilterValidation`, on `Filter::setInvalidated(false)`, i.e. the reply path): deferred requests whose gate opened are dispatched, and when the mask *actually changed* (the sticky flag `Filter::consumeResultsChanged`, set by `dbLoadResultAndError` — the reply path's own `changed` is unreliable because `checkForUpdates` may consume it first) consumers are re-marked — with one scoping: only the members of an actual reference *cycle* are frozen out of the re-marking (they would ping-pong forever); consumers unrelated to the cycle re-mark normally.
- **Cycles** are a warning, never a refusal (`refreshFilterLoopWarnings`): the first-invalidated member's request escapes (its inputs look settled at that instant) and after that one round the gate holds - each member waits for the other's fresh mask, nothing storms; the message goes on the cycle's members and clears when the circle is broken. Only filter→filter edges deadlock; a cycle *through* a computed column is a value iteration — it settles for the usual deterministic definitions, but nothing guarantees convergence (e.g. a computed column `!A.logical` computed through filter A ping-pongs; that hazard predates the walk, whose blunt predecessor had the same shape).

Cross-dataset churn is covered too: `propagateColumnChurnToOtherDataSets` (called from `handleDataSetChanged` and `computedColumnSucceeded`) invalidates computed columns and filters in *other* datasets that reference the churned columns through qualified chains — column-level targeted, not dataset-level. For value changes the resolved references decide; for renames and removals the reference scan can no longer see the (now-dead) chain, so a textual fallback (any `.oldName` path segment in the raw code) catches those — deliberately over-approximate across datasets with same-named columns, because a spurious invalidation merely re-runs a consumer while a missed one keeps it silently stale. rcode texts are deliberately not rewritten: the re-run is what surfaces the broken reference loudly (the rcode doctrine); constructor JSONs are patched separately (`patchConstructorJsonsForColumnChurn`). Renaming a *filter* propagates the same way (`propagateFilterRenameToConsumers`, hooked in `Filter::setName`): the old name as a path segment, consumers invalidated, re-run fails loudly.

A computed column's **compute filter** is an input even for bare-name code (the run evaluates over its masked slice): `computedColumnsReferencingFilter` counts it, and the gate holds the column while it is pending. Watch the echo: `computedColumnSucceeded` re-invalidates filters that use the column, so a column↔filter pair produces a bounded value iteration — same doctrine as the chain cycles above.

Removing a filter unsticks its consumers (`onFilterRemoved`, called from `removeFilter`, the `checkForUpdates` pruning and the *dataset*-removal paths *before* the filter leaves the workspace — afterwards the scan could no longer see who read it): whatever their gate held back dispatches, and the dangling reference fails loudly at run time. When the caller also clears a computed dataset's input (`removeFilter`/`deleteShownDataSet` do), that dataset is skipped — its run is forbidden anyway and it gets an explanatory error instead; when a whole dataset is removed, its own doomed consumers are skipped too.

Analyses re-run on a filter reply in two cases: the filter is *bound* to the analysis (`Analysis::filterByNameDone`'s name match), or the analysis merely *reads* it (its form's `collectFilterIds` contains it, and every referenced filter has settled).

Known limits (accepted):

- A consumer whose in-flight run started before an input's fresh mask landed keeps its stale result until the next trigger (same flag-based lifecycle as the computed columns).
- Sort-only changes of an input filter mark and dispatch its consumers via T1 (the consumer's delivered row order changes with the input's sort, so the re-run is required), but T3 does *not* re-mark on an unchanged mask — a consumer that had already run with the pre-sort slice is only refreshed by the next T1/T3 event.
- The scan is textual and sees chain text inside string literals (`data[["Alpha.contGamma"]]` is a real reference — the engine resolves those deliberately), so a string that merely *mentions* a chain creates a dependency. Consistent with the run, but broad.
- The scan passes only chain tokens to the encoder while the engine overlays the caller's own namespace (`encodeRScriptWithChains`): an own column named *exactly* like a qualified chain text is a phantom edge for the walks but the own column at run time. Ultra-exotic; documented here rather than papered over.
- Name-blind reads of the slice size (`nrow()`, `length()`) are invisible to the reference scan: a cross-dataset consumer whose compute context's row count changes through a chain is only caught by the row-count fallbacks (same-dataset consumers are covered bluntly by `handleDataSetChanged`).
- Filter results changed *by another process* and discovered through `checkForUpdates` (file sync) set the sticky changed-flag but trigger no walk — consumers refresh when the filter next runs. Cross-process only; a single JASP instance walks on every reply. (The sticky flag itself ignores the *first* materialization at file open — an empty in-memory mask differing from the stored one is not a change — so reopening does not re-mark consumer chains for bit-identical masks. A file saved by a build old enough to carry `Filters.invalidated = 1` rows (the pre-multi-dataset migration default) does queue one run per such filter on its first open; that is the intended self-heal, and it writes the truthful flag back.)
- The walks run on the workspace's own thread: the walk entry points (invalidation, validation, churn, rename) re-enter queued from other threads, and `onFilterRemoved` asserts the workspace thread (its contract is to run *before* the teardown; a queued hop would run after it). The **dispatch gates** (`iShouldBeSentAgain` on columns and datasets) are *not* confined — the sync path's `handleDataSetChanged` can evaluate them on the importer's loader thread, doing the same workspace traversal there. That race predates the walk (`checkForDependentDatasetsToBeSent` already crossed datasets on that thread); confining the gates needs a redesign because their result is used synchronously, so it is documented rather than half-fixed.
- The loop messages are translated at mint time and PERSISTED translated (Filters.errorMsg / the dataset error rides in the .jasp): a cycle saved in one locale and reopened in another no longer matches the clear-on-token comparison, so the stale "loop found" message survives as a fake error until the filter's next run overwrites it. Narrow (cycle + save + locale switch) and self-healing; the proper fix - persist an untranslated sentinel and translate at display - is next-cycle work.
- The per-event scans are O(consumers × catalog) for code that actually contains chains: an exact pre-filter (a chain is always a dotted path, except the bare `Row` pseudo-column) skips the catalog build and scan entirely for the overwhelmingly common bare-name code, so workspaces that accumulate many datasets only pay for consumers with real qualified references. A per-context catalog cache invalidated on structure change remains the future optimization if dotted-reference-heavy workspaces ever feel it.

## Where this is tested

- `Tests/TestLibrary/excel/CurrencyDateTime.*` — the import golden for currency/date/datetime (also the canary for a mislinked freexl: a distro freexl silently drops `inlineStr` cells and the builtin date/time numFmts).
- `Tests/testall.cpp` — storage round trips (value markers survive save/load), the conversion matrix between types, typed imports and the encoder contract. The filter-interaction walks have their own slots: `testChainedFilterInvalidationAndGate`, `testFilterConsumersInvalidatedAndGated`, `testChainedFilterLoopWarning`, `testFilterLoopDetectorSelfReferences`, `testCrossDataSetColumnChurnPropagates` (value churn, rename, removal and the `computedColumnSucceeded` path), `testDataSetRemovalUnsticksConsumers`, `testStickyResultsChangedNotPoisonedByFirstLoad`, `testComputeFilterDependencyInvalidated` and `testFilterRenameInvalidatesConsumers`.
- `Tests/testediting.cpp` — the data-editing regression suite (edits through the UI survive undo/redo).
