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

## Where this is tested

- `Tests/TestLibrary/excel/CurrencyDateTime.*` — the import golden for currency/date/datetime (also the canary for a mislinked freexl: a distro freexl silently drops `inlineStr` cells and the builtin date/time numFmts).
- `Tests/testall.cpp` — storage round trips (value markers survive save/load), the conversion matrix between types, typed imports and the encoder contract.
- `Tests/testediting.cpp` — the data-editing regression suite (edits through the UI survive undo/redo).
