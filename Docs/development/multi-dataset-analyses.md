# Analyses on multiple datasets

Most JASP analyses run on the one dataset that is loaded in the data panel. A *multi-dataset aware* analysis is one whose individual variable lists can each draw their variables from a **different dataset** (and filter) of the workspace — for example, comparing the measurements in the file loaded this morning with those in the file loaded now, or running the same analysis on two differently filtered views of one file.

This document describes the whole contract: how a form opts in, what the user sees, what the analysis receives in R, and how the data travels. The QML side of the opt-in is also summarised in the [QML guide](jasp-qml-guide.md#selecting-the-dataset-of-a-list-multi-dataset-aware-analyses).

## How an analysis opts in

There is **no property to set on the analysis or in `Description.qml`**: awareness is established entirely by the form. A dataset selection is declared on a control that *gives* variables — an `AvailableVariablesList`, or a `TextArea` (whose text can itself be a variable source):

```qml
VariablesForm
{
    AvailableVariablesList
    {
        name: "allVariablesA"
        dataSetSelectionOption: "dataSetA"
    }
    AssignedVariablesList { name: "measurementsA" }
}
```

Setting `dataSetSelectionOption` to the name of an option has three effects:

1. The control embeds a `FilterSelect` dropdown (titled "Data") offering **every filter of every dataset** in the workspace, labelled `DataSet - Filter` (a bare dataset title means its default filter).
2. The option named by `dataSetSelectionOption` holds the selected **filter id**. Because it is a normal bound control, the selection reaches the engine identically in desktop and syntax mode, and is saved in `.jasp` files like any other option.
3. When the form attaches, the analysis becomes `multiDataSetAware` (`AnalysisBase::multiDataSetAware`, set by the form's selection hosts, reset when a new form attaches). That registration is the *only* declaration of awareness.

**Declared on the available list only.** The assignment lists and other consumers *inherit* the selection of the control their items come from: an explicit `source` first, else the related available list of their `VariablesForm` (which is required to have one — a form without an available list is an error). So one dropdown on the available list drives the whole section, and a second `VariablesForm` with its own available list can select a different dataset at the same time. An own `dataSetSelectionOption` on an *assigned* list would be incoherent: its terms are columns of the dataset its available list gave them from, and overriding the namespace would encode them against a slice that does not contain them. (The property is implemented on `VariablesListBase`, so a sourceless list outside the normal relations can also declare it — defensive support so such values still encode, not a form pattern.)

### Default selection and following

A host's selection starts as the analysis' own filter (the one chosen with the filter menu button) and **follows** it until the user makes an explicit choice in the dropdown. A made choice is never overwritten, not by filter-menu changes elsewhere, not by RPC, not by loading a file. If the selected filter vanishes (dataset closed, filter removed), the selection falls back instead of dangling, and unknown filter ids in a saved file are rejected the same way.

The analysis' own filter (FilterMenuButton) is a separate, analysis-global thing: selection code never touches it.

## What the analysis gets in R

A multi-dataset aware run does not use the classic single-dataset path. The analysis function receives an extra argument, `datasets`, and `dataset` is `NULL` — an analysis function that does not declare the argument will fail with R's *unused argument* error, so aware analyses always take it:

```r
MyAnalysis <- function(jaspResults, dataset, options, datasets) {
    ...
}
```

`datasets` is a **named list with one entry per distinct filter the analysis references**. The name (key) of each entry is that filter's id — exactly the value the form's dataset selection option carries:

```r
key   <- as.character(options$dataSetA$value)   # or: tail(unlist(options$dataSetA), 1)
slice <- datasets[[key]]
```

Each slice is a `data.frame` whose columns carry the variables selected *through that filter*, with their names encoded by that dataset's own encoder (see the encoding contract below). Attributes on the list provide the remaining context:

| attribute | meaning |
|-----------|---------|
| `attr(datasets, "dataSetNames")` | key → dataset title (display only; titles are user-editable) |
| `attr(datasets, "dataSetIds")`   | key → dataset id |
| `attr(datasets, "primarySliceKey")` | the analysis' own slice: its filter's id, else the primary dataset's default filter — `NULL` when there is no primary dataset at all |

### The classic read functions are off

While a multi-dataset aware run is active, `readDataSetToEnd()`, `readDataSetHeader()`, `readDataSetByVariableTypes()`, `.readFullDataset()` and friends **stop with an error**: there is no single "the dataset" for them to read. An aware analysis gets everything through `datasets` and `options`.

### Index directly — there are no accessor helpers

There are deliberately **no** `getSlice()`/`getColumn()` helpers that search every dataset for a name: earlier generations of them could silently serve the wrong dataset's column. An aware analysis indexes directly — `datasets[[key]][[optionValue]]` — and gets an honest error when the key is wrong.

### The encoding contract

Options and datasets meet in the **encoded namespace**. The engine encodes every variable option against the encoder view of the filter it was selected from, and each slice is delivered with its columns encoded by that very same view (tokens shaped `JASPColumn_D<dsId>_F<filterId>_<n>_Encoded`). Both sides are therefore the same strings, and `datasets[[key]][[options$dependent$value]]` simply works. Results are decoded on their way back to the GUI (`Engine::sendString`), so nothing in R ever has to decode — and nothing should.

## Syntax mode

In syntax the selection option is a plain human string: a bare dataset title means that dataset's default filter, and `"Title - filterName"` selects a named filter, resolved by exact lookup against the live workspace. Dataset ids and filter ids are **never** enterable in syntax — a number is interpreted as a title, and anything that matches no dataset fails loudly with the list of available selection strings. (The desktop-shaped `{types, value}` option value with a plain title inside is still accepted, so older generated wrappers keep working.)

## How it works under the hood

For maintainers — the analysis-facing contract above is all an analysis author needs.

- The provenance of every variable value (which filter it was selected through) rides the options as a transient `.filterIds` sidecar, generated at send time by the form/`rsyntax` machinery; it is **stripped before R sees anything** (`DataBridge::stripTransientProvenanceForR`).
- `DataBridge::prepareMultiDataSetRun` collects the distinct filter ids from the sidecar plus the analysis' own (primary) filter, loads every involved dataset once so its encoder is fresh, re-encodes every option against its filter's encoder **view**, and builds the slice queue plus the `multiDataSetJson` (`ids`, `names`, `dataSetIds`, `primary`) that `jaspBase::runJaspResults` receives.
- Each slice read (`rbridge_readDataSetRequested`) is anchored on that filter's view, so the delivered column names match the encoded options byte for byte. Filter ids are globally unique and imply their dataset, so the id alone resolves everything — there is no dataset/filter pairing to maintain.
- In the engine, `_analysisMultiDataSet` (from the run request's `multiDataSetAware` flag) switches the run to the per-slice queue; `Engine::sendString` decodes result strings against the same namespaces.
- jaspBase flips `.multiDataSetMode()` around the run, which is what disables the classic read functions and passes `datasets` to the analysis.

## Where this is tested

- `Tests/qmlTests/tst_dataSetSelectionVariablesList.qml` — per-list selection on a reopened workspace (hosts are independent, defaults follow the analysis filter, saved selections survive reopen).
- `Tests/qmlTests/tst_generatedOptionsJsonAware.qml` — the aware options-JSON golden.
- `Tests/R/test_multidataset_rlogic.R` — the bridge round trips: encoded tokens, the index-directly invariant, stale-slice isolation, and the syntax selection surface.
- `Tests/testall.cpp` — encoder-view and slice-queue C++ tests (`multiDataSetAware` grep).
