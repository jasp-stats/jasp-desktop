#include <QTest>
#include <QTemporaryDir>

class DataSetPackage;
class Importer;
class DataSet;
class DataSetSyncer;
class QSignalSpy;
class MainWindow;
class QQuickItem;

class TestAll: public QObject
{
    Q_OBJECT
	
private slots:
    void    initTestCase();
    void    init();
	void	cleanup();
	void    testDataImport();
	void	testDataImport_data();
	void	testJaspDataImport();
	void	testJaspDataImport_data();
	void	testJaspRoundRobin_data();
	void	testJaspRoundRobin();

	// Reading an empty entry, or from an archive that does not exist (jaspSyntax given a path it
	// cannot find), gives an empty string: readAllData used to make a std::string of NULL, a crash.
	void	testArchiveReaderEmptyEntry();

	// The syntax bridge (jaspSyntax's readDatasetFromJaspFile) opens a .jasp through
	// DataSetProvider::loadDatabase: it must load the archive's own dataset and filter, the same
	// data Desktop loads, without adding a dataset of its own to the archive's database.
	void	testSyntaxBridgeLoadsJaspDatabase_data();
	void	testSyntaxBridgeLoadsJaspDatabase();

	// The labels of a column loaded through the syntax bridge with levels (an R factor in a data.frame)
	// follow these levels; the other columns keep their labels ordered by value.
	void	testSyntaxBridgeKeepsFactorLevelOrder();

	// File extensions are recognized whatever their case, and only in the file name itself: a dot in a
	// folder name or a hidden file (".bashrc") is no extension.
	void	testFileTypeFromFileName_data();
	void	testFileTypeFromFileName();
	void	testLoadJaspFileWithUpperCaseExtension();
	void	testCsvFileWithUpperCaseExtensionHasNoLabels();
	void	testExportPathWithoutExtensionGetsDefault();
	void	testCancelledImportLeavesTheModelUsable();
	// Cancelling a second csv import (dismissing its preview) must keep the dataset that was already open.
	void	testCancelledImportKeepsExistingDataSet();
	void	testDatabaseImportNulls();

	// A database driver saved by a newer JASP (in a .jasp file) leaves the driver unchosen instead of throwing.
	void	testDatabaseInfoWithUnknownDriver();

	// Each import and sync makes a DatabaseConnectionInfo with a connection of its own, which goes when it does.
	void	testDatabaseInfoRemovesItsConnection();

	// The ClickHouse driver (Desktop/data/importers/database/clickhousesqldriver): reading its results and its host settings.
	// The testClickHouseServer* ones run against a real server when JASP_TEST_CLICKHOUSE_HOST is set (e.g. "localhost" or "https://..."),
	// optionally with JASP_TEST_CLICKHOUSE_PORT, JASP_TEST_CLICKHOUSE_USER and JASP_TEST_CLICKHOUSE_PASSWORD, and skip otherwise.
	// testClickHouseServerReadOnlyUser also needs that user to be allowed to create users (CLICKHOUSE_DEFAULT_ACCESS_MANAGEMENT=1 in the docker image).
	void	testClickHouseMetaTypes();
	void	testClickHouseParseJsonCompact();
	void	testClickHouseParseInvalidResponse();
	void	testClickHouseParseExceptionAfterRows();
	void	testClickHouseParseServerDefaults();
	void	testClickHouseServerUrl_data();
	void	testClickHouseServerUrl();
	void	testClickHouseServerQuery();
	void	testClickHouseServerQueryError();
	void	testClickHouseServerErrorAfterFirstRows();
	void	testClickHouseServerQueryProcessesNoEvents();
	void	testClickHouseServerNetworkOnlyWhileOpen();
	void	testClickHouseServerDriverGoesWithConnectionInfo();
	void	testClickHouseServerWrongPassword();
	void	testClickHouseServerReadOnlyUser();
	void	testCsvImportLocale();
	void	testCsvImportLocaleColumnWidth();
	void	testNumbersGroupedWithSpaces();

	// The currency the preferences offer: the ISO 4217 table validates codes and fills in symbols,
	// and QColumnUtils::currencyString falls back to the default symbol when it is given none.
	void	testCurrencyTable();
	void	testCurrencyStringDefaultSymbol();
	void	testResultsHtmlSanitizer();
	void	testCsvImportNumbers_data();
	void	testCsvImportNumbers();
	void	testCsvSyncNumbers_data();
	void	testCsvSyncNumbers();
	void	testCsvSyncTextAndNumbersStayApart();
	void	testCsvImportTypedColumns();
	void	testCsvSyncTypedColumns();
	void	testDataAsRDoublesAsType();
	void	testSyncKeepsUserColumnMetadata();
	void	testSyncKeepsCrossUnitMarkers();
	void	testCsvMultibyteAcrossPageBoundary();
	void	testFailedLoadOrSyncForgetsCsvChoices();
	void	testOdsImportLocale();
	void	testMinitabImportLocale();

	// The classic Minitab formats (.mtw/.mpj/.mtp) through the mtw-ffi library:
	// column kinds, the missing-cell conventions (numeric sentinel -> NaN, text
	// blank -> ""), first-worksheet-only for projects, legacy-era files and the
	// user-facing errors a broken file produces.
	void	testMinitabOldImport();
	void	testMinitabOldImportProjectPortableAndLegacy();
	void	testMinitabOldRegistrationAndErrors();
	void	testMinitabOldDateColumn();

	void	testDataSetsTableUpgrade();
	void	testSavLabels();
	void	testFilterLabels();
	void	testUnlabelledColumnWidthAfterReload();

	// JASP reads the whitespace around a csv field as padding, but whatever sits inside quotes is data.
	void	testCsvParserTrimsOnlyUnquotedPadding();

	// DataSetSyncer tests
	void	testSyncerStartStopFileSyncing();
	void	testSyncerFileChangeEmitsSignal();
	void	testSyncerStartStopDatabaseSyncing();
	void	testSyncerSyncNowWithoutDataSource();
	void	testSyncerMultipleStartStop();
	void	testSyncerReleasesSyncGuardOnCompletion();
	void	testSyncerRetriesFileChangeMissedDuringSync();

	// Editing the data by hand must stop the external synching *and* say so, so the Synchronisation
	// ribbon button can switch to its off-state instead of claiming the data file is still leading.
	void	testManualEditStopsExternalSynching();

	// ...and "Reload Data File" has to really reload: re-importing the (unchanged) data file must throw
	// the hand-made edits away instead of leaving the edited data on screen.
	void	testReloadDataFileDiscardsManualEdits();

	// The model behind the data view must keep following the current undo stack across the workspace
	// teardown+recreation that loading data does, or the ribbon's Undo/Redo buttons never light up.
	void	testUndoChangedSurvivesWorkspaceRecreation();

	// Undoing the hand-made edits puts the data back to what the data file holds, so the external
	// synching has to come back on by itself.
	void	testUndoingManualEditRestoresSynching();

	// Editing a label is not a change of the data, so it must not switch the external synching off.
	void	testLabelEditDoesNotStopSynching();

	// Hand edits in one dataset must never turn the synching of another one on: that bookkeeping belongs
	// to the dataset, not to the package that happens to show it.
	void	testSynchRestoreIsPerDataSet();

	// ...and so are the hand edits themselves: editing a second dataset must switch off *its* synching,
	// even though another dataset was already edited by hand.
	void	testManualEditsAreTrackedPerDataSet();

	// Two datasets, each loaded from (and synching with) its own data file: editing one, changing one
	// of the files on disk, and re-arming one must all leave the other dataset's synching untouched.
	void	testSynchingIsDecoupledBetweenDataSets();

	// The synching can also be switched back on straight on the syncer (FileMenu::setCurrentDataFile when
	// a generated data file lands). That must clear the manual-edits flag too, or the *next* hand edit
	// leaves the synching on and the watcher silently reverts it.
	void	testStartFileSyncingDirectlyAlsoClearsManualEdits();

	// The dataFileSynch flag outlives the session (it is saved in the workspace), the file watcher does
	// not. synchingExternally() must not report a synch that nobody is actually doing.
	void	testSynchingExternallyRequiresWatcher();

	// DataExporter tests
	void	testDataExporterShownDataSetOnly();

	// DatabaseInterface regressions
	void	testFilterRevisionInvalidatedRoundTrip();

	// Filter cache-length regression: the engine result must be authoritative for the whole dataset.
	void	testFilterSetFilterVectorResizesToResult();

	// Computed-dataset cycle prevention: a computed dataset must not depend on a dataset that
	// (transitively) depends on it, or the recompute cascade would livelock.
	void	testComputedDataSetCycleDetection();

	void	testConstructorJsonCrossDatasetPatching();
	void	testRecipeParamsPatchedOnChurn();

	// Undo regression: the drop-levels command stores its old value as the enum name so undo/redo
	// (which restore via dropLevelsTypeFromQString) do not throw missingEnumVal.
	void	testUndoColumnDropLevels();

	// Encoder regression: each dataset owns a canonical mint (no full-string
	// encode/decode) and each Filter a view prefix "JASPColumn_D<dsId>_F<filterId>_", so colliding
	// column names cannot encode to the same token; decoding is context-free via the global table.
	void	testEncoderPrefixPerDataset();

	// Mutation funnel: after every mutation class {rename, add, remove, type-only,
	// filter create, filter destroy, dataset unload} the ONE decode table maps exactly the current
	// names of the live namespaces; stale/foreign tokens decode raw.
	void	testEncoderMutationFunnel();
	void	testCurrencyDateTimeColumnMetadata();
	void	testCurrencyDateTimeValueParsing();
	void	testLocaleDateParsingRoundTrip();
	void	testColumnConversionMatrix();
	void	testColumnConversionUndo();
	void	testPreviewTransformForNewTypes();
	void	testLazyInterpretationAfterTypeFlip();
	void	testComputedDateColumnStoresDoubles();
	void	testReadStatFormatClassification();
	void	testDetectColumnTypeSamplesHead();				// detection samples the first detectionSampleMax values (a million-row import must not spend longer detecting than loading)
	void	testLargeLoadViewSignalCounts();				// 100k rows through the real loader into a DataSetTableModel: timings + signal counts (resets/dataChanged storms are view churn)

	// Storage v2: cells are self-describing, interpretation at read.
	void	testStorageRoundTripMarkedValues();				// marked writes round-trip through the DB with doubles + markers intact
	void	testStorageAdversarialStringsRoundTrip();		// user strings that look like markers/sentinels/quotes survive quoted
	void	testStoragePromotionCrystallizesStrings();		// quoted strings in date/datetime/currency columns promote on load
	void	testStorageQuotedNumberStringReadsAsDouble();	// the locale-change scenario: a quoted "1.5" loads as the double 1.5
	void	testStorageMarkersFollowRowOps();				// insert/delete/setRowCount keep the parallel marker vector aligned
	void	testUndoKeepsCrossUnitMarkers();				// undo/copy snapshots carry the markers (a flattened Days marker reads as seconds -> 1970)
	void	testLabeledColumnsCarryMarkers();				// labels' numeric originals carry their unit too (the label-side marker), flips included
	void	testRowSorterTypedColumns();					// currency/date/datetime sort numerically like scale (they used to fall through the type switch: sorting silently did nothing)
	void	testTimezoneResolutionIsOneSource();			// empty/unknown timezone ids read as UTC on every path (one resolver)

	// Repro tests for the user-reported currency/date/datetime regressions - all fixed in this
	// PR: these pin the fixes as regression guards.
	void	testHeaderDataReturnsCurrencySymbol();			// Issue 2
	void	testCurrencyCellShowsSymbolNotCode();			// Issue 3
	void	testColumnTypeSwitchRecomputesColumnWidth();	// Issue 4
	void	testCsvImportTypedColumnsWidthFitsDisplay();	// Issue 5

	// Issue 8 (stale cells): after Column::setCurrencyCode/setTimezone the data editor kept
	// rendering the old values until the user scrolled. The test pins the signal the view needs:
	// a dataChanged covering the column's cells must reach the model surface the dataviewer
	// reads (the DataSet, through the DataSetTableModel proxy).
	void	testMetadataChangeRepaintsCells();
	void	testCurrencyCodeEditAfterTypeChange();
	void	testCurrencyPreferenceChangeRepaintsCells();
	void	testCurrencySymbolDoesNotStealSharedCodes();

	// Decode-superset semantics: every results-decode site is the static
	// entry now, so ONE sweep resolves tokens from ANY live namespace - other datasets, other
	// filters, the extras block - while unknown, foreign-never-live and deleted-filter tokens
	// stay raw everywhere.
	void	testDecodeSupersetSemanticsAcrossLiveNamespaces();

	// The computed-column results site in EngineRepresentation (enginerepresentation.cpp) must
	// decode with the one global table too - extras tokens included (known gap,
	// closed and pinned).
	void	testComputedColumnSiteDecodesExtrasTokens();

	// Multi-dataset selection: the workspace must offer every filter of every dataset (value =
	// globally unique filterId, label = "DataSet - Filter") for VariablesForm::dataSetSelection.
	void	testDataSetFilterDropDownList();

	// Multi-dataset encoding: the same column in two different datasets must be encoded (and
	// attributed) against the encoder of its own dataset, per the .meta dataSetId provenance.
	void	testPerDataSetEncodingUsesOwnDatasetEncoder();

	// Option provenance: AnalysisBase must gather the dataSetId -> filterId pairs from the .meta
	// of its bound values (with -1 for options that carry no filterId).
	void	testAnalysisBaseReferencedDataSets();

	// Engine read-queue: the per-dataset slices are handed out exactly once, in order, and an empty
	// queue restores the legacy single-dataset read-path.
	void	testMultiDataSetQueueHandout();

	// Request-boundary discipline: filling the queue through a real prepareMultiDataSetRun
	// and clearing it through the very call the syntax bridge entry and Engine::receiveAnalysisMessage
	// make (setMultiDataSetQueue({})) must leave nothing for the next request - a half-consumed
	// aware queue can never leak into a later (non-aware) read.
	void	testMultiDataSetQueueClearedAtRequestBoundary();

	// Encode-boundary per stamp: prepareMultiDataSetRun encodes each option against
	// the VIEW of the filter its .meta filterId stamp names, not the shown encoder; un-stamped
	// options dual-read back to the shown-filter fallback. The landmine case - a form whose HOST
	// filter is neither the shown dataset nor its shown filter - must still encode in the host's
	// namespace and decode through the one global table.
	void	testPrepareMultiDataSetRunEncodesPerStampView();
	void	testGeneratedEngineJsonSidecarDrivesRunAndIsStrippedForR();
	void	testPerTermMixedProvenanceEncodesViaOwnViews();
	void	testContainerSidecarWalkAndClassicEncoderStaysCurrentEncoder();
	void	testPlaceOptionFilterIdsCollisionDemotion();
	void	testPreAttachOptionsParkAndAreNeverReadForBehaviour();
	void	testProviderUpdateParticipationKeepsForeignStamps();

	// (the FactorsForm deferral closed): per-factor provenance transport. The
	// factors option's sidecar is an array-of-arrays (element i = factor i's per-term array,
	// FactorsFormBase::createFilterIds); the engine walk resolves it factor-positionally then
	// term-positionally via the documented array-of-objects discriminator, the collector walks
	// the nested arrays, and the flat families keep byte-identical shapes (no-misfire pins).
	void	testPerFactorProvenanceEncodesViaOwnViews();
	void	testPerFactorSidecarCollectorAndDiscriminatorNoMisfire();

	// the final Storage format - per-term {name, filterId?, types} objects for the
	// term families (simple, interaction, row-bearing; optionKey kept, row children kept), the
	// single JSON->Terms applier accepting BOTH the new Storage shape and the legacy Engine-shape
	// input with byte-identical semantics there, and lossless Storage-json -> parse -> regenerate
	// round trips - including the flagship same-name-different-filter twins (x@11 + x@12 must not
	// dedupe through a save/reload cycle; strict Term equality makes this real).
	void	testStorageTermShapeAndRoundTrip();
	void	testApplierAcceptsEngineAndStorageShapes();
	void	testRelatedValuesPerTermRowKeying();

	// NO stamp migration - old released options (plain names, no filterIds
	// anywhere) must parse to all-`-1` terms and encode end-to-end through the host-bound fallbacks
	// exactly like a non-aware run today (engine walk hits the shown-filter view / current
	// encoder, queue holds only the analysis' own slice), and a sidecar id that no longer
	// resolves (a stale/foreign filterId LOADED from the Storage format - those survive
	// restamp by design) must degrade through the very same fallback, never
	// crash and never queue a phantom slice.
	void	testReleasedOptionsEncodeViaLegacyFallbackAndDeadStampsDegrade();

	// the legacy bare-prefix result decoder - best-effort read-side shim for
	// PRE-EXISTING persisted results (released .jasp files can hold JaspColumn_<i>_Encoded
	// tokens). Unchanged columns decode, churned/removed ones stay raw, current D-tokens are
	// invisible to it, and NOTHING it materializes registers into the global decode table
	// (single-writer rule, live decode stays strict-table).
	void	testLegacyResultTokenDecoder();

	// released-format .jasp fixture end to end - loads (legacy result tokens
	// decode on the unchanged columns, the dead one stays raw, missing module cleanly skipped,
	// no crash), re-save writes our own envelope, reload is lossless and the 7.x gate skips
	// the legacy sweep. testJaspArchiveVersionBlocksOlderBuilds stays green next to it.
	void	testReleasedFormatFileUpgradesOnLoad();

	// loadFilteredData provenance: the stamped filterId is globally unique and implies its
	// dataset, so it anchors the column lookup; a mismatching dataSetId is verification-only and a
	// dead dataSetId cannot pull the read to the wrong dataset. Without a filterId the legacy
	// name-based path must behave exactly as before.
	void	testLoadFilteredDataFilterFirstProvenance();

	// primarySliceKey: a real primary filter yields its id as the "primary" member, and when
	// no primary filter exists the member is ABSENT (jaspBase keys on !is.null - "" would read as
	// a bogus key).
	void	testPrepareMultiDataSetRunPrimarySliceKey();

	// A multi-dataset aware analysis has no single dataset: usesDataSet() must answer from the
	// referenced datasets of the .meta, not from (the absence of) its own filter.
	void	testAnalysisBaseUsesDataSetWhenAware();

	// and neither has dataSpec() - the results-header spec must be built from the
	// referenced datasets (workspace titles, deduped, own dataset first, " + " joined) instead
	// of early-returning "" on the single-dataset accessor that aware analyses refuse (whose
	// desktop implementation also logged a warning on every call).
	void	testAnalysisBaseDataSpecWhenAware();

	// File round-trip: dataset/filter ids come straight from the storage db and a .jasp restores
	// that db verbatim, so reopening (fresh Workspace over the same database) must hand back the
	// very same ids - saved provenance is simply still valid, and rebinding needs no repair pass:
	// the derived selection dependency (see tst_dataSetSelectionVariablesList.qml) stamps values
	// with the loaded selection from the very first bind. (This invariant is also why
	// Analyses::remapSavedProvenance and its side table were removed.)
	void	testDataSetFilterIdsSurviveStorageReload();

	// the syntax surface of the dataset selection options is human strings
	// only - bare dataset title for the default filter, dropdown label "title - filterName" for a
	// named one, exact-match lookup against the live workspace (never parsed, ids not enterable) -
	// including the reverse direction used by the wrapper render and the label-collision
	// precedence (bare titles win).
	void	testDataSetSelectionSurfaceMap();

	// Excel-style keyboard navigation in DataSetViewBase: the current cell, the selection
	// anchor, Tab/Backtab wrap and Ctrl+arrow edge jumps are the state machine the whole
	// data editor leans on - the QML delegates only render what this computes.
	void	testDataSetViewKeyboardNavigation();

	// Find & replace in the VISIBLE dataset: the shown cells walked in view order (row-major),
	// wrapping at the ends, matching the display text case-insensitively unless matchCase. The
	// columnfilter hides columns (their matches are not found), a row filter hides rows likewise,
	// and the counter reports total matches plus the current cell's 1-based position among them.
	void	testDataSetViewFindWrapsAndRespectsFilters();

	// Replace writes through the model's setData path (the in-cell editor's), never into computed
	// columns or virtual cells, and replaceAll applies every match as ONE undo step that restores
	// everything. With a real selection (more than the one cell a click always selects) only the
	// selected cells are replaced; a single selected cell is just the current cell (Excel semantics).
	void	testDataSetViewReplaceCurrentAndAll();

	// Go to row/column: a bare integer (or #N) jumps to that 1-based row number (as shown in the
	// row header) keeping the column, any other text resolves the column case-insensitively by
	// name first and by title second, keeping the row. Unknown input changes nothing.
	void	testDataSetViewGoToRowAndColumn();

	// Live row sorting in DataSetTableModel (the same live-view-state family as the column
	// name/type filters): scale numerically, ordinal by label-index, nominal by alphanumeric
	// label string, empties last in BOTH directions, re-sort on committed edits, dormant while
	// the sort column is hidden by the columnfilter and back once it is visible again.
	void	testDataSetTableModelRowSort();

	// The user-dragged column width is presentation state: persisted in the Columns table (with
	// a migration for older files) and round-tripped through dbLoad, <= 0 meaning auto width.
	void	testColumnDisplayWidthPersistence();

	// A freshly imported dataset carries the name of the file it came from as its user-facing
	// title ("my survey 2024" from "my survey 2024.csv"), through the same DataSetLoader::loadPackage
	// funnel every file import passes. A dataset that already has a title keeps it.
	void	testDataSetTitleTakenFromImportedFile();

	// The shown->raw index mapping of ExpandDataProxyModel is load-bearing for every edit: with
	// sorting and columnfiltering active, setData/removeRows/insertRows/pasteSpreadsheet through
	// the expanded model must land on exactly the right raw DataSet cells, and pasting into the
	// virtual area must append rows. Also covers the endless-ish blank-area growth.
	void	testExpandProxyMappingWithFilterAndSort();

	// The row sort lives on the Filter ("a filter is a dataset view"): two filters of one dataset
	// can carry different sorts, the shown filter's sort drives the data view and switching shown
	// filters swaps it, the spec survives a db round-trip, and undoing a sort change restores the
	// previous order (also in between two sorts, not just back to "no sort").
	void	testFilterSortPerFilterAndView();
	void	testFilterSortPersistsThroughDbRoundTrip();

	// The sort column is tracked by name, so a rename must carry the sort along (filter, db and view),
	// and another column that later takes the old name must not pick the sort up.
	void	testFilterSortFollowsColumnRename();
	void	testFilterSortUndo();

	// Sorted delivery to R: the raw row order the filter's SortedData computes (sort applied,
	// mask obeyed) must be exactly the order the data view shows for that filter when it is
	// made shown - per row AND per column value, empties last included. A filter without a
	// sort keeps delivering the mask path order.
	void	testSortedDeliveryOrderMatchesView();
	void	testSortedDeliveryTypedColumns();

	// The same invariant through the full engine read entry (rbridge_readDataSet): the R row
	// numbers and each column's values come out in the shown filter's sorted order (empties last),
	// while a filter without a sort keeps the raw mask order byte-for-byte.
	void	testSortedDeliveryThroughRBridgeRead();

	// A named filter whose mask lags the dataset (rows added, the filter reply not yet in) cannot
	// be honored by the delivery: the read must fall back to an unfiltered read - like it always
	// did for a not-yet-computed mask - instead of writing past the row buffers. The delivered
	// rows are still exactly what the view shows (extended mask + sort).
	void	testSortedDeliveryWithLaggingMaskFallsBack();

	// The write-back counterpart: an analysis reads SORTED, computes and writes a column - its
	// values (one per DELIVERED row) must land on exactly the raw rows they were delivered for,
	// unscrambled over both the mask and the sort. Filtered-out rows keep their empty value.
	void	testSortedWriteBackUnscrambles();

	// The write side of the lagging-mask fallback: with the mask lagging the dataset the READ
	// falls back to the raw unfiltered order, so the WRITE must be positional too - one value
	// per raw row, nothing scrambled over the stale mask or the sort, nothing wiped.
	void	testSortedWriteBackWithLaggingMaskWritesPositionally();

	//Sorted-delivery timing: how long one sorted read (delivery order + rbridge_readDataSet)
	//takes on the small debug.csv dataset and on a generated 100k-row random-float dataset,
	//and what a repeat read costs on top of the first one (the first read builds the sort
	//mapping once; a repeat read only re-checks the stamps, so the delta shows what the
	//delivery itself costs an analysis run that changes no data).
	//Timings are only logged; the assertions check order correctness, not speed.
	void	testSortedDeliveryTimingDebugDataset();
	void	testSortedDeliveryTimingRandom100kRows();

	//Find timing: what one findNext/matchInfo scan costs the data layer on the small debug.csv
	//dataset and on a generated 100k-row dataset (one scale column: per-row display compare,
	//nothing cacheable; one nominal column with a tiny label set: the label path - each label
	//display tested once, then an int read + a set lookup per row). Also logs what a repeat of
	//the same search costs (the find bar scans twice per keystroke: findNext + matchInfo).
	//Timings are only logged; the assertions check correctness, not speed.
	void	testFindTimingDebugDataset();
	void	testFindTimingRandom100kRows();

	// The status bar selection statistics (N / Missing / Sum / Mean) computed from the selection
	// ranges, skipping virtual cells, empty for a single cell.
	void	testSelectionStats();

	// A plain single-cell edit announces exactly one scoped dataChanged and NOTHING else: the
	// queued re-sort it triggers (labelsReordered, sort or no sort) must not end in
	// layoutAboutToBeChanged/layoutChanged when the rebuilt permutation is identical - that
	// churn would end every scoped edit with a full viewport rebuild. Under an active sort an
	// edit that DOES move rows must still announce the layout change, and one that moves no row
	// (stable sort, equal value) must not.
	void	testPlainEditDoesNotChurnTheView();

	// Reproduction of the macOS crash on sorting: any selection (the view always has one after a
	// click) made the first-ever layout change on the stack (the row sort) crash inside
	// QSortFilterProxyModel::sort, because the expanded proxy's virtual area breaks Qt's
	// persistent-index handling. Guards both the fix (no crash, layout changes still forwarded)
	// and the selection semantics (position-based across a sort, like a spreadsheet's).
	void	testSortWithSelectionSurvives();

	// Mouse press/drag semantics: pressCell/dragCell/releaseCell carry them all in C++ now.
	// Guards the shift+press bug (pressCell used to re-anchor, so shift+click just MOVED the
	// selection instead of extending it), shift+drag extend/shrink from one anchor, ctrl-toggle
	// never dragging, and plain presses re-anchoring.
	void	testDataSetViewMouseSelection();

	// dataChanged handling in the cached (data) view: text-ish role changes update the view in
	// place (no full rebuild) as long as the column size is unchanged, while a size change or a
	// role the renderer cannot reflect in place (grid lines, unknown roles) still recalculates
	// everything. Counted via headerData calls: a full calculateCellSizes queries it for every
	// column plus the row header, the in-place path only for the single width pre-check.
	void	testDataSetViewDataChangedUpdatesInPlace();

	// Scoped delivery of edits (slice b): a plain value edit announces exactly the edited cell
	// through dataChanged (no model reset, selection survives), while a structural edit (first
	// value into an empty column flips its type and creates a label) keeps the full reset.
	void	testDataSetPlainEditEmitsScopedDataChanged();

	// undo -> model: the editing commands the UI pushes land in the DataSet and undoing restores
	// it exactly (values, row/column counts). Small and quicktest-like: no QML, no view.
	void	testUndoCommandsLandInDataSet();

	// model -> view contract: every editing path announces itself with the right model signals -
	// a scoped dataChanged exactly covering the affected cells for non-structural edits, a reset
	// only for structural ones (growth, type flips, label-filter columns). Pins "apply it
	// everywhere" mechanically.
	void	testEditsAnnounceCorrectSignals();





	// Workspace::referencedFilterIdsInCode - the desktop-side scan that builds
	// the transient `referencedFilterIds` request sidecar: distinct resolved filter ids (self-
	// references included), bare names excluded, unresolvable refs skipped with the typed
	// first-error reported (the engine's run-time scan is the loud surface).
	void	testWorkspaceReferencedFilterIdsInCode();

	// rbridge_prepareSliceRunScript - the engine-side consumption of the sidecar:
	// surface forms rewritten into the referenced filter view's tokens, the queue = foreign
	// slices first (sidecar order, per-filter columns) + the own slice last, non-aware code
	// byte-identical to the legacy encode, and loud typed errors for stale/unresolvable refs.
	// Pure C++ (no R calls), hence unit-tested here; the out-of-process behaviour is pinned in
	// TestEngine's slice tests.
	void	testPrepareSliceRunScript();

	// ColumnEncoder::filterVectorToken / isFilterVectorToken - the reserved
	//filter-as-data namespace: exactly the composed shape matches, and the strict shape
	//check can never mistake a minted token (numeric middle slot), a truncated/malformed
	//shape or surrounding garbage for one.
	void	testFilterVectorTokenShape();

	// The import/sync batch defers the per-column model announcements: a
	//fresh N-column load costs ONE reset at batch end (plus columnsReorder's single
	//structural reset) instead of two per column (createColumn's refresh plus SortedData's
	//forwarded reset) - the storm that made a 256-column load emit hundreds of resets and
	//re-rebuild the viewport after every one of them.
	void	testImportDoesNotStormModelResets();

	// Workspace::filterByIdLive - the display-side lookup answers with LIVE filters only:
	//a filter that lives on purely as a db row (a named filter nobody has selected yet,
	//e.g. after a reopened file) is NOT attached by a browsing surface - no materialisation,
	//no filter object created. The run-time paths keep materialising via filterById.
	void	testFilterByIdLiveDoesNotMaterialise();

	// rbridge_prepareSliceRunScript - the filter-as-data side: the ("logical")
	//surface form is rewritten into the reserved filterVector token (never a column token),
	//the (datasetId, filterId) pair rides the OWN slice (a vector-only filter gets NO slice
	//frame - the mask is the data, not a row filter), the self-reference fails the
	//run loudly (trivially-TRUE verdict on the own frame / circular on a filter run), and
	//sidecar staleness is enforced like for column refs.
	void	testPrepareSliceRunScriptFilterVectors();

	// the editor-side catalog + validation surface of the qualified
	// grammar - Workspace::qualifiedColumnCandidates (every column of every filter of every
	// loaded dataset rendered through renderQualifiedColumnRef against the editor's context
	// filter: own context columns bare, everything else the minimal qualified form; the
	// ambiguous-name case forces the full 3-segment form; dead slices never offered; every
	// emitted code round-trips through resolveQualifiedColumnRef to the same filterId) and
	// Workspace::filterIdByName (the compute editors' context resolution).
	void	testQualifiedColumnCandidates();

	// the visual constructors' outward emission - ScriptNodeColumn::toR emits
	// the FULL qualified surface form ("Dataset"."Filter"."Column"("Type")) for outward nodes
	// (dataSetName set), composed from the resolved slice (Workspace::fullQualifiedColumnRef):
	// dataset-level and named-filter forms, the source column's type segment (+ wrapping)
	// without consulting the own-dataset type provider, serialization/clone round-trips, and
	// the loud stale-slice degradation (stored names kept, typed unknownDataSet at scan).
	// Own-dataset nodes stay byte-identical (the known-red golden payloads must not move).
	void	testScriptConstructorQualifiedOutwardToR();

	// the constructors' filter-as-data emission - ScriptNodeColumn with
	// isFilterRef emits the full "Dataset"."Filter"("logical") surface form (no
	// as.character/as.integer wrapping: the filter's logical vector wraps as nothing), the
	// dataset title resolved LIVE from the stamped id (a rename is followed; only a gone
	// dataset degrades to the stored names - the loud unknownDataSet surface), the default
	// filter as the internal DEFAULT_FILTER spelling, and the filter refs collected by the
	// sidecar scan like any other reference.
	void	testScriptConstructorFilterRefToR();

	// the filter-as-data node/model mechanics - serialization and clone round-trips of the
	// filterRef/dataSetId/filterId stamps, the boolean drag keys (a filter-ref root passes
	// allBoolean where a plain column root still fails it), and
	// ScriptConstructorModel::seedComputedDataSetDefault (ComputedDataSet + empty slate ->
	// exactly one data.frame node with a trailing empty slot, no undo command, idempotent,
	// no-op in the other modes).
	void	testScriptConstructorFilterRefModelAndSeed();

	// the filter-as-data grammar + the accordion catalog - ("logical")/("boolean")
	// tails on the 2-segment form resolve to the filter (filterAsData, ids filled; both
	// spellings accepted), 3-segment + tail is a typed error, untyped refs still mean
	// COLUMNS (columns win name conflicts - only the tail selects the filter), the emitted
	// forms resolve back through the sidecar scan, fullQualifiedFilterRef (live title by
	// id, verbatim fallback title, empty filterName -> DEFAULT_FILTER) and
	// Workspace::paletteCatalog (THE TAB ORDER: ascending dataset id, default filter first
	// then the named ones in registration order, all filters incl. the default flagged,
	// every column exactly once per dataset - no context-first reshuffling).
	void	testQualifiedFilterRefGrammarAndCatalog();

	// cross-dataset dependency invalidation - a qualified reference that was
	// valid when typed can be invalidated WITHOUT any edit on the editor side, and every kind
	// invalidates LOUDLY and TYPED (no tombstoning): a renamed referenced filter (the
	// Filter::nameChanged -> Workspace::filterNameChanged relay), an unloaded dataset
	// (deleteShownDataSet), and column churn. Per invalidation kind, the scanner's first
	// typed error names the missing slice (the same message the engine fails the run with).
	void	testQualifiedRefInvalidatedByFilterRename();
	void	testQualifiedRefInvalidatedByDataSetUnload();
	void	testQualifiedRefInvalidatedByColumnChurn();

	// (the single JSON->Terms parse chokepoint): a STRING term
	// component that *is* a qualified surface form resolves into a TYPED term - the
	// plain column name plus its filterId (ids only) - so same-name terms from different
	// filters stay distinct through parse/bind; bare components and non-references pass through
	// untouched, the ("Type") segment wins over the positional type, uniform-qualified
	// interaction rows stamp as one term and anything mixed/unresolvable fails the parse LOUDLY
	// with the typed message. Storage roundtrip keeps the ids.
	void	testQualifiedTermComponentsParseTyped();

	// RSyntax term emission - terms stamped outside the emission context (the
	// analysis' own filter) render as the qualified minimal forms (backtick-wrapped in
	// formula text, quote-escaped in the addQuotes list() path, byte-identical bare for -1 and
	// own-context terms); the formula text parser keeps qualified forms verbatim (quote-aware
	// separator split) so the re-parse resolves through the applier into typed terms
	// again - the full emission->re-parse roundtrip.
	void	testQualifiedTermEmissionMinimalFormsAndReparse();

	// the bridge leaves the raw options JSON of its parse on the form; a
	// selection host registering after that parse (async instantiation, the late-host case) resolves
	// its own option out of the pending JSON and writes the filter id into the bound values
	// immediately - dead hosts are pruned from the registry at read.
	void	testSelectionRegistryLateHostAppliesPendingValue();

	// (chunk-4 finding #1): a control registered on the form and destroyed later
	// must not stay in the form's control caches - the destroyed signal prunes _controls,
	// _dependsOrderedCtrls and the error-message references synchronously, so the passes that
	// walk them (clearFormErrors, filterByNameDone, usedVariables, the setAnalysisUp/bind pass)
	// never dereference freed memory, and the freed option name is reusable.
	void	testDeadControlsArePrunedFromFormCaches();

	// a Term carries the filterId it was selected through (-1 = unqualified) and
	// it is part of identity: same-name terms from different filters never compare equal, Terms
	// lookups distinguish stamped terms but keep the host-bound fallback (an unqualified lookup matches
	// on name), moves/copies carry the id and combination terms inherit it when uniform. No JSON
	// wire field: options stay byte-identical until Phase 3's generators.
	void	testTermFilterIdIsPartOfIdentity();

	// the selection-host registry on AnalysisForm is introspectable (count/list in
	// registration order, per-option names kept) and unregisters eagerly on destruction - the
	// foundation (AnalysisBase as VariableInfoProvider) aggregates over.
	void	testSelectionHostRegistryIntrospection();

	// AnalysisBase implements VariableInfoProvider over that registry -
	// 0 hosts fall back to the analysis' own filter, 1 host (deduped) delegates to that filter's
	// live namespace (handle resolved per use, never cached), >1 distinct filters give the merged
	// union view (same-name columns from different filters coexist; columnEncoder/providerModel
	// return nullptr for the merged case) - and selectionNamespaceChanged() tracks the aggregate.
	void	testAnalysisProviderAggregatesSelectionHosts();

	// a saved .jasp carries the 7.0.0 archive version (major bump: older
	// builds must reject aware files via JASPImporter::isCompatible's major-version gate, not try
	// to misread them), and a same-build round trip opens.
	void	testJaspArchiveVersionBlocksOlderBuilds();

	// Filter ownership: removeFilter must unregister (no dangling pointer in _filters) and
	// runFilters() must stay safe afterwards.
	void	testFilterRemoveFilter();

	// Column-aware runFilters: editing a column a filter does not use must NOT invalidate it,
	// while used columns (R filter) and label-filtered columns (default filter) must.
	// Guards against under-invalidation in DataSet::runFilters(editedColumn)/Filter::columnUsed.
	void	testRunFiltersColumnAware();

	// Chained filters: a filter whose code reads another filter's mask ("F.logical") is a
	// CONSUMER of that filter. Editing the input invalidates the consumer, the consumer's run
	// is deferred until the input's reply lands (never computed against a pending mask), and
	// the reply dispatches it.
	void	testChainedFilterInvalidationAndGate();

	// The same walk for the other consumer kinds: a computed column reading a filter's mask
	// (targeted: an unrelated computed column must not be touched) and a computed dataset with
	// the filter as its input.
	void	testFilterConsumersInvalidatedAndGated();

	// A reference cycle between filters must not storm: every member waits for every other
	// (dispatch gate), the loop message explains why nothing runs, and breaking the circle
	// clears it (and only it).
	void	testChainedFilterLoopWarning();

	// The loop detector's edges must be exactly the references that can stall the dispatch:
	// a filter's chain reference to its OWN namespace is legal (column/Row self-chains ride
	// the own slice; a mask self-chain fails loudly at run time), and a chain mentioned only
	// in a comment is no reference at all (the engine strips comments before running). Both
	// must not be reported as a loop.
	void	testFilterLoopDetectorSelfReferences();

	// Cross-dataset churn: a computed column / filter in another dataset referencing a column
	// through a qualified chain must re-run when that column's data changes, and must NOT when
	// an unrelated column changes.
	void	testCrossDataSetColumnChurnPropagates();

	// Closing a dataset unsticks the consumers that were deferred on its filters: their gate
	// opens (the reference now dangles -> the run fails loudly) and whatever the gate held
	// back dispatches, instead of stalling invalidated forever.
	void	testDataSetRemovalUnsticksConsumers();

	// The sticky results-changed flag must ignore the FIRST materialization (at file open the
	// in-memory mask is empty, so everything "differs" from it): a reopen may not re-mark the
	// consumer chains for a mask that is bit-identical to the stored one.
	void	testStickyResultsChangedNotPoisonedByFirstLoad();

	// A computed column's COMPUTE FILTER masks the slice its code evaluates over: the column
	// is a consumer of that filter even for bare-name code (no chain the scan could see), is
	// marked when the filter is invalidated, gated while it is pending, and dispatched by its
	// reply.
	void	testComputeFilterDependencyInvalidated();

	// Renaming a referenced filter kills every consumer's chain; the rename walk invalidates
	// them so the re-run surfaces the breakage loudly instead of leaving stale results.
	void	testFilterRenameInvalidatesConsumers();

	// The CSV importer's duplicate-name dedup: the old single-pass check left "A, A_2, A"
	// as "A, A_2, A_2", and ragged-row growth collided with literal V<n> headers.
	void	testCsvDuplicateColumnNamesAreDeduped();

	// TempFiles::createSpecific's id-overload carries the same containment check as the
	// (dir, filename) overload: a traversal name must be refused, a plain name must work.
	void	testTempFilesSpecificContainment();

	// Sync + export integration tests
	void	testSyncerExportModifyReimport();
	void	testSyncerExportModifyReimportChangesDetected();

	// keepMissingColsWhenSyncing: pins the current semantics, including the fact that the kept columns
	// accumulate over the syncs of one session (see the --keepMissingColsWhenSyncing help text).
	void	testSyncKeepMissingColumns();

	// AsyncLoader FileEvent sync flow test
	void	testFileSyncerFullAsyncFlow();

	// SQLite database sync test
	void	testSyncerDatabaseSyncFromSQLite();

	// Closing/removing datasets and workspaces must never crash (regression for the dataset-close crash
	// and the workspace teardown paths).
	void	testCloseWorkspaceAndDataSets();

	// The PRO command-line chain: open a .jasp file and synchronize it with a data file afterwards.
	// Nothing is loaded yet when that chain is set up, which is exactly the condition
	// MainWindow::_open has to handle.
	void	testCliSyncExportChainFromFreshWorkspace();
	void	testCliSyncExportChainFailsOnBadDataFile();
	void	testCliSyncExportWaitsForAnalysesToSettle();

	// The user's flow: open a csv, edit a cell (synching switches off), save as .jasp, close, reopen.
	// Both the synching-off and the hand edit must survive that round trip: opening the saved file
	// used to force the synching back on and immediately re-import the csv over the edit. Must stay
	// below the locale-sensitive data tests (constructing a MainWindow installs the interface-locale
	// hooks process-wide) and next to the other MainWindow-constructing tests, which carry the same
	// constraint - see testMainWindowShowsFilterWindow's note about being last.
	void	testManualEditsSurviveSaveAndReload();

	// The complement of the above: a workspace saved with the synching ON must come back synched,
	// with the watcher re-armed but WITHOUT re-importing the (unchanged) data file - and it must
	// catch up when the file did change while JASP was closed.
	void	testSavedSynchingReopensWithoutReimport();

	// The msg's of an Upgrades.qml (above the form and on a control) have to be on the analysis
	// before it is added to the Analyses model, because that is where its form gets created.
	void	testUpgradeMsgsAreSetBeforeAnalysisIsStored();

	// A mistake in an Upgrades.qml (like two Upgrades from the same version) must give a warning, and not
	// terminate JASP because the error was thrown while Qt was still creating the QML.
	void	testBrokenUpgradesQmlGivesWarning();
	void	testDataLibraryFromModules();

	// R syntax carries the version it was written for: the Upgrades.qml of the module of the analysis alone
	// (no Upgrader, no DynamicModules) brings its options up to date, one Upgrade after the other.
	void	testRSyntaxOptionsAreUpgradedByTheirModule();

	// The values in R syntax are what R reads back: every digit of a number, NaN and Inf as R writes them, and strings
	// with their quotes and backslashes escaped.
	void	testRSyntaxValuesAreReadBackByR();

	// In a formula, an interaction of a name that needs backticks (Dose:`Puppy love`) gives that name without them, as
	// the name alone (`Puppy love`) does.
	void	testFormulaInteractionOfBacktickedNames();

	// A module loaded from a folder (the syntax bridge's parseDescription, jaspTools): a source checkout has its
	// files in inst/, an installed package (what covr tests) at its root.
	void	testModuleFromFolder_data();
	void	testModuleFromFolder();
	void	testModuleJaspVersionRange_data();
	void	testModuleJaspVersionRange();

	// ScriptConstructor (drag-and-drop filter / computed column model) regression tests.
	// These replace the old QML FilterConstructor and must stay byte/behaviour compatible with the
	// JSON stored in .jasp files and the R code that gets sent to the engine.
	void	testScriptConstructorRoundTrip();
	void	testScriptConstructorGoldenR();
	void	testScriptConstructorCompleteness();
	void	testScriptConstructorUndo();
	void	testScriptConstructorGobble();
	void	testScriptConstructorDefaultFilterJson();
	void	testScriptConstructorAllowedColumnTypes();
	void	testScriptConstructorRowFunctionFreeSlot();

	void	testScriptConstructorDataFrameToR();

	void	testDatasetRecipeRCode();

	// Malformed constructorJson (corrupt .jasp files) must never throw or crash: garbage is
	// rejected, mistyped/corrupt formulas are skipped.
	//What was filled in for a recipe but not applied is kept while another data set is shown.
	void	testUnappliedRecipeIsKept();
	void	testMergeRecipeKeepsItsJoins();
	void	testUnappliedMergeFollowsItsOwnInput();
	void	testScriptConstructorRobustJson();

	// "Best spot" drop resolution: a drop without an explicit target fills the leftmost
	// empty accepting slot, working left-to-right / top-to-bottom through the formulas.
	void	testScriptConstructorLeftMostEmpty();

	// The function palette of each mode matches the old QML constructors: the filter never offered
	// the computed-column transforms, cut/replaceNA or the random-data generators.
	void	testScriptConstructorFunctionPalette();

	// ColumnRefClassifier: the R code view's column-reference highlighting must use exactly
	// the oracles the engine resolves references with (the reference-chain catalog + the
	// strict decode table + the context namespace's bare names) - here without any rendering.
	void	testColumnRefClassifier();


	// A number literal's inline editor shows the value in full, and committing it unchanged (a
	// focus loss) keeps the exact value.
	void	testScriptConstructorNumberLiteralText();

	// Operator slots take their drop keys for the constructor's mode: the left side of %|% takes
	// the condition (boolean) in a filter, but the values to split (number) in a computed column.
	void	testScriptConstructorModeDropKeys();

	// ==/!= compare like with like: once one side is filled, the other only accepts what it offers.
	void	testScriptConstructorMirroredKeys();

	// length() takes booleans too, as the old computed-column palette's "string:number:boolean" did.
	void	testScriptConstructorLengthAcceptsBooleans();

	// A dragged formula leaves the formula rows: a relayout during the drag does not snap it back,
	// and a cancelled drag (the columns model changed) gives it its row back.
	void	testScriptConstructorDragKeepsFormulaRows();

	// The per-row root drop spots ("place as its own row"): one below each formula row (a
	// single default one when empty), a precise drop inserts at that position, undo/redo
	// round-trips, and the computed-column one-formula cap still rejects at apply time.
	void	testScriptConstructorRootDropSpots();

	// Root spots only ever match a PRECISE hit: an empty-space drop still resolves to
	// nothing (-> root insertion + gobble-left) and a drop on a formula body resolves to
	// that formula's own slot, never to a root spot.
	void	testScriptConstructorRootSpotPreciseHitOnly();

	// moveNode with a Root target: the target index counts pre-detach positions, so
	// dropping a row onto the spot directly below itself is a no-op.
	void	testScriptConstructorMoveNodeRootIndex();

	// The accordion's per-slice "Row" pseudo-column prototypes: one per filter slice
	// (stamped, or bare under the context filter), drag -> isRowRef node with the expected
	// qualified / bare R emission.
	void	testScriptConstructorRowRefPalette();

	// isRowRef nodes serialize stably and emit the slice chain ("DS.F.Row") or the bare
	// context form ("Row").
	void	testScriptConstructorRowRefRoundTrip();

	// Zooming (Ctrl+=/-/0, the preferences' Zoom %) must rescale the open constructor LIVE:
	// its metrics follow JaspTheme::uiScale, fonts are re-applied over the rebuilt items and
	// zooming back returns the exact same geometry (no drift). The qmltest harness is
	// window-less and cannot assert geometry (AGENTS.md), so the C++ view is driven directly.
	void	testScriptConstructorUiScaleRelayout();

	// Boots the real QML MainWindow headlessly, loads a dataset and shows the filter window
	// (which instantiates the C++ ScriptConstructorView). Serves as a profiling harness for
	// the ScriptConstructor initialization path (use with JASP_TIMER_USED=ON) and as a
	// regression test that the full UI bootstrap + filter window opening works headlessly.
	// Afterwards it opens the preferences' "Interface" page and checks the currency controls:
	// JASPDoubleValidator must not round a value with too many decimals away (QDoubleValidator::fixup), whatever the locale.
	void	testDoubleValidatorKeepsRejectedValue();

	// Hardening regression tests (1.0 release review): each pins one of the invariants
	// documented in AGENTS.md, so a reverted guard fails a test instead of only a fuzzer.
	// NB: these must stay above testMainWindowShowsFilterWindow - that test leaks its
	// MainWindow on purpose (DataSetPackage singleton included), so anything constructing
	// a DataSetPackage afterwards would throw.
	void	testSchemeHandlerUtils();			///< jaspPersona/plot/img containment: traversal, symlink escape, resolved-path extension checks
	void	testJsonKeepOriginalOnParseFailure();	///< unparseable stored JSON is kept, never rewritten to "null" (filter JSON, constructorJson)
	void	testSaveTextToFilePinning();			///< the results page can only save to paths this session handed out
	void	testCsvLargeFileBufferRefill();			///< determineNumRows refills both buffer ends: >64KB csv keeps its exact row count
	void	testJaspEncryptDecryptRobustness();		///< crafted encrypted .jasp files throw catchable runtime_errors, never read OOB
	void	testUtf8EncodersGoldenTable();			///< golden in->out table for the manual UTF-8 encoders that replaced std::wstring_convert (byte-exact, platform-independent: no std-behaviour oracle)
	void	testReferenceChainCollisionDetected();	///< a column named like another column's delivery-type variant collides on the same chain text: reported, first claim still wins

	// The tooltip MouseArea every JASPControl creates for itself must be created with this control
	// as its visual parent before the inline component's bindings are evaluated: a plain create()
	// evaluates `anchors.fill: parent.mouseAreaZone` while `parent` is still null, one
	// "TypeError: Cannot read property 'mouseAreaZone' of null" per created control.
	//
	// Modules::EntryBase shadows QQuickItem's `enabled` with its own menu-entry flag, which the QML
	// engine announces once per run ("qt.qml.propertyCache.append: Member enabled of the object
	// Modules::EntryBase overrides a member of the base object"). The shadow is deliberate (module
	// Descriptions bind `enabled:` on their entries), so the property must be declared in a way Qt
	// accepts as an intentional override and keeps silent about.
	//
	// Both slots create their QML in a bare engine of their own, which makes them the first
	// Controls-2 QML of the process: run them after all the other MainWindow-constructing tests
	// (their QQuickStyle::setStyle must not end up after QML was already loaded) but before
	// testMainWindowShowsFilterWindow, which must stay last.
	void	testControlMouseAreaBindingSeesItsParent();
	void	testEntryBaseEnabledPropertyDoesNotTriggerShadowWarning();

	// Windows .xlsx live-sync resilience & thread-safety regression tests
	void	testExcelSyncPreservesDataOnReadFailure();
	void	testExcelSyncRetriesTransientLock();
	void	testSyncerSurvivesAtomicRename();
	void	testSyncerDebouncesBurst();
	void	testExcelDetectsEncryptedContainer();
	void	testExcelClosesHandleOnParseError();
	void	testSyncerThreadAffinityAfterAsyncLoad();
	void	testDeferredBatchEmitsColumnTypeChanged();
	void	testFailedAsyncOpenDeletesWorkspaceBeforeCompleted();

	// a broken preferences QML only ever surfaced as "Received QML warnings" in a real run
	// (twice), while every non-UI test stayed green. It clears the JASP_TEST_BACKENDLESS flag
	// the command-line chain tests leave behind (why it used to fail in full runs but not on
	// its own) and must stay the last test: only one QML MainWindow can exist per process, and
	// this one leaks on purpose because the binary exits right after the slot.
	void	testMainWindowShowsFilterWindow();

private:
	DataSetPackage		*	_pkg		= nullptr;
	Importer			*	_importer	= nullptr;
	bool					_newPkgWithDataSet();
	void					_sortedDeliveryTimingTest(bool useDebugCsv);	///< Shared body of the two sorted-delivery timing tests
	void					_findTimingTest(bool useDebugCsv);				///< Shared body of the two find timing tests
	bool					_checkDoSyncFake();
	static bool				_writeTextFile(const QString & path, const QByteArray & contents);
	QSignalSpy			*	_newMainWindowWithExitSpy(MainWindow *& mw, bool batchRun = true);
	static QString			_writeUpgradeTestModule(const QString & moduleName, const QByteArray & upgradesQml);
	static bool				_batchErrorsAreOnlyMissingModules(MainWindow * mw);
	QQuickItem			*	_findQuickItemByName(const QString & objectName);
};
