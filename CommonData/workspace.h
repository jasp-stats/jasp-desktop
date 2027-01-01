#ifndef WORKSPACE_H
#define WORKSPACE_H

#include <functional>
#include <set>
#include <QPointer>
#include <string>
#include "dataset.h"
#include "recipeparamsmodel.h"
#include "datasetbasenode.h"
#include "databaseinterface.h"

// --- user-qualified column references -------------------------------
// The reference grammar for code that references columns/filters across datasets is the
// extended bare-name grammar implemented by referenceChainCatalog():
//
//   (DataSet name.)(Filter name.)Column name(.Type)   columns, .Type = delivery type
//   (DataSet name.)(Filter name.)logical              a filter's mask as data
//   (DataSet name.)(Filter name.)Row                  a slice's row numbers as data
//
// resolved live by referenceChainCatalog() and rewritten to tokens by the ColumnEncoder
// scan; the pieces are matched longest-first as whole keys, so the only precedence rules
// are the documented ones (columns win conflicts, own names win).

/// One resolvable reference of the extended bare-name grammar, built by
/// Workspace::referenceChainCatalog. The `chain` is what the user types and what the
/// constructor emits ("(DataSet.)(Filter.)Column(.Type)", the ".logical" filter-as-data
/// suffix, the "Row" row-numbers pseudo-column); the `token` is what the ColumnEncoder
/// scan rewrites it into. Everything is resolved live against the workspace per build -
/// the no-caching landmine - so renames are followed until a stored chain no longer
/// resolves, which fails the run loudly (names are the contract; the ids below are
/// provenance for the run's slice bookkeeping).
struct WorkspaceChainReference
{
    enum class Kind { column, mask, rowNumbers };

    std::string	chain;                  ///< the surface text, segments joined by '.'
    std::string	token;                  ///< the R token it rewrites into
    int			dataSetId	= -1;
    int			filterId	= -1;      ///< the filter whose slice/frame carries the reference
    std::string	columnName;            ///< the column ("" for mask and rowNumbers references)
    columnType	type		= columnType::unknown;  ///< requested delivery type (unknown = the column's own)
    Kind		kind		= Kind::column;
};

/// The constructor accordion's palette catalog (Workspace::paletteCatalog). WHY these exist
/// next to qualifiedColumnCandidates: the column pickers enumerate the (filter, column)
/// namespace product - each filter is its own namespace there, so the same column appears
/// once per filter. The accordion groups by DATASET instead: one entry per dataset with ALL
/// its filters (each referenceable as data via the filter-as-data form) and ALL its columns
/// ONCE, in THE TAB ORDER (ascending dataset id like the tabs above the data; the default
/// filter first, then the named ones). The QML pickers keep using
/// qualifiedColumnCandidates unchanged. The filters carry both handles: `name` is the
/// referenceable surface handle (Filter::name, never the translatable "Default filter"
/// title), `title` is display-only.
struct WorkspacePaletteFilter
{
    int		id			= -1;
    QString	name;					///< Filter::name - what the surface grammar's filter segment carries
    QString	title;					///< display title ("Default filter" for the default filter)
    bool	isDefault	= false;
    ///< Every slice offers its 1-based row numbers as data (the "Row" pseudo-column, chain
    ///  "DS.F.Row" / bare "Row"). The numbers are static per slice - the mask delivery
    ///  already applies the filter - so even the CONTEXT filter's entry is draggable (no
    ///  circularity, unlike the context filter itself).
    bool	hasRow		= true;
};

struct WorkspacePaletteColumn
{
    QString	name;
    int		type = 0;				///< static_cast<int>(columnType)
};

struct WorkspacePaletteDataSet
{
    int										id		= -1;
    QString									title;
    std::vector<WorkspacePaletteFilter>		filters;
    std::vector<WorkspacePaletteColumn>		columns;
};

class Workspace : public DataSetBaseNode
{
	Q_OBJECT
	
	Q_PROPERTY(bool				dataMode			READ dataMode			WRITE setDataMode			NOTIFY dataModeChanged		)
	Q_PROPERTY(bool				showRSyntax			READ showRSyntax		WRITE setShowRSyntax		NOTIFY showRSyntaxChanged	)
	Q_PROPERTY(DataSet		*	shownDataSet		READ shownDataSet									NOTIFY shownDataSetChanged	)
	Q_PROPERTY(LongToWideParams *	longToWideParams	READ longToWideParams	CONSTANT) ///< editor state of the long-to-wide recipe pane
	Q_PROPERTY(WideToLongParams *	wideToLongParams	READ wideToLongParams	CONSTANT) ///< editor state of the wide-to-long recipe pane
	Q_PROPERTY(MergeParams	*	mergeParams			READ mergeParams		CONSTANT) ///< editor state of the merge recipe pane
	Q_PROPERTY(Column		*	shownColumn			READ shownColumn		WRITE setShownColumn		NOTIFY shownColumnChanged	)
	Q_PROPERTY(Filter		*	shownFilter			READ shownFilter		WRITE setShownFilter		NOTIFY shownFilterChanged	)
	Q_PROPERTY(VariableInfo *	varInfo				READ varInfo										CONSTANT					)
	Q_PROPERTY(QVariantList	inputFilterDropDownList READ inputFilterDropDownList						NOTIFY inputFilterDropDownListChanged	)
	///Every filter of every dataset in the workspace as {value: filterId, label: "DataSet - Filter"} entries,
	///for the multi-dataset aware dataset/filter selection (see VariablesForm::dataSetSelection). Selecting a
	///dataset always means selecting one of its filters, hence filters and not just datasets here.
	Q_PROPERTY(QVariantList	dataSetFilterDropDownList READ dataSetFilterDropDownList					NOTIFY dataSetFilterDropDownListChanged	)
	
	// Emit signals also in refresh
	
public:
	explicit Workspace(QObject *parent = nullptr);
	~Workspace();
	
			DatabaseInterface	 &	db();
	const	DatabaseInterface	 &	db() const;
	
			bool					dataMode()				const	{ return _dataMode;		}
			bool					showRSyntax()			const	{ return _showRSyntax;	}
			
			int						rowCount(		const QModelIndex &parent = QModelIndex())										const	override { return _dataSets.size(); }
			int						columnCount(	const QModelIndex &parent = QModelIndex())										const	override { return 1; }
			QVariant				data(			const QModelIndex &index, int role = Qt::DisplayRole)							const	override;
			
			VariableInfo		*	varInfo() const { return _varInfo; }
			
			void					setDataMode(		bool mode);
			void					setShowRSyntax(		bool showRSyntax);
			
			void					dbLoad(std::function<void(float)> progressCallback = [](float){}, Version doUpgradeFrom = Version());
			void					dbUpdate();
			void					dbDelete();
			
			bool					checkForUpdates(std::function<void(float)> progressCallback = [](float){});
			
				
			DataSet				*	shownDataSet()	const;
			LongToWideParams	*	longToWideParams()	const { return _longToWideParams; }
			WideToLongParams	*	wideToLongParams()	const { return _wideToLongParams; }
			MergeParams			*	mergeParams()		const { return _mergeParams; }
			DataSets				dataSets()		const;
			DataSet				*	dataSetById(int id) const;
			DataSet				*	dataSetByName(const std::string & name) const;
			///< Exact match on the user facing title (unique per Workspace::setTitle); syntax-mode
			///< dataset selection refers to datasets by name.
			DataSet				*	dataSetByTitle(const QString & title) const;
	///< Resolves live objects first, then lazily materialises named filters from the storage db
	///< (a reopened .jasp only loads default filters; the row id stays the invariant).
	Filter				*	filterById(int id);
	///< Non-materialising display-side lookup (live objects only): the constructor's palette,
	///  context resolution and tooltips must never attach another dataset's stored filter -
	///  that mutation is reserved for the run-time paths, which keep using filterById.
	Filter				*	filterByIdLive(int id) const;
			///Returns title if no other dataset already has that title, otherwise appends " (n)" with an incrementing n until it is unique. exclude lets a dataset check against the others without matching against its own current title.
			QString					makeDataSetTitleUnique(const QString & title, DataSet * exclude = nullptr) const;
			
			Column				*	shownColumn() const;
			Filter				*	shownFilter() const;
			void					setShownColumn(Column *newShownColumn);
			void					setShownFilter(Filter * newShownFilter);
			void					initializeComputedColumns();
	///True if making 'me' depend on 'target' (as defaultInputFilterId) would create a cycle among
	///the computed datasets. Used to PREFER loop-free candidates when picking an input (loops are
	///never refused anymore - same philosophy as computed columns).
	bool							wouldCreateComputedDataSetLoop(DataSet * me, DataSet * target);
	///True if any cycle exists among computed datasets; fills errorMessage. Used by
	///refreshComputedDataSetLoopWarnings.
	bool							computedDataSetsHaveLoop(std::string & errorMessage);
	///< All datasets whose data feeds `ds` (when computed): the persisted default input
	///< (defaultInputFilterId) plus every dataset referenced through qualified references in its
	///< rCode (the live list - the code is the only place those inputs are stored). Non-const on
	///< purpose (see qualifiedColumnCandidates): filterById may materialize named filters.
	std::vector<DataSet *>			computedDataSetInputDataSets(DataSet * ds);
	///< Keep the diagnostic loop message in sync with reality: set it on the invalidated
	///< participants while a cycle exists among the computed datasets, clear it again (and only
	///  it) once the circle is broken. Loops are a warning, never a refusal (same philosophy as
	///  computed columns).
	void							refreshComputedDataSetLoopWarnings();

	// --- the filter-dependency walks (a filter as INPUT of other filters / computed columns /
	//     computed datasets). The reference scan is the single source of truth for what reads
	//     what; the walks below only invalidate and (de)queue dispatches, the engine still
	//     resolves every reference against the live workspace at run time. -------------------
			///< The filters a FILTER's run code reads: BOTH halves (the hand-written rFilter
			///  and the constructor-generated generatedFilter), scanned with the filter's own
			///  id as the bare-name context - exactly what the dispatch side stamps into the
			///  request's referencedFilterIds sidecar.
			std::set<int>					referencedFilterIdsForFilter(const Filter * filter);
			///< The filters a computed column's run code reads. Its compute filter is the
			///  bare-name context, exactly like the dispatch side (EngineSync::computeColumn).
			std::set<int>					referencedFilterIdsForComputedColumn(const Column * column);
			///< The dispatch gate for chained filters: true when every filter `filter`'s run
			///  code reads is currently validated (live and not invalidated). A filter must
			///  not run while an input filter's fresh mask is still pending - the run would
			///  bake the stale mask into its result. References that do not resolve to a live
			///  filter (deleted, or a stored filter this process has not materialised) count
			///  as settled: the run fails loudly on them, waiting for a ghost would stall the
			///  chain forever. `ignoreFilterId` (a filter being removed right now) does not
			///  count as pending either.
			bool							filterInputsSettled(const Filter * filter, int ignoreFilterId = -1);
			///< Same gate for a computed column (its compute code's references).
			bool							computedColumnInputsSettled(const Column * column, int ignoreFilterId = -1);
			///< T1: `filter` was invalidated. Emits its run request when its own inputs are
			///  settled (otherwise the request stays deferred until they are - see T2) and
			///  marks every consumer invalidated: chained filters, plus the computed columns
			///  and computed datasets that read its slice. Consumers dispatch only when their
			///  own inputs have settled, so no consumer ever runs against a pending mask.
			void							propagateFilterInvalidation(Filter * filter);
			///< T2: `filter`'s reply was consumed (it validated). `resultsChanged` says whether
			///  the mask the consumers read actually changed (the sticky flag from
			///  dbLoadResultAndError): if so every consumer that is not already invalidated is
			///  re-marked (its results are stale now) - unless the reference graph has a
			///  cycle, where re-marking would ping-pong forever and the loop message takes
			///  over instead, exactly like computedDataSetSucceeded. Then (always) every
			///  consumer that is invalidated and whose inputs are now all settled is
			///  dispatched: the requests T1 deferred, and the consumers just re-marked.
			void							propagateFilterValidation(Filter * filter, bool resultsChanged);
			///< A filter is about to be removed (still in the workspace, so the reference
			///  scan can still see who reads it): whatever its consumers' dispatch gate held
			///  back on it dispatches now, ignoring the doomed filter - a dangling reference
			///  counts as settled and fails loudly at run time, which beats stalling forever.
			///  `clearingInputDatasets`: the caller also clears the defaultInputFilterId of
			///  computed datasets that had the doomed filter as input (removeFilter and
			///  deleteShownDataSet do) - those are skipped, their run is forbidden anyway.
			void							onFilterRemoved(Filter * removed, bool clearingInputDatasets = false, int doomedDataSetId = -1);
			///< The diagnostic loop message for cycles in the filter-reference graph (filters
			///  reading each other's masks/slices, directly or through other filters). Set on
			///  the stuck participants while a cycle exists, cleared (and only it) once the
			///  circle is broken. Loops are a warning, never a refusal: in a cycle every
			///  member waits for every other, so the dispatch gate alone already stops the
			///  storm - this only tells the user why nothing runs.
			void							refreshFilterLoopWarnings();
			///< Cross-dataset tail of a column churn in `churned`: computed columns and
			///  filters in OTHER datasets whose code references the churned columns through
			///  qualified chains get invalidated (their slice content changed; a rename or
			///  removal breaks their reference, which then fails loudly on the run - rcode
			///  texts are deliberately not rewritten). Same-dataset consumers are handled by
			///  the per-dataset walks (handleDataSetChanged / computedColumnSucceeded).
			void							propagateColumnChurnToOtherDataSets(DataSet * churned, const stringset & churnedColumns);
			///< A filter was RENAMED: consumers referencing it BY NAME (chained filters,
			///  computed columns, computed datasets - any dataset) have a dead chain now,
			///  which the reference scan can no longer see. A textual fallback (the old name
			///  as a path segment) invalidates them so the re-run surfaces the breakage
			///  loudly; constructor JSONs are patched separately.
			void							propagateFilterRenameToConsumers(Filter * renamed, const std::string & oldFilterName);
	///< Keep every constructor tree in sync with a column churn in `churned`: computed
	///< datasets' constructorJson (bare nodes only when `churned` is their input - bare names
	///< are the input dataset's columns), plus every filter's and computed column's
	///  constructorJson (bare = own dataset's columns); stamped nodes when they point at `churned`.
	void							patchConstructorJsonsForColumnChurn(DataSet * churned, const strstrmap & renamed, const stringvec & removed);
	///< Stamped constructor nodes carry the dataset's TITLE: rewrite them everywhere after a retitle.
	void							patchConstructorJsonsForDataSetRetitle(DataSet * retitled, const std::string & oldTitle);
	///< Stamped constructor nodes reference named filters BY NAME: rewrite them everywhere after a rename.
	void							patchConstructorJsonsForFilterRename(Filter * renamedFilter, const std::string & oldFilterName);
	static	Workspace			*	singleton() { return _singleton; }

	///< Translation hook for the user-facing loop messages below: CommonData is
	///  deliberately Qt-free, so tr() is unavailable and the English source text
	///  would ship untranslated (invisible to Weblate). The Desktop process
	///  installs a QCoreApplication::translate-based translator at startup; the
	///  Engine process never displays these strings and needs no hook (the
	///  default, with no translator installed, is the identity).
	static	void					setUserStringTranslator(std::function<std::string(const char *)> translator);
	///< Runs `english` through the installed translator (or returns it unchanged).
	static	std::string				userFacingString(const char * english);
	///< The two user-facing loop messages, minted lazily on first use (so the
	///  translator hook is already installed by then - static-init order would
	///  otherwise translate them before the Desktop sets the hook up). The
	///  identity comparisons against them compare the translator's output, which
	///  is deterministic within one run/locale.
	static	const std::string	&	computedDataSetLoopMessage();
	static	const std::string	&	filterLoopMessage();


public slots:
			void					refresh();
			DataSet				*	createDataSet();
			Column				*	createComputedColumn(const std::string & name, int dataSetId, int analysisId = -1, columnType type = columnType::unknown, computedColumnType desiredType = computedColumnType::analysis);
			DataSet				*	createComputedDataSet(const std::string & name, int defaultInputFilterId, computedDataSetType desiredType = computedDataSetType::rCode);
			Q_INVOKABLE int						shownDataSetId() const	{ return shownDataSet() ? shownDataSet()->id() : -1; }
			Q_INVOKABLE int						dataSetIdByName(const QString & name) const		{ DataSet * ds = dataSetByName(fq(name)); return ds ? ds->id() : -1; }
			Q_INVOKABLE QString					dataSetNameById(int id) const				{ DataSet * ds = dataSetById(id); return ds ? ds->name() : QString(); }
			///< The live DataSet object by name - how the dataset tab buttons bind their
			///< computed/computing state (spinner) to their own dataset, not just the shown one.
			Q_INVOKABLE DataSet	*				dataSetByNameQ(const QString & name) const	{ return dataSetByName(fq(name)); }
			///< The dataset-type dropdown's entries: {label, value} per computedDataSetType, in
			///  enum order - the recipes join this list without per-entry QML.
			Q_INVOKABLE QVariantList				dataSetTypeOptions() const;
			///< Column names of the dataset a filter belongs to (the recipe panes' column lists).
			Q_INVOKABLE QStringList					dataSetColumnNamesByFilter(int filterId);
			///< The same columns with their real stored types: [{name, type}] per column - the
			///  recipe panes' column lists show the type icon and compute override state from it.
			Q_INVOKABLE QVariantList				dataSetColumnInfoByFilter(int filterId);
			///< Re-read the shown dataset's constructorJson into the recipe param models (the
			///  panes call this on shownDataSetChanged and on type changes, where the old QML
			///  syncRecipeState ran). With keepUnapplied what was filled in but not applied yet is
			///  kept with its dataset, and is there again when that dataset is shown.
			Q_INVOKABLE void						syncRecipeParams(bool keepUnapplied = false);
			///< The {"recipe": ..., "params": {...}} request composed from the recipe param
			///  models for the given computedDataSetType - the exact json apply stores in
			///  constructorJson and feeds generateRecipeRCode. Empty for non-recipe types.
			Q_INVOKABLE QString						recipeRequestJson(int dataSetType) const;
			///< Provenance of a filter: {dataSetId, dataSetTitle, filterName} - how the merge pane
			///  stamps foreign columns into its params without parsing dropdown labels.
			Q_INVOKABLE QVariantMap					filterInfo(int filterId);
			///< The labels (levels) of a column, in label order - the recipe panes' preview of
			///  the reshaped column names. Empty for columns without labels (e.g. scale).
			Q_INVOKABLE QStringList					columnLabelsByFilter(int filterId, const QString & columnName);
			///< Generate the R code of a dataset recipe from its {"recipe": ..., "params": {...}}
			///  json. Returns {code: ...} or {error: ...} (no throwing into QML).
			Q_INVOKABLE QVariantMap					generateRecipeRCode(const QString & recipeJson) const;
			Q_INVOKABLE QStringList				dataSetNames() const;
			QVariantList						inputFilterDropDownList() const;
			QVariantList						dataSetFilterDropDownList() const;

			// --- dataset selection on the syntax surface ------------------------------
			// Selection options carry FILTER ids everywhere internally (options json, .jasp, engine,
			// .meta) - but in syntax text (generated wrapper defaults, the call shown in the form,
			// hand-written R) they are human strings only: a dropdown label "title - filterName" for
			// a named filter, or the BARE dataset title for its default filter (the default filter's
			// own label part is tr()-translatable and must never reach syntax text; user filter names
			// are user strings and safe). These strings are never parsed or split - titles may contain
			// " - " or ":" - they are resolved by exact lookup against the maps below, built on demand
			// from the live workspace so they always self-sync. Filter ids are not enterable syntax.

			///< Syntax surface string -> filter id: every dropdown label, plus every bare dataset
			///< title pointing at that dataset's default filter. Bare titles win label collisions
			///  (a dataset may be titled like another pair's label - the title is the more direct
			///  handle), and the win is logged.
			QMap<QString, int>					datasetSelectionSurfaceMap() const;
			///< Reverse of that, for rendering: bound filter id -> bare title (a dataset's default
			///< filter) or "title - filterName" (named), "" for -1 or an id that resolves to nothing.
			QString								datasetSelectionSurface(int filterId) const;
			///< Resolve one raw selection-option value the way the syntax bridge does: a bare
			///< string (or int - which is only ever a title that happens to read as a number, never
			///< a dataset or filter id), or that same bare thing inside the desktop-shaped
			///< {types,value}. On failure returns false and fills a ready-to-show message, naming
			///  `optionName` and listing what IS selectable (syntax-facing English by design: the
			///  bridge hands it to R users untouched by the UI language).
			bool								resolveDataSetSelectionValue(const QString &optionName, const Json::Value &value, int &filterId, QString &error) const;

			///< Context-aware minimal render (qualify only what lies outside the
			///< context's default namespace): the plain unqualified column name when `filterId`
			///< IS the caller's context filter `contextFilterId` (a filter editor's own
			///< dataset+filter, the compute panel's selected input filter, an analysis host);
			///< otherwise the shortest form that still resolves - "DS"."Col" for a default
			///< filter, "F"."Col" when the filter name is unique across loaded datasets, the
			///< full form otherwise. The type segment is emitted only when `type` is not
			///  unknown. A dead/unresolvable `filterId` renders "" (the loud-failure doctrine
			///  of datasetSelectionSurface) and so does `filterId` < 0 (logged): these helpers
			///< never invent a bare form, because bare means the caller's context and this
			///< call just established the reference is NOT in it. Non-const on purpose: like
			///< filterById it may materialize a named filter of a reopened file.
			QString								renderQualifiedColumnRef(int contextFilterId, int filterId, const std::string & columnName, columnType type);

			Q_INVOKABLE QVariantList			qualifiedColumnCandidates(int contextFilterId);
			///< The extended bare-name grammar's catalog: every resolvable chain of
			///  "(DataSet.)(Filter.)Column(.Type)", the ".logical" filter-as-data suffix and the
			///  "Row" row-numbers pseudo-column, resolved LIVE against this workspace (the
			///  no-caching landmine) and mapped to the tokens the ColumnEncoder scan rewrites
			///  them into. `contextFilterId` (>= 0) adds the bare "Row" of that context and is
			///  the namespace the caller's own bare names overlay last (columns win conflicts:
			///  a real column's chain suppresses the pseudo chain with the same text). This is
			///  the ONE resolution surface for references in filter/computed/analysis code -
			///  the run's slice bookkeeping, the sidecar collection and the desktop-side
			///  rewrites all read their provenance from here.
			///< The sidecar collector: every chain in `code` that resolves through the catalog
			///  contributes its filter id. Unresolvable chains are indistinguishable from
			///  ordinary R symbols (the highlighting is their validation).
			std::set<int>						referencedFilterIdsInCode(const std::string & code, int contextFilterId = -1);
			///< The scanner with full provenance: every chain in `code` that resolves through
			///  the catalog, as its resolved reference (filter id, dataset id, kind, column).
			///  The filter-id-only collector above is a thin wrapper over this; the dependency
			///  walks need the column/kind detail to stay targeted.
			std::vector<WorkspaceChainReference>	resolvedReferencesInCode(const std::string & code, int contextFilterId = -1);
			///< `contextFilterId` (>= 0): the filter whose namespace bare names resolve in - the
			///  run's selected input filter. Chains of the form "DS.Col" where DS is THAT
			///  dataset resolve through the context filter (the selected input filter), not the
			///  dataset's default filter - the dropdown is authoritative for its own dataset;
			///  other datasets fall back to their default filter. Also emits the bare "Row"
			///  pseudo-column of the context slice.
			///  When `collisions` is given, it receives every chain text claimed by two
			///  DIFFERENT columns (reachable through dots in dataset titles / filter names /
			///  variant-shaped column names): the first claim still wins unchanged, but the
			///  silent misresolution becomes visible to the caller.
			std::vector<WorkspaceChainReference>	referenceChainCatalog(int contextFilterId = -1, std::vector<std::string> * collisions = nullptr);
			///< The constructor accordion's catalog: every loaded dataset ONCE, in THE TAB
			///< ORDER (ascending dataset id, exactly the order the tabs above the data use -
			///< deliberately NO context-first pull-out: a browsing surface must never
			///< reshuffle), each with ALL its filters (the default one included, flagged)
			///< and ALL its columns ONCE, in data order - NOT the per-(filter, column)
			///< namespace product the column pickers enumerate. The QML pickers keep using
			///  qualifiedColumnCandidates unchanged. Const on purpose: a strictly read-only
			///  surface over the live objects - no materialisation, ever.
			std::vector<WorkspacePaletteDataSet>	paletteCatalog() const;
			///< The scanner as editor-side live validation: "" when every qualified
			///< reference in `code` resolves against this workspace, otherwise the first typed
			///< error message (ready to show; same message the engine fails the run with).
			///< Filter-id lookup by NAME within one dataset (filter names are unique per
			///< dataset): how the compute editors resolve the selected compute/input filter's
			///< id for the render context. "DEFAULT_FILTER" resolves to the dataset's default
			///< filter (Column::computeFilter's empty-name spelling). -1 when unknown.
			Q_INVOKABLE int						filterIdByName(int dataSetId, const QString & filterName);

			///< QML entry: `dataSetType` is a computedDataSetType value (as int - the
			///  enum's context properties). Generalizes the old bool checkbox.
			Q_INVOKABLE void					setDataSetComputed(const QString & name, int dataSetType);
			void								setDataSetComputed(const QString & name, computedDataSetType dataSetType);
			void					setShownDataSet(QString	  name);
			void					setShownDataSet(DataSet * dataSet);
			void					setShownDataSet(int		  dataSetId);
			void					deleteShownDataSet();
			///Deletes any dataset of this workspace by id (shown or not), removing its rows and choosing a new shown dataset when needed.
			void					deleteDataSet(int dataSetId);
			void					showFilter(int id);
			void					onShownFilterChanged(DataSet * data);
			void					refreshAllCompCols(Filter * f);
			void					updateComputedColumnDependenciesForAnalysis(int analysisId, const stringset & usedVariables);
			void					computedColumnSucceeded(int dataSetId, QString columnName, QString warning, bool dataChanged);
			void					currencyPreferenceChanged(); ///< The default-currency preference changed: re-render the currency columns that have no code of their own (they display through the preference), see Column::refreshForCurrencyPreferenceChange
			void					computedDataSetSucceeded(int dataSetId, QString warning, bool dataChanged);
			void					initializeComputedDatasets();
			
signals:
			void					dataSetCreated(int dataSetId);
			void					dataSetRemoved(int dataSetId);
			void					dataSetTitleChanged(int dataSetId);
			///< relay of Filter::nameChanged for every named filter of every
			///  loaded dataset (DataSet::workspace() is the hub) - the invalidation hook for
			///  editors holding qualified references to that filter BY NAME: a renamed
			///  referenced filter invalidates them (loudly) without any edit on their side.
			void					filterNameChanged(int dataSetId);
			void					filterByNameDone(int dataSetId, const QString & name, const QString & error);
			void					dataModeChanged(bool dataMode);
			void					showRSyntaxChanged(bool showIt);
			void					shownDataSetChanged(DataSet * dataSet);
			void					shownFilterChanged();
			void					datasetChanged(				int						dataSetId,
																QStringList				changedColumns,
																QStringList				missingColumns,
																QMap<QString, QString>	changeNameColumns,
																bool					rowCountChanged,
																bool					hasNewColumns); 
			void					labelsReordered(			QString columnName);
			void					labelFilterChanged();
			QString					askPassword(	QString title, QString message);
			bool					showYesNo(		QString title, QString message);
			void					allFiltersReset();
			void					showWarning(						QString title, QString msg);
			void					descriptionChanged();
			//dataFileChanged, dataFileSynchChanged and manualEditsChanged are relayed from the *shown*
			//dataset only (see setShownDataSet), so consumers can watch "the data" without having to
			//re-hook on every dataset switch themselves.
			void					dataFileChanged();
			void					databaseJsonChanged();
			void					dataFileSynchChanged();
			void					manualEditsChanged();
			void					dataTimestampChanged();
			void					columnsLabelFilteredCountChanged();
			void					refreshAllAnalyses(Filter * f);
			void					runComputedColumn(int dataSetid, QString columnName, QString code, enum columnType columnType);
			void					runComputedDataSet(int dataSetid, QString code, int defaultInputFilterId);
			void					sendFilter(			int dataSetID, const QString & generatedFilter, const QString & filter);
			void					sendFilterByName(	int dataSetID, const QString & name, const QString & module = "*");
			void					filtersCountChanged();
void					enableModified();
			void					shownColumnChanged();
			void					checkForDependentAnalyses(Column * column);
			void					showAnalysis(			int			analysisId);
			void					emptyValuesChanged();
			void					inputFilterDropDownListChanged();
			void					dataSetFilterDropDownListChanged();
			
	
			
private:
	///< The consumers of a filter's slice, per kind. Scanned on demand: the code is the only
	///  place the references live, and a maintained reverse index would have to track every
	///  code rewrite (renames, constructor edits, undo/redo) to stay truthful.
	std::vector<Filter *>			filtersReferencingFilter(int filterId);
	std::vector<Column *>			computedColumnsReferencingFilter(int filterId);
	std::vector<DataSet *>			computedDataSetsReferencingFilter(int filterId);
	///< The resolved references of a FILTER's run code, both halves (comment-stripped rFilter
	///  + raw generated, see the .cpp): what the id-extraction, the loop detector and the
	///  churn walk all read.
	std::vector<WorkspaceChainReference>	resolvedReferencesForFilter(const Filter * filter);
	///< The gate body shared by filterInputsSettled/computedColumnInputsSettled: every id in
	///  `filterIds` must resolve to a live, validated filter (`ownFilterId` is skipped - a
	///  self-reference is rejected loudly at run time, never waited for).
	bool							_referencedFiltersSettled(const std::set<int> & filterIds, int ownFilterId = -1, int ignoreFilterId = -1);
	///< The cycle detector behind refreshFilterLoopWarnings: depth-first over the
	///  filter->filter reference edges; true (plus the message and the stuck members - the
	///  ACTUAL cycle members, not the path leading into it) when a filter re-enters the
	///  current path.
	bool							filterReferencesHaveLoop(std::string & errorMessage, std::set<int> & stuckMembers);
	///< Sets/clears the loop message per the detector's verdict: on the stuck members while
	///  a cycle exists, cleared (and only it) once the circle is broken.
	void							applyFilterLoopWarnings(const std::string & loopError, const std::set<int> & stuckMembers);

	std::map<int,DataSet*>			_dataSets;
	DataSet						*	_shownDataSet			= nullptr;
	VariableInfo				*	_varInfo				= nullptr;
	LongToWideParams			*	_longToWideParams		= nullptr;
	WideToLongParams			*	_wideToLongParams		= nullptr;
	MergeParams					*	_mergeParams			= nullptr;
	QPointer<DataSet>				_recipeDataSet;			///< the dataset that the recipe params belong to
	Json::Value						_recipeParamsSynced;	///< the recipe params as they were after the last sync or apply
	Json::Value						_recipeParamsToJson() const;
	void							_storeRecipeParams();	///< keeps what was filled in but not applied yet with _recipeDataSet
	void							_showRecipeParams(bool keepUnapplied);
	void							_recipeApplied();
	void							_loadRecipeParams(const std::string & recipeJson);
	DataSet						*	_dataSetOfBareNames(const DataSet * computed, const std::string & constructorJson) const;	///< The data set that the names without one in a constructor or recipe belong to
	void							_patchComputedDataSets(const std::function<std::string(DataSet *, const std::string &)> & patch); ///< Something their recipes use got another name or is gone
	///Shared builder for inputFilterDropDownList()/dataSetFilterDropDownList(); the filter of the dataset
	///with excludeDataSetId (-1 for none) is left out.
	QVariantList					_filterDropDownList(int excludeDataSetId) const;
	bool							_showRSyntax			= false,
									_dataMode				= false,
									_inRefresh				= false; //instance flag (not static): works across Workspace instances
	static Workspace			*	_singleton;

};

#endif // WORKSPACE_H
