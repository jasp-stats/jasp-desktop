#include "scriptconstructorview.h"
#include "scriptnodeitem.h"
#include "jasptheme.h"
#include "preferencesmodelbase.h"
#include "qutils.h"
#include "data/columnsmodel.h"
#include "variableinfo.h"
#include "timers.h"
#include "log.h"
#include "workspace.h"

// QtQuick items are constructed natively (they live in the QtQuick/QtQuickTemplates2
// private headers; both libraries are linked by JASPDesktopLib).
#include <QtQuick/private/qquicktext_p.h>
#include <QtQuick/private/qquickrectangle_p.h>
#include <QtQuick/private/qquicktextinput_p.h>
#include <QtQuickTemplates2/private/qquicktextfield_p.h>

#include <QQuickWindow>
#include <QKeyEvent>
#include <QKeySequence>
#include <QTimer>
#include <QToolTip>
#include <QHoverEvent>
#include <algorithm>

/// Width of the frame drawn around the script area, as in the old QML constructors
/// (rectangularColumnContainer in FilterConstructor.qml / ComputedColumnsConstructor.qml).
static constexpr qreal scriptAreaBorderWidth = 1.0;

/// The keys a ROOT drop spot accepts: the union of every key any node offers when dragged
/// (columns per type / bare {"number","string","ordered"}, filter refs {"boolean"}, row
/// refs {"number"}, literals, functions, operators, row functions). A root spot is "a
/// formula row of its own", so it takes whatever any palette entry can offer; the mode
/// checks (allBoolean in filter mode, the computed column/dataset one-formula cap) judge
/// the RESULT at apply time, exactly like the old drop-anywhere root insertion did.
static stringvec rootDropSpotKeys()
{
	return {"number", "string", "boolean", "ordered"};
}

ScriptConstructorView::ScriptConstructorView(QQuickItem * parent)
	: QQuickItem(parent)
{
	JASPTIMER_START(ScriptConstructorView ctorToComponentComplete);

	setClip(true);
	setFlag(QQuickItem::ItemIsFocusScope);

	// The view resolves actual column types from the columns model for R generation.
	_model.setColumnTypeProvider(this);

	// Constructor editing is undone locally (Ctrl+Z while focused), independently of the dataset.
	_model.setUndoStack(&_localUndoStack);
	connect(&_localUndoStack, &QUndoStack::canUndoChanged,	this, &ScriptConstructorView::canUndoChanged);
	connect(&_localUndoStack, &QUndoStack::canRedoChanged,	this, &ScriptConstructorView::canRedoChanged);

	connect(&_model, &ScriptConstructorModel::reset,	this, [this](){
		// A reset rebuilds the whole node tree (fromJson deletes the old nodes), so any
		// in-flight drag holds a dangling ScriptNode: abort it before rebuilding.
		cancelDrag();
		rebuildFormulaItems();
	});
	connect(&_model, &ScriptConstructorModel::changed,	this, [this](){
		setSomethingChanged(true);
		emit rCodeChanged(rCode());
		// Keep the generated-R display (computed-column mode) in sync with the model.
		if(_rCodeDisplay && _showGeneratedRCode)
			_rCodeDisplay->setProperty("text", rCode());
	});

	// the column palette is the dataset accordion over the loaded slices, so it must
	//rebuild whenever the workspace's dataset/filter/column catalog changes - the same
	//lifecycle the pickers answer by rebuilding their catalog fresh on every open.
	//schedulePaletteRebuild() is already debounced, and a fold state pointing at a gone
	//dataset/filter simply leaves that level closed (entries are skipped, not crashed on).
	if(Workspace * ws = Workspace::singleton())
	{
		connect(ws, &Workspace::dataSetCreated,			this, [this](){ schedulePaletteRebuild(); });
		connect(ws, &Workspace::dataSetRemoved,			this, [this](int){ schedulePaletteRebuild(); });
		connect(ws, &Workspace::dataSetTitleChanged,	this, [this](int){ schedulePaletteRebuild(); });
		//Filter RENAMES change the palette's display (and the search matching), but the relay
		//skips the default filter (its name never changes), like the dataset-title signal this
		//mirrors.
		connect(ws, &Workspace::filterNameChanged,		this, [this](int){ schedulePaletteRebuild(); });
		connect(ws, &Workspace::filtersCountChanged,	this, [this](){ schedulePaletteRebuild(); });
		connect(ws, &Workspace::datasetChanged,			this, [this](int, QStringList, QStringList, QMap<QString,QString>, bool, bool){ schedulePaletteRebuild(); });
	}

	// Live rescaling: every metric below derives from JaspTheme::uiScale(), which follows the
	// preferences' zoom (Ctrl+=/-/0 and the preferences' Zoom %). When it changes, the scaled
	// chrome and items are rebuilt (fonts and block sizes are baked at item creation) - see
	// scheduleUiScaleRefresh(). Queued like DataSetViewBase::resetItems, and only connected
	// when the preferences singleton already exists: this view may be created before it (bare
	// tests), and connecting must not materialise the plain base (which pins uiScale at 1).
	if(PreferencesModelBase * prefs = PreferencesModelBase::existingPreferences())
		connect(prefs, &PreferencesModelBase::uiScaleChanged, this, &ScriptConstructorView::scheduleUiScaleRefresh, Qt::QueuedConnection);
}

// -------------------------------------------------------------------------------------
// Q_PROPERTY accessors
// -------------------------------------------------------------------------------------

void ScriptConstructorView::setMode(ScriptConstructorMode newMode)
{
	if(newMode == _model.mode()) return;

	_model.setMode(newMode);

	// The generated-R display only makes sense for computed columns.
	if(_rCodeDisplay)
		_rCodeDisplay->setVisible(_showGeneratedRCode && newMode != ScriptConstructorMode::Filter);

	updateBackgroundDecoration();

	emit modeChanged();

	if(_chromeBuilt)
	{
		// The operator bar, function palette and the formulas' drop spots (e.g. the left side of
		// %|%) are mode-dependent, so rebuild them (currently QML sets `mode` before the deferred
		// build, but never rely on that).
		buildOperatorBar();
		buildColumnPalette();
		buildFunctionPalette();

		// Switching INTO dataset mode seeds the default slate (no-op otherwise); when it
		// seeds, its reset() already re-rendered the items through the reset connection -
		// rebuilding again would just throw the freshly built items away.
		if(!seedComputedDataSetIfEmpty())
			rebuildFormulaItems();
	}
}

QString ScriptConstructorView::constructorJson() const
{
	return tq(_model.toString());
}

void ScriptConstructorView::setConstructorJson(const QString & json)
{
	JASPTIMER_SCOPE(ScriptConstructor setConstructorJson);
	std::string s = fq(json);
	if(s == _model.toString())
	{
		// Nothing to reload, but this json is (still) the clean baseline: keep _lastAppliedJson
		// in sync. Otherwise a freshly opened, untouched constructor reports jsonChanged()==true
		// because _lastAppliedJson is still the empty-string default while the (empty) model
		// serialises to DEFAULT_FILTER_JSON ("{\"formulas\":[]}"), so closing would wrongly ask
		// to apply/discard even though the user did nothing.
		_lastAppliedJson = tq(_model.toString());
		setSomethingChanged(false);
		// A stored EMPTY slate in dataset mode still needs its seeded data.frame row (a no-op
		// once seeded: the model then serialises to the data.frame, not to this json).
		seedComputedDataSetIfEmpty();
		return;
	}

	_localUndoStack.clear();
	_model.fromJson(s);
	// Seed the dataset constructor's default row when the incoming slate serialises to zero
	// formulas (covers constructorJson: "" and stored empty slates alike); the seeded state is
	// the CLEAN baseline - _lastAppliedJson tracks it below, so jsonChanged() stays false and
	// the Apply button is not lit.
	seedComputedDataSetIfEmpty();
	_lastAppliedJson = tq(_model.toString());
	setSomethingChanged(false);
	emit constructorJsonChanged();
}

QString ScriptConstructorView::rCode() const
{
	return tq(_model.toR());
}

void ScriptConstructorView::setSomethingChanged(bool v)
{
	if(v == _somethingChanged) return;
	_somethingChanged = v;
	emit somethingChangedChanged();
}

void ScriptConstructorView::setShowGeneratedRCode(bool v)
{
	if(v == _showGeneratedRCode) return;
	_showGeneratedRCode = v;

	if(_rCodeDisplay)
	{
		_rCodeDisplay->setProperty("text", rCode());
		_rCodeDisplay->setVisible(v && _model.mode() != ScriptConstructorMode::Filter);
	}

	emit showGeneratedRCodeChanged();

	if(_chromeBuilt)
		layoutAll();
}

void ScriptConstructorView::setDeferUntilVisible(bool v)
{
	if(v == _deferUntilVisible) return;
	_deferUntilVisible = v;
	emit deferUntilVisibleChanged();
}

void ScriptConstructorView::setContextFilterId(int id)
{
	if(id == _contextFilterId) return;

	_contextFilterId = id;

	//The context changed (the editor switched to another view/filter): release the fold latch
	//so the accordion follows the NEW context again. A user fold only ever pins the accordion
	//against rebuild churn, never against the constructor itself being re-aimed.
	_userFoldedAccordion = false;

	emit contextFilterIdChanged();

	//The outward palette section is rendered against this context (which columns come out
	//bare), so it must rebuild with it - e.g. the filter editor switching filters.
	if(_chromeBuilt)
		schedulePaletteRebuild();
}

void ScriptConstructorView::setBareColumnsFromContext(bool v)
{
	if(v == _bareColumnsFromContext) return;

	_bareColumnsFromContext = v;
	emit bareColumnsFromContextChanged();

	//It decides both palette sections (bare prototypes from the catalog's isBare entries
	//instead of the bound columns model), so the palette must rebuild with it.
	if(_chromeBuilt)
		schedulePaletteRebuild();
}

void ScriptConstructorView::setColumnsModel(QAbstractItemModel * m)
{
	if(m == _columnsModel) return;

	if(_columnsModel)
		disconnect(_columnsModel, nullptr, this, nullptr);

	_columnsModel = m;

	if(_columnsModel)
	{
		connect(_columnsModel, &QAbstractItemModel::modelReset,				this, [this](){ schedulePaletteRebuild(); });
		connect(_columnsModel, &QAbstractItemModel::rowsInserted,			this, [this](){ schedulePaletteRebuild(); });
		connect(_columnsModel, &QAbstractItemModel::rowsRemoved,			this, [this](){ schedulePaletteRebuild(); });
		connect(_columnsModel, &QAbstractItemModel::dataChanged,			this, [this](){ schedulePaletteRebuild(); });
		connect(_columnsModel, &QAbstractItemModel::headerDataChanged,		this, [this](){ schedulePaletteRebuild(); });
	}

	emit columnsModelChanged();

	if(_chromeBuilt)
		buildColumnPalette();
}

int ScriptConstructorView::columnType(const std::string & columnName) const
{
	JASPTIMER_SCOPE(ScriptConstructor columnType lookup);
	QString wanted = tq(columnName);

	// Fast path: O(1) cache built in rebuildColumnCache().
	if(_columnTypesByName.contains(wanted))
		return _columnTypesByName.value(wanted);

	// Fallback when the model changed without a cache rebuild (should be rare).
	QAbstractItemModel * model = _columnsModel ? _columnsModel : ColumnsModel::singleton();
	if(!model)
		return int(::columnType::scale);

	int nameRole = _nameRole		>= 0 ? _nameRole		: static_cast<int>(model->roleNames().key("columnName"));
	int typeRole = _typeRole		>= 0 ? _typeRole		: static_cast<int>(model->roleNames().key("columnType"));

	for(int r = 0; r < model->rowCount(); r++)
	{
		QModelIndex idx = model->index(r, 0);
		if(model->data(idx, nameRole).toString() == wanted)
		{
			int t = model->data(idx, typeRole).toInt();
			return t > 0 ? t : int(::columnType::scale);
		}
	}

	return int(::columnType::scale);
}

int ScriptConstructorView::contextDataSetId() const
{
	// The dataset the constructor is linked with by default: the CONTEXT filter's dataset -
	// the edited filter (FilterWindow), the selected compute filter (ComputeColumnWindow),
	// the input filter (dataset constructor). Without a context the shown dataset. Not the
	// same as shownDataSet in general (the dataset constructor edits the OUTPUT dataset but
	// reads the INPUT one). Resolved live, like every other workspace lookup (the no-caching
	// landmine): a late-materialising context filter then answers correctly on the next call.
	if(Workspace * ws = Workspace::singleton())
	{
		if(_contextFilterId >= 0)
			if(Filter * filter = ws->filterByIdLive(_contextFilterId))	//live only: the context never needs materialisation
				if(filter->data())
					return filter->data()->id();

		return ws->shownDataSetId();
	}

	return -1;
}

QString ScriptConstructorView::columnDescription(const QString & name) const
{
	if(_columnDescriptionsByName.contains(name))
		return _columnDescriptionsByName.value(name);

	ColumnsModel * cols = ColumnsModel::singleton();
	return cols ? cols->getColumnDescription(name) : QString();
}

QString ScriptConstructorView::columnTransformedPreview(const QString & name, int transformedTo) const
{
	ColumnsModel * cols = ColumnsModel::singleton();
	if(!cols)
		return "";

	int idx = _columnIndexByName.value(name, -1);

	// Very rare (cache stale): fall back to the ColumnsModel's own lookup.
	if(idx < 0)
		return cols->getColumnTransformedToolTip(name, transformedTo);

	::columnType realType	= static_cast<::columnType>(cols->provideInfoAt(varInfoType::VariableType, idx).toInt());
	::columnType chosenType	= static_cast<::columnType>(transformedTo);

	if(chosenType == realType)
		return "";

	varInfoType previewType;

	switch(chosenType)
	{
	case ::columnType::scale:		previewType = varInfoType::PreviewScale;		break;
	case ::columnType::ordinal:		previewType = varInfoType::PreviewOrdinal;	break;
	case ::columnType::nominal:		previewType = varInfoType::PreviewNominal;	break;
	case ::columnType::currency:	previewType = varInfoType::PreviewCurrency;	break;
	case ::columnType::date:		previewType = varInfoType::PreviewDate;		break;
	case ::columnType::datetime:	previewType = varInfoType::PreviewDatetime;	break;
	default:						previewType = varInfoType::PreviewScale;		break; // unknown type: treat as scale
	}

	return cols->provideInfoAt(previewType, idx).toString();
}

void ScriptConstructorView::rebuildColumnCache()
{
	JASPTIMER_SCOPE(ScriptConstructor rebuildColumnCache);

	_columnTypesByName.clear();
	_columnIndexByName.clear();
	_columnDescriptionsByName.clear();

	QAbstractItemModel * model = _columnsModel ? _columnsModel : ColumnsModel::singleton();
	if(!model)
		return;

	_nameRole = static_cast<int>(model->roleNames().key("columnName"));
	_typeRole = static_cast<int>(model->roleNames().key("columnType"));

	// Descriptions can only be read in O(1) when the model is (the) ColumnsModel itself;
	// otherwise columnDescription() falls back to the singleton on demand.
	ColumnsModel * cols = qobject_cast<ColumnsModel*>(model);

	int rows = model->rowCount();
	for(int r = 0; r < rows; r++)
	{
		QModelIndex idx = model->index(r, 0);
		QString name = model->data(idx, _nameRole).toString();
		if(name.isEmpty())
			continue;

		int t = model->data(idx, _typeRole).toInt();
		_columnTypesByName[name]   = t > 0 ? t : int(::columnType::scale);
		_columnIndexByName[name]   = r;

		if(cols)
			_columnDescriptionsByName[name] = cols->provideInfoAt(varInfoType::ColumnDescription, r).toString().trimmed();
	}
}

void ScriptConstructorView::schedulePaletteRebuild()
{
	if(!_chromeBuilt || _paletteRebuildScheduled)
		return;

	_paletteRebuildScheduled = true;
	QTimer::singleShot(0, this, [this]()
	{
		_paletteRebuildScheduled = false;
		if(!_chromeBuilt)
			return;
		// Rebuilding the palettes destroys the pressed prototype (the mouse grabber), which
		// would leave a spawned drag dangling: abort any in-flight drag first.
		cancelDrag();
		rebuildColumnCache();
		buildColumnPalette();
		// The function palette rebuilds along: the search queries filter it too, and the
		// rebuild is idempotent there (its content only depends on registry + mode + query).
		buildFunctionPalette();
	});
}

void ScriptConstructorView::togglePaletteDataSet(int dataSetId)
{
	// Symmetric open/close like the analyses accordion: opening a dataset closes the previously
	// open one entirely, a fresh dataset shows its filter list - WITH its default filter
	// opened directly, so the user sees columns immediately (they would otherwise have to
	// click twice for every dataset they browse).
	_userFoldedAccordion = true;	//the user expressed a fold preference: never auto-reseed over it

	if(_openDataSetId == dataSetId)
	{
		_openDataSetId = -1;
		_openFilterId = -1;
	}
	else
	{
		_openDataSetId = dataSetId;
		_openFilterId = -1;

		if(Workspace * ws = Workspace::singleton())
			if(DataSet * dataSet = ws->dataSetById(dataSetId))
				if(dataSet->defaultFilter())
					_openFilterId = dataSet->defaultFilter()->id();
	}

	//Deferred (not a direct rebuild): the click comes from inside a palette item's mouse
	//handler, and the rebuild must not destroy the pressed item under the event - plus the
	//debounce runs cancelDrag() first, which a live drag on another prototype needs.
	schedulePaletteRebuild();
}

void ScriptConstructorView::togglePaletteFilter(int dataSetId, int filterId)
{
	// Toggle; sibling filters close implicitly (there is only one open filter).
	_userFoldedAccordion = true;	//same lock as the dataset toggle
	_openDataSetId = dataSetId;
	_openFilterId = (_openFilterId == filterId) ? -1 : filterId;
	schedulePaletteRebuild();
}

bool ScriptConstructorView::seedComputedDataSetIfEmpty()
{
	// The dataset constructor must open with an empty data.frame row to drop columns into,
	// whatever its incoming slate was (constructorJson: "" or a stored empty one). The model
	// seeds itself only when empty (no undo command, reset() only), and the seeded state is
	// the CLEAN baseline: _lastAppliedJson tracks it so jsonChanged() stays false and the
	// Apply button is not lit.
	if(_model.mode() != ScriptConstructorMode::ComputedDataSet || _model.formulaCount() != 0)
		return false;

	const int formulasBefore = _model.formulaCount();
	_model.seedComputedDataSetDefault();	// no-op unless mode==ComputedDataSet && empty
	if(_model.formulaCount() == formulasBefore)
		return false;

	_lastAppliedJson = tq(_model.toString());
	setSomethingChanged(false);
	return true;
}

void ScriptConstructorView::setFilterErrorMsg(const QString & msg)
{
	if(msg == _filterErrorMsg) return;
	_filterErrorMsg = msg;
	emit filterErrorMsgChanged();
	refreshHint();
}

void ScriptConstructorView::setHintText(const QString & text)
{
	if(text == _hintText) return;
	_hintText = text;
	refreshHint();
}

// -------------------------------------------------------------------------------------
// QML-callable API
// -------------------------------------------------------------------------------------

QString ScriptConstructorView::returnFilterJSON() const
{
	return constructorJson();
}

bool ScriptConstructorView::jsonChanged() const
{
	return _model.toString() != _lastAppliedJson;
}

void ScriptConstructorView::initializeFromJSON(const QString & json)
{
	JASPTIMER_SCOPE(ScriptConstructor initializeFromJSON);
	_localUndoStack.clear();
	std::string s = json.isEmpty() ? fq(_lastAppliedJson) : fq(json);
	_model.fromJson(s);
	setSomethingChanged(false);
	rebuildFormulaItems();
}

void ScriptConstructorView::undo()
{
	_localUndoStack.undo();
	syncDirtyFlag();
}

void ScriptConstructorView::redo()
{
	_localUndoStack.redo();
	syncDirtyFlag();
}

void ScriptConstructorView::syncDirtyFlag()
{
	setSomethingChanged(tq(_model.toString()) != _lastAppliedJson);
}

bool ScriptConstructorView::checkAndApply()
{
	setSomethingChanged(false);

	bool complete	= _model.checkCompleteness();
	bool isFilter	= _model.mode() == ScriptConstructorMode::Filter;
	bool booleanOk	= !isFilter || _model.allBoolean();
	// Filter mode joins any number of formulas with `&`, so no count limit there; a computed
	// column is a single expression and therefore allows at most one formula (empty is allowed
	// and applies empty code).
	bool oneFormula	= isFilter || _model.formulaCount() <= 1;

	_lastCheckPassed = complete && booleanOk && oneFormula;
	emit lastCheckPassedChanged();

	// Mark empty required drop spots in red after a failed check (mirrors old iWasChecked behaviour).
	for(auto & pair : _nodeItems)
	{
		if(!pair.second) continue;
		for(ScriptDropSpot * spot : pair.second->dropSpots())
			spot->setError(!complete && !spot->target().optional && spot->filledItem() == nullptr);
	}

	// Hint lines are joined with a single style of separator ("\n").
	QString hint;
	auto appendLine = [&hint](const QString & line)
	{
		if(!hint.isEmpty()) hint += "\n";
		hint += line;
	};

	if(_lastCheckPassed)
	{
		if(isFilter)
			appendLine(_model.formulaCount() == 0 ? tr("Filter cleared") : tr("Filter applied"));
		else if(_model.mode() == ScriptConstructorMode::ComputedDataSet)
			appendLine(_model.formulaCount() == 0 ? tr("Dataset code cleared") : tr("Dataset applied"));
		else
			appendLine(_model.formulaCount() == 0 ? tr("Computed columns code clear(ed)") : tr("Computed columns code applied"));
	}
	else
	{
		if(!complete)
			appendLine(tr("Please enter all arguments - see fields marked in red."));
		if(!booleanOk)
			appendLine(tr("Formula does not return a set of logical values, and therefore cannot be used in the filter."));
		// Only reachable in computed-column mode (in filter mode oneFormula is always true).
		if(!oneFormula)
			appendLine(tr("Only one formula per computed column allowed."));
	}
	setHintText(hint);

	if(_lastCheckPassed)
	{
		_lastAppliedJson = tq(_model.toString());
		emit applyRequested(constructorJson(), rCode());
	}

	return _lastCheckPassed;
}

void ScriptConstructorView::nodeEdited()
{
	setSomethingChanged(true);
	_hintText = "";
	refreshHint();
	emit rCodeChanged(rCode());
}

// -------------------------------------------------------------------------------------
// Theme metrics
// -------------------------------------------------------------------------------------

// The constructor's own base metrics, replicating the old QML constructors' context
// properties (mainwindow.cpp: baseBlockDim 20, baseFontSize 16; the spacing between blocks
// was 2 there). The R-code display and the palette width cap deliberately do NOT come from
// here: they use the theme's own metrics (fontRCode, textFieldWidth), which already scale
// with uiScale on the theme's side.
static constexpr qreal	baseBlockDim			= 20.0;
static constexpr qreal	baseFontPixelSize		= 16.0;
static constexpr qreal	baseSpacing				= 2.0;

/// THE one rounding convention for every base*uiScale product in the constructor: qRound on
/// the product, never a static_cast<int> truncation. Composite sizes (desiredMinimumHeight,
/// layoutAll's strip heights, item fractions) are sums/products of these rounded components
/// and are deliberately NOT rounded again - so the same zoom factor always yields the same
/// layout proportions, whatever the platform or DPI.
static qreal scaledBase(qreal base)
{
	JaspTheme * theme = JaspTheme::currentTheme();
	return qRound(base * (theme ? theme->uiScale() : 1.0));
}

qreal ScriptConstructorView::blockDim() const
{
	return scaledBase(baseBlockDim);
}

qreal ScriptConstructorView::fontPixelSize() const
{
	return scaledBase(baseFontPixelSize);
}

qreal ScriptConstructorView::spacing() const
{
	return scaledBase(baseSpacing);
}

QFont ScriptConstructorView::constructorFont(bool bold) const
{
	JaspTheme * theme = JaspTheme::currentTheme();
	QFont f = theme ? theme->font() : QFont();
	f.setPixelSize(qRound(fontPixelSize()));	// already rounded; qRound keeps the convention at the QFont boundary
	if(bold) f.setBold(true);
	return f;
}

qreal ScriptConstructorView::currentUiScale() const
{
	JaspTheme * theme = JaspTheme::currentTheme();
	return theme ? qreal(theme->uiScale()) : 1.0;
}

qreal ScriptConstructorView::desiredMinimumHeight() const
{
	// Operator bar + the bottom strip's search box row + hint line + a little breathing room
	// (mirrors the old constructors, plus the search boxes' strip). A sum of the ROUNDED
	// components - the total is not rounded again (the one rounding convention, see
	// scaledBase()).
	return blockDim() * 1.75 + fontPixelSize() * 2 + blockDim() * 3 + blockDim() * 1.5;
}

void ScriptConstructorView::scheduleUiScaleRefresh()
{
	// Queued (DataSetViewBase::resetItems pattern): the direct connections fire the themes'
	// uiScaleHandler() first, so by the time this runs the theme metrics this view reads are
	// the new ones. The singleShot coalesces a burst of signals into one rebuild.
	if(!_chromeBuilt || _uiScaleRefreshScheduled)
		return;

	_uiScaleRefreshScheduled = true;
	QTimer::singleShot(0, this, [this]()
	{
		_uiScaleRefreshScheduled = false;
		if(_chromeBuilt)
			refreshUiScaleMetrics();
	});
}

void ScriptConstructorView::refreshUiScaleMetrics()
{
	// Only a real scale change may relayout: the signal also fires for preference refreshes
	// that leave the scale identical, and every relayout here rebuilds the whole chrome.
	const qreal scale = currentUiScale();
	if(_appliedUiScale >= 0 && qFuzzyCompare(scale, _appliedUiScale))
		return;
	_appliedUiScale = scale;

	JASPTIMER_SCOPE(ScriptConstructor refreshUiScaleMetrics);

	// A live drag holds items the rebuild replaces (the mouse-grab quirk): abort it first,
	// exactly like the debounced palette rebuild does.
	cancelDrag();

	// The persistent chrome (built once in buildChrome) baked its fonts and the theme's
	// scaled border radius at creation: re-apply those. Everything else is rebuilt below and
	// picks the new metrics up at creation.
	applyChromeMetrics();

	// Prototypes and node items bake their font and block sizes at creation, and the palette
	// width bookkeeping is derived from them: rebuild through the exact paths a mode change /
	// model reset uses (no bespoke rescale walk over existing items, so there is no second
	// code path to keep drift-free). Each build ends in layoutAll(), which re-emits
	// desiredMinimumHeightChanged when the value moved.
	buildOperatorBar();
	buildColumnPalette();
	buildFunctionPalette();
	rebuildFormulaItems();
}

void ScriptConstructorView::applyChromeMetrics()
{
	JaspTheme * theme = JaspTheme::currentTheme();

	if(QQuickText * hint = qobject_cast<QQuickText*>(_hint.data()))
		hint->setFont(constructorFont());

	// The generated-R display follows the theme's own (scaled) R-code font, like at build.
	if(QQuickText * rCode = qobject_cast<QQuickText*>(_rCodeDisplay.data()))
		rCode->setFont(theme ? theme->fontRCode() : QFont());

	for(QQuickTextField * input : { _columnSearchInput.data(), _functionSearchInput.data() })
		if(input)
			input->setFont(constructorFont());

	for(QQuickItem * box : { _columnSearchBox.data(), _functionSearchBox.data() })
		if(QQuickRectangle * rect = qobject_cast<QQuickRectangle*>(box))
			rect->setRadius(theme ? theme->borderRadius() : 4.0);
}

// -------------------------------------------------------------------------------------
// Chrome + item tree
// -------------------------------------------------------------------------------------

void ScriptConstructorView::componentComplete()
{
	JASPTIMER_FINISH(ScriptConstructorView ctorToComponentComplete);
	JASPTIMER_SCOPE(ScriptConstructorView componentComplete);

	QQuickItem::componentComplete();
	_componentComplete = true;

	// With deferUntilVisible the (expensive) chrome + palettes are only built once the
	// view is effectively visible (e.g. the computed-column constructor in a hidden
	// StackLayout tab). The singleShot re-check runs after the surrounding layout has
	// applied its page visibility, so a tab that is current from the start still builds.
	if(!_deferUntilVisible)
		ensureChromeBuilt();
	else
		QTimer::singleShot(0, this, [this]()
		{
			if(_componentComplete && !_chromeBuilt && isVisible())
				ensureChromeBuilt();
		});

	// If no columns model was bound from QML (e.g. the property name shadows the
	// `columnsModel` context property), fall back to the ColumnsModel singleton so the palette
	// tracks dataset changes. setColumnsModel() wires the model signals and, when the chrome is
	// already built, populates the palette directly; in the deferred-chrome case it only connects
	// (buildColumnPalette() early-returns while the palette item does not exist) and buildChrome()
	// populates the palette when it runs later.
	if(!_columnsModel)
		setColumnsModel(ColumnsModel::singleton());
}

void ScriptConstructorView::ensureChromeBuilt()
{
	if(_chromeBuilt)
		return;

	JASPTIMER_SCOPE(ScriptConstructor ensureChromeBuilt);

	buildChrome();

	// Seed the dataset constructor's default slate BEFORE the first item build (and before
	// _chromeBuilt: seedComputedDataSetIfEmpty's reset() then early-returns inside the rebuild
	// connection, and the rebuildFormulaItems() below renders the seeded row).
	seedComputedDataSetIfEmpty();
	_chromeBuilt = true;
	// The layout now reflects the current scale: refreshUiScaleMetrics() only rebuilds when
	// this moves (so a stale connect from before the build never triggers a first rebuild).
	_appliedUiScale = currentUiScale();

	rebuildFormulaItems();
}

void ScriptConstructorView::itemChange(ItemChange change, const ItemChangeData & value)
{
	QQuickItem::itemChange(change, value);

	// When the item becomes effectively visible (including ancestor-driven changes like
	// a StackLayout switching to its tab) build the chrome if it hasn't been built yet.
	if(change == ItemVisibleHasChanged && value.boolValue && _componentComplete && !_chromeBuilt)
		ensureChromeBuilt();
}

void ScriptConstructorView::buildChrome()
{
	JASPTIMER_SCOPE(ScriptConstructor buildChrome);
	JaspTheme * theme = JaspTheme::currentTheme();

	QQuickRectangle * background = new QQuickRectangle();
	background->setParentItem(this);
	background->setZ(-3);
	background->setColor(theme ? theme->white() : QColor("white"));
	_background = background;

	// Faint centred decoration distinguishing the three constructor flavours.
	ScriptImage * decoration = new ScriptImage(this);
	decoration->setParentItem(this);
	decoration->setZ(-2);

	// The source image loads asynchronously; re-layout once its intrinsic size is known so the
	// watermark gets sized (it is otherwise left at 0x0 until an unrelated relayout happens).
	connect(decoration, &QQuickItem::implicitWidthChanged,		this, [this](){ if(_chromeBuilt) layoutAll(); });
	connect(decoration, &QQuickItem::implicitHeightChanged,		this, [this](){ if(_chromeBuilt) layoutAll(); });
	_backgroundDecoration = decoration;
	updateBackgroundDecoration();

	_operatorBar = new QQuickItem(this);
	_operatorBar->setParentItem(this);
	_operatorBar->setZ(3);

	// The operator prototypes live in a content item that is centred within the top bar.
	_operatorBarContent = new QQuickItem(_operatorBar);

	_columnPalette = new ScriptPalette(this);
	_columnPalette->setParentItem(this);

	_functionPalette = new ScriptPalette(this);
	_functionPalette->setParentItem(this);

	// The drop area is framed, like rectangularColumnContainer in the old constructors:
	// a transparent rectangle with a thin border around the script column and the trash.
	QQuickRectangle * scriptArea = new QQuickRectangle();
	scriptArea->setParentItem(this);
	scriptArea->setClip(true);
	scriptArea->setColor(Qt::transparent);
	scriptArea->border()->setWidth(scriptAreaBorderWidth);
	scriptArea->border()->setColor(theme ? theme->uiBorder() : QColor("grey"));
	_scriptArea = scriptArea;

	_scriptColumn = new QQuickItem(_scriptArea);
	_scriptColumn->setParentItem(_scriptArea);

	ScriptTrashItem * trash = new ScriptTrashItem(this);
	trash->setToolTipText(tr("Dump unwanted snippets here; double-click to erase the entire slate"));
	trash->setParentItem(_scriptArea);
	trash->setZ(10);
	_trash = trash;

	// Trash icon; centred inside the drop zone by layoutAll(), which owns the trash geometry.
	ScriptImage * icon = new ScriptImage(this); // `this` for the QQmlContext; _trash is C++-created and has none
	icon->setParentItem(_trash);
	icon->setSource(QUrl((theme ? theme->iconPath() : QString()) + "/trashcan.png")); // same string->QUrl conversion as the old property write
	icon->setAcceptedMouseButtons(Qt::NoButton);
	_trashIcon = icon;

	QQuickText * hint = new QQuickText();
	hint->setParentItem(this);
	hint->setVAlign(QQuickText::AlignVCenter);
	hint->setHAlign(QQuickText::AlignHCenter);
	hint->setWrapMode(QQuickText::Wrap);
	hint->setColor(theme ? theme->textEnabled() : QColor("black"));
	hint->setFont(constructorFont());
	hint->setZ(5);
	_hint = hint;

	// The hint wraps, so its height changes with its text and with the width it gets. Re-run the
	// layout when that happens, or a message that grew to two lines would run under the script
	// area. Queued, because this also fires from inside layoutAll() (which sets the hint's width).
	connect(hint, &QQuickText::contentHeightChanged, this, [this]()
	{
		if(!_chromeBuilt || _hintRelayoutScheduled)
			return;

		_hintRelayoutScheduled = true;
		QTimer::singleShot(0, this, [this]()
		{
			_hintRelayoutScheduled = false;
			if(_chromeBuilt)
				layoutAll();
		});
	});

	// Generated R code display (computed-column mode, toggled via showGeneratedRCode).
	QQuickText * rCodeDisplay = new QQuickText();
	rCodeDisplay->setParentItem(this);
	rCodeDisplay->setVAlign(QQuickText::AlignVCenter);
	rCodeDisplay->setWrapMode(QQuickText::Wrap);
	rCodeDisplay->setColor(theme ? theme->textEnabled() : QColor("black"));
	rCodeDisplay->setFont(theme ? theme->fontRCode() : QFont());
	rCodeDisplay->setVisible(false);
	rCodeDisplay->setZ(5);
	_rCodeDisplay = rCodeDisplay;

	// The two bottom search boxes (left = datasets/filters/columns, right = functions). Each is
	// a QQuickTextField (native placeholderText + native accessibility) on a box styled exactly
	// like the data view's column-filter TextField (DataTableView.qml): controlBackgroundColor,
	// a 1px buttonBorderColor border and the theme's border radius. Text changes go through
	// schedulePaletteRebuild() - NEVER a direct rebuild: it is debounced and runs cancelDrag()
	// first, which is mandatory (rebuilding the palette while a drag holds a prototype would
	// kill the mouse grab, see the mouse-grab-during-rebuild quirk).
	auto makeSearchBox = [this, theme](const QString & placeholder)
		-> QPair<QQuickRectangle*, QQuickTextField*>
	{
		QQuickRectangle * box = new QQuickRectangle();
		box->setParentItem(this);
		box->setColor(theme ? theme->controlBackgroundColor() : QColor("white"));
		box->border()->setWidth(1.0);
		box->border()->setColor(theme ? theme->buttonBorderColor() : QColor("grey"));
		box->setRadius(theme ? theme->borderRadius() : 4.0);
		box->setZ(5);

		QQuickTextField * input = new QQuickTextField();
		input->setParentItem(box);
		input->setSelectByMouse(true);
		input->setFont(constructorFont());
		input->setColor(theme ? theme->textEnabled() : QColor("black"));
		input->setVAlign(QQuickTextInput::AlignVCenter);
		input->setPlaceholderText(placeholder);

		//The search field is an accessibility entry (the flag makes QtQuick's traversal
		//enumerate it; the factory hands out the native QAccessibleQuickTextInput interface,
		//placeholder text included - Qt's own factory answers only "QQuickTextInput").
		markItemAccessible(input);

		return { box, input };
	};

	QQuickRectangle * columnBox		= nullptr;
	QQuickTextField * columnInput	= nullptr;
	QPair<QQuickRectangle*, QQuickTextField*> columnPair = makeSearchBox(tr("Filter columns..."));
	columnBox = columnPair.first;
	columnInput = columnPair.second;
	_columnSearchBox = columnBox;
	_columnSearchInput = columnInput;

	QQuickRectangle * functionBox	= nullptr;
	QQuickTextField * functionInput	= nullptr;
	QPair<QQuickRectangle*, QQuickTextField*> functionPair = makeSearchBox(tr("Filter functions..."));
	functionBox = functionPair.first;
	functionInput = functionPair.second;
	_functionSearchBox = functionBox;
	_functionSearchInput = functionInput;

	// Store the query and defer the rebuild; both boxes share the (debounced, drag-safe) path.
	connect(columnInput, &QQuickTextInput::textChanged, this, [this, columnInput]()
	{
		_columnSearchQuery = columnInput->text();
		schedulePaletteRebuild();
	});
	connect(functionInput, &QQuickTextInput::textChanged, this, [this, functionInput]()
	{
		_functionSearchQuery = functionInput->text();
		schedulePaletteRebuild();
	});

	buildOperatorBar();
	buildColumnPalette();
	buildFunctionPalette();
	refreshHint();
}

ScriptNodeItem * ScriptConstructorView::makeNodeItem(ScriptNode * node, QQuickItem * parent)
{
	ScriptNodeItem * item = new ScriptNodeItem(this, node, parent);
	item->rebuild();
	_nodeItems[node] = item;
	return item;
}

ScriptNodeItem * ScriptConstructorView::addPrototypeItem(ScriptNode * proto, QQuickItem * content, qreal maxTextWidth)
{
	ScriptNodeItem * item = new ScriptNodeItem(this, proto, content);
	item->setAcceptsDrops(false);
	item->setMaxTextWidth(maxTextWidth);
	item->rebuild();

	// Cursor affordances: the foldable filter entries get the pointing hand (like the dataset
	// headers), every draggable prototype (columns, functions, operators) the open hand. The
	// closed hand comes with the drag itself (startDragNew/startDragExisting).
	if(proto->type() == ScriptNode::Type::Column && static_cast<ScriptNodeColumn*>(proto)->isFilterRef())
		item->setCursor(Qt::PointingHandCursor);
	else
		item->setCursor(Qt::OpenHandCursor);

	//Every palette prototype is an accessibility entry (flag + factory interface, see
	//markItemAccessible): the flat list of names is what AT reads.
	markItemAccessible(item);

	return item;
}

void ScriptConstructorView::clearFormulaItems()
{
	// Delete only root items; child node items are QQuickItem children of their
	// parent node/drop-spot and are destroyed transitively. Deleting every entry in
	// _nodeItems would double-free the children.
	for(ScriptNodeItem * item : _rootItems)
		if(item)
			item->deleteLater();

	_nodeItems.clear();
	_rootItems.clear();

	// The root drop spots are view-owned items (no model node behind them): freed here,
	// rebuilt by rebuildFormulaItems from the current formula count.
	for(ScriptDropSpot * spot : _rootDropSpots)
		if(spot)
			spot->deleteLater();
	_rootDropSpots.clear();
}

void ScriptConstructorView::_clearPaletteChildren(QQuickItem * palette)
{
	if(!palette) return;

	JASPTIMER_SCOPE(ScriptConstructor clearPaletteChildren);

	for(QQuickItem * child : palette->childItems())
	{
		// Palette prototype items own their ScriptNode prototype; free it too.
		if(auto * ni = qobject_cast<ScriptNodeItem*>(child))
			if(ni->node())
				ni->node()->deleteLater();
		child->deleteLater();
	}
}

void ScriptConstructorView::rebuildFormulaItems()
{
	if(!_chromeBuilt || !_scriptColumn)
		return;

	JASPTIMER_SCOPE(ScriptConstructor rebuildFormulaItems);

	clearFormulaItems();

	for(ScriptNode * formula : _model.formulas())
	{
		ScriptNodeItem * item = makeNodeItem(formula, _scriptColumn);
		_rootItems.append(item);
	}

	// Root drop spots: one below each formula row, targeting the position right after it
	// (the spot below the last row is the "new row" spot; the spot between two rows is the
	// "insert here" spot). With no formulas a single default one targets position 0. They
	// are plain ScriptDropSpots (same gray "..." styling, hover/error markers) and accept
	// anything any palette entry can offer - the mode checks judge the result at apply time.
	// NB: they are NOT part of the bestDropSpotFor fallback chains (only a precise hit
	// resolves to them), so dropping next to one still absorbs into a formula (gobble).
	const int formulaCount = static_cast<int>(_rootItems.size());
	const int spotCount    = formulaCount == 0 ? 1 : formulaCount;

	for(int k = 0; k < spotCount; k++)
	{
		ScriptDropSpot * spot = new ScriptDropSpot(this, _scriptColumn);
		// A stable name so QML (and debugging tooling) can tell the root spots apart from
		// the formula-internal ones.
		spot->setObjectName("scriptConstructorRootDropSpot");

		DropTarget target = DropTarget::root(formulaCount == 0 ? 0 : k + 1);
		target.dropKeys	= rootDropSpotKeys();
		target.optional	= true;		// an empty row is never a completeness error
		spot->setTarget(target);

		// The gray "..." placeholder (the marker border stays hidden until a drag hovers
		// or an error is flagged - identical to every other empty spot).
		spot->setDefaultText("...");

		// The item spans the whole inter-row band, so the invisible hit area is contiguous
		// with the rows above and below (the visible "..." is centered inside it).
		spot->setDefaultSize(QSizeF(blockDim() * 3, blockDim() + spacing() * 2));

		_rootDropSpots.append(spot);
	}

	layoutAll();
}

void ScriptConstructorView::layoutAll()
{
	JASPTIMER_SCOPE(ScriptConstructor layoutAll);
	qreal w = width(), h = height();
	qreal barH = blockDim() * 1.75;

	// Each palette autosizes to its own widest entry: the columns on the left are usually much
	// narrower than the functions on the right, and one shared width left a wide empty gap
	// between the column names and the script area. Both keep a floor (so a dataset of very
	// short names still reads as a column) and a cap (so the script area keeps its room).
	auto paletteWidth = [&](qreal contentWidth)
	{
		return std::min(std::max(contentWidth, blockDim() * 4), w / 3.0);
	};

	// Both palettes keep a margin towards the script area, so that neither the widest column name
	// nor the function entries touch its border. The function palette keeps the same margin on
	// its right as well, so its widest entry does not run into the edge of the window.
	const qreal paletteMargin = blockDim() / 2;

	qreal columnPaletteW	= paletteWidth(_columnPaletteContentWidth + paletteMargin),
		  functionPaletteW	= paletteWidth(_functionPaletteContentWidth + 2 * paletteMargin);

	// The hint wraps, so reserve the height it actually needs instead of a single line: the
	// script area above it then shrinks to match, rather than the text running underneath it.
	// Its width does not depend on its height, so it can be set here already.
	qreal hintH = 0;
	if(_hint)
	{
		_hint->setWidth(std::max(qreal(0), w - columnPaletteW - functionPaletteW));
		hintH = std::max(fontPixelSize(), _hint->property("contentHeight").toReal()) + 2 * spacing();
	}

	// Reserve space at the bottom for the generated-R display (computed columns only).
	bool showRCode = _showGeneratedRCode && _model.mode() != ScriptConstructorMode::Filter;
	qreal rCodeH = (showRCode && _rCodeDisplay) ? fontPixelSize() * 2 + spacing() * 2 : 0;

	// The bottom strip: the two search boxes (top-aligned with the script area's bottom edge),
	// the hint between them, and the generated-R display below the hint. The strip is as tall
	// as the taller of box and hint (the hint may wrap to two lines), plus the R display's
	// reservation - what is left for the operator bar's siblings shrinks accordingly.
	const qreal searchBoxH = blockDim() * 1.5;
	const qreal stripH = std::max(searchBoxH, hintH) + rCodeH;

	const qreal contentH = std::max(qreal(0), h - barH - stripH);
	// Top of the strip == bottom of the script area == top of the search boxes (explicit request).
	const qreal stripTop = barH + contentH;

	if(_background)
	{
		_background->setWidth(w);
		_background->setHeight(h);
	}

	if(_backgroundDecoration)
	{
		// Cache the image's natural size on the first layout where it is known (the load).
		// After that the Image's `sourceSize = width * 2` binding makes implicitWidth follow
		// width, so we must use the cached natural size rather than re-reading implicitWidth.
		if(_backgroundImageSize.isEmpty())
		{
			const qreal iw = _backgroundDecoration->property("implicitWidth").toReal();
			const qreal ih = _backgroundDecoration->property("implicitHeight").toReal();
			if(iw > 0 && ih > 0)
				_backgroundImageSize = QSizeF(iw, ih);
		}

		if(!_backgroundImageSize.isEmpty())
		{
			const qreal iw = _backgroundImageSize.width();
			const qreal ih = _backgroundImageSize.height();

			if(w > 0 && h > 0)
			{
				// Fit within half the view, centred (matches the old fadeCollector watermark).
				const qreal ratio = std::min(std::min(w / iw, h / ih), qreal(1.0)) * 0.5;
				const qreal dw = iw * ratio, dh = ih * ratio;
				_backgroundDecoration->setWidth(dw);
				_backgroundDecoration->setHeight(dh);
				_backgroundDecoration->setX((w - dw) / 2);
				_backgroundDecoration->setY((h - dh) / 2);
			}
			else
			{
				_backgroundDecoration->setWidth(iw);
				_backgroundDecoration->setHeight(ih);
			}
		}
	}

	if(_operatorBar)
	{
		_operatorBar->setX(0);
		_operatorBar->setY(0);
		_operatorBar->setWidth(w);
		_operatorBar->setHeight(barH);

		// Centre the operator row within the top bar.
		if(_operatorBarContent)
		{
			_operatorBarContent->setX((w - _operatorBarContent->width()) / 2);
			_operatorBarContent->setY((barH - _operatorBarContent->height()) / 2);
		}
	}

	if(_columnPalette)
	{
		_columnPalette->setX(0);
		_columnPalette->setY(barH);
		_columnPalette->setWidth(columnPaletteW);
		_columnPalette->setHeight(contentH);
	}

	if(_functionPalette)
	{
		_functionPalette->setX(w - functionPaletteW);
		_functionPalette->setY(barH);
		_functionPalette->setWidth(functionPaletteW);
		_functionPalette->setHeight(contentH);

		// Indent the entries; the palette only ever scrolls vertically, so its content keeps this x.
		if(QQuickItem * content = _functionPalette->content())
			content->setX(paletteMargin);
	}

	if(_scriptArea)
	{
		_scriptArea->setX(columnPaletteW);
		_scriptArea->setY(barH);
		_scriptArea->setWidth(w - columnPaletteW - functionPaletteW);
		_scriptArea->setHeight(contentH);
	}

	if(_hint)
	{
		_hint->setX(columnPaletteW);
		_hint->setY(stripTop);	// top-aligned with the search boxes, in the same strip
		_hint->setWidth(w - columnPaletteW - functionPaletteW);
		_hint->setHeight(hintH);
	}

	if(_rCodeDisplay)
	{
		_rCodeDisplay->setVisible(showRCode);
		_rCodeDisplay->setX(columnPaletteW);
		_rCodeDisplay->setY(h - rCodeH);	// below the hint (which ends exactly here)
		_rCodeDisplay->setWidth(w - columnPaletteW - functionPaletteW);
		_rCodeDisplay->setHeight(rCodeH);
	}

	// The search boxes flank the hint in the bottom strip, each spanning its palette's width.
	if(_columnSearchBox)
	{
		_columnSearchBox->setX(0);
		_columnSearchBox->setY(stripTop);
		_columnSearchBox->setWidth(columnPaletteW);
		_columnSearchBox->setHeight(searchBoxH);
	}
	if(_functionSearchBox)
	{
		_functionSearchBox->setX(w - functionPaletteW);
		_functionSearchBox->setY(stripTop);
		_functionSearchBox->setWidth(functionPaletteW);
		_functionSearchBox->setHeight(searchBoxH);
	}

	// The input gets a small inset inside its box; its placeholder is rendered by the
	// TextField itself (QQuickTextField), so the box has exactly one child to position.
	auto layoutSearchInput = [&](QQuickItem * box, QQuickTextField * input)
	{
		if(!box || !input)
			return;
		const qreal inset = spacing() * 2;
		input->setX(inset);
		input->setY(0);
		input->setWidth(std::max(qreal(0), box->width() - 2 * inset));
		input->setHeight(box->height());
	};
	layoutSearchInput(_columnSearchBox, _columnSearchInput);
	layoutSearchInput(_functionSearchBox, _functionSearchInput);

	if(_trash)
	{
		qreal trashDim = blockDim() * 3;
		_trash->setWidth(trashDim);
		_trash->setHeight(trashDim);
		_trash->setX(_scriptArea->width() - trashDim - spacing());
		_trash->setY(_scriptArea->height() - trashDim - spacing());

		// Icon centred in the drop zone, at the 0.9 padding of the old DropTrash.qml
		// (PreserveAspectFit then paints it at the icon's own aspect, as it did before).
		if(_trashIcon)
		{
			qreal iconDim = trashDim * 0.9;
			_trashIcon->setWidth(iconDim);
			_trashIcon->setHeight(iconDim);
			_trashIcon->setX((trashDim - iconDim) / 2);
			_trashIcon->setY((trashDim - iconDim) / 2);
		}
	}

	layoutScriptArea();

	// Theme metrics (and thus the desired minimum height) can change with the ui scale;
	// only notify the QML binding when the value really moved.
	const qreal minH = desiredMinimumHeight();
	if(!qFuzzyCompare(minH, _lastDesiredMinimumHeight))
	{
		_lastDesiredMinimumHeight = minH;
		emit desiredMinimumHeightChanged();
	}
}

void ScriptConstructorView::layoutScriptArea()
{
	if(!_scriptColumn) return;

	JASPTIMER_SCOPE(ScriptConstructor layoutScriptArea);

	qreal y = spacing();
	qreal x = spacing();

	// Each formula row is followed by its root drop spot (one per row; a single default one
	// when there are no formulas). The spot's item spans the whole inter-row band, so the
	// rows sit spacing() apart from it on both sides.
	const int rowCount	= _rootItems.size();
	const int spotCount	= _rootDropSpots.size();

	for(int i = 0; i < std::max(rowCount, spotCount); i++)
	{
		if(i < rowCount)
		{
			ScriptNodeItem * item = _rootItems[i];
			item->layout();
			item->setX(x);
			item->setY(y);
			y += item->preferredHeight() + spacing();
		}

		if(i < spotCount)
		{
			ScriptDropSpot * spot = _rootDropSpots[i];
			spot->layout();
			spot->setX(x);
			spot->setY(y);
			y += spot->height() + spacing();
		}
	}

	// Inset by the frame so snippets don't sit on the script area's border.
	_scriptColumn->setX(scriptAreaBorderWidth);
	_scriptColumn->setY(scriptAreaBorderWidth);
	_scriptColumn->setWidth((_scriptArea ? _scriptArea->width() : width()) - 2 * scriptAreaBorderWidth);
	_scriptColumn->setHeight(y);
}

void ScriptConstructorView::geometryChange(const QRectF & newGeometry, const QRectF & oldGeometry)
{
	QQuickItem::geometryChange(newGeometry, oldGeometry);

	if(newGeometry.size() != oldGeometry.size())
		layoutAll();
}

void ScriptConstructorView::keyPressEvent(QKeyEvent * event)
{
	if(event->matches(QKeySequence::Undo))
	{
		undo();
		event->accept();
		return;
	}
	if(event->matches(QKeySequence::Redo))
	{
		redo();
		event->accept();
		return;
	}

	QQuickItem::keyPressEvent(event);
}

void ScriptConstructorView::refreshHint()
{
	if(!_hint) return;

	JaspTheme * theme = JaspTheme::currentTheme();

	if(!_filterErrorMsg.isEmpty())
	{
		_hint->setProperty("text", _filterErrorMsg);
		_hint->setProperty("color", theme ? theme->redDarker() : QColor("darkred"));
	}
	else
	{
		QString text = _hintText.isEmpty() ? defaultHintText() : _hintText;
		_hint->setProperty("text", text);
		_hint->setProperty("color", theme ? theme->textEnabled() : QColor("black"));
	}
}

QString ScriptConstructorView::defaultHintText() const
{
	return _model.mode() == ScriptConstructorMode::Filter
		? tr("Welcome to the drag and drop filter!")
		: _model.mode() == ScriptConstructorMode::ComputedDataSet
		? tr("Welcome to the drag and drop dataset constructor!")
		: tr("Welcome to the drag and drop computed column constructor!");
}

void ScriptConstructorView::updateBackgroundDecoration()
{
	JASPTIMER_SCOPE(ScriptConstructor updateBackgroundDecoration);

	if(!_backgroundDecoration) return;

	// The watermark marks which constructor this is: filter (funnel), computed dataset
	// (data table) or computed column (column capital). ComputedDataSet used to fall in
	// the else branch and showed the computed-column watermark.
	const QString file = _model.mode() == ScriptConstructorMode::Filter
		? QString("filterConstructorBackground.png")
		: _model.mode() == ScriptConstructorMode::ComputedDataSet
			? QString("datasetConstructorBackground.png")
			: QString("columnConstructorBackground.png");

	JaspTheme * theme = JaspTheme::currentTheme();

	_backgroundImageSize = QSizeF();
	_backgroundDecoration->setProperty("source", (theme ? theme->iconPath() : QString()) + "/" + file);
}

// =====================================================================================
// Palettes + operator bar
// =====================================================================================

void ScriptConstructorView::buildOperatorBar()
{
	if(!_operatorBar) return;

	JASPTIMER_SCOPE(ScriptConstructor buildOperatorBar);

	// Clear any previously built operator prototypes (buildOperatorBar also runs again on
	// every mode change / deferred rebuild; without this the prototypes accumulate).
	_clearPaletteChildren(_operatorBarContent);

	// Left-to-right flow along the bar; operatorBarOnly functions (sqrt, !) are functions
	// interspersed among the operators (they belong only in the bar, not in the function
	// palette): each is placed directly after the operator named by its barAfter, and the
	// ones without a barAfter are appended after the operator list in registration order.
	auto placeItem = [this](qreal & x, ScriptNode * proto)
	{
		ScriptNodeItem * item = addPrototypeItem(proto, _operatorBarContent);
		item->setX(x);
		item->setY(0);
		x += item->preferredWidth() + spacing() * 2;
	};

	const ScriptConstructorRegistry & registry = ScriptConstructorRegistry::instance();

	qreal x = 0;
	for(const ScriptOperatorDef & def : registry.operatorsForMode(_model.mode()))
	{
		placeItem(x, new ScriptNodeOperator(def.op, def.vertical));
		for(const ScriptFunctionDef & func : registry.functions())
			if(func.operatorBarOnly && func.barAfter == def.op)
				placeItem(x, new ScriptNodeFunction(func.name));
	}
	for(const ScriptFunctionDef & func : registry.functions())
		if(func.operatorBarOnly && func.barAfter.empty())
			placeItem(x, new ScriptNodeFunction(func.name));

	_operatorBarContent->setWidth(x);
	_operatorBarContent->setHeight(blockDim());

#ifdef PROFILE_JASP
	Log::log() << "ScriptConstructor buildOperatorBar created " << _operatorBarContent->childItems().size() << " items" << std::endl;
#endif
}

void ScriptConstructorView::buildFunctionPalette()
{
	if(!_functionPalette) return;

	JASPTIMER_SCOPE(ScriptConstructor buildFunctionPalette);

	QQuickItem * content = _functionPalette->content();
	_clearPaletteChildren(content);

	const ScriptConstructorRegistry & registry = ScriptConstructorRegistry::instance();

	// Function search: case-insensitive substring on the entry name. The operator bar is NOT
	// filtered - it is the always-visible quick set.
	const QString query = _functionSearchQuery.trimmed();
	auto nameMatches = [&query](const std::string & name)
	{
		return query.isEmpty() || tq(name).contains(query, Qt::CaseInsensitive);
	};

	qreal maxW = 0;
	qreal y = spacing();

	auto placeItem = [&](ScriptNode * proto)
	{
		ScriptNodeItem * item = addPrototypeItem(proto, content);
		item->setX(spacing());
		item->setY(y);
		y += item->preferredHeight() + spacing();
		maxW = std::max(maxW, item->preferredWidth());
	};

	// In ComputedDataSet mode the datasetOnly row functions (data.frame) come FIRST: building
	// the dataset is that constructor's primary action, and functions-first used to push
	// data.frame to the very bottom of the palette.
	if(_model.mode() == ScriptConstructorMode::ComputedDataSet)
		for(const ScriptFunctionDef & def : registry.rowFunctionsForMode(_model.mode()))
			if(def.datasetOnly && nameMatches(def.name))
				placeItem(new ScriptNodeRowFunction(def.name));

	for(const ScriptFunctionDef & def : registry.functionsForMode(_model.mode()))
		if(nameMatches(def.name))
			placeItem(new ScriptNodeFunction(def.name));

	for(const ScriptFunctionDef & def : registry.rowFunctionsForMode(_model.mode()))
		if(!def.datasetOnly && nameMatches(def.name))
			placeItem(new ScriptNodeRowFunction(def.name));

	_functionPaletteContentWidth = maxW + spacing() * 2;
	_functionPalette->setContentHeight(y);
#ifdef PROFILE_JASP
	Log::log() << "ScriptConstructor buildFunctionPalette created " << content->childItems().size() << " items" << std::endl;
#endif
	if(_chromeBuilt) layoutAll();
}

void ScriptConstructorView::buildColumnPalette()
{
	if(!_columnPalette) return;

	JASPTIMER_SCOPE(ScriptConstructor buildColumnPalette);

	// (Re)build the O(1) column cache in a single pass before creating items, so each
	// ScriptNodeItem::rebuild() below avoids its own O(N) scan of the columns model.
	rebuildColumnCache();

	QQuickItem * content = _columnPalette->content();

	// Clear any previously built column prototypes (rebuilt when the dataset changes).
	_clearPaletteChildren(content);

	// One very long name must not widen the whole palette: cap it at the theme's text-field
	// width and elide the rest. ScriptNodeItem (and the dataset header) moves an elided text
	// into its tooltip, so the full name stays reachable. An entry is icon + spacing + text,
	// and the palette pads the content by spacing() on the left (the width bookkeeping below
	// adds the leading spacing to every entry's right edge).
	JaspTheme  *	theme		= JaspTheme::currentTheme();
	const qreal		maxItemW	= (theme ? theme->textFieldWidth() : blockDim() * 10) - spacing() * 2;
	const qreal		maxTextW	= std::max(blockDim(), maxItemW - blockDim() - spacing());

	qreal maxW = 0;
	qreal y = spacing();

	if(Workspace * ws = Workspace::singleton())
	{
		// The dataset accordion: one header per loaded dataset, its filter entries when open,
		// the open filter's column entries under it. Everything comes from the catalog, re-
		// resolved fresh on every rebuild - the fold state is id-based, so it survives.

		//Filter mode scopes the palette to the edited filter's dataset: a filter's code reads
		//columns of its own dataset, and showing other datasets' columns would suggest
		//references the user probably does not want. The accordion shape stays: the dataset
		//header, ALL its filters, the open filter's columns. The chains still reach other
		//datasets for hand-typing; the palette keeps the user oriented. Computed datasets and
		//computed columns keep the full catalog (merging several datasets is their purpose).
		//An unresolvable context falls back to the shown dataset (the user is looking at it).
		std::vector<WorkspacePaletteDataSet> catalog = ws->paletteCatalog();

		if(_model.mode() == ScriptConstructorMode::Filter)
		{
			int scopeId = -1;

			if(_contextFilterId >= 0)
				if(Filter * contextFilter = ws->filterById(_contextFilterId); contextFilter && contextFilter->data())
					scopeId = contextFilter->data()->id();

			if(scopeId < 0)
				scopeId = ws->shownDataSetId();

			catalog.erase(std::remove_if(catalog.begin(), catalog.end(),
								[scopeId](const WorkspacePaletteDataSet & ds){ return ds.id != scopeId; }),
						catalog.end());
		}

		// UNTIL THE USER FOLDS SOMETHING, the accordion FOLLOWS the constructor's context:
		// the context filter open (its columns visible immediately - the UX the flat palette
		// had, and "the shown filter" the constructor is linked with), else the shown
		// dataset's default filter. QML may bind contextFilterId late (the filter model
		// resolves after construction) and the editors switch filters live, so re-seeding on
		// every rebuild keeps the right filter in view; the first user click sets
		// _userFoldedAccordion and the fold state is theirs from then on.
		if(!_userFoldedAccordion)
		{
			_openDataSetId	= -1;
			_openFilterId	= -1;

			if(_contextFilterId >= 0)
				for(const WorkspacePaletteDataSet & ds : catalog)
					for(const WorkspacePaletteFilter & f : ds.filters)
						if(f.id == _contextFilterId)
						{
							_openDataSetId = ds.id;
							_openFilterId = f.id;
						}

			if(_openDataSetId < 0)
			{
				const int shownDataSetId = ws->shownDataSetId();
				for(const WorkspacePaletteDataSet & ds : catalog)
					if(ds.id == shownDataSetId)
					{
						_openDataSetId = ds.id;
						for(const WorkspacePaletteFilter & f : ds.filters)
							if(f.isDefault)
								_openFilterId = f.id;
					}
			}
		}

		// Column search: case-insensitive substring on dataset TITLE, filter NAME and TITLE,
		// and column NAME. A level is visible when it matches or anything below it matches;
		// datasets containing nothing matching disappear entirely. Closed datasets stay closed
		// (the search never auto-expands).
		const QString query = _columnSearchQuery.trimmed();
		auto matches = [&query](const QString & text)
		{
			return !query.isEmpty() && text.contains(query, Qt::CaseInsensitive);
		};

		// Per-dataset visibility, computed once and shared by the search fallback below and
		// the render loop: dsVisible[i] = the dataset matches or anything below it matches;
		// filterVisible[i][j] = the filter matches or any of its dataset's columns matches.
		std::vector<bool>			dsVisible(catalog.size(), false);
		std::vector<std::vector<bool>> filterVisible(catalog.size());
		for(size_t i = 0; i < catalog.size(); i++)
		{
			const WorkspacePaletteDataSet & ds = catalog[i];
			filterVisible[i].resize(ds.filters.size(), false);

			bool anyColumnMatches = false;
			for(const WorkspacePaletteColumn & c : ds.columns)
				anyColumnMatches = anyColumnMatches || matches(c.name);

			bool any = matches(ds.title);
			for(size_t j = 0; j < ds.filters.size(); j++)
			{
				filterVisible[i][j] = matches(ds.filters[j].name) || matches(ds.filters[j].title) || anyColumnMatches;
				any = any || filterVisible[i][j];
			}
			dsVisible[i] = any;
		}

		// The search renders through an EFFECTIVE fold state: when nothing is effectively open
		// (the user had nothing open, or the dataset/filter they had open is filtered out of
		// the visible set), the top dataset (filter) that still has results takes its place -
		// otherwise a search could match content the user cannot see (closed datasets stay
		// closed, so the match would be invisible). Deliberately build-local: the real fold
		// state is untouched, so clearing the query restores exactly what the user had folded.
		int openDataSetId = _openDataSetId;
		int openFilterId  = _openFilterId;

		if(!query.isEmpty())
		{
			if(openDataSetId >= 0)
			{
				bool visible = false;
				for(size_t i = 0; i < catalog.size(); i++)
					if(catalog[i].id == openDataSetId)
					{
						visible = dsVisible[i];
						break;
					}

				if(!visible)
				{
					openDataSetId	= -1;
					openFilterId	= -1;
				}
			}

			//Nothing effectively open: the first visible dataset stands in for the search.
			if(openDataSetId < 0)
				for(size_t i = 0; i < catalog.size(); i++)
					if(dsVisible[i])
					{
						openDataSetId	= catalog[i].id;
						openFilterId	= -1;
						break;
					}

			//Within the (effective) open dataset, the open filter must be visible too - or the
			//first visible one stands in, so the search's column matches render.
			if(openDataSetId >= 0)
				for(size_t i = 0; i < catalog.size(); i++)
				{
					if(catalog[i].id != openDataSetId)
						continue;

					if(openFilterId >= 0)
					{
						bool visible = false;
						for(size_t j = 0; j < catalog[i].filters.size(); j++)
							if(catalog[i].filters[j].id == openFilterId)
							{
								visible = filterVisible[i][j];
								break;
							}

						if(visible)
							break;

						openFilterId = -1;
					}

					for(size_t j = 0; j < catalog[i].filters.size(); j++)
						if(filterVisible[i][j])
						{
							openFilterId = catalog[i].filters[j].id;
							break;
						}

					break;
				}
		}

		// FLAT layout - the fold structure carries the hierarchy, no indentation: dataset
		// headers, their filter entries and the open filter's columns all align at the same
		// left edge. maxW tracks the widest right edge (leading spacing included).
		auto placeEntry = [&](QQuickItem * item)
		{
			item->setX(spacing());
			item->setY(y);
			y += item->height() + spacing();
			maxW = std::max(maxW, spacing() + item->width());
		};

		for(size_t dsIndex = 0; dsIndex < catalog.size(); dsIndex++)
		{
			const WorkspacePaletteDataSet & ds = catalog[dsIndex];

			if(!query.isEmpty() && !dsVisible[dsIndex])
				continue;

			ScriptPaletteDatasetHeader * header = new ScriptPaletteDatasetHeader(this, content);
			header->setTitle(ds.title);
			header->setOpen(ds.id == openDataSetId);
			header->setMaxTextWidth(maxTextW);
			header->setOnClick([this, dataSetId = ds.id]() { togglePaletteDataSet(dataSetId); });
			header->layout();
			placeEntry(header);

			if(ds.id != openDataSetId)
				continue;

			for(size_t filterIndex = 0; filterIndex < ds.filters.size(); filterIndex++)
			{
				const WorkspacePaletteFilter & f = ds.filters[filterIndex];

				// Filter entry visible: it matches, or any of its dataset's columns matches.
				if(!query.isEmpty() && !filterVisible[dsIndex][filterIndex])
					continue;

				// The filter-as-data entry: a filter-ref prototype (click-to-fold + drag), NOT
				// a column - columnName stays empty, the node's mapping says the filter's NAME
				// lives in filterName only. Stamped with the invariant ids so display and
				// tooltip resolve the CURRENT titles (see ScriptNodeItem::rebuild).
				auto * proto = new ScriptNodeColumn("");
				proto->setIsFilterRef(true);
				proto->setFilterName(fq(f.name));
				proto->setDataSetName(fq(ds.title));
				proto->setDataSetId(ds.id);
				proto->setFilterId(f.id);

				ScriptNodeItem * item = addPrototypeItem(proto, content, maxTextW);
				item->setClickBeforeDrag([this, dataSetId = ds.id, filterId = f.id]()
					{ togglePaletteFilter(dataSetId, filterId); });

				//The CONTEXT filter entry is clickable but NOT draggable: this constructor's
				//code runs on that filter's slice, so its verdict on the frame would be
				//trivially TRUE - the engine rejects the reference loudly (for the filter
				//editor it is the circular self-reference). Clickable like the dataset
				//headers; every other filter stays draggable.
				if(f.id == _contextFilterId)
					item->setDragEnabled(false);

				//The fold affordance, same as the dataset headers - but only while closed:
				//an open filter's entry is already "expanded", growing it would mean nothing.
				item->setHoverGrow(f.id != openFilterId);
				placeEntry(item);

				// The slice's Row pseudo-column entry (the 1-based row numbers the slice
				// delivers, as data): every filter slice gets one, directly under its filter
				// entry, the context filter's included - the numbers are static per slice
				// (the mask delivery already applies the filter), so unlike the context
				// FILTER entry this one stays draggable. Same provenance stamping as the
				// columns: bare under the context filter (its namespace is the editor's own
				// - the emitted reference is the plain "Row"), stamped with the source slice
				// otherwise. No column-type stamp: row numbers are untyped numeric data.
				if(f.hasRow)
				{
					auto * rowProto = new ScriptNodeColumn("");
					rowProto->setIsRowRef(true);

					if(f.id != _contextFilterId)
					{
						rowProto->setDataSetName(fq(ds.title));
						rowProto->setFilterName(fq(f.name));
						rowProto->setDataSetId(ds.id);
						rowProto->setFilterId(f.id);
					}

					ScriptNodeItem * rowItem = addPrototypeItem(rowProto, content, maxTextW);
					placeEntry(rowItem);
				}

				if(f.id != openFilterId)
					continue;

				// The open filter's columns. Under the CONTEXT filter they render BARE: that
				// namespace is the editor's own (its emitted references need no qualification),
				// which covers the filter editor and the bareColumnsFromContext dataset editor
				// uniformly. Every other filter's columns render stamped with their source
				// slice - including the context dataset's other filters' columns (an improvement
				// over the old outward list, which omitted them entirely without a context).
				for(const WorkspacePaletteColumn & c : ds.columns)
				{
					if(!query.isEmpty() && !matches(c.name))
						continue;

					auto * colProto = new ScriptNodeColumn(fq(c.name));
					if(f.id != _contextFilterId)
					{
						colProto->setDataSetName(fq(ds.title));
						colProto->setFilterName(fq(f.name));
						colProto->setDataSetId(ds.id);
						colProto->setFilterId(f.id);

						// The source column's type rides on the node (the own-dataset type
						// provider cannot answer for another dataset's column) - and with it
						// the type segment of the emitted reference.
						if(c.type > 0)
							colProto->setColumnTypeUser(c.type);
					}

					ScriptNodeItem * colItem = addPrototypeItem(colProto, content, maxTextW);
					placeEntry(colItem);
				}
			}
		}
	}

	_columnPaletteContentWidth = maxW + spacing() * 2;
	_columnPalette->setContentHeight(y);
#ifdef PROFILE_JASP
	Log::log() << "ScriptConstructor buildColumnPalette created " << content->childItems().size() << " items" << std::endl;
#endif
	if(_chromeBuilt) layoutAll();
}

void ScriptConstructorView::relayoutPaletteEntries()
{
	// The hover-grow affordance changed one entry's height: re-stack the flat list below it.
	// Pure geometry over the EXISTING children (creation order = visual order), so nothing is
	// destroyed under the cursor - the reason this is not a schedulePaletteRebuild.
	if(!_columnPalette) return;

	QQuickItem * content = _columnPalette->content();
	if(!content) return;

	const qreal sp = spacing();
	qreal y = sp;

	for(QQuickItem * child : content->childItems())
	{
		child->setY(y);
		y += child->height() + sp;
	}

	_columnPalette->setContentHeight(y);
}

// =====================================================================================
// Drag & drop orchestration
// =====================================================================================

void ScriptConstructorView::spawnFromPrototype(ScriptNode * proto, const QPointF & scenePos)
{
	if(!proto) return;

	startDragNew(proto->cloneEmpty(), scenePos);
}

void ScriptConstructorView::startDragExisting(ScriptNodeItem * item, const QPointF & scenePos)
{
	if(!item) return;

	QToolTip::hideText();

	_draggedItem	= item;
	_dragIsNew		= false;

	// While it follows the cursor the item is no formula row: layoutScriptArea() would snap it back
	// into place and bestDropSpotFor() would take it for the formula under the cursor. endDrag() and
	// cancelDrag() rebuild the rows.
	_rootItems.removeAll(item);

	_dragOffset = item->mapFromScene(scenePos);

	item->setParentItem(this);
	item->setZ(100);
	item->setPosition(mapFromScene(scenePos) - _dragOffset);
	item->setCursor(Qt::ClosedHandCursor);	//the clench while dragging; the item dies at endDrag/cancelDrag

	// Deliberately NOT marking the constructor dirty here: dropping the node back into its
	// own spot (a plain click) is a no-op and must not enable the Apply button.
}

void ScriptConstructorView::startDragNew(ScriptNode * newNode, const QPointF & scenePos)
{
	if(!newNode) return;

	QToolTip::hideText();

	ScriptNodeItem * item = makeNodeItem(newNode, this);
	item->setZ(100);
	item->setPosition(mapFromScene(scenePos));
	item->setCursor(Qt::ClosedHandCursor);	//the clench while dragging; the item dies at endDrag/cancelDrag

	_draggedItem	= item;
	_dragIsNew		= true;
	_dragOffset		= QPointF(0, 0);
}

void ScriptConstructorView::cancelDrag()
{
	if(!_draggedItem)
		return;

	QToolTip::hideText();
	clearHover();

	// A freshly spawned node is not owned by the model until it is dropped, so it would
	// leak here; an existing node stays owned by (and alive inside) the model.
	const bool draggedExisting = !_dragIsNew;
	if(_dragIsNew && _draggedItem->node())
		_draggedItem->node()->deleteLater();

	_draggedItem->deleteLater();
	_draggedItem = nullptr;
	_dragIsNew = false;

	// The item of an existing node is gone, and it was no formula row (nor in its parent's drop
	// spot) anymore: rebuild the rows from the model.
	if(draggedExisting)
		rebuildFormulaItems();
}

void ScriptConstructorView::collectDropSpots(QList<ScriptDropSpot*> & out) const
{
	for(const auto & pair : _nodeItems)
		if(pair.second)
			out.append(pair.second->dropSpots());

	// The root spots are not owned by any node item.
	out.append(_rootDropSpots);
}

// True when 'ancestor' is a strict parent-item ancestor of 'item'.
static bool itemHasAncestor(QQuickItem * item, QQuickItem * ancestor)
{
	for(QQuickItem * p = item ? item->parentItem() : nullptr; p; p = p->parentItem())
		if(p == ancestor)
			return true;
	return false;
}

ScriptDropSpot * ScriptConstructorView::dropSpotAt(const QPointF & scenePos, ScriptNodeItem * dragged) const
{
	QList<ScriptDropSpot*> spots;
	collectDropSpots(spots);

	ScriptDropSpot * bestSpot = nullptr;
	int bestDepth = -1;

	for(ScriptDropSpot * spot : spots)
	{
		if(!spot) continue;

		// Skip spots that are already filled, unless filled by the item being dragged
		// (dropping back into its own spot is a no-op move).
		if(spot->filledItem() && spot->filledItem() != dragged)
			continue;

		// Skip spots that live inside the dragged item's subtree.
		if(dragged && itemHasAncestor(spot, dragged)) continue;

		QPointF local = spot->mapFromScene(scenePos);
		if(!spot->contains(local)) continue;

		// Prefer the deepest spot under the cursor.
		int depth = 0;
		for(QQuickItem * p = spot->parentItem(); p; p = p->parentItem())
			depth++;

		if(depth > bestDepth)
		{
			bestDepth = depth;
			bestSpot = spot;
		}
	}

	return bestSpot;
}

ScriptDropSpot * ScriptConstructorView::bestDropSpotFor(ScriptNode * node, const QPointF & scenePos, ScriptNodeItem * dragged) const
{
	if(!node) return nullptr;

	// 1) A precise hit on a spot that accepts the node always wins (dropSpotAt already skips
	// filled spots and anything inside the dragged subtree).
	if(ScriptDropSpot * hit = dropSpotAt(scenePos, dragged))
		if(hit->target().accepts(node, _model.mode()))
			return hit;

	// Candidate spots: empty (or holding the dragged item itself), accepting the node's keys,
	// and not inside the dragged subtree. Root spots are deliberately NOT candidates: they
	// only ever resolve through a PRECISE hit (step 1), so the fallbacks below keep the
	// absorb-into-formula behavior - a drop next to a root spot still fills/gobbles a
	// formula instead of silently becoming its own row.
	QList<ScriptDropSpot*> spots;
	collectDropSpots(spots);

	QList<QPair<QPointF, ScriptDropSpot*>> candidates; // scene top-left of the spot
	for(ScriptDropSpot * spot : spots)
	{
		if(!spot || spot->target().isRoot())
			continue;

		if(spot->filledItem() && spot->filledItem() != dragged)
			continue;

		if(dragged && itemHasAncestor(spot, dragged))
			continue;

		if(!spot->target().accepts(node, _model.mode()))
			continue;

		candidates.append({ spot->mapToScene(QPointF(0, 0)), spot });
	}

	if(candidates.isEmpty())
		return nullptr;

	// Sort topmost, then leftmost ("fill the constructor left-to-right, top-to-bottom").
	std::sort(candidates.begin(), candidates.end(), [](const auto & a, const auto & b)
	{
		if(!qFuzzyCompare(a.first.y(), b.first.y()))
			return a.first.y() < b.first.y();
		return a.first.x() < b.first.x();
	});

	// 2) Dropped on a formula: use its leftmost accepting empty spot.
	ScriptNodeItem * formulaUnderCursor = nullptr;
	for(ScriptNodeItem * root : _rootItems)
	{
		if(!root) continue;
		QPointF topLeft = root->mapToScene(QPointF(0, 0));
		if(QRectF(topLeft, QSizeF(root->width(), root->height())).contains(scenePos))
		{
			formulaUnderCursor = root;
			break;
		}
	}

	if(formulaUnderCursor)
	{
		for(const auto & candidate : candidates)
			if(itemHasAncestor(candidate.second, formulaUnderCursor))
				return candidate.second;
		return nullptr;
	}

	// 3) Dropped on empty space: the topmost, then leftmost accepting empty spot anywhere.
	return candidates.first().second;
}

void ScriptConstructorView::clearHover()
{
	if(_hoveredSpot)
	{
		_hoveredSpot->setHoverState(false);
		_hoveredSpot = nullptr;
	}
}

void ScriptConstructorView::dragMove(const QPointF & scenePos)
{
	// A reset/cancel may have freed the node under an active drag: bail out safely.
	if(!_draggedItem || !_draggedItem->node())
		return;

	_draggedItem->setPosition(mapFromScene(scenePos) - _dragOffset);

	// Preview the resolved "best spot" (precise hit, else the spot the drop would take), so
	// the green highlight shows the actual destination while dragging.
	ScriptDropSpot * spot = bestDropSpotFor(_draggedItem->node(), scenePos, _draggedItem);

	if(spot != _hoveredSpot)
	{
		clearHover();
		_hoveredSpot = spot;
	}

	// bestDropSpotFor only returns spots that accept the dragged node, so hover is always green.
	if(_hoveredSpot)
		_hoveredSpot->setHoverState(true);
}

void ScriptConstructorView::endDrag(const QPointF & scenePos)
{
	if(!_draggedItem)
		return;

	ScriptNodeItem * item = _draggedItem.data();
	const bool dragIsNew = _dragIsNew;

	// Detach the drag state *before* the model operations: they emit changed(), which must
	// not be interpreted as an in-flight-drag invalidation (cancelDrag would kill the item).
	_draggedItem = nullptr;
	_dragIsNew = false;
	clearHover();

	ScriptNode * node = item ? item->node() : nullptr;

	if(!item || !node)
	{
		// The node was freed by a reset while the drag was in flight; drop it on the floor.
		if(item)
			item->deleteLater();
		return;
	}

	const std::string beforeDragJson = _model.toString();

	// Trash zone: bottom-right of the script area.
	bool overTrash = _trash && _trash->contains(_trash->mapFromScene(scenePos));

	if(overTrash)
	{
		if(dragIsNew)
			ScriptNode::deleteTree(node);
		else
			_model.removeNode(node);
	}
	else
	{
		ScriptDropSpot * spot = bestDropSpotFor(node, scenePos, item);
		DropTarget target = spot ? spot->target() : DropTarget::none();

		if(dragIsNew)
			_model.insertNode(node, target);
		else
			_model.moveNode(node, target);
	}

	// The dragged item was reparented to the view root (or created there), so it
	// is not cleaned up by clearFormulaItems(); remove it explicitly.
	item->deleteLater();

	if(beforeDragJson != _model.toString())
	{
		rebuildFormulaItems();
		nodeEdited();
	}
	else
	{
		// No-op (e.g. a plain click dropped the node back into its own spot): restore the
		// item hierarchy without flagging the constructor dirty.
		rebuildFormulaItems();
	}
}
