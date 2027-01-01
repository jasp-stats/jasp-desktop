#include <QCoreApplication>
#include <QElapsedTimer>
#include <cassert>
#include <QPointer>
#include <QSet>
#include <QThread>
#include <functional>
#include "workspace.h"
#include "columnencoder.h"
#include "qutils.h"
#include "stringutils.h"
#include "log.h"
#include "undostack.h"
#include "jsonutilities.h"
#include "datasetrecipes.h"
#include "recipeparamsmodel.h"

Workspace * Workspace::_singleton = nullptr;

// --- user-facing message translation hook (see workspace.h) -------------------

std::function<std::string(const char *)> & workspaceUserStringTranslator()
{
	static std::function<std::string(const char *)> translator;
	return translator;
}

void Workspace::setUserStringTranslator(std::function<std::string(const char *)> translator)
{
	workspaceUserStringTranslator() = std::move(translator);
}

std::string Workspace::userFacingString(const char * english)
{
	const auto & translator = workspaceUserStringTranslator();
	return translator ? translator(english) : english;
}

const std::string & Workspace::computedDataSetLoopMessage()
{
	//Function-local static: minted on FIRST use, after the Desktop has installed
	//the translator hook - a file-static would initialize before that (static-init
	//order) and bake in the untranslated English.
	static const std::string message = userFacingString(QT_TRANSLATE_NOOP("WorkspaceMessages",
			"A loop was found between your computed datasets and the datasets they use in their definitions. Change one of the definitions to break the circle."));
	return message;
}

const std::string & Workspace::filterLoopMessage()
{
	static const std::string message = userFacingString(QT_TRANSLATE_NOOP("WorkspaceMessages",
			"A loop was found between your filters and the filters they use in their definitions. Change one of the definitions to break the circle."));
	return message;
}


Workspace::Workspace(QObject *parent)
	: DataSetBaseNode{dataSetBaseNodeType::workspace, parent},
	  _varInfo(new VariableInfo(nullptr, this))
{
	assert(!_singleton);
	_singleton = this;

	//The recipe params models: editor state of the three recipe panes (proper QObjects, so
	//the pane bindings are reactive by construction instead of relying on var-object writes).
	_longToWideParams	= new LongToWideParams(this);
	_wideToLongParams	= new WideToLongParams(this);
	_mergeParams		= new MergeParams(this);

	//The input-filter list (for the shown computed dataset) depends on the set of datasets, their
	//filters, and which dataset is shown; forward all of those so QML's `values` binding stays reactive.
	connect(this, &Workspace::dataSetCreated,			this, &Workspace::inputFilterDropDownListChanged);
	connect(this, &Workspace::dataSetRemoved,			this, &Workspace::inputFilterDropDownListChanged);
	connect(this, &Workspace::shownDataSetChanged,		this, &Workspace::inputFilterDropDownListChanged);
	connect(this, &Workspace::filtersCountChanged,		this, &Workspace::inputFilterDropDownListChanged);

	//Same reactivity for the dataset/filter selection list, plus dataset renames because they change its labels.
	connect(this, &Workspace::dataSetCreated,			this, &Workspace::dataSetFilterDropDownListChanged);
	connect(this, &Workspace::dataSetRemoved,			this, &Workspace::dataSetFilterDropDownListChanged);
	connect(this, &Workspace::dataSetTitleChanged,		this, &Workspace::dataSetFilterDropDownListChanged);
	connect(this, &Workspace::filtersCountChanged,		this, &Workspace::dataSetFilterDropDownListChanged);
}

Workspace::~Workspace()
{
	assert(_singleton == this);
	
	for(auto & idData : _dataSets)
		unregisterNode(idData.second);
	
	_dataSets.clear();
	
	_singleton = nullptr;
}


DatabaseInterface &Workspace::db()	
{ 
	return *DatabaseInterface::singleton(); 
}

const DatabaseInterface &Workspace::db() const
{ 
	return *DatabaseInterface::singleton(); 
}

QVariant Workspace::data(const QModelIndex &index, int role) const
{
	if(!index.isValid())
		return QVariant();
	
	if(index.row() >= rowCount() || index.column() >= columnCount())
		return QVariant(); // if there is no data then it doesn't matter what role we play
	
	DataSets sets = dataSets();
	DataSet * cur = sets[index.row()];

	switch(role)
	{
	case Qt::DisplayRole:									
	case int(dataPkgRoles::label):							 
	case int(dataPkgRoles::value):							return cur->descriptionQ();
	case int(dataPkgRoles::name):							return cur->name();//tq(cur->db().dataSetName(cur->id()));
	case int(dataPkgRoles::title):							return cur->title();
	case int(dataPkgRoles::description):					return cur->descriptionQ();
	case int(dataPkgRoles::id):								return cur->id();
	case int(dataPkgRoles::computedColumnType):				return int(cur->dataSetType());
	case int(dataPkgRoles::columnIsComputed):				return cur->isComputed();
	}
	
	return QVariant();
}

void Workspace::setDataMode(bool mode)			
{
	if(_dataMode == mode)
		return;
	
	_dataMode = mode; 
	emit dataModeChanged(_dataMode);
	refresh();
}

void Workspace::setShowRSyntax(bool showRSyntax)					
{ 
	_showRSyntax		= showRSyntax;			
	dbUpdate();
	
	emit showRSyntaxChanged(_showRSyntax);
}

void Workspace::dbLoad(std::function<void(float)> progressCallback, Version doUpgradeFrom)
{
	intset	dataSets = db().dataSetIds();
	
	int		numLoaded = 0;
	
	for(int id : dataSets)
	{
		auto progressCallbackPerData = [&](float p)
		{
			float	d = dataSets.size(),
					i = 1.0 / d;
			
			progressCallback((numLoaded * i) + (p * i));	
		};
		
		
		_dataSets[id] = new DataSet(this, 0);
		_dataSets[id]->dbLoad(id, progressCallbackPerData, doUpgradeFrom);
		numLoaded++;
		emit dataSetCreated(id);
		
		if(!_shownDataSet)
			setShownDataSet(_dataSets[id]);
	}
	
	//Storage v2: a database that predates the self-describing cells was just read in
	//legacy mode - markers ignored, so a legacy string "#123#" stayed the string it always was.
	//One write-back pass re-encodes every loaded column through the storage-v2 writer (strings
	//quoted, date/datetime values marked, load-time promotions included), after which the database
	//is stamped and this happens exactly once per legacy file.
	if(db().cellsAreLegacy())
	{
		for(const auto & idData : _dataSets)
			for(Column * column : idData.second->columns())
				column->dbUpdateValues();
		
		db().storageCellsUpgraded();
	}
	
	bool prev = _showRSyntax;
	db().workspaceLoad(_showRSyntax);
	
	if(prev != _showRSyntax)
		emit showRSyntaxChanged(_showRSyntax);
}

void Workspace::dbUpdate()
{
	db().workspaceUpdate(_showRSyntax);
}

void Workspace::dbDelete()
{
	for(auto & idData : _dataSets)
		idData.second->dbDelete();
	
	db().truncateAllTables();
}

//Should be merged with dbLoad() probably?
bool Workspace::checkForUpdates(std::function<void(float)> progressCallback)
{
	intset	dataSets = db().dataSetIds(),
			missing;

	bool aChange = false;
	
	int numChecked = 0;
	float d = std::max(1, (int)dataSets.size());

	for(int id : dataSets)
		if(_dataSets.count(id))
		{
			if(_dataSets.at(id)->checkForUpdates([&](float p){ progressCallback((numChecked + p) / d); }))
				aChange = true;
			numChecked++;
		}
		else
		{
			_dataSets[id] = new DataSet(this, id);
			aChange = true;
			emit dataSetCreated(id);
			
			if(!_shownDataSet)
				setShownDataSet(_dataSets[id]); //Full setter so encoder/undoStack/varInfo stay consistent
			numChecked++;
			progressCallback(numChecked / d);
		}
	
	for(auto & idDataSet : _dataSets)
		if(!dataSets.count(idDataSet.first))
			missing.insert(idDataSet.first);
	
	for(int id : missing)
	{
		//Before the dataset leaves the workspace: its filters' consumers (chained filters,
		//computed columns, computed datasets) are gated on them, and only while the filters
		//are still resolvable can the reference scan see who they are. onFilterRemoved
		//dispatches whatever the gate held back - the dangling reference then fails loudly
		//at run time instead of stalling the consumer invalidated forever. The doomed
		//dataset's own consumers are skipped (doomedDataSetId): they are being deleted too.
		for(Filter * f : _dataSets[id]->filters())
			onFilterRemoved(f, false, id);

		if(_shownDataSet == _dataSets[id])
			_shownDataSet = nullptr;
		delete _dataSets[id];
		_dataSets.erase(id);
		emit dataSetRemoved(id);
		aChange = true;
	}
	
	//Never leave even a dangling pointer to a deleted (previously shown) dataset.
	if(!_shownDataSet)
	{
		if(_dataSets.empty())
			_varInfo->setProvider(nullptr);
		else
			setShownDataSet(_dataSets.begin()->second);
	}
	
	bool prev = _showRSyntax;
	db().workspaceLoad(_showRSyntax);
	
	if(prev != _showRSyntax)
		emit showRSyntaxChanged(_showRSyntax);
	
	return aChange;
}


DataSet *Workspace::shownDataSet() const
{
	return _shownDataSet;
}

void Workspace::setShownDataSet(DataSet *dataSet)
{
	if(_shownDataSet == dataSet)
		return;
	
	assert(dataSet->workspace() == this);
	
	if(_shownDataSet)
	{
		disconnect(_shownDataSet, &DataSet::shownColumnChanged, this, &Workspace::shownColumnChanged);
		disconnect(_shownDataSet, &DataSet::shownFilterChanged, this, &Workspace::shownFilterChanged);

		//Unhook the shown-dataset relays (see the signals block in workspace.h); a dataset that is
		//deleted outright disconnects these itself, but switching to another one has to clean up here.
		disconnect(_shownDataSet,					&DataSet::dataFileSynchChanged,	this,	&Workspace::dataFileSynchChanged);
		disconnect(_shownDataSet,					&DataSet::dataFileChanged,		this,	&Workspace::dataFileChanged);
		disconnect(_shownDataSet,					&DataSet::manualEditsChanged,	this,	&Workspace::manualEditsChanged);
	}
	
	_shownDataSet = dataSet;
	
	UndoStack::setCurrent(_shownDataSet->undoStack());

	//Column-name encoding/decoding (and computed-column dependency resolution) on the desktop must
	//reflect the shown dataset. Consumers obtain a filter's namespace view via the provider
	//(provider->columnEncoder()); we only (re)mint the shown dataset's canonical here - the blocks of
	//all its live filter views follow automatically - and never touch the
	//process-global current encoder (that global is only meaningful inside the engine's request context).
	_shownDataSet->encoder().setCurrentNames(_shownDataSet->getColumnTypesMap());
	
	connect(_shownDataSet, &DataSet::shownColumnChanged, this, &Workspace::shownColumnChanged, Qt::UniqueConnection);
	connect(_shownDataSet, &DataSet::shownFilterChanged, this, &Workspace::shownFilterChanged, Qt::UniqueConnection);

	//And hook them up again for the new one, so DataSet & friends on the desktop side only have to
	//connect to the Workspace once (see DataSetPackage::connectWorkspace).
	connect(_shownDataSet,					&DataSet::dataFileSynchChanged,	this,	&Workspace::dataFileSynchChanged,	Qt::UniqueConnection);
	connect(_shownDataSet,					&DataSet::dataFileChanged,		this,	&Workspace::dataFileChanged,		Qt::UniqueConnection);
	connect(_shownDataSet,					&DataSet::manualEditsChanged,	this,	&Workspace::manualEditsChanged,		Qt::UniqueConnection);
	
	_varInfo->setProvider(_shownDataSet->shownFilter());
			
	emit shownDataSetChanged(_shownDataSet);
	
	refresh();
}

void Workspace::setShownDataSet(int dataSetId)
{
	if(_dataSets.count(dataSetId))
		setShownDataSet(_dataSets.at(dataSetId));
	else
		Log::log() << "setShownDataSet(" << dataSetId << ") can't find the dataSet!" << std::endl;
}

void Workspace::deleteShownDataSet()
{
	if(_shownDataSet)
		deleteDataSet(_shownDataSet->id());
}

void Workspace::deleteDataSet(int dataSetId)
{
	DataSet * dataSet = dataSetById(dataSetId);
	if(!dataSet)
		return;

	const bool wasShown = dataSet == _shownDataSet;

	//Before the dataset leaves the workspace: unstick the consumers of its filters (see the
	//same handling in checkForUpdates' pruning), while the reference scan can still see them.
	//The input-clearing loop below runs right after, so the datasets it touches are skipped
	//here, as are the doomed dataset's own consumers.
	for(Filter * f : dataSet->filters())
		onFilterRemoved(f, true, dataSetId);

	//Computed datasets that used a filter of the deleted dataset as their input would otherwise keep a
	//dangling defaultInputFilterId and attempt to run against a dataset that no longer exists. Clear the
	//input and surface an error so the user knows why the computed dataset can no longer be produced
	//instead of silently recomputing against the dataset's own (empty) data.
	for (const auto & idDataSet : _dataSets)
	{
		DataSet * ds = idDataSet.second;
		if (ds != dataSet && ds->isComputed() && ds->defaultInputDataSet() && ds->defaultInputDataSet()->id() == dataSetId)
		{
			ds->setDefaultInputFilterId(-1);
			ds->setError("The filter used as input for this computed dataset belonged to a dataset that was removed.");
		}
	}

	_dataSets.erase(dataSetId);
	emit dataSetRemoved(dataSetId);

	dataSet->dbDelete();
	if(wasShown)
	{
		UndoStack::setCurrent(nullptr);
		delete dataSet;
		_shownDataSet = nullptr;

		if(!_dataSets.empty())
			setShownDataSet(_dataSets.begin()->second);
		else
		{
			_varInfo->setProvider(nullptr); //No dataset left: don't leave the provider pointing at a destroyed filter
			refresh();
		}
	}
	else
	{
		delete dataSet;
		refresh(); //the workspace model lost a row, even though the shown dataset did not change
	}
}

void Workspace::showFilter(int id)
{
	Filter * f = filterById(id);
	
	if(f)
	{
		setShownDataSet(f->data());
		f->data()->showFilter(f);
		_varInfo->setProvider(f);
		refresh();
	}
}

void Workspace::onShownFilterChanged(DataSet *dataSet)
{
	setShownDataSet(dataSet);
	emit shownFilterChanged();
}

void Workspace::refreshAllCompCols(Filter *f)
{
	assert(f);

	//Targeted: only the computed columns that read this filter's slice (its mask, or a column
	//delivered through it) - the reference scan says who they are. They are invalidated here
	//and dispatch when they are not gated on a still-pending filter; otherwise their filter's
	//reply re-dispatches them (propagateFilterValidation), so they never compute against a
	//stale mask. This replaces the old blunt invalidate-all-computed-columns-of-the-dataset.
	for(Column * col : computedColumnsReferencingFilter(f->id()))
	{
		col->invalidate();

		if(col->iShouldBeSentAgain())
			col->tryAndRunComputedColumn();
	}
}

void Workspace::setShownDataSet(QString name)
{
	for(auto & idData : _dataSets)
		if(idData.second->name() == name)
		{
			setShownDataSet(idData.second);
			return;
		}
}

DataSets Workspace::dataSets() const
{
	DataSets out;
	
	for(auto & idData : _dataSets)
		out.push_back(idData.second);
	
	return out;
}

DataSet *Workspace::dataSetById(int id) const
{
	if(_dataSets.count(id))
		return _dataSets.at(id);
	
	return nullptr;
}

DataSet *Workspace::dataSetByName(const std::string & name) const
{
	for(auto & idData : _dataSets)
		if(idData.second->name().toStdString() == name)
			return idData.second;

	return nullptr;
}

DataSet *Workspace::dataSetByTitle(const QString & title) const
{
	//Exact match on the user facing title (DataSet::setTitle keeps those unique); used by the
	//syntax-mode dataset selection, where the user refers to datasets by name.
	for(auto & idData : _dataSets)
		if(idData.second->title() == title)
			return idData.second;

	return nullptr;
}

QString Workspace::makeDataSetTitleUnique(const QString & title, DataSet * exclude) const
{
	QSet<QString> takenTitles;
	for(const auto & idData : _dataSets)
		if(idData.second != exclude)
			takenTitles.insert(idData.second->title());

	if(!takenTitles.contains(title))
		return title;

	int suffix = 2;
	QString candidate;
	do
		candidate = title + " (" + QString::number(suffix++) + ")";
	while(takenTitles.contains(candidate));

	return candidate;
}

Filter *Workspace::filterById(int id)
{
	for(auto & idDataSet : _dataSets)
		if(idDataSet.second->filter(id))
			return idDataSet.second->filter(id);

	//A reopened .jasp materialises only default filters: a named filter nobody has selected yet
	//lives on purely as a db row. Attach to that row instead of resolving to nothing - saved
	//provenance and the slice queue point at these ids, and the row's id is the invariant.
	const int         dataSetId = db().filterGetDataSetId(id);
	DataSet         * dataSet   = dataSetById(dataSetId);
	const std::string name      = dataSet ? db().filterGetName(id) : std::string();

	if(dataSet && !name.empty() && db().filterGetId(dataSetId, name) == id)
	{
		Filter * f = dataSet->loadStoredFilter(name);	//dbLoad by name keeps the row id
		if(f && f->id() == id)
			return f;
	}

	return nullptr;
}

Filter *Workspace::filterByIdLive(int id) const
{
	//The DISPLAY-side twin of filterById, deliberately WITHOUT the db materialisation: it only
	//answers with filters that are live objects right now. The constructor's palette, context
	//resolution and tooltips run on every rebuild/hover - letting them attach a stored filter
	//of another dataset (loadStoredFilter -> dbLoad) would make a browsing surface mutate real
	//datasets. Materialisation stays the business of the run-time paths (the engine's request
	//handling and referencedFilterIdsInCode), which keep using filterById.
	for(auto & idDataSet : _dataSets)
		if(idDataSet.second->filter(id))
			return idDataSet.second->filter(id);

	return nullptr;
}

Column *Workspace::shownColumn() const
{
	return shownDataSet() ? shownDataSet()->shownColumn() : nullptr;
}

Filter *Workspace::shownFilter() const
{
	return shownDataSet() ? shownDataSet()->shownFilter()	: nullptr;
}

void Workspace::setShownColumn(Column *newShownColumn)
{
	newShownColumn->data()->setShownColumn(newShownColumn); // Will also set shownDataSet en passant
}

void Workspace::setShownFilter(Filter *newShownFilter)
{
	newShownFilter->data()->showFilter(newShownFilter);
	setShownDataSet(newShownFilter->data());
}


DataSet * Workspace::createDataSet()
{
	bool shownDataSetExistsAndIsEmpty = 
			_shownDataSet && 
			(_shownDataSet->columnCount() == 0 // Simple case
			|| (_shownDataSet->columnCount() == 1 && _shownDataSet->rowCount() == 1 && _shownDataSet->data(_shownDataSet->index(0, 0)) == QVariant())); //Single empty cell
	
	if(shownDataSetExistsAndIsEmpty)
		return _shownDataSet;

	DataSet * newSet = new DataSet(this);

	if(!_shownDataSet)
		setShownDataSet(newSet);

	_dataSets[newSet->id()] = newSet;

	emit dataSetCreated(newSet->id());
	emit filtersCountChanged(); //Triggers dataSetTabListChanged in filtermodel

	return newSet;
}

Column *Workspace::createComputedColumn(const std::string &name, int dataSetId, int analysisId, columnType type, computedColumnType desiredType)
{
	if(_dataSets.count(dataSetId))
		return _dataSets.at(dataSetId)->createComputedColumn(name, type, desiredType, analysisId);
	
	return nullptr;
}

DataSet *Workspace::createComputedDataSet(const std::string &name, int defaultInputFilterId, computedDataSetType desiredType)
{
	DataSet * newSet = createDataSet();

	if(!newSet)
		return nullptr;

	newSet->setTitle(tq(name));
	newSet->setDataSetType(desiredType);
	newSet->setDefaultInputFilterId(defaultInputFilterId);
	newSet->invalidate();

	setShownDataSet(newSet);

	return newSet;
}

QStringList Workspace::dataSetColumnNamesByFilter(int filterId)
{
	Filter * filter = filterById(filterId);
	DataSet * dataSet = filter ? filter->data() : nullptr;
	if(!dataSet)
		return {};

	QStringList out;
	for(Column * column : dataSet->columns())
		out << tq(column->name());
	return out;
}

QVariantList Workspace::dataSetColumnInfoByFilter(int filterId)
{
	//The recipe panes' column lists: each column with its real stored type, so the lists can
	//show the type icon and compute a transform-on-demand override's "differs" state.
	Filter * filter = filterById(filterId);
	DataSet * dataSet = filter ? filter->data() : nullptr;
	if(!dataSet)
		return {};

	QVariantList out;
	for(Column * column : dataSet->columns())
		out.append(QVariantMap{ { "name", tq(column->name()) }, { "type", int(column->type()) } });
	return out;
}

QVariantMap Workspace::filterInfo(int filterId)
{
	QVariantMap out;

	Filter * filter = filterById(filterId);
	DataSet * dataSet = filter ? filter->data() : nullptr;
	if(!filter || !dataSet)
		return out;

	out["dataSetId"]	= dataSet->id();
	out["dataSetTitle"]	= dataSet->title();
	out["filterName"]	= tq(filter->name());
	return out;
}

QStringList Workspace::columnLabelsByFilter(int filterId, const QString & columnName)
{
	Filter * filter = filterById(filterId);
	DataSet * dataSet = filter ? filter->data() : nullptr;
	if(!dataSet)
		return {};

	Column * column = dataSet->column(fq(columnName));
	if(!column)
		return {};

	QStringList out;
	for(const Label * label : column->labels())
		out << tq(label->labelDisplay());
	return out;
}

QVariantList Workspace::dataSetTypeOptions() const
{
	//The dataset-type dropdown: one entry per computedDataSetType, in enum order. The labels
	//are user-facing; the value is the enum (as int) the window switches its panes on.
	static const QMap<computedDataSetType, QString> labels = {
		{ computedDataSetType::notComputed,			QCoreApplication::translate("Workspace", "Data") },
		{ computedDataSetType::rCode,				QCoreApplication::translate("Workspace", "R code") },
		{ computedDataSetType::constructorCode,		QCoreApplication::translate("Workspace", "Constructor") },
		{ computedDataSetType::longToWide,			QCoreApplication::translate("Workspace", "Long to wide") },
		{ computedDataSetType::wideToLong,			QCoreApplication::translate("Workspace", "Wide to long") },
		{ computedDataSetType::merge,				QCoreApplication::translate("Workspace", "Merge datasets") }
	};

	QVariantList out;
	for(const computedDataSetType type : computedDataSetTypeToVector())
		out.append(QVariantMap{ { "label", labels.value(type) }, { "value", int(type) } });
	return out;
}

QVariantMap Workspace::generateRecipeRCode(const QString & recipeJson) const
{
	QVariantMap out;

	Json::Value root;
	if(!Json::Reader().parse(fq(recipeJson), root))
	{
		out["error"] = "The recipe parameters are not valid JSON.";
		return out;
	}

	const std::string recipe = root.get("recipe", "").asString();
	const Json::Value & params = root.get("params", Json::nullValue);

	try
	{
		std::string code;
		if(recipe == "longToWide")			code = DataSetRecipes::longToWideRCode(params);
		else if(recipe == "wideToLong")		code = DataSetRecipes::wideToLongRCode(params);
		else if(recipe == "merge")			code = DataSetRecipes::mergeRCode(params);
		else
		{
			out["error"] = tq("Unknown recipe '" + recipe + "'.");
			return out;
		}

		out["code"] = tq(code);
	}
	catch(const std::exception & e)
	{
		out["error"] = e.what();
	}

	return out;
}

Json::Value Workspace::_recipeParamsToJson() const
{
	Json::Value params(Json::objectValue);

	params["longToWide"]	= _longToWideParams->toJson();
	params["wideToLong"]	= _wideToLongParams->toJson();
	params["merge"]			= _mergeParams->toJson();

	return params;
}

void Workspace::_storeRecipeParams()
{
	if(!_recipeDataSet)
		return;

	const QString	request		= recipeRequestJson(int(_recipeDataSet->dataSetType()));
	const bool		unapplied	= request != _recipeDataSet->constructorJsonQ() && _recipeParamsToJson() != _recipeParamsSynced;

	_recipeDataSet->setUnappliedRecipe(unapplied ? fq(request) : "");
}

DataSet * Workspace::_dataSetOfBareNames(const DataSet * computed, const std::string & constructorJson) const
{
	//For a merge it is its first input. A recipe that was not applied yet can have another one than what is shown now.
	Json::Value json;
	if(Json::Reader().parse(constructorJson, json) && json.isObject() && json["recipe"] == "merge" && json["params"]["inputs"].isArray() && !json["params"]["inputs"].empty())
		if(Filter * filter = filterByIdLive(json["params"]["inputs"][0].get("filterId", -1).asInt()))
			return filter->data();

	return computed->defaultInputDataSet();
}

void Workspace::_patchComputedDataSets(const std::function<std::string(DataSet *, const std::string &)> & patch)
{
	_storeRecipeParams();

	bool reload = false;

	for(const auto & idData : _dataSets)
	{
		DataSet				* ds			= idData.second;
		const std::string	  constructor	= ds->isComputed() ? patch(ds, ds->constructorJson()) : ds->constructorJson(),
							  unapplied		= ds->unappliedRecipe().empty() ? "" : patch(ds, ds->unappliedRecipe());

		if(constructor == ds->constructorJson() && unapplied == ds->unappliedRecipe())
			continue;

		ds->setConstructorJson(constructor);
		ds->setUnappliedRecipe(unapplied);

		reload = reload || ds == _recipeDataSet;
	}

	if(reload && _recipeDataSet == shownDataSet())
		_showRecipeParams(true);
}

void Workspace::syncRecipeParams(bool keepUnapplied)
{
	if(keepUnapplied)
		_storeRecipeParams();

	_showRecipeParams(keepUnapplied);
}

void Workspace::_showRecipeParams(bool keepUnapplied)
{
	if(_recipeDataSet)
		disconnect(_recipeDataSet, &DataSet::constructorJsonChanged, this, &Workspace::_recipeApplied);

	_recipeDataSet = shownDataSet();

	if(_recipeDataSet)
		connect(_recipeDataSet, &DataSet::constructorJsonChanged, this, &Workspace::_recipeApplied);

	_loadRecipeParams(shownDataSet() ? shownDataSet()->constructorJson() : "");

	_recipeParamsSynced = _recipeParamsToJson();

	if(keepUnapplied && shownDataSet() && !shownDataSet()->unappliedRecipe().empty())
		_loadRecipeParams(shownDataSet()->unappliedRecipe());
}

void Workspace::_recipeApplied()
{
	if(recipeRequestJson(int(_recipeDataSet->dataSetType())) == _recipeDataSet->constructorJsonQ())
		_recipeParamsSynced = _recipeParamsToJson();
}

void Workspace::_loadRecipeParams(const std::string & recipeJson)
{
	//Re-read the shown dataset's constructorJson into the recipe param models: the editor state
	//is the stored shape, so an apply round-trips exactly. A constructorJson of another type
	//(the easy constructor's node json, or garbage) resets all three to their defaults.
	LongToWideParams *		longToWide	= _longToWideParams;
	WideToLongParams *		wideToLong	= _wideToLongParams;
	MergeParams *			merge		= _mergeParams;

	longToWide->fromJson(Json::Value(Json::objectValue));	//defaults first
	wideToLong->fromJson(Json::Value(Json::objectValue));
	merge->fromJson(Json::Value(Json::objectValue));

	if(!shownDataSet())
		return;

	Json::Value root;
	if(Json::Reader().parse(recipeJson, root) && root.isObject())
	{
		const std::string recipe = root.get("recipe", "").asString();
		const Json::Value & params = root.get("params", Json::nullValue);

		if(recipe == "longToWide")			longToWide->fromJson(params);
		else if(recipe == "wideToLong")		wideToLong->fromJson(params);
		else if(recipe == "merge")			merge->fromJson(params);
	}

	//a merge pane never starts empty (prefilled inputs, see MergeParams::ensureDefaultInputs)
	if(shownDataSet()->dataSetType() == computedDataSetType::merge)
		merge->ensureDefaultInputs();
}

QString Workspace::recipeRequestJson(int dataSetType) const
{
	const std::string recipe = dataSetType == int(computedDataSetType::longToWide)	? "longToWide"
							: dataSetType == int(computedDataSetType::wideToLong)	? "wideToLong"
							: dataSetType == int(computedDataSetType::merge)		? "merge"
							: "";

	if(recipe.empty())
		return "";

	Json::Value root(Json::objectValue);
	root["recipe"] = recipe;

	switch(computedDataSetType(dataSetType))
	{
	case computedDataSetType::longToWide:	root["params"] = _longToWideParams->toJson();	break;
	case computedDataSetType::wideToLong:	root["params"] = _wideToLongParams->toJson();	break;
	case computedDataSetType::merge:		root["params"] = _mergeParams->toJson();		break;
	default:								return "";
	}

	Json::StreamWriterBuilder builder;
	builder["indentation"] = "";
	return tq(Json::writeString(builder, root));
}

QStringList Workspace::dataSetNames() const
{
	QStringList names;

	for(const auto & idData : _dataSets)
		names.push_back(idData.second->name());

	return names;
}

QVariantList Workspace::inputFilterDropDownList() const
{
	//The filters available as *input* for the currently-shown computed dataset: every dataset's
	//filters except the shown dataset's own. A computed dataset must not read from its own output,
	//and setDefaultInputFilterId would refuse it as a loop anyway, so hide it here too.
	return _filterDropDownList(_shownDataSet ? _shownDataSet->id() : -1);
}

QVariantList Workspace::dataSetFilterDropDownList() const
{
	//Every filter of every dataset, for the multi-dataset aware selection: choosing a dataset means
	//choosing one of its filters, so these are the entries the user picks between.
	return _filterDropDownList(-1);
}

QVariantList Workspace::_filterDropDownList(int excludeDataSetId) const
{
	typedef QMap<QString, QVariant> localMap;

	QVariantList out;

	for(const auto & idData : _dataSets)
	{
		DataSet * dataSet = idData.second;

		if(dataSet->id() == excludeDataSetId)
			continue;

		//out.append(localMap{std::make_pair("value", tq("-")), std::make_pair("label", dataSet->title() + ":")});

		if(dataSet->defaultFilter())
			out.append(localMap{std::make_pair("value", tq(std::to_string(dataSet->defaultFilter()->id()))), std::make_pair("label", dataSet->title() + " - " + dataSet->defaultFilter()->title())});

		for(const Filter * f : dataSet->filters())
			if(f != dataSet->defaultFilter())
				out.append(localMap{std::make_pair("value", tq(std::to_string(f->id()))), std::make_pair("label", dataSet->title() + " - " + f->title())});
	}

	return out;
}

// --- the dataset-selection syntax surface, see workspace.h -------------
// Ids stay the internal wire format; these maps are how the human strings of syntax text get
// onto the wire and back. Exact lookup only, never parsing: dataset titles may themselves
// contain " - " (or ":"), so splitting would silently mis-resolve.

QMap<QString, int> Workspace::datasetSelectionSurfaceMap() const
{
	QMap<QString, int> map;

	//Every dropdown entry ("title - filterName" -> filter id), default filters included: their
	//label embeds the translatable "Default filter", which is precisely why scripts are pointed
	//at the bare titles below instead - but the label works too, in the language it was written.
	for(const QVariant & entry : dataSetFilterDropDownList())
	{
		const QVariantMap mapEntry	= entry.toMap();
		bool			  ok		= false;
		const int		  filterId	= mapEntry.value("value").toString().toInt(&ok);

		if(ok)
			map.insert(mapEntry.value("label").toString(), filterId);
	}

	//Bare dataset title -> that dataset's default filter id (language-independent spelling of
	//"the data as loaded"). Bare titles WIN label collisions - a dataset titled like another
	//pair's dropdown label is addressed by its title, because titles are the primary handle:
	for(const auto & idData : _dataSets)
	{
		const DataSet * dataSet = idData.second;

		if(!dataSet || !dataSet->defaultFilter())
			continue;

		if(map.contains(dataSet->title()) && map.value(dataSet->title()) != dataSet->defaultFilter()->id())
			Log::log() << "Workspace: dataset title '" << dataSet->title()
			           << "' collides with a dataset/filter dropdown label, the bare title wins (-> default filter "
			           << dataSet->defaultFilter()->id() << ")" << std::endl;

		map.insert(dataSet->title(), dataSet->defaultFilter()->id());
	}

	return map;
}

QString Workspace::datasetSelectionSurface(int filterId) const
{
	if(filterId <= 0)
		return QString();

	for(const auto & idData : _dataSets)
	{
		const DataSet * dataSet = idData.second;

		if(!dataSet)
			continue;

		if(dataSet->defaultFilter() && dataSet->defaultFilter()->id() == filterId)
			return dataSet->title();									//bare: no translatable fragment in syntax

		for(const Filter * f : dataSet->filters())
			if(f != dataSet->defaultFilter() && f->id() == filterId)
				return dataSet->title() + " - " + f->title();			//user strings all the way
	}

	return QString();													//unknown id renders empty (and the empty selection then fails loudly on re-parse)
}

bool Workspace::resolveDataSetSelectionValue(const QString &optionName, const Json::Value &value, int &filterId, QString &error) const
{
	filterId = -1;

	QString text;

	if(value.isString())
		text = tq(value.asString());
	else if(value.isIntegral())
		text = QString::number(value.asInt64());
	else if(value.isObject() && value.isMember("value") && (value["value"].isString() || value["value"].isIntegral()))
	{
		//Desktop-shaped {types,value}: unwrap the plain string/int inside (the type tag says
		//nothing about a dataset selection); the bare rules below then apply to it.
		const Json::Value & inner = value["value"];
		text = inner.isString() ? tq(inner.asString()) : QString::number(inner.asInt64());
	}
	else if(!value.isNull())
	{
		error = "The dataset selection option '" + optionName + "' holds a value that is not a plain string: pass the dataset title directly (e.g. \"DataSetA\" or \"DataSetA - myfilter\")";
		return false;
	}

	text = text.trimmed();

	const QMap<QString, int> surfaceMap = datasetSelectionSurfaceMap();

	if(text.isEmpty())
	{
		error = "The dataset selection option '" + optionName + "' must name one of the loaded datasets (available: " + surfaceMap.keys().join(", ") + ")";
		return false;
	}

	if(surfaceMap.contains(text))
	{
		filterId = surfaceMap.value(text);
		return true;
	}

	//No numeric-id path, ever: a number resolves only when a dataset is actually titled that
	//number (the title-shadows-id confusion disappears together with the id-acceptance it shadowed).
	error = "The dataset selection option '" + optionName + "' holds '" + text + "', which matches no dataset selection string (available: " + surfaceMap.keys().join(", ") + ")";
	return false;
}

// --- the user-qualified column-reference grammar, see workspace.h ------------
// (the parse/render surface mirrors the selection surface above: human strings,
// exact resolution against the live workspace, typed rejections with ready-to-show messages.)






std::vector<WorkspaceChainReference> Workspace::referenceChainCatalog(int contextFilterId, std::vector<std::string> * collisions)
{

	//The context: the dataset the selected filter belongs with. Its short-form chains
	//("DS.Col") resolve through the CONTEXT filter - the filter the editor's dropdown
	//selected (a computed column's compute filter, a computed dataset's input filter) - not
	//through the dataset's default filter. Other datasets fall back to their default filter.
	Filter * contextFilter = contextFilterId >= 0 ? filterById(contextFilterId) : nullptr;
	DataSet * contextDataSet = contextFilter && contextFilter->data() ? contextFilter->data() : nullptr;
	//THE catalog of the extended bare-name grammar. Everything is matched by the ColumnEncoder
	//scan as whole keys (longest first, boundary-checked), so the only ambiguity left is
	//deliberate and documented: a real column's chain always wins over the pseudo chains
	//(".logical" mask, "Row" row numbers) with the same text, and the caller's own bare names
	//overlay the catalog last (the own namespace is the primary one).
	std::vector<WorkspaceChainReference> out;
	std::map<std::string, std::string> claimed;	//chain -> "dsId:filterId:columnName" of the claimant (pseudo chains claim too; only column-vs-column is a misresolution)

	const auto claimIdentity = [](const WorkspaceChainReference & ref)
	{
		return std::to_string(ref.dataSetId) + ":" + std::to_string(ref.filterId) + ":" + ref.columnName;
	};

	const auto emitRef = [&out, &claimed, &claimIdentity, collisions](WorkspaceChainReference ref)
	{
		const std::string identity = claimIdentity(ref);
		const auto claimedIt = claimed.find(ref.chain);
		if(claimedIt != claimed.end())
		{
			//columns win: a real column's chain suppresses the pseudo chain with the same text.
			//A *different column* claiming the same text is reachable through dots in dataset
			//titles / filter names (and variant-shaped column names, e.g. a column literally
			//named "Col.scale" next to a column "Col"): the first claim wins unchanged, but
			//the silent misresolution becomes visible here.
			if(ref.kind == WorkspaceChainReference::Kind::column && claimedIt->second != identity)
			{
				Log::log() << "referenceChainCatalog: chain '" << ref.chain << "' is claimed by both "
						   << claimedIt->second << " and " << identity << "; only the first resolves."
						   << " Dots in dataset titles or filter names make this reachable." << std::endl;
				if(collisions)
					collisions->push_back(ref.chain);
			}
			return;
		}
		claimed[ref.chain] = identity;
		out.push_back(std::move(ref));
	};

	//Filter-name uniqueness across all loaded datasets (the short "F.Col" form's rule). The
	//default filters all share the internal DEFAULT_FILTER name, so they never pass this.
	std::map<std::string, int> filterNameCount;
	for(const auto & idData : _dataSets)
		for(const Filter * f : idData.second->filters())
			filterNameCount[f->name()]++;

	for(const auto & idData : _dataSets)
	{
		DataSet * ds = idData.second;
		if(!ds)
			continue;

		const QString dsSeg = ds->title();

		for(Filter * f : ds->filters())
		{
			const QString fSeg = tq(f->name());
			ColumnEncoder * view = f->columnEncoder();
			if(!view)
				continue;

			//Column chains: "DS.F.Col" (+ the delivered-type variants, exactly the mint's),
			//plus the default-filter short form "DS.Col" and the unique-filter form "F.Col".
			const bool isDefault = f == ds->defaultFilter();
			const bool fUnique = filterNameCount[f->name()] == 1;

			//The short-form chains of the CONTEXT dataset carry the CONTEXT filter's token
			//and id (the filter the dropdown selected), not the default filter's - the
			//dropdown is authoritative for its own dataset.
			const bool dsIsContext = contextDataSet && ds->id() == contextDataSet->id();
			ColumnEncoder * shortFormView = dsIsContext ? contextFilter->columnEncoder() : view;
			const int shortFormFilterId = dsIsContext ? contextFilterId : f->id();

			for(const Column * col : ds->columns())
			{
				//A just-churned name may not be minted in this view yet (the rename lands in
				//the mint on the next refresh): no chain for it - the reference it belonged to
				//stops resolving, which is the invalidation the editors surface.
				if(!view->shouldEncode(col->name()))
					continue;

				const QString colSeg = col->nameQ();
				const std::string token = view->encode(col->name());

				const auto emitColumn = [&](const QString & chainText, columnType requested)
				{
					WorkspaceChainReference ref;
					ref.chain		= fq(chainText);
					ref.token		= token;
					ref.dataSetId	= ds->id();
					ref.filterId	= f->id();
					ref.columnName	= col->name();
					ref.type		= requested;
					ref.kind		= WorkspaceChainReference::Kind::column;
					emitRef(std::move(ref));
				};

				emitColumn(dsSeg + "." + fSeg + "." + colSeg, col->type());

				for(columnType variant : ColumnEncoder::_typedVariants)
					emitColumn(dsSeg + "." + fSeg + "." + colSeg + "." + tq(columnTypeToString(variant)), variant);

				if(isDefault)
				{
					const std::string shortToken = shortFormView->encode(col->name());

					const auto emitShort = [&](const QString & chainText, columnType requested)
					{
						WorkspaceChainReference ref;
						ref.chain		= fq(chainText);
						ref.token		= shortToken;
						ref.dataSetId	= ds->id();
						ref.filterId	= shortFormFilterId;
						ref.columnName	= col->name();
						ref.type		= requested;
						ref.kind		= WorkspaceChainReference::Kind::column;
						emitRef(std::move(ref));
					};

					emitShort(dsSeg + "." + colSeg, col->type());
					for(columnType variant : ColumnEncoder::_typedVariants)
						emitShort(dsSeg + "." + colSeg + "." + tq(columnTypeToString(variant)), variant);
				}

				if(fUnique)
				{
					emitColumn(fSeg + "." + colSeg, col->type());
					for(columnType variant : ColumnEncoder::_typedVariants)
						emitColumn(fSeg + "." + colSeg + "." + tq(columnTypeToString(variant)), variant);
				}
			}

			//The filter-as-data mask ("logical" like the other type suffixes) and the Row
			//row-numbers pseudo-column. Columns win: emit() suppresses these when a real
			//column's chain claimed the same text.
			const auto emitMask = [&](const QString & chainText)
			{
				WorkspaceChainReference ref;
				ref.chain		= fq(chainText);
				ref.token		= ColumnEncoder::filterVectorToken(ds->id(), f->id());
				ref.dataSetId	= ds->id();
				ref.filterId	= f->id();
				ref.kind		= WorkspaceChainReference::Kind::mask;
				emitRef(std::move(ref));
			};

			emitMask(dsSeg + "." + fSeg + ".logical");
			if(isDefault)
			{
				//The context dataset's short-form mask rides the CONTEXT filter - the
				//circularity guard in prepare still rejects self-references through it.
				WorkspaceChainReference ref;
				ref.chain		= fq(dsSeg + ".logical");
				ref.token		= ColumnEncoder::filterVectorToken(ds->id(), shortFormFilterId);
				ref.dataSetId	= ds->id();
				ref.filterId	= shortFormFilterId;
				ref.kind		= WorkspaceChainReference::Kind::mask;
				emitRef(std::move(ref));
			}
			if(fUnique)
				emitMask(fSeg + ".logical");

			const auto emitRow = [&](const QString & chainText)
			{
				WorkspaceChainReference ref;
				ref.chain		= fq(chainText);
				ref.token		= ColumnEncoder::rowNumbersToken(ds->id(), f->id());
				ref.dataSetId	= ds->id();
				ref.filterId	= f->id();
				ref.kind		= WorkspaceChainReference::Kind::rowNumbers;
				emitRef(std::move(ref));
			};

			emitRow(dsSeg + "." + fSeg + ".Row");
			if(isDefault)
			{
				WorkspaceChainReference ref;
				ref.chain		= fq(dsSeg + ".Row");
				ref.token		= ColumnEncoder::rowNumbersToken(ds->id(), shortFormFilterId);
				ref.dataSetId	= ds->id();
				ref.filterId	= shortFormFilterId;
				ref.kind		= WorkspaceChainReference::Kind::rowNumbers;
				emitRef(std::move(ref));
			}
			if(fUnique)
				emitRow(fSeg + ".Row");
		}

		//The context slice's bare "Row": the 1-based row numbers of the rows the selected
		//filter delivers. Only with a context (a foreign dataset has no bare Row).
		if(contextFilter)
		{
			WorkspaceChainReference ref;
			ref.chain		= "Row";
			ref.token		= ColumnEncoder::rowNumbersToken(contextDataSet->id(), contextFilterId);
			ref.dataSetId	= contextDataSet->id();
			ref.filterId	= contextFilterId;
			ref.kind		= WorkspaceChainReference::Kind::rowNumbers;
			emitRef(std::move(ref));
		}
	}

	return out;
}





QString Workspace::renderQualifiedColumnRef(int contextFilterId, int filterId, const std::string & columnName, columnType type)
{
	if(filterId < 0)
	{
		Log::log() << "Workspace::renderQualifiedColumnRef: no filter id to qualify against, rendering nothing" << std::endl;
		return QString();
	}

	Filter * target = filterById(filterId);

	if(!target || !target->data())
	{
		//Dead/unresolvable slice: render empty and fail loudly downstream, exactly like
		//datasetSelectionSurface's unknown-id handling.
		Log::log() << "Workspace::renderQualifiedColumnRef: filter id " << filterId << " resolves to nothing, rendering nothing" << std::endl;
		return QString();
	}

	//Inside the caller's default namespace: the plain name IS the reference (the callers'
	//bare-name fallback machinery takes it from here). Filter ids are globally unique,
	//so id equality means the very same namespace.
	Filter * context = contextFilterId >= 0 ? filterById(contextFilterId) : nullptr;

	if(context && context->id() == target->id())
		return tq(columnName);

	DataSet * dataSet = target->data();

	//The extended bare-name chain, minimal form: the plain name inside the caller's own
	//namespace (handled above), "DS.Col" for a default filter, "F.Col" when the filter name
	//is unique across all loaded datasets, the full "DS.F.Col" otherwise - every emitted
	//form resolves through the reference catalog by construction.
	std::string out = columnName;

	if(dataSet->defaultFilter() && dataSet->defaultFilter()->id() == filterId)
		out = fq(dataSet->title()) + "." + out;			//"DS.Col"
	else
	{
		out = target->name() + "." + out;				//"F.Col"

		int matches = 0;
		for(const auto & idData : _dataSets)
			if(idData.second->filter(target->name()))
				++matches;

		if(matches != 1)
			out = fq(dataSet->title()) + "." + out;		//"DS.F.Col"
	}

	if(type != columnType::unknown)
		out += "." + columnTypeToString(type);

	return tq(out);
}




std::vector<WorkspaceChainReference> Workspace::resolvedReferencesInCode(const std::string & code, int contextFilterId)
{
	//The extended bare-name chains, with their full provenance: every chain that resolves
	//contributes its resolved reference (filter id, dataset id, kind, column). Unresolvable
	//chains are indistinguishable from ordinary R symbols here (the highlighting is their
	//validation) - the run fails on them loudly at prepare time.
	std::vector<WorkspaceChainReference> refs;

	//Cheap exact pre-filter: every chain is a dotted path except the bare "Row" pseudo-
	//column, so code without a single dot and without "Row" cannot contain a chain. The
	//catalog build + token scan below are O(workspace), and the dependency walks call this
	//per consumer per event - workspaces that accumulate datasets would pay it over and
	//over for the overwhelmingly common bare-name code. ("Row" as a mere substring
	//over-includes; scanning is the safe direction.)
	if(code.find('.') == std::string::npos && code.find("Row") == std::string::npos)
		return refs;

	const std::vector<WorkspaceChainReference> catalog = referenceChainCatalog(contextFilterId);
	std::map<std::string, const WorkspaceChainReference *> chainByChain;
	ColumnEncoder::colMap tokens;
	ColumnEncoder::colVec names;

	for(const WorkspaceChainReference & ref : catalog)
	{
		chainByChain[ref.chain] = &ref;
		tokens[ref.chain] = ref.token;
	}

	for(const auto & nameToken : tokens)
		names.push_back(nameToken.first);

	ColumnEncoder::sortVectorBigToSmall(names);

	std::set<std::string> found;
	ColumnEncoder::fallbackEncoder()->encodeRScript(code, tokens, names, &found);

	for(const std::string & key : found)
	{
		const auto chainIt = chainByChain.find(key);
		if(chainIt != chainByChain.end())
			refs.push_back(*chainIt->second);
	}

	return refs;
}

std::set<int> Workspace::referencedFilterIdsInCode(const std::string & code, int contextFilterId)
{
	std::set<int> filterIds;

	for(const WorkspaceChainReference & ref : resolvedReferencesInCode(code, contextFilterId))
		filterIds.insert(ref.filterId);

	return filterIds;
}

// --- the editor-side surface, see workspace.h ---------------------------

QVariantList Workspace::qualifiedColumnCandidates(int contextFilterId)
{
	//Non-const on purpose (see header): renderQualifiedColumnRef may materialize named
	//filters of a reopened file through filterById.
	QVariantList out;

	Filter * context = contextFilterId >= 0 ? filterById(contextFilterId) : nullptr;

	//The context's own dataset first (the picker's "here" section), the rest in id order.
	std::vector<DataSet *> ordered;
	if(context && context->data())
		ordered.push_back(context->data());
	for(const auto & idData : _dataSets)
	{
		DataSet * dataSet = idData.second;
		if(dataSet && (!context || !context->data() || dataSet != context->data()))
			ordered.push_back(dataSet);
	}

	for(DataSet * dataSet : ordered)
	{
		//Columns are the dataset's (a filter filters ROWS, not columns), minted names are the
		//bare originals; the same column is offered once per filter, because each filter is
		//its own namespace and the rendered form differs per namespace.
		const DataSet::colTypeMap columns = dataSet->getColumnTypesMap();

		for(Filter * filter : dataSet->filters())
		{
			const bool isDefault = dataSet->defaultFilter() == filter;

			for(const auto & [columnName, type] : columns)
			{
				//The type segment is deliberately not emitted here: insertion emits the
				//minimal valid form (render rule) so stored code stays readable;
				//a type-tail is something the user adds by hand when disambiguation needs it.
				const QString code = renderQualifiedColumnRef(contextFilterId, filter->id(), columnName, columnType::unknown);

				if(code.isEmpty())	//dead/unresolvable slice: never offer it (loud-failure doctrine)
					continue;

				QVariantMap entry;
				entry["code"]			= code;
				entry["dataSetId"]		= dataSet->id();
				entry["dataSetTitle"]	= dataSet->title();
				entry["filterName"]		= tq(filter->name());
				entry["filterTitle"]	= filter->title();
				entry["columnName"]		= tq(columnName);
				entry["filterId"]		= filter->id();
				// the source column's type, so the constructors' outward
				//palette can stamp it on the dragged node (the type segment of its toR
				//emission - the own-dataset type provider cannot answer for other datasets).
				entry["columnType"]		= static_cast<int>(type);
				entry["isBare"]			= code == tq(columnName);	//the context's own namespace: the plain name
				entry["label"]			= entry["isBare"].toBool()
										? tq(columnName)
										: dataSet->title() + " - " + (isDefault ? QString() : filter->title() + " - ") + tq(columnName);

				out.append(entry);
			}
		}
	}

	return out;
}

std::vector<WorkspacePaletteDataSet> Workspace::paletteCatalog() const
{
	//Const on purpose: the accordion's catalog is a strictly read-only surface over the LIVE
	//objects (defaultFilter()/filters()/columns()) - no materialisation, ever (the display-side
	//doctrine of filterByIdLive).
	std::vector<WorkspacePaletteDataSet> out;

	//THE TAB ORDER, exactly: Workspace::dataSets() is _dataSets' ascending-id iteration, the
	//same order FilterModel::filterDropDownList (the dataset tabs above the data) uses. No
	//context-first pull-out: the accordion is a browsing surface and must never reshuffle
	//when the edited filter's dataset differs or when a new dataset joins mid-session.
	for(const auto & idData : _dataSets)
	{
		DataSet * dataSet = idData.second;
		if(!dataSet)
			continue;

		WorkspacePaletteDataSet entry;
		entry.id	= dataSet->id();
		entry.title	= dataSet->title();

		//ALL filters of the dataset, the default one included and flagged: each is
		//referenceable as data through the filter-as-data form. Default first, then the
		//named ones in registration order - again the tabs' order (filterDropDownList).
		//Every slice also carries its Row pseudo-column entry (hasRow): the slice's 1-based
		//row numbers as data, static per slice (see WorkspacePaletteFilter::hasRow).
		Filter * defaultFilter = dataSet->defaultFilter();
		if(defaultFilter)
			entry.filters.push_back({ defaultFilter->id(), tq(defaultFilter->name()), defaultFilter->title(), true, true });
		for(Filter * filter : dataSet->filters())
			if(filter != defaultFilter)
				entry.filters.push_back({ filter->id(), tq(filter->name()), filter->title(), false, true });

		//ALL columns ONCE, in DATA order (the dataset's column index order - the order the
		//spreadsheet shows them in): the accordion groups by dataset, so unlike
		//qualifiedColumnCandidates there is no per-(filter, column) namespace product here.
		//getColumnTypesMap() would alphabetise (std::map), which reads wrong next to the
		//tab-ordered datasets above.
		for(const Column * col : dataSet->columns())
			entry.columns.push_back({ tq(col->name()), static_cast<int>(col->type()) });

		out.push_back(std::move(entry));
	}

	return out;
}


int Workspace::filterIdByName(int dataSetId, const QString & filterName)
{
	DataSet * dataSet = dataSetById(dataSetId);

	if(!dataSet)
		return -1;

	//DataSet::filter(name) also answers the default filter for the "DEFAULT_FILTER" spelling,
	//which is what Column::computeFilter reports when no filter was picked.
	Filter * filter = dataSet->filter(fq(filterName));

	return filter ? filter->id() : -1;
}

std::vector<DataSet *> Workspace::computedDataSetInputDataSets(DataSet * ds)
{
	std::vector<DataSet *> out;

	if(!ds)
		return out;

	std::set<int> dataSetIds;
	for(const int filterId : ds->allInputFilterIds())
		if(Filter * filter = filterById(filterId))
			if(filter->data() && dataSetIds.insert(filter->data()->id()).second)
				out.push_back(filter->data());

	return out;
}

void Workspace::refreshComputedDataSetLoopWarnings()
{
	std::string loopError;
	const bool loop = computedDataSetsHaveLoop(loopError);

	for(const auto & idData : _dataSets)
	{
		DataSet * ds = idData.second;
		if(!ds->isComputed())
			continue;

		if(loop)
		{
			if(ds->invalidated())
				ds->setError(loopError);
		}
		else if(ds->error() == computedDataSetLoopMessage())
			ds->setError("");	//the circle was broken: only the loop message clears, real compute errors survive
	}
}

bool Workspace::wouldCreateComputedDataSetLoop(DataSet * me, DataSet * target)
{
	//Is `me` reachable from `target` by following each computed dataset's inputs (the persisted
	//default input plus the qualified references in its code)? If so, making me depend on target
	//closes a cycle.
	std::set<int> visited;

	//Note: this walks through const-ness on purpose (see computedDataSetInputDataSets).
	std::vector<DataSet *> open{ target };

	while(!open.empty())
	{
		DataSet * cur = open.back();
		open.pop_back();

		if(!cur)
			continue;

		if(cur == me)
			return true;

		if(!visited.insert(cur->id()).second || !cur->isComputed())
			continue;

		for(DataSet * input : const_cast<Workspace *>(this)->computedDataSetInputDataSets(cur))
			open.push_back(input);
	}

	return false;
}

bool Workspace::computedDataSetsHaveLoop(std::string & errorMessage)
{
	//Depth-first over the computed datasets' inputs: a dataset that re-enters the current path
	//closes a cycle. The detector over-approximates on purpose (the shared scanner also sees
	//column names inside string literals), which is fine: loops are a warning, never a refusal
	//(same philosophy as computed columns).
	std::set<int> done,
					onPath;

	std::function<bool(DataSet *)> visit = [&](DataSet * ds) -> bool
	{
		if(!ds || !ds->isComputed() || done.count(ds->id()))
			return false;

		if(!onPath.insert(ds->id()).second)
		{
			errorMessage = computedDataSetLoopMessage();
			return true;
		}

		for(DataSet * input : computedDataSetInputDataSets(ds))
			if(visit(input))
				return true;

		onPath.erase(ds->id());
		done.insert(ds->id());
		return false;
	};

	for(const auto & idData : _dataSets)
		if(visit(idData.second))
			return true;

	return false;
}

// --- the filter-dependency walks, see workspace.h ----------------------------
//
// A filter's MASK (and the columns delivered through its slice) is an input of whatever code
// references it: another filter's mask chain ("F.logical"), a computed column's code, a
// computed dataset's input or code, an analysis' qualified references. Until now a filter
// result change re-ran only the analyses BOUND to it and - bluntly - every computed column of
// its own dataset; chained filters and cross-dataset consumers silently kept stale results
// forever. The walks below close that with the same shape the computed datasets already use:
// invalidate-on-input-change (T1) plus a dispatch gate so a consumer never runs while its
// input filter's fresh mask is still pending, and a re-dispatch when the input's reply lands
// (T2). In a reference cycle every member waits for every other, so nothing runs and nothing
// storms - refreshFilterLoopWarnings() only adds the explanatory message.

namespace
{

///Re-entrancy guard for the two filter walks (see propagateFilterInvalidation).
struct FilterWalkGuard
{
	bool & _inWalk;
	explicit FilterWalkGuard(bool & inWalk) : _inWalk(inWalk) { _inWalk = true; }
	~FilterWalkGuard() { _inWalk = false; }
};

}

std::vector<WorkspaceChainReference> Workspace::resolvedReferencesForFilter(const Filter * filter)
{
	//Both halves of the run code: the hand-written rFilter and the constructor-generated
	//generatedFilter (EngineSync::referencedFilterIdsOf scanned exactly this union before the
	//walk moved here - the dispatch side and the dependency walks must never disagree about
	//what a filter reads). The context is the filter's own id: its bare names resolve in its
	//own namespace, and its dataset's short chains ("DS.Col") read through it.
	//
	//The rFilter half is scanned COMMENT-STRIPPED, exactly like the engine runs it
	//(runFilterByName strips before applying): a chain mentioned only in a comment is no
	//reference, and a phantom one would stall the gate and poison the loop detector. The
	//generated half is machine-generated and scanned raw, exactly like the engine's slice
	//preparation scans it.
	std::vector<WorkspaceChainReference> refs;

	if(filter)
	{
		refs = resolvedReferencesInCode(stringUtils::stripRComments(filter->rFilter()), filter->id());
		for(const WorkspaceChainReference & ref : resolvedReferencesInCode(filter->generatedFilter(), filter->id()))
			refs.push_back(ref);
	}

	return refs;
}

std::set<int> Workspace::referencedFilterIdsForFilter(const Filter * filter)
{
	std::set<int> ids;

	for(const WorkspaceChainReference & ref : resolvedReferencesForFilter(filter))
		ids.insert(ref.filterId);

	return ids;
}

std::set<int> Workspace::referencedFilterIdsForComputedColumn(const Column * column)
{
	if(!column || !column->data())
		return {};

	//The compute filter is the bare-name context, exactly like the dispatch side
	//(EngineSync::computeColumn) stamps the sidecar; ""/unknown falls back to the default
	//filter the same way showFilter does.
	const int contextFilterId = filterIdByName(column->data()->id(), tq(column->computeFilter()));

	return referencedFilterIdsInCode(column->rCodeStripped(), contextFilterId);
}

bool Workspace::_referencedFiltersSettled(const std::set<int> & filterIds, int ownFilterId, int ignoreFilterId)
{
	for(const int filterId : filterIds)
	{
		//A self-reference is rejected loudly at run time, never waited for; `ignoreFilterId`
		//is a filter being removed right now (onFilterRemoved) - it is about to stop
		//existing, so it must not count as a pending input and hold its consumers forever.
		if(filterId == ownFilterId || filterId == ignoreFilterId)
			continue;

		//Live objects only (filterByIdLive): a stored filter this process has not materialised
		//cannot be "pending" here, and materialising on a gate check would make dispatch depend
		//on load side effects. A reference that resolves to nothing counts as settled: the run
		//fails loudly on it, waiting for a ghost would stall the chain forever.
		if(Filter * input = filterByIdLive(filterId))
			if(input->invalidated())
				return false;
	}

	return true;
}

bool Workspace::filterInputsSettled(const Filter * filter, int ignoreFilterId)
{
	if(!filter)
		return true;

	return _referencedFiltersSettled(referencedFilterIdsForFilter(filter), filter->id(), ignoreFilterId);
}

bool Workspace::computedColumnInputsSettled(const Column * column, int ignoreFilterId)
{
	if(!column)
		return true;

	//The compute filter gates too (the run evaluates over its masked slice - see
	//computedColumnsReferencingFilter), exactly like the chain references in the code.
	std::set<int> refs = referencedFilterIdsForComputedColumn(column);
	refs.insert(filterIdByName(column->data()->id(), tq(column->computeFilter())));

	return _referencedFiltersSettled(refs, -1, ignoreFilterId);
}

std::vector<Filter *> Workspace::filtersReferencingFilter(int filterId)
{
	std::vector<Filter *> out;

	for(const auto & idData : _dataSets)
		for(Filter * f : idData.second->filters())
			if(f && f->id() != filterId && referencedFilterIdsForFilter(f).count(filterId) > 0)
				out.push_back(f);

	return out;
}

std::vector<Column *> Workspace::computedColumnsReferencingFilter(int filterId)
{
	std::vector<Column *> out;

	for(const auto & idData : _dataSets)
		for(Column * col : idData.second->computedColumns())
		{
			if(!col || col->id() == -1)
				continue;

			//The COMPUTE FILTER is an input even for bare-name code: the run shows it before
			//evaluating (rbridge_evalRComputedColumn), so the slice the code computes over is
			//masked by it - a mask change changes which rows get values. Bare names produce no
			//catalog references, so this dependency is invisible to the chain scan.
			if(filterIdByName(col->data()->id(), tq(col->computeFilter())) == filterId)
				out.push_back(col);
			else if(referencedFilterIdsForComputedColumn(col).count(filterId) > 0)
				out.push_back(col);
		}

	return out;
}

std::vector<DataSet *> Workspace::computedDataSetsReferencingFilter(int filterId)
{
	std::vector<DataSet *> out;

	for(const auto & idData : _dataSets)
	{
		DataSet * ds = idData.second;

		if(ds && ds->isComputed() && ds->allInputFilterIds().count(filterId) > 0)
			out.push_back(ds);
	}

	return out;
}

void Workspace::propagateFilterInvalidation(Filter * filter)
{
	if(!filter || !filter->data() || !filter->data()->workspace())
		return;

	if(QThread::currentThread() != thread())
	{
		//The walks traverse the workspace's datasets and the encoder mints: they belong on
		//the workspace's own thread (the GUI one). The flag write that triggered this
		//already happened on the caller's thread; the walk itself re-runs queued. QPointer:
		//the filter may be gone by the time the queued call runs.
		QPointer<Filter> safeFilter = filter;
		QMetaObject::invokeMethod(this, [this, safeFilter]()
		{
			if(safeFilter)
				propagateFilterInvalidation(safeFilter);
		}, Qt::QueuedConnection);
		return;
	}

	//The marking below lands in Filter::setInvalidated, which re-enters this walk: the outer
	//walk owns the traversal, nested calls are no-ops. thread_local rather than static: the
	//importer paths can invalidate from the loader thread while the GUI thread walks, and two
	//independent walks are safe (marking is idempotent, duplicate requests are collapsed).
	static thread_local bool inWalk = false;

	if(inWalk)
		return;

	FilterWalkGuard walkGuard(inWalk);

	std::vector<Filter *> open{ filter };
	bool sawStuck	= false;	//a visited filter waiting for an input filter: a cycle suspect

	while(!open.empty())
	{
		Filter * f = open.back();
		open.pop_back();

		//(a) The filter's own run: queue it when its inputs are settled. A filter waiting for
		//an input filter's fresh mask stays invalidated WITHOUT a request; its input's reply
		//(propagateFilterValidation) queues the run then, so it never computes against a
		//stale mask. Re-invalidating an already-invalidated filter still lands here (the
		//historical "re-queue on every invalidation" semantics): EngineSync collapses an
		//identical request that is still waiting, and a superseded in-flight reply is dropped.
		if(filterInputsSettled(f))
			emit f->data()->sendFilterByName(f->data()->id(), f->nameQ(), "*");
		else
			sawStuck = true;

		//(b) The consumers of this filter's mask/slice: chained filters are marked invalidated
		//(their own request waits for this filter's reply, see (a) when the walk visits them);
		//computed columns and computed datasets are marked too - their dispatch goes through
		//their own iShouldBeSentAgain gates and T2. Already-invalidated consumers are skipped:
		//they are either in flight or already waiting, and re-marking them would re-enter the
		//walk for nothing.
		for(Filter * dep : filtersReferencingFilter(f->id()))
			if(!dep->invalidated())
			{
				dep->setInvalidated(true);	//re-enters this walk (guarded no-op), the loop below owns it
				open.push_back(dep);
			}

		for(Column * col : computedColumnsReferencingFilter(f->id()))
			if(!col->invalidated())
				col->invalidate();

		for(DataSet * ds : computedDataSetsReferencingFilter(f->id()))
			if(!ds->invalidated())
				ds->invalidate();
	}

	//A new stuck filter (or a broken circle) can change the loop picture: diagnose when the
	//walk saw something actually waiting on a filter (a cycle suspect), or when a loop
	//message is still around to be cleared (any carrier - a cycle member carries it while
	//invalidated, and its clearing is exactly what this check must catch). The DFS behind
	//refreshFilterLoopWarnings is the expensive part (a reference scan per filter), so it
	//must not run on every plain invalidation.
	bool messageAround = false;
	for(const auto & idData : _dataSets)
		for(Filter * f : idData.second->filters())
			if(f && f->errorMsg() == filterLoopMessage())
			{
				messageAround = true;
				break;
			}

	if(sawStuck || messageAround)
		refreshFilterLoopWarnings();
}

void Workspace::propagateFilterValidation(Filter * filter, bool resultsChanged)
{
	if(!filter || !filter->data() || !filter->data()->workspace())
		return;

	if(QThread::currentThread() != thread())
	{
		QPointer<Filter> safeFilter = filter;
		QMetaObject::invokeMethod(this, [this, safeFilter, resultsChanged]()
		{
			if(safeFilter)
				propagateFilterValidation(safeFilter, resultsChanged);
		}, Qt::QueuedConnection);
		return;
	}

	static thread_local bool inWalk = false;

	if(inWalk)
		return;

	FilterWalkGuard walkGuard(inWalk);

	//(T3) The mask the consumers read actually changed: every consumer that is not already
	//invalidated is stale now and must re-run. In a reference cycle this would ping-pong
	//forever (each member's fresh mask changes the other's input again, whose reply changes
	//the first's again), so the cycle's own members are frozen out of the re-marking and the
	//loop message explains the stall - exactly like computedDataSetSucceeded, except scoped:
	//only the cycle's members stop propagating, consumers unrelated to the cycle re-mark
	//normally. The dispatch loop below still runs: in a cycle every member is unsettled
	//until its own (deferred) gate opens, and that one-shot unwinding is what lets a broken
	//circle settle.
	if(resultsChanged)
	{
		std::string loopError;
		std::set<int> frozen;

		if(filterReferencesHaveLoop(loopError, frozen))
			applyFilterLoopWarnings(loopError, frozen);
		else
			frozen.clear();

		for(Filter * dep : filtersReferencingFilter(filter->id()))
			if(!dep->invalidated() && !frozen.count(dep->id()))
				dep->setInvalidated(true);	//its own T1 walk queues it right away: the input is fresh

		for(Column * col : computedColumnsReferencingFilter(filter->id()))
			if(!col->invalidated())
				col->invalidate();

		for(DataSet * ds : computedDataSetsReferencingFilter(filter->id()))
			if(!ds->invalidated())
				ds->invalidate();
	}

	//(T2) Dispatch whatever is invalidated and settled now: the requests T1 deferred while
	//this filter (or another input) was pending, and the consumers just re-marked above
	//(their marking already queued the settled ones - the duplicate emission here collapses
	//against that waiting request in EngineSync::sendFilterByName). A dependent still gated
	//on ANOTHER pending filter stays invalidated and waits for that one's reply. A dependent
	//already in flight is re-queued too when it is settled: its in-flight run computed from
	//older inputs, and the fresh request supersedes it (EngineRepresentation drops the stale
	//reply) - the same doctrine as the re-queue on re-invalidation.
	for(Filter * dep : filtersReferencingFilter(filter->id()))
		if(dep->invalidated() && filterInputsSettled(dep))
			emit dep->data()->sendFilterByName(dep->data()->id(), dep->nameQ(), "*");

	//Computed columns and computed datasets that read this filter's slice: their
	//iShouldBeSentAgain gate was holding them while the filter was pending; it just opened.
	for(Column * col : computedColumnsReferencingFilter(filter->id()))
		if(col->invalidated() && col->iShouldBeSentAgain())
			col->tryAndRunComputedColumn();

	for(DataSet * ds : computedDataSetsReferencingFilter(filter->id()))
		if(ds->invalidated() && ds->iShouldBeSentAgain())
			ds->tryAndRunComputedDataset();
}

void Workspace::onFilterRemoved(Filter * removed, bool clearingInputDatasets, int doomedDataSetId)
{
	if(!removed || !removed->data())
		return;

	//This entry point's contract is to run BEFORE the filter (or its whole dataset) leaves
	//the workspace - queuing it from another thread would run it after the teardown, where
	//the QPointer is null and the unstick is silently skipped: the exact stall it exists to
	//prevent. All callers are on the workspace's thread; anything else is a bug, not
	//something to paper over with a queued hop (hence the assert, and the warning for
	//release builds where the assert compiles out).
	if(QThread::currentThread() != thread())
	{
		qWarning() << "Workspace::onFilterRemoved called off the workspace thread; the unstick would run after teardown and is skipped";
		assert(false);
		return;
	}

	const int removedId = removed->id();

	//Called from DataSet::removeFilter while the filter is still in the workspace: the
	//reference scan can only see who reads it while it is here. Its consumers' dispatch gate
	//counted it as a pending input; it is about to stop existing, so it stops counting (see
	//the ignoreFilterId of the gates) and whatever the gate held back dispatches now. The run
	//then fails loudly on the dangling reference - the visible outcome - instead of the
	//consumer stalling invalidated forever. When a whole DATASET is being removed
	//(doomedDataSetId), its own consumers are skipped: they are doomed anyway and would only
	//burn a failing engine request after the teardown.
	for(Filter * dep : filtersReferencingFilter(removedId))
		if(dep->invalidated() && filterInputsSettled(dep, removedId))
			if(doomedDataSetId < 0 || dep->data()->id() != doomedDataSetId)
				emit dep->data()->sendFilterByName(dep->data()->id(), dep->nameQ(), "*");

	for(Column * col : computedColumnsReferencingFilter(removedId))
		if(col->invalidated() && col->iShouldBeSentAgain(removedId))	//ignoreFilterId: the removed filter is still live (and often invalidated) here
			if(doomedDataSetId < 0 || col->data()->id() != doomedDataSetId)
				col->tryAndRunComputedColumn();

	//The computed datasets read the removed filter through allInputFilterIds, whose gate is
	//DataSet::iShouldBeSentAgain - with the filter still live here it must be told to ignore
	//it for this check. Datasets whose INPUT was the removed filter are skipped when the
	//caller clears that input right after (removeFilter / deleteShownDataSet do): their run
	//is forbidden anyway and they get an explanatory error instead.
	for(DataSet * ds : computedDataSetsReferencingFilter(removedId))
		if(ds->invalidated() && ds->iShouldBeSentAgain(removedId))
			if(!(clearingInputDatasets && ds->defaultInputFilterId() == removedId))
				if(doomedDataSetId < 0 || ds->id() != doomedDataSetId)
					ds->tryAndRunComputedDataset();

	//The removal changed the reference graph: a cycle may have broken, so the loop message
	//its members still carry must be re-evaluated (and cleared when the circle is gone).
	refreshFilterLoopWarnings();
}

bool Workspace::filterReferencesHaveLoop(std::string & errorMessage, std::set<int> & stuckMembers)
{
	//Depth-first over the filter->filter reference edges: a filter that re-enters the current
	//path closes a cycle. Members of the cycle (and the path leading into it - a superset,
	//but every member of it is equally stuck behind the cycle) get the message. Only
	//filter->filter edges matter here: a cycle through a computed column is a value
	//iteration that converges for deterministic code (and the computed-column loop checker
	//covers its own kind), while a filter->filter cycle is a dispatch deadlock the gate
	//freezes solid.
	std::set<int>	done,
					onPath;
	std::vector<int>	pathStack;	//parallel to onPath: the current path in order

	std::function<bool(Filter *)> visit = [&](Filter * f) -> bool
	{
		if(!f || done.count(f->id()))
			return false;

		if(onPath.count(f->id()))
		{
			errorMessage = filterLoopMessage();
			//Only the ACTUAL cycle members are the stuck ones: the path leading into the
			//cycle feeds it but is not frozen behind it (its own inputs are fine - it is a
			//victim of the cycle, not part of it).
			const auto cycleStart = std::find(pathStack.begin(), pathStack.end(), f->id());
			stuckMembers.insert(cycleStart, pathStack.end());
			return true;
		}

		onPath.insert(f->id());
		pathStack.push_back(f->id());

		//Self-references are not edges: a chain to the filter's OWN namespace is legal
		//(column and "Row" self-chains ride the filter's own slice at run time) or fails
		//loudly there (a mask self-chain), and the dispatch gate skips them too - neither
		//can stall anything, so they must not be reported as a loop.
		std::set<int> refs = referencedFilterIdsForFilter(f);
		refs.erase(f->id());

		for(const int id : refs)
			if(Filter * next = filterByIdLive(id))
				if(visit(next))
					return true;

		onPath.erase(f->id());
		pathStack.pop_back();
		done.insert(f->id());
		return false;
	};

	//Do NOT stop at the first cycle: two independent cycles can coexist (A<->B and C<->D),
	//and freezing only the first would let the second ping-pong (each member's fresh mask
	//re-marks the other). Accumulate every cycle's members; the done set makes continuing
	//free for fully-explored subtrees. The early returns leave the current path on the
	//stack (the recursion skips its erases on the way out), so unwind it before the next
	//root - only the not-yet-done cycle path gets re-walked.
	bool found = false;

	for(const auto & idData : _dataSets)
		for(Filter * f : idData.second->filters())
			if(visit(f))
			{
				found = true;
				onPath.clear();
				pathStack.clear();
			}

	return found;
}

void Workspace::applyFilterLoopWarnings(const std::string & loopError, const std::set<int> & stuckMembers)
{
	for(const auto & idData : _dataSets)
		for(Filter * f : idData.second->filters())
		{
			if(!f)
				continue;

			if(!loopError.empty())
			{
				//The message goes on the stuck members (always invalidated: the gate keeps
				//them from ever dispatching). A member with a REAL error keeps it - the loop
				//message only fills an empty error box, it never overwrites diagnostics.
				if(f->invalidated() && stuckMembers.count(f->id()) && f->errorMsg().empty())
					f->setErrorMsg(loopError);
			}
			else if(f->errorMsg() == filterLoopMessage())
				f->setErrorMsg("");	//the circle was broken: only the loop message clears, real compute errors survive
		}
}

void Workspace::refreshFilterLoopWarnings()
{
	std::string loopError;
	std::set<int> stuckMembers;

	if(filterReferencesHaveLoop(loopError, stuckMembers))
		applyFilterLoopWarnings(loopError, stuckMembers);
	else
		applyFilterLoopWarnings(std::string(), stuckMembers);
}

void Workspace::propagateColumnChurnToOtherDataSets(DataSet * churned, const stringset & churnedColumns)
{
	if(!churned || churnedColumns.empty())
		return;

	if(QThread::currentThread() != thread())
	{
		QPointer<DataSet> safeChurned = churned;
		QMetaObject::invokeMethod(this, [this, safeChurned, churnedColumns]()
		{
			if(safeChurned)
				propagateColumnChurnToOtherDataSets(safeChurned, churnedColumns);
		}, Qt::QueuedConnection);
		return;
	}

	//Renames and removals need a textual fallback: the reference scan only sees chains that
	//still RESOLVE, and by now the old name's chain no longer does (the scan runs after the
	//change landed). Any ".oldName" path segment in the raw code is a hit - which
	//over-approximates across datasets that have a same-named column, but the failure
	//directions are unequal: a spurious invalidation merely re-runs a consumer (converges),
	//a missed one keeps it silently stale. Only dotted forms count: a chain's column segment
	//always has a dataset/filter segment before it, and the segment must END at the hit
	//(".oldName" followed by a dot, a non-identifier character or the end of the code - an
	//underscore continues the identifier, so ".contNormal_x" is a different column, not a hit).
	const auto mentionsChurnedColumn = [&churnedColumns](const std::string & code)
	{
		for(const std::string & churned : churnedColumns)
		{
			const std::string needle = "." + churned;
			for(size_t pos = code.find(needle); pos != std::string::npos; pos = code.find(needle, pos + 1))
			{
				const size_t after = pos + needle.size();
				if(after >= code.size())
					return true;

				const char next = code[after];
				if(next == '.' || (next != '_' && !isalnum(static_cast<unsigned char>(next))))
					return true;
			}
		}
		return false;
	};

	const int churnedId = churned->id();

	for(const auto & idData : _dataSets)
	{
		DataSet * ds = idData.second;

		if(!ds || ds == churned)
			continue;

		//Computed columns in other datasets reading the churned columns through qualified
		//chains: their slice content changed, so their result is stale. For a rename/removal
		//the reference is even broken - the re-run is what surfaces that loudly, per the
		//rcode doctrine (rcode texts are deliberately not rewritten).
		for(Column * col : ds->computedColumns())
		{
			if(!col)
				continue;

			bool affected = mentionsChurnedColumn(col->rCodeStripped());
			for(const WorkspaceChainReference & ref : resolvedReferencesInCode(col->rCodeStripped(), filterIdByName(ds->id(), tq(col->computeFilter()))))
				if(ref.kind == WorkspaceChainReference::Kind::column && ref.dataSetId == churnedId && churnedColumns.count(ref.columnName) > 0)
					affected = true;

			if(affected)
			{
				col->invalidate();
				if(col->iShouldBeSentAgain())
					col->tryAndRunComputedColumn();
			}
		}

		//Filters in other datasets reading the churned columns through qualified chains: the
		//same reasoning, and setInvalidated runs the full T1 walk on them (their own chained
		//consumers follow).
		for(Filter * f : ds->filters())
		{
			if(!f)
				continue;

			bool affected = mentionsChurnedColumn(stringUtils::stripRComments(f->rFilter())) ||
							mentionsChurnedColumn(f->generatedFilter());
			for(const WorkspaceChainReference & ref : resolvedReferencesForFilter(f))
				if(ref.kind == WorkspaceChainReference::Kind::column && ref.dataSetId == churnedId && churnedColumns.count(ref.columnName) > 0)
					affected = true;

			if(affected)
				f->setInvalidated(true);
		}
	}
}

void Workspace::propagateFilterRenameToConsumers(Filter * renamed, const std::string & oldFilterName)
{
	if(!renamed || !renamed->data() || oldFilterName.empty() || oldFilterName == renamed->name())
		return;

	//Confined like the other walks (it marks consumers).
	if(QThread::currentThread() != thread())
	{
		QPointer<Filter> safeFilter = renamed;
		QMetaObject::invokeMethod(this, [this, safeFilter, oldFilterName]()
		{
			if(safeFilter)
				propagateFilterRenameToConsumers(safeFilter, oldFilterName);
		}, Qt::QueuedConnection);
		return;
	}

	//The reference scan only sees chains that still RESOLVE, and by now the old name's chain
	//no longer does - so renaming a referenced filter would leave its consumers silently
	//stale (or silently broken). A textual fallback catches the rename: the old filter name
	//as a PATH SEGMENT. Unlike a column segment, a filter segment can be the FIRST one (the
	//unique-name form "F.logical"), so the match is "identifier boundary before, '.' after"
	//- the column/type segment rides the dot. Over-approximates when a COLUMN carries the
	//old filter's name and is used with a type suffix ("OldF.nominal"); the failure
	//directions are unequal as everywhere in the churn fallbacks: a spurious invalidation
	//merely re-runs a consumer, a missed one keeps it silently stale. The re-run then fails
	//loudly on the broken reference (the rcode doctrine: rcode texts are deliberately not
	//rewritten); constructor JSONs are patched separately (patchConstructorJsonsForFilterRename).
	const auto mentionsRenamedFilter = [&oldFilterName](const std::string & code)
	{
		const std::string needle = oldFilterName + ".";
		for(size_t pos = code.find(needle); pos != std::string::npos; pos = code.find(needle, pos + 1))
		{
			const bool boundaryBefore = pos == 0 ||
					(code[pos - 1] != '_' && !isalnum(static_cast<unsigned char>(code[pos - 1])));

			if(boundaryBefore)
				return true;
		}
		return false;
	};

	for(const auto & idData : _dataSets)
	{
		DataSet * ds = idData.second;

		if(!ds)
			continue;

		for(Filter * f : ds->filters())
		{
			if(!f || f == renamed)
				continue;

			if(	mentionsRenamedFilter(stringUtils::stripRComments(f->rFilter())) ||
				mentionsRenamedFilter(f->generatedFilter()))
				f->setInvalidated(true);
		}

		for(Column * col : ds->computedColumns())
		{
			if(!col)
				continue;

			if(mentionsRenamedFilter(col->rCodeStripped()))
			{
				col->invalidate();
				if(col->iShouldBeSentAgain())
					col->tryAndRunComputedColumn();
			}
		}

		if(ds->isComputed() && mentionsRenamedFilter(ds->rCodeStripped()))
		{
			ds->invalidate();
			if(ds->iShouldBeSentAgain())
				ds->tryAndRunComputedDataset();
		}
	}
}

void Workspace::patchConstructorJsonsForColumnChurn(DataSet * churned, const strstrmap & renamed, const stringvec & removed)
{
	if(!churned || (renamed.empty() && removed.empty()))
		return;

	const stringset removedSet(removed.begin(), removed.end());
	const std::string churnedTitle = fq(churned->title());

	//computed datasets: their constructor's BARE nodes are the input dataset's columns.
	_patchComputedDataSets([&](DataSet * ds, const std::string & json)
	{
		const bool bare = _dataSetOfBareNames(ds, json) == churned;
		const std::string patched		= JsonUtilities::replaceColumnNamesInScriptJSONStr(json, renamed, churnedTitle, bare);
		const std::string afterRemove	= removedSet.empty() ? patched : JsonUtilities::removeColumnsFromScriptJSONStr(patched, removedSet, churnedTitle, bare);
		//recipe params ({recipe, params}) carry the same bare/stamped split as Column nodes:
		return JsonUtilities::replaceColumnNamesInRecipeJSONStr(afterRemove, renamed, removedSet, churnedTitle, bare);
	});

	for(const auto & idData : _dataSets)
	{
		DataSet * ds = idData.second;

		//filters: a filter constructor's BARE nodes are its own dataset's columns.
		for(Filter * filter : ds->filters())
			if(filter)
			{
				const std::string patched = JsonUtilities::replaceColumnNamesInScriptJSONStr(filter->constructorJson(), renamed, churnedTitle, ds == churned);
				const std::string afterRemove = removedSet.empty() ? patched : JsonUtilities::removeColumnsFromScriptJSONStr(patched, removedSet, churnedTitle, ds == churned);
				if(afterRemove != filter->constructorJson())
					filter->setConstructorJson(afterRemove);
			}

		//computed columns: their constructor's BARE nodes are the column's own dataset's columns.
		for(Column * col : ds->columns())
			if(col && col->isComputed())
			{
				const Json::Value & before = col->constructorJson();
				Json::Value patched = before;
				if(!renamed.empty())
					JsonUtilities::replaceColumnNamesInScriptJSONRef(patched, renamed, churnedTitle, ds == churned);
				if(!removedSet.empty())
					JsonUtilities::removeColumnsFromScriptJSONRef(patched, removedSet, churnedTitle, ds == churned);
				if(!(patched == before))
					col->setConstructorJson(patched);
			}
	}
}

void Workspace::patchConstructorJsonsForDataSetRetitle(DataSet * retitled, const std::string & oldTitle)
{
	if(!retitled || oldTitle.empty() || oldTitle == fq(retitled->title()))
		return;

	const std::string newTitle = fq(retitled->title());

	_patchComputedDataSets([&](DataSet *, const std::string & json)
	{
		//recipe params carry stamped dataSetTitles too:
		return JsonUtilities::replaceDataSetNameInRecipeJSONStr(JsonUtilities::replaceDataSetNameInScriptJSONStr(json, oldTitle, newTitle), oldTitle, newTitle);
	});

	for(const auto & idData : _dataSets)
	{
		DataSet * ds = idData.second;

		for(Filter * filter : ds->filters())
			if(filter)
			{
				const std::string patched = JsonUtilities::replaceDataSetNameInScriptJSONStr(filter->constructorJson(), oldTitle, newTitle);
				if(patched != filter->constructorJson())
					filter->setConstructorJson(patched);
			}

		for(Column * col : ds->columns())
			if(col && col->isComputed())
			{
				const Json::Value & before = col->constructorJson();
				Json::Value patched = before;
				JsonUtilities::replaceDataSetNameInScriptJSONRef(patched, oldTitle, newTitle);
				if(!(patched == before))
					col->setConstructorJson(patched);
			}
	}
}

void Workspace::patchConstructorJsonsForFilterRename(Filter * renamedFilter, const std::string & oldFilterName)
{
	//Only NAMED filters are referenced by name in stamped nodes; the default filter's name is a
	//constant (and nodes referencing it carry an empty filterName instead).
	if(!renamedFilter || !renamedFilter->data() || oldFilterName.empty() || oldFilterName == renamedFilter->name() || renamedFilter->name() == DEFAULT_FILTER_NAME)
		return;

	const std::string ownerTitle = fq(renamedFilter->data()->title());

	_patchComputedDataSets([&](DataSet *, const std::string & json)
	{
		//recipe params carry stamped filterNames too:
		return JsonUtilities::replaceFilterNameInRecipeJSONStr(JsonUtilities::replaceFilterNameInScriptJSONStr(json, ownerTitle, oldFilterName, renamedFilter->name()), ownerTitle, oldFilterName, renamedFilter->name());
	});

	for(const auto & idData : _dataSets)
	{
		DataSet * ds = idData.second;

		for(Filter * filter : ds->filters())
			if(filter)
			{
				const std::string patched = JsonUtilities::replaceFilterNameInScriptJSONStr(filter->constructorJson(), ownerTitle, oldFilterName, renamedFilter->name());
				if(patched != filter->constructorJson())
					filter->setConstructorJson(patched);
			}

		for(Column * col : ds->columns())
			if(col && col->isComputed())
			{
				const Json::Value & before = col->constructorJson();
				Json::Value patched = before;
				JsonUtilities::replaceFilterNameInScriptJSONRef(patched, ownerTitle, oldFilterName, renamedFilter->name());
				if(!(patched == before))
					col->setConstructorJson(patched);
			}
	}
}

void Workspace::setDataSetComputed(const QString & name, int dataSetType)
{
	setDataSetComputed(name, static_cast<computedDataSetType>(dataSetType));
}

void Workspace::setDataSetComputed(const QString & name, computedDataSetType dataSetType)
{
	DataSet * ds = dataSetByName(fq(name));
	if(!ds || dataSetType == ds->dataSetType())
		return;

	if(ds != shownDataSet())
		setShownDataSet(ds);

	if(dataSetType != computedDataSetType::notComputed)
	{
		ds->setDataSetType(dataSetType);

		if(!ds->defaultInputDataSet())
		{
			//Prefer an input that does not close a loop (e.g. another computed dataset that
			//(in)directly depends on this one would create A <- B <- A), but never refuse: when
			//every candidate would close one, take the first anyway - loops are a warning (same
			//philosophy as computed columns), surfaced by refreshComputedDataSetLoopWarnings.
			DataSet	*	loopFree	= nullptr,
					*	first		= nullptr;
			for(const auto & idData : _dataSets)
			{
				if(idData.second == ds)
					continue;
				if(!first)
					first = idData.second;
				if(!wouldCreateComputedDataSetLoop(ds, idData.second))
				{
					loopFree = idData.second;
					break;
				}
			}

			DataSet * candidate = loopFree ? loopFree : first;
			if(candidate && candidate->defaultFilter())
				ds->setDefaultInputFilterId(candidate->defaultFilter()->id());
		}
	}
	else
		ds->setDataSetType(computedDataSetType::notComputed);

	DataSets sets = dataSets();

	for(int i = 0; i < sets.size(); ++i)
		if(sets[i] == ds)
		{
			emit dataChanged(index(i, 0), index(i, 0), { int(dataPkgRoles::columnIsComputed), int(dataPkgRoles::computedColumnType), int(dataPkgRoles::id) });
			break;
		}
}

void Workspace::refresh()
{
	//Skip nested/re-entrant refreshes entirely (e.g. a dataset refresh emitting a signal that
	//triggers Workspace::refresh again): doing beginResetModel/endResetModel while a reset is
	//already in progress is undefined behaviour in Qt.
	//RAII guard (unlike a plain counter) so the flag is cleared even if a signal handler throws.
	struct RefreshGuard
	{
		bool &	_inRefresh;
		explicit RefreshGuard(bool & inRefresh) : _inRefresh(inRefresh) { _inRefresh = true; }
		~RefreshGuard()                             { _inRefresh = false; }
	};

	//instance flag (see _inRefresh in workspace.h), not static, so it cannot suppress refreshes
	//across separate Workspace instances.
	if (!_inRefresh)
	{

		RefreshGuard guard(_inRefresh);
		beginResetModel();
	
		for(auto & idData : _dataSets)
			idData.second->refresh();
	
		emit dataModeChanged(dataMode());
		emit showRSyntaxChanged(showRSyntax());
		endResetModel();
	}

	//Emit the "shown" signals only after the reset is complete: these connect into QML/other models
	//that may re-query the Workspace model, which is not allowed while a reset is still active.
	emit shownDataSetChanged(shownDataSet());
	emit shownColumnChanged();
	emit shownFilterChanged();
}


void Workspace::initializeComputedColumns()
{
	for(auto & idDataSet : _dataSets)
		for(Column * col : idDataSet.second->columns())
			col->checkForDependentColumnsToBeSent();
}

void Workspace::initializeComputedDatasets()
{
	for(auto & idDataSet : _dataSets)
		if(idDataSet.second->isComputed() && idDataSet.second->iShouldBeSentAgain())
			idDataSet.second->tryAndRunComputedDataset();
}

void Workspace::computedDataSetSucceeded(int dataSetId, QString warning, bool dataChanged)
{
	DataSet * dataSet = dataSetById(dataSetId);

	if(!dataSet)
		return;

	dataSet->checkForUpdates();
	dataSet->setError(warning.isEmpty() ? std::string() : fq(warning));

	//A failed computation leaves the dataset invalidated so it stays marked as needing a (re)run;
	//only a successful computation validates it and lets the datasets depending on it proceed.
	if(!warning.isEmpty())
		return;

	//Never cascade into a cycle (A <- B <- A): if the computed-dataset graph has a loop, do not keep
	//recomputing; surface the error and leave the datasets invalidated so the user fixes the inputs.
	std::string loopError;
	if (computedDataSetsHaveLoop(loopError))
	{
		for (const auto & idData : _dataSets)
			if (idData.second->isComputed() && idData.second->invalidated())
				idData.second->setError(loopError);
		return;
	}

	dataSet->validate();
	dataSet->checkForDependentDatasetsToBeSent();
}

void Workspace::updateComputedColumnDependenciesForAnalysis(int analysisId, const stringset & usedVariables)
{
	for(DataSet * dataSet : dataSets())
		for(Column * col : dataSet->columns())
			if(col->isComputedByAnalysis(analysisId))
				col->setDependsOn(usedVariables);
}

void Workspace::currencyPreferenceChanged()
{
	//Only columns without their own code display through the preference; ones with a code (and
	//every other type) render independently of it and are left alone.
	for(DataSet * dataSet : dataSets())
		for(Column * col : dataSet->columns())
			if(col->type() == columnType::currency && col->currencyCode().empty())
				col->refreshForCurrencyPreferenceChange();
}

void Workspace::computedColumnSucceeded(int dataSetId, QString columnNameQ, QString warning, bool dataChanged)
{
	DataSet * dataSet = dataSetById(dataSetId);

	if(!dataSet)
		return;

	std::string	columnName	= fq(columnNameQ);
	//The engine may report the encoded name; translate it defensively so the lookup works either
	//way. Decoding is context-free: the global table answers, unknown stays raw.
	columnName = ColumnEncoder::decode(columnName);
	Column	*	column		= dataSet->column(columnName);

	if(!column)
		return;

	//The engine wrote the freshly computed values to the shared database, so pick those up.
	column->checkForUpdates();
	column->setError(warning.isEmpty() ? std::string() : fq(warning));

	//A failed computation leaves the column invalidated so it stays marked as needing a (re)run;
	//only a successful computation validates the column and lets the columns depending on it proceed.
	if(!warning.isEmpty())
		return;

	column->validate();

	//A rewrite that changed nothing must not be treated as a fresh computation: propagating it
	//re-invalidates the very analysis (and its filters) that just finished, which re-runs the
	//analysis, which rewrites the same values, ad infinitum. jaspBase reports the per-row truth
	//(jaspColumn::dataEntry "dataChanged", or the computeColumn reply), so an unchanged rewrite
	//only picks the values up above and settles here.

	column->checkForDependentColumnsToBeSent(!dataChanged);

	//Any filter that uses this computed column needs to be recomputed as well, otherwise it will
	//silently keep the (now outdated) result for the whole dataset it belongs to.
	for(Filter * f : dataSet->filters())
		if(f->columnUsed(columnNameQ))
			f->setInvalidated(true);

	//The new values are a data change for everything reading them across datasets too:
	//computed columns and filters in other datasets (through qualified chains), and computed
	//datasets reading this dataset (their input slice contains this column). The same-dataset
	//consumers were handled above (checkForDependentColumnsToBeSent / the filter loop).
	propagateColumnChurnToOtherDataSets(dataSet, { columnName });
	dataSet->checkForDependentDatasetsToBeSent();
}
