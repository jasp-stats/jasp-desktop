#include <QCoreApplication>
#include <QSet>
#include <functional>
#include "workspace.h"
#include "columnencoder.h"
#include "qutils.h"
#include "log.h"
#include "undostack.h"
#include "jsonutilities.h"
#include "datasetrecipes.h"
#include "recipeparamsmodel.h"

Workspace * Workspace::_singleton = nullptr;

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
	
	f->data()->invalidateAllComputedColumns();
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

void Workspace::syncRecipeParams()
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
	if(Json::Reader().parse(shownDataSet()->constructorJson(), root) && root.isObject())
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






std::vector<WorkspaceChainReference> Workspace::referenceChainCatalog(int contextFilterId)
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
	std::map<std::string, bool> claimed;	//chain -> a column chain already claimed it

	const auto emitRef = [&out, &claimed](WorkspaceChainReference ref)
	{
		if(claimed.count(ref.chain))
			return;	//columns win: a real column's chain suppresses the pseudo chain with the same text
		claimed[ref.chain] = true;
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




std::set<int> Workspace::referencedFilterIdsInCode(const std::string & code, int contextFilterId)
{
	std::set<int> filterIds;

	//The extended bare-name chains first: every chain that resolves contributes its filter id.
	//Unresolvable chains are indistinguishable from ordinary R symbols here (the highlighting
	//is their validation) - the run fails on them loudly at prepare time.
	{
		const std::vector<WorkspaceChainReference> catalog = referenceChainCatalog(contextFilterId);
		std::map<std::string, int> chainFilterIds;
		ColumnEncoder::colMap tokens;
		ColumnEncoder::colVec names;

		for(const WorkspaceChainReference & ref : catalog)
		{
			chainFilterIds[ref.chain] = ref.filterId;
			tokens[ref.chain] = ref.token;
		}

		for(const auto & nameToken : tokens)
			names.push_back(nameToken.first);

		ColumnEncoder::sortVectorBigToSmall(names);

		std::set<std::string> found;
		ColumnEncoder::fallbackEncoder()->encodeRScript(code, tokens, names, &found);

		for(const std::string & key : found)
		{
			const auto chainIt = chainFilterIds.find(key);
			if(chainIt != chainFilterIds.end())
				filterIds.insert(chainIt->second);
		}
	}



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
		Filter * defaultFilter = dataSet->defaultFilter();
		if(defaultFilter)
			entry.filters.push_back({ defaultFilter->id(), tq(defaultFilter->name()), defaultFilter->title(), true });
		for(Filter * filter : dataSet->filters())
			if(filter != defaultFilter)
				entry.filters.push_back({ filter->id(), tq(filter->name()), filter->title(), false });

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

static const std::string kComputedDataSetLoopMessage = "A loop was found between your computed datasets and the datasets they use in their definitions. Change one of the definitions to break the circle.";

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
		else if(ds->error() == kComputedDataSetLoopMessage)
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
			errorMessage = kComputedDataSetLoopMessage;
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

void Workspace::patchConstructorJsonsForColumnChurn(DataSet * churned, const strstrmap & renamed, const stringvec & removed)
{
	if(!churned || (renamed.empty() && removed.empty()))
		return;

	const stringset removedSet(removed.begin(), removed.end());
	const std::string churnedTitle = fq(churned->title());

	for(const auto & idData : _dataSets)
	{
		DataSet * ds = idData.second;

		//computed datasets: their constructor's BARE nodes are the input dataset's columns.
		if(ds->isComputed())
		{
			const bool bare = ds->defaultInputDataSet() == churned;
			const std::string patched		= JsonUtilities::replaceColumnNamesInScriptJSONStr(ds->constructorJson(), renamed, churnedTitle, bare);
			const std::string afterRemove	= removedSet.empty() ? patched : JsonUtilities::removeColumnsFromScriptJSONStr(patched, removedSet, churnedTitle, bare);
			//recipe params ({recipe, params}) carry the same bare/stamped split as Column nodes:
			const std::string afterRecipe	= JsonUtilities::replaceColumnNamesInRecipeJSONStr(afterRemove, renamed, removedSet, churnedTitle, bare);
			if(afterRecipe != ds->constructorJson())
				ds->setConstructorJson(afterRecipe);
		}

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

	for(const auto & idData : _dataSets)
	{
		DataSet * ds = idData.second;

		if(ds->isComputed())
		{
			const std::string patched = JsonUtilities::replaceDataSetNameInScriptJSONStr(ds->constructorJson(), oldTitle, newTitle);
			//recipe params carry stamped dataSetTitles too:
			const std::string afterRecipe = JsonUtilities::replaceDataSetNameInRecipeJSONStr(patched, oldTitle, newTitle);
			if(afterRecipe != ds->constructorJson())
				ds->setConstructorJson(afterRecipe);
		}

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

	for(const auto & idData : _dataSets)
	{
		DataSet * ds = idData.second;

		if(ds->isComputed())
		{
			const std::string patched = JsonUtilities::replaceFilterNameInScriptJSONStr(ds->constructorJson(), ownerTitle, oldFilterName, renamedFilter->name());
			//recipe params carry stamped filterNames too:
			const std::string afterRecipe = JsonUtilities::replaceFilterNameInRecipeJSONStr(patched, ownerTitle, oldFilterName, renamedFilter->name());
			if(afterRecipe != ds->constructorJson())
				ds->setConstructorJson(afterRecipe);
		}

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
}
