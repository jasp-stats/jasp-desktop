#include "log.h"
#include <cassert>
#include <QDateTime>
#include <QThread>
#include <QTimeZone>
#include "qutils.h"
#include "column.h"
#include "timers.h"
#include "dataset.h"
#include "workspace.h"
#include "dataenums.h"
#include "columnutils.h"
#include "databaseinterface.h"
#include "columnencoder.h"
#include "sorteddata.h"

#include <algorithm>
#include <limits>
#include <unordered_set>

bool Column::_autoSortByValuesByDefault = true;

bool Column::autoSortByValuesByDefault()
{
	return _autoSortByValuesByDefault;	
}

void Column::setAutoSortByValuesByDefault(bool autoSort)
{
	_autoSortByValuesByDefault = autoSort;
}

Column::Column(DataSet * data, int id)
:	DataSetBaseNode(dataSetBaseNodeType::column, data),
	_data(				data),
	_id(				id),
	_emptyValues(		new EmptyValues(data->emptyValues())),
	_autoSortByValue(	_autoSortByValuesByDefault)
{
	if(_emptyValues->thread() != thread())
		_emptyValues->moveToThread(thread());

	if(_id != -1)
		db().columnSetAutoSort(_id, _autoSortByValue); //Store autosort in db
	
	connect(this, &Column::manualEditMade,			data, &DataSet::manualEditMade				);
	connect(this, &Column::dataSetShouldRefresh,	data, &DataSet::refresh						);
	connect(this, &Column::columnChanged,			data, &DataSet::handleColumnChanged			);
	connect(this, &Column::labelsReordered,			data, &DataSet::handleLabelsReordered		);
	connect(this, &Column::labelFilterChanged,		data, &DataSet::labelFilterChanged			);
	connect(this, &Column::showWarning,				data, &DataSet::showWarning					);
	connect(this, &Column::labelChanged,			data, &DataSet::labelChanged				);
	
}

Column::~Column()
{
	for(Label * label : _labels)
		unregisterNode(label);
	_labels.clear();
	
	delete _emptyValues;
	
	try
	{
		if(data() && data()->shownColumn() == this)
			data()->setShownColumn(nullptr);
	}
	catch(...){}
}

void Column::dbCreate(int index)
{
	JASPTIMER_SCOPE(Column::dbCreate);

	assert(_id == -1);
	db().columnInsert(_id, index);
	assert(_id != -1);
}

void Column::dbLoad(int id, bool getValues)
{
	JASPTIMER_SCOPE(Column::dbLoad);

	assert(_id == id || (id != -1 && _id == -1) || _id != -1);

	if(id != -1)
		_id = id;

	db().transactionReadBegin();
	
	Json::Value			emptyVals;
	int					dropLevelsTypeInt	= static_cast<int>(_dropLevels);
	int					displayWidthRead	= -1;
	std::string			oldError			= _error;
	
	db().columnGetBasicInfo(	_id, _name, _title, _description, _type, _revision, emptyVals, _autoSortByValue, dropLevelsTypeInt, _hasLabels, displayWidthRead, _currencyCode, _timeZone);
	_displayWidth = displayWidthRead > 0 ? displayWidthRead : -1;
	db().columnGetComputedInfo(	_id, _analysisId, _invalidated, _codeType, _rCode, _error, _constructorJson, _computeFilter);
	
	if(oldError != _error)
		emit errorChanged();
	
	try { _dropLevels = dropLevelsType(dropLevelsTypeInt); } catch(...){}
	
	_emptyValues->fromJson(emptyVals);
	
	if(getValues)
	{
		if(_hasLabels)
		{
			db().labelsLoad(this);
			db().columnGetValues(_id, _ints);
		}
		else
		{
			db().columnGetValues(_id, _dbls, _strs, _markers);
		
			//Storage v2: quoted strings of a currency/date/datetime column crystallize
			//into their canonical number right here, so the next write stores the marked form.
			_promoteStoredStringsAfterLoad();
		}
	}

	_resetLabelValueMap();

	db().transactionReadEnd();
}

void Column::dbLoadOldIndex(int index)
{
	JASPTIMER_SCOPE(Column::dbLoadOldIndex);
	
	_id = db().columnIdForIndex(_data->id(), index);

	assert(_id != -1);

	db().transactionWriteBegin();
	
	dbLoad(_id, false);
	
	db().columnGetValues(_id, _ints,		"INT");
	db().columnGetValues(_id, _dbls, _strs, "DBL");
	
	if(true)
	{
		JASPTIMER_START(Column::dbLoadOldIndex look for trouble);
		
		bool					thisCantBeRight = false;
		std::map<int, double>	lookForTrouble; //0.18 messed up some things, and maybe 0.19, make sure we only import logical labels. These messed up things could also be in upgraded jaspfiles...
		
		for(size_t r=0; r<_ints.size() && !thisCantBeRight; r++)
		{			
			if(lookForTrouble.count(_ints[r]))
			{
				if(lookForTrouble.at(_ints[r]) != _dbls[r] && !(std::isnan(_dbls[r]) && std::isnan(lookForTrouble.at(_ints[r]))))
					thisCantBeRight = true;
			}
			else
				lookForTrouble[_ints[r]] = _dbls[r];
		}
		
		JASPTIMER_STOP(Column::dbLoadOldIndex look for trouble);
		
		//Turns out one label is used in conjunction with more than 1 value... That cant be right, so lets throw away all these integers		
		if(thisCantBeRight)
			for(size_t r=0; r<_ints.size(); r++)
				_ints[r] = Label::NO_LABEL;
		else // we should still check if these labels even exist and otherwise clean that up too
		{
			intset existingLabels = db().labelsExisting(_id);
			
			for(size_t r=0; r<_ints.size(); r++)
				if(existingLabels.count(_ints[r]) == 0)
					_ints[r] = Label::NO_LABEL;
		}
	}
	
	if(std::all_of(_ints.begin(), _ints.end(), [](int i){ return i == Label::NO_LABEL || i == EmptyValues::missingValueInteger; }))
	{
		JASPTIMER_START(Column::dbLoadOldIndex remove all labels);
		
		_hasLabels = false;
		_ints.clear();
		labelsClear();
		db().labelsClear(_id);
		
		for(int row=0; row<_strs.size() && row < _dbls.size(); row++)
		{
			//Log::log() << "_strs["<< row << "] == " << _strs[row] << " and  _dbls["<< row << "] == " << _dbls[row]  << std::endl;
			
			double dbl;
			
			if(ColumnUtils::getDoubleValue(_strs[row], dbl, false) && ((std::isnan(dbl) && std::isnan(_dbls[row])) || _dbls[row] == dbl))
				_strs[row] = "";
		}
		
		JASPTIMER_STOP(Column::dbLoadOldIndex remove all labels);
		
		
	}
	else
	{
		JASPTIMER_START(Column::dbLoadOldIndex load all labels);

		
		_hasLabels = true;
		
		db().labelsLoad(this);
		_resetLabelValueMap();
		
		_strs.clear();
		_dbls.clear();
		_markers.clear();
		
		
		bool everythingIsTheSame = true;
		
		for(Label * label : _labels)
			if(label->originalValueAsString(false, true) != label->label(false))
			{
				everythingIsTheSame = false;
				break;
			}
		
		if(everythingIsTheSame)
			labelsToNoLabels(false);
		
		JASPTIMER_STOP(Column::dbLoadOldIndex load all labels);
	}
	
	db().columnSetHasLabels(_id, _hasLabels);
	incRevision();
	
	db().transactionWriteEnd();
}

void Column::dbLoadIndex(int index, bool getValues)
{
	JASPTIMER_SCOPE(Column::dbLoadIndex);

	_id = db().columnIdForIndex(_data->id(), index);
	
	assert(_id != -1);

	dbLoad(_id, getValues);
}

void Column::dbDelete(bool cleanUpRest)
{
	assert(_id != -1);

	labelsClear(false);
	db().columnDelete(_id, cleanUpRest);

	_id = -1;
}

void Column::loadComputedColumnJsonBackwardsCompatibly(const Json::Value & json)
{
	//Columnname is used to find this:
	//_column = DataSetPackage::pkg()->dataSet()->column(json["name"].asString());
	
	const std::string & rCode = json["rCode"].asString();

	setCompColStuff
	(
		json["invalidated"].asBool(),
		computedColumnTypeFromString(json["codeType"].asString()),
		rCode,
		json["error"].asString(),
		json["constructorCode"]
	);
}

void Column::invalidateDependents()
{
	for(Column * col : _data->columns())
		if(col->isComputed() && col->dependsOn(name()))
			col->invalidate();
}


void Column::setNameManually(const QString & name)
{
	QString oldName = nameQ();
	
	if(setNameQ(name))
	{
		emit data()->manualEditMade();
		emit data()->datasetChanged(data()->id(), {}, {}, QMap<QString, QString>({{oldName, name}}), false, false);
		data()->refresh();
	}
}

bool Column::setName(const std::string &name)
{
	JASPTIMER_SCOPE(Column::setName);

	if(_name == name || name.empty())
		return false;

	std::string orgName = _name;
	_name = getUniqueName(name);

	if (orgName == _name) // Special case when the getUniqueName gives back the original name (e.g 2 columns 'test' and 'test 2' and the user rename 'test 2' to 'test')
		return false;

	if(!_title.empty() && (_title == orgName || _title == _name)) 
		setTitle(_name);

	db().columnSetName(_id, _name);
	incRevision();
	
	if(!(data() && data()->modelAnnouncementsDeferred()))
		emit nameChanged();

	if(_batchedLabelDepth == 0 && hasLabelFilter())
		emit labelFilterChanged(); //The filter uses the name

	return true;
}

bool Column::setNameQ(const QString &name)
{
	return setName(fq(name));
}

void Column::setTitle(const std::string &title)
{
	JASPTIMER_SCOPE(Column::setTitle);
	
	if(Column::title() == title)
		return;

	_title = _name != title ? title : "";
	db().columnSetTitle(_id, _title);
	incRevision();
	
	if(!(data() && data()->modelAnnouncementsDeferred()))
		emit titleChanged();
	
	refresh();
	data()->refresh(false);
}

void Column::setTitleQ(const QString &title)
{
	setTitle(fq(title));
}

int Column::displayWidth() const
{
	return _displayWidth;
}

void Column::setDisplayWidth(int width)
{
	//Presentation state: <= 0 means "auto fit". Deliberately no incRevision (that would re-run
	//analyses for a purely visual change) and no undo command; it is persisted straight to the DB.
	width = width > 0 ? width : -1;

	if(_displayWidth == width)
		return;

	_displayWidth = width;

	//Never touch the DB while a batched import is still writing: the other db-writing mutators
	//guard on this, and a syncer-driven setDisplayWidth must not interleave with one.
	if(!_data->writeBatchedToDB())
		db().columnSetDisplayWidth(_id, _displayWidth);

	if(data())
	{
		int columnIndex = data()->getColumnIndex(_name);
		if(columnIndex >= 0)
			emit data()->headerDataChanged(Qt::Orientation::Horizontal, columnIndex, columnIndex);
	}
}

void Column::setDescription(const std::string &description)
{
	JASPTIMER_SCOPE(Column::setDescription);

	if(_description == description)
		return;

	_description = description;
	db().columnSetDescription(_id, _description);
	incRevision();
	
	emit descriptionChanged();

	refresh();
	data()->refresh(false);	
}


void Column::setDescriptionQ(const QString &description)
{
	setDescription(fq(description));
}

const QString Column::currencyCodeQ() const
{
	return tq(_currencyCode);
}

void Column::setCurrencyCode(const std::string &currencyCode)
{
	JASPTIMER_SCOPE(Column::setCurrencyCode);

	if(_currencyCode == currencyCode)
		return;

	_currencyCode = currencyCode;
	db().columnSetCurrencyCode(_id, _currencyCode);
	incRevision();

	if(!(data() && data()->modelAnnouncementsDeferred()))
		emit currencyCodeChanged();

	//Every cell re-renders through the new code (doubleToDisplayString reads _currencyCode at
	//display time) and the rendered strings change shape, so re-measure the widths exactly like
	//a type flip does (see setType).
	_recomputeWidthCaches();

	refresh();
	data()->refresh(false);

	//Announce the change on the model the dataviewer actually reads (DataSet, through the
	//DataSetTableModel proxy): headerDataChanged makes the header re-query its currency glyph
	//and width (DataSetViewBase::modelHeaderDataChanged), datasetChanged refreshes the variable
	//window. Without it the data editor kept rendering the old values until the user scrolled.
	data()->emitColumnChanged(nameQ());
}

void Column::setCurrencyCodeQ(const QString &currencyCode)
{
	setCurrencyCode(fq(currencyCode));
}

void Column::refreshForCurrencyPreferenceChange()
{
	//Every cell re-renders through the preference at display time (doubleToDisplayString reads
	//the column's code, or the default when there is none) and the rendered strings change shape,
	//so re-measure the widths exactly like a type flip does (see setType).
	_recomputeWidthCaches();

	refresh();
	data()->refresh(false);

	//Announce the change on the model the dataviewer actually reads (see setCurrencyCode):
	//headerDataChanged makes the header re-query its glyph and width, datasetChanged refreshes
	//the variable window. Without it the data editor kept rendering the old values until the
	//user scrolled.
	data()->emitColumnChanged(nameQ());
}

const QString Column::timezoneQ() const
{
	return tq(_timeZone);
}

void Column::setTimezone(const std::string &timezone)
{
	JASPTIMER_SCOPE(Column::setTimezone);

	if(_timeZone == timezone)
		return;

	//A typo in an IANA id would silently read as UTC everywhere (see QColumnUtils::timeZoneFor):
	//tell the user once here, rather than letting their wall-clock timestamps shift unnoticed.
	if(!timezone.empty())
		QColumnUtils::timeZoneFor(timezone);	//logs when the id is unknown

	_timeZone = timezone;
	db().columnSetTimezone(_id, _timeZone);
	incRevision();

	if(!(data() && data()->modelAnnouncementsDeferred()))
		emit timezoneChanged();

	//The wall-clock rendering of every datetime cell shifts with the zone (and can change shape,
	//e.g. offsets/minutes), so re-measure the widths like a type flip does (see setType).
	_recomputeWidthCaches();

	refresh();
	data()->refresh(false);

	//Announce the change on the model the dataviewer actually reads (see setCurrencyCode).
	data()->emitColumnChanged(nameQ());
}

void Column::setTimezoneQ(const QString &timezone)
{
	setTimezone(fq(timezone));
}

void Column::setComputeFilter(const std::string &filter)
{
	JASPTIMER_SCOPE(Column::setComputeFilter);

	if(_computeFilter == filter)
		return;

	_computeFilter = filter;
	invalidate();
	db().columnSetComputeFilter(_id, _computeFilter);
	incRevision();
	
	emit computeFilterChanged();

	refresh();
	data()->refresh(false);
}

QString Column::computeFilterQ() const
{
	return tq(computeFilter());
}

void Column::setComputeFilterQ(const QString & filter)
{
	setComputeFilter(fq(filter));
}

void Column::setType(columnType colType)
{
	JASPTIMER_SCOPE(Column::setType);

	bool wasUnknown = _type == columnType::unknown;
	
	if(_type == colType)
		return;
	
	_type = colType;
	db().columnSetType(_id, _type);
	incRevision();
	
	if(!wasUnknown)
	{
		if(data() && data()->modelAnnouncementsDeferred())
		{
			//Defer DataSet::columnTypeChanged until DataSet::endBatchedToDB() (which also updates
			//the encoder and calls Column::refresh() to emit Column::columnTypeChanged()).
			data()->markColumnTypeChanged(nameQ());
		}
		else
		{
			emit columnTypeChanged();
			emit data()->columnTypeChanged(nameQ());

			data()->encoder().updateColumnTypesOnly(data()->getColumnTypesMap());
		}

		invalidate();
	}
	
	//The display strings change shape with the type (a date renders "2024-01-15" where a scale
	//renders "19737"), so the width caches measured as the previous type are stale. Recompute them
	//*before* the refreshes below: the view re-queries the widths on the model resets those emit.
	_recomputeWidthCaches();
	
	refresh();
	data()->refresh(false);
}

bool Column::hasCustomEmptyValues() const
{
	return _emptyValues->hasEmptyValues();
}

void Column::setHasCustomEmptyValues(bool hasCustom)
{
	JASPTIMER_SCOPE(Column::setHasCustomEmptyValues);

	if(hasCustomEmptyValues() == hasCustom)
		return;
	
	_emptyValues->setHasCustomEmptyValues(hasCustom);
	db().columnSetEmptyVals(_id, _emptyValues->toJson().toStyledString());
	
	nonFilteredCountersReset();
	
	incRevision();
	
	refresh();
	data()->refresh(false);
}

bool Column::setCustomEmptyValues(const stringset& customEmptyValues)
{
	JASPTIMER_SCOPE(Column::setCustomEmptyValues);
	
	if (_emptyValues->emptyStrings() == customEmptyValues)
		return false;

	_emptyValues->setEmptyValues(customEmptyValues, _emptyValues->hasEmptyValues());
	db().columnSetEmptyVals(_id, _emptyValues->toJson().toStyledString());

	nonFilteredCountersReset();
	
	incRevision();
	
	refresh();
	data()->refresh(false);
	
	return true;
}

void Column::dbUpdateComputedColumnStuff()
{
	std::string oldError = _error;
	
	db().columnSetComputedInfo(_id, _analysisId, _invalidated, _codeType, _rCode, _error, constructorJsonStr(), _computeFilter);
	incRevision();
	
	if(oldError != _error)
		emit errorChanged();
}

void Column::setInvalidated(bool invalidated)
{
	JASPTIMER_SCOPE(Column::setInvalidated);

	if(_invalidated == invalidated)
		return;
	
	_invalidated = invalidated;
	db().columnSetInvalidated(_id, _invalidated);
	incRevision();
}

void Column::setCodeType(computedColumnType codeType)
{
	JASPTIMER_SCOPE(Column::setCodeType);

	if(codeType == _codeType)
		return;

	if(_codeType == computedColumnType::notComputed)
	{
		_constructorJson = Json::objectValue;
		_constructorJson["formulas"] = Json::arrayValue;
	}

	if(_codeType == computedColumnType::analysisNotComputed && codeType != computedColumnType::analysis)
		_analysisId = -1;

	Log::log() << "Column " << _name << "'s codeType changes from " << computedColumnTypeToString(_codeType) << " to " << computedColumnTypeToString(codeType) << std::endl;
	_codeType	= codeType;
	
	dbUpdateComputedColumnStuff();
	
	emit codeTypeChanged();
	
	refresh();
	data()->refresh(false);
}

bool Column::setConstructorJson(const std::string & constructorJson)
{
	Json::Value parsed;
	//A constructorJson that does not parse must not clear the column's constructor
	//(parsed would be null and wipe the computed column's definition silently).
	if(!Json::Reader().parse(constructorJson, parsed))
	{
		Log::log() << "Column '" << name() << "': constructorJson could not be parsed; keeping the previous constructor." << std::endl;
		return false;
	}

	return setConstructorJson(parsed);
}

bool Column::setConstructorJsonQ(const QString &constructorJson)
{
	return setConstructorJson(fq(constructorJson));
}

void Column::setAutoSortByValue(bool sort)
{
	JASPTIMER_SCOPE(Column::setAutoSortByValue);

	if(sort == _autoSortByValue)
		return;
	
	_autoSortByValue = sort;
	
	db().columnSetAutoSort(_id, _autoSortByValue);
	
	emit autoSortByValueChanged();

	labelsHandleAutoSort();
	
	return;	
}

bool Column::setConstructorJson(const Json::Value &constructorJson)
{
	JASPTIMER_SCOPE(Column::setConstructorJson);
	
	//Log::log() << "setConstructorJson got " << constructorJson.toStyledString() << " and had: " << _constructorJson.toStyledString() << std::endl;

	if(_constructorJson == constructorJson)
		return false;
	
	_constructorJson = constructorJson;

	dbUpdateComputedColumnStuff();
	
	emit constructorJsonChanged();
	
	return true;
}

bool Column::setRCode(const std::string & rCode)
{
	JASPTIMER_SCOPE(Column::setRCodes);

	if(_rCode == rCode)
		return false;
	
	_rCode			= rCode;
	
	findDependencies();
	invalidate();
	
	dbUpdateComputedColumnStuff();
	
	emit rCodeChanged();
	
	checkForDependentColumnsToBeSent(true);
	
	return true;
}

bool Column::setRCodeQ(const QString &rCode)
{
	return setRCode(fq(rCode));
}

bool Column::setError(const std::string & error)
{
	JASPTIMER_SCOPE(Column::setError);

	if(error == _error)
		return false;
	
	_error = error;
	
	dbUpdateComputedColumnStuff();
	
	emit errorChanged();
	
	return true;
}

bool Column::setErrorQ(const QString error)
{
	return setError(fq(error));
}

void Column::setAnalysisId(int analysisId)
{
	JASPTIMER_SCOPE(Column::setAnalysisId);

	if(_analysisId == analysisId)
		return;
	
	_analysisId = analysisId;
	
	dbUpdateComputedColumnStuff();
}

void Column::setIndex(int index)
{
	JASPTIMER_SCOPE(Column::setIndex);

	db().columnSetIndex(id(), index);
	incRevision();
}

bool Column::iShouldBeSentAgain(int ignoreFilterId)
{
	if(!invalidated())
		return false;

	for(Column * col : _data->columns())
		if(col->isComputed() && dependsOn(col->name()) && col->invalidated())
			return false;

	//A chained compute must not run while a filter it reads (its mask, or a column delivered
	//through its slice) is still waiting for its own fresh result: the run would bake the
	//stale mask into the values. The filter's reply re-dispatches the gated compute
	//(Workspace::propagateFilterValidation), exactly like an invalidated input column does.
	//`ignoreFilterId` is a filter being removed right now: it stops counting as pending.
	if(_data->workspace() && !_data->workspace()->computedColumnInputsSettled(this, ignoreFilterId))
		return false;

	return true;
}


void Column::setCompColStuff(bool invalidated, computedColumnType codeType, const std::string &rCode, const std::string &error, const Json::Value &constructorJson)
{
	JASPTIMER_SCOPE(Column::setCompColStuff);

	_invalidated		= invalidated;
	_codeType			= codeType;
	_rCode				= rCode;
	_constructorJson	= constructorJson;
	
	dbUpdateComputedColumnStuff();
}

intset Column::getUniqueLabelValues() const
{
	JASPTIMER_SCOPE(Column::getUniqueLabelValues);
	intset vals;

	for(const Label * label : _labels)
		vals.insert(label->intsId());
	
	return vals;
}

void Column::_convertVectorIntToDouble(intvec & intValues, doublevec & doubleValues)
{
	JASPTIMER_SCOPE(Column::_convertVectorIntToDouble);

	doubleValues.clear();
	for (int intValue : intValues)
		doubleValues.push_back(intValue == EmptyValues::missingValueInteger ? EmptyValues::missingValueDouble : double(intValue));
}

columnTypeChangeResult Column::changeType(columnType colType)
{
	JASPTIMER_SCOPE(Column::changeType);
	
	if(!isComputed())
	{
		//Storage design v2: the cells are self-describing, so a type change is a pure metadata
		//flip - values, markers and per-type metadata (currencyCode/timezone) are left alone and
		//everything is interpreted at read (display through getValue, R through dataAsRDoubles).
		//A computed column keeps its recompute path below.
		setType(colType);
		return columnTypeChangeResult::changed;
		
	}
	else
	{
		if(codeType() == computedColumnType::analysis)
			return columnTypeChangeResult::generatedFromAnalysis;

		setDefaultValues(colType);
		invalidate();
		return columnTypeChangeResult::changed;	
	}
}

///Storage v2 ("Interpretation (display & delivery — one converter)"): what a stored
///cell means when the column is read as `asType`. The cell's marker declares its unit; unmarked
///(Plain) doubles take the requested type's default unit (date -> days, datetime -> seconds).
///Cross-unit marked cells convert in the column's timezone (empty = UTC): `##days##` under a
///datetime column reads as midnight-that-day, `#seconds#` under a date column truncates to a
///calendar date - nothing is ever rewritten.
double Column::_interpretCellAsType(double number, ValueMarker marker, columnType asType) const
{
	if(std::isnan(number) || marker == ValueMarker::Plain)
		return number;

	if(asType == columnType::datetime && marker == ValueMarker::Days)
	{
		//date = days since 1970-01-01 -> datetime = seconds since 1970-01-01 UTC: the day becomes
		//midnight *in the column's timezone*, so 2024-01-15 in Europe/Amsterdam lands on
		//2024-01-14T23:00Z.
		const QTimeZone zone = QColumnUtils::timeZoneFor(_timeZone);
		const QDateTime midnight(QDate(1970, 1, 1).addDays(int(std::llround(number))), QTime(0, 0), zone);
		return midnight.isValid() ? double(midnight.toSecsSinceEpoch()) : EmptyValues::missingValueDouble;
	}

	if(asType == columnType::date && marker == ValueMarker::Seconds)
	{
		//datetime = seconds since 1970-01-01 UTC -> date = days since 1970-01-01: the timestamp is
		//shifted into the column's timezone *first* and truncated there, so 2024-01-16T00:30 in
		//Europe/Amsterdam (23:30 UTC on the 15th) becomes the 16th.
		const QTimeZone zone = QColumnUtils::timeZoneFor(_timeZone);
		const QDateTime stamp = QDateTime::fromSecsSinceEpoch(int64_t(std::floor(number)), zone);
		return stamp.isValid() ? double(stamp.date().toJulianDay() - 2440588) : EmptyValues::missingValueDouble;
	}

	return number;	//marker and target agree (or the target has no unit): nothing to convert
}

bool Column::_parseStoredStringForType(const std::string & raw, columnType newType, double & parsed, ColumnUtils::toDoubleF readNumbersAs) const
{
	JASPTIMER_SCOPE(Column::_parseStoredStringForType);
	switch(newType)
	{
	case columnType::currency:	return ColumnUtils::getCurrencyValue(raw, _currencyCode, parsed, readNumbersAs);
	case columnType::date:		return ColumnUtils::getDateValue(raw, parsed, false, _timeZone);
	case columnType::datetime:	return ColumnUtils::getDateValue(raw, parsed, true,  _timeZone);
	default:					return false;
	}
}
void Column::setDefaultValues(enum columnType columnType, bool emitSignals)
{
	JASPTIMER_SCOPE(Column::setDefaultValues);

	if(columnType != columnType::unknown)
		setType(columnType);
	
	for(size_t i=0; i<rowCount(); i++)
		if(_hasLabels)		setValue(i, EmptyValues::missingValueInteger,		false);
	else					setValue(i, EmptyValues::missingValueDouble,	"", false);
	
	labelsClear();
	
	dbUpdateValues();
	
	if(emitSignals)
		data()->emitColumnChanged(nameQ());
}

void Column::setDropLevels(dropLevelsType dropEm)
{
	JASPTIMER_SCOPE(Column::setDropLevels);
	
	if(_dropLevels == dropEm)
		return;
	
	_dropLevels = dropEm;
	
	db().columnSetDropLevels(_id, static_cast<int>(_dropLevels));
	
	incRevision();
	
	refresh();
	data()->refresh(false);
	
	for(Filter * f : data()->filters())
	{
		emit data()->refreshAllAnalyses(f);
		emit data()->refreshAllCompCols(f);
	}
}

void Column::dbUpdateValues()
{
	if(!_data->writeBatchedToDB())
	{
		if(_hasLabels)
			db().columnSetValues(_id, _ints);
		else
			db().columnSetValues(_id, _dbls, _strs, _markers);
	}
	
	incRevision();
}

columnType Column::resetValues(int thresholdScale)
{
	//The currency/date/datetime family stores canonical numbers and renders them per type: a
	//re-sniff of the display strings could only demote them (formatted dates would read back as
	//text), so "reset variable types" leaves these as they are.
	if(columnTypeIsNumeric(_type) && _type != columnType::scale)
		return _type;

	return setValues(valuesAsStrings(), labelsAsStrings(), thresholdScale);
}

stringset Column::mergeOldMissingDataMap(const Json::Value &missingData)
{
	stringset foundEmpty;
	
	std::map<std::string, Label*> displayToLabel; //Keep track of which labels we added because only those could possibly be derived from missingDataMap
	for(size_t r=0;	r<_ints.size(); r++)
	{
		const std::string row = std::to_string(r);
		if(missingData.isMember(row))
		{
					double			dbl				= EmptyValues::missingValueDouble;
			const	std::string &	displayValue	= missingData[row].asString();
									foundEmpty		. insert(displayValue);
					bool			isDbl			= ColumnUtils::getDoubleValue(	displayValue,	dbl);
					Label		*	label			= displayToLabel.count(displayValue)										
													? displayToLabel.at(displayValue)											// Get previously created label, or:
													: displayToLabel[displayValue]	= isDbl										// Be careful, we add something to the map and use the returnvalue from the assignment to also get it into `label`
																					? nullptr									// Numbers dont need a label
																					: labelByIntsId(labelsAdd(displayValue));	// And here we do, because where else are we going to store that string?
									_ints[r]		= label ? label->intsId() : -1;
		}
	}
	
	foundEmpty.erase(""); //So for some currently inscrutable reason empty strings were also stored in the missing data map... Remove any occurences.
	
	return foundEmpty;
}

columnType Column::setValues(const stringvec & values, const stringvec & labels, int thresholdScale, bool * aChange, bool useLocale, bool determineWhetherOneWantsLabels)
{
	assert(values.size() == labels.size() || labels.size() == 0);
	
	return setValues(
				values.size(),
				[&values](size_t r){return values[r];},
				[&labels](size_t r){return r < labels.size() ? labels[r] : "";},
				thresholdScale,
				aChange,
				useLocale,
				determineWhetherOneWantsLabels
				);
}
				
columnType Column::setValues(size_t rows, const std::function<std::string(size_t)> valueLookup, const std::function<std::string(size_t)> labelLookup, int thresholdScale, bool * aChange, bool useLocale, bool determineWhetherOneWantsLabels, columnType parseAsType, ColumnUtils::toDoubleF readNumbersAs)
{
	JASPTIMER_SCOPE(Column::setValues);

	if(aChange && rowCount() != rows)
		(*aChange) = true;

	size_t prevSize = rowCount();
	
	bool	onlyDoubles = true, 
			onlyInts	= true;
	
	//Weve already made sure we have only 1 label per value and display combo, because otherwise this will get too complicated

	intset	ints;  // to suggest whether this is a scalar or not we need to know whether we have more than threshold ints or not.
	int		tmpInt;
	double	tmpDbl;
	
	
	bool allTheSame = true;
	
	if(determineWhetherOneWantsLabels)
	{
		//Should we have labels?
		for(int r=0; r<rows && allTheSame; r++)
			if(valueLookup(r) != labelLookup(r) && labelLookup(r) != "")
				allTheSame = false;
	}
	else
	{
		allTheSame = !_hasLabels;	
	}
	
	if(allTheSame)
	{
		setHasLabels(false);
		_hasShadows = false;
		_maxWidthValue = 0;
		_maxWidthLabel = 0;
		_maxWidthUnlabelledShadow = -1;
		
		_dbls.resize(rows);
		_strs.resize(rows);
		_markers.resize(rows);	//value-initialized -> Plain; the reset below keeps it that way for the new rows
		
		for(size_t resetRow=prevSize; resetRow<_ints.size(); resetRow++)
		{
			_dbls[resetRow]	= EmptyValues::missingValueDouble;
			_strs[resetRow] = "";
		}
	
		JASPTIMER_RESUME(Column::setValues call setValue and count integers);

		for(size_t i=0; i<rows; i++)
		{
			std::string	valueStr = valueLookup(i);
			double		valueDbl = EmptyValues::missingValueDouble;
			bool		isDouble = ColumnUtils::getDoubleValue(valueStr, valueDbl, useLocale); //useLocale is false whenever the values are not written the way the interface writes numbers but the way C does (R, the database, a csv with a locale of its own)

			//The import hands raw file text: a column that is (or declares itself) currency/date/
			//datetime parses its strings the way the column reads them - the same engine a user
			//edit goes through - so import, sync and edits all interpret identically, and a later
			//type change never needs a reconvert (the strings simply read differently).
			if(!isDouble && parseAsType != columnType::unknown && parseAsType != columnType::scale)
			{
				double	typeValue = EmptyValues::missingValueDouble;
				if(_parseStoredStringForType(valueStr, parseAsType, typeValue, readNumbersAs) && !isEmptyValue(typeValue))
				{
					valueDbl	= typeValue;
					isDouble	= true;
				}
			}

			//The width is that of the value as the data shows it, and a number written the way C does is shown written differently
			auto width = stringUtils::approximateVisualLength(isDouble && !useLocale ? doubleToDisplayString(valueDbl) : valueStr);

			//A type-aware parse converted this row: the display renders through the type (with
			//seconds and separators), which can be wider than the raw file text was - and a later
			//sync (same type: setType early-returns) does not re-measure
			if(isDouble && parseAsType != columnType::unknown && parseAsType != columnType::scale && !isEmptyValue(valueDbl))
				width = std::max(width, stringUtils::approximateVisualLength(doubleToDisplayString(valueDbl, true, true, true, parseAsType)));

			_maxWidthValue = std::max(_maxWidthValue, int(width));

			bool rowChanged = setValue(i, valueDbl, isDouble ? "" : valueStr, false);
			if(rowChanged && aChange)
				(*aChange) = true;
					
			if(!isDouble)
			{
				if(!isEmptyValue(valueStr))
				{
					onlyInts	= false;
					onlyDoubles = false;
				}
			}
			else if(!isEmptyValue(valueDbl))
			{
				if(doubleToDisplayString(valueDbl) == doubleToDisplayString(double(int(valueDbl))) && int(valueDbl) != EmptyValues::missingValueInteger)
					ints.insert(int(valueDbl));
				else
					onlyInts = false;
			}
		}

		_maxWidthLabel = _maxWidthValue;
	}
	else
	{
		setHasLabels(true);
		
		_ints.resize(rows);
		
		for(size_t resetRow=prevSize; resetRow<_ints.size(); resetRow++)
			_ints[resetRow]	= EmptyValues::missingValueInteger;

		JASPTIMER_RESUME(Column::setValues call setValue and count integers);
		
		for(size_t i=0; i<rows; i++)
		{
			const std::string	value = valueLookup(i),
								label = labelLookup(i);

			if(setValue(i, value, label, false, useLocale) && aChange)
				(*aChange) = true;					
			if(value != "" || label != "")
			{
				if(ColumnUtils::getIntValue(value, tmpInt))
					ints.insert(tmpInt);
				else if(!isEmptyValue(value))
					onlyInts = false;
				
				if(!ColumnUtils::getDoubleValue(value, tmpDbl, useLocale) && !isEmptyValue(value))
					onlyDoubles = false;
			}
		}
		
		if(labelsRemoveOrphans() && aChange)
			(*aChange) = true;
		
		JASPTIMER_STOP(Column::setValues call setValue and count integers);
	}
	
	dbUpdateValues();

	//Now determine what the most logical columntype would be given the current values AND empty values!
	//The outer condition already restricts to ints.size() <= thresholdScale, so the previous trailing
	//'return scale' inside this block was unreachable; columns with more distinct ints fall through to
	//the onlyDoubles->scale branch below anyway. Keep nominal(2)/ordinal(<=threshold) here explicitly.
	if(onlyInts && ints.size() <= thresholdScale && ints.size() > 0)
	{
		if(ints.size() == 2)				return columnType::nominal;
		return columnType::ordinal;
	}
	
	if(onlyDoubles)
		return columnType::scale;
	
	
	//So not everything was an int or a dbl so lets go through the current ints, count total labels and determine whether it might be nominal or ordinal
	std::set<Label*> labelsNonNA;
	
	JASPTIMER_RESUME(Column::setValues count labels);
	
	for(size_t i=0; i<_ints.size(); i++)
	{
		int value = _ints[i];

		Label * label = labelByIntsId(value);
		
		if(label && !label->isEmptyValue())
			labelsNonNA.insert(label);
	}
	
	JASPTIMER_STOP(Column::setValues count labels);
	
	size_t howManyLabelLike = labelsNonNA.size();

	if(howManyLabelLike <= 2 || howManyLabelLike > thresholdScale)
		return columnType::nominal;
	
	
	return columnType::ordinal;
}

bool Column::setDescriptions(strstrmap labelToDescriptionMap)
{
	JASPTIMER_SCOPE(Column::setDescriptions);
	
	bool anyChange = false;
	
	for(const auto & labelDesc : labelToDescriptionMap)
	{
		Label * label = labelByDisplay(labelDesc.first);
		
		if(label)
		{
			anyChange = label->setDescription(labelDesc.second) || anyChange;
			continue;
		}
		
		if(labelDesc.first == labelDesc.second) //If we have no label but the map doesnt make any changes then ignore it
			continue;
		
		//Maybe it looks like a double? Then we should probably change add a double?
		double doubleValue = EmptyValues::missingValueDouble;
		if(ColumnUtils::getDoubleValue(labelDesc.first, doubleValue) && !std::isnan(doubleValue))
		{
			//Lets create a label
			int labelValue = labelsAdd(labelDesc.first, labelDesc.second, doubleValue);
			
			anyChange = true;
			
			//Now we need to make sure that the _ints category points to the label
			for(size_t row=0; row<_ints.size(); row++)
				if(Utils::isEqual(_dbls[row], doubleValue))
				{
					if(_ints[row] != Label::NO_LABEL && _ints[row] != labelValue)
						Log::log() << "Column(" << name() << ")::setDescriptions(...)\n" << "_ints[" << row << "] != Label::NO_LABEL && _ints[" << row << "] != labelValue (" << labelValue << ")" << std::endl;
					_ints[row] = labelValue;
				}
		}
	}
	
	return anyChange;
}

bool Column::overwriteDataAndType(stringvec colData, columnType colType, bool computed)
{
	JASPTIMER_SCOPE(Column::overwriteDataAndType);
	
Filter * shown = data()->shownFilter();
	assert(shown && shown->name() == computeFilter());

	//The values R hands back are in the order its read delivered them. Computed-column results
	//come from the unsorted compute environment: raw mask order, which is the scatter below
	//does. A column written by an ANALYSIS (computed == false) was read through the shown
	//filter's SortedData: its delivery order - mask AND sort. That order is resolved BEFORE the
	//first mutation here: the write bumps the revisions, and with them the very order we need
	//to scatter by. The CREATING accessor on purpose: even if this process never did a sorted
	//read (so no SortedData exists yet), writing positionally under an active sort would
	//silently scramble the values over the rows.
	intvec deliveryOrder;
	if(!computed && !shown->sortColumn().empty())
		if(SortedData * sorted = shown->sortedData())
			deliveryOrder = sorted->deliveryRows();

	boolvec		fallbackFilter;
	const boolvec * filtered = nullptr;
	if(shown)
		filtered = &shown->filtered();
	else
	{
		//If shownFilter is unexpectedly null (e.g. during teardown) fall back to treating all rows as
		//unfiltered rather than dereferencing null. Materialize the fallback as a real vector so no
		//reference dangles once the temporary it used to point at went out of scope.
		fallbackFilter = boolvec(static_cast<size_t>(rowCount()), true);
		filtered = &fallbackFilter;
	}

	//Mirror the gates rbridge_readDataSetImpl applies when it decides to serve the sorted order:
	//the mask must match the row count and the delivery order must fill exactly the row count the
	//read's buffers were sized for. When the mask lags the dataset (rows added, the filter reply
	//not in yet) the read fell back to the raw unfiltered order - scattering colData over the
	//sorted delivery order would assign values to the wrong rows and wipe the rows beyond it
	//(and the mask path would do the same through the stale mask). In that state the values must
	//be written back positionally, one per raw row, exactly as they were delivered.
	const size_t	rowsCount			= size_t(data()->rowCount());
	const bool		maskMatchesRows		= filtered->size() == rowsCount;
	const size_t	filteredRowCount	= maskMatchesRows && shown ? size_t(shown->filteredRowCount()) : rowsCount;
	const bool		useDeliveryOrder	= maskMatchesRows
										&& !deliveryOrder.empty()
										&& deliveryOrder.size() == filteredRowCount;

	stringvec		newData;

	if(useDeliveryOrder)
	{
		//Unscramble: delivered position i holds the value for raw row deliveryOrder[i]; the rows
		//the filter does not accept keep their empty value.
		newData	. assign(rowsCount, "");

		const size_t shared = std::min(deliveryOrder.size(), colData.size());

		for(size_t i = 0; i < shared; i++)
			newData[deliveryOrder[i]] = colData[i];
	}
	else if(maskMatchesRows)
	{
		newData	. reserve(filtered->size());

		for(size_t iFilter=0, iData=0; iFilter < filtered->size() && iData < colData.size(); iFilter++)
			newData.push_back((*filtered)[iFilter] ? colData[iData++] : "");
	}
	else
	{
		//Lagging mask: the read served all rows in storage order, so write them back in storage
		//order too (positionally); the resize below pads/trims to the row count as before.
		newData = std::move(colData);
	}

	colData = newData;
	
	Log::log() << "Column " << _name << " overwriteDataAndType(" << colData.size() << " rows of data, "<<columnTypeToString(colType)<<", bool computed=" << (computed ? "true" : "false") << ")" << std::endl;
	
	//Now to make sure that the colData is neither bigger nor smaller than the dataset:
	colData.resize(data()->rowCount()); //Either add blanks rows add end or drop superfluous data
	
	//Computed columns of the new numeric-like types sink their values through the scale setter
	//(storage is doubles), which arrives here as colType == scale. The column's own richer type
	//(currency/date/datetime) must survive that: it stays what it is, the values land as the
	//canonical doubles they already are.
	if(computed && colType == columnType::scale && columnTypeIsNumeric(_type) && _type != columnType::scale)
		colType = _type;
	
	//The strings-only write path (as.character + reparse): for the new types the engine may deliver
	//ISO dates or amounts instead of canonical doubles, so those strings are parsed with the shared
	//engine right here. Unparseable values become empty -> missing below.
	if(colType == columnType::currency || colType == columnType::date || colType == columnType::datetime)
		for(std::string & value : colData)
		{
			double parsed = EmptyValues::missingValueDouble;
			
			if(value.empty() || ColumnUtils::getDoubleValue(value, parsed, false))
				continue; //empty or already a canonical number
			
			const bool ok = colType == columnType::currency	?	ColumnUtils::getCurrencyValue(value, _currencyCode, parsed)
								:									ColumnUtils::getDateValue(value, parsed, colType == columnType::datetime, _timeZone);
			
			value = ok ? ColumnUtils::doubleToStringMaxPrec(parsed, false) : "";
		}
	
	bool			changes		= _type != colType,
					toScale		= columnTypeIsNumeric(colType);
	stringvec		otherData	= colData,
				&	values		= toScale  ? colData : otherData,
				&	labels		= !toScale ? colData : otherData;
	
	
	if(_hasLabels)
	{
		
		// If we are going to allow users to edit things it would be nice if we didnt just throw it away so rough
		// See: https://github.com/jasp-stats/INTERNAL-jasp/issues/2680
		// All we have to do is find the value/label per label/value given depending on the selected columnType
		
		strstrmap											replacePerKey;
		std::function<std::string(const std::string &)>		getOther		= [&](const std::string & in) 
		{ 
			if(!replacePerKey.count(in))
			{
				Label * tmp = toScale ? labelByValue(in) : labelByDisplay(in); 
				replacePerKey[in] = !tmp ? in : toScale ? tmp->label() : tmp->originalValueAsString();
			}
			
			return replacePerKey.at(in);
		};
		
		for(size_t i=0; i<colData.size(); i++)
			otherData[i] = getOther(colData[i]);
		
		// overwriteDataAndType is called only by the Engine, when R computes some values for a column (computed columns)
		// In this case, the locale used is just UTF-8/C, so the locale chosen by the user should not be used to convert the values.
		beginBatchedLabelsDB();
		setValues(values, labels, 0, &changes, false);
		nonFilteredCountersReset();
		labelsHandleAutoSort();
		endBatchedLabelsDB();
	}
	else // no labels
	{
		setValues(colData, colData, 0, &changes, false);
	}
	
	if(computed && _codeType == computedColumnType::analysisNotComputed && _analysisId != -1)
		setCodeType(computedColumnType::analysis);
	setType(colType);
	
	return changes;
}

void Column::_dbUpdateLabelOrder(bool noIncRevisionWhenBatchedPlease)
{
	JASPTIMER_SCOPE(Column::_dbUpdateLabelOrder);
	
	if(batchedLabelDepth())
	{
		if(!noIncRevisionWhenBatchedPlease)
			incRevision();
		return;
	}
	
	db().labelsSetOrder(_updateNonEmptyIndexesAndLabelOrder());
	
	incRevision();
}

void Column::_sortLabelsByOrder()
{
	std::sort(_labels.begin(), _labels.end(), [](const Label * l, const Label * r) { return l->order() < r->order(); });
}

void Column::labelsClear(bool doIncRevision)
{
	bool hadLabels = _labels.size() > 0;
	for (Label* label : _labels)
		delete label;
	
	if(hadLabels)
		db().labelsClear(_id);
	
	_labelNonEmptyIndexByLabel.clear();
	_labelByNonEmptyIndex.clear();
	_labelByIntsIdMap.clear();
	_labelsByDisplay.clear();
	_labelsByValue.clear();
	_labelByValDis.clear();
	_labels.clear();
	
	_maxWidthLabel	= -1;
	_maxWidthValue	= -1;
	_maxWidthUnlabelledShadow = -1;
	_hasShadows		= false;
	
	_highestIntsId = 0;
	
	if(doIncRevision)
		incRevision();
}


void Column::_resetLabelValueMap()
{

	_labelByIntsIdMap.clear();
	_labelByValDis.clear();
	_labelsByValue.clear();
	_labelsByDisplay.clear();
	
	_maxWidthLabel	= -1;
	_maxWidthValue	= -1;
	_maxWidthUnlabelledShadow = -1;
	_hasShadows		= false;
	
	_highestIntsId = 0;
	
	for(Label * label : _labels)
		_labelMapIt(label);
}


void Column::beginBatchedLabelsDB()
{
	if(_batchedLabelDepth++ == 0)
		_labelFilterBeforeBatch = hasLabelFilter() ? generateLabelFilter() : "";
}

void Column::endBatchedLabelsDB(bool wasWritingBatch)
{
	JASPTIMER_SCOPE(Column::endBatchedLabelsDB);
	
	assert(_batchedLabelDepth > 0);
	_batchedLabelDepth--;
	
	_updateNonEmptyIndexesAndLabelOrder();
	
	if(_batchedLabelDepth == 0)
	{
		if(wasWritingBatch)
		{
			db().labelsWrite(this);
			incRevision(); //Should trigger reload at engine end

			if(_labelFilterBeforeBatch != (hasLabelFilter() ? generateLabelFilter() : ""))
				emit labelFilterChanged();
		}
	}	
}

intintmap Column::_updateNonEmptyIndexesAndLabelOrder()
{
	//Set label non empty stuff based the inherent order in _labels
	_labelNonEmptyIndexByLabel	.clear();
	_labelByNonEmptyIndex		.clear();

	intintmap	orderPerDbIds;
	size_t		nonEmptyIndex	= 0;
				_highestIntsId	= 0;
				
	for(size_t i=0; i<_labels.size(); i++)
	{
		_labels[i]->setOrder(i);
		
		orderPerDbIds[_labels[i]->dbId()] = i;

		_highestIntsId = std::max(_highestIntsId, _labels[i]->intsId());
		
		if(!_labels[i]->isEmptyValue())
		{
			_labelNonEmptyIndexByLabel[_labels[i]]	= nonEmptyIndex;
			_labelByNonEmptyIndex[nonEmptyIndex]	= _labels[i];
			nonEmptyIndex++;
		}
	}
	
	return orderPerDbIds;
}

int Column::labelsAdd(int display)
{
	return labelsAdd(std::to_string(display));
}

int Column::labelsAdd(double display)
{
	return labelsAdd(doubleToDisplayString(display, false, true));
}

int Column::labelsAdd(const std::string &display)
{
	return labelsAdd(display, display);
}

int Column::labelsAdd(const std::string &display, const std::string &value)
{

	JASPTIMER_SCOPE(Column::labelsAdd displaystring);

	if(display == "")
		return EmptyValues::missingValueInteger;
	
	int		anInt;
	double	aDouble;
	
	Json::Value original = value;
	
	if		(ColumnUtils::getIntValue(		value, anInt))		original = anInt;
	else if	(ColumnUtils::getDoubleValue(	value, aDouble))	original = aDouble;

	return labelsAdd(display, "", original);
}

int Column::labelsAdd(const std::string & display, const std::string & description, const Json::Value & originalValue)
{
	JASPTIMER_SCOPE(Column::labelsAdd 3 args);
	
	std::string oriString			= Label::originalValueAsString(this, originalValue),
				displayProcessed	= Label::processLabel(display, oriString);
	auto		valDisplay			= std::make_pair(oriString, displayProcessed);

	if(_labelByValDis.count(valDisplay))
		return _labelByValDis.at(valDisplay)->intsId();

	return labelsAdd(++_highestIntsId, display, true, description, originalValue);
}

int Column::_labelMapIt(Label * label)
{
	_labelByIntsIdMap	[ label->intsId()				] =			label;
	_labelsByDisplay	[ label->label()				].insert(	label);
	_labelByValDis		[ label->origValDisplay()		] =			label;
	_labelsByValue		[ label->originalValueAsString()].insert(	label);
	
	label->rememberCurrentOrigValDisplay(); 

	_highestIntsId = std::max(_highestIntsId, label->intsId());
	_maxWidthValue = std::max(_maxWidthValue, int(stringUtils::approximateVisualLength(label->originalValueAsString(true, false))));
	_maxWidthLabel = std::max(_maxWidthLabel, int(stringUtils::approximateVisualLength(label->label())));

	if(label->originalValueAsString() != label->label() && !label->isEmptyValue())
		_hasShadows = true;
		
	return label->intsId();
}

int Column::labelsAdd(int value, const std::string & display, bool filterAllows, const std::string & description, const Json::Value & originalValue, int order, int id, std::optional<ValueMarker> marker)
{
	JASPTIMER_SCOPE(Column::labelsAdd lotsa arg);

	std::string oriString			= Label::originalValueAsString(this, originalValue),
				displayProcessed	= Label::processLabel(display, oriString);
	auto		valDisplay			= std::make_pair(oriString, displayProcessed);

	if(_labelByValDis.count(valDisplay))
		return _labelByValDis.at(valDisplay)->intsId();

	//Storage v2: a numeric original carries the column's unit as of its creation (text originals
	//keep Plain and parse lazily at read). Deserialize paths hand in the persisted marker instead.
	double originalDouble = EmptyValues::missingValueDouble;
	ColumnUtils::getDoubleValue(oriString, originalDouble);
	const ValueMarker markerValue = marker ? *marker : (std::isnan(originalDouble) ? ValueMarker::Plain : _defaultMarkerForType());

	Label * label = new Label(this, display, value, filterAllows, description, originalValue, order, id, markerValue);
	_labels.push_back(label);
	_labelMapIt(label);

	if(_batchedLabelDepth == 0 && hasLabelFilter()) //A batch tells it once, when all labels are there
		emit labelFilterChanged();
	
	return label->intsId();
}

void Column::labelsRemove(int labelIndex)
{
	assert(_hasLabels);
	
	if(_labels.size() > labelIndex)
	{
		Label * label = _labels[labelIndex];
		
		int intsId = label->intsId();
		
		labelsRemoveByIntsId({intsId}, false);
		
		for(size_t i=0; i<_ints.size(); i++)
			if(_ints[i] == intsId)
				_ints[i] = EmptyValues::missingValueInteger;
	}
	
	db().columnSetValues(_id, _ints);
	nonFilteredCountersReset();
	_dbUpdateLabelOrder();
	
	incRevision();
}

int Column::labelsSet(int labelIndex, int value, const std::string &display, bool filterAllows, const std::string &description, const Json::Value &originalValue, int order, int id, ValueMarker marker)
{
	JASPTIMER_SCOPE(Column::labelsSet);
	assert(_hasLabels);

	Label * label = nullptr;
	if(_labels.size() > labelIndex)
	{
		label = _labels[labelIndex];
		label->setInformation(this, id, order, display, value, filterAllows, description, originalValue, marker);
	}
	else
	{
		if(id == -1)
			Log::log() << "This functions expects a label to be set from the DB, so why is dbId -1?" << std::endl;

		if(_labels.size() < labelIndex+1)
			_labels			. resize(labelIndex+1);

		_labels[labelIndex]	= new Label(this, display, value, filterAllows, description, originalValue, order, id, marker);
		label				= _labels[labelIndex];
	}

	assert(label);

	return _labelMapIt(label);
}

void Column::labelsRemoveByIntsId(std::set<int> valuesToRemove, bool updateOrder)
{
	if (valuesToRemove.empty()) return;
	assert(_hasLabels);

	JASPTIMER_SCOPE(Column::labelsRemoveByIntsId);

	const std::string labelFilterBefore = hasLabelFilter() ? generateLabelFilter() : "";

	_labels.erase(
		std::remove_if(
			_labels.begin(),
			_labels.end(),
			[&](Label * label) {
				if(std::find(valuesToRemove.begin(), valuesToRemove.end(), label->intsId()) != valuesToRemove.end())
				{
					_labelByIntsIdMap.erase(label->intsId());
					
					auto valDis = label->origValDisplay();
					if(_labelByValDis.count(valDis) && _labelByValDis.at(valDis) == label)
						_labelByValDis.erase(valDis);
						
					if(_labelsByValue.count(valDis.first))
						_labelsByValue.at(valDis.first).erase(label);
					
					if(_labelsByDisplay.count(valDis.second))
						_labelsByDisplay.at(valDis.second).erase(label);
						
					label->dbDelete();
					delete label;
					return true;
				}
				return false;
			}),
			_labels.end());

	if(updateOrder)
		_dbUpdateLabelOrder();

	if(_batchedLabelDepth == 0 && labelFilterBefore != (hasLabelFilter() ? generateLabelFilter() : "")) //A batch tells it once, at the end
		emit labelFilterChanged();
}

void Column::labelsShrinkOnlyToSize(size_t newSize)
{
	assert(_hasLabels);
	
	for(size_t i=newSize; i<_labels.size(); i++)
		delete _labels[i];
	
	if(newSize < _labels.size())
		_labels.resize(newSize);

	_resetLabelValueMap();
}

int Column::nonFilteredNumericsCount()
{
	if (_nonFilteredNumericsCount == -1)
	{
		JASPTIMER_SCOPE(Column::nonFilteredNumericsCount);
		
		doubleset numerics;

		for(size_t r=0; r<_data->rowCount(); r++)
		{
			if(_hasLabels)
			{
				Label * l = labelByIntsId(_ints[r]);
				
				if(_data->getRowFilter(r) && l && !l->isEmptyValue())
					numerics.insert(l->originalValueAsDouble());
			}
			else
				if(_data->getRowFilter(r) && !isEmptyValue(_dbls[r]))
					numerics.insert(_dbls[r]);
		}

		if(_hasLabels && !shouldDropLevels())
			for(Label * label : _labels)
				if(!std::isnan(label->originalValueAsDouble()) && !label->isEmptyValue()) //This was originally just a emptyValue check, but why would we want the empty values in particular?
					numerics.insert(label->originalValueAsDouble());

		_nonFilteredNumericsCount = numerics.size();
	}

	return _nonFilteredNumericsCount;
}

int Column::nonFilteredNumericsCount() const
{
#ifdef JASP_DEBUG
	if(_nonFilteredNumericsCount == -1)
		throw std::runtime_error("nonFilteredNumericsCount() const was not initialized");
#endif
	
	return _nonFilteredNumericsCount;
}

const stringvec & Column::nonFilteredLevels() const
{
	return _nonFilteredLevels;
}
 
const stringvec & Column::nonFilteredLevels() 
{
	if (_nonFilteredLevels.empty())
	{
		JASPTIMER_SCOPE(Column::nonFilteredLevels);
		if(_hasLabels)
		{
			stringset 	levels;
			intset		collected;
	
			for(size_t r=0; r<data()->rowCount(); r++)
				if(data()->getRowFilter(r))
					if(_ints[r] != Label::NO_LABEL)
					{
						if(!collected.count(_ints[r]))
						{
							Label * label = labelByIntsId(_ints[r]);
							if(label && !label->isEmptyValue())
								levels.insert(label->label());
							
							collected.insert(_ints[r]);
						}
					}
	
			if(!shouldDropLevels())
				for(Label * label : _labels)
					levels.insert(label->label());
	
			// Use the right label order
			for(Label * label : _labels)
				if (levels.count(label->label()))
					_nonFilteredLevels.push_back(label->label());
		}
		else
		{
			intvec intVals;
			const Filter * shownFilter = data()->shownFilter();
			if(shownFilter)
				_nonFilteredLevels = dataAsRLevels(intVals, shownFilter->filtered());
			else //No shown filter (teardown): treat every row as unfiltered, bound to a real vector.
				_nonFilteredLevels = dataAsRLevels(intVals, boolvec(static_cast<size_t>(data()->rowCount()), true));
		}
	}

	return _nonFilteredLevels;
}
 

void Column::nonFilteredCountersReset(bool updateLabelIndexes)
{
	_nonFilteredLevels.clear();
	_nonFilteredNumericsCount = -1;
	
	if(updateLabelIndexes)
		_updateNonEmptyIndexesAndLabelOrder();
}

int Column::labelIndexNonEmpty(Label *label) const
{			
	return !_labelNonEmptyIndexByLabel.count(label) ? -1 : _labelNonEmptyIndexByLabel.at(label);
}

Label * Column::labelByIndexNonEmpty(int index) const
{
	return !_labelByNonEmptyIndex.count(index) ? nullptr : _labelByNonEmptyIndex.at(index);
}


size_t Column::labelsNonEmptyCount() const
{
	return _labelNonEmptyIndexByLabel.size();
}

std::string Column::_getLabelDisplayStringByValue(int key, bool ignoreEmptyValue) const
{
	if (key == EmptyValues::missingValueInteger)
		return EmptyValues::displayString();
	
	if(_labelByIntsIdMap.count(key))
	{
		return	ignoreEmptyValue 
			?	_labelByIntsIdMap.at(key)->label()
			:	_labelByIntsIdMap.at(key)->labelDisplay();
	}

	return std::to_string(key);
}

std::string Column::getDisplay(size_t row, bool fancyEmptyValue, bool sepas) const
{
	//Note: for a scale column without labels getValue is computed exactly once here.
	return columnTypeIsNumeric(_type)
		?	getValue(row, fancyEmptyValue, false, sepas)
		:	getLabel(row, fancyEmptyValue, false, sepas);
}

intvec Column::matchingRows(const QString & searchText, Qt::CaseSensitivity caseSensitivity, bool wholeWords) const
{
	intvec matches;

	if(searchText.isEmpty() || rowCount() == 0)
		return matches;

	const auto matchesDisplay = [&](const QString & display)
	{
		return	!wholeWords ? display.contains(searchText, caseSensitivity)
							: containsWholeWordOccurrence(display, searchText, caseSensitivity);
	};

	if(_type == columnType::scale)
	{
		//A scale display is a formatted number, Inf/-Inf/NaN, or the missing marker: a search that
		//contains no digit and equals none of those can never match - skip without touching a row.
		//All four strings are computed through the very function the displays themselves use, so
		//the allowlist is exact rather than guessed.
		const QString marker	= tq(doubleToDisplayString(EmptyValues::missingValueDouble,		true, false, true));
		const QString inf		= tq(doubleToDisplayString( std::numeric_limits<double>::infinity(),	true, false, true));
		const QString nan		= tq(doubleToDisplayString( std::numeric_limits<double>::quiet_NaN(),	true, false, true));

		const bool skipWholeColumn =	!std::any_of(searchText.cbegin(), searchText.cend(), [](QChar c){ return c.isDigit(); })
									&&	searchText.compare(marker, Qt::CaseInsensitive) != 0
									&&	searchText.compare(inf,    Qt::CaseInsensitive) != 0
									&&	searchText.compare(nan,    Qt::CaseInsensitive) != 0;

		if(skipWholeColumn)
			return matches;

		for(size_t row = 0; row < rowCount(); row++)
			if(matchesDisplay(tq(getDisplay(row, true, true))))
				matches.push_back(int(row));

		return matches;
	}

	if(!_hasLabels)
	{
		//A non-scale column without labels displays its raw strings (or formatted doubles)
		for(size_t row = 0; row < rowCount(); row++)
			if(matchesDisplay(tq(getDisplay(row, true, true))))
				matches.push_back(int(row));

		return matches;
	}

	//Labeled: test each label display ONCE (the word borders live in the display string, so the
	//whole-word test runs there too), then answer per row by ints-id - one int read and a set
	//lookup, using the existing label maps.
	std::unordered_set<int> matchedIds;

	for(const Label * label : _labels)
		if(label && matchesDisplay(tq(label->getDisplay(true, true))))
			matchedIds.insert(label->intsId());

	for(size_t row = 0; row < rowCount(); row++)
	{
		const int intsId = _ints[row];

		if(intsId == EmptyValues::missingValueInteger)
		{
			//An empty cell shows the fancy missing display: compare its actual string. Usually a
			//handful of rows; a fully-empty column degenerates to this per-row path.
			if(matchesDisplay(tq(getDisplay(row, true, true))))
				matches.push_back(int(row));
		}
		else if(matchedIds.count(intsId) > 0)
			matches.push_back(int(row));
		else if(!labelByIntsId(intsId)) //an orphaned ints entry displays the missing marker
		{
			if(matchesDisplay(tq(getDisplay(row, true, true))))
				matches.push_back(int(row));
		}
	}

	return matches;
}

std::string Column::getShadow(size_t row, bool fancyEmptyValue, bool sepas) const
{
	if(!_hasLabels && columnTypeIsNumeric(_type))
	{
		std::string valueNotSoFancy = getValue(row, false, false, sepas);
		
		return valueNotSoFancy == "" ? getLabel(row, fancyEmptyValue, true, sepas) : "";
	}
	
	return !columnTypeIsNumeric(_type)
		?	getValue(row, fancyEmptyValue, true, sepas)
		:	getLabel(row, fancyEmptyValue, true, sepas);
}

std::string Column::getValue(size_t row, bool fancyEmptyValue, bool ignoreEmptyValue, bool sepas, columnType asType) const
{
	if(asType == columnType::unknown)
		asType = _type;
	
	if (row < rowCount())
	{
		if(_hasLabels)
		{
			if(_ints[row] != EmptyValues::missingValueInteger)
			{
				Label * label = labelByIntsId(_ints[row]);
	
				if(label)
				{
					if (columnTypeIsNumeric(asType))
					{
						//Storage v2 (interpretation at read): a label whose canonical
						//number never materialized (its original is text, e.g. after a
						//nominal -> currency/date/datetime flip) parses lazily as `asType`, with
						//the column's metadata. Nothing is rewritten, failures stay missing.
						//A numeric original is interpreted per its marker (the label-side unit).
						double dbl = _interpretCellAsType(label->originalValueAsDouble(), label->marker(), asType);

						if(std::isnan(dbl))
						{
							const std::string raw = label->originalValueAsString(false, true);

							if(!raw.empty() && !isEmptyValue(raw))
								_parseStoredStringForType(raw, asType, dbl);
						}

						return doubleToDisplayString(dbl, fancyEmptyValue, ignoreEmptyValue, sepas, asType);
					}
					return label->originalValueAsString(fancyEmptyValue, ignoreEmptyValue);
				}
			}
		}
		else
		{
			const Cell c = cell(row);	//the tri-array read (storage v2)
			
			if (columnTypeIsNumeric(asType))
			{
				//Storage v2 (interpretation at read): a text row of a numeric-like
				//column parses lazily as `asType` (with the column's metadata) and renders - the
				//stored cells are never rewritten, unparseable text stays missing.
				if(std::isnan(c.number) && c.text && !c.text->empty())
				{
					double parsed = EmptyValues::missingValueDouble;
					
					if(_parseStoredStringForType(*c.text, asType, parsed))
						return doubleToDisplayString(parsed, fancyEmptyValue, ignoreEmptyValue, sepas, asType);
				}
				
				//A marked double is interpreted as `asType` means it (cross-unit markers convert
				//in the column's timezone, unmarked doubles take the target's default unit).
				return doubleToDisplayString(_interpretCellAsType(c.number, c.marker, asType), fancyEmptyValue, ignoreEmptyValue, sepas, asType);
			}
			
			return c.text != nullptr && *c.text != ""
					? (ignoreEmptyValue || !isEmptyValue(*c.text) ? *c.text : "") 
					: doubleToDisplayString(c.number, fancyEmptyValue, ignoreEmptyValue, sepas);
		}
	}
	
	return fancyEmptyValue ? EmptyValues::displayString() : "";
}

std::string Column::getLabel(size_t row, bool fancyEmptyValue, bool ignoreEmptyValue, bool sepas) const
{
	if(!_hasLabels)
	{
		if (row < rowCount())
		{
			const double		& _dbl = _dbls[row];
			const std::string	& _str = _strs[row];

			return _str != ""
					? (ignoreEmptyValue || !isEmptyValue(_str) ? _str : "")
					: doubleToDisplayString(_dbl, fancyEmptyValue, ignoreEmptyValue, sepas);
		}

		return fancyEmptyValue ? EmptyValues::displayString() : "";
	}
	
	if (row < rowCount() && _ints[row] != Label::NO_LABEL)
			return _getLabelDisplayStringByValue(_ints[row], ignoreEmptyValue);
		
	return fancyEmptyValue ? EmptyValues::displayString() : "";
}


std::string Column::getDisplayIndexNonEmpty(size_t row, bool fancyEmptyValue, bool sepas) const
{
	Label * label = labelByIndexNonEmpty(row);
	
	return label	? label->getDisplay(fancyEmptyValue, sepas) 
					: fancyEmptyValue ? EmptyValues::displayString() : "";
}

std::string Column::getShadowIndexNonEmpty(size_t row, bool fancyEmptyValue, bool sepas) const
{
	Label * label = labelByIndexNonEmpty(row);
	
	return label	? label->getShadow(fancyEmptyValue, sepas) 
					: fancyEmptyValue ? EmptyValues::displayString() : "";
}

std::string Column::getValueIndexNonEmpty(size_t row, bool fancyEmptyValue, bool ignoreEmptyValue, bool sepas, columnType asType) const
{
	Label * label = labelByIndexNonEmpty(row);
	
	return label	? label->getValue(fancyEmptyValue, ignoreEmptyValue, sepas, asType)
					: fancyEmptyValue ? EmptyValues::displayString() : "";
}

std::string Column::getLabelIndexNonEmpty(size_t row, bool fancyEmptyValue, bool ignoreEmptyValue) const
{
	Label * label = labelByIndexNonEmpty(row);
	
	return label	? label->getLabel(ignoreEmptyValue)
					: fancyEmptyValue ? EmptyValues::displayString() : "";
}

std::string Column::doubleToDisplayString(double dbl, bool fancyEmptyValue, bool ignoreEmptyValue, bool sepas, columnType asType) const
{
	JASPTIMER_SCOPE(Column::doubleToDisplayString);
	const columnType renderAs = asType == columnType::unknown ? _type : asType;

	ignoreEmptyValue = ignoreEmptyValue && !std::isnan(dbl);

	if (isEmptyValue(dbl) && !ignoreEmptyValue)
		return fancyEmptyValue ? EmptyValues::displayString() : "";

	switch(renderAs)
	{
	case columnType::currency:		return ColumnUtils::currencyString(dbl, ColumnUtils::currencySymbolForCode(_currencyCode), sepas);
	case columnType::date:			return ColumnUtils::dateToString(dbl, false, _timeZone, sepas);
	case columnType::datetime:		return ColumnUtils::dateToString(dbl, true,  _timeZone, sepas);
	default:						break;
	}

	return ColumnUtils::doubleToString(dbl, sepas);
}

std::string Column::operator[](size_t row)
{
	return getDisplay(row);
}

stringvec Column::valuesAsStrings() const
{
	JASPTIMER_SCOPE(Column::valuesAsStrings);
	
	stringvec returnMe;
	
	returnMe.resize(rowCount());
	
	for(size_t i=0; i<returnMe.size(); i++)
		returnMe[i] = getValue(i);
	
	return returnMe;
}

stringvec Column::labelsAsStrings() const
{
	JASPTIMER_SCOPE(Column::labelsAsStrings);
	
	stringvec returnMe;
	returnMe.resize(rowCount());
	
	for(size_t i=0; i<returnMe.size(); i++)
		returnMe[i] = getLabel(i);
	
	return returnMe;
}


stringvec Column::nonEmptyLevelsStrings() const
{
	if(!_hasLabels)
		return {};
	
	stringvec returnMe;
	returnMe.resize(labelsNonEmptyCount());
	
	for(size_t i=0; i<returnMe.size(); i++)
		returnMe[i] = labelByIndexNonEmpty(i)->label();
	
	return returnMe;
}

stringvec Column::displaysAsStrings() const
{
	JASPTIMER_SCOPE(Column::displaysAsStrings);
	
	stringvec returnMe;
	returnMe.resize(rowCount());
	
	for(size_t i=0; i<returnMe.size(); i++)
		returnMe[i] = getDisplay(i);
	
	return returnMe;
}

stringvec Column::dataAsRLevels(intvec & values, const boolvec & filter)
{
	JASPTIMER_SCOPE(Column::dataAsRLevels);

	assert(filter.size() == rowCount() || filter.size() == 0);

	//We ignore emptyvalues and depending on whether filter is usable (length is data length) we filter out rows we dont need
	const bool 	useFilter 	= filter.size() == rowCount();

	if(filter.size() != 0 && !useFilter)
		Log::log() << "Column::dataAsRLevels(" << name() << ") received a filter of size " << filter.size() << " but the data has " << rowCount() << " rows; ignoring the filter." << std::endl;

	if(_hasLabels)
	{
		int  		valuesSize	= 0;
		intset		ids;
		stringset	usedLevels; //https://github.com/jasp-stats/jasp-issues/issues/3721 points out rightly that if you map multiple values to the same label, they should then be 1 label in ordinal/nominal!
	
		for(size_t row=0; row<rowCount(); row++)
			if(!useFilter || filter[row])
			{
				valuesSize++;
				ids.insert(_ints[row]);
			}
		
		for(int id : ids)
			if(id != Label::NO_LABEL && id != EmptyValues::missingValueInteger)
			{
				Label * label = labelByIntsId(id);
	
				if(label && !label->isEmptyValue())
					usedLevels.insert(label->label());
			}
		
		stringvec levels;
		levels.reserve(usedLevels.size());
	
		strintmap labelToLevel;
	
		for(Label * label : _labels)
			if(!labelToLevel.count(label->label()) && (usedLevels.count(label->label()) || !shouldDropLevels()))
			{
				levels.push_back(label->label());
				labelToLevel[label->label()] = levels.size();
			}
			
		values.resize(valuesSize);
	
		for(size_t row=0, valueRow=0; row<rowCount() && valueRow < valuesSize; row++)
			if(!useFilter || filter[row])
			{
				values[valueRow] = EmptyValues::missingValueInteger;
	
				if(_ints[row] != Label::NO_LABEL && _ints[row] != EmptyValues::missingValueInteger)
				{
					Label * label = labelByIntsId(_ints[row]);
	
					if(label && labelToLevel.count(label->label()))
						values[valueRow] = labelToLevel.at(label->label());
				}
				
				valueRow++;
			}
		
		return levels;
	}
	else // if !_hasLabels
	{
		stringvec	strs = _strs;
		stringset	levelSet;
		
		std::map<std::string, double> weWereDoublesToBeginWith;
		
		for(size_t r=0; r<strs.size(); r++)
			if(!useFilter || filter[r])
			{
				if(strs[r] == "")
				{
					strs[r] = doubleToDisplayString(_dbls[r], false, false, false); //An empty value gives "", so it stays missing
					
					if(strs[r] != "")
						weWereDoublesToBeginWith[strs[r]] = _dbls[r];
				}
				else if(isEmptyValue(strs[r]))
					strs[r] = ""; //Without labels a text empty value (like "NA") is kept as it is, so it must be turned into a missing value here: https://github.com/jasp-stats/jasp-issues/issues/4536
			}
		
		for(size_t r=0; r<strs.size(); r++)
			if(!useFilter || filter[r])
				levelSet.insert(strs[r]);
		
		levelSet.erase("");
		
		stringvec levels(levelSet.begin(), levelSet.end());
		
		std::sort(levels.begin(), levels.end(), [&weWereDoublesToBeginWith](const std::string & l, const std::string & r)
		{
			if(weWereDoublesToBeginWith.count(l) && weWereDoublesToBeginWith.count(r))
				return weWereDoublesToBeginWith.at(l) < weWereDoublesToBeginWith.at(r);
			else if(weWereDoublesToBeginWith.count(l))
				return true;
			else  if(weWereDoublesToBeginWith.count(r))
				return false;
			else 
				return l < r;
		});
		
		std::map<std::string, int> levelToInt;
		for(int i=0; i<levels.size(); i++)
			levelToInt[levels[i]] = i+1;
		
		values.clear();
		for(size_t r=0; r<strs.size(); r++)
			if(!useFilter || filter[r])
				values.push_back(strs[r] == "" ? EmptyValues::missingValueInteger : levelToInt[strs[r]]);

		return levels;		
	}
}

doublevec Column::dataAsRDoubles(const boolvec &filter, columnType asType) const
{
	JASPTIMER_SCOPE(Column::dataAsRDoubles);

	doublevec doubles;

	assert(filter.size() == rowCount() || filter.size() == 0);

	//The cells are interpreted AT `asType` (storage v2's converter handles the cross-unit
	//marked cells and the plain doubles take the requested type's default unit) - this is the
	//transform-on-demand the constructor/recipe type overrides ride on. `unknown` means the
	//column's own type: the historical behavior (and what a plain scale request keeps getting).
	const columnType	interpretAs	= asType == columnType::unknown ? _type : asType;

	//depending on whether filter is usable (length is data length) we filter out rows we dont need
	bool useFilter = filter.size() == rowCount();
	doubles.reserve(rowCount());
	
	if(!_hasLabels)
	{
		//Without labels the values are kept as they are, so an empty value (like 9999) must be turned into a missing value here: https://github.com/jasp-stats/jasp-issues/issues/4536
		//Storage v2 (interpretation at read): the cells are delivered as this column's
		//type means them - cross-unit marked cells convert (##days## under a datetime column
		//becomes midnight-that-day, #seconds# under a date column truncates) and text rows parse
		//lazily through the shared engine. Failures land as missing (NA), never dropped.
		for(size_t row=0; row<rowCount(); row++)
			if(!useFilter || filter[row])
			{
				const Cell c = cell(row);
				
				if(!std::isnan(c.number))
					doubles.push_back(isEmptyValue(c.number) ? EmptyValues::missingValueDouble : _interpretCellAsType(c.number, c.marker, interpretAs));
				else
				{
					double parsed = EmptyValues::missingValueDouble;
					
					if(c.text && !c.text->empty() && !isEmptyValue(*c.text))
						_parseStoredStringForType(*c.text, interpretAs, parsed);
					
					doubles.push_back(parsed);
				}
			}
		
		return doubles;
	}
	
	for(size_t row=0; row<rowCount(); row++)
		if(!useFilter || filter[row])
		{
			Label * l = labelByRow(row);
			
			double value = EmptyValues::missingValueDouble;
			
			if(l && !l->isEmptyValue())
			{
				//Storage v2 (interpretation at read): a numeric original is interpreted per its
				//marker (the label-side unit), and a label whose canonical number never
				//materialized (its original is text, e.g. after a nominal -> currency/date/datetime
				//flip) parses lazily as this column's type. Nothing is rewritten, failures land as
				//missing (NA), never dropped.
				value = _interpretCellAsType(l->originalValueAsDouble(), l->marker(), interpretAs);

				if(std::isnan(value))
				{
					const std::string raw = l->originalValueAsString(false, true);

					if(!raw.empty() && !isEmptyValue(raw))
						_parseStoredStringForType(raw, interpretAs, value);
				}
			}
			
			doubles.push_back(value);
		}
			
	return doubles;
}

void Column::labelValueChanged(Label *label, const Json::Value & previousOriginal)
{
	assert(_hasLabels);
	
	auto prevOrigV	= Label::originalValueAsString(this, previousOriginal);
	auto oldValDis	= std::make_pair(prevOrigV, label->label());
	bool merged		= _labelByValDis.count(label->origValDisplay()) != 0;
	
	if(merged && _labelByValDis.at(label->origValDisplay()) != label)
		labelsMergeDuplicateInto(label);
	
	//Make sure it was registered before:
	assert(_labelByValDis[label->lastOrigValDisplay()] == label);
	//And that its new location is free:
	assert(_labelByValDis.count(label->origValDisplay()) == 0 || _labelByValDis.at(label->origValDisplay()) == label);

	_labelMapUpdates(label, label->lastOrigValDisplay().second, label->lastOrigValDisplay().first);

	if(merged)
		_dbUpdateLabelOrder();

	nonFilteredCountersReset();
	
	dbUpdateValues();
}

void Column::_handleWidthChangeWithoutLabels()
{
	_maxWidthValue	= 0;
	_maxWidthLabel	= 0;
	_maxWidthUnlabelledShadow = 0;
	const bool numeric = columnTypeIsNumeric(_type);

	for(int r=0; r<_dbls.size(); r++)
	{
		const std::string	v = getValue(r),
							l = getLabel(r);

		uint64_t	lv = stringUtils::approximateVisualLength(v),
					ll = stringUtils::approximateVisualLength(l);

		_maxWidthValue = std::max(_maxWidthValue, int(lv));
		_maxWidthLabel = std::max(_maxWidthLabel, int(ll));

		if((numeric ? v : l).empty())
		{
			const auto shadow = numeric ? getLabel(r, false, true) : getValue(r, false, true);
			const auto shadowWidth = stringUtils::approximateVisualLength(shadow);
			_maxWidthUnlabelledShadow = std::max(_maxWidthUnlabelledShadow, int(shadowWidth));
		}
	}

	_hasShadows = _maxWidthUnlabelledShadow > 0;
}

///Recomputes _maxWidthValue/_maxWidthLabel/_hasShadows from the current state, however the values
///are stored (values or labels): getValue/getLabel serve both, and for numeric-like types they
///render through the column type, so the widths fit what the data editor will display. Used after
///a type flip (see setType) - _handleWidthChangeWithoutLabels does the same walk but iterates
///_dbls, which is empty for labeled columns and would zero their widths.
void Column::_recomputeWidthCaches()
{
	if(!_hasLabels)
	{
		_handleWidthChangeWithoutLabels();
		return;
	}

	_hasShadows		= false;
	_maxWidthValue	= 0;
	_maxWidthLabel	= 0;

	for(int r=0; r<rowCount(); r++)
	{
		const std::string	v = getValue(r),
							l = getLabel(r);

		uint64_t	lv = stringUtils::approximateVisualLength(v),
					ll = stringUtils::approximateVisualLength(l);

		_maxWidthValue = std::max(_maxWidthValue, int(lv));
		_maxWidthLabel = std::max(_maxWidthLabel, int(ll));

		if(l != "" && v != l)
			_hasShadows = true;
	}
}

void Column::_labelMapUpdates(Label * label, const std::string & previousDisplay, const std::string & previousOriginal)
{
	auto oldValDis	= std::make_pair(previousOriginal, previousDisplay);

	_labelByValDis.erase(oldValDis);
	_labelByValDis[label->origValDisplay()] = label;

	bool	valueChanged	= previousOriginal		!= label->originalValueAsString(),
			displayChanged	= previousDisplay		!= label->label(),
			previousSame	= previousOriginal		== previousDisplay,
			newSame			= label->label()		== label->originalValueAsString();

	if(valueChanged)
	{
		_labelsByValue[previousOriginal]				.erase(label);
		_labelsByValue[label->originalValueAsString()]	.insert(label);
		
		size_t prevL = stringUtils::approximateVisualLength(previousOriginal),
				newL = stringUtils::approximateVisualLength(label->originalValueAsString(true, false));
		if(newL > _maxWidthValue)
			_maxWidthValue = newL;
		else if(prevL < newL && prevL == _maxWidthValue) 
		{
			//So maybe the max width went down?
			bool sameMax = false;
			size_t newMax = 0;
			
			for(const auto & valueLabel : _labelsByValue)
			{
				size_t l = stringUtils::approximateVisualLength(valueLabel.first);
				
				newMax = std::max(newMax, l);
				
				if(l >= _maxWidthValue)
				{
					sameMax = true;
					break;
				}
			}
			
			if(!sameMax)
				_maxWidthValue = newMax;
		}
	}

	if(displayChanged)
	{
		_labelsByDisplay[previousDisplay]	.erase(label);
		_labelsByDisplay[label->label()]	.insert(label);
		
		size_t prevL = stringUtils::approximateVisualLength(previousDisplay),
				newL = stringUtils::approximateVisualLength(label->label());

		if(newL > _maxWidthLabel)
			_maxWidthLabel = newL;
		else if(prevL < newL && prevL == _maxWidthLabel) 
		{
			//So maybe the max width went down?
			bool sameMax = false;
			size_t newMax = 0;
			
			for(const auto & displayLabel : _labelsByDisplay)
			{
				size_t l = stringUtils::approximateVisualLength(displayLabel.first);
				
				newMax = std::max(newMax, l);
				
				if(l >= _maxWidthLabel)
				{
					sameMax = true;
					break;
				}
			}
			
			if(!sameMax)
				_maxWidthLabel = newMax;
		}
	}
	
	if(!newSame)
		_hasShadows = true;
	
	if(!previousSame && newSame && _hasShadows)
	{
		//Do we still have shadows now?
		_hasShadows = false;
		for(const Label * label : _labels)
			if(label->label() != label->originalValueAsString())
			{
				_hasShadows = true;
				break;
			}
	}
	label->rememberCurrentOrigValDisplay();

}

void Column::labelsHandleAutoSort(bool doDbUpdateEtc)
{
	if(_autoSortByValue)
		labelsOrderByValue(doDbUpdateEtc);
	else if(!batchedLabelDepth() && doDbUpdateEtc)
		_dbUpdateLabelOrder();
}

void Column::labelDisplayChanged(Label *label, const std::string & previousDisplay)
{
	auto origValStr = label->originalValueAsString();
	auto oldValDis  = std::make_pair(origValStr, Label::processLabel(previousDisplay, origValStr));
	bool merged		= _labelByValDis.count(label->origValDisplay()) != 0;
	
	if(merged)
		labelsMergeDuplicateInto(label);
	

	//Make sure it was registered before:
	assert(_labelByValDis[oldValDis] == label);
	//And that its new location is free:
	assert(_labelByValDis.count(label->origValDisplay()) == 0 || _labelByValDis.at(label->origValDisplay()) == label);

	_labelMapUpdates(label, previousDisplay, label->originalValueAsString());
	
	if(merged)
		_dbUpdateLabelOrder();

	nonFilteredCountersReset();
}

void Column::labelValDisplayChanged(Label *label, const std::string &previousDisplay, const Json::Value &previousOriginal)
{
	auto	oldOrigValS	= Label::originalValueAsString(this, previousOriginal);
	auto	oldValDis	= std::make_pair(oldOrigValS, Label::processLabel(previousDisplay, oldOrigValS)),
			newValDis	= std::make_pair(label->originalValueAsString(), label->label());
	bool	merged		= _labelByValDis.count(label->origValDisplay()) != 0;
	
	if(merged)
		labelsMergeDuplicateInto(label);
	
	//Make sure it was registered before:
	assert(_labelByValDis[oldValDis] == label);
	//And that its new location is free:
	assert(_labelByValDis.count(label->origValDisplay()) == 0 || _labelByValDis.at(label->origValDisplay()) == label);

	double newOrigValDbl = label->originalValue().isDouble() ? label->originalValue().asDouble() : EmptyValues::missingValueDouble;
	
	//Lets assume that all occurences of a label in _dbls are the same.
	//So when we encounter one that is the same as what is passed here we can return immediately
	for(size_t r=0; r<_dbls.size(); r++)
		if(_ints[r] == label->intsId())
			_dbls[r] = newOrigValDbl;
	
	_labelMapUpdates(label, previousDisplay, oldOrigValS);

	if(merged)
		_dbUpdateLabelOrder();

	nonFilteredCountersReset();
	
	dbUpdateValues();
}

Label * Column::labelByRow(int row) const
{
	if (row < rowCount() && _ints[row] != EmptyValues::missingValueInteger)
		return labelByIntsId(_ints[row]);

	return nullptr;
}


bool Column::setStringValue(size_t row, const std::string & userEntered, const std::string & labelButOnlyFromSpreadsheetPaste, bool writeToDB)
{
    JASPTIMER_SCOPE(Column::setStringValue);
    
	if(userEntered == "" && labelButOnlyFromSpreadsheetPaste == "")
	{
		const auto	cur = type() == columnType::scale ?  getValue(row, false, false) : getLabel(row, false, false);

		if(_hasLabels)
		{
			Label	*	label = labelByRow(row);

			if(label && label->isEmptyValue())	return false;
			if (cur == "")						return false;
			else								return setValue(row, EmptyValues::missingValueInteger, writeToDB);
		}
		else
		{
			if (cur == "")
				return false;

			bool aChange = setValue(row, EmptyValues::missingValueDouble, "", writeToDB);
			_handleWidthChangeWithoutLabels();
			return aChange;

		}
	}

	//The currency/date/datetime family parses its own input formats first (e.g. "2024-05-12" or
	//"€ 1.234,56"): when that succeeds the canonical number is stored exactly like a scale double
	//would be - WITH the marker of its unit (storage v2: Days/Seconds per type, currency
	//amounts Plain). Failures fall through to the regular double/text handling below.
	if(!_hasLabels && columnTypeIsNumeric(_type) && _type != columnType::scale)
	{
		double	typeValue		= EmptyValues::missingValueDouble;
		bool	parsedAsType	= _type == columnType::currency ?	ColumnUtils::getCurrencyValue(userEntered, _currencyCode, typeValue)
									: _type == columnType::date ?		ColumnUtils::getDateValue(userEntered, typeValue, false, _timeZone)
																		:	ColumnUtils::getDateValue(userEntered, typeValue, true,  _timeZone);

		if(parsedAsType && !isEmptyValue(typeValue))
		{
			bool aChange = setValue(row, typeValue, "", _defaultMarkerForType(), writeToDB);
			_handleWidthChangeWithoutLabels();
			return aChange;
		}
	}

	double		newDoubleToSet	= EmptyValues::missingValueDouble;
	bool		itsADouble		= ColumnUtils::getDoubleValue(userEntered, newDoubleToSet),
				itsMissingVal	= isEmptyValue(userEntered);	
	bool		nothingThereYet	= _hasLabels	?  std::none_of(_ints.begin(), _ints.end(), [&](int i)						{ return !(i == Label::NO_LABEL || i == EmptyValues::missingValueInteger || labelByIntsId(i)->isEmptyValue()); })
												:  std::none_of(_dbls.begin(), _dbls.end(), [&](double d)					{ return !(std::isnan(d) || isEmptyValue(d)); })
												&& std::none_of(_strs.begin(), _strs.end(), [&](const std::string & str)	{ return !str.empty(); });
	
	//Auto-typing is for columns that have no type yet: a currency/date/datetime column keeps its
	//type when the first entry is unparseable (it lands as missing), it must not be demoted.
	if(nothingThereYet && !itsMissingVal && !(columnTypeIsNumeric(_type) && _type != columnType::scale))
	{
		if(itsADouble)
		{
			if(!isEmptyValue(newDoubleToSet))
				setType(columnType::scale);
		}
		else if(!isEmptyValue(userEntered))
			setType(columnType::nominal);
	}

	if(_hasLabels)
		return setValue(row, userEntered,		labelButOnlyFromSpreadsheetPaste,	writeToDB);
	else
	{
		bool aChange = setValue(row, newDoubleToSet,	itsADouble ? "" : userEntered,		writeToDB);
		_handleWidthChangeWithoutLabels();
		return aChange;
	}
}


bool Column::setValue(size_t row, std::string value, const std::string & label, bool writeToDB, bool useLocale)
{
	JASPTIMER_SCOPE(Column::setValue(stringstring));
    
	//If value != "" and label == "" that means we got copy pasted stuff in the viewer, and we just dont have labels, but we can treat it like we are editing.
	//if both are "" we just want to clear the cell
	//the assumption is that this is not direct user-input, but internal jasp stuff.
	if(value == "" && label == "")
		return _hasLabels ? setValue(row, EmptyValues::missingValueInteger, writeToDB) : setValue(row, EmptyValues::missingValueDouble, "", writeToDB);
	
	double	newDoubleToSet	= EmptyValues::missingValueDouble;
	bool	itsADouble		= ColumnUtils::getDoubleValue(value, newDoubleToSet, useLocale);
	bool	labelIsValue	= value == label,
			justAValue		= label == "";			///< To help us handle updates from synchronisation from csv (users might have added different label-texts

	if(itsADouble)
		value = ColumnUtils::doubleToString(newDoubleToSet);
	
	if(!_hasLabels)
	{
		assert(labelIsValue);
		
		return setValue(row, newDoubleToSet, !itsADouble ? value : "");
	}


	auto labelFor = [&](const std::string & labelValue) { return justAValue ? labelByValue(labelValue) : labelByValueAndDisplay(labelValue, label); };

	//Just like labelsAdd does, a label keeps a whole number as an int, and writes it without thousand separators (see Label::originalValueAsString).
	//A label that was given one as a double before writes it the way the data writes numbers, which is how value is written.
	int		wholeNumber;
	bool	itsWhole		= itsADouble && ColumnUtils::getIntValue(newDoubleToSet, wholeNumber);
	Label	* newLabel		= itsWhole ? labelFor(std::to_string(wholeNumber)) : nullptr;

	if(!newLabel)
		newLabel = labelFor(value);

	if(!newLabel)
		newLabel = labelByIntsId(labelsAdd((justAValue || labelIsValue) ? value : label, "", itsWhole ? Json::Value(wholeNumber) : itsADouble ? Json::Value(newDoubleToSet) : Json::Value(value)));

	return setValue(row, newLabel->intsId(), writeToDB);
}

bool Column::setValue(size_t row, int valueInt, bool writeToDB)
{
	assert(_hasLabels);
	
	
	if(row >= _ints.size())
		return false;
	
	bool changed = _ints[row] != valueInt;
	
	_ints[row] = valueInt;
	
	if(writeToDB && !_data->writeBatchedToDB())
	{
		db().columnSetValue(_id, row, valueInt);
		incRevision();
	}
	
	return changed;
}

bool Column::setValue(size_t row, double valueDbl,  const std::string & valueStr, bool writeToDB)
{
	//Storage v2: a plain write stamps the type's own unit (Days/Seconds for
	//date/datetime, Plain otherwise) - interpretation at read then needs no guesswork.
	return setValue(row, valueDbl, valueStr, _defaultMarkerForType(), writeToDB);
}

bool Column::setValue(size_t row, double valueDbl,  const std::string & valueStr, ValueMarker marker, bool writeToDB)
{
	assert(!_hasLabels);

	if(row >= _dbls.size())
		return false;

	//NaN == NaN is false, yet two missing values are of course identical: without special-casing
	//them, every rewrite of a column that contains empty cells (e.g. an analysis repeatedly writing
	//its computed selection indicator) is flagged as a change, which makes the desktop re-run the
	//very analysis that wrote it, which writes the same values again, ad infinitum.
	const bool	bothMissing	= std::isnan(_dbls[row]) && std::isnan(valueDbl);
	bool		changed		= bothMissing ? _strs[row] != valueStr : (_dbls[row] != valueDbl || _strs[row] != valueStr);

	_dbls[row] = valueDbl;
	_strs[row] = valueStr;
	_markers[row] = marker;

	if(writeToDB && !_data->writeBatchedToDB())
	{
		db().columnSetValue(_id, row, valueDbl, valueStr, marker);
		incRevision();
	}

	return changed;
}

void Column::rowInsertEmptyVal(size_t row)
{
	if(_hasLabels)
		_ints.insert(_ints.begin() + row, EmptyValues::missingValueInteger);
	else
	{
		_dbls.insert(_dbls.begin() + row, EmptyValues::missingValueDouble);
		_strs.insert(_strs.begin() + row, "");
		_markers.insert(_markers.begin() + row, ValueMarker::Plain);
	}
}

void Column::rowDelete(size_t row)
{
	if(_hasLabels)
		_ints.erase(_ints.begin() + row);
	else
	{
		_dbls.erase(_dbls.begin() + row);
		_strs.erase(_strs.begin() + row);
		_markers.erase(_markers.begin() + row);
	}
	
	nonFilteredCountersReset();
}

void Column::setRowCount(size_t rows)
{
	if(_hasLabels)
	{
		_ints.resize(rows, EmptyValues::missingValueInteger);
		_dbls.clear();
		_strs.clear();
		_markers.clear();
	}
	else
	{
		_dbls.resize(rows, EmptyValues::missingValueDouble);
		_strs.resize(rows,	"");
		_markers.resize(rows, ValueMarker::Plain);
		_ints.clear();
	}
	
	nonFilteredCountersReset();
}

Label *Column::labelByIntsId(int value) const
{
	assert(_hasLabels);
	
	return value != Label::NO_LABEL && value != EmptyValues::missingValueInteger && _labelByIntsIdMap.count(value) ? _labelByIntsIdMap.at(value) : nullptr;
}

Label * Column::labelByDisplay(const std::string & display) const
{
	assert(_hasLabels);
	
	Labelset labels		= labelsByDisplay(display);
	return labels.size() == 0 ? nullptr : *labels.begin();	
}

Labelset Column::labelsByDisplay(const std::string & display) const
{
	assert(_hasLabels);
	
	return _labelsByDisplay.count(display) ? _labelsByDisplay.at(display) : Labelset{};
}

Label * Column::labelByValue(const std::string & value) const
{
	assert(_hasLabels);
	
	Labelset labels		= labelsByValue(value);
	return labels.size() == 0 ? nullptr : *labels.begin();
}

Labelset Column::labelsByValue(const std::string & value) const
{
	assert(_hasLabels);
	
	JASPTIMER_SCOPE(Column::labelsByValue);
	return _labelsByValue.count(value) ? _labelsByValue.at(value) : Labelset{};
}

Label * Column::labelByValueAndDisplay(const std::string &value, const std::string &labelText) const
{
	JASPTIMER_SCOPE(Column::labelsByValueAndDisplay);
	
	assert(_hasLabels);

	auto valDis = std::make_pair(value, labelText);
	return _labelByValDis.count(valDis) == 0 ? nullptr : _labelByValDis.at(valDis);
}

void Column::labelsMergeDuplicateInto(Label * labelPrime)
{
	
	const std::string	value		= labelPrime->originalValueAsString(),
						labelText	= labelPrime->label();
	Labelset found;
	std::copy_if(_labels.begin(), _labels.end(), std::inserter(found, found.begin()), [&value, &labelText](Label * label)
	{
		return label->originalValueAsString() == value && label->label() == labelText;
	});
	
	if(found.size() > 1)
	{
		found.erase(labelPrime);
		
		for(Label * otherLabel : found)
			for(int & anInt : _ints)
				if(anInt == otherLabel->intsId())
					anInt = labelPrime->intsId();
		
		intset ids;
		
		for(Label * label : found)
			ids.insert(label->intsId());
		
		labelsRemoveByIntsId(ids, false);
		
		_labelByValDis[labelPrime->origValDisplay()] = labelPrime;
	}
}

bool Column::labelsRemoveOrphans()
{
	JASPTIMER_SCOPE(Column::labelsRemoveOrphans);

	intset idsNotUsed;
	
	for(size_t labelIndex=0; labelIndex < _labels.size(); labelIndex++)
		if(!_labels[labelIndex]->userAdded())
			idsNotUsed.insert(_labels[labelIndex]->intsId());
	
	for(int anInt : _ints)
		idsNotUsed.erase(anInt);
	
	labelsRemoveByIntsId(idsNotUsed);
	
	return idsNotUsed.size();
}


std::set<qsizetype> Column::labelsMoveRows(std::vector<qsizetype> rows, bool up)
{
	JASPTIMER_SCOPE(Column::labelsMoveRows);
	
	int mod = up ? -1 : 1;

	std::sort(rows.begin(), rows.end(), [&](const auto & l, const auto & r) { return up ? l < r : r < l; });

    std::vector<Label*> new_labels;

    // Put the empty labels at the end of the vector
    for (Label* label : _labels)
    {
        if (!label->isEmptyValue())
            new_labels.push_back(label);
    }
    for (Label* label : _labels)
    {
        if (label->isEmptyValue())
            new_labels.push_back(label);
    }

	for (qsizetype row : rows)
		if(int(row) + mod < 0 || int(row) + mod >= int(labelsNonEmptyCount()))
			return {}; //Because we can't move *out* of our _labels for obvious reasons

	std::set<qsizetype> rowsChanged;

	for (qsizetype row : rows)
	{
		std::iter_swap(new_labels.begin() + row, new_labels.begin() + (row + mod));
		rowsChanged.insert(row);
		rowsChanged.insert(row + mod);
	}

	_labels = new_labels;

	_dbUpdateLabelOrder();
	
	refresh();
	
	return rowsChanged;
}

void Column::labelsReverse()
{
	JASPTIMER_SCOPE(Column::labelsReverse);
	
	std::reverse(_labels.begin(), _labels.end());
	_dbUpdateLabelOrder();
	refresh();
}

void Column::labelsOrderByValue(bool doDbUpdateEtc)
{
	JASPTIMER_SCOPE(Column::labelsOrderByValue);

	static double dummy;

	doublevec				asc			= valuesNumericOrdered();
	auto					alpha		= valuesAlphabeticalOffsets();
	size_t					ascMax		= asc.size();
	std::map<double, int>	orderMap;
	
	for(size_t i=0; i<asc.size(); i++)
		orderMap[asc[i]] = i;

	//and now to write them back into the data
	for(Label * label : _labels)
	{
		double	aValue	= EmptyValues::missingValueDouble;
		
		if(label->originalValue().isDouble())
			aValue = label->originalValue().asDouble();
		else 
			ColumnUtils::getDoubleValue(label->originalValueAsString(), aValue);
		
		label->setOrder(!std::isnan(aValue) ? orderMap[aValue] : alpha[label] + ascMax);
	}
	
	_sortLabelsByOrder();
	
	if(doDbUpdateEtc)
		_dbUpdateLabelOrder(false);
	
	refresh();
}

void Column::labelsOrderBy(const stringvec & valuesInOrder, bool doDbUpdateEtc)
{
	JASPTIMER_SCOPE(Column::labelsOrderBy);

	if (valuesInOrder.empty() || _labels.empty())
		return;

	std::map<std::string, size_t> orderMap;
	for (size_t i = 0; i < valuesInOrder.size(); i++)
		orderMap.insert({valuesInOrder[i], i}); // the first occurrence counts

	const size_t	given	= valuesInOrder.size();
	size_t			other	= 0;

	for (Label * label : _labels)
	{
		auto found = orderMap.find(label->originalValueAsString());
		if (found == orderMap.end())
			found = orderMap.find(label->label());

		label->setOrder(found != orderMap.end() ? found->second : given + other++);
	}

	_sortLabelsByOrder();

	if (doDbUpdateEtc)
		_dbUpdateLabelOrder(false);

	refresh();
}

doublevec Column::valuesNumericOrdered()
{
	doubleset	values;
	
	for(const Label * label : _labels)
	{
		double	aValue	= EmptyValues::missingValueDouble;
				
		if(label->originalValue().isDouble())
			aValue = label->originalValue().asDouble();
		else 
			ColumnUtils::getDoubleValue(label->originalValueAsString(), aValue);
		
		if(!std::isnan(aValue)) //not isEmptyValue because we want to use the output to rewrite the data again
			values.insert(aValue);
	}
	
	return doublevec(values.begin(), values.end());
}

std::map<Label*, size_t> Column::valuesAlphabeticalOffsets()
{
	std::map<Label*, size_t>	labelMap;
	Labels						alphaLabels;
	
	for(Label * label : _labels)
		if(!label->originalValue().isDouble())
			alphaLabels.push_back(label);
	
	std::sort(alphaLabels.begin(), alphaLabels.end(), [](const Label * l, const Label * r)
	{
		return l->originalValueAsString() < r->originalValueAsString();
	});
	
	for(size_t l=0; l<alphaLabels.size(); l++)
		labelMap[alphaLabels[l]] = l;
	
	return labelMap;
}

void Column::valuesReverse()
{
	JASPTIMER_SCOPE(Column::valuesReverse);
	
	doublevec	asc = valuesNumericOrdered(),
				dsc	= asc;
	
	std::reverse(dsc.begin(), dsc.end());
	
	dbldblmap flipIt;
	
	for(size_t i=0; i<asc.size(); i++)
		flipIt[asc[i]] = dsc[i];
	
	beginBatchedLabelsDB();
	//and now to write them back into the data
	for(Label * label : _labels)
	{
		double	aValue	= EmptyValues::missingValueDouble;
		
		if(label->originalValue().isDouble())
			aValue = label->originalValue().asDouble();
		else 
			ColumnUtils::getDoubleValue(label->originalValueAsString(), aValue);
		
		if(!std::isnan(aValue)) //not isEmptyValue because we want to use the output to rewrite the data again
		{
			std::string oldLabel = label->label();
			label->_setOriginalValue(flipIt[aValue]); //Dont trigger the mapping stuff!
			label->_label = Label::processLabel(oldLabel, label->originalValueAsString());
		}
	}
		
	dbUpdateValues();
	
	labelsHandleAutoSort(false);
	_resetLabelValueMap();
	nonFilteredCountersReset(false); //dont update indexes because its done in _dbUpdateLabelOrder()
	endBatchedLabelsDB();

}

DatabaseInterface & Column::db()
{
	return _data->db();
}

const DatabaseInterface  & Column::db() const
{
	return _data->db();
}

bool Column::allLabelsPassFilter() const
{
	for(const Label * label : _labels)
		if(!label->filterAllows())
			return false;
	return true;
}

bool Column::hasLabelFilter() const
{
	return !allLabelsPassFilter();
}

void Column::resetFilter()
{
	db().transactionWriteBegin();
	
	for(Label * label : _labels)
		label->setFilterAllows(true);
	
	incRevision();

	db().transactionWriteEnd();
}

void Column::incRevision()
{
	assert(_id != -1);

	if(!_data->writeBatchedToDB())
	{
		_revision = db().columnIncRevision(_id);
		checkForChanges();
	}
	else
		_data->batchColumnHadChange(this);
}

bool Column::checkForUpdates()
{
	assert(_id != -1);

	if(_revision >= db().columnGetRevision(_id))
		return false;

	dbLoad();
	refresh();
	return true;
}

void Column::addLabelManually(QString value, QString label)
{
	assert(_hasLabels);
	
	int labelIntsId = labelsAdd(fq(label), fq(value));
	
	labelByIntsId(labelIntsId)->setUserAdded(true);
	
	if(dropLevels() == dropLevelsType::noChoice) //No choice was made yet, but the user added a label, so I guess they want all labels
		setDropLevels(dropLevelsType::keep);
	
	labelsHandleAutoSort();
	incRevision();
	
	refresh();
	
	data()->emitColumnChanged(nameQ());
	data()->workspace()->setDataMode(true);
}

void Column::deleteLabelManually(int labelIndex)
{
	assert(_hasLabels);

	//labelIndex is a non-empty-label index (as used by the label model); resolve it to the
	//actual Label before removing, otherwise empty-value labels make the raw _labels index wrong.
	Label * label = labelByIndexNonEmpty(labelIndex);
	if(!label)
		return;

	int intsId = label->intsId();

	labelsRemoveByIntsId({intsId}, false);

	for(size_t i=0; i<_ints.size(); i++)
		if(_ints[i] == intsId)
			_ints[i] = EmptyValues::missingValueInteger;

	db().columnSetValues(_id, _ints);
	nonFilteredCountersReset();
	_dbUpdateLabelOrder();
	incRevision();
	
	refresh();
	
	data()->emitColumnChanged(nameQ());
	data()->workspace()->setDataMode(true);
}

bool Column::numberAt(size_t row, double & number) const
{
	//Storage v2 (interpretation at read): the number a row holds is what this column's type makes
	//of the stored cell - a cross-unit marked cell converts (##days## under a datetime column is
	//midnight-that-day, #seconds# under a date column truncates there), exactly like getValue,
	//dataAsRDoubles and the row sorter read it. The one caller compares a file's type-parsed text
	//against this, so a sync must see the same number every other reader sees.
	if(!_hasLabels)
	{
		if(row >= _dbls.size())
			return false;

		number = _interpretCellAsType(_dbls[row], row < _markers.size() ? _markers[row] : ValueMarker::Plain, _type);
		return (row >= _strs.size() || _strs[row].empty()) && !isEmptyValue(number);
	}

	if(row >= _ints.size())
		return false;

	//The value a label keeps says whether it is a number, its double does not: that one is also read from text, and in the locale of the interface
	const Label * label = labelByRow(row);

	if(!label || label->isEmptyValue() || !label->originalValue().isNumeric())
		return false;

	number = _interpretCellAsType(label->originalValueAsDouble(), label->marker(), _type);
	return !isEmptyValue(number);
}

///The marker a row of the value storage is written with: date -> days, datetime -> epoch seconds
///UTC, everything else an unmarked double (storage v2 - unmarked doubles of a
///date/datetime column take the type's default unit at read time, this just stores it explicitly).
ValueMarker Column::_defaultMarkerForType() const
{
	return	_type == columnType::date		? ValueMarker::Days
			:	_type == columnType::datetime	? ValueMarker::Seconds
			:										ValueMarker::Plain;
}

Column::Cell Column::cell(size_t row) const
{
	Cell out;

	if(row < _dbls.size())
		out.number = _dbls[row];

	if(row < _markers.size())
		out.marker = _markers[row];

	if(row < _strs.size())
		out.text = &_strs[row];

	return out;
}

void Column::setCellMarker(size_t row, ValueMarker marker)
{
	if(row < _markers.size())
		_markers[row] = marker;
}

///Storage v2 ("Promotion: strings crystallize once"): after a DB load, a text row of a
///currency/date/datetime column is parsed (column type + metadata) and promoted to its canonical
///number in memory - the next DB write then stores the marked form. Failures stay strings and
///scale/nominal/ordinal columns are left completely alone. In memory only: nothing is written here.
void Column::_promoteStoredStringsAfterLoad()
{
	if(_hasLabels || _type == columnType::unknown || _type == columnType::scale || _type == columnType::ordinal || _type == columnType::nominal || _type == columnType::nominalText)
		return;

	_markers.resize(_dbls.size(), ValueMarker::Plain);	//keep the parallel vector aligned (a no-op when it already is)

	for(size_t row = 0; row < _dbls.size() && row < _strs.size(); row++)
	{
		if(std::isnan(_dbls[row]) && !_strs[row].empty())
		{
			double promoted = EmptyValues::missingValueDouble;

			if(_parseStoredStringForType(_strs[row], _type, promoted) && !std::isnan(promoted))
			{
				_dbls[row]		= promoted;
				_markers[row]	= _defaultMarkerForType();
				_strs[row]		= "";
			}
		}
	}

	//A REAL cell carries no marker in the database - its unit comes from the column type (unmarked
	//doubles of a date column are days, of a datetime column seconds, storage v2). Stamp
	//the in-memory markers so the re-encode after a legacy load (and every later write) spells the
	//cell the way the column type reads it.
	const ValueMarker defaultMarker = _defaultMarkerForType();

	if(defaultMarker != ValueMarker::Plain)
		for(size_t row = 0; row < _markers.size(); row++)
			if(!std::isnan(_dbls[row]) && _markers[row] == ValueMarker::Plain)
				_markers[row] = defaultMarker;
}

bool Column::isColumnDifferentFromStringLookUps(const std::string & title, size_t rows,	const std::function<std::string(size_t)> valueLookup, const std::function<bool(size_t, double &)> numberLookup, const std::function<std::string(size_t)> labelLookup, const stringset & strEmptyVals, ColumnUtils::toDoubleF readNumbersAs) const
{
	if(!(title == _title && strEmptyVals == emptyValues()->emptyStrings() || rows != rowCount()))
			return true;
			
			
	for(size_t r=0; r<rowCount(); r++)
	{
		thread_local std::string impoVal, dataVal, impoLab, dataLab;

		impoVal	= valueLookup(r);
		dataVal	= getValue(r, false, true);
		impoLab	= labelLookup(r);
		dataLab = getLabel(r, false, true);

		//A number is shown with thousand separators or without them depending on where it is (a label writes a whole number without,
		//see Label::originalValueAsString), so two numbers are compared as numbers. Only numbers though: text is compared as text, also
		//when the interface would read it as that number, because the import did not.
		double impoNumber, dataNumber;
		bool   impoIsNumber	= numberLookup(r, impoNumber);
		if(!impoIsNumber && impoVal != dataVal)
		{
			//The import hands raw file text: parse it the way THIS column reads its type (its currency code, its timezone, and the locale
			//the file's numbers were imported with), so an unchanged file compares equal to the canonical values stored, whatever the
			//display shape of either side is.
			impoIsNumber = _parseStoredStringForType(impoVal, _type, impoNumber, readNumbersAs);
		}
		bool   sameValue	= impoVal == dataVal || (impoIsNumber && numberAt(r, dataNumber) && impoNumber == dataNumber);

		if(!sameValue || (impoLab != "" && impoLab != dataLab))
			return true;

	}
	
	return false;
}

const QString Column::nameQ() const
{
	return tq(name());
}

const QString Column::titleQ() const
{
	return tq(title());
}

const QString Column::rCodeQ() const
{
	return tq(rCode());
}

const QString Column::descriptionQ() const
{
	return tq(description());
}

const QString Column::errorQ() const	
{ 
	return tq(_error);			
}

QString Column::constructorJsonQ() const	
{ 
	return tq(constructorJsonStr()); 
}

void Column::checkForLoopInDependencies(std::string code)
{
	stringset dependencies	= _data->findUsedColumnNames(code);
	
	if(dependencies.count(name()) > 0)
		throw std::logic_error("A computed column can not use itself!");

	std::set<std::string> foundNames	= { name() };

	for(Column * col : _data->columns())
		if(col->isComputed() && dependencies.count(col->name()) > 0)
			col->_checkForDependencyLoop(foundNames, std::list<std::string>({name()}) );
}

void Column::_checkForDependencyLoop(stringset foundNames, std::list<std::string> loopList)
{
	if(foundNames.count(name()) > 0)
	{
		std::stringstream loopSS;

		loopSS << "In the definitions of your computed columns the following loop was found:\n";
		for(const std::string & l : loopList)
			loopSS << l << " depends on ";
		loopSS << name() << "..\nThese columns will keep recomputing themselves, so change one of the formulas to break the circle.";

		throw std::logic_error(loopSS.str());
	}

	foundNames.insert(name());
	std::list<std::string> superLoopList(loopList);
	superLoopList.push_back(name());

	findDependencies();

	for(Column * col : _data->columns())
		if(col->isComputed() && _dependsOnColumns.count(col->name()) > 0)
			col->_checkForDependencyLoop(foundNames, superLoopList);
}

void Column::setDependsOn(const stringset & cols)
{
	_dependsOnColumns = cols;	
}

void Column::findDependencies()
{
	if(codeType() != computedColumnType::analysis)
		_dependsOnColumns = _data->findUsedColumnNames(rCodeStripped());
}

const stringset & Column::dependsOnColumns(bool refresh)
{
	if(refresh)
		findDependencies();
	
	return _dependsOnColumns;
}


void Column::checkForDependentColumnsToBeSent(bool refreshMe)
{
	for(Column * col : data()->computedColumns())
		if(	col->codeType() != computedColumnType::analysis				&&
			col->codeType() != computedColumnType::analysisNotComputed	&&
			(
					col->dependsOn(name()) ||
					(refreshMe && col == this)
			) )
			col->invalidate();

	for(Column * col : data()->computedColumns())
		if(	col->codeType() != computedColumnType::analysis				&&
			col->codeType() != computedColumnType::analysisNotComputed	&&
			col->iShouldBeSentAgain() )
			col->tryAndRunComputedColumn();

	emit data()->workspace()->checkForDependentAnalyses(this);
}



Json::Value Column::serialize() const
{
	Json::Value json(Json::objectValue);

	json["name"]			= _name;
	json["title"]			= _title;
	json["rCode"]			= _rCode;
	json["analysisId"]		= _analysisId;
	json["invalidated"]		= _invalidated;
	json["constructorJson"] = _constructorJson;
	json["autoSortByValue"] = _autoSortByValue;
	json["description"]		= _description;
	json["hasLabels"]		= _hasLabels;
	json["codeType"]		= int(_codeType);
	json["error"]			= _error;
	json["type"]			= int(_type);
	json["currencyCode"]	= _currencyCode;
	json["timezone"]		= _timeZone;

	Json::Value jsonInts(Json::arrayValue);
	for (int i : _ints)
		jsonInts.append(i);

	Json::Value jsonDbls(Json::arrayValue);
	for (double dbl : _dbls)
		jsonDbls.append(dbl);
		
	Json::Value jsonStrs(Json::arrayValue);
	for (const std::string & str : _strs)
		jsonStrs.append(str);

	//Storage v2: the markers ride along. A date->datetime flip deliberately leaves Days markers
	//in the column (interpretation at read), so an undo/copy snapshot that dropped them would
	//make every cell read as the target type's default unit (days -> 1970 seconds).
	Json::Value jsonMarkers(Json::arrayValue);
	for (ValueMarker marker : _markers)
		jsonMarkers.append(int(marker));

	json["customEmptyValues"]	= _emptyValues->toJson();

	json["labels"]				= serializeLabels();
	json["strs"]				= jsonStrs;
	json["dbls"]				= jsonDbls;
	json["ints"]				= jsonInts;
	json["markers"]				= jsonMarkers;

	return json;
}

Json::Value	Column::serializeLabels(bool forCompare) const
{
	Json::Value jsonLabels(Json::arrayValue);
	for (const Label* label : _labels)
		jsonLabels.append(label->serialize(forCompare));
	
	return jsonLabels;
}

Json::Value Column::jsonForCompare() const
{
	Json::Value json(Json::objectValue);

	json["name"]				= _name;
	json["title"]				= _title;
	json["rCode"]				= _rCode;
	//json["analysisId"]			= _analysisId;
	//json["invalidated"]			= _invalidated;
	json["constructorJson"]		= _constructorJson;
	json["autoSortByValue"]		= _autoSortByValue;
	json["description"]			= _description;
	json["codeType"]			= computedColumnTypeToString(_codeType);
	//json["error"]				= _error;
	json["type"]				= columnTypeToString(_type);
	//Note: currencyCode/timezone deliberately NOT compared here: the golden test JSONs pin this
	//exact shape, and the metadata round-trips are covered by testCurrencyDateTimeColumnMetadata
	//via serialize() (which does carry them).
	json["customEmptyValues"]	= _emptyValues->toJson();
	json["labels"]				= serializeLabels(true);
	json["data"]				= Json::arrayValue;

	for(int i=0; i<rowCount(); i++)
	{
		std::string label		= getLabel(i, true),
					value		= getValue(i, true);
				
		Json::Value row			= label == value ? Json::Value(label) : Json::objectValue;
		if(row.type() == Json::objectValue)
		{
			row["l"] = label;
			row["v"] = value;
		}

		json["data"].append(row);
	}
	
	json["nonEmptyLabels"]		= Json::arrayValue;
	for(const std::string & nonEmptyLabel : nonEmptyLevelsStrings())
		json["nonEmptyLabels"].append(nonEmptyLabel);

	return json;
}

void Column::deserializeLabelsForCopy(const Json::Value & labels)
{
	beginBatchedLabelsDB();
	labelsClear();

	if (labels.isArray())
		for (const Json::Value& labelJson : labels)
		{
			//Storage v2: the snapshot carries each label's unit (see Label::serialize)
			const int storedMarker = labelJson.isMember("marker") ? labelJson["marker"].asInt() : int(ValueMarker::Plain);

			labelsAdd(
						labelJson["intsId"]			.asInt(),
						labelJson["label"]			.asString(),
						labelJson["filterAllows"]	.asBool(),
						labelJson["description"]	.asString(),
						labelJson["originalValue"],
						labelJson["order"]			.asInt(),
						-1,
						storedMarker >= int(ValueMarker::Plain) && storedMarker <= int(ValueMarker::Seconds) ? ValueMarker(storedMarker) : ValueMarker::Plain
			);
		}
	
	endBatchedLabelsDB();
}

void Column::deserializeLabelsForRevert(const Json::Value & labels)
{
 	nonFilteredCountersReset();
	
	emit beginResetModel();
	beginBatchedLabelsDB();
	
	//intset	updatedLbls;

	if (labels.isArray())
		for (const Json::Value& labelJson : labels)
		{
			int					intsId		= labelJson["intsId"]		.asInt(),
								order		= labelJson["order"]		.asInt();
			const std::string	labelStr	= labelJson["label"]		.asString(),
								description	= labelJson["description"]	.asString();
			bool				filterAllow = labelJson["filterAllows"]	.asBool();
			
			
			if(_labelByIntsIdMap.count(intsId))
			{
				Label * label = _labelByIntsIdMap[intsId];

				label->setOrder(			order						);
				label->setLabel(			labelStr					);
				label->setDescription(		description					);
				label->setFilterAllows(		filterAllow					);
				label->setOriginalValue(	labelJson["originalValue"]	);

				//Storage v2: the revert snapshot carries the label's unit; setOriginalValue
				//re-derived it, but the snapshot knows better what it was
				if(labelJson.isMember("marker"))
				{
					const int storedMarker = labelJson["marker"].asInt();
					if(storedMarker >= int(ValueMarker::Plain) && storedMarker <= int(ValueMarker::Seconds))
						label->setMarker(ValueMarker(storedMarker));
				}

				//updatedLbls.insert(intsId);
			}
			else
			{
				labelsAdd(intsId, labelStr, filterAllow, description, labelJson["originalValue"], order, -1);
							
				//updatedLbls.insert(intsId);
			}
		}
	
	
	_sortLabelsByOrder();
	
	/*intset missingLbls;
	for(auto & idLabel : _labelByIntsIdMap)
		if(!updatedLbls.count(idLabel.first))
			missingLbls.insert(idLabel.first);*/
	
	endBatchedLabelsDB();
	
	emit endResetModel();
	
	incRevision();
}

void Column::deserialize(const Json::Value &json)
{
	if (json.isNull())
		return;

	std::string name	= json["name"].asString(),
				title	= json["title"].asString();

	beginBatchedLabelsDB(); //To announce a change of the label filter, which depends on the name, the labels and the missing values

	setName(name); //setName already de-duplicates against sibling columns, so no need to call getUniqueName upfront

	// If title was equal to name, then they should still stay the same if the name is changed to be unique.
	setTitle(								name == title ? _name : title);
	setDescription(							json["description"]		.asString()	);
	setType(			columnType(			json["type"]			.asInt())	);
	setInvalidated(							json["invalidated"]		.asBool()	);
	setCodeType(		computedColumnType(	json["codeType"]		.asInt())	);
	setRCode(								json["rCode"]			.asString()	);
	setError(								json["error"]			.asString()	);
	setAnalysisId(							json["analysisId"]		.asInt()	);
	setConstructorJson(						json["constructorJson"]				);
	setAutoSortByValue(						json["autoSortByValue"]	.asBool()	);
	setHasLabels(							json["hasLabels"]		.asBool()	);
	setCurrencyCode(						json["currencyCode"]	.asString()	);
	setTimezone(							json["timezone"]		.asString()	);

	deserializeLabelsForCopy(json["labels"]);

	_emptyValues->fromJson(json["customEmptyValues"]);

	endBatchedLabelsDB();

	emit beginResetModel();
	size_t i=0;
	_ints.resize(json["ints"].size());
	for (const Json::Value& intJson : json["ints"])
		_ints[i++] = intJson.asInt();

	i=0;
	_dbls.resize(json["dbls"].size());
	for (const Json::Value& dblJson : json["dbls"])
		_dbls[i++] = dblJson.asDouble();

	//Storage v2: the markers ride along (see serialize). Snapshots from before this field
	//existed have none: they value-initialize to Plain, and an unmarked double of a date/datetime
	//column reads as that type's default unit - exactly what the pre-marker behaviour was.
	_markers.assign(json["dbls"].size(), ValueMarker::Plain);

	if(json.isMember("markers"))
	{
		i=0;
		for (const Json::Value& markerJson : json["markers"])
		{
			const int marker = markerJson.asInt();
			if(i < _markers.size() && marker >= int(ValueMarker::Plain) && marker <= int(ValueMarker::Seconds))
				_markers[i] = ValueMarker(marker);
			i++;
		}
	}
	
	i=0;
	_strs.resize(json["strs"].size());
	for (const Json::Value& strJson : json["strs"])
		_strs[i++] = strJson.asString();
	
	assert(_strs.size() == _dbls.size());
	emit endResetModel();
	
	dbUpdateValues();
	
	refresh();
	data()->refresh(false);
}

std::string Column::getUniqueName(const std::string &name) const
{
	stringset existing;
	for(Column * col : _data->columns())
		if(col != this)
			existing.insert(col->name());

	if(!existing.count(name))
		return name;

	int		suffix	= 1;
	std::string result;
	do
	{
		result = name + " " + std::to_string(suffix++);
	} while(existing.count(result));

	return result;
}

bool Column::dependsOn(const std::string & columnName, bool refresh)
{
	return dependsOnColumns(refresh).count(columnName) > 0;
}

bool Column::isComputedByAnalysis(size_t analysisID)
{
	return isComputed()	&&	codeType() == computedColumnType::analysis &&  analysisId() == analysisID;
}

bool Column::isEmptyValue(const std::string& val) const
{
	return _emptyValues->isEmptyValue(val);
}

bool Column::isEmptyValue(const double val) const
{
	return _emptyValues->isEmptyValue(val);
}

size_t Column::getMaximumWidthInCharactersIncludingShadow()
{
	//What a cell shows besides its display is the shadow. Labeled columns can show both side by
	//side (label + original value), so their widths add; an unlabeled column has a shadow only
	//where the display is empty, so there the wider of the two sizes the column. The padding is
	//added once at the end: the per-cache getters pad by default, hence the extraPad 0 here.
	constexpr size_t widthPad = 4;	//the default extraPad of getMaximumWidthInCharacters
	
	const size_t	display	= getMaximumWidthInCharacters(true, WidthCache::Display,	0),
					shadow	= _hasShadows ? getMaximumWidthInCharacters(true, WidthCache::Shadow,	0) : 0;
	
	return (_hasLabels ? display + shadow : std::max(display, shadow)) + widthPad;
}


size_t Column::getMaximumWidthInCharacters(bool fancyEmptyValue, WidthCache which, size_t	extraPad)
{
	switch(which)
	{
	//What the data editor displays: the labels of a labeled column, the values of an unlabeled one.
	case WidthCache::Display:
		return getMaximumWidthInCharacters(fancyEmptyValue, _hasLabels ? WidthCache::Label : WidthCache::Value, extraPad);
	
	//What a cell shows besides its display: a labeled column's shadow is the original value; an
	//unlabeled column's shadow is the raw text behind its empty-display cells (its own cache).
	case WidthCache::Shadow:
		if(!_hasLabels)
		{
			if(_maxWidthUnlabelledShadow < 0)	//-1: not computed since the last reset, exactly like _maxWidthValue/_maxWidthLabel
				_handleWidthChangeWithoutLabels();
			
			return size_t(_maxWidthUnlabelledShadow) + extraPad;
		}
		return getMaximumWidthInCharacters(fancyEmptyValue, WidthCache::Value, extraPad);
	
	case WidthCache::Label:
	case WidthCache::Value:
		break;
	}
	
	int		&	_maxWidth = which == WidthCache::Value ? _maxWidthValue : _maxWidthLabel;
	
	if(_maxWidth < 0)
	{
		if(!_hasLabels)
			_handleWidthChangeWithoutLabels();	//Fills both caches (and the shadow width): the label loop below would find nothing and leave -1.
		else
			for(Label * label : labels())
				if(!label->isEmptyValue())
					_maxWidth	= std::max(_maxWidth, int(stringUtils::approximateVisualLength(
													which == WidthCache::Value	? label->originalValueAsString(fancyEmptyValue, false)
																				: label->label())));
	}
	
	
	return size_t(_maxWidth) + extraPad;
}

stringvec Column::previewTransform(columnType transformType)
{
	const int showThisMany = 16;
	stringvec out;

	out.push_back(std::to_string(labelsNonEmptyCount()));
	out.push_back(std::to_string(nonFilteredNumericsCount()));

	const bool	numericTarget	= columnTypeIsNumeric(transformType),
				parsePreview	= numericTarget && transformType != columnType::scale && !columnTypeIsNumeric(_type); //nominal/ordinal -> currency/date/datetime: the parse engine decides what survives

	{
		std::stringstream someValues;

		if(parsePreview)
		{
			//What the shared parse engine makes of the stored strings: parsed values render as the
			//target type, failures stay quoted so the tooltip shows exactly what would go missing.
			for(int count = 0; count < rowCount() && count < showThisMany; count++)
			{
				const std::string	raw		= getValue(count, false, true, true);
				double				parsed	= EmptyValues::missingValueDouble;
				const bool			ok		= !raw.empty() && !isEmptyValue(raw) && _parseStoredStringForType(raw, transformType, parsed);

				someValues << (count > 0 ? ", " : "");

				if(ok)
					someValues << doubleToDisplayString(parsed, true, false, true, transformType);
				else
					someValues << '"' + (raw.empty() ? getLabel(count, true) : raw) + '"';
			}
		}
		else if(numericTarget) //scale target as before, currency/date/datetime render the reinterpreted values
			for(int count = 0; count < rowCount() && count < showThisMany; count++)
				someValues << (count > 0 ? ", " : "") << getValue(count, true, false, true, transformType);
		else
			for(int count = 0; count < rowCount() && count < showThisMany; count++)
				someValues << (count > 0 ? ", " : "") << '"' + getLabel(count, true) + '"';

		if(_ints.size() > showThisMany)
			someValues << ", ...";

		out.push_back(someValues.str());
	}

	{
		std::stringstream someImplicitEmptyValues;
		std::stringstream parseFailureCount;

		if(parsePreview)
		{
			//Failure count in the shape of the implicit-empty counting: N of the M rows that hold a
			//value cannot be parsed as the target type (failures land as missing, never dropped).
			int	failed = 0,
				tried  = 0;
			std::stringstream failures;

			for(int count = 0; count < rowCount(); count++)
			{
				const std::string	raw		= getValue(count, false, true, true);
				double				parsed	= EmptyValues::missingValueDouble;

				if(raw.empty() || isEmptyValue(raw))
					continue;

				tried++;

				if(_parseStoredStringForType(raw, transformType, parsed))
					continue;

				failed++;

				if(failed <= showThisMany)
					failures << (failed > 1 ? ", " : "") << '"' << raw << '"';
			}

			if(failed > 0)
				parseFailureCount << fq(tr("%1 of %2 rows can't be parsed as '%3': %4")
										.arg(failed)
										.arg(tried)
										.arg(QColumnUtils::getTypeFriendly(transformType))
										.arg(tq(failures.str())));
		}
		else if(transformType == columnType::scale && labelsNonEmptyCount() > nonFilteredNumericsCount())
		{
			int count = 0;

			for(Label * label : _labels)
				if(!label->isEmptyValue() && std::isnan(label->originalValueAsDouble()))
				{
					if(count < showThisMany)
						someImplicitEmptyValues << (count > 0 ? ", " : "") << '"' << label->originalValueAsString() << '"';
					else
					{
						someImplicitEmptyValues << ", ...";
						break; // Do not need to loop further over the labels.
					}

					count++;
				}
		}

		out.push_back(someImplicitEmptyValues.str());
		out.push_back(parseFailureCount.str());
	}

	return out;
}

bool Column::initFromLookups(const std::string & newName, size_t rows, const std::function<std::string(size_t)> valueLookup, const std::function<std::string(size_t)> labelLookup, const std::string & title, columnType desiredType, const stringset & emptyValues, int threshold, bool orderLabelsByValue, bool useLocale, ColumnUtils::toDoubleF readNumbersAs)
{
									setHasCustomEmptyValues(emptyValues.size());
									setCustomEmptyValues(emptyValues);
									setName(newName);
									setTitle(title);
									beginBatchedLabelsDB();
	
	bool		anyChanges		=	title != Column::title() || newName != name();
	columnType	prevType		=	type(),
				parseAsType		=	type() != columnType::unknown ? type() : desiredType,
				suggestedType	=	setValues(rows, valueLookup, labelLookup,	threshold, &anyChanges, useLocale, !_hasLabels, parseAsType, readNumbersAs);  //If less unique integers than the thresholdScale then we think it must be ordinal: https://github.com/jasp-stats/INTERNAL-jasp/issues/270
									setType(type() != columnType::unknown ? type() : desiredType == columnType::unknown ? suggestedType : desiredType);

	//Storage v2: setValues ran before the type was known, so the numbers it stored are
	//unmarked. A column that just became date/datetime gets its marker here, so the next DB write
	//spells the unit (##days## / #secs#) instead of leaving it to the type's default.
	if(!_hasLabels && _defaultMarkerForType() != ValueMarker::Plain)
		for(size_t row = 0; row < _markers.size(); row++)
			if(!std::isnan(_dbls[row]) && _markers[row] == ValueMarker::Plain)
				_markers[row] = _defaultMarkerForType();

	//And the same for labels created while the type was still unknown: a numeric original of a
	//date/datetime column carries that column's unit (text originals keep Plain and parse lazily).
	//The batched write at the end of initFromLookups persists it.
	for(Label * label : _labels)
		if(!std::isnan(label->originalValueAsDouble()) && label->marker() == ValueMarker::Plain)
			label->setMarker(_defaultMarkerForType());

	if((suggestedType == columnType::ordinal || suggestedType == columnType::nominal) && suggestedType == type() && !_hasLabels)
	{
		//There is a scenario where there might be millions of rows of strings, maybe dont store those as labels!
		stringset nonNumerics;
		const int maxNonNumeric = threshold > 0 ? threshold : 10;
		
		for(const std::string & str : _strs)
		{
			nonNumerics.insert(str);
			if(nonNumerics.size() > maxNonNumeric)
				break;
		}
		
		if(nonNumerics.size() < maxNonNumeric)
			noLabelsToLabels();
	}
		
									
	if(orderLabelsByValue)			
		labelsOrderByValue();
	
	endBatchedLabelsDB();

	return anyChanges || type() != prevType;
}


int Column::rowCount(const QModelIndex &parent) const
{
	return parent.isValid() ? 0 : _hasLabels ? _ints.size() : _dbls.size();
}

int Column::columnCount(const QModelIndex &parent) const
{
	return parent.isValid() ? 0 : 1;
}

QVariant Column::headerData(int section, Qt::Orientation orientation, int role) const
{

	if (section < 0 || section >= (orientation == Qt::Horizontal ? columnCount() : rowCount()))
		return QVariant();
	
	JASPTIMER_SCOPE(Column::headerData);
	
	if(orientation == Qt::Vertical)
		switch(role)
		{
		default:
			return QVariant();
	
		case int(dataPkgRoles::maxRowHeaderString):
			return ""; //QString::number(rowCount()) + "XXX";
	
		case Qt::DisplayRole:
			return QVariant(section + 1);
		}
	else
	{
		if(role == int(dataPkgRoles::maxColString) || role == int(dataPkgRoles::maxColumnHeaderString))
			return QVariant();
		
		switch(section)
		{
		case 0:		return tr("Filter");
		case 1:		return tr("Value");
		case 2:		return tr("Label");
		}
	}
	
	return QVariant();
}

QVariant Column::data(const QModelIndex &index, int role) const
{
	JASPTIMER_SCOPE(Column::data);
	
	if(index.row() >= rowCount() || index.row() < 0 || index.column() >= columnCount() || index.column() < 0)
		return QVariant();
	
	if(role == Qt::DisplayRole) //You can specifically ask for the role you want, but the default one will show something according with headerData
		role = [](int c){ return int(c == 0 ? dataPkgRoles::filter : c == 1 ? dataPkgRoles::value : dataPkgRoles::label); }(index.column());
	
	Label * label = labelByIndexNonEmpty(index.row());
	
	if(!label)
		return QVariant();
	
	switch(role)
	{
	case int(dataPkgRoles::nonFilteredNumericValuesCount):	return nonFilteredNumericsCount();
	case int(dataPkgRoles::nonFilteredLevels):				return tq(nonFilteredLevels());
	case int(dataPkgRoles::valuesDblList):					return getColumnValuesAsDoubleList();
	case int(dataPkgRoles::description):					return tq(label->description());
	case int(dataPkgRoles::filter):							return label->filterAllows();
	case int(dataPkgRoles::value):							return tq(label->originalValueAsString());
	case int(dataPkgRoles::lines):							return data()->getDataSetViewLines(index.row() == 0, index.column() == 0, true, true);
	case int(dataPkgRoles::label):							[[fallthrough]];
	case Qt::DisplayRole:									[[fallthrough]];
	case int(dataPkgRoles::noSepaDisplay):					return tq(label->label());
	default:												return QVariant();
	}
}

bool Column::setData(const QModelIndex &index, const QVariant &value, int role)
{
	JASPTIMER_SCOPE(Column::setData);
	
	if(index.column() >= columnCount() || index.row() >= rowCount() || index.column() < 0 || index.row() < 0)
		return false;


	switch(role)
	{
	case int(dataPkgRoles::filter):
		if(value.typeId() != QMetaType::Bool) 
			return false;

		return setLabelAllowFilter(index.row(), value.toBool());

	case int(dataPkgRoles::description):
		return setLabelDescription(index.row(), value.toString());

	case int(dataPkgRoles::value):
		return setLabelValue(index.row(),  value.toString());

	case int(dataPkgRoles::label):
		return setLabelDisplay(index.row(), value.toString());
		
	default:
		return false;
	}
	  
}

void Column::refresh(bool doDataChanged)	
{ 
	if(data() && data()->modelAnnouncementsDeferred())
	{
		data()->markModelAnnouncementDirty();
		return;
	}

	beginResetModel();
	
	
	if(doDataChanged)
		data()->columnRefreshed(this);
	
	emit nameChanged();
	emit titleChanged();
	emit rCodeChanged();
	emit columnTypeChanged();
	emit codeTypeChanged();
	emit hasLabelsChanged();
	emit currencyCodeChanged();
	emit timezoneChanged();
	
	endResetModel(); 
}


bool Column::setLabelDescription(int labelRow, const QString & newDescription)
{
	JASPTIMER_SCOPE(Column::setLabelDescription);

	Label		*	label	= labelByIndexNonEmpty(labelRow);
	if(!label)
		return false;

	label->setDescription(newDescription.toStdString());

	emit dataChanged(index(labelRow, 0),	index(labelRow, columnCount()), {int(dataPkgRoles::description), Qt::DisplayRole});

	return true;
}

bool Column::setLabelDisplay(int labelRow, const QString &newLabel)
{
	JASPTIMER_SCOPE(Column::setLabelDisplay);

	Label			*	label		= labelByIndexNonEmpty(labelRow);
	bool				aChange		= false,
						setManual	= false;

	if(!label)
		return false;

	const bool hadLabelFilter = hasLabelFilter();

	if(label->setLabel(Label::processLabel(fq(newLabel), label->originalValueAsString())))
	{
		aChange = true;

		if(data()->dataFileCanHaveLabels())
			setManual = true;
	}

	if(aChange)
	{
		if(hadLabelFilter || hasLabelFilter())
			emit labelFilterChanged(); //The filter uses the text of the labels

		emit columnChanged(this);
		emit dataSetShouldRefresh();

		if(setManual)
			emit manualEditMade();

		emit dataChanged(index(labelRow, 0),	index(labelRow, columnCount()), {int(dataPkgRoles::label), Qt::DisplayRole});
	}

	return aChange;
}

bool Column::setLabelValue(int labelRow, const QString &newLabelValue)
{
	JASPTIMER_SCOPE(Column::setLabelValue);

	Label			*	label		= labelByIndexNonEmpty(labelRow);
	bool				aChange		= false,
						aNumber		= false;

	if(!label)
		return false;

	const bool hadLabelFilter = hasLabelFilter();

	Json::Value originalValue = newLabelValue.toStdString();

	int		anInteger;
	double	aDouble;

	if(	(aNumber =	ColumnUtils::getDoubleValue(newLabelValue.toStdString(), aDouble))	)	originalValue = aDouble;
	if(				ColumnUtils::getIntValue(	newLabelValue.toStdString(), anInteger)	)	originalValue = anInteger;

	{
		// Here we will overwrite the original value with the new origval.
		// but if the label is the same as the original value we want to make the users life easier and replace it as well.
		// this makes sense if the user is changing a string or number. But if the user is recoding, so turning values from str => dbl
		// then we dont want to do this, because then the label should be different afterwards.

		//summarized:
		// if orgval == label then:
		// if (oldorigval == dbl && newOrigVal == dbl) || (olorigval != dbl && newOrigVal != dbl)  then replace both
		// if neworigval == dbl and oldorigval != dbl then replace only value

		// But only if we are allowed to change both because of https://github.com/jasp-stats/INTERNAL-jasp/issues/2680 (allow editing of only value/label and disable the other one for computed columns
		// which means that if this column is a computed column of scale type we are only allowed to change the label and only the value for the other types.
		// so in this case this means that if it is a computed column, and of type !scale we do *not* also update the label when updating the value. Because otherwise it would override the data from the computed column...

		bool dontSetLabel = label->originalValueAsString(false) != label->labelDisplay() || (originalValue.isDouble() && !label->originalValue().isDouble());

		if(!dontSetLabel && isComputed() && type() != columnType::scale)
			dontSetLabel = true;

		if(dontSetLabel)	aChange = label->setOriginalValue(originalValue)	||	aChange;
		else				aChange = label->setOrigValLabel(originalValue)		||	aChange;
	}

	labelsHandleAutoSort();

	if(aChange)
	{
		if(hadLabelFilter || hasLabelFilter())
			emit labelFilterChanged(); //The text of the label can go along with its value

		emit columnChanged(this);
		emit manualEditMade();
	}

	return aChange;
}

bool Column::setLabelAllowFilter(int labelRow, bool newAllowValue)
{
	JASPTIMER_SCOPE(Column::setLabelAllowFilter);

	Label			*	label = labelByIndexNonEmpty(labelRow);
	bool	atLeastOneRemains = newAllowValue;

	if(!label)
		return false;

	if(!atLeastOneRemains) //Do not let the user uncheck every single one because that is useless, the user wants to uncheck row so lets see if there is another one left after that. Empty-value labels do not count: they cannot be "kept filtered in".
	{
		if(!label->filterAllows())
			return false; //The label is already disabled, nothing changes

		for(Label * other : labels())
		{
			if(other->isEmptyValue() || other == label)
				continue;
			if(other->filterAllows())
			{
				atLeastOneRemains = true;
				break;
			}
		}
	}

	atLeastOneRemains = atLeastOneRemains || (labelsNonEmptyCount() > labels().size());

	if(atLeastOneRemains)
	{
		bool before = hasLabelFilter();
		label->setFilterAllows(newAllowValue);

		if(before != hasLabelFilter())
			emit dataSetShouldRefresh();

		emit labelFilterChanged();
		emit dataChanged(index(labelRow, 0), index(labelRow, columnCount()), { int(dataPkgRoles::filter), Qt::DisplayRole });

		return true;
	}
	else
		return false;
}

QList<QVariant> Column::getColumnValuesAsDoubleList()	const
{
	QList<QVariant> list;

	//For a labeled column the actual data rows live in _ints (intsId per row); for a no-label
	//(scale) column the values live directly in _dbls. Return whichever actually stores the data.
	if(_hasLabels)
	{
		for (int id : _ints)
		{
			Label * l = labelByIntsId(id);
			list.append(l ? l->originalValueAsDouble() : EmptyValues::missingValueDouble);
		}
	}
	else
		for (double d : _dbls)
			list.append(d);

	return list;
}

std::string	Column::generateLabelFilter() const
{
	JASPTIMER_SCOPE(Column::generateLabelFilter);

	//Both straight from _labels: the index behind nonEmptyLevelsStrings() is not up to date while a batch of labels is being changed
	boolvec				filterAllows	= getFilterAllows();
	stringvec			labels;

	labels.reserve(filterAllows.size());
	for(const Label * label : _labels)
		if(!label->isEmptyValue())
			labels.push_back(label->label());

	int					pos				= std::count_if(filterAllows.begin(), filterAllows.end(), [](bool f){ return f; }),
						cnt				= 0;
	bool				bePositive		= pos <= filterAllows.size() - pos;
	std::stringstream	out;

	auto rEscape = [](const std::string & s)
	{
		std::string escaped;
		escaped.reserve(s.size());
		for(char c : s)
		{
			if(c == '\\' || c == '"')
				escaped.push_back('\\');
			escaped.push_back(c);
		}
		return escaped;
	};

	for(size_t row=0; row<filterAllows.size(); row++)
		if(filterAllows[row] == bePositive)
			out << (cnt++ > 0 ? (bePositive ? " | " : " & ") : "")
				<< name()
				<< ".nominal"	//Also make sure we use .nominal because otherwise we might be comparing to the value instead...
				<< (bePositive ? " == \"" : " != \"")
				<< rEscape(labels[row]) << "\"";

	if(cnt == 0)
		return bePositive ? "(FALSE)" : "(TRUE)";

	return "(" + out.str() + ")";
}

boolvec Column::getFilterAllows() const
{
	//Must stay aligned with the non-empty labels (as used by setLabelAllowFilter and
	//nonEmptyLevelsStrings): empty-value labels cannot be toggled and must not be included.
	boolvec list;
	list.reserve(labelsNonEmptyCount());

	for (const Label * label : labels())
	{
		if(label->isEmptyValue())
			continue;
		list.push_back(label->filterAllows());
	}

	return list;
}

void Column::resetFilterAllows()
{
	resetFilter();
	nonFilteredCountersReset();

	emit columnChanged(this);
}

int Column::filteredOut() const
{

	int			filteredOut = 0;

	for(const Label * label : _labels)
		if(!label->filterAllows() && !label->isEmptyValue())
			filteredOut++;

	return filteredOut;
}

void Column::tryAndRunComputedColumn()
{
	const std::string code = rCodeStripped();
	
	if(code.empty())
		return;

	//A loop in the dependencies is not fatal anymore: warn the user that the columns involved will
	//keep recomputing themselves, but let them be free to do it anyway.
	try
	{
		checkForLoopInDependencies(code);
	}
	catch(std::logic_error & e)
	{
		emit showWarning(tr("Loop in computed columns"), tq(e.what()));
	}

	data()->runComputedColumn(nameQ(), tq(code), type());
}

void Column::showAnalysisForm()
{
	if(_analysisId != -1)
		emit data()->workspace()->showAnalysis(_analysisId);
}



void Column::setHasLabels(bool haveLabels)
{
	if(haveLabels == _hasLabels)
		return;
	
	
	if(!_hasLabels) noLabelsToLabels();
	else			labelsToNoLabels();
}

void Column::labelsToNoLabels(bool signalOthers)
{
	if (!_hasLabels)
		return;

	const auto size				= _ints.size();
	const bool hadLabelFilter	= hasLabelFilter();
	
	if(signalOthers)
		db().transactionWriteBegin();
	
	_strs.clear();
	_strs.reserve(size);
	
	_dbls.clear();
	_dbls.reserve(size);
	
	_markers.clear();
	_markers.reserve(size);

	_maxWidthLabel	= 0;
	_maxWidthValue	= 0;
	
	for(int _int : _ints)
	{
		thread_local std::string	str;
		thread_local double			dbl;
		thread_local Label	*		label;
		
		label	= labelByIntsId(_int);
		str		= label ? label->_label		: "";
		dbl		= label ? label->_dblValue	: EmptyValues::missingValueDouble;
		
		_strs.push_back(str);
		_dbls.push_back(dbl);
		_markers.push_back(std::isnan(dbl) ? ValueMarker::Plain : _defaultMarkerForType());	//storage v2: the label's canonical number keeps its unit

		_maxWidthValue = std::max(_maxWidthValue, int(stringUtils::approximateVisualLength(str.empty() ? doubleToDisplayString(dbl) : str)));
	}

	_maxWidthLabel = _maxWidthValue;
	
	labelsClear(false);
	
	_ints.clear();
	
	_hasLabels		= false;
	_hasShadows		= false;
	
	if(signalOthers)
	{
		db().columnSetValues(_id, _dbls, _strs, _markers);
		db().columnSetHasLabels(_id, _hasLabels);
		db().transactionWriteEnd();
		
		incRevision();

		if(hadLabelFilter)
			emit labelFilterChanged();
	}
}

void Column::noLabelsToLabels()
{
	const auto size = _dbls.size();
	
	db().transactionWriteBegin();
	beginBatchedLabelsDB();
	_hasLabels	= true;
	_hasShadows = false;
	
	_ints.clear();
	_ints.reserve(size);
	
	for(size_t row=0; row<size; row++)
	{
		//A number
		if(_strs[row].empty())
			_ints.push_back(labelsAdd(_dbls[row]));

		//Text that setValues kept as text, and so it stays: reading it again (as labelsAdd(display) does) could take it
		//for a number after all, when setValues read it without the locale of the interface (see initFromLookups)
		else if(std::isnan(_dbls[row]))
			_ints.push_back(labelsAdd(_strs[row], "", Json::Value(_strs[row])));

		//The display of a label next to its value (see labelsToNoLabels), read again to get that value back
		else
			_ints.push_back(labelsAdd(_strs[row]));
	}
	
	_dbls.clear();
	_strs.clear();
	
	db().columnSetValues(_id, _ints);
	db().columnSetHasLabels(_id, _hasLabels);
	
	labelsHandleAutoSort(false);

	endBatchedLabelsDB();
	
	db().transactionWriteEnd();
	
	emit hasLabelsChanged();
	emit labelFilterChanged();
	incRevision();
	
	refresh();
}

QString Column::columnTypeFriendlyName(computedColumnType compColT)
{
	switch(compColT)
	{
	case computedColumnType::notComputed:			return QObject::tr("Not computed");					break;
	case computedColumnType::rCode:					return QObject::tr("Computed with R code");			break;
	case computedColumnType::constructorCode:		return QObject::tr("Computed with drag-and-drop");	break;
	case computedColumnType::analysis:				return QObject::tr("Column generated by analysis");	break;
	case computedColumnType::analysisNotComputed:	return QObject::tr("Column added by analysis");		break;
	};
	
	return "";
}
