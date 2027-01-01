//
// Copyright (C) 2013-2026 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as
// published by the Free Software Foundation, either version 3 of the
// License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General Public
// License along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//
#include "recipeparamsmodel.h"

#include "workspace.h"

#include <QRegularExpression>
#include <algorithm>
#include <set>

namespace
{

QVariantMap entryToVariant(const DataSetRecipes::ColumnRef & ref)
{
	QVariantMap out;
	out["columnName"] = tq(ref.columnName);
	if(ref.columnType > 0)			out["columnType"]	= ref.columnType;
	if(!ref.dataSetTitle.empty())	out["dataSetTitle"]	= tq(ref.dataSetTitle);
	if(!ref.filterName.empty())		out["filterName"]	= tq(ref.filterName);
	return out;
}

DataSetRecipes::ColumnRef variantToEntry(const QVariantMap & entry)
{
	DataSetRecipes::ColumnRef ref;
	ref.columnName		= fq(entry.value("columnName").toString());
	ref.dataSetTitle	= fq(entry.value("dataSetTitle").toString());
	ref.filterName		= fq(entry.value("filterName").toString());
	ref.columnType		= entry.value("columnType", -1).toInt();

	return ref;
}

} // namespace

// ------------- RecipeColumnEntries -------------

QVariantList RecipeColumnEntries::entries() const
{
	QVariantList out;
	for(const DataSetRecipes::ColumnRef & ref : _entries)
		out.append(entryToVariant(ref));
	return out;
}

QStringList RecipeColumnEntries::names() const
{
	QStringList out;
	for(const DataSetRecipes::ColumnRef & ref : _entries)
		out << tq(ref.columnName);
	return out;
}

void RecipeColumnEntries::setEntries(std::vector<DataSetRecipes::ColumnRef> refs)
{
	if(refs.size() == _entries.size() && std::equal(refs.begin(), refs.end(), _entries.begin()))
		return;

	_entries = std::move(refs);
	emit entriesChanged();
}

void RecipeColumnEntries::toggle(const QString & columnName)
{
	const std::string name = fq(columnName);

	std::vector<DataSetRecipes::ColumnRef> next;
	next.reserve(_entries.size());
	bool found = false;
	for(const DataSetRecipes::ColumnRef & ref : _entries)
	{
		if(ref.columnName == name)
		{
			found = true;	//drop it
			continue;
		}
		next.push_back(ref);
	}

	if(!found)
		next.push_back(DataSetRecipes::ColumnRef{ name, "", "", -1 });

	setEntries(std::move(next));
}

void RecipeColumnEntries::setOverride(const QString & columnName, int requestedType)
{
	const std::string name = fq(columnName);

	std::vector<DataSetRecipes::ColumnRef> next = _entries;
	bool found = false;
	for(DataSetRecipes::ColumnRef & ref : next)
		if(ref.columnName == name)
		{
			ref.columnType = requestedType;
			found = true;
		}

	if(!found)	//cycling an unselected column selects it (with the requested type)
		next.push_back(DataSetRecipes::ColumnRef{ name, "", "", requestedType });

	setEntries(std::move(next));
}

void RecipeColumnEntries::setNames(const QStringList & columnNames)
{
	std::vector<DataSetRecipes::ColumnRef> next;
	for(const QString & name : columnNames)
		next.push_back(DataSetRecipes::ColumnRef{ fq(name), "", "", -1 });

	setEntries(std::move(next));
}

void RecipeColumnEntries::fromJson(const Json::Value & array)
{
	setEntries(DataSetRecipes::columnRefArrayFromJson(array));
}

Json::Value RecipeColumnEntries::toJson() const
{
	return DataSetRecipes::columnRefArrayToJson(_entries);
}

// ------------- MeasureGroup -------------

MeasureGroup::MeasureGroup(QObject * parent)
: QObject(parent)
, _measureColumns(new RecipeColumnEntries(this))
{
}

// ------------- WideToLongParams -------------

WideToLongParams::WideToLongParams(QObject * parent)
: QObject(parent)
, _idColumns(new RecipeColumnEntries(this))
{
}

void WideToLongParams::setKeyColumnName(const QString & keyColumnName)
{
	if(keyColumnName == _keyColumnName)
		return;

	_keyColumnName = keyColumnName;
	emit keyColumnNameChanged();
}

QVariantMap WideToLongParams::deriveGroupMeta(const QVariantList & entries) const
{
	//Port of the pane's derivation: the longest common prefix (minus a trailing separator) is
	//the value column's name, the remainders are the levels ("RT_pre","RT_post" -> value "RT",
	//levels "pre","post"). Takes the ENTRIES list (so QML bindings through the entries property
	//stay tracked) and reads the plain names from it.
	QStringList columnNames;
	for(const QVariant & entry : entries)
		columnNames << entry.toMap().value("columnName").toString();

	QString valueName;
	QVariantList levels;

	if(columnNames.size())
	{
		QString prefix = columnNames[0];
		for(int i = 1; i < columnNames.size(); i++)
		{
			const QString column = columnNames[i];
			int j = 0;
			while(j < prefix.length() && j < column.length() && prefix.at(j) == column.at(j)) j++;
			prefix = prefix.left(j);
		}

		if(prefix.length() && QString("_.-").contains(prefix.at(prefix.length() - 1)))
			prefix.chop(1);

		valueName = prefix.length() ? prefix : columnNames[0];

		for(const QString & column : columnNames)
			levels.append(column.length() > valueName.length() && column.startsWith(valueName)
						? column.mid(valueName.length()).remove(QRegularExpression("^[_.-]"))
						: column);
	}

	return { { "valueName", valueName }, { "levels", levels } };
}

namespace
{

QString levelsKeyOf(const MeasureGroup * group, WideToLongParams * params)
{
	//The derived levels joined into one comparison key (empty when the group has no columns).
	const QVariantMap meta = params->deriveGroupMeta(group->measureColumns()->entries());
	return meta.value("levels").toStringList().join("\u0001");
}

} // namespace

bool WideToLongParams::levelsConsistent() const
{
	QString reference;
	for(const MeasureGroup * group : _groups)
	{
		if(group->measureColumns()->entries().isEmpty())
			continue;

		const QString levels = levelsKeyOf(group, const_cast<WideToLongParams *>(this));

		if(reference.isEmpty())
			reference = levels;
		else if(levels != reference)
			return false;
	}
	return true;
}

QString WideToLongParams::levelsWarning() const
{
	//The derived (valueName, levels) of every group that has columns - the mismatch message
	//names them, so the user can see WHICH group breaks the shared-occasions rule and why.
	struct GroupLevels
	{
		QString	valueName;
		QString	levels;
	};
	QList<GroupLevels> derived;

	for(const MeasureGroup * group : _groups)
	{
		if(group->measureColumns()->entries().isEmpty())
			continue;

		const QVariantMap meta = deriveGroupMeta(group->measureColumns()->entries());
		derived.append({ meta.value("valueName").toString(), meta.value("levels").toStringList().join(", ") });
	}

	if(derived.isEmpty())
		return tr("Pick the measure columns of at least one group.");

	for(int i = 1; i < derived.size(); i++)
		if(derived[i].levels != derived[0].levels)
			return tr("The measure groups do not share the same levels: the group for '%1' gives (%2), the group for '%3' gives (%4). Every group needs one column per measurement occasion, derived from a shared name prefix.")
					.arg(derived[0].valueName, derived[0].levels, derived[i].valueName, derived[i].levels);

	return QString();
}

void WideToLongParams::addGroup()
{
	MeasureGroup * group = new MeasureGroup(this);
	connect(group->measureColumns(), &RecipeColumnEntries::entriesChanged, this, &WideToLongParams::levelsChanged);
	_groups.push_back(group);
	emit groupsChanged();
}

void WideToLongParams::removeGroup(int index)
{
	if(index < 0 || index >= int(_groups.size()))
		return;

	_groups.erase(_groups.begin() + index);
	emit groupsChanged();
}

void WideToLongParams::fromJson(const Json::Value & params)
{
	_idColumns->fromJson(params.get("idColumns", Json::nullValue));

	for(MeasureGroup * group : _groups)
		group->deleteLater();
	_groups.clear();

	if(params.isMember("measureGroups"))
		for(const Json::Value & groupJson : params["measureGroups"])
		{
			MeasureGroup * group = new MeasureGroup(this);
			group->measureColumns()->fromJson(groupJson.get("measureColumns", Json::nullValue));
			connect(group->measureColumns(), &RecipeColumnEntries::entriesChanged, this, &WideToLongParams::levelsChanged);
			_groups.push_back(group);
		}

	setKeyColumnName(tq(params.get("keyColumnName", "condition").asString()));

	emit groupsChanged();
	emit levelsChanged();
}

Json::Value WideToLongParams::toJson() const
{
	Json::Value params(Json::objectValue);
	params["idColumns"] = _idColumns->toJson();

	Json::Value groups(Json::arrayValue);
	QVariantList referenceLevels;
	for(const MeasureGroup * group : _groups)
	{
		const QVariantMap meta = deriveGroupMeta(group->measureColumns()->entries());
		Json::Value groupJson(Json::objectValue);
		groupJson["measureColumns"]	= group->measureColumns()->toJson();
		groupJson["valueColumnName"]= meta.value("valueName").toString().toStdString();
		groups.append(groupJson);

		//the shared levels (the measurement occasions): the first non-empty group's derivation
		//is the reference - the apply path refuses inconsistent groups before this is called
		if(referenceLevels.empty() && !group->measureColumns()->entries().isEmpty())
			referenceLevels = meta.value("levels").toList();
	}

	Json::Value levels(Json::arrayValue);
	for(const QVariant & level : referenceLevels)
		levels.append(level.toString().toStdString());

	params["measureGroups"]	= groups;
	params["levels"]		= levels;
	params["keyColumnName"]	= _keyColumnName.toStdString();

	return params;
}

// ------------- LongToWideParams -------------

LongToWideParams::LongToWideParams(QObject * parent)
: QObject(parent)
, _idColumns(new RecipeColumnEntries(this))
, _conditionColumns(new RecipeColumnEntries(this))
, _measureColumns(new RecipeColumnEntries(this))
{
}

void LongToWideParams::setRenames(const QVariantMap & renames)
{
	if(renames == _renames)
		return;

	_renames = renames;
	emit renamesChanged();
}

void LongToWideParams::fromJson(const Json::Value & params)
{
	_idColumns->fromJson(params.get("idColumns", Json::nullValue));
	_conditionColumns->fromJson(params.get("conditionColumns", Json::nullValue));
	_measureColumns->fromJson(params.get("measureColumns", Json::nullValue));

	QVariantMap renames;
	if(params.isMember("renames") && params["renames"].isObject())
		for(const std::string & generated : params["renames"].getMemberNames())
			renames[tq(generated)] = tq(params["renames"].get(generated, "").asString());
	setRenames(renames);
}

Json::Value LongToWideParams::toJson() const
{
	Json::Value params(Json::objectValue);
	params["idColumns"]			= _idColumns->toJson();
	params["conditionColumns"]	= _conditionColumns->toJson();
	params["measureColumns"]	= _measureColumns->toJson();

	Json::Value renames(Json::objectValue);
	for(auto it = _renames.constBegin(); it != _renames.constEnd(); ++it)
	{
		const std::string custom = fq(it.value().toString());
		if(!custom.empty() && custom != fq(it.key()))
			renames[fq(it.key())] = custom;
	}
	params["renames"] = renames;

	return params;
}

// ------------- MergeInput -------------

MergeInput::MergeInput(QObject * parent)
: QObject(parent)
, _keyColumns(new RecipeColumnEntries(this))
, _columns(new RecipeColumnEntries(this))
{
}

void MergeInput::setFilterId(int filterId)
{
	if(filterId == _filterId)
		return;

	_filterId = filterId;
	emit filterIdChanged();
}

void MergeInput::setJoinType(const QString & joinType)
{
	if(joinType == _joinType)
		return;

	_joinType = joinType;
	emit joinTypeChanged();
}

// ------------- MergeParams -------------

namespace
{

QStringList columnNamesOf(int filterId)
{
	QStringList out;
	for(const QVariant & info : Workspace::singleton()->dataSetColumnInfoByFilter(filterId))
		out << info.toMap().value("name").toString();
	return out;
}

int dataSetIdOf(int filterId)
{
	return filterId < 0 ? -1 : Workspace::singleton()->filterInfo(filterId).value("dataSetId", -1).toInt();
}

} // namespace

MergeParams::MergeParams(QObject * parent)
: QObject(parent)
{
}

void MergeParams::connectInput(MergeInput * input)
{
	connect(input, &MergeInput::filterIdChanged,	this, &MergeParams::inputsChanged);
	connect(input, &MergeInput::joinTypeChanged,	this, &MergeParams::inputsChanged);
	connect(input->keyColumns(),	&RecipeColumnEntries::entriesChanged, this, &MergeParams::inputsChanged);
	//the other inputs follow the first input's key choice when they have no keys of their own
	connect(input->keyColumns(),	&RecipeColumnEntries::entriesChanged, this, &MergeParams::suggestDefaults);
	connect(input->columns(),		&RecipeColumnEntries::entriesChanged, this, &MergeParams::inputsChanged);
}

int MergeParams::nextUnusedFilterId() const
{
	Workspace *		workspace	= Workspace::singleton();
	const DataSet *	shown		= workspace->shownDataSet();
	const int		shownId		= shown ? shown->id() : -1;

	//The first input preferably is what the shown dataset already reads from (when that is not
	//the dataset itself): that keeps the run anchor where the user put it.
	if(_inputs.empty() && shown && shown->defaultInputFilterId() >= 0)
	{
		const int anchorDataSet = dataSetIdOf(shown->defaultInputFilterId());
		if(anchorDataSet >= 0 && anchorDataSet != shownId)
			return shown->defaultInputFilterId();
	}

	std::set<int> usedDataSets;
	for(const MergeInput * input : _inputs)
		usedDataSets.insert(dataSetIdOf(input->filterId()));

	//inputFilterDropDownList already leaves the shown dataset out, default filters come first
	int fallback = -1;
	for(const QVariant & entry : workspace->inputFilterDropDownList())
	{
		bool		ok			= false;
		const int	filterId	= entry.toMap().value("value").toString().toInt(&ok);
		if(!ok || filterId < 0)
			continue;

		if(fallback < 0)
			fallback = filterId;

		if(!usedDataSets.count(dataSetIdOf(filterId)))
			return filterId;
	}

	return fallback;
}

void MergeParams::addInput()
{
	MergeInput * input = new MergeInput(this);
	input->setFilterId(nextUnusedFilterId());
	if(input->filterId() >= 0)
		input->columns()->setNames(columnNamesOf(input->filterId()));
	connectInput(input);
	_inputs.push_back(input);
	suggestDefaults();
	emit inputsChanged();
}

void MergeParams::ensureDefaultInputs()
{
	while(_inputs.size() < 2)
		addInput();
}

void MergeParams::suggestDefaults()
{
	//Key columns are suggested, never forced: only inputs WITHOUT keys get them, so a user's
	//own key choice is never overwritten.
	std::vector<QStringList> columnsPerInput;
	for(const MergeInput * input : _inputs)
		columnsPerInput.push_back(input->filterId() >= 0 ? columnNamesOf(input->filterId()) : QStringList());

	auto hasAll = [](const QStringList & columns, const QStringList & names)
	{
		for(const QString & name : names)
			if(!columns.contains(name))
				return false;
		return !names.isEmpty();
	};

	//1. the first input has keys: the other inputs take the same-named columns when they have them
	const QStringList firstKeys = _inputs.empty() ? QStringList() : _inputs[0]->keyColumns()->names();
	if(!firstKeys.isEmpty())
	{
		for(size_t i = 1; i < _inputs.size(); i++)
			if(_inputs[i]->keyColumns()->names().isEmpty() && hasAll(columnsPerInput[i], firstKeys))
				_inputs[i]->keyColumns()->setNames(firstKeys);
		return;
	}

	//2. nobody has keys yet: a column every input shares is the natural key - an id-like one
	//(id, ID, subjectId, participant_id...) when there is exactly one, else the only shared one
	if(_inputs.size() < 2)
		return;

	QStringList shared;
	for(size_t i = 0; i < _inputs.size(); i++)
	{
		if(_inputs[i]->filterId() < 0 || !_inputs[i]->keyColumns()->names().isEmpty())
			return;

		if(i == 0)
			shared = columnsPerInput[0];
		else
		{
			QStringList kept;
			for(const QString & name : shared)
				if(columnsPerInput[i].contains(name))
					kept << name;
			shared = kept;
		}
	}

	QString key;
	QStringList idLike;
	for(const QString & name : shared)
	{
		if(name.compare("id", Qt::CaseInsensitive) == 0)
		{
			key = name;
			break;
		}
		if(name.endsWith("id", Qt::CaseInsensitive))
			idLike << name;
	}
	if(key.isEmpty() && idLike.size() == 1)	key = idLike[0];
	if(key.isEmpty() && shared.size() == 1)	key = shared[0];

	if(!key.isEmpty())
		for(MergeInput * input : _inputs)
			input->keyColumns()->setNames({ key });
}

void MergeParams::removeInput(int index)
{
	if(index < 0 || index >= int(_inputs.size()))
		return;

	_inputs[index]->deleteLater();
	_inputs.erase(_inputs.begin() + index);
	emit inputsChanged();
}

void MergeParams::setInputFilter(int index, int filterId)
{
	if(index < 0 || index >= int(_inputs.size()))
		return;

	MergeInput * input = _inputs[size_t(index)];
	if(input->filterId() == filterId)
		return;

	//The previous selections named the previous dataset's columns: start over, with every
	//column included (the usual merge wants them all; unchecking is one click each).
	input->setFilterId(filterId);
	input->keyColumns()->reset();
	input->columns()->setNames(filterId >= 0 ? columnNamesOf(filterId) : QStringList());

	suggestDefaults();
}

QString MergeParams::warning() const
{
	if(_inputs.size() < 2)
		return tr("Add at least two input datasets.");

	int keyCount = -1;
	for(const MergeInput * input : _inputs)
	{
		if(input->filterId() < 0)			return tr("Pick a dataset for every input.");
		if(input->keyColumns()->names().isEmpty())	return tr("Pick the key columns of every input.");

		if(keyCount < 0)					keyCount = int(input->keyColumns()->names().size());
		else if(int(input->keyColumns()->names().size()) != keyCount)
			return tr("Every input needs the same number of key columns (matched positionally against the first input's).");
	}

	return QString();
}

void MergeParams::fromJson(const Json::Value & params)
{
	for(MergeInput * input : _inputs)
		input->deleteLater();
	_inputs.clear();

	if(params.isMember("inputs"))
		for(const Json::Value & inputJson : params["inputs"])
		{
			//the stored shape carries the input's filterId (the generator ignores it) so a
			//restore can re-populate the input dropdowns
			MergeInput * input = new MergeInput(this);
			input->setFilterId(inputJson.get("filterId", -1).asInt());
			input->keyColumns()->fromJson(inputJson.get("keyColumns", Json::nullValue));
			input->columns()->fromJson(inputJson.get("columns", Json::nullValue));

			if(_inputs.size() > 0) //The first input has no join
				input->setJoinType(tq(params["joins"][Json::ArrayIndex(_inputs.size() - 1)].get("type", "inner").asString()));

			connectInput(input);
			_inputs.push_back(input);
		}

	emit inputsChanged();
}

Json::Value MergeParams::toJson() const
{
	Json::Value params(Json::objectValue);
	params["inputs"] = Json::Value(Json::arrayValue);
	params["joins"] = Json::Value(Json::arrayValue);

	for(size_t i = 0; i < _inputs.size(); i++)
	{
		const MergeInput * input = _inputs[i];

		//Input 0 is the run's primary input (bare refs); every further input is a foreign
		//slice: its entries are stamped with the input's provenance here - the state itself
		//stays stamp-free.
		QVariantMap stamp;
		if(i > 0 && input->filterId() >= 0)
			stamp = Workspace::singleton()->filterInfo(input->filterId());

		Json::Value inputJson(Json::objectValue);
		inputJson["filterId"] = input->filterId();

		Json::Value keyColumns = input->keyColumns()->toJson();
		if(!stamp.isEmpty())
			for(Json::ArrayIndex k = 0; k < keyColumns.size(); k++)
			{
				keyColumns[k]["dataSetTitle"]	= fq(stamp.value("dataSetTitle").toString());
				keyColumns[k]["filterName"]		= fq(stamp.value("filterName").toString());
			}
		inputJson["keyColumns"] = keyColumns;

		//A key column is carried by the keys already (renamed to the first input's key names):
		//listing it again among the columns would duplicate it in the merged data.
		Json::Value allColumns = input->columns()->toJson(), columns(Json::arrayValue);
		const QStringList keyNames = input->keyColumns()->names();
		for(const Json::Value & column : allColumns)
			if(!keyNames.contains(tq(column.get("columnName", "").asString())))
				columns.append(column);
		if(!stamp.isEmpty())
			for(Json::ArrayIndex c = 0; c < columns.size(); c++)
			{
				columns[c]["dataSetTitle"]	= fq(stamp.value("dataSetTitle").toString());
				columns[c]["filterName"]	= fq(stamp.value("filterName").toString());
			}
		inputJson["columns"] = columns;

		params["inputs"].append(inputJson);

		if(i > 0)
		{
			Json::Value join(Json::objectValue);
			join["type"] = fq(input->joinType());
			params["joins"].append(join);
		}
	}

	return params;
}
