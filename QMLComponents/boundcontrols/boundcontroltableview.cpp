//
// Copyright (C) 2013-2021 University of Amsterdam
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

#include "boundcontroltableview.h"
#include "controls/tableviewbase.h"
#include "models/listmodeltableviewbase.h"

BoundControlTableView::BoundControlTableView(TableViewBase* tableView)
	: BoundControlBase(tableView), _tableView(tableView)
{
}

bool BoundControlTableView::isJsonValid(const Json::Value &value) const
{
	return value.isArray();
}

Json::Value BoundControlTableView::createJson() const
{
	Json::Value result(Json::arrayValue);

	Terms terms = _tableView->model()->getSourceTerms();

	Json::Value levels(Json::arrayValue);

	for (const Term& term : terms)
		levels.append(fq(term.value()));

	for (int row = int(terms.size()); row < _tableView->initialRowCount(); row++)
		levels.append(fq(_tableView->tableModel()->getDefaultRowName(size_t(row))));

	for (int colIndex = 0; colIndex < _tableView->initialColumnCount(); colIndex++)
	{
		Json::Value row(Json::objectValue);
		row["levels"] = levels;
		row["name"] = fq(_tableView->tableModel()->getDefaultColName(size_t(colIndex)));

		Json::Value values(Json::arrayValue);
		for (int rowIndex = 0; rowIndex < int(levels.size()); rowIndex++)
			values.append(_defaultValue(colIndex, rowIndex));

		row["values"] = values;
		result.append(row);
	}

	return result;
}

void BoundControlTableView::fillTableTerms(const Json::Value &value, ListModelTableViewBase::TableTerms &tableTerms )
{
	int index = 0;

	for (const Json::Value& row : value)
	{
		//const operator[]/asString throw on non-object rows and non-string entries (e.g.
		//fuzzed garbage in an options table), so skip anything that is not shaped as a row.
		if (!row.isObject())
			continue;

		tableTerms.colNames.push_back(tq(row["name"].asString()));
		if (index == 0)
		{
			for (const Json::Value& level : _asArray(row["levels"]))
				tableTerms.rowNames.push_back(tq(level.asString()));
		}
		tableTerms.values.push_back({});
		for (const Json::Value& value : _asArray(row["values"]))
		{
			//bool/null/objects are not representable in a table cell, but they must keep their place as an
			//empty cell: skipping them would move every following value of this column up a row.
			QVariant val;
			if (value.isInt())			val = value.asInt();
			else if (value.isDouble())	val = value.asDouble();
			else if (value.isString())	val = tq(value.asString());
			tableTerms.values[tableTerms.values.size() - 1].push_back(val);
		}

		if (_tableView->tableModel()->isRCodeColumn(index))
			setIsRCode("values");
		index++;
	}

}

Json::Value BoundControlTableView::_asArray(const Json::Value &value)
{
	if (value.isArray() || value.isNull())
		return value;

	Json::Value array(Json::arrayValue);
	array.append(value);

	return array;
}

void BoundControlTableView::bindTo(const Json::Value &value)
{
	BoundControlBase::bindTo(value);

	ListModelTableViewBase::TableTerms tableTerms(_tableView->tableModel());
	QMap<QString, QString> extra;

	fillTableTerms(value, tableTerms);

	_tableView->tableModel()->initTableTerms(tableTerms);
}

void BoundControlTableView::fillBoundValue(Json::Value &boundValue, const  ListModelTableViewBase::TableTerms &tableTerms) const
{
	Json::Value levels(Json::arrayValue);
	for (const QString& rowName : tableTerms.rowNames)
		levels.append(fq(rowName));

	for (int colIndex = 0; colIndex < tableTerms.colNames.size(); colIndex++)
	{
		Json::Value row(Json::objectValue);
		row["name"] = fq(tableTerms.colNames[colIndex]);
		row["levels"] = levels;

		Json::Value values(Json::arrayValue);
		for (const QVariant& val : tableTerms.values[colIndex])
		{
			if (val.typeId() == QMetaType::Int)			values.append(val.toInt());
			else if (val.typeId() == QMetaType::Double)	values.append(val.toDouble());
			else										values.append(fq(val.toString()));
		}
		row["values"] = values;

		boundValue.append(row);
	}
}

Json::Value BoundControlTableView::createEngineValue() const
{
	//Same builder the write path uses (resetBoundValue): live TableTerms through the virtual
	//fillBoundValue - see the header.
	Json::Value boundValue(Json::arrayValue);
	fillBoundValue(boundValue, _tableView->tableModel()->tableTerms());
	return boundValue;
}

Json::Value BoundControlTableView::_defaultValue(int colIndex, int rowIndex) const
{
	Json::Value result;
	QVariant defaultValue = _tableView->defaultValue(colIndex, rowIndex);

	JASPControl::ItemType itemType = _tableView->itemTypePerItem(colIndex, rowIndex);

	if (itemType == JASPControl::ItemType::Double)
		result = defaultValue.toDouble();
	else if (itemType == JASPControl::ItemType::Integer)
		result = defaultValue.toInt();
	else
		result = fq(defaultValue.toString());

	return result;
}

void BoundControlTableView::resetBoundValue()
{
	setBoundValue(createEngineValue());
}
