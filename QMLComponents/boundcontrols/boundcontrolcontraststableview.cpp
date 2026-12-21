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

#include "boundcontrolcontraststableview.h"
#include "controls/tableviewbase.h"
#include "models/listmodelcustomcontrasts.h"

BoundControlContrastsTableView::BoundControlContrastsTableView(TableViewBase* tableView)
	: BoundControlTableView (tableView)
{
}

Json::Value BoundControlContrastsTableView::createJson() const
{
	Json::Value result = Json::Value(Json::arrayValue);
	ListModelCustomContrasts* contrastsModel = qobject_cast<ListModelCustomContrasts*>(_tableView->tableModel());


	Terms variables;
	QVector<QVector<QVariant> > allLables;

	contrastsModel->getVariablesAndLabels(variables, allLables);

	if (variables.size() > 0)
	{
		Json::Value rowNames(Json::arrayValue);

		for (int row = 0; row < allLables[0].length(); row++)
			rowNames.append(fq(contrastsModel->getDefaultRowName(size_t(row))));

		int col = 0;
		for (const Term& variable : variables)
		{
			Json::Value row(Json::objectValue);
			row["name"] = fq(variable.value());
			row["levels"] = rowNames;
			row["isContrast"] = false;

			Json::Value values(Json::arrayValue);
			for (const QVariant & label: allLables[col])
				values.append(fq(label.toString()));
			row["values"] = values;

			col++;

			result.append(row);
		}

		if (_tableView->initialColumnCount() > 0)
		{
			Json::Value defaultValue = _defaultValue();

			for (int colIndex = 0; colIndex < _tableView->initialColumnCount(); colIndex++)
			{
				Json::Value row(Json::objectValue);
				row["name"] = fq(contrastsModel->getDefaultColName(size_t(variables.size() + colIndex)));
				row["levels"] = rowNames;
				row["isContrast"] = true;

				Json::Value values(Json::arrayValue);
				for (size_t i = 0; i < rowNames.size(); i++)
					values.append(defaultValue);
				row["values"] = values;

				result.append(row);
			}
		}
	}

	return result;
}

bool BoundControlContrastsTableView::isJsonValid(const Json::Value &value) const
{
	//A contrasts table needs object rows (with the isContrast flag): non-object entries
	//(e.g. a [null] row from a fuzzed or corrupt options blob) are refused so the value
	//resets to the default instead of ever reaching fillTableTerms.
	if (!BoundControlTableView::isJsonValid(value))
		return false;

	for (const Json::Value & row : value)
		if (!row.isObject())
			return false;

	return true;
}

void BoundControlContrastsTableView::fillTableTerms(const Json::Value &value, ListModelTableViewBase::TableTerms &tableTerms)
{
	BoundControlTableView::fillTableTerms(value, tableTerms);

	//The base skips non-object rows (fuzzed or corrupt options, e.g. a [null] entry) and
	//pushes one colName per *object* row. Our index must count those same rows: counting
	//every element of `value` indexed past the end of colNames and took the desktop down
	//with a qFatal QList-out-of-range (the MixedModels gate-test crashes). The guard is
	//belt-and-braces on top of the isJsonValid rejection of non-object rows.
	int index = 0;
	for (const Json::Value& row : value)
	{
		if (!row.isObject())
			continue;

		if (!row["isContrast"].asBool())
		{
			if (index < int(tableTerms.colNames.size()))
				tableTerms.variables.add(tableTerms.colNames[index]);
		}
		index++;
	}
}

void BoundControlContrastsTableView::fillBoundValue(Json::Value& value, const ListModelTableViewBase::TableTerms& tableTerms) const
{
	BoundControlTableView::fillBoundValue(value, tableTerms);

	int i = 0;
	for (Json::Value& row : value)
	{
		row["isContrast"] = (i >= tableTerms.variables.size());
		i++;
	}
}

