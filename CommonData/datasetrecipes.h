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
#ifndef DATASETRECIPES_H
#define DATASETRECIPES_H

#include <json/json.h>
#include <string>

/// The dataset recipes (computedDataSetType::longToWide / wideToLong / merge): each turns its
/// parameters - stored in the dataset's constructorJson as {"recipe": ..., "params": {...}} -
/// into the R code a computed-dataset run evaluates.
///
/// All generators emit BASE R only (reshape / merge / paste / data.frame / names / c): tidyr and
/// dplyr live in module libraries, which are only on the engine's search path while their module
/// is loaded - recipe code must always run. The encoding discipline: column references are emitted
/// bare (the run's own slice = the primary input) or as qualified surface forms (foreign slices -
/// the sidecar scan stamps those filter ids); every constructed frame is renamed to literal names
/// immediately, so all downstream string arguments (reshape's idvar/varying, merge's by) never
/// touch the encoded-token namespace.
namespace DataSetRecipes
{
	struct ColumnRef
	{
		std::string	columnName;
		std::string	dataSetTitle;	///< "" = bare (the run's own slice); otherwise the qualified surface form
		std::string	filterName;		///< only meaningful with a stamp; "" = that dataset's default filter
		int			columnType = -1;///< requested type of the data as it enters the operation (constructor-style transform-on-demand override); -1 = as-is (the column's own type)

		bool operator==(const ColumnRef & other) const
		{
			return columnName == other.columnName && dataSetTitle == other.dataSetTitle
				&& filterName == other.filterName && columnType == other.columnType;
		}
	};

	///< A bare column name (optionally the encoded `Name.Type` token + as.character/as.integer
	///< wrap when a type override is set), or the full qualified surface form
	///< "DS"."Filter"."Column"("Type") for a stamped reference. The bare/qualified split
	///< decides which slices the run loads.
	std::string	rColumnRef(const ColumnRef & ref);

	///< The "DS"."Filter"."Column" surface form of a column of some OTHER dataset: how a pane
	///< stores a foreign column in its params. `columnType > 0` adds the ("Type") tail, which
	///< makes the run transform the foreign data to that type on demand.
	std::string	qualifiedColumnRef(const std::string & dataSetTitle, const std::string & filterName, const std::string & columnName, int columnType = -1);

	///< ColumnRef <-> the params json entry shape ({columnName, columnType?, dataSetTitle?,
	///< filterName?}) - the one serialization the pane models and the generators share, so
	///< stored constructorJson keeps round-tripping through both.
	Json::Value	columnRefToJson(const ColumnRef & ref);
	ColumnRef	columnRefFromJson(const Json::Value & json);
	///< The entries array <-> json (empty/garbage entries are dropped, like columnRefArray did).
	Json::Value	columnRefArrayToJson(const std::vector<ColumnRef> & refs);
	std::vector<ColumnRef>	columnRefArrayFromJson(const Json::Value & array);

	///< Throws std::runtime_error with a ready-to-show message when the params are incomplete.
	std::string	longToWideRCode(const Json::Value & params);
	std::string	wideToLongRCode(const Json::Value & params);
	std::string	mergeRCode(const Json::Value & params);
}

#endif // DATASETRECIPES_H
