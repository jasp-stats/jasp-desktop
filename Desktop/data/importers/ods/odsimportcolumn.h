/*
	Copyright (C) Copyright (C) 2013-2018 University of Amsterdam

	This program is free software: you can redistribute it and/or modify
	it under the terms of the GNU General Public License as published by
	the Free Software Foundation, either version 2 of the License, or
	(at your option) any later version.

	This program is distributed in the hope that it will be useful,
	but WITHOUT ANY WARRANTY; without even the implied warranty of
	MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
	GNU General Public License for more details.

	You should have received a copy of the GNU General Public License
	along with this program.  If not, see <http://www.gnu.org/licenses/>.


	File created by patrick, on 11-01-2017
	Original file name was odsimportcolumn.cpp
*/

#ifndef ODSIMPORTCOLUMN_H
#define ODSIMPORTCOLUMN_H

#include "../importcolumn.h"
#include "odsimportdataset.h"
#include "odssheetcell.h"

#include <set>


namespace ods
{
class ODSImportDataSet;

class ODSImportColumn : public ImportColumn
{
public:
	typedef std::map< int, size_t > CellIndex;

	// The empty value for a cell.
	static const ODSSheetCell EmptySheetCell;

	// The constainer used to hold rows within the column.
	typedef std::vector<ODSSheetCell>	Cases;

	ODSImportColumn(ODSImportDataSet* importDataSet, int columnNumber, std::string name);
	virtual ~ODSImportColumn();

	size_t size() const override;

	const stringvec			allValuesAsStrings()					const	override;
	const stringvec			allLabelsAsStrings()					const	override;
	std::string				valueLookup(size_t row)					const override;
	std::string				labelLookup(size_t row)					const override;

	inline bool hasCell(size_t row) const
	{
		return (_index.find(row) != _index.end());
	}

	void createSpace(size_t row);

	void setValue(int row, const std::string& data, XmlDatatype type = odsType_unknown, const std::string & currencyCode = "");

	void setComment(int row, const std::string& data);

	const ODSSheetCell &getCell(int row) const { return _rows.at(row); }

	std::string			currencyCode()						const	override;	///< ISO 4217 code seen most often among the office:currency attributes of the cells (currency columns only, "" when none)

	/// All-non-empty date/time cells -> date/datetime (canonical values via valueLookup), all
	/// currency cells -> currency, anything else -> unknown so the usual sniffing decides.
	columnType	getColumnType() const override;


private:
	Cases				_rows;

	
	CellIndex			_index;		///< cell indexes indexed by row.
	int					_columnNumber; //<- We know our own column number
	mutable columnType	_columnType = columnType::unknown; // Our column type.
	mutable bool		_typeDecided = false;
	mutable size_t		_nonEmptyCount = 0,
						_dateCount = 0,
						_dateWithTimeCount = 0,
						_currencyCount = 0;
	mutable std::map<std::string, int>	_currencyCodes;	///< How often each office:currency code turned up among the cells (see currencyCode)
	std::string			_canonicalDateValue(const std::string & raw, bool withTime) const;


};

} // end namespace.
#endif // sentinel ODSIMPORTCOLUMN_H
