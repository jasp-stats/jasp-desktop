#ifndef CSVIMPORTCOLUMN_H
#define CSVIMPORTCOLUMN_H

#include "../importcolumn.h"
#include <set>
#include "columnutils.h"

///
/// Storing a column during import of a CSV.
/// When the csv preview picked the locale the numbers of the file are written in (readNumbersAs, see CsvPreviewModel), a value is read
/// in that locale or else the way C writes numbers, but never in the locale of the interface: text that locale does not take for a number
/// stays text. valueLookup hands the file's text on exactly as it was written: the Column parses it the way it reads its own type (see
/// Column::setValues), so import, sync and user edits all interpret identically, and a later type change never needs a reconvert. Only
/// plain numbers are normalized when this file's numbers are read in a locale of their own - the Column cannot know that locale (see
/// valuesUseLocale). What each column is comes from the file's own content (see ImportColumn::getColumnType), deterministically, so a
/// sync re-derives exactly what the import did.
class CSVImportColumn : public ImportColumn
{
public:
							CSVImportColumn(ImportDataSet* importDataSet, std::string name);
							CSVImportColumn(ImportDataSet* importDataSet, std::string name, long reserve, ColumnUtils::toDoubleF readNumbersAs = nullptr);
							~CSVImportColumn()	override;

			size_t			size()									const	override;
	const	stringvec		allValuesAsStrings()					const	override	{ return _data; }
	std::string				valueLookup(size_t row)					const	override;
			bool			valuesUseLocale()						const	override	{ return !_readNumbersAs; }
	ColumnUtils::toDoubleF	readNumbersAs()							const	override	{ return _readNumbersAs; }
			void			addValue(const std::string &value);
	const	stringvec	&	getValues()								const;

private:
	stringvec				_data;
	ColumnUtils::toDoubleF	_readNumbersAs;	///< Reads numbers in the locale picked for this file in the csv preview, empty when none was picked

};

#endif // CSVIMPORTCOLUMN_H
