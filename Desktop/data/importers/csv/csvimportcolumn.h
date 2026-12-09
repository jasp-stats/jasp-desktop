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
/// valuesUseLocale). The csv preview can also decide per column what it is (currency, date or datetime, detected from the data or picked
/// by the user, see CsvPreviewModel): getColumnType hands that decision to the Column. Without a decision the column detects it from the
/// file's own content (see detectColumnType), deterministically, so a sync re-derives exactly what the import did.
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

			void			setDecidedType(columnType decided, const std::string & currencyCode);	///< What the csv preview decided this column is (see CsvPreviewModel); wins over what the file's own content says
			columnType		getColumnType()							const	override;	///< The decided type, or else what detectColumnType reads from the file's own content
	std::string				currencyCode()							const	override;	///< ISO 4217 code of the decided or detected currency, empty when unknown
	int						parseFailureCount()						const	override	{ return int(_failedRows.size()); }

	/// What the file's own content says a column is, read with the same functions the import (and a user edit) will use: every value a
	/// date (ISO or the interface locale's short format) -> date, or datetime when a time part shows up behind the date; every value an
	/// amount with a currency sign or code word -> currency, with the most common code among them. Anything else is unknown and left to
	/// the usual sniffing. Deterministic per file, so a sync re-derives exactly what the import decided - nothing needs persisting.
	static std::pair<columnType, std::string>	detectColumnType(const stringvec & values, ColumnUtils::toDoubleF readNumbersAs = nullptr);

private:
	bool					_readNumber(const std::string & text, double & number) const;
	bool					_amountOf(const std::string & text, double & amount)	const;	///< A raw value as a plain amount, read the way this file writes numbers
	void					_detectType()							const;	///< Runs detectColumnType over the whole column, once

	stringvec				_data;
	ColumnUtils::toDoubleF	_readNumbersAs;	///< Reads numbers in the locale picked for this file in the csv preview, empty when none was picked
	columnType				_decidedType	= columnType::unknown;
	std::string				_currencyCode;
	mutable bool			_detected		= false;
	mutable columnType		_detectedType	= columnType::unknown;
	mutable std::string		_detectedCode;
	mutable std::set<size_t> _failedRows;	///< rows whose value could not be parsed as the decided type (see parseFailureCount)

};

#endif // CSVIMPORTCOLUMN_H
