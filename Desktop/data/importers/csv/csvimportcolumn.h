#ifndef CSVIMPORTCOLUMN_H
#define CSVIMPORTCOLUMN_H

#include "../importcolumn.h"
#include <set>
#include "columnutils.h"

///
/// Storing a column during import of a CSV.
/// When the csv preview picked the locale the numbers of the file are written in (readNumbersAs, see CsvPreviewModel), a value is read
/// in that locale or else the way C writes numbers, but never in the locale of the interface: text that locale does not take for a number
/// stays text. valueLookup then hands a number over written the way C writes it, which the column reads without any locale (valuesUseLocale),
/// and valueLookupAsShown writes it the way the data shows numbers, for a sync to compare with.
/// The csv preview also decides per column what it is (currency, date or datetime, detected from the data or picked by the user, see
/// CsvPreviewModel): getColumnType hands that decision to the Column, and valueLookup converts the values to JASP's canonical form for it
/// (days-since-1970 / epoch-seconds-UTC / plain amounts), the way the ODS importer does for its date columns.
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
	std::string				valueLookupAsShown(size_t row)			const	override;
			void			addValue(const std::string &value);
	const	stringvec	&	getValues()								const;

			void			setDecidedType(columnType decided, const std::string & currencyCode);	///< What the csv preview decided this column is (see CsvPreviewModel)
			columnType		getColumnType()							const	override	{ return _decidedType; }
	std::string				currencyCode()							const	override	{ return _decidedType == columnType::currency ? _currencyCode : ""; }	///< ISO 4217 code detected from the symbols seen, empty when unknown
	int						parseFailureCount()						const	override	{ return int(_failedRows.size()); }


private:
	bool					_readNumber(const std::string & text, double & number) const;
	bool					_amountOf(const std::string & text, double & amount)	const;	///< A raw value as a plain amount, read the way this file writes numbers
	std::string				_canonicalNumberString(double number)	const;	///< A canonical number written the way valueLookup writes numbers

	stringvec				_data;
	ColumnUtils::toDoubleF	_readNumbersAs;	///< Reads numbers in the locale picked for this file in the csv preview, empty when none was picked
	columnType				_decidedType	= columnType::unknown;
	std::string				_currencyCode;
	mutable std::set<size_t> _failedRows;	///< rows whose value could not be parsed as the decided type (see parseFailureCount)

};

#endif // CSVIMPORTCOLUMN_H
