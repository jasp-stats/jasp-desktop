#ifndef IMPORTCOLUMN_H
#define IMPORTCOLUMN_H

#include <QObject>
#include <string>
#include <map>
#include <vector>
#include "columntype.h"
#include "columnutils.h"

class ImportDataSet;


///
/// Base class for all columns during import
/// It has some utility functions and defines the interface that is used to convert all this to the "real" dataset in memory in JASP
class ImportColumn : public QObject
{
	Q_OBJECT
public:
										ImportColumn(ImportDataSet* importDataSet, const std::string & name,  const std::string & title = "");
	virtual								~ImportColumn();

	virtual			size_t				size()									const = 0;
	virtual const	stringvec			allValuesAsStrings()					const = 0;
	virtual const	stringvec			allLabelsAsStrings()					const	{ return {}; };
	virtual			std::string			valueLookup(size_t row)					const = 0;
	virtual			std::string			labelLookup(size_t row)					const	{ return ""; }
	virtual			bool				valuesUseLocale()						const	{ return true; } ///< False when valueLookup writes numbers the way C does, see CSVImportColumn
	virtual			ColumnUtils::toDoubleF	readNumbersAs()						const	{ return nullptr; } ///< Reads a number the way the importing file writes them (the locale picked in the csv preview), empty when the file writes them like the interface does - the Column needs it to parse currency amounts the same way (see Column::_parseStoredStringForType)
	virtual			bool				readNumber(const std::string & text, double & number)	const; ///< text as a plain number, read with readNumbersAs() when set, else the way the interface (or C) writes numbers; inf/nan stay text
	virtual			bool				amountOf(const std::string & text, double & amount)		const; ///< text as a plain amount: currencyCode() and whitespace stripped, the rest read with readNumbersAs()
	virtual			std::string			canonicalNumberString(double number)	const; ///< A canonical number written the way valueLookup hands numbers on (C when readNumbersAs() is set, else the interface shape without separators)

	///What the file's own content says a column is, read with the same functions the import (and a user edit) will use: every value a
	///date (ISO or the interface locale's short format) -> date, or datetime when a time part shows up behind the date; every value an
	///amount with a currency sign or code word -> currency, with the most common code among them. Anything else is unknown and left to
	///the usual sniffing. Deterministic per file, so a sync re-derives exactly what the import decided - nothing needs persisting.
	///
	///Detection runs over a SAMPLE (the first detectionSampleMax values of the column), not over
	///every value: on million-row files, per-value date parsing and sign scanning cost more than
	///loading the entire file. Unknown column types get their definitive typing from the Column
	///itself during the import anyway (see Column::initFromLookups), so a sampled detection is
	///all the import side needs.
	static std::pair<columnType, std::string>	detectColumnType(const stringvec & values, ColumnUtils::toDoubleF readNumbersAs = nullptr);
	virtual			std::string			valueLookupAsShown(size_t row)			const	{ return valueLookup(row); } ///< valueLookup(row) with numbers written the way the data shows them, for a sync to compare with Column::getValue (see Column::isColumnDifferentFromStringLookUps)
	virtual const	stringset		&	allEmptyValuesAsStrings()				const	{ static stringset a; return a; }
	virtual			columnType			getColumnType()							const; ///< What the file's own content says (see detectColumnType), detected over a sample of allValues once and cached; a subclass that knows better - the file declared a type, or the csv preview decided - overrides it
	virtual			std::string			currencyCode()							const; ///< ISO 4217 code when getColumnType() reads currency, else ""
	virtual			std::string			timezone()								const	{ return ""; } ///< IANA timezone id when this import column is a datetime in a known zone
			const	std::string		&	title()									const;
			const	std::string		&	name()									const;
			void						setName(const std::string & name);
			void						setTitle(const std::string & title);
			bool						containsAnythingAtAll();
			void						finish(bool doCallback = true);

	static constexpr size_t	detectionSampleMax	= 1000; ///< Detection samples this many values from the head of the column (see detectColumnType): on million-row files per-value parsing cost more than loading the whole file

signals:
			void						finished(ImportColumn *, bool doCallback);

protected:
	ImportDataSet * _importDataSet;
	std::string		_name,
					_title;
	bool			_imported = true;

private:
	void			_detectColumnType()						const; ///< Runs detectColumnType over the whole column, once (see getColumnType)

	mutable bool			_detected		= false;
	mutable columnType		_detectedType	= columnType::unknown;
	mutable std::string		_detectedCode;
};

#endif // IMPORTCOLUMN_H
