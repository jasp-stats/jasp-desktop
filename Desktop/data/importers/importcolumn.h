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
	virtual			std::string			valueLookupAsShown(size_t row)			const	{ return valueLookup(row); } ///< valueLookup(row) with numbers written the way the data shows them, for a sync to compare with Column::getValue (see Column::isColumnDifferentFromStringLookUps)
	virtual const	stringset		&	allEmptyValuesAsStrings()				const	{ static stringset a; return a; }
	virtual			columnType			getColumnType()							const	{ return columnType::unknown; }
	virtual			std::string			currencyCode()							const	{ return ""; } ///< ISO 4217 code when this import column is known to be currency
	virtual			std::string			timezone()								const	{ return ""; } ///< IANA timezone id when this import column is a datetime in a known zone
	virtual			int					parseFailureCount()						const	{ return 0; } ///< rows that could not be parsed as the decided type (see CSVImportColumn)
			const	std::string		&	title()									const;
			const	std::string		&	name()									const;
			void						setName(const std::string & name);
			void						setTitle(const std::string & title);
			bool						containsAnythingAtAll();
			void						finish(bool doCallback = true);

signals:
			void						finished(ImportColumn *, bool doCallback);
					
protected:
	ImportDataSet * _importDataSet;
	std::string		_name,
					_title;
	bool			_imported = true;
};

#endif // IMPORTCOLUMN_H
