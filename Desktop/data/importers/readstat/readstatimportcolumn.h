#ifndef ReadStatImportColumn_H
#define ReadStatImportColumn_H

#include "readstat_windows_helper.h"
#include "readstat.h"
#include "../importcolumn.h"

class ReadStatImportDataSet;

/// Which stats-package family the file comes from: identical print formats mean different epochs
/// there (SPSS "DATE" is seconds since 1582-10-14, SAS/Stata "DATE9." days since 1960-01-01).
enum class readstatFamily { spss, sas, stata };

///
/// Stores relevant information for a column being imported through ReadStat.
/// Tries to stay true to the datatypes as defined in the sourcefile
/// With a bit of luck it also imports the missing values per column
class ReadStatImportColumn : public ImportColumn
{
public:

	static	double				spssEpochOffsetSeconds();	///< seconds between 1582-10-14 and 1970-01-01
	static	double				sasEpochOffsetDays();		///< days between 1960-01-01 and 1970-01-01
	/// Classifies a readstat print format (e.g. "DATE11", "DOLLAR12.2", "%td", "MMDDYY10.") into a
	/// JASP column type plus a linear conversion (canonical = raw * valueScale + valueOffset; note
	/// valueOffset is in the same unit the scale converts TO). The family matters because the same
	/// format spellings mean different epochs per package. Unknown formats change nothing: the
	/// measure-based type and the raw values are kept.
	static	void				classifyReadStatFormat(const std::string & format, readstatFamily family, columnType & colType, std::string & currencyCode, bool & convert, double & valueOffset, double & valueScale);

                ReadStatImportColumn(readstat_variable_t * readstat_var, ReadStatImportDataSet* importDataSet, std::string name, std::string title, std::string labelsID, columnType columnType = columnType::unknown);
				~ReadStatImportColumn()							override;

			size_t						size()									const	override;
			columnType					getColumnType()							const	override	{ return _type; }
			const stringvec				allValuesAsStrings()					const	override;
			const stringvec				allLabelsAsStrings()					const	override	{ return labels();			}
			std::string					valueLookup(size_t row)					const override;
			std::string					labelLookup(size_t row)					const override;
			const stringset		&		allEmptyValuesAsStrings()				const	override	{ return emptyValues();		}
			bool						hasLabels()								const				{ return _labelsID != "";	}
			const std::string	&		labelsID()								const				{ return  _labelsID;		}

			void						addValue(const readstat_value_t & val);
			
			void						addLabel(const std::string		& val,	const std::string & label);

			void				addMissingValue(const std::string & missing);
			void				setType(columnType newType);

			/// Date/datetime values arrive as raw numbers in the source package's own epoch
			/// (SPSS: seconds since 1582-10-14, SAS/Stata: days or ms since 1960-01-01). Setting
			/// a linear conversion makes addValue rewrite each numeric value to JASP's canonical
			/// days-since-1970 / seconds-since-1970-UTC: canonical = raw * valueScale + valueOffset.
			void				setNumericConversion(double valueOffset, double valueScale);
			std::string			currencyCode()		const	override	{ return _currencyCode; }
			void				setCurrencyCode(const std::string & code)	{ _currencyCode = code; }


			std::string			valueAsString(size_t row)	const;
	static	std::string			readstatValueToString(const readstat_value_t & val);

			const stringvec	&	values()		const { return _values;	}
			const stringvec		labels()		const;
			const stringset	&	emptyValues()	const { return _missing; }


			void						tryNominalMinusText();

private:
    ReadStatImportDataSet   *   _readstatDataSet    = nullptr;
    readstat_variable_t		*	_readstatVariable   = nullptr;
	std::string					_labelsID;
	columnType					_type;
	stringvec					_values;
	stringset					_missing;
	strstrmap					_strLabelsMap;
	bool						_convertValues	= false;
	double						_valueOffset	= 0.0,
								_valueScale		= 1.0;
	std::string					_currencyCode;
	//stringvec					_labels;
};

#endif // ReadStatImportColumn_H
