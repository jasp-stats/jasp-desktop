#ifndef MINITABOLDIMPORTCOLUMN_H
#define MINITABOLDIMPORTCOLUMN_H

#include "../importcolumn.h"

///
/// Stores the relevant information of a column read from a Minitab file
/// (.mtw/.mpj/.mtp) through the mtw-ffi library. Numeric cells arrive as
/// doubles (NaN is a missing cell, Minitab's universal "*" sentinel), text
/// cells as strings (a blank "" is missing, just like in JASP itself).
///
/// The file's own type opinion (mtw_column_data_type: 1 = numeric, 2 = date,
/// 3 = text) decides the column type, exactly like the ReadStat importers keep
/// the file's declared print formats. A date column stores f64 day serials on
/// the Excel-compatible epoch (serial 1 = 1900-01-01, the time as the
/// fractional day part); the linear conversion set at construction rewrites
/// each value to JASP's canonical form while it is added (date: days since
/// 1970-01-01, datetime: seconds since 1970-01-01 UTC), the same engine the
/// ReadStat date columns go through.
class MinitabOldImportColumn : public ImportColumn
{
public:
							MinitabOldImportColumn(ImportDataSet * importDataSet, const std::string & name, columnType type, double valueOffset = 0.0, double valueScale = 1.0);
							~MinitabOldImportColumn()	override;

			size_t			size()										const	override	{ return _values.size(); }
			columnType		getColumnType()								const	override	{ return _type; }
			const stringvec	allValuesAsStrings()						const	override	{ return _values; }
			std::string		valueLookup(size_t row)						const	override	{ return row < _values.size() ? _values[row] : ""; }
			const stringset	&	allEmptyValuesAsStrings()			const	override	{ return _missing; }

			void			addValue(double value);					///< NaN is stored as a missing value; a date column converts the Minitab day serial first (canonical = raw * _valueScale + _valueOffset)
			void			addValue(const std::string & value);	///< "" stays a blank, JASP treats it as missing
			void			reserve(size_t size)							{ _values.reserve(size); }

	/// Days between the Minitab/Excel serial epoch (serial 0 = 1899-12-30) and
	/// JASP's canonical 1970-01-01: 25569, computed from QDate so no
	/// hand-counted constant can drift.
	static	double		minitabEpochOffsetDays();

private:
	stringvec				_values;
	stringset				_missing;
	columnType				_type;
	double					_valueOffset,
							_valueScale;
};

#endif // MINITABOLDIMPORTCOLUMN_H
