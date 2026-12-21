#ifndef COLUMNTYPE_H
#define COLUMNTYPE_H
#include "enumutilities.h"

/// Appending new values to this enum is fine, but never insert/reorder existing ones:
/// the positional icon table (QColumnUtils::getColumnTypesWithIcons) is indexed by these values,
/// and the ColumnEncoder mint assigns its tokens in this order. NB: every appended variant shifts
/// all later columns' minted token indices - persisted result tokens keep decoding because the
/// legacy decoder pins the RELEASED variant triple (ColumnEncoder::LEGACY_TYPED_VARIANTS), so a
/// release that appends must pin its own triple the same way.
DECLARE_ENUM(columnType,				unknown = 0, scale = 1, ordinal = 2, nominal = 3, nominalText = 4,
										currency = 5, date = 6, datetime = 7);
DECLARE_ENUM(columnTypeChangeResult,	changed, cannotConvertStringValueToInteger, cannotConvertStringValueToDouble, cannotConvertDoubleValueToInteger, generatedFromAnalysis, unknownError);
DECLARE_ENUM(computedColumnType,		notComputed, rCode, constructorCode, analysis, analysisNotComputed);
DECLARE_ENUM(computedDataSetType,		notComputed, rCode, constructorCode, longToWide, wideToLong, merge); ///< how a whole DataSet is defined: plain data, R code (data.frame), the easy constructor (which generates that R code), or a recipe (long-to-wide, wide-to-long, merge - panes that write parameters into constructorJson and generate the R).
DECLARE_ENUM(dbDbl,						nan, inf, neg_inf);
DECLARE_ENUM(dropLevelsType,			noChoice = 0, drop = 1, keep = 2); /// noChoice means the user hasnt (implicitly) picked dropping over keeping levels.
DECLARE_ENUM(varIconType,				DefaultIconType, DisabledIconType, InactiveIconType, TransformedIconType );
DECLARE_ENUM(varInfoType,				VariableType, VariableNames, DataSetRowCount, Labels, DoubleValues, NameRole, DataSetValue, DataSetValues, MaxWidth, SignalsBlocked, DataAvailable, TotalNumericValues, TotalLevels, PreviewScale, PreviewOrdinal, PreviewNominal, DataSetPointer, ColumnDescription,
										PreviewCurrency, PreviewDate, PreviewDatetime);

/// True for the types whose value lives in a single double: scale itself, and the
/// currency/date/datetime family (amounts, days-since-1970, epoch-seconds-UTC). These render
/// their values through Column::doubleToDisplayString instead of through labels, and are the
/// "numeric-like" types for level guards and numeric-only checks.
inline bool columnTypeIsNumeric(columnType t)
{
	return t == columnType::scale || t == columnType::currency || t == columnType::date || t == columnType::datetime;
}

/// The semantic unit a *stored* cell carries (storage v2): cells are self-describing so
/// a column-type change is a pure metadata flip and interpretation happens at read. `Plain` is an
/// unmarked double (scale/currency amounts, and any legacy cell). The DB spellings are written by
/// DatabaseInterface::_doubleTroubleBinder and read back by its reader: `##N##` = days since
/// 1970-01-01, `#N#` = epoch seconds UTC, `"…"` = a JASP string (quotes added at bind time,
/// stripped on read). Only meaningful where the cell holds a double; text rows are
/// self-identifying (and keep Plain, where the marker is simply unused).
enum class ValueMarker : uint8_t
{
	Plain,
	Days,
	Seconds
};

#endif // COLUMNTYPE_H
