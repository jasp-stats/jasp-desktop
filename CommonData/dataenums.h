#ifndef DATASETPACKAGEENUMS_H
#define DATASETPACKAGEENUMS_H

#include "enumutilities.h"

///Special roles for the different submodels of DataSetPackage. If both maxColString and columnWidthFallback are defined by a model DataSetView will only use maxColString. selected is now only used in ColumnModel, but defined here for convenience.
DECLARE_ENUM(
	dataPkgRoles,
	name = 256, //hardcoded Qt::UserRole
	title,
	label,
	value, 
	lines, 
	filter,
	selected, 
	columnType, 
	description, 
	maxColString, 
	noSepaDisplay, // basically "display" but then without the nice separators
	shadowDisplay, 
	valueLabelPair, 
	maxRowHeaderString, 
	computedColumnError,
	computedColumnIsInvalidated, 
	nonFilteredNumericValuesCount,
	maxColumnHeaderString, 
	columnWidthFallback, 
	computedColumnType, 
	nonFilteredLevels,
	columnIsComputed, 
	labelsHasFilter, 
	columnPkgIndex, 
	valuesStrList, 
	valuesDblList, 
	inEasyFilter, 
	totalLevels,
	previewScale,
	previewOrdinal,
	previewNominal,
	id,
	columnCurrencySymbol, ///< the currency symbol of a currency column ("" otherwise), for the data-editor header glyph
	previewCurrency, ///< preview of a column rendered/reparsed as a currency column (new-type previews)
	previewDate, ///< preview of a column rendered/reparsed as a date column
	previewDatetime, ///< preview of a column rendered/reparsed as a datetime column
	columnWidthOverride ///< The user-dragged display width in pixels (from Column::displayWidth), or a null QVariant for auto width
);

DECLARE_ENUM(dataSetBaseNodeType,	unknown, dataSet, filter, column, label, workspace);

#endif // DATASETPACKAGEENUMS_H
