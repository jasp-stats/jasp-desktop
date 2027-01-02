#include "scriptconstructorregistry.h"
#include "columntype.h"
#include <QCoreApplication>

ScriptParamDef ScriptParamDef::fromRaw(const std::string & rawName, const stringvec & rawDropKeys)
{
	ScriptParamDef out;
	out.name		= rawName;
	out.dropKeys	= rawDropKeys;
	out.optional	= rawName.size() > 0 && rawName[0] == '?';

	if(out.optional)
		out.name = rawName.substr(1);

	return out;
}

static QString logicalSuffixToolTip(const QString & toolTip, bool logicalSuffix, ScriptConstructorMode mode)
{
	const QString translated = QCoreApplication::translate("ScriptConstructorRegistry", toolTip.toUtf8().constData());

	if(!logicalSuffix)
		return translated;

	return translated.arg(mode == ScriptConstructorMode::Filter
		? QCoreApplication::translate("ScriptConstructorRegistry", "returns logicals and can be the root of a filter formula")
		: QCoreApplication::translate("ScriptConstructorRegistry", "returns logicals"));
}

stringvec ScriptOperatorDef::dropKeysLeft(ScriptConstructorMode mode) const
{
	return mode == ScriptConstructorMode::Filter ? dropKeysLeftFilter : dropKeysLeftColumn;
}

stringvec ScriptOperatorDef::dropKeysRight(ScriptConstructorMode mode) const
{
	return mode == ScriptConstructorMode::Filter ? dropKeysRightFilter : dropKeysRightColumn;
}

bool ScriptOperatorDef::mirrorKeys() const
{
	return keysMirrored;
}

bool ScriptOperatorDef::returnsBoolean(ScriptConstructorMode mode) const
{
	return mode == ScriptConstructorMode::Filter ? booleanResultFilter : booleanResultColumn;
}

stringvec ScriptOperatorDef::dragKeys(ScriptConstructorMode mode) const
{
	return returnsBoolean(mode) ? stringvec{"boolean"} : stringvec{"number"};
}

QString ScriptOperatorDef::toolTipForMode(ScriptConstructorMode mode) const
{
	return logicalSuffixToolTip(toolTip, logicalSuffix, mode);
}

bool ScriptFunctionDef::inPalette(ScriptConstructorMode mode) const
{
	// operatorBarOnly functions (sqrt, !) are offered in the operator bar instead.
	return !operatorBarOnly && (mode == ScriptConstructorMode::Filter ? inFilterPalette : inColumnPalette);
}

QString ScriptFunctionDef::toolTipForMode(ScriptConstructorMode mode) const
{
	return logicalSuffixToolTip(toolTip, logicalSuffix, mode);
}

ScriptConstructorRegistry::ScriptConstructorRegistry()
{
	// Drop-key vocabulary shared by the operator and function tables below.
	static const stringvec numKeys			= {"number"},
							boolKeys		= {"boolean"},
							strKeys			= {"string"},
							boolStrNum		= {"boolean", "string", "number"},
							strBoolNum		= {"string", "boolean", "number"},
							ifElseKeys		= {"string", "number", "boolean"},
							numberCompareKeys	= {"number", "ordered"},
							conditionalRight	= {"string", "boolean"};

	// Operators and functions are registered via designated initializers so every field
	// (drop keys, boolean result, na.rm, radix, ...) is named at the call site.

	// Fill the unset per-mode key vectors: an operator that accepts the same keys in both
	// modes (all but %|%) only sets the Filter vectors; a fully unset side defaults to numeric.
	auto fillKeys = [](stringvec & filterKeys, stringvec & columnKeys)
	{
		if(filterKeys.empty() && columnKeys.empty())	{ filterKeys = columnKeys = numKeys;	}
		else if(filterKeys.empty())						{ filterKeys = columnKeys;				}
		else if(columnKeys.empty())						{ columnKeys = filterKeys;				}
	};

	auto addOp = [this, fillKeys](ScriptOperatorDef def)
	{
		fillKeys(def.dropKeysLeftFilter,	def.dropKeysLeftColumn);
		fillKeys(def.dropKeysRightFilter,	def.dropKeysRightColumn);
		_operatorIndex[def.op + (def.vertical ? "V" : "")] = _operators.size();
		_operators.push_back(std::move(def));
	};

	addOp({ .op = "+",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Addition"),								.image = "plus.png"	});
	addOp({ .op = "-",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Subtraction"),							.image = "minus.png"	});
	addOp({ .op = "*",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Multiplication"),						.image = "multiply.png"	});
	addOp({ .op = "/",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Division"),								.image = "divide.png", .vertical = true	});
	addOp({ .op = "/",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Division")								});
	addOp({ .op = "^",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Power (2^3 returns 8)")					});
	addOp({ .op = "%%",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Modulo: returns the remainder of a division. 3%2 returns 1"),	.image = "modulo.png"	});
	addOp({ .op = "==",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Equality: %1"),							.image = "equal.png",			.logicalSuffix = true,	.dropKeysLeftFilter = boolStrNum,	.dropKeysRightFilter = boolStrNum,	.booleanResultFilter = true,	.booleanResultColumn = true,	.keysMirrored = true	});
	addOp({ .op = "!=",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Inequality: %1"),						.image = "notEqual.png",		.logicalSuffix = true,	.dropKeysLeftFilter = boolStrNum,	.dropKeysRightFilter = boolStrNum,	.booleanResultFilter = true,	.booleanResultColumn = true,	.keysMirrored = true	});
	addOp({ .op = "<",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Less than: %1"),							.image = "lessThan.png",		.logicalSuffix = true,	.dropKeysLeftFilter = numberCompareKeys,	.dropKeysRightFilter = numberCompareKeys,	.booleanResultFilter = true,	.booleanResultColumn = true	});
	addOp({ .op = "<=",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Less than or equal to: %1"),			.image = "lessThanEqual.png",	.logicalSuffix = true,	.dropKeysLeftFilter = numberCompareKeys,	.dropKeysRightFilter = numberCompareKeys,	.booleanResultFilter = true,	.booleanResultColumn = true	});
	addOp({ .op = ">",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Greater than: %1"),						.image = "greaterThan.png",		.logicalSuffix = true,	.dropKeysLeftFilter = numberCompareKeys,	.dropKeysRightFilter = numberCompareKeys,	.booleanResultFilter = true,	.booleanResultColumn = true	});
	addOp({ .op = ">=",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Greater than or equal to: %1"),			.image = "greaterThanEqual.png",	.logicalSuffix = true,	.dropKeysLeftFilter = numberCompareKeys,	.dropKeysRightFilter = numberCompareKeys,	.booleanResultFilter = true,	.booleanResultColumn = true	});
	addOp({ .op = "&",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "And: %1"),								.image = "and.png",				.logicalSuffix = true,	.dropKeysLeftFilter = boolKeys,		.dropKeysRightFilter = boolKeys,		.booleanResultFilter = true,	.booleanResultColumn = true	});
	addOp({ .op = "|",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Or: %1"),								.image = "or.png",				.logicalSuffix = true,	.dropKeysLeftFilter = boolKeys,		.dropKeysRightFilter = boolKeys,		.booleanResultFilter = true,	.booleanResultColumn = true	});
	// %|% is the only mode-dependent operator: its left side takes booleans in filter mode
	// and numbers in column mode, and it only returns logicals in filter mode.
	addOp({ .op = "%|%",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Split: applies filter separately to each subgroup"),	.image = "ConditionBy.png",	.dropKeysLeftFilter = boolKeys,	.dropKeysRightFilter = conditionalRight,	.dropKeysLeftColumn = numKeys,	.dropKeysRightColumn = conditionalRight,	.booleanResultFilter = true	});
	// %in% is the set-membership test of base R: "column %in% set" keeps the rows whose value
	// occurs in the set (a nominal column, a literal list or another column). Like == it
	// compares like with like (keysMirrored) and returns logicals in both modes.
	addOp({ .op = "%in%",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "In (element of a set): %1"),				.logicalSuffix = true,	.dropKeysLeftFilter = boolStrNum,	.dropKeysRightFilter = boolStrNum,	.booleanResultFilter = true,	.booleanResultColumn = true,	.keysMirrored = true	});

	auto addFunc = [this](ScriptFunctionDef def)
	{
		_functionIndex[def.name] = _functions.size();
		_functions.push_back(std::move(def));
	};

	auto P = [](const std::string & name, const stringvec & keys) { return ScriptParamDef::fromRaw(name, keys); };

	// Function palettes (as the old FilterWindow.qml / ComputeColumnWindow.qml lists): the filter
	// offers abs .. is.na; the computed-column constructors also offer the transforms, cut/replaceNA
	// and the random-data generators below (inFilterPalette = false), and ifElse instead of ifelse.

	addFunc({ .name = "abs",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "absolute value"),					.params = {P("values", numKeys)},	.parensSingleArg = false	});
	addFunc({ .name = "sd",				.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "standard deviation"),				.image = "sigma.png",	.params = {P("values", numKeys)},		.naRm = true	});
	addFunc({ .name = "var",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "variance"),						.image = "variance.png",	.params = {P("values", numKeys)},	.naRm = true	});
	addFunc({ .name = "sum",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "summation"),						.image = "sum.png",	.params = {P("values", numKeys)},			.naRm = true	});
	addFunc({ .name = "prod",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "product of values"),				.image = "product.png",	.params = {P("values", numKeys)},		.naRm = true	});
	addFunc({ .name = "zScores",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Standardizes the variable"),		.params = {P("values", numKeys)}	});
	addFunc({ .name = "min",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "returns minimum of values"),		.params = {P("values", numKeys)},	.naRm = true	});
	addFunc({ .name = "max",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "returns maximum of values"),		.params = {P("values", numKeys)},	.naRm = true	});
	addFunc({ .name = "mean",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "mean"),							.params = {P("values", numKeys)},	.naRm = true	});
	addFunc({ .name = "sign",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "returns the sign of values"),		.params = {P("values", numKeys)}	});
	addFunc({ .name = "round",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "rounds y to n decimals"),			.params = {P("y", numKeys), P("n", numKeys)}	});
	addFunc({ .name = "length",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "returns number of elements in y"),	.params = {P("y", strBoolNum)}	});
	addFunc({ .name = "median",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "median"),							.params = {P("values", numKeys)},	.naRm = true	});
	//NB: dragKeys matches QML Function.qml `isIfElse: functionName === "ifelse"` (lowercase only)
	addFunc({ .name = "ifelse",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "if-else statement"),				.params = {P("test", boolKeys), P("then", boolStrNum), P("else", boolStrNum)},	.dragKeysData = ifElseKeys,	.inColumnPalette = false	});
	addFunc({ .name = "hasSubstring",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "returns true if string contains substring at least once"),	.params = {P("string", strKeys), P("substring", strKeys)},	.dragKeysData = boolKeys	});
	addFunc({ .name = "is.na",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Combine with not-operator to filter out rows with missing values (NA) for a column."),			.params = {P("y", strBoolNum)},	.dragKeysData = boolKeys	});

	// Type conversions (base R). The filter palette gets the ones that make a comparison or
	// computation with a differently-typed column possible; the rest serve computed columns.
	addFunc({ .name = "as.numeric",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Converts values to numbers. Use it to compare or compute with a nominal or ordinal column through its codes."),	.params = {P("values", strBoolNum)}	});
	addFunc({ .name = "as.integer",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Converts values to whole numbers (rounding towards zero), e.g. to turn an ordinal column into plain integers for arithmetic."),	.params = {P("values", strBoolNum)}	});
	addFunc({ .name = "as.character",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Converts values to text, so they can be compared or concatenated, e.g. as.character(facGender) == 'm' in a filter."),	.params = {P("values", boolStrNum)},	.dragKeysData = strKeys	});
	addFunc({ .name = "as.factor",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Converts values to a factor (a categorical variable with levels). Useful before relevel or droplevels in a computed column."),	.params = {P("values", boolStrNum)},	.dragKeysData = strKeys,	.inFilterPalette = false	});
	addFunc({ .name = "as.logical",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Converts values to TRUE/FALSE: 0 becomes FALSE, 1 becomes TRUE, and the texts 'TRUE'/'FALSE' become the corresponding logical values. A 0/1 column can then form the root of a filter formula."),	.params = {P("values", strBoolNum)},	.dragKeysData = boolKeys,	.inFilterPalette = false	});
	addFunc({ .name = "as.Date",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Parses text (e.g. '2024-01-31') or a day number into a date, enabling date arithmetic with difftime and date parts such as weekdays()."),	.params = {P("values", strKeys)},	.dragKeysData = numberCompareKeys,	.inFilterPalette = false	});
	addFunc({ .name = "as.POSIXct",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Parses text (e.g. '2024-01-31 13:45') into a date-time, enabling date arithmetic with difftime and date parts such as weekdays()."),	.params = {P("values", strKeys)},	.dragKeysData = numberCompareKeys,	.inFilterPalette = false	});

	// String manipulation: the biggest filter gap until now (comparing, cleaning and extracting
	// text), plus label building for computed columns. sub/gsub use REGULAR expressions,
	// unlike hasSubstring which matches fixed text.
	addFunc({ .name = "paste0",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Concatenates two texts (or numbers) without separator, e.g. paste0('ID-', Row) builds labels. Either argument may be a column."),	.params = {P("string1", strBoolNum), P("string2", strBoolNum)},	.dragKeysData = strKeys	});
	addFunc({ .name = "paste",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Concatenates two texts (or numbers) separated by a single space, e.g. paste(facGender, facExperim). For another separator use the R code view."),	.params = {P("string1", strBoolNum), P("string2", strBoolNum)},	.dragKeysData = strKeys	});
	addFunc({ .name = "substr",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Extracts the characters from position start up to and including stop, e.g. substr(debString, 1, 3) takes the first three characters."),	.params = {P("string", strKeys), P("start", numKeys), P("stop", numKeys)},	.dragKeysData = strKeys	});
	addFunc({ .name = "sub",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Replaces the FIRST match of the regular expression pattern by the replacement text, e.g. sub('f', 'F', debString). Uses regular expressions, unlike hasSubstring."),	.params = {P("pattern", strKeys), P("replacement", strKeys), P("string", strKeys)},	.dragKeysData = strKeys	});
	addFunc({ .name = "gsub",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Replaces ALL matches of the regular expression pattern by the replacement text, e.g. gsub(' ', '_', debString). Uses regular expressions, unlike hasSubstring."),	.params = {P("pattern", strKeys), P("replacement", strKeys), P("string", strKeys)},	.dragKeysData = strKeys	});
	addFunc({ .name = "tolower",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Converts text to lower case, so comparisons become case-insensitive: tolower(debString) == 'abc'."),	.params = {P("string", strKeys)},	.dragKeysData = strKeys	});
	addFunc({ .name = "toupper",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Converts text to upper case, so comparisons become case-insensitive: toupper(debString) == 'ABC'."),	.params = {P("string", strKeys)},	.dragKeysData = strKeys	});
	addFunc({ .name = "trimws",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Removes leading and trailing whitespace, so ' a ' and 'a' compare equal after trimws."),	.params = {P("string", strKeys)},	.dragKeysData = strKeys	});
	addFunc({ .name = "nchar",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Returns the number of characters of a text, e.g. nchar(debString) > 5 keeps the long labels in a filter."),	.params = {P("string", strKeys)}	});
	addFunc({ .name = "grepl",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Returns TRUE where the text matches the regular expression pattern, e.g. grepl('^f', debString). Returns logicals and can be the root of a filter formula."),	.params = {P("pattern", strKeys), P("string", strKeys)},	.dragKeysData = boolKeys	});
	addFunc({ .name = "startsWith",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Returns TRUE where the text starts with the prefix, e.g. startsWith(debString, 'ID'). Returns logicals and can be the root of a filter formula."),	.params = {P("string", strKeys), P("prefix", strKeys)},	.dragKeysData = boolKeys	});
	addFunc({ .name = "endsWith",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Returns TRUE where the text ends with the suffix, e.g. endsWith(debString, '.csv'). Returns logicals and can be the root of a filter formula."),	.params = {P("string", strKeys), P("suffix", strKeys)},	.dragKeysData = boolKeys	});
	addFunc({ .name = "sprintf",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Formats values according to a C-style format string, e.g. sprintf('%05.2f', contNormal) produces fixed-width labels in computed columns."),	.params = {P("format", strKeys), P("values", strBoolNum)},	.dragKeysData = strKeys,	.inFilterPalette = false	});

	// sqrt and ! live only in the operator bar (interspersed with the operators, positioned
	// through barAfter), not in the right-hand function palette; ! has no barAfter and is
	// therefore appended after the operator list.
	addFunc({ .name = "sqrt",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Square root"),						.image = "rootHead.png",	.params = {P("value(s)", numKeys)},	.operatorBarOnly = true,	.radix = true,	.barAfter = "^"	});
	addFunc({ .name = "!",				.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Not: %1"),							.image = "negative.png",	.params = {P("logical(s)", boolKeys)},	.operatorBarOnly = true,	.logicalSuffix = true,	.dragKeysData = boolKeys	});

	addFunc({ .name = "log",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "natural logarithm"),				.params = {P("y", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "log2",			.friendlyName = "log\u2082",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "base 2 logarithm"),		.params = {P("y", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "log10",			.friendlyName = "log\u2081\u2080",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "base 10 logarithm"),	.params = {P("y", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "logb",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "logarithm of y in 'base'"),		.params = {P("y", numKeys), P("base", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "exp",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "exponential"),						.params = {P("y", numKeys)},	.inFilterPalette = false	});

	// Rounding and element-wise math for computed columns (floor/ceiling also serve filters,
	// as companions of the round that was already offered there).
	addFunc({ .name = "floor",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Rounds down to the nearest whole number, e.g. floor(contNormal) groups values into unit-wide bins."),	.params = {P("values", numKeys)}	});
	addFunc({ .name = "ceiling",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Rounds up to the nearest whole number, the counterpart of floor."),	.params = {P("values", numKeys)}	});
	addFunc({ .name = "trunc",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Cuts off the decimals (rounds towards zero), unlike floor which rounds towards minus infinity for negative values."),	.params = {P("values", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "signif",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Rounds to the given number of significant digits, e.g. signif(contNormal, 2) keeps two significant digits."),	.params = {P("y", numKeys), P("digits", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "pmin",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Returns the element-wise minimum of two columns, e.g. pmin(contNormal, contBinom). For row-wise minima across many columns use the row functions."),	.params = {P("values1", numKeys), P("values2", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "pmax",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Returns the element-wise maximum of two columns, e.g. pmax(contNormal, contBinom). For row-wise maxima across many columns use the row functions."),	.params = {P("values1", numKeys), P("values2", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "cumsum",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Running total: element i is the sum of the first i values. Note that this depends on the row order of the (filtered) data."),	.params = {P("values", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "rank",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Returns the rank (1 = smallest) of each value, ties averaged, e.g. rank(contNormal) as a non-parametric version of a column."),	.params = {P("values", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "weighted.mean",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Mean of the values weighted by the weights column, e.g. weighted.mean(contNormal, contBinom)."),	.params = {P("values", numKeys), P("weights", numKeys)},	.naRm = true,	.inFilterPalette = false	});
	addFunc({ .name = "IQR",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Interquartile range: the distance between the 25th and 75th percentile, a robust spread measure. Combine with median() for robust summaries."),	.params = {P("values", numKeys)},	.naRm = true,	.inFilterPalette = false	});
	addFunc({ .name = "fishZ",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Fisher's Z-transform (i.e., the inverse hyperbolic tangent) to transform correlations, numbers between -1 and 1 to the real line"),	.params = {P("y", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "invFishZ",		.friendlyName = "fishZ\u207B\u00B9",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Inverse Fisher's Z-transform (i.e., the hyperbolic tangent) to transform real numbers to numbers between -1 and 1"),	.params = {P("y", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "logit",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Logit transform (i.e., the log-odds transform, or inverse of the standard logistic function) converts numbers between 0 and 1 to the real line."),	.params = {P("y", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "invLogit",		.friendlyName = "logit\u207B\u00B9",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Inverse logit transform (i.e., the standard logistic function) converts numbers on the real line to numbers between 0 and 1."),	.params = {P("y", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "BoxCox",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Two-parameter Box-Cox transform (transforms values greater than -shift) to stabilize variance and attempt to make the data more normal distribution-like."),	.params = {P("y", numKeys), P("lambda", numKeys), P("shift", numKeys), P("continuityAdjustment", boolKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "BoxCoxAuto",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Two-parameter Box-Cox transform with an automatic determination of the shape parameter lambda, according to one of the three of methods:'loglik', 'sd', or 'movingRange'. The search for optimal lambda is bounded within 'lower' and 'upper' limits."),	.params = {P("y", numKeys), P("?predictor", numKeys), P("?groupSize", numKeys), P("method", strKeys), P("lower", numKeys), P("upper", numKeys), P("shift", numKeys), P("continuityAdjustment", boolKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "invBoxCox",		.friendlyName = "BoxCox\u207B\u00B9",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Inverse two-parameter Box-Cox transform."),	.params = {P("y", numKeys), P("lambda", numKeys), P("shift", numKeys), P("continuityAdjustment", boolKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "powerTransform",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Two-parameter power transform (scale-invariant Box-Cox; transforms values greater than -shift) to stabilize variance and attempt to make the data more normal distribution-like."),	.params = {P("y", numKeys), P("lambda", numKeys), P("shift", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "powerTransformAuto",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Two-parameter power transform with an automatic determination of the shape parameter lambda. The search for optimal lambda is bounded within 'lower' and 'upper' limits."),	.params = {P("y", numKeys), P("?predictor", numKeys), P("?groupSize", numKeys), P("lower", numKeys), P("upper", numKeys), P("shift", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "YeoJohnson",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Yeo-Johnson transform (transforms any real values) to stabilize variance and attempt to make the data more normal distribution-like."),	.params = {P("y", numKeys), P("lambda", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "YeoJohnsonAuto",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Yeo-Johnson transform (transforms any real values) with an automatic determination of the shape parameter lambda. The search for optimal lambda is bounded within 'lower' and 'upper' limits."),	.params = {P("y", numKeys), P("lower", numKeys), P("upper", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "Johnson",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Johnson transform (transforms any real values). The search for optimal parameter is bounded within 'lower' and 'upper' limits."),	.params = {P("y", numKeys), P("lower", numKeys), P("upper", numKeys)},	.inFilterPalette = false	});

	addFunc({ .name = "cut",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "break your data up in numBreaks levels"),	.params = {P("values", numKeys), P("numBreaks", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "replaceNA",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "replace any missing values (NA) in column by the value in replaceWith"),	.params = {P("column", strBoolNum), P("replaceWith", strBoolNum)},	.inFilterPalette = false	});
	addFunc({ .name = "ifElse",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "if-else statement"),				.params = {P("test", boolKeys), P("then", boolStrNum), P("else", boolStrNum)},	.inFilterPalette = false	});

	// Date parts and factor cleanup: date columns drop as numbers, so the date-part functions
	// accept the same keys and let filters/computed columns work with calendar parts.
	addFunc({ .name = "difftime",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Time difference between two date or date-time columns. Units are chosen automatically. Specify units=\"days\" in the R code view when a difference in days is required."),	.params = {P("time1", numberCompareKeys), P("time2", numberCompareKeys)}	});
	addFunc({ .name = "weekdays",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Day of the week of a date or date-time column ('Monday', ...), so a filter can keep only weekdays."),	.params = {P("date", numberCompareKeys)},	.dragKeysData = strKeys	});
	addFunc({ .name = "months",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Month of a date or date-time column ('January', ...), for seasonal filters and labels."),	.params = {P("date", numberCompareKeys)},	.dragKeysData = strKeys	});
	addFunc({ .name = "quarters",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Quarter of a date or date-time column ('Q1', ...), for seasonal filters and labels."),	.params = {P("date", numberCompareKeys)},	.dragKeysData = strKeys	});
	addFunc({ .name = "droplevels",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Removes unused levels from a factor, so empty categories disappear from computed columns built on it."),	.params = {P("values", strKeys)},	.dragKeysData = strKeys,	.inFilterPalette = false	});
	addFunc({ .name = "relevel",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Moves the level named ref to the front of a factor, making it the reference category for contrasts in analyses."),	.params = {P("values", strKeys), P("ref", strKeys)},	.dragKeysData = strKeys,	.inFilterPalette = false	});

	addFunc({ .name = "normalDist",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "generates data from a Gaussian distribution with specified mean and standard deviation sd"),	.params = {P("mean", numKeys), P("sd", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "tDist",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "generates data from t distribution with degrees of freedom df and non-centrality parameter ncp"),	.params = {P("df", numKeys), P("ncp", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "chiSqDist",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "generates data from a chi-squared distribution with degrees of freedom df and non-centrality parameter ncp"),	.params = {P("df", numKeys), P("ncp", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "fDist",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "generates data from an F distribution with specified degrees of freedoms df1, df2 and non-centrality parameter ncp"),	.params = {P("df1", numKeys), P("df2", numKeys), P("ncp", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "binomDist",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "generates data from a binomial distribution with specified trials and probability prob"),	.params = {P("trials", numKeys), P("prob", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "negBinomDist",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "generates data from a negative binomial distribution with specified target successes (size) and probability prob"),	.params = {P("targetTrial", numKeys), P("prob", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "geomDist",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "generates data from a geometric distribution with specified probability prob"),	.params = {P("prob", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "poisDist",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "generates data from a Poisson distribution with specified rate lambda"),	.params = {P("lambda", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "betaDist",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "generates data from a beta distribution with specified shapes alpha and beta"),	.params = {P("alpha", numKeys), P("beta", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "unifDist",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "generates data from a uniform distribution between min and max"),	.params = {P("min", numKeys), P("max", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "gammaDist",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "generates data from a gamma distribution with specified shape and scale"),	.params = {P("shape", numKeys), P("scale", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "expDist",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "generates data from an exponential distribution with specified rate"),	.params = {P("rate", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "logNormDist",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "generates data from a log-normal distribution with specified logarithmic mean meanLog and standard deviation sdLog"),	.params = {P("meanLog", numKeys), P("sdLog", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "weibullDist",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "generates data from a Weibull distribution with specified shape and scale"),	.params = {P("shape", numKeys), P("scale", numKeys)},	.inFilterPalette = false	});

	// Distribution densities and cumulative probabilities (base R stats): the p* forms turn a
	// statistic column into a percentile/p-value per row, the d* forms evaluate a fitted
	// distribution; qnorm gives the critical value. All computed-column material.
	addFunc({ .name = "dnorm",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Normal density: the height of the Gaussian curve with the given mean and sd at each value, e.g. to overlay a fitted distribution on a computed column."),	.params = {P("x", numKeys), P("mean", numKeys), P("sd", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "pnorm",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Normal cumulative probability: the chance of a value <= x under the Gaussian with the given mean and sd, e.g. pnorm(contNormal) gives the percentile of each value."),	.params = {P("x", numKeys), P("mean", numKeys), P("sd", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "qnorm",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Normal quantile: the value with cumulative probability p, e.g. qnorm(0.975) is the two-sided 95% critical value."),	.params = {P("p", numKeys), P("mean", numKeys), P("sd", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "dt",				.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "t density: the height of the t distribution with df degrees of freedom at each value."),	.params = {P("x", numKeys), P("df", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "pt",				.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "t cumulative probability: the chance of a value <= x under the t distribution with df degrees of freedom, e.g. for per-row t-style p-values."),	.params = {P("x", numKeys), P("df", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "dpois",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Poisson probability mass: the chance of exactly x events with the given rate lambda."),	.params = {P("x", numKeys), P("lambda", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "ppois",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Poisson cumulative probability: the chance of at most x events with the given rate lambda."),	.params = {P("x", numKeys), P("lambda", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "dbinom",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Binomial probability mass: the chance of exactly x successes in the given number of trials with success probability prob."),	.params = {P("x", numKeys), P("trials", numKeys), P("prob", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "pbinom",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Binomial cumulative probability: the chance of at most x successes in the given number of trials with success probability prob."),	.params = {P("x", numKeys), P("trials", numKeys), P("prob", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "dexp",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Exponential density: the height of the exponential distribution with the given rate at each value."),	.params = {P("x", numKeys), P("rate", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "pexp",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Exponential cumulative probability: the chance of a waiting time <= x with the given rate."),	.params = {P("x", numKeys), P("rate", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "dchisq",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Chi-squared density: the height of the chi-squared distribution with df degrees of freedom at each value."),	.params = {P("x", numKeys), P("df", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "pchisq",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Chi-squared cumulative probability: the chance of a value <= x under the chi-squared distribution with df degrees of freedom. For an upper-tail p-value, use one minus this probability."),	.params = {P("x", numKeys), P("df", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "dunif",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Uniform density: the height of the uniform distribution between min and max at each value."),	.params = {P("x", numKeys), P("min", numKeys), P("max", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "punif",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Uniform cumulative probability: the chance of a value <= x drawn uniformly between min and max."),	.params = {P("x", numKeys), P("min", numKeys), P("max", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "dgamma",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Gamma density: the height of the gamma distribution with the given shape and rate at each value."),	.params = {P("x", numKeys), P("shape", numKeys), P("rate", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "pgamma",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Gamma cumulative probability: the chance of a value <= x under the gamma distribution with the given shape and rate."),	.params = {P("x", numKeys), P("shape", numKeys), P("rate", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "dlnorm",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Log-normal density: the height of the log-normal distribution with the given logarithmic mean and sd at each value."),	.params = {P("x", numKeys), P("meanLog", numKeys), P("sdLog", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "plnorm",			.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Log-normal cumulative probability: the chance of a value <= x under the log-normal distribution with the given logarithmic mean and sd."),	.params = {P("x", numKeys), P("meanLog", numKeys), P("sdLog", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "dweibull",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Weibull density: the height of the Weibull distribution with the given shape and scale at each value."),	.params = {P("x", numKeys), P("shape", numKeys), P("scale", numKeys)},	.inFilterPalette = false	});
	addFunc({ .name = "pweibull",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Weibull cumulative probability: the chance of a value <= x under the Weibull distribution with the given shape and scale."),	.params = {P("x", numKeys), P("shape", numKeys), P("scale", numKeys)},	.inFilterPalette = false	});

	// Row functions combine numeric columns; friendlyName/variadic/isRowFunction/dragKeys
	// are the same for all of them and are set by the lambda.
	auto addRowFunc = [this](ScriptFunctionDef def)
	{
		def.friendlyName	= def.name;
		def.variadic		= true;
		def.isRowFunction	= true;
		def.dragKeysData	= rowFunctionKeys();
		_rowFunctionIndex[def.name] = _rowFunctions.size();
		_rowFunctions.push_back(std::move(def));
	};

	addRowFunc({ .name = "rowMean",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Rowwise mean")	});
	addRowFunc({ .name = "rowSum",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Rowwise sum"),					.image = "sum.png"	});
	addRowFunc({ .name = "rowSD",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Rowwise standard deviation"),	.image = "sigma.png"	});
	addRowFunc({ .name = "rowVariance",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Rowwise variance"),				.image = "variance.png"	});
	addRowFunc({ .name = "rowMedian",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Rowwise median")	});
	addRowFunc({ .name = "rowMin",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Rowwise minimum")	});
	addRowFunc({ .name = "rowMax",		.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Rowwise maximum")	});

	// data.frame is the dataset constructor's builder: variadic like the row* functions (every
	// dropped column expression extends the argument list), but offered only in the
	// ComputedDataSet palette, and its R emission is the plain base-R name (no NaRm helper).
	addRowFunc({ .name = "data.frame",	.toolTip = QT_TRANSLATE_NOOP("ScriptConstructorRegistry", "Builds a dataset: every argument becomes a column. Switch to R code to name or reshape the columns."),	.datasetOnly = true,	.naRmSuffixInR = false	});
}

const ScriptConstructorRegistry & ScriptConstructorRegistry::instance()
{
	static ScriptConstructorRegistry registry;
	return registry;
}

const ScriptOperatorDef * ScriptConstructorRegistry::operatorDef(const std::string & op, bool vertical) const
{
	auto it = _operatorIndex.find(op + (vertical ? "V" : ""));
	return it != _operatorIndex.end() ? &_operators[it->second] : nullptr;
}

const ScriptFunctionDef * ScriptConstructorRegistry::functionDef(const std::string & name) const
{
	auto it = _functionIndex.find(name);
	return it != _functionIndex.end() ? &_functions[it->second] : nullptr;
}

const ScriptFunctionDef * ScriptConstructorRegistry::rowFunctionDef(const std::string & name) const
{
	auto it = _rowFunctionIndex.find(name);
	return it != _rowFunctionIndex.end() ? &_rowFunctions[it->second] : nullptr;
}

std::vector<ScriptFunctionDef> ScriptConstructorRegistry::functionsForMode(ScriptConstructorMode mode) const
{
	std::vector<ScriptFunctionDef> out;

	for(const ScriptFunctionDef & def : _functions)
		if(def.inPalette(mode))
			out.push_back(def);

	return out;
}

std::vector<ScriptFunctionDef> ScriptConstructorRegistry::rowFunctionsForMode(ScriptConstructorMode mode) const
{
	std::vector<ScriptFunctionDef> out;

	for(const ScriptFunctionDef & def : _rowFunctions)
		if(!def.datasetOnly || mode == ScriptConstructorMode::ComputedDataSet)
			out.push_back(def);

	return out;
}

std::vector<ScriptOperatorDef> ScriptConstructorRegistry::operatorsForMode(ScriptConstructorMode) const
{
	return _operators;
}

stringvec ScriptConstructorRegistry::dropKeysForColumnType(int colType)
{
	switch(static_cast<columnType>(colType))
	{
	case columnType::scale:		return {"number"};
	case columnType::ordinal:	return {"string", "ordered"};
	case columnType::currency:	return {"number"};					//amounts are numbers
	case columnType::date:		return {"number", "ordered"};		//numeric-like and comparable
	case columnType::datetime:	return {"number", "ordered"};		//numeric-like and comparable
	default:					return {"string"}; // nominal (and anything else)
	}
}

const stringvec & ScriptConstructorRegistry::rowFunctionKeys()
{
	static const stringvec keys = {"number"};
	return keys;
}
