#ifndef JSONUTILITIES_H
#define JSONUTILITIES_H

#include <json/json.h>
#include <string>
#include <set>
#include <cmath>
#include "utils.h"

/// There are recurring needs when working with Json::Value etc and these are collected here.
/// For instance converting from and to a std::vector<std::string> is useful and might as well be written here.
/// The function vecToJsonArray for instance handles inf or nan occuring in double, because json doesn't support it...
class JsonUtilities
{
public:
	static std::set<std::string>	convertDragNDropFilterJSONToSet(std::string jsonStr);

	static std::string				removeColumnsFromDragNDropFilterJSONStr(	const	std::string & jsonStr,	const stringset & columnNames);
	static void						removeColumnsFromDragNDropFilterJSONRef(			Json::Value & json,		const stringset & columnNames);
	static Json::Value				removeColumnsFromDragNDropFilterJSON(		const	Json::Value & json,		const stringset & columnNames);
	static std::string				removeColumnsFromDragNDropFilterJSONStr(	const	std::string & jsonStr,	const stringvec & columnNames);
	static void						removeColumnsFromDragNDropFilterJSONRef(			Json::Value & json,		const stringvec & columnNames);
	static Json::Value				removeColumnsFromDragNDropFilterJSON(		const	Json::Value & json,		const stringvec & columnNames);

	static std::string				replaceColumnNamesInDragNDropFilterJSONStr(	const	std::string & jsonStr,	const strstrmap & changeNameColumns);
	static void						replaceColumnNamesInDragNDropFilterJSONRef(			Json::Value & json,		const strstrmap & changeNameColumns);
	static Json::Value				replaceColumnNamesInDragNDropFilterJSON(	const	Json::Value & json,		const strstrmap & changeNameColumns);

	// --- script-constructor JSON (constructorJson) patching that respects the outward stamp ---
	// A Column node only matches when it is BARE (no dataSetName; the editor's own-context
	// columns) and `bareToo`, or when its dataSetName stamp equals `dataSetName`. RowFunction
	// droppedItems store each child as a serialized JSON *string* (legacy format): those are
	// parsed, patched inside, and written back when something changed.

	static std::string				replaceColumnNamesInScriptJSONStr(	const	std::string & jsonStr,	const strstrmap & changeNameColumns,	const std::string & dataSetName, bool bareToo);
	static void						replaceColumnNamesInScriptJSONRef(			Json::Value & json,		const strstrmap & changeNameColumns,	const std::string & dataSetName, bool bareToo);

	static std::string				removeColumnsFromScriptJSONStr(		const	std::string & jsonStr,	const stringset & columnNames,			const std::string & dataSetName, bool bareToo);
	static void						removeColumnsFromScriptJSONRef(				Json::Value & json,		const stringset & columnNames,			const std::string & dataSetName, bool bareToo);

	///< stamped constructor nodes carry the dataset's TITLE: rewrite them everywhere.
	static std::string				replaceDataSetNameInScriptJSONStr(	const	std::string & jsonStr,	const std::string & oldDataSetName,		const std::string & newDataSetName);
	static void						replaceDataSetNameInScriptJSONRef(			Json::Value & json,		const std::string & oldDataSetName,		const std::string & newDataSetName);

	///< stamped constructor nodes reference named filters BY NAME: rewrite them everywhere.
	static std::string				replaceFilterNameInScriptJSONStr(	const	std::string & jsonStr,	const std::string & dataSetName,		const std::string & oldFilterName,	const std::string & newFilterName);
	static void						replaceFilterNameInScriptJSONRef(			Json::Value & json,		const std::string & dataSetName,		const std::string & oldFilterName,	const std::string & newFilterName);

	// --- dataset-recipe JSON (constructorJson {"recipe", "params"}) patching that respects the
	// outward stamp --- a recipe's ColumnRef entries ({columnName, dataSetTitle?, filterName?,
	// columnType?}) match BARE (no dataSetTitle; the run's own input slice) when `bareToo`, or
	// when their dataSetTitle stamp equals `dataSetName`. Removed entries are dropped from their
	// array, so the recipe's own generator validation fails loudly once the params are
	// incomplete (e.g. zero id columns, measure groups of unequal size).

	static std::string				replaceColumnNamesInRecipeJSONStr(	const	std::string & jsonStr,	const strstrmap & changeNameColumns,	const stringset & removedColumns,	const std::string & dataSetName, bool bareToo);

	///< stamped recipe entries carry the dataset's TITLE: rewrite them everywhere.
	static std::string				replaceDataSetNameInRecipeJSONStr(	const	std::string & jsonStr,	const std::string & oldDataSetName,	const std::string & newDataSetName);

	///< stamped recipe entries reference named filters BY NAME: rewrite them everywhere.
	static std::string				replaceFilterNameInRecipeJSONStr(	const	std::string & jsonStr,	const std::string & dataSetName,	const std::string & oldFilterName,	const std::string & newFilterName);

	static stringvec				jsonStringArrayToVec(const Json::Value & jsonStrings);
	static stringset				jsonStringArrayToSet(const Json::Value & jsonStrings);

	/// Numeric-tolerant deep equality: integer and real values that are equal as
	/// doubles compare equal, because values round-tripped through e.g. the plot
	/// editor can swap between the two representations.
	static bool						jsonValuesEqual(const Json::Value & left, const Json::Value & right);

	/// Computes a merge patch (RFC 7386 style, on Json::Value level) that
	/// transforms `before` into `after`: keys added in `after` are included,
	/// unequal leaves/arrays are included wholesale, keys only in `before`
	/// become null (= "remove" when applied), equal parts are omitted.
	/// Note: because null means "remove", a patch cannot set a value to null.
	static Json::Value				jsonDiff(const Json::Value & before, const Json::Value & after);

	/// Applies a merge patch (as produced by jsonDiff) onto `target` in place:
	/// object patches are merged recursively, other values overwrite, null
	/// removes the key.
	static void						jsonApplyPatch(Json::Value & target, const Json::Value & patch);

	/// Folds merge patch `next` into `patch` in place, so that applying the result
	/// has the same effect as applying `patch` and then `next`. Unlike
	/// jsonApplyPatch, null values are kept: they still mean "remove" later.
	static void						jsonComposePatches(Json::Value & patch, const Json::Value & next);

	/// Returns `patch` extended with what `edited` changes relative to its starting
	/// point, `base` with `patch` applied. Changes already in `patch` stay there
	/// even when `base` contains them too (e.g. the options of a plot that was
	/// reused with its earlier edits applied), so no earlier change is lost.
	static Json::Value				jsonExtendPatch(const Json::Value & patch, const Json::Value & base, const Json::Value & edited);

	/// Returns the subtrees of `source` whose key-path does not exist in
	/// `reference`. Used to salvage user additions (e.g. plot references) from a
	/// legacy full editOptions snapshot: anything `reference` (fresh engine
	/// options) also provides is dropped, because there it cannot be told apart
	/// from stale engine output.
	static Json::Value				jsonKeysMissingFrom(const Json::Value & source, const Json::Value & reference);

	template<typename T>
	static Json::Value				vecToJsonArray(const std::vector<T> & vec)
	{
		Json::Value out = Json::arrayValue;

		for(const T & e : vec)	out.append(e);

		return out;
	}
	
	template<typename T> static Json::Value				setToJsonArray(const std::set<T> & set) { return vecToJsonArray<T>(std::vector<T>(set.begin(), set.end())); }
	
	static Json::Value				vecToJsonArray(const std::vector<double> vec)
	{
		Json::Value out = Json::arrayValue;

		for(const double & v : vec)
			if(std::isnan(v) || std::isinf(v))	out.append(Json::nullValue); //Json does not support inf or nan... Sigh...
			else								out.append(v);

		return out;
	}

/*	static Json::Value				vecToJsonArray(const std::vector<QString> & vec)
	{
		Json::Value out = Json::arrayValue;

		for(const QString & e : vec)	out.append(fq(e));

		return out;
	}*/


private:
	JsonUtilities() {}
};

#endif // JSONUTILITIES_H
