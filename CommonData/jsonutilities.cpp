#include "jsonutilities.h"
#include <functional>
#include "log.h"

namespace
{
///Parse a stored filter JSON. On failure log loudly and let the caller keep the
///original value: an unparseable constructorJson must never be rewritten (the old
///unchecked parses turned a broken JSON into "null" and silently wiped the user's
///filter definition).
bool parseFilterJsonOrKeep(const std::string & jsonStr, Json::Value & json, const std::string & what)
{
	Json::Reader reader;
	if(reader.parse(jsonStr, json))
		return true;

	Log::log() << "JsonUtilities: could not parse " << what << " (" << reader.getFormattedErrorMessages() << "); leaving the original value untouched." << std::endl;
	return false;
}
}

std::set<std::string> JsonUtilities::convertDragNDropFilterJSONToSet(std::string jsonStr)
{
	std::set<std::string> returnThis;

	Json::Value json;
	if(!parseFilterJsonOrKeep(jsonStr, json, "a drag'n'drop filter json"))
		return returnThis;

	std::stack<Json::Value> jsonStack;
	jsonStack.push(json);

	while(jsonStack.size() > 0)
	{
		Json::Value cur = jsonStack.top();
		jsonStack.pop();

		if(cur.isArray())
			for(int i=0; i<cur.size(); i++)
				jsonStack.push(cur[i]);
		else if(cur.isObject())
		{
			if(cur.get("nodeType", "").asString() == "Column")
				returnThis.insert(cur.get("columnName", "").asString());
			else
				for(auto & str : cur.getMemberNames())
					jsonStack.push(cur[str]);
		}
	}

	return returnThis;
}

std::string JsonUtilities::removeColumnsFromDragNDropFilterJSONStr(const std::string & jsonStr, const std::vector<std::string> & columnNames)
{
	return removeColumnsFromDragNDropFilterJSONStr(jsonStr, std::set<std::string>(columnNames.begin(), columnNames.end()));
}

std::string JsonUtilities::removeColumnsFromDragNDropFilterJSONStr(const std::string & jsonStr, const std::set<std::string> & columnNames)
{
	Json::Value json;
	if(!parseFilterJsonOrKeep(jsonStr, json, "a drag'n'drop filter json (column removal)"))
		return jsonStr; //Unparseable: do not turn the user's filter definition into "null"

	//NB: the const-ref overload returns a modified COPY (keep-original semantics); this Str
	//variant must apply the change, so it mutates in place. It used to call the copy-returning
	//overload and discard the result - renaming/removing a column never updated the filter's
	//constructorJson at all (filter.cpp's rename/remove callers were silent no-ops).
	removeColumnsFromDragNDropFilterJSONRef(json, columnNames);

	return json.toStyledString();
}

void JsonUtilities::removeColumnsFromDragNDropFilterJSONRef(Json::Value & json,  const std::vector<std::string> & columnNames)
{
	removeColumnsFromDragNDropFilterJSONRef(json, std::set<std::string>(columnNames.begin(), columnNames.end()));
}

void JsonUtilities::removeColumnsFromDragNDropFilterJSONRef(Json::Value & json, const std::set<std::string> & columnNames)
{
	if(json.isArray())
		for(int i=0; i<json.size(); i++)
			removeColumnsFromDragNDropFilterJSONRef(json[i], columnNames);

	else if(json.isObject())
	{
		if(json.get("nodeType", "").asString() == "Column" && columnNames.count(json["columnName"].asString()) > 0)
			json = Json::nullValue;
		else
			for(auto & key : json.getMemberNames())
				removeColumnsFromDragNDropFilterJSONRef(json[key], columnNames);
	}
}

Json::Value JsonUtilities::removeColumnsFromDragNDropFilterJSON(const Json::Value &json, const stringset &columnNames)
{
	Json::Value changeThisThen = json;
	removeColumnsFromDragNDropFilterJSONRef(changeThisThen, columnNames);
	return changeThisThen;
}

Json::Value JsonUtilities::removeColumnsFromDragNDropFilterJSON(const Json::Value &json, const stringvec &columnNames)
{
	Json::Value changeThisThen = json;
	removeColumnsFromDragNDropFilterJSONRef(changeThisThen, columnNames);
	return changeThisThen;
}

std::string JsonUtilities::replaceColumnNamesInDragNDropFilterJSONStr(const std::string & jsonStr, const std::map<std::string, std::string> & changeNameColumns)
{
	Json::Value json;
	if(!parseFilterJsonOrKeep(jsonStr, json, "a drag'n'drop filter json (column rename)"))
		return jsonStr; //Unparseable: do not turn the user's filter definition into "null"

	//Same as removeColumnsFromDragNDropFilterJSONStr: mutate in place, the copy-returning
	//overload's result used to be discarded.
	replaceColumnNamesInDragNDropFilterJSONRef(json, changeNameColumns);

	return json.toStyledString();
}

void JsonUtilities::replaceColumnNamesInDragNDropFilterJSONRef(Json::Value & json, const std::map<std::string, std::string> & changeNameColumns)
{
	if(json.isArray())
		for(int i=0; i<json.size(); i++)
			replaceColumnNamesInDragNDropFilterJSONRef(json[i], changeNameColumns);

	else if(json.isObject())
	{
		if(json.get("nodeType", "").asString() == "Column" && changeNameColumns.count(json["columnName"].asString()) > 0)
			json["columnName"] = changeNameColumns.at(json["columnName"].asString());
		else
			for(auto & key : json.getMemberNames())
				replaceColumnNamesInDragNDropFilterJSONRef(json[key], changeNameColumns);
	}
}

Json::Value JsonUtilities::replaceColumnNamesInDragNDropFilterJSON(const Json::Value &json, const strstrmap &changeNameColumns)
{
	Json::Value changeThisThen = json;
	replaceColumnNamesInDragNDropFilterJSONRef(changeThisThen, changeNameColumns);
	return changeThisThen;
}

// =====================================================================================
// Script-constructor JSON (constructorJson) patching, stamp-aware
// =====================================================================================

namespace
{

/// Walks a constructor tree and applies `patchNode` to every object; a node that was patched
/// is not descended into (Column nodes carry only leaf properties). String members are treated
/// as serialized child nodes (RowFunction's droppedItems legacy format): parsed, patched
/// inside, and written back when something changed.
void walkScriptConstructorJSON(Json::Value & json, const std::function<bool(Json::Value &)> & patchNode)
{
	if(json.isArray())
	{
		for(int i = 0; i < json.size(); i++)
			walkScriptConstructorJSON(json[i], patchNode);
	}
	else if(json.isObject())
	{
		if(patchNode(json))
			return;

		for(auto & key : json.getMemberNames())
			walkScriptConstructorJSON(json[key], patchNode);
	}
	else if(json.isString())
	{
		Json::Value inner;
		if(Json::Reader().parse(json.asString(), inner) && (inner.isObject() || inner.isArray()))
		{
			const Json::Value before = inner;
			walkScriptConstructorJSON(inner, patchNode);

			if(!(inner == before))
			{
				Json::StreamWriterBuilder builder;
				builder["indentation"] = "";
				json = Json::writeString(builder, inner);
			}
		}
	}
}

/// Whether a Column node participates in a churn of `dataSetName`'s columns: bare nodes (the
/// editor's own-context columns) only when `bareToo`, stamped nodes when they point at it.
bool scriptColumnNodeMatchesStamp(const Json::Value & node, const std::string & dataSetName, bool bareToo)
{
	if(node.get("nodeType", "").asString() != "Column")
		return false;

	const std::string stamped = node.get("dataSetName", "").asString();

	if(stamped.empty())
		return bareToo;

	return stamped == dataSetName;
}

/// parse -> patch -> serialize-if-changed; returns the input string when nothing matched.
std::string patchScriptConstructorJSONStr(const std::string & jsonStr, const std::function<void(Json::Value &)> & applier)
{
	if(jsonStr.empty())
		return jsonStr;

	Json::Value json;
	if(!Json::Reader().parse(jsonStr, json))
		return jsonStr;

	Json::Value patched = json;
	applier(patched);

	if(patched == json)
		return jsonStr;

	Json::StreamWriterBuilder builder;
	builder["indentation"] = "";
	return Json::writeString(builder, patched);
}

} // namespace

std::string JsonUtilities::replaceColumnNamesInScriptJSONStr(const std::string & jsonStr, const strstrmap & changeNameColumns, const std::string & dataSetName, bool bareToo)
{
	return patchScriptConstructorJSONStr(jsonStr, [&](Json::Value & json)
	{
		replaceColumnNamesInScriptJSONRef(json, changeNameColumns, dataSetName, bareToo);
	});
}

void JsonUtilities::replaceColumnNamesInScriptJSONRef(Json::Value & json, const strstrmap & changeNameColumns, const std::string & dataSetName, bool bareToo)
{
	walkScriptConstructorJSON(json, [&](Json::Value & node) -> bool
	{
		if(!scriptColumnNodeMatchesStamp(node, dataSetName, bareToo))
			return false;

		const std::string name = node["columnName"].asString();
		if(changeNameColumns.count(name) == 0)
			return false;

		node["columnName"] = changeNameColumns.at(name);
		return true;
	});
}

std::string JsonUtilities::removeColumnsFromScriptJSONStr(const std::string & jsonStr, const stringset & columnNames, const std::string & dataSetName, bool bareToo)
{
	return patchScriptConstructorJSONStr(jsonStr, [&](Json::Value & json)
	{
		removeColumnsFromScriptJSONRef(json, columnNames, dataSetName, bareToo);
	});
}

void JsonUtilities::removeColumnsFromScriptJSONRef(Json::Value & json, const stringset & columnNames, const std::string & dataSetName, bool bareToo)
{
	walkScriptConstructorJSON(json, [&](Json::Value & node) -> bool
	{
		if(!scriptColumnNodeMatchesStamp(node, dataSetName, bareToo))
			return false;

		if(columnNames.count(node["columnName"].asString()) == 0)
			return false;

		node = Json::nullValue;	//nulled like the old filter patching: an empty slot, loud at apply
		return true;
	});
}

std::string JsonUtilities::replaceDataSetNameInScriptJSONStr(const std::string & jsonStr, const std::string & oldDataSetName, const std::string & newDataSetName)
{
	return patchScriptConstructorJSONStr(jsonStr, [&](Json::Value & json)
	{
		replaceDataSetNameInScriptJSONRef(json, oldDataSetName, newDataSetName);
	});
}

void JsonUtilities::replaceDataSetNameInScriptJSONRef(Json::Value & json, const std::string & oldDataSetName, const std::string & newDataSetName)
{
	walkScriptConstructorJSON(json, [&](Json::Value & node) -> bool
	{
		if(node.get("dataSetName", "").asString() != oldDataSetName)
			return false;

		node["dataSetName"] = newDataSetName;
		return true;
	});
}

std::string JsonUtilities::replaceFilterNameInScriptJSONStr(const std::string & jsonStr, const std::string & dataSetName, const std::string & oldFilterName, const std::string & newFilterName)
{
	return patchScriptConstructorJSONStr(jsonStr, [&](Json::Value & json)
	{
		replaceFilterNameInScriptJSONRef(json, dataSetName, oldFilterName, newFilterName);
	});
}

void JsonUtilities::replaceFilterNameInScriptJSONRef(Json::Value & json, const std::string & dataSetName, const std::string & oldFilterName, const std::string & newFilterName)
{
	walkScriptConstructorJSON(json, [&](Json::Value & node) -> bool
	{
		if(node.get("nodeType", "").asString() != "Column")
			return false;

		if(node.get("dataSetName", "").asString() != dataSetName)
			return false;

		if(node.get("filterName", "").asString() != oldFilterName)
			return false;

		node["filterName"] = newFilterName;
		return true;
	});
}

// --- dataset-recipe params (constructorJson {"recipe", "params"}) ---

///Whether a recipe ColumnRef entry participates in a churn of `dataSetName`'s columns: bare
///entries (no dataSetTitle; the run's own input slice) only when `bareToo`, stamped entries when
///they point at it.
static bool recipeColumnRefMatchesStamp(const Json::Value & entry, const std::string & dataSetName, bool bareToo)
{
	const std::string stamped = entry.isMember("dataSetTitle") ? entry["dataSetTitle"].asString() : "";

	return stamped.empty() ? bareToo : stamped == dataSetName;
}

///Visits every ColumnRef entry of a recipe params object: the id/condition/measure column arrays,
///each measure group's measureColumns, and every merge input's keyColumns/columns. `visit`
///returns false to drop the entry from its array. NB: only reads paths that exist - jsoncpp's
///operator[] would create null members, which would make a no-op patch still rewrite the JSON.
static void walkRecipeColumnRefs(Json::Value & params, const std::function<bool(Json::Value &)> & visit)
{
	if(!params.isObject())
		return;

	auto walkArray = [&visit](Json::Value & array)
	{
		if(!array.isArray())
			return;

		Json::Value kept(Json::arrayValue);
		for(Json::ArrayIndex i = 0; i < array.size(); i++)
		{
			Json::Value & entry = array[i];
			if(!entry.isObject() || !entry.isMember("columnName") || visit(entry))
				kept.append(entry);
		}

		if(kept.size() != array.size())
			array = kept;
	};

	for(const char * key : { "idColumns", "conditionColumns", "measureColumns" })
		if(params.isMember(key))
			walkArray(params[key]);

	if(params.isMember("measureGroups") && params["measureGroups"].isArray())
		for(Json::ArrayIndex group = 0; group < params["measureGroups"].size(); group++)
			if(params["measureGroups"][group].isObject() && params["measureGroups"][group].isMember("measureColumns"))
				walkArray(params["measureGroups"][group]["measureColumns"]);

	if(params.isMember("inputs") && params["inputs"].isArray())
		for(Json::ArrayIndex input = 0; input < params["inputs"].size(); input++)
			if(params["inputs"][input].isObject())
			{
				if(params["inputs"][input].isMember("keyColumns"))
					walkArray(params["inputs"][input]["keyColumns"]);
				if(params["inputs"][input].isMember("columns"))
					walkArray(params["inputs"][input]["columns"]);
			}
}

///The recipe shape check shared by the three patchers below: only a {"recipe", "params"} object
///is a recipe (a script-constructor tree matches nothing and is left untouched).
static bool isRecipeConstructorJSON(const Json::Value & json)
{
	return json.isObject() && json.isMember("recipe") && json["params"].isObject();
}

std::string JsonUtilities::replaceColumnNamesInRecipeJSONStr(const std::string & jsonStr, const strstrmap & changeNameColumns, const stringset & removedColumns, const std::string & dataSetName, bool bareToo)
{
	return patchScriptConstructorJSONStr(jsonStr, [&](Json::Value & json)
	{
		if(!isRecipeConstructorJSON(json))
			return;

		walkRecipeColumnRefs(json["params"], [&](Json::Value & entry) -> bool
		{
			if(!recipeColumnRefMatchesStamp(entry, dataSetName, bareToo))
				return true;

			const std::string name = entry["columnName"].asString();

			if(removedColumns.count(name))
				return false;

			const auto it = changeNameColumns.find(name);
			if(it != changeNameColumns.end())
				entry["columnName"] = it->second;

			return true;
		});
	});
}

std::string JsonUtilities::replaceDataSetNameInRecipeJSONStr(const std::string & jsonStr, const std::string & oldDataSetName, const std::string & newDataSetName)
{
	return patchScriptConstructorJSONStr(jsonStr, [&](Json::Value & json)
	{
		if(!isRecipeConstructorJSON(json))
			return;

		walkRecipeColumnRefs(json["params"], [&](Json::Value & entry) -> bool
		{
			if(entry.isMember("dataSetTitle") && entry["dataSetTitle"].asString() == oldDataSetName)
				entry["dataSetTitle"] = newDataSetName;

			return true;
		});
	});
}

std::string JsonUtilities::replaceFilterNameInRecipeJSONStr(const std::string & jsonStr, const std::string & dataSetName, const std::string & oldFilterName, const std::string & newFilterName)
{
	return patchScriptConstructorJSONStr(jsonStr, [&](Json::Value & json)
	{
		if(!isRecipeConstructorJSON(json))
			return;

		walkRecipeColumnRefs(json["params"], [&](Json::Value & entry) -> bool
		{
			//bare entries never carry a filterName (they use the input's default filter), so only
			//stamped entries can reference a named filter
			if(entry.isMember("dataSetTitle") && entry["dataSetTitle"].asString() == dataSetName
				&& entry.isMember("filterName") && entry["filterName"].asString() == oldFilterName)
				entry["filterName"] = newFilterName;

			return true;
		});
	});
}

stringvec JsonUtilities::jsonStringArrayToVec(const Json::Value & jsonStrings)
{
	if(jsonStrings.isNull())	return {};
	if(!jsonStrings.isArray())	throw std::runtime_error("jsonStringArrayToVec expected array!");

	stringvec out;
	out.reserve(jsonStrings.size());

	for(const Json::Value & entry: jsonStrings)
		if(!entry.isString())	throw std::runtime_error("jsonStringArrayToVec expected array of strings!");
		else					out.push_back(entry.asString());

	return out;
}

stringset JsonUtilities::jsonStringArrayToSet(const Json::Value &jsonStrings)
{
	auto vec = jsonStringArrayToVec(jsonStrings);

	return stringset(vec.begin(), vec.end());
}

bool JsonUtilities::jsonValuesEqual(const Json::Value & left, const Json::Value & right)
{
	//Numeric-tolerant: values round-tripped through e.g. the plot editor can swap
	//between int and double representation (1 vs 1.0), which jsoncpp's operator==
	//would report as a difference.
	if(left.isNumeric() && right.isNumeric())
		return left.asDouble() == right.asDouble();

	if(left.type() != right.type())
		return false;

	if(left.isObject())
	{
		if(left.size() != right.size())
			return false;

		for(const std::string & key : left.getMemberNames())
			if(!right.isMember(key) || !jsonValuesEqual(left[key], right[key]))
				return false;

		return true;
	}

	if(left.isArray())
	{
		if(left.size() != right.size())
			return false;

		for(Json::ArrayIndex i = 0; i < left.size(); i++)
			if(!jsonValuesEqual(left[i], right[i]))
				return false;

		return true;
	}

	//strings, booleans, null
	return left == right;
}

Json::Value JsonUtilities::jsonDiff(const Json::Value & before, const Json::Value & after)
{
	Json::Value patch = Json::objectValue;

	if(!before.isObject() || !after.isObject())
		return jsonValuesEqual(before, after) ? patch : after;

	for(const std::string & key : after.getMemberNames())
	{
		if(!before.isMember(key))
			patch[key] = after[key];
		else if(before[key].isObject() && after[key].isObject())
		{
			Json::Value subPatch = jsonDiff(before[key], after[key]);
			if(subPatch.isObject() && subPatch.size() > 0)
				patch[key] = subPatch;
		}
		else if(!jsonValuesEqual(before[key], after[key]))
			patch[key] = after[key];
	}

	for(const std::string & key : before.getMemberNames())
		if(!after.isMember(key))
			patch[key] = Json::nullValue; //RFC 7386: null means "remove" when applied

	return patch;
}

void JsonUtilities::jsonApplyPatch(Json::Value & target, const Json::Value & patch)
{
	if(!patch.isObject())
	{
		target = patch;
		return;
	}

	if(!target.isObject())
		target = Json::objectValue;

	for(const std::string & key : patch.getMemberNames())
	{
		const Json::Value & patchValue = patch[key];

		if(patchValue.isNull())
			target.removeMember(key);
		else if(patchValue.isObject() && target.isMember(key) && target[key].isObject())
			jsonApplyPatch(target[key], patchValue);
		else
			target[key] = patchValue;
	}
}

void JsonUtilities::jsonComposePatches(Json::Value & patch, const Json::Value & next)
{
	if(!patch.isObject() || !next.isObject())
	{
		patch = next;
		return;
	}

	for(const std::string & key : next.getMemberNames())
	{
		const Json::Value & nextValue = next[key];

		if(nextValue.isObject() && patch.isMember(key) && patch[key].isObject())
			jsonComposePatches(patch[key], nextValue);
		else
			patch[key] = nextValue; //null included: it must still remove the key when the composed patch is applied
	}
}

Json::Value JsonUtilities::jsonExtendPatch(const Json::Value & patch, const Json::Value & base, const Json::Value & edited)
{
	Json::Value extended	= patch.isObject()	? patch	: Json::Value(Json::objectValue),
				start		= base.isObject()	? base	: Json::Value(Json::objectValue);

	jsonApplyPatch(start, extended);
	jsonComposePatches(extended, jsonDiff(start, edited));

	return extended;
}

Json::Value JsonUtilities::jsonKeysMissingFrom(const Json::Value & source, const Json::Value & reference)
{
	if(!source.isObject())
		return Json::objectValue;

	Json::Value missing = Json::objectValue;

	for(const std::string & key : source.getMemberNames())
	{
		if(!reference.isObject() || !reference.isMember(key))
			missing[key] = source[key];
		else if(source[key].isObject() && reference[key].isObject())
		{
			Json::Value subMissing = jsonKeysMissingFrom(source[key], reference[key]);
			if(subMissing.isObject() && subMissing.size() > 0)
				missing[key] = subMissing;
		}
		//else: the key exists in both, so it cannot be told apart from engine
		//output and is dropped (this is deliberately presence-based, values are
		//not compared)
	}

	return missing;
}
