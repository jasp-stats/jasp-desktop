#include "scriptnode.h"
#include "columntype.h"
#include "columnencoder.h"
#include "qutils.h"
#include "workspace.h"
#include "filter.h"
#include "log.h"
#include "timers.h"
#include <cctype>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <sstream>

// Defensive JSON accessors: constructorJson comes from saved .jasp files, so it must never
// be able to throw (a mistyped value is skipped, not a crash).
namespace
{
std::string jsonStr(const Json::Value & json, const char * key, const std::string & def = "")
{
	const Json::Value & v = json[key];
	return v.isString() ? v.asString() : def;
}

int jsonInt(const Json::Value & json, const char * key, int def)
{
	const Json::Value & v = json[key];
	return v.isNumeric() ? v.asInt() : def;
}

double jsonDouble(const Json::Value & json, const char * key, double def)
{
	const Json::Value & v = json[key];
	return v.isNumeric() ? v.asDouble() : def;
}

Json::Value parseJsonString(const std::string & str)
{
	Json::Value root;
	Json::CharReaderBuilder builder;
	std::string errors;
	std::istringstream stream(str);
	if(!Json::parseFromStream(builder, stream, &root, &errors) && !root.isObject())
		root = Json::Value(Json::objectValue);
	return root;
}
}

static std::string numberToRString(double v)
{
	if(std::isnan(v)) return "NaN";
	if(std::isinf(v)) return v > 0 ? "Inf" : "-Inf";

	if(v == std::floor(v) && std::abs(v) < 1e15)
		return std::to_string(static_cast<long long>(v));

	for(int prec = 1; prec <= 17; prec++)
	{
		char buf[64];
		snprintf(buf, sizeof(buf), "%.*g", prec, v);
		if(std::strtod(buf, nullptr) == v)
			return buf;
	}

	char buf[64];
	snprintf(buf, sizeof(buf), "%.17g", v);
	return buf;
}

ScriptNode::ScriptNode(ScriptNode * parent)
	: QObject(nullptr)
	, _parent(parent)
{
}

void ScriptNode::deleteTree(ScriptNode * node)
{
	if(!node) return;

	for(int i = 0; i < node->childCount(); i++)
		deleteTree(node->childAt(i));

	delete node;
}

std::string ScriptNode::nodeTypeString() const
{
	return ScriptNodeTypeToString(type());
}

ScriptNode::Type ScriptNode::typeFromString(const std::string & str)
{
	return ScriptNodeTypeFromString(str);
}

ScriptNode * ScriptNode::fromJson(const Json::Value & json, ScriptNode * parent, int depth)
{
	JASPTIMER_SCOPE(ScriptNode fromJson);

	//fromJson recurses over the stored constructor JSON, which can come from an untrusted
	//.jasp file: without a depth cap a deeply nested tree stack-overflows here, and the
	//same unbounded depth also walks deleteTree() and toR() afterwards. Legit constructor
	//scripts are shallow; anything past ScriptNodeMaxDepth is treated as malformed and
	//dropped, like the other invalid-node cases below.
	constexpr int ScriptNodeMaxDepth = 200;
	if(depth > ScriptNodeMaxDepth)
	{
		Log::log() << "ScriptNode::fromJson: nesting deeper than " << ScriptNodeMaxDepth
				   << " levels, dropping the rest of the tree (malformed or hostile constructor JSON?)" << std::endl;
		return nullptr;
	}

	if(json.isNull() || !json.isObject())
		return nullptr;

	const std::string nodeType = jsonStr(json, "nodeType");
	const std::string toolTip  = jsonStr(json, "toolTipText");

	if(!ScriptNodeTypeValidName(nodeType))
		return nullptr;

	const ScriptNodeType t = ScriptNodeTypeFromString(nodeType);

	ScriptNode * result = nullptr;

	switch(t)
	{
	case ScriptNodeType::Operator:
	case ScriptNodeType::OperatorVertical:
	{
		auto * op = new ScriptNodeOperator(jsonStr(json, "operator", "+"), t == ScriptNodeType::OperatorVertical, parent);

		op->setLeft(	fromJson(json.get("leftArgument", Json::nullValue),		op, depth + 1));
		op->setRight(	fromJson(json.get("rightArgument", Json::nullValue),	op, depth + 1));

		result = op;
		break;
	}
	case ScriptNodeType::Function:
	{
		std::vector<ScriptNodeFunction::Argument> args;
		std::vector<Json::ArrayIndex> argSources; // index in argsJson of each entry in args (mistyped entries are skipped)
		const Json::Value & argsJson = json.get("arguments", Json::arrayValue);
		const bool argsIsArray = argsJson.isArray();

		for(Json::ArrayIndex i = 0; argsIsArray && i < argsJson.size(); i++)
		{
			const Json::Value & argJson = argsJson[i];
			if(!argJson.isObject())
				continue;

			ScriptNodeFunction::Argument arg;
			arg.name		= jsonStr(argJson, "name");
			arg.optional	= !arg.name.empty() && arg.name[0] == '?';

			if(arg.optional)
				arg.name = arg.name.substr(1);

			const Json::Value & keysJson = argJson.get("dropKeys", Json::arrayValue);
			if(keysJson.isArray())
				for(Json::ArrayIndex k = 0; k < keysJson.size(); k++)
					if(keysJson[k].isString())
						arg.dropKeys.push_back(keysJson[k].asString());

			args.push_back(arg);
			argSources.push_back(i);
		}

		auto * func = new ScriptNodeFunction(jsonStr(json, "functionName"), args, parent);

		for(size_t a = 0; a < args.size(); a++)
			func->setArgumentValue(static_cast<int>(a), fromJson(argsJson[argSources[a]].get("argument", Json::nullValue), func, depth + 1));

		result = func;
		break;
	}
	case ScriptNodeType::RowFunction:
	{
		auto * rowFunc = new ScriptNodeRowFunction(jsonStr(json, "functionName"), parent);

		const Json::Value & droppedItems = json.get("droppedItems", Json::arrayValue);
		if(droppedItems.isArray())
			for(Json::ArrayIndex i = 0; i < droppedItems.size(); i++)
			{
				// Legacy format stores each child as a JSON *string*; accept direct objects too.
				const Json::Value & item = droppedItems[i];

				if(item.isString())
				{
					const std::string itemStr = item.asString();

					if(itemStr == "null" || itemStr.empty())
						rowFunc->addChild(nullptr);
					else
						rowFunc->addChild(fromJson(parseJsonString(itemStr), rowFunc, depth + 1));
				}
				else if(item.isObject())
					rowFunc->addChild(fromJson(item, rowFunc, depth + 1));
				else
					rowFunc->addChild(nullptr);
			}

		if(rowFunc->childCount() == 0)
			rowFunc->addChild(nullptr);

		//User-entered argument names (parallel to droppedItems; absent = all positional).
		const Json::Value & droppedItemNames = json.get("droppedItemNames", Json::nullValue);
		if(droppedItemNames.isArray())
			for(Json::ArrayIndex i = 0; i < droppedItemNames.size(); i++)
				if(droppedItemNames[i].isString())
					rowFunc->setChildLabel(static_cast<int>(i), droppedItemNames[i].asString());

		result = rowFunc;
		break;
	}
	case ScriptNodeType::Column:
	{
		result = new ScriptNodeColumn(
			jsonStr(json, "columnName"),
			jsonInt(json, "columnTypeUser", -1),
			jsonInt(json, "columnTypeDrop", -1),
			parent);

		if(json.isMember("dataSetName"))
			static_cast<ScriptNodeColumn*>(result)->setDataSetName(jsonStr(json, "dataSetName"));

		// the outward reference's filter name (absent = the dataset's default filter).
		if(json.isMember("filterName"))
			static_cast<ScriptNodeColumn*>(result)->setFilterName(jsonStr(json, "filterName"));

		// Provenance stamps of the redesigned palette (absent = defaults, so old
		//constructorJson keeps loading): a filter-as-data reference and the invariant
		//dataset/filter ids the view displays. Mistyped values are skipped, like above.
		const Json::Value & filterRef = json["filterRef"];
		if(filterRef.isBool())
			static_cast<ScriptNodeColumn*>(result)->setIsFilterRef(filterRef.asBool());

		if(json.isMember("isRowRef") && json["isRowRef"].isBool())
			static_cast<ScriptNodeColumn*>(result)->setIsRowRef(json["isRowRef"].asBool());

		if(json.isMember("dataSetId"))
			static_cast<ScriptNodeColumn*>(result)->setDataSetId(jsonInt(json, "dataSetId", -1));

		if(json.isMember("filterId"))
			static_cast<ScriptNodeColumn*>(result)->setFilterId(jsonInt(json, "filterId", -1));
		break;
	}
	case ScriptNodeType::Number:
	{
		auto * lit = new ScriptNodeLiteral(ScriptNodeType::Number, parent);
		lit->setNumberValue(jsonDouble(json, "value", 0));
		result = lit;
		break;
	}
	case ScriptNodeType::Boolean:
	{
		auto * lit = new ScriptNodeLiteral(ScriptNodeType::Boolean, parent);

		const Json::Value & val = json.get("value", false);
		if(val.isString())	lit->setBoolValue(val.asString() == "TRUE");
		else if(val.isBool()) lit->setBoolValue(val.asBool());

		result = lit;
		break;
	}
	case ScriptNodeType::String:
	{
		auto * lit = new ScriptNodeLiteral(ScriptNodeType::String, parent);
		lit->setStringValue(jsonStr(json, "text"));
		result = lit;
		break;
	}
	}

	if(result && !toolTip.empty())
		result->setToolTip(toolTip);

	return result;
}

// --- ScriptNodeOperator ---

ScriptNodeOperator::ScriptNodeOperator(const std::string & op, bool vertical, ScriptNode * parent)
	: ScriptNode(parent)
	, _op(op)
	, _vertical(vertical)
{
}

void ScriptNodeOperator::setLeft(ScriptNode * node)
{
	if(node) node->setParent(this);
	_left = node;
}

void ScriptNodeOperator::setRight(ScriptNode * node)
{
	if(node) node->setParent(this);
	_right = node;
}

Json::Value ScriptNodeOperator::toJson() const
{
	Json::Value json;
	json["nodeType"]		= nodeTypeString();
	json["operator"]		= _op;
	json["leftArgument"]	= _left ? _left->toJson() : Json::nullValue;
	json["rightArgument"]	= _right ? _right->toJson() : Json::nullValue;

	if(!_toolTip.empty())
		json["toolTipText"] = _toolTip;

	return json;
}

std::string ScriptNodeOperator::toR(const ScriptColumnTypeProvider * typeProvider) const
{
	std::string out = "(";
	out += _left ? _left->toR(typeProvider) : "null";
	out += " " + _op + " ";
	out += _right ? _right->toR(typeProvider) : "null";
	out += ")";
	return out;
}

stringvec ScriptNodeOperator::dragKeys(ScriptConstructorMode mode) const
{
	const ScriptOperatorDef * def = ScriptConstructorRegistry::instance().operatorDef(_op, _vertical);

	if(!def) return {"number"};

	// The mode decides e.g. %|% (boolean in a filter, numeric in a computed column).
	return def->dragKeys(mode);
}

bool ScriptNodeOperator::isComplete() const
{
	bool leftOk		= _left ? _left->isComplete() : false;
	bool rightOk	= _right ? _right->isComplete() : false;

	return leftOk && rightOk;
}

stringvec ScriptNodeOperator::dropKeysLeft(ScriptConstructorMode mode) const
{
	const ScriptOperatorDef * def = ScriptConstructorRegistry::instance().operatorDef(_op, _vertical);

	// ==/!= compare like with like: once the other side is filled, this side only accepts what it
	// offers (dropKeysMirrorEachother in the old Operator.qml).
	if(def && def->mirrorKeys() && _right)
		return _right->dragKeys(mode);

	return def ? def->dropKeysLeft(mode) : stringvec{"number"};
}

stringvec ScriptNodeOperator::dropKeysRight(ScriptConstructorMode mode) const
{
	const ScriptOperatorDef * def = ScriptConstructorRegistry::instance().operatorDef(_op, _vertical);

	if(def && def->mirrorKeys() && _left)
		return _left->dragKeys(mode);

	return def ? def->dropKeysRight(mode) : stringvec{"number"};
}

// --- ScriptNodeFunction ---

ScriptNodeFunction::ScriptNodeFunction(const std::string & functionName, ScriptNode * parent)
	: ScriptNode(parent)
	, _functionName(functionName)
{
	const ScriptFunctionDef * def = ScriptConstructorRegistry::instance().functionDef(functionName);

	if(def)
		for(const ScriptParamDef & param : def->params)
			_arguments.push_back({param.name, param.dropKeys, param.optional, nullptr});
}

ScriptNodeFunction::ScriptNodeFunction(const std::string & functionName, const std::vector<Argument> & args, ScriptNode * parent)
	: ScriptNode(parent)
	, _functionName(functionName)
	, _arguments(args)
{
}

void ScriptNodeFunction::setArgumentValue(int index, ScriptNode * node)
{
	if(index < 0 || index >= static_cast<int>(_arguments.size()))
		return;

	if(node) node->setParent(this);
	_arguments[index].value = node;
}

Json::Value ScriptNodeFunction::toJson() const
{
	Json::Value json;
	json["nodeType"]		= nodeTypeString();
	json["functionName"]	= _functionName;
	json["arguments"]		= Json::arrayValue;

	for(const Argument & arg : _arguments)
	{
		Json::Value argJson;
		argJson["name"]		= arg.optional ? "?" + arg.name : arg.name;
		argJson["dropKeys"]	= Json::arrayValue;
		for(const std::string & key : arg.dropKeys)
			argJson["dropKeys"].append(key);
		argJson["argument"]	= arg.value ? arg.value->toJson() : Json::nullValue;

		json["arguments"].append(argJson);
	}

	if(!_toolTip.empty())
		json["toolTipText"] = _toolTip;

	return json;
}

std::string ScriptNodeFunction::toR(const ScriptColumnTypeProvider * typeProvider) const
{
	std::string out = _functionName + "(";

	for(int i = 0; i < static_cast<int>(_arguments.size()); i++)
	{
		if(i > 0) out += ", ";
		out += _arguments[i].value ? _arguments[i].value->toR(typeProvider) : "NULL";
	}

	const ScriptFunctionDef * def = ScriptConstructorRegistry::instance().functionDef(_functionName);
	if(def && def->addsNaRm())
		out += ", na.rm=TRUE";

	out += ")";
	return out;
}

stringvec ScriptNodeFunction::dragKeys(ScriptConstructorMode) const
{
	const ScriptFunctionDef * def = ScriptConstructorRegistry::instance().functionDef(_functionName);
	return def ? def->dragKeys() : stringvec{"number"};
}

bool ScriptNodeFunction::isComplete() const
{
	for(const Argument & arg : _arguments)
	{
		if(arg.optional)
			continue;

		if(!arg.value || !arg.value->isComplete())
			return false;
	}

	return true;
}

// --- ScriptNodeRowFunction ---

ScriptNodeRowFunction::ScriptNodeRowFunction(const std::string & functionName, ScriptNode * parent)
	: ScriptNode(parent)
	, _functionName(functionName)
{
}

ScriptNode * ScriptNodeRowFunction::cloneEmpty() const
{
	auto * out = new ScriptNodeRowFunction(_functionName);
	out->addChild(nullptr);	// the palette clone always starts with one free slot
	return out;
}

void ScriptNodeRowFunction::setChild(int index, ScriptNode * node)
{
	if(index < 0 || index >= static_cast<int>(_children.size()))
		return;

	if(node) node->setParent(this);
	_children[index] = node;
}

void ScriptNodeRowFunction::addChild(ScriptNode * node)
{
	if(node) node->setParent(this);
	_children.push_back(node);
	_childLabels.push_back("");	//new slots start positional
}

void ScriptNodeRowFunction::ensureTrailingEmptySlot()
{
	// Keep a free (null) child at the end so the user can always drop another column.
	for(ScriptNode * child : _children)
		if(!child)
			return;
	addChild(nullptr);
}

void ScriptNodeRowFunction::setChildLabel(int slot, const std::string & label)
{
	if(slot < 0 || slot >= static_cast<int>(_childLabels.size()))
		return;

	_childLabels[slot] = label;
}

std::string ScriptNodeRowFunction::rNamedArgPrefix(const std::string & label)
{
	if(label.empty())
		return "";

	//A valid (unreserved) R identifier is emitted bare; anything else is backtick-quoted, with
	//backticks and backslashes escaped so the emitted code stays syntactic.
	static const stringvec reserved = { "if", "else", "repeat", "while", "function", "for", "in", "next", "break",
										"TRUE", "FALSE", "NULL", "Inf", "NaN", "NA", "NA_integer_", "NA_real_",
										"NA_character_", "NA_complex_", "..." };

	auto isIdentChar = [](char c) { return std::isalnum(static_cast<unsigned char>(c)) || c == '.' || c == '_'; };

	bool bare = !label.empty() && (std::isalpha(static_cast<unsigned char>(label[0])) || (label[0] == '.' && label.size() > 1 && !std::isdigit(static_cast<unsigned char>(label[1]))));
	for(size_t i = 1; bare && i < label.size(); i++)
		bare = isIdentChar(label[i]);
	if(bare)
		for(const std::string & word : reserved)
			if(label == word)
			{
				bare = false;
				break;
			}

	if(bare)
		return label + " = ";

	std::string quoted = "`";
	for(char c : label)
	{
		if(c == '`' || c == '\\')
			quoted += '\\';
		quoted += c;
	}
	quoted += "` = ";
	return quoted;
}

Json::Value ScriptNodeRowFunction::toJson() const
{
	Json::Value json;
	json["nodeType"]		= nodeTypeString();
	json["functionName"]	= _functionName;
	json["droppedItems"]	= Json::arrayValue;

	for(ScriptNode * child : _children)
	{
		if(child)
		{
			Json::Value childJson = child->toJson();
			Json::StreamWriterBuilder builder;
			builder["indentation"] = "";
			json["droppedItems"].append(Json::writeString(builder, childJson));
		}
		else
			json["droppedItems"].append("null");
	}

	//Argument names only when the user entered any: stored constructorJsons without labels keep
	//their exact old shape, and fromJson treats a missing array as all-positional.
	bool anyLabel = false;
	for(const std::string & label : _childLabels)
		if(!label.empty())
		{
			anyLabel = true;
			break;
		}

	if(anyLabel)
	{
		json["droppedItemNames"] = Json::arrayValue;
		for(const std::string & label : _childLabels)
			json["droppedItemNames"].append(label);
	}

	if(!_toolTip.empty())
		json["toolTipText"] = _toolTip;

	return json;
}

std::string ScriptNodeRowFunction::toR(const ScriptColumnTypeProvider * typeProvider) const
{
	// All current row functions emit their jaspR "NaRm" helper; data.frame (the dataset
	// builder) must emit its plain base-R name.
	const ScriptFunctionDef * def = ScriptConstructorRegistry::instance().rowFunctionDef(_functionName);
	std::string out = _functionName + (!def || def->naRmSuffixInR ? "NaRm" : "") + "(";

	bool first = true;
	for(int i = 0; i < static_cast<int>(_children.size()); i++)
	{
		ScriptNode * child = _children[i];
		if(!child) continue;	//a label without an expression is skipped with its slot

		if(!first) out += ", ";
		out += rNamedArgPrefix(childLabel(i));
		out += child->toR(typeProvider);
		first = false;
	}

	out += ")";
	return out;
}

stringvec ScriptNodeRowFunction::dragKeys(ScriptConstructorMode) const
{
	return ScriptConstructorRegistry::rowFunctionKeys();
}

stringvec ScriptNodeRowFunction::slotDropKeys(int, ScriptConstructorMode) const
{
	// data.frame (the dataset builder) accepts any column expression in its slots; the
	// row* functions combine numeric columns only.
	static const stringvec anyColumnKeys = {"string", "boolean", "number"};

	const ScriptFunctionDef * def = ScriptConstructorRegistry::instance().rowFunctionDef(_functionName);
	return def && def->datasetOnly ? anyColumnKeys : ScriptConstructorRegistry::rowFunctionKeys();
}

bool ScriptNodeRowFunction::isComplete() const
{
	for(ScriptNode * child : _children)
		if(child && child->isComplete())
			return true;

	return false;
}

// --- ScriptNodeColumn ---

ScriptNodeColumn::ScriptNodeColumn(const std::string & columnName, int columnTypeUser, int columnTypeDrop, ScriptNode * parent)
	: ScriptNode(parent)
	, _columnName(columnName)
	, _columnTypeUser(columnTypeUser)
	, _columnTypeDrop(columnTypeDrop)
{
}

void ScriptNodeColumn::setColumnTypeUser(int t)
{
	_columnTypeUser = t;
}

void ScriptNodeColumn::setColumnTypeDrop(int t)
{
	_columnTypeDrop = t;
}

int ScriptNodeColumn::effectiveColumnType(int actualColumnType) const
{
	if(_columnTypeDrop != -1)	return _columnTypeDrop;
	if(_columnTypeUser != -1)	return _columnTypeUser;
	return actualColumnType;
}

Json::Value ScriptNodeColumn::toJson() const
{
	Json::Value json;
	json["nodeType"]			= nodeTypeString();
	json["columnName"]			= _columnName;
	json["columnTypeUser"]		= _columnTypeUser;
	json["columnTypeDrop"]		= _columnTypeDrop;

	if(!_dataSetName.empty())
		json["dataSetName"] = _dataSetName;

	// the source slice's filter name rides along when the outward reference
	//names a filter ("" = the dataset's default filter, the v1 dataset-level reference).
	if(!_filterName.empty())
		json["filterName"] = _filterName;

	// Provenance stamps of the redesigned palette, written only when actually stamped:
	//absent keys mean "legacy node" so old constructorJson keeps loading untouched.
	//For a filter-as-data reference the referenced filter's name is in filterName and
	//columnName is empty (the surface form has no column segment).
	if(_isFilterRef)
		json["filterRef"] = true;

	if(_isRowRef)
		json["isRowRef"] = true;

	if(_dataSetId >= 0)
		json["dataSetId"] = _dataSetId;

	if(_filterId >= 0)
		json["filterId"] = _filterId;

	if(!_toolTip.empty())
		json["toolTipText"] = _toolTip;

	return json;
}

std::string ScriptNodeColumn::toR(const ScriptColumnTypeProvider * typeProvider) const
{
	int			effective	= -1;
	std::string	baseStr;

	if(_isRowRef)
	{
		//The "Row" pseudo-column: the referenced slice's 1-based row numbers as data, as the
		//extended bare-name chain (the catalog resolves it; the read materializes the numbers
		//from the frame's own delivery order - properly filtered and sorted).
		//A node with no stamps is the CONTEXT slice's own Row: its bare form is the plain
		//"Row" (referenceChainCatalog's context entry), which resolves in the editor's own
		//namespace exactly like a bare column name does.
		if(_dataSetName.empty())
			return "Row";

		const std::string filterSeg = _filterName.empty() ? DEFAULT_FILTER_NAME : _filterName;
		return ColumnEncoder::columnNameInRScript(_dataSetName + "." + filterSeg + ".Row");
	}

	if(_isFilterRef)
	{
		// A FILTER used as data yields the filter's logical (boolean) vector: it is emitted
		//as the full surface form with an EMPTY column segment and the "logical" type
		//("DataSetTitle"."FilterName"("logical")). Like the column branch below the form is
		//composed, never re-parsed - but it deliberately does NOT run through the
		//effectiveColumnType switch: a logical vector must not pick up an as.character/
		//as.integer wrap, and the user/drop type overrides are meaningless for a filter.
		//The extended bare-name grammar: "DataSet name.Filter name.logical" (the mask is a
		//type suffix like the others). Composed from the STORED names verbatim - the run-time
		//resolution is by name, so a gone dataset/filter fails the run loudly (the loud
		//failure doctrine: never emit something else than what was meant).
		const std::string filterSeg = _filterName.empty() ? DEFAULT_FILTER_NAME : _filterName;
		return ColumnEncoder::columnNameInRScript(_dataSetName + "." + filterSeg + ".logical");
	}

	if(!_dataSetName.empty())
	{
		// an OUTWARD reference - the node carries the source slice's dataset
		//(and optionally its filter) - is emitted as the FULL qualified surface form
		//Dataset.Filter.Column.Type (the dotted chain, unquoted since the quoted grammar was
		//removed with the filters-as-data redesign). The
		//constructor's output is visible R code, so every outward reference uses the full
		//surface grammar (picker cut != output cut). The form is COMPOSED from the stored
		//names verbatim (the grammar accepts the DEFAULT_FILTER spelling), never by re-parsing
		//text. The type provider only knows the own dataset's columns, so it is deliberately
		//not consulted here: the source type comes from the user override the palette stamps
		//at drag time, else live from the referenced dataset's column.
		columnType sourceType = columnType::unknown;

		if(_columnTypeUser > 0)
			sourceType = static_cast<columnType>(_columnTypeUser);
		else if(Workspace * ws = Workspace::singleton())
			if(DataSet * dataSet = ws->dataSetByTitle(tq(_dataSetName)))
				if(Column * column = dataSet->column(_columnName))
					sourceType = column->type();

		effective = effectiveColumnType(int(sourceType));

		//The type segment reflects the SOURCE type (what the reference points at); when even
		//that cannot be resolved (stale slice, no user override) the segment is omitted
		//(optional) and the reference still fails the run loudly. The
		//unknown type must not pick up the as.character default wrap: an unresolvable
		//reference wraps as nothing meaningful, so it emits unwrapped.
		const int segmentType = effective;
		if(effective <= 0)	//columnType::unknown is 0: no resolvable source type
			effective = int(columnType::scale);

		//The extended bare-name chain, composed from the stored names verbatim (the
		//grammar accepts the DEFAULT_FILTER spelling, and an unresolvable chain fails the
		//run loudly - names are the contract).
		const std::string filterSeg = _filterName.empty() ? DEFAULT_FILTER_NAME : _filterName;
		baseStr = _dataSetName + "." + filterSeg + "." + _columnName;

		if(segmentType > 0)
			baseStr += "." + columnTypeToString(static_cast<columnType>(segmentType));

		baseStr = ColumnEncoder::columnNameInRScript(baseStr);
	}
	else
	{
		int actualType = typeProvider ? typeProvider->columnType(_columnName) : 1;
		effective = effectiveColumnType(actualType);

		baseStr = ColumnEncoder::columnNameInRScript(_columnName + "." + columnTypeToString(static_cast<columnType>(effective)));
	}
	
	// Its very hard to compare different levels with each other.
	switch(effective)
	{
	case int(columnType::ordinal):		return "as.integer("   +	baseStr + ")"	;
	case int(columnType::nominal):		return "as.character(" +	baseStr + ")"	;
	default:							return baseStr;	//scale, and the numeric-like date/datetime/currency: the bare `Name.Type` token resolves at the requested type (storage-v2 reinterpretation at read)
	}
}

stringvec ScriptNodeColumn::dragKeys(ScriptConstructorMode) const
{
	//A filter reference IS boolean data (the filter's logical vector): it must drop
	//exactly where booleans belong (the & / | slots, == / !=, data.frame's slots) and
	//allBoolean() requires boolean roots in filter mode. This must win over the
	//drop-time type: a filter ref has no column type.
	if(_isRowRef)
		return {"number"};	//row numbers are a numeric vector

	if(_isFilterRef)
		return {"boolean"};

	if(_columnTypeDrop != -1)
		return ScriptConstructorRegistry::dropKeysForColumnType(_columnTypeDrop);

	return {"number", "string", "ordered"};
}

// --- ScriptNodeLiteral ---

ScriptNodeLiteral::ScriptNodeLiteral(Type literalType, ScriptNode * parent)
	: ScriptNode(parent)
	, _literalType(literalType)
{
}

Json::Value ScriptNodeLiteral::toJson() const
{
	Json::Value json;
	json["nodeType"] = nodeTypeString();

	switch(_literalType)
	{
	case Type::Number:	json["value"] = _numberValue;	break;
	case Type::Boolean:	json["value"] = _boolValue ? "TRUE" : "FALSE";	break;
	case Type::String:	json["text"] = _stringValue;	break;
	default: break;
	}

	if(!_toolTip.empty())
		json["toolTipText"] = _toolTip;

	return json;
}

std::string ScriptNodeLiteral::toR(const ScriptColumnTypeProvider *) const
{
	switch(_literalType)
	{
	case Type::Number:	return numberToRString(_numberValue);
	case Type::Boolean:	return _boolValue ? "TRUE" : "FALSE";
	case Type::String:
	{
		// Escape for a single-quoted R string literal; an unescaped quote or backslash from
		// user input would otherwise produce syntactically invalid R.
		std::string out;
		out.reserve(_stringValue.size() + 2);
		out += '\'';
		for(char c : _stringValue)
		{
			if(c == '\'' || c == '\\')
				out += '\\';
			out += c;
		}
		out += '\'';
		return out;
	}
	default:			return "";
	}
}

stringvec ScriptNodeLiteral::dragKeys(ScriptConstructorMode) const
{
	switch(_literalType)
	{
	case Type::Number:	return {"number"};
	case Type::Boolean:	return {"boolean"};
	case Type::String:	return {"string"};
	default:			return {};
	}
}
