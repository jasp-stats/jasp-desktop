.pragma library

// The logic of TermsSpecification: which specifications a row offers, the names of the parameter fields, and the label of a
// term. A catalogue is an array of specifications as in jaspBase's inst/modelTermSpecifications.json:
//   { name, kind ("continuous", "categorical" or "constant"), default (offered unless a form lists its own), title,
//     label (the term: {x} the variable, {p} a parameter, {p|signed|paren|number|choice}, [ ... ] left out while every
//     parameter in it has its default), parameters: [ { name, type (number, integer, location, choice or level), default,
//     title, min, choices: [ { value, title, short } ], placeholder } ] }

// The default catalogue with the extra specifications of a form: an extra one with the name of a default one replaces it.
function merge(defaults, extra)
{
	var result = defaults.slice();
	(extra || []).forEach(function(specification)
	{
		var index = result.findIndex(function(s) { return s.name === specification.name; });
		if (index >= 0)	result[index] = specification;
		else			result.push(specification);
	});
	return result;
}

function find(catalogue, name)
{
	for (var i = 0; i < catalogue.length; i++)
		if (catalogue[i].name === name) return catalogue[i];
	return null;
}

function kindOf(columnType) { return columnType === "nominal" || columnType === "ordinal" ? "categorical" : "continuous"; }

// The specifications offered for a kind, as DropDown values: `wanted` lists names, "default" standing for every one the
// catalogue offers by default (in catalogue order). Unknown names are left out.
function offered(catalogue, kind, wanted)
{
	var names = [];
	(wanted || ["default"]).forEach(function(name)
	{
		if (name === "default")
			catalogue.forEach(function(s) { if (s["default"] && s.kind === kind && names.indexOf(s.name) < 0) names.push(s.name); });
		else
		{
			var s = find(catalogue, name);
			if (s && s.kind === kind && names.indexOf(name) < 0) names.push(name);
		}
	});
	return names.map(function(name) { var s = find(catalogue, name); return { value: name, label: s.title || name }; });
}

// The constants offered in the variable list of an added row (a specification of kind "constant" takes no variable)
function constantValues(catalogue, wanted)
{
	var values = offered(catalogue, "constant", wanted && wanted.length ? wanted : []);
	return values.length > 0 ? [{ values: values }] : [];
}
function constant(catalogue, wanted, name)
{
	var s = name && (wanted || []).indexOf(name) >= 0 ? find(catalogue, name) : null;
	return s && s.kind === "constant" ? s : null;
}

// An offset has no coefficient: it cannot be part of an interaction
function isOffset(catalogue, name) { var s = find(catalogue, name); return !!s && (s.name === "offset" || s.kind === "constant"); }

// A parameter field is named after its specification: specifications that share a parameter name keep their own value
// and default, and switching back to a specification gives its values back.
function fieldName(specificationName, parameterName) { return specificationName + "_" + parameterName; }

// Every parameter field of a catalogue, of the given types: { field, specification, parameter }
function fields(catalogue, types)
{
	var result = [];
	catalogue.forEach(function(s)
	{
		(s.parameters || []).forEach(function(p)
		{
			if (types.indexOf(p.type || "number") >= 0)
				result.push({ field: fieldName(s.name, p.name), specification: s.name, parameter: p });
		});
	});
	return result;
}

// The default of a parameter, as text ("" when it has none; a default of 0 is one)
function defaultOf(parameter)
{
	var value = parameter ? parameter["default"] : undefined;
	return value === undefined || value === null ? "" : String(value);
}

function _shortest(v)	{ var n = Number(v); return String(v).trim() !== "" && isFinite(n) ? String(n) : String(v); }
function _isNumber(v)	{ return /^-?[0-9]*\.?[0-9]+(e-?[0-9]+)?$/i.test(String(v).trim()); }

// The term of a row: the label pattern of its specification, filled in as jaspBase does in R. `values` maps parameter
// names (not field names) to their values; an empty value is the default (a level's default: the first level).
function label(catalogue, specificationName, variable, values)
{
	var s = find(catalogue, specificationName);
	if (!s || (s.kind !== "constant" && !variable)) return "";

	var params = s.parameters || [];
	function param(n)		{ for (var i = 0; i < params.length; i++) if (params[i].name === n) return params[i]; return null; }
	function valueOf(n)		{ var v = values[n]; return (v === undefined || v === null || String(v) === "") ? defaultOf(param(n)) : String(v); }
	function isDefault(n)	{ var p = param(n); return !p || valueOf(n) === defaultOf(p); }

	// unfinished: a number without default (e.g. the value of a constant offset) not given yet
	if (params.some(function(p) { return (p.type || "number") === "number" && defaultOf(p) === "" && valueOf(p.name) === ""; }))
		return "";

	var withOptional = s.label.replace(/\[([^\]]*)\]/g, function(m, inner)
	{
		var used = (inner.match(/\{[A-Za-z]+/g) || []).map(function(a) { return a.substring(1); });
		return used.every(isDefault) ? "" : inner;
	});

	return withOptional.replace(/\{([A-Za-z]+)(\|([a-z]+))?\}/g, function(m, n, _, filter)
	{
		if (n === "x") return variable;
		var v = valueOf(n);
		if (filter === "signed")	return Number(v) < 0 ? " - " + _shortest(-Number(v)) : " + " + _shortest(v);
		if (filter === "paren")		return _isNumber(v) && Number(v) >= 0 ? _shortest(v) : "(" + v + ")";
		if (filter === "number")	return _shortest(v);
		if (filter === "choice")	{ var c = ((param(n) || {}).choices || []).filter(function(c) { return c.value === v; })[0]; return c ? (c["short"] || c.value) : v; }
		return v;
	});
}
