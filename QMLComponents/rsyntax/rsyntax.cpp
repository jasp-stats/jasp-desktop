//
// Copyright (C) 2013-2021 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as
// published by the Free Software Foundation, either version 3 of the
// License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General Public
// License along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//

#include "rsyntax.h"
#include "analysisform.h"
#include "log.h"
#include <QQmlContext>
#include <QRegularExpression>
#include <QSet>
#include <QLocale>
#include <cmath>
#include "formulasource.h"
#include "controls/jasplistcontrol.h"
#include "boundcontrols/boundcontrolterms.h"
#include "controls/comboboxbase.h"
#include "models/listmodelmultitermsassigned.h"
#include "controls/variableslistbase.h"
#include "workspace.h"

QString RSyntax::FunctionOptionIndent	= "          ";
QString RSyntax::FunctionLineIndent		= "   ";

// A dataset selection option holds a FILTER id on the wire, but the syntax surface
// (generated wrapper defaults, the call shown in the form) carries human strings only: the bare
// dataset title for a default filter, "title - filterName" for a named one, "" for no selection.
// Reverse lookup through the live workspace; a value that already is a surface string (a combo
// holding its value pending) is kept verbatim - re-parsing resolves it right back.
// An id that resolves to nothing (dead filter) renders empty: the shown call then fails loudly
// on re-parse instead of leaking an id into syntax text.
static QString selectionSurfaceFromBoundValue(const Json::Value &value)
{
	const Json::Value * plain = &value;
	if (plain->isObject() && plain->isMember("value"))
		plain = &(*plain)["value"];

	QString text;
	if (plain->isString())			text = tq(plain->asString());
	else if (plain->isIntegral())	text = QString::number(plain->asInt64());
	text = text.trimmed();

	Workspace * workspace = Workspace::singleton();
	if (text.isEmpty() || !workspace)
		return QString();

	bool isNum = false;
	const int filterId = text.toInt(&isNum);
	if (isNum)
		return workspace->datasetSelectionSurface(filterId);

	const QMap<QString, int> surfaceMap = workspace->datasetSelectionSurfaceMap();
	return surfaceMap.contains(text) ? text : QString();
}


RSyntax::RSyntax(AnalysisForm *form) : QObject(form), _form(form)
{
}

QVariantList RSyntax::controlNameToRSyntaxMap() const
{
	QVariantList result;

	for (const QString& key : _controlNameToRSyntaxMap.keys())
	{
		QVariantMap map;
		map[key] =  _controlNameToRSyntaxMap[key];
		result.push_back(map);
	}

	return result;
}

bool RSyntax::setControlNameToRSyntaxMap(const QVariantList &conversions)
{
	QMap<QString, QString> newMap;
	for (const QVariant& conversion : conversions)
	{
		if (conversion.canConvert<QVariantMap>())
		{
			QVariantMap map = conversion.toMap();
			if (map.size() > 0)
			{
				QString key  = map.firstKey();
				newMap[key] = map[key].toString();
			}
		}
	}

	if (newMap != _controlNameToRSyntaxMap)
	{
		_controlNameToRSyntaxMap = newMap;

		_rSyntaxToControlNameMap = QMap<QString, QString>();
		for (const QString& key : _controlNameToRSyntaxMap.keys())
			_rSyntaxToControlNameMap[_controlNameToRSyntaxMap[key]] = key;

		return true;
	}

	return false;
}

QString RSyntax::generateSyntax(bool showAllOptions, bool useHtml) const
{
	QString result;

	QString newLine = useHtml ? "<br>" : "\n",
			indent = useHtml ? "&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;" : FunctionOptionIndent;


	result = _analysisFullName() + "(" + newLine;
	result += indent + "data = NULL," + newLine;
	result += indent + "version = \"" + _form->version() + "\"";

	QStringList formulaSources;
	for (FormulaBase* formula : _formulas)
	{
		bool isNull = false;
		result += "," + newLine + formula->toString(newLine, indent, isNull);
		if (!isNull)
			formulaSources.append(formula->modelSources());
	}

	// script rendering reads the GENERATED Engine tree (component state) with
	//the transient `.filterIds` sidecar stripped - the bytes the deleted mirror held are pinned by
	//the golden harness (tst_generatedOptionsJson*.qml); the script surface and its
	//selection handling are untouched (ScriptConstructorGoldenR known-reds unchanged).
	//`.meta` stays skipped as before.
	Json::Value generatedOptions = _form->createOptionsJson(BoundControl::Engine);
	AnalysisBase::stripTransientSidecar(generatedOptions);
	const Json::Value& optionTree = generatedOptions;
	const QStringList selectionOptions = _form->dataSetSelectionOptionNames();

	for (const std::string& member : optionTree.getMemberNames())
	{
		QString memberQ = tq(member);
		if (member == ".meta" || formulaSources.contains(memberQ)) continue;

		JASPControl* control = _form->getControl(memberQ);
		BoundControl* boundControl = control ? control->boundControl() : nullptr;
		if (!boundControl)
		{
			Log::log() << "No control found with name " << memberQ << " in RSyntax" << std::endl;
			continue;
		}

		const Json::Value& defaultValue = boundControl->defaultBoundValue();
		const Json::Value& foundValue = optionTree.get(member, Json::Value::null);
		if (showAllOptions || _differsFromDefault(defaultValue, foundValue))
		{
			result += "," + newLine + indent + getRSyntaxFromControlName(control) + " = ";

			if (selectionOptions.contains(memberQ))
				result += transformJsonToR(Json::Value(fq(selectionSurfaceFromBoundValue(foundValue))));   //surface string, never the bound id
			else
			{
				JASPListControl* listControl = qobject_cast<JASPListControl*>(control);
				// model() may be null - a TextArea host (e.g. an Rcode editor
				//with its own dataSetSelectionOption) contains variables by declaration now but
				//only creates a term model for the Source/JAGS/Lavaan-family types.
				ListModel* listModel = listControl ? listControl->model() : nullptr;
				//A DropDown of columns is a list control with variables too, but its model holds the columns it offers,
				//not the one it selected: its option is the selected column ({value, types}), given back by its name.
				if (qobject_cast<ComboBoxBase*>(control))
					result += transformJsonToR(foundValue.isObject() && foundValue.isMember("value") ? foundValue["value"] : foundValue);
				else if (listModel && !listControl->hasRowComponent() && listControl->containsVariables() && listControl->useTermsInRSyntax())
					result += _transformInteractionTerms(listModel);
				else if (listControl && listControl->hasRowComponent() && !showAllOptions)
					result += transformJsonToR(_rowOptionsWithoutDefaults(listControl, foundValue));
				else
					result += transformJsonToR(foundValue);
			}
		}
	}

	result += ")";

	return result;
}

bool RSyntax::_differsFromDefault(const Json::Value& defaultValue, const Json::Value& value)
{
	if (defaultValue == value)
		return false;

	// Sometimes a double value is set as integer, so their json value is different: check whether they are really different.
	if (defaultValue.isNumeric() && value.isNumeric())
		return !qFuzzyCompare(defaultValue.asDouble(), value.asDouble());

	return true;
}

Json::Value RSyntax::_rowOptionsWithoutDefaults(JASPListControl* listControl, const Json::Value& option) const
{
	// The rows are the terms of the model, in the same order ({value: rows, types, optionKey} for a list of variables).
	ListModel*			model		= listControl->model();
	const bool			hasTypes	= option.isObject() && option.isMember("value");
	const Json::Value&	rows		= hasTypes ? option["value"] : option;

	if (!model || !rows.isArray() || rows.size() != model->terms().size())
		return option;

	const std::string	keyValue	= fq(listControl->optionKeyValue()),
						keyLabel	= fq(listControl->optionKeyLabel());
	Json::Value			shortRows(Json::arrayValue);

	for (Json::ArrayIndex i = 0; i < rows.size(); i++)
	{
		const Json::Value& row = rows[i];
		if (!row.isObject())
			return option;

		const TermRowKey	key = TermRowKey::ofTerm(model->terms().at(i));
		Json::Value			shortRow(Json::objectValue);

		for (const std::string& member : row.getMemberNames())
		{
			JASPControl*	rowControl	= member == keyValue || member == keyLabel ? nullptr : model->getRowControl(key, tq(member));
			BoundControl*	bound		= rowControl ? rowControl->boundControl() : nullptr;

			// The key of the row, and what has no row control, stay as they are
			if (!bound)
				shortRow[member] = row[member];
			else if (_differsFromDefault(bound->defaultBoundValue(), row[member]))
			{
				JASPListControl* rowList = qobject_cast<JASPListControl*>(rowControl);
				shortRow[member] = rowList && rowList->hasRowComponent() ? _rowOptionsWithoutDefaults(rowList, row[member]) : row[member];
			}
		}

		shortRows.append(shortRow);
	}

	if (!hasTypes)
		return shortRows;

	Json::Value result = option;
	result["value"] = shortRows;
	return result;
}

QString RSyntax::generateWrapper(const QString& moduleName, const QString& analysisName, const QString& qmlFileName, const QString& analysisTitle, bool preloadData, bool multiDataSetAware) const
{
	auto addDoxygenComment = [](const QString& str) -> QString
	{
		QString trimmedStr = str.trimmed();
		if (trimmedStr.isEmpty())
			return "";

		QString result;

		for (const QString& line : trimmedStr.split('\n'))
			result += (!line.startsWith("#' ") ? "#' " : "") + line + '\n';

		return result;
	};

	// generated Engine tree (sidecar stripped), same as generateSyntax.
	Json::Value generatedOptions = _form->createOptionsJson(BoundControl::Engine);
	AnalysisBase::stripTransientSidecar(generatedOptions);
	const Json::Value& optionTree = generatedOptions;

	QString result = "\
#\n\
# Copyright (C) 2013-2025 University of Amsterdam\n\
#\n\
# This program is free software: you can redistribute it and/or modify\n\
# it under the terms of the GNU General Public License as published by\n\
# the Free Software Foundation, either version 2 of the License, or\n\
# (at your option) any later version.\n\
#\n\
# This program is distributed in the hope that it will be useful,\n\
# but WITHOUT ANY WARRANTY; without even the implied warranty of\n\
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the\n\
# GNU General Public License for more details.\n\
#\n\
# You should have received a copy of the GNU General Public License\n\
# along with this program.  If not, see <http://www.gnu.org/licenses/>.\n\
#\n\
\n\
# This is a generated file. Don't change it!\n\
\n\
";
	result += "#' " + analysisTitle + "\n";
	result += "#'\n";
	if (!form()->info().isEmpty())
	{
		result += addDoxygenComment(form()->info());
		result += "#'\n";
	}
	for (const std::string& member : optionTree.getMemberNames())
	{
		JASPControl* control = _form->getControl(tq(member));
		if (control)
			result += addDoxygenComment(control->generateDoxygenHelp());
	}

	if (multiDataSetAware)
	{
		// state the datasets contract on every aware wrapper - the argument is
		//title-keyed (the same titles the selection options carry), every entry is loaded
		//standalone, and the analysis receives filter-id-keyed slices (jaspBase contract).
		result += "#' @param datasets a named list of data.frames keyed by DATASET TITLE - the titles the\n";
		result += "#'   dataset selection options of this form carry (their defaults below, rendered as the\n";
		result += "#'   selection surface, e.g. \"Iris\" or \"Iris - myfilter\"). Every entry is loaded standalone\n";
		result += "#'   into the bridge workspace (runWrappedAnalysis stores them via jaspSyntax::loadDataSets,\n";
		result += "#'   each under its own name as the dataset title); the analysis itself receives its slices\n";
		result += "#'   keyed by filter id - the jaspBase datasets contract (see jaspBase::runJaspResults).\n";
	}

	result += "#' @param ... options that are not an argument of this function: the options of an older version of the\n";
	result += "#'   analysis, to be used together with `version`. They are upgraded to the options of this version.\n";
	// The wrapper is the analysis' user-facing function: with @export a module whose NAMESPACE roxygen2 generates
	//exports it like any other function, instead of losing a hand-added export(<analysis>) at the next roxygenise().
	//A hand-written NAMESPACE (not starting with "# Generated by roxygen2") is left alone by roxygen2, so it changes nothing there.
	result += "#' @export\n";

	result += analysisName + " <- function(\n";
	// A multiDataSetAware analysis takes its data as a named list of datasets (names = dataset
	// TITLES - the title surface the selection options carry; the slices R
	// receives at run time are keyed by filter id, the jaspBase contract) instead of a single
	// data frame.
	result += FunctionOptionIndent + (multiDataSetAware ? "datasets = NULL,\n" : "data = NULL,\n");
	result += FunctionOptionIndent + "version = \"" + form()->version() + "\"";
	for (FormulaBase* formula : _formulas)
		result += ",\n" + FunctionOptionIndent + formula->name() + " = NULL";

	for (FormulaBase* formula : _formulas)
	{
		QStringList extraOptions = formula->extraOptions();
		for (const QString& extraOption : extraOptions)
			result += ",\n" + FunctionOptionIndent + extraOption + " = NULL";
	}

	QStringList optionsWithFormula;
	for (FormulaBase* formula : _formulas)
		optionsWithFormula += formula->extraOptions(true, true);

	const QStringList selectionOptions = _form->dataSetSelectionOptionNames();

	// the aware wrapper's body resolves its primary dataset (the frame the formula
	//machinery evaluates against) through the selection options' TITLE surface, so the emitted
	//argument names of the selection options are collected here while the arguments are emitted.
	QStringList emittedSelectionArgs;

	QSet<QString> wrapperArgs;	//argument names emitted so far, to keep the generated function valid R

	for (const std::string& member : optionTree.getMemberNames())
	{
		QString memberQ = tq(member);
		if (member == ".meta") continue;

		JASPControl* control = _form->getControl(memberQ);
		BoundControl* boundControl = control ? control->boundControl() : nullptr;
		if (!boundControl)
		{
			Log::log() << "No control found with name " << memberQ << " in RSyntax" << std::endl;
			continue;
		}

		const Json::Value& defaultValue = boundControl->defaultBoundValue();
		const QString optionName = getRSyntaxFromControlName(control);
		if (!isRSyntaxIdentifier(optionName) || optionName == "data" || optionName == "datasets" || optionName == "version" || wrapperArgs.contains(optionName))
		{
			//Not a usable R argument (jaspTestModule's testOptionNames has controls named 'data',
			//'formula' and even '*^&*^&%jkkh'): leave it out rather than emit a broken wrapper.
			Log::log() << "RSyntax: skipping wrapper argument for control '" << fq(memberQ) << "'" << std::endl;
			continue;
		}
		wrapperArgs.insert(optionName);

		// a selection default enters the wrapper as its surface string (bare
		//title / "title - filterName", "" when nothing was selected) - never as the bound filter
		//id, which is internal wire format.
		const Json::Value renderedDefault = selectionOptions.contains(memberQ)
				? Json::Value(fq(selectionSurfaceFromBoundValue(defaultValue)))
				: defaultValue;
		result += ",\n" + FunctionOptionIndent + optionName + " = " + transformJsonToR(renderedDefault);

		JASPListControl* listControl = qobject_cast<JASPListControl*>(control);
		if (listControl)
			optionsWithFormula.push_back(optionName);
	}

	// reorder to REGISTRATION order (dataSetSelectionOptionNames, the form's own
	//section order - its first selection is the primary slice), not the alphabetically sorted
	//json member order the emit loop above walks.
	emittedSelectionArgs.clear();
	for (const QString & selectionOption : selectionOptions)
	{
		JASPControl* selectionControl = _form->getControl(selectionOption);
		const QString selectionArg = selectionControl ? getRSyntaxFromControlName(selectionControl) : QString();
		if (!selectionArg.isEmpty() && wrapperArgs.contains(selectionArg))
			emittedSelectionArgs.push_back(selectionArg);
	}

	// The ellipsis takes the options this version of the form does not have as an argument: a call written for an older
	// version of the module (`version = ...`) can use options that were renamed or removed since. They are passed on
	// with the others, and it is the form (through Upgrades.qml) that turns them into the options of this version.
	// Being last, the ellipsis does not change how the arguments before it are matched. Without `version` nothing is
	// upgraded and the form would drop them silently, so they stay the error they were (a typo in an option name).
	result += ",\n" + FunctionOptionIndent + "...";

	result += ") {\n\n"
	+ FunctionLineIndent + "options <- mget(setdiff(names(formals(sys.function())), \"...\"), envir = environment(), inherits = FALSE)\n"
	+ FunctionLineIndent + "options <- c(options, list(...))\n"
	+ FunctionLineIndent + "if (!all(nzchar(names(options))) || anyDuplicated(names(options)))\n"
	+ FunctionLineIndent + FunctionLineIndent + "stop(gettextf(\"The extra options given to %s must be named, each name once.\", \"" + analysisName + "\"), domain = NA)\n"
	+ FunctionLineIndent + "if (...length() > 0L && missing(version))\n"
	+ FunctionLineIndent + FunctionLineIndent + "stop(gettextf(\"%1$s has no option %2$s. Options of an older version need the `version` they were written for.\", \"" + analysisName + "\", paste(names(list(...)), collapse = \", \")), domain = NA)\n"
	+ FunctionLineIndent + (multiDataSetAware ? "options[[\"datasets\"]] <- NULL\n" : "options[[\"data\"]] <- NULL\n")
	+ FunctionLineIndent + "options[[\"version\"]] <- NULL\n\n";

	if (multiDataSetAware)
	{
		//No store block here on purpose: jaspBase does not export storeDataSets (zero-export
		//contract) and runWrappedAnalysis already loads the datasets through the bridge itself
		//(jaspBase::storeDataSets -> jaspSyntax::loadDataSets: every entry is loaded standalone,
		//under its own name as the dataset title).
		//
		// `datasets` must arrive as a named list keyed by DATASET TITLE - the same
		//title surface the dataset selection options carry (their argument defaults above are
		//rendered through selectionSurfaceFromBoundValue, never the bound filter id). The
		//positional `datasets[[1]]` pin is gone: the dataset that plays `data` (the frame the
		//formula machinery evaluates against) is the first selection option whose effective
		//value names one of the loaded datasets - resolved at run time from `options`, because
		//a wrapper file is generated once (empty or session-bound selections) but must run
		//against any selection the caller passes.
		QString selectionOptionList;
		for (const QString & selectionArg : emittedSelectionArgs)
		{
			if (!selectionOptionList.isEmpty()) selectionOptionList += ", ";
			selectionOptionList += "\"" + selectionArg + "\"";
		}

		result += "\n"
		+ FunctionLineIndent + "# `datasets` must be a named list of data.frames keyed by DATASET TITLE - the\n"
		+ FunctionLineIndent + "# titles the dataset selection options of this form carry (e.g. list(Iris = iris, Sleep = sleep)).\n"
		+ FunctionLineIndent + "# No positional pin: the dataset that plays `data` (the frame the formula machinery evaluates\n"
		+ FunctionLineIndent + "# against) is the first selection option whose effective value names one of the loaded datasets,\n"
		+ FunctionLineIndent + "# resolved at run time from `options`. Every entry is loaded standalone by runWrappedAnalysis\n"
		+ FunctionLineIndent + "# (jaspBase::storeDataSets -> jaspSyntax::loadDataSets, each under its own name as the dataset\n"
		+ FunctionLineIndent + "# title); the analysis itself receives its slices keyed by filter id (jaspBase datasets contract).\n"
		+ FunctionLineIndent + "selectionOptions <- c(" + selectionOptionList + ")\n"
		+ FunctionLineIndent + "data <- NULL\n"
		+ FunctionLineIndent + "if (!is.null(datasets) && length(datasets)) {\n"
		+ FunctionLineIndent + FunctionLineIndent + "for (selectionOption in selectionOptions) {\n"
		+ FunctionLineIndent + FunctionLineIndent + FunctionLineIndent + "selectionValue <- options[[selectionOption]]\n"
		+ FunctionLineIndent + FunctionLineIndent + FunctionLineIndent + "if (!is.character(selectionValue) || length(selectionValue) != 1L || is.na(selectionValue) || !nzchar(selectionValue)) next\n"
		+ FunctionLineIndent + FunctionLineIndent + FunctionLineIndent + "if (selectionValue %in% names(datasets)) { data <- datasets[[selectionValue]]; break }\n"
		+ FunctionLineIndent + FunctionLineIndent + FunctionLineIndent + "bareTitle <- sub(\" - [^-]*$\", \"\", selectionValue) # 'Title - filterName' surface: bare-title fallback, best effort\n"
		+ FunctionLineIndent + FunctionLineIndent + FunctionLineIndent + "if (bareTitle %in% names(datasets)) { data <- datasets[[bareTitle]]; break }\n"
		+ FunctionLineIndent + FunctionLineIndent + "}\n"
		+ FunctionLineIndent + "if (is.null(data)) {\n"
		+ FunctionLineIndent + FunctionLineIndent + "if (length(selectionOptions))\n"
		+ FunctionLineIndent + FunctionLineIndent + FunctionLineIndent + "stop(gettextf(\"`datasets` must be a named list keyed by dataset title (e.g. list(Iris = iris)): the dataset selection option(s) %1$s select a title matching none of: %2$s\", paste(selectionOptions, collapse = \", \"), paste(names(datasets), collapse = \", \")), domain = NA)\n"
		+ FunctionLineIndent + FunctionLineIndent + "data <- datasets[[1L]] # this form has no dataset selection surface: the first entry is the documented primary (jaspSyntax::loadDataSets)\n"
		+ FunctionLineIndent + "}\n"
		+ FunctionLineIndent + "}\n\n";
	} else
	{
		result += "\n"
		+ FunctionLineIndent + "if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {\n"
		+ FunctionLineIndent + FunctionLineIndent + "jaspBase::storeDataSet(data)\n"
		+ FunctionLineIndent + "}\n\n";
	}

	for (FormulaBase* formula : _formulas)
	{
		result += ""
		+ FunctionLineIndent + "if (!is.null(formula)) {\n"
		+ FunctionLineIndent + FunctionLineIndent + "if (!inherits(" + formula->name() + ", \"formula\")) {\n"
		+ FunctionLineIndent + FunctionLineIndent + FunctionLineIndent + formula->name() + " <- as.formula(" + formula->name() + ")\n"
		+ FunctionLineIndent + FunctionLineIndent + "}\n"
		+ FunctionLineIndent + FunctionLineIndent + "options$" + formula->name() + " <- jaspBase::jaspFormula(" + formula->name() + ", data)\n"
		+ FunctionLineIndent + "}\n";
	}

	if (optionsWithFormula.length() > 0)
	{
		result += ""
		+ FunctionLineIndent + "optionsWithFormula <- c(";
		bool isFirst = true;
		for (const QString& optionName : optionsWithFormula)
		{
			if (!isFirst) result += ", ";
			result += "\"" + optionName + "\"";
			isFirst = false;
		}
		result += ")\n"
		+ FunctionLineIndent + "for (name in optionsWithFormula) {\n"
		+ FunctionLineIndent + FunctionLineIndent + "if ((name %in% optionsWithFormula) && inherits(options[[name]], \"formula\")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)"
		+ FunctionLineIndent + "}\n";
	}

	// Only the arguments of the call are options: the form gives the others their default, as in JASP, where a default
	// can depend on other options (`checked: secondaryFactor.count === 0`). The default of an argument is the default
	// of its control in an empty form, so passing it would override what the form gives once the call's options are set.
	result += "\n"
	+ FunctionLineIndent + "# Options not given in the call get their default from the form, which can depend on the other options.\n"
	+ FunctionLineIndent + "options <- options[names(options) %in% names(match.call())[-1L]]\n"
	+ FunctionLineIndent + "return(jaspBase::runWrappedAnalysis(\"" + moduleName + "\", \"" + analysisName + "\", \"" + qmlFileName + "\", options, version, " + (preloadData ? "TRUE" : "FALSE") + (multiDataSetAware ? ", datasets = datasets" : "") + "))\n"
	+ "}";

	return result;
}

void RSyntax::setUp()
{
	for (FormulaBase* formula : _formulas)
	{
		formula->setUp();
		connect(formula,	&FormulaBase::somethingChanged, this, &RSyntax::somethingChanged, Qt::QueuedConnection);
	}
}

FormulaBase* RSyntax::getFormula(const QString& name) const
{
	for (FormulaBase* formula : _formulas)
		if (formula->name() == name)
			return formula;

	return nullptr;
}

void RSyntax::addFormula(FormulaBase *formula)
{
	if (getFormula(formula->name()))
		_form->addFormError(tr("Formula with name '%1' is defined twice").arg(formula->name()));
	else if (_form->getControl(formula->name()))
		_form->addFormError(tr("A control and a formula have the same name '%1'").arg(formula->name()));
	else
		_formulas.append(formula);
}

bool RSyntax::parseRSyntaxOptions(Json::Value &options) const
{
	Log::log() << "Parse Syntax Options: " << options.toStyledString() << std::endl;
	if (!options.isObject())
	{
		addError("Wrong type of options!");
		return false;
	}

	Json::Value::Members members  = options.getMemberNames();
	for (const std::string& member : members)
	{
		QString syntaxName = tq(member),
				controlName = syntaxName;
		if (_rSyntaxToControlNameMap.contains(syntaxName))
		{
			controlName = _rSyntaxToControlNameMap[syntaxName];
			if (controlName != syntaxName)
			{
				options[fq(controlName)] = options[member];
				options.removeMember(member);
			}
		}

	}

	if (!normalizeListOptions(options))
		return false;

	for (FormulaBase* formula : _formulas)
		formula->parseRSyntaxOptions(options);

	return !hasError();
}

bool RSyntax::normalizeListOptions(Json::Value &options) const
{
	if (!options.isObject())
		return true;

	for (const std::string& member : options.getMemberNames())
	{
		QString controlName = tq(member);

		JASPListControl* listControl = qobject_cast<JASPListControl*>(_form->getControl(controlName));
		if (listControl)
		{
			BoundControl* boundControl = listControl->boundControl();
			Json::Value defaultOption = boundControl != nullptr ? boundControl->defaultBoundValue() : Json::Value::null;
			const Json::Value& option = options[fq(controlName)];

			// For user-friendliness purpose, an option that should have a structure (list of strings, or list of lists of strings...),
			// can accept just a string. This may happen in 2 cases:
			// . a formula is used
			// . an array of strings contain only 1 element: this element is set without list.
			BoundControlTerms* boundControlTerms = dynamic_cast<BoundControlTerms*>(boundControl);

			if (option.isObject() && option.isMember("rhs") && boundControlTerms)
			{
				// When a formula is used, just parse it
				FormulaParser::ParsedTerms parsedTerms;
				QString error;

				VariableInfo * rhsVarInfo = form() ? form()->varInfo() : nullptr;

				if (!FormulaParser::parse(option["rhs"], false, parsedTerms, error, rhsVarInfo ? rhsVarInfo->provider() : nullptr))
				{
					addError(error);
					return false;
				}
				Json::Value newOption = boundControlTerms->addTermsToOption(Json::Value::null, parsedTerms.fixedTerms);
				options[fq(controlName)] = newOption;
			}
			else if (defaultOption.isArray() && option.isString())
			{
				// To make it easier, it is allowed to set a string when a Variables list has only 1 value: set back an array
				Json::Value newOption(Json::arrayValue);
				QString optionString = tq(option.asString());
				if (!optionString.isEmpty())
					newOption.append(fq(optionString));
				options[fq(controlName)] = newOption;
			}
		}
	}

	return true;
}

QStringList RSyntax::optionsWithoutControl(const Json::Value &options) const
{
	QStringList result, formulaOptions;

	if (!options.isObject())
		return result;

	for (FormulaBase* formula : _formulas)
		formulaOptions << formula->name() << formula->extraOptions(true) << formula->extraOptions(false);

	for (const std::string& member : options.getMemberNames())
	{
		const QString name = tq(member);

		if (!name.startsWith('.') && !_form->getControl(name) && !formulaOptions.contains(name)) // .meta and the like are not options
			result.append(name);
	}

	return result;
}

void RSyntax::addError(const QString &msg) const
{
	_form->addControlError(_form->getControl(_form->rSyntaxControlName), msg);
}

bool RSyntax::hasError() const
{
	return _form->hasError();
}

// A string literal R reads back as str: backslashes and double quotes are escaped. Other characters (e.g. the new lines of
// R code) may stay as they are in an R string.
QString RSyntax::_rStringLiteral(const QString& str)
{
	QString escaped = str;
	escaped.replace("\\", "\\\\").replace("\"", "\\\"");
	return "\"" + escaped + "\"";
}

// A name that is not a syntactic R name (e.g. with a space, or a reserved word) must be backquoted
QString RSyntax::_transformToRName(const QString &name)
{
	static const QRegularExpression	syntacticName("^((([A-Za-z]|[.][A-Za-z._])[A-Za-z0-9._]*)|[.])$");
	static const QStringList		reservedWords = { "if", "else", "repeat", "while", "function", "for", "next", "break", "TRUE", "FALSE", "NULL", "Inf", "NaN", "NA", "NA_integer_", "NA_real_", "NA_character_", "NA_complex_", "in" };

	if (syntacticName.match(name).hasMatch() && !reservedWords.contains(name))
		return name;

	QString escaped = name;
	escaped.replace("\\", "\\\\").replace("`", "\\`");
	return "`" + escaped + "`";
}

// Used by generateWrapper's argument guard and the empty-name routing in transformJsonToR below
bool RSyntax::isRSyntaxIdentifier(const QString& name)
{
	//R syntactic names: start with a letter or a dot not followed by a digit, then letters, digits, dot, _
	static const QRegularExpression rName("^[A-Za-z.][A-Za-z0-9._]*$");
	return !name.isEmpty() && rName.match(name).hasMatch();
}

QString RSyntax::transformJsonToR(const Json::Value &json)
{
	QString result;

	switch (json.type())
	{
		case Json::nullValue:
			result = "NULL";
		break;
		case Json::booleanValue:
			result = json.asBool() ? "TRUE" : "FALSE";
		break;
		case Json::stringValue:
			result = _rStringLiteral(tq(json.asString()));
		break;
		case Json::intValue:
			result = QString::number(json.asInt64());
		break;
		case Json::uintValue:
			result = QString::number(json.asUInt64());
		break;
		case Json::realValue:
		{
			const double value = json.asDouble();

			if (std::isnan(value))			result = "NaN";
			else if (std::isinf(value))		result = value > 0 ? "Inf" : "-Inf";
			else							result = QString::number(value, 'g', QLocale::FloatingPointShortest); // The shortest text R reads back as this very number (no locale: it goes to R)
		}
		break;
		case Json::arrayValue:
			if (json.size() == 0) result = "list()";
			else if (json.size() == 1 && (!json[uint(0)].isArray() && !json[uint(0)].isObject()))
				result = transformJsonToR(json[uint(0)]);
			else
			{
				bool first = true;
				int index = -1;
				result = "list(";
				for (const Json::Value& val : json)
				{
					index++;
					if (!first) result += ", ";
					result += transformJsonToR(val);
					first = false;
				}
				result += ")";
			}
		break;
		case Json::objectValue:
		{
			bool first = true;

			//Member names must be valid R names to emit list(name = value); a quoted name fixes most
			//of them, but R rejects even list("" = 1) - so when any name cannot be quoted into
			//validity the whole object goes through names<- instead.
			QStringList memberNames;
			bool needsNamesAssignment = false;
			for (const std::string& member : json.getMemberNames())
			{
				QString memberName = tq(member);
				memberNames += memberName;
				if (!isRSyntaxIdentifier(memberName) && memberName.isEmpty())
					needsNamesAssignment = true;
			}

			if (needsNamesAssignment)
			{
				result = "local({ .l <- list(";
				QStringList namesR;
				first = true;
				for (const std::string& member : json.getMemberNames())
				{
					if (!first) result += ", ";
					result += transformJsonToR(json.get(member, Json::Value::null));
					namesR += _rStringLiteral(tq(member));
					first = false;
				}
				result += "); names(.l) <- c(" + namesR.join(", ") + "); .l })";
				return result;
			}

			result = "list(";
			for (const std::string& member : json.getMemberNames())
			{
				const Json::Value& val = json.get(member, Json::Value::null);
				if (!first) result += ", ";
				if (!member.empty())
					result += _transformToRName(tq(member)) + " = ";
				result += transformJsonToR(val);
				first = false;
			}
			result += ")";
		}
	}

	return result;
}

bool RSyntax::_areTermsVariables(ListModel* model, const Terms& terms) const
{
	QStringList variables = model->requestInfo(varInfoType::VariableNames).toStringList();

	for (const Term& term : terms)
		for (const QString& comp : term.components())
			if(!variables.contains(comp))
				return false;

	return true;
}

QString RSyntax::_transformInteractionTerms(ListModel* model) const
{
	const Terms& terms = model->terms();

	if (terms.size() == 0)	return "NULL";

	// the emission context - the analysis' own filter (else the shown-filter
	//fallback) is the namespace bare names resolve in at run time (the self-reference rule);
	//terms stamped with another live filter id emit the qualified minimal form, -1/own-filter
	//terms stay byte-identical.
	int contextFilterId = FormulaSource::contextFilterIdForForm(_form);
	Workspace * ws = Workspace::singleton();

	if (_areTermsVariables(model, terms) && model->listView()->mayUseFormula())	return "~ " + FormulaSource::generateInteractionTerms(terms, model->getVariableTypes(true), contextFilterId);

	//A list with several columns (e.g. the pairs of a paired samples t-test) keeps its terms flattened: its rows are its tuples
	VariablesListBase			* variablesList		= qobject_cast<VariablesListBase*>(model->listView());
	ListModelMultiTermsAssigned	* multiTermsModel	= qobject_cast<ListModelMultiTermsAssigned*>(model);
	if (multiTermsModel && variablesList && variablesList->columns() > 1)
	{
		QStringList rows;
		for (const Terms& tuple : multiTermsModel->tuples())
		{
			QStringList components;
			for (const Term& term : tuple)
				components.append("\"" + (term.components().isEmpty() ? QString() : _rLiteralForTermComponent(term, term.components()[0], contextFilterId, ws)) + "\"");
			rows.append("c(" + components.join(", ") + ")");
		}
		return "list(" + rows.join(", ") + ")";
	}

	QString result = "list(";
	bool first = true;
	for (const Term& term : terms)
	{
		if (!first) result += ", ";
		first = false;
		QStringList components = term.components();
		if (components.length() == 1)
			result += "\"" + _rLiteralForTermComponent(term, components[0], contextFilterId, ws) + "\"";
		else
		{
			result += "list(";
			bool firstComponent = true;
			for (const QString& component : components)
			{
				if (!firstComponent) result += ", ";
				firstComponent = false;
				result += "\"" + _rLiteralForTermComponent(term, component, contextFilterId, ws) + "\"";
			}
			result += ")";
		}
	}

	result += ")";


	return result;
}

QString RSyntax::_rLiteralForTermComponent(const Term& term, const QString& component, int contextFilterId, Workspace* ws) const
{
	// the list() branch has no per-term type info, so the qualified minimal form
	//is rendered with columnType::unknown (no type segment). A dead slice renders to nothing:
	//the bare name is kept under a loud log (parseable R resolving through the context
	//fallback, wrong-slice but never a made-up form), exactly like the formula branch.
	QString value = component;

	if (contextFilterId >= 0 && term.filterId() >= 0 && term.filterId() != contextFilterId)
	{
		QString qualified = ws ? ws->renderQualifiedColumnRef(contextFilterId, term.filterId(), component.toStdString(), columnType::unknown) : QString();

		if (!qualified.isEmpty())	value = qualified;
		else
			Log::log() << "RSyntax::_transformInteractionTerms: term component '" << component.toStdString()
					   << "' is stamped with filter id " << term.filterId()
					   << " which renders to nothing (dead slice); emitting the bare name under the context namespace" << std::endl;
	}

	//Only a (re)rendered qualified form is escaped for the R string literal: its grammar puts
	//double quotes (and possibly backslashes) inside the component. Legacy bare components
	//keep the historical verbatim wrap (byte-identity).
	if (value != component)
		value.replace("\\", "\\\\").replace("\"", "\\\"");

	return value;
}

QString RSyntax::_analysisFullName() const
{
	return _form->module() + "::" + _form->name();
}

QString RSyntax::getRSyntaxFromControlName(JASPControl *control) const
{
	return getRSyntaxFromControlName(control->name());
}

QString	RSyntax::getRSyntaxFromControlName(const QString& name)	const
{
	return _controlNameToRSyntaxMap.value(name, name);
}

QString RSyntax::getControlNameFromRSyntax(const QString &name) const
{
	return _rSyntaxToControlNameMap.value(name, name);
}
