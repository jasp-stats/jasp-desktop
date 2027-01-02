//
// Copyright (C) 2013-2018 University of Amsterdam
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

#include "analysisform.h"
#include "controls/textareabase.h"
#include "knownissues.h"
#include <cmath>
#include "boundcontrols/boundcontrol.h"
#include "qutils.h"
#include "controls/jasplistcontrol.h"
#include "controls/expanderbuttonbase.h"
#include "controls/radiobuttonsgroupbase.h"
#include "controls/radiobuttonbase.h"
#include "controls/comboboxbase.h"
#include "controls/textinputbase.h"
#include "controls/componentslistbase.h"
#include "controls/variablesformbase.h"
#include "controls/tableviewbase.h"
#include "controls/factorsformbase.h"
#include "controls/factorlevellistbase.h"
#include "controls/inputlistbase.h"
#include "controls/colorpickerbase.h"
#include "controls/rowcontrols.h"
#include "models/listmodel.h"
#include "log.h"
#include "controls/jaspcontrol.h"
#include "rsyntax/rsyntax.h"
#include "filter.h"
#include "dataset.h"
#include <QQmlProperty>
#include <QQmlContext>
#include <QQmlEngine>
#include <QTimer>
#include <QScopeGuard>
#include "preferencesmodelbase.h"
#include "workspace.h"
#include "columnencoder.h"	// FILTERIDS_SELF for the collision-tolerant sidecar placement
#include "modules/dynamicmodule.h"

using namespace std;

const QString AnalysisForm::rSyntaxControlName = "__RSyntaxTextArea";
const QString AnalysisForm::rSyntaxViewName = "__RSyntaxView";

AnalysisForm::AnalysisForm(QQuickItem *parent) : QQuickItem(parent)
{
	setObjectName("AnalysisForm");

	_rSyntax = new RSyntax(this);
	_varInfo = new VariableInfo(nullptr, this);
	
	connect(this,									&AnalysisForm::filterChanged,					varInfo(),	&VariableInfo::setProvider	);

	// _startRSyntaxTimer is used to call setRSyntaxText only once in a event loop.

	connect(this,									&AnalysisForm::infoChanged,						this,		&AnalysisForm::helpMDChanged								);
	connect(this,									&AnalysisForm::infoBottomChanged,				this,		&AnalysisForm::helpMDChanged								);
	connect(this, 									&AnalysisForm::formCompletedSignal, 			this,		&AnalysisForm::formCompletedHandler, 	Qt::DirectConnection);
	connect(this,									&AnalysisForm::analysisChanged,					this,		&AnalysisForm::knownIssuesUpdated,		Qt::QueuedConnection);
	connect(KnownIssues::issues(),					&KnownIssues::knownIssuesUpdated,				this,		&AnalysisForm::knownIssuesUpdated,		Qt::QueuedConnection);
	connect(this,									&AnalysisForm::showAllROptionsChanged,			this,		&AnalysisForm::rSyntaxTextChanged,		Qt::QueuedConnection);
	connect(PreferencesModelBase::preferences(),	&PreferencesModelBase::showRSyntaxChanged,		this,		&AnalysisForm::rSyntaxTextChanged,		Qt::QueuedConnection);
	connect(PreferencesModelBase::preferences(),	&PreferencesModelBase::showRSyntaxChanged,		this,		&AnalysisForm::clearHiddenRSyntaxError							);
	connect(PreferencesModelBase::preferences(),	&PreferencesModelBase::showAllROptionsChanged,	this,		&AnalysisForm::showAllROptionsChanged,	Qt::QueuedConnection);
	connect(PreferencesModelBase::preferences(),	&PreferencesModelBase::developerModeChanged,	this,		&AnalysisForm::helpMDChanged,			Qt::QueuedConnection);
	connect(this,									&AnalysisForm::analysisChanged,					this,		&AnalysisForm::rSyntaxTextChanged,		Qt::QueuedConnection);
	// the wrapper call shown in the form is *rendered* text - dataset/filter
	//strings resolved through the live workspace map. The map itself always self-syncs, but an
	//already-shown call does not until it is re-rendered, so a language change (which may swap
	//any translatable fragment that ever entered the render) re-emits it. Analyses::
	//languageChangedHandler emits this signal on every form.
	connect(this,									&AnalysisForm::languageChanged,					this,		&AnalysisForm::rSyntaxTextChanged,		Qt::QueuedConnection);
}

AnalysisForm::~AnalysisForm()
{
	Log::log() << "~AnalysisForm " << this << std::endl;
}

void AnalysisForm::runRScript(const QString & script, const QString & controlName, bool useDataSetEnv)
{
	if(_analysis && !_removed)
	{
		if(_valueChangedSignalsBlocked == 0)	_analysis->sendRScript(script, controlName, useDataSetEnv);
		else									_waitingRScripts.push(std::make_tuple(script, controlName, useDataSetEnv));
	}
}

void AnalysisForm::runFilter(const QString & name)
{
	if(_analysis && !_removed)
	{
		if(_valueChangedSignalsBlocked == 0)	_analysis->sendFilter(name);
		else									_waitingFilters.insert(name);
	}
}

Filter *AnalysisForm::filter()
{
	return _analysis ? _analysis->filter() : nullptr;
}

void AnalysisForm::refreshAnalysis()
{
	_analysis->refresh();
}

QString AnalysisForm::generateWrapper(const QString& moduleName, const QString& analysisName, const QString& qmlFileName, const QString& analysisTitle, bool preloadData, bool multiDataSetAware)
{
	return _rSyntax->generateWrapper(moduleName, analysisName, qmlFileName, analysisTitle, preloadData, multiDataSetAware);
}

QVariant AnalysisForm::getConstant(QString key, QVariant defaultValue) const
{
	if(_analysis)
		return _analysis->getConstant(key, defaultValue);
	return defaultValue;
}

QVariant AnalysisForm::getConstant(QString key, QVariant defaultValue, QString module, QString analysis) const
{
	if(_analysis)
		return _analysis->getConstant(key, defaultValue, module, analysis);
	return defaultValue;
}

QVariant AnalysisForm::options() const
{
	// the QML-visible options are the GENERATED Engine tree (component state)
	//with the transient `.filterIds` sidecar stripped - the same view the RPC hands out, and what
	//the old mirror returned (modulo the provenance keys that were already documented-dead).
	if(!_analysis)
		return jsonToQVariant(Json::Value(Json::objectValue));

	Json::Value options = _analysis->createOptionsJson(BoundControl::Engine);
	AnalysisBase::stripTransientSidecar(options);
	return jsonToQVariant(options);
}

void AnalysisForm::setOptions(const QVariantMap &options)
{
	_analysis->setPendingOptions(qvariantToJson(options));
	setAnalysisUp();
}

void AnalysisForm::itemChange(QQuickItem::ItemChange change, const QQuickItem::ItemChangeData &value)
{
	if (change == ItemChange::ItemSceneChange && !value.window)
		cleanUpForm();
	QQuickItem::itemChange(change, value);
}

void AnalysisForm::cleanUpForm()
{
	if (!_removed)
	{
		_removed = true;
		for (JASPControl* control : _dependsOrderedCtrls)
			// controls will be automatically deleted by the deletion of AnalysisForm
			// But they must be first disconnected: sometimes an event seems to be triggered before the item is completely destroyed
			control->cleanUp();

		_formCompleted = false;
	}
}

void AnalysisForm::runScriptRequestDone(const QString& result, const QString& controlName, bool hasError)
{
	if(_removed)
		return;

	if (controlName == rSyntaxControlName || controlName == rSyntaxViewName)
	{
		JASPControl* rSyntaxControl = getControl(rSyntaxControlName);

		auto closedMeanwhile = qScopeGuard([this, fromView = controlName == rSyntaxViewName]()
		{
			if (fromView)
				clearHiddenRSyntaxError();
		});

		if (hasError)
			addControlError(rSyntaxControl, result);
		else
		{
			Json::Reader parser;
			Json::Value jsonResult;
			parser.parse(fq(result), jsonResult);
			Json::Value options = jsonResult["options"];

			clearControlError(rSyntaxControl);
			clearFormErrors();
			if (_rSyntax->parseRSyntaxOptions(options))
			{
				// The wrapper gives back the version the syntax was written for: when that is an older one, the Upgrades.qml of the module knows how to get its options up to date.
				Modules::UpgradeMsgs	upgradeMsgs;
				std::string				upgradeError;

				if (!upgradeRSyntaxOptions(options, jsonResult["version"], _analysis->dynamicModule(), _analysis->name(), upgradeMsgs, upgradeError))
				{
					addControlError(rSyntaxControl, tq(upgradeError));
					return;
				}

				addUnknownOptionMsgs(options, upgradeMsgs);

				blockValueChangeSignal(true);
				bindTo(Json::nullValue);
				// Some controls generate extra controls (rowComponents): these extra controls must be first destroyed, because they may disturb the binding of other controls
				// For this, bind all controls to null and wait for the controls to be completely destroyed.
				QTimer::singleShot(0, this, [this, options, upgradeMsgs](){
					clearFormWarnings(); // Those of the syntax that ran before this one, bindTo sets those of the analysis itself again
					bindTo(options);
					addUpgradeWarnings(upgradeMsgs);
					blockValueChangeSignal(false, false);
					_analysis->boundValueChangedHandler();
					// The text area still shows what the user typed, and when the options end up the same as before (e.g. only the version was changed)
					// no control changes, so nothing else asks for the syntax again: show the syntax of the options as they are now.
					emit rSyntaxTextChanged();
				});
			}
		}

		return;
	}

	JASPControl* item = getControl(controlName);
	if (!item)
	{
		QStringList composedName = controlName.split(".");
		if (composedName.length() == 3)
		{
			JASPControl* parentControl = getControl(composedName[0]);
			if (parentControl)
				item = dynamic_cast<JASPControl*>(parentControl->getChildControl(composedName[1], composedName[2]));
		}
	}

	if (item)
		item->rScriptDoneHandler(result);
	else
		Log::log() << "Unknown item " << controlName.toStdString() << std::endl;
}

void AnalysisForm::filterByNameDone(int dataSetID, const QString & name, const QString & error)
{
	for(JASPControl * control : _controls)
		control->filterDoneHandler(dataSetID, name, error);
}

void AnalysisForm::addControl(JASPControl *control)
{
	// componentComplete registers every static-branch control here, but nothing used
	//to unregister - a control created after form setup and destroyed later (the late
	//ComponentsList/QML createObject case) left raw pointers in _controls and _dependsOrderedCtrls
	//and the next pass over them (setAnalysisUp/_setUpModels/bindTo/filterByNameDone/
	//clearFormErrors/...) dereferenced freed memory: SEGV. Prune at the same
	//chokepoint registration happens: the destroyed signal fires from ~QObject, so the dying
	//control is only ever used as a pointer VALUE below - it must never be dereferenced here.
	//(QObject's own rule covers the teardown race: when the form dies first its signal machinery
	//is gone before children are deleted, so this callback never runs on a half-dead form - and
	//the context object disconnects it anyway.)
	connect(control, &QObject::destroyed, this, [this, control](QObject *) { _unregisterDeadControl(control); });

	const QString & name = control->name();

	if (_analysis && control->isBound())
	{
		connect(control, &JASPControl::requestColumnCreation, _analysis, &AnalysisBase::requestColumnCreationHandler);

		connect(control, &JASPControl::usedVariablesChanged, _analysis, &AnalysisBase::onUsedVariablesChanged);
	}

	if (control->controlType() == JASPControl::ControlType::Expander)
	{
		ExpanderButtonBase* expander = dynamic_cast<ExpanderButtonBase*>(control);
		_expanders.push_back(expander);
	}

	if (!name.isEmpty() && !control->nameIsOptionValue())
	{
		if (_controls.count(name) > 0)
		{
			control->addControlError(tr("2 controls have the same name: %1").arg(name));
			_controls[name]->addControlError(tr("2 controls have the same name: %1").arg(name));
		}
		else
			_controls[name] = control;
	}
	else if (name.isEmpty())
	{
		control->setUp();
		control->setInitialized();
	}
}

void AnalysisForm::_unregisterDeadControl(JASPControl * deadControl)
{
	for (auto it = _controls.begin(); it != _controls.end();)
		if (it.value() == deadControl)
			it = _controls.erase(it);
		else
			++it;

	_dependsOrderedCtrls.removeAll(deadControl);

	//The ControlErrorMessage items keep a raw pointer to their control (that is how hasError()/
	//getError()/clearAllErrors() find it again); with the control gone the reference would dangle
	//and the next clearAllErrors() would dereference it - clear it exactly like clearControlError
	//does for a living control, making the dead one's error drop out of hasError() as well.
	for (QQuickItem * messageItem : _controlErrorMessageCache)
		if (messageItem->property("control").value<JASPControl*>() == deadControl)
			messageItem->setProperty("control", QVariant());
}

void AnalysisForm::addColumnControl(JASPControl* control, bool isComputed)
{
	if (isComputed)
	{
		connect(control, &JASPControl::requestComputedColumnCreation,		_analysis, &AnalysisBase::requestComputedColumnCreationHandler);
		connect(control, &JASPControl::requestComputedColumnDestruction,	_analysis, &AnalysisBase::requestComputedColumnDestructionHandler);
	}
	else
		connect(control, &JASPControl::requestColumnCreation, _analysis, &AnalysisBase::requestColumnCreationHandler);
}

void AnalysisForm::_setUpControls()
{
	_setUpModels();
	_setUp();
}

void AnalysisForm::_setUpModels()
{
	for (JASPControl* control : _controls.values())
	{
		JASPListControl*	listControl = qobject_cast<JASPListControl*>(control);
		if (listControl)	listControl->setUpModel();
	}
}

void AnalysisForm::sortControls(QList<JASPControl*>& controls)
{
	// First the direct dependencies of every control, before any closure is computed: the closure of a control reads the
	// depends() of the controls it depends on, so if these were recorded in the same loop, a dependency that comes later in
	// the list would still miss its own explicit dependencies (e.g. those of its `depends:`). Its set could then end up as
	// big as (or bigger than) the set of the control depending on it, and sort after it: a form that is already set up
	// (R syntax, every parse of jaspSyntax) then binds that control before its dependency, as all its dependencies are
	// initialized and nothing defers it (jaspSurvival: the modifier rows bound before the model terms they get their
	// variables from, so these were not encoded).
	for (JASPControl* control : controls)
	{
		control->addExplicitDependency();

		//The dataset/filter selection a control's variables resolve through is a dependency too,
		//and it is not declared anywhere: it falls out of the LOCAL namespace resolution (
		//JASPControl::selectionDependency over JASPListControl::resolvedSelectionHost,
		//the successor of the deleted walk's derivation). Recording it here - before the
		//transitive closure below snapshots the set - is what makes a host's FilterSelect bind
		//before every control it serves: binding the dropdown writes the saved filter id into the
		//host and so restamps the provider that createFilterIds() provenances values through (the
		//term filterIds the generated sidecar reads). Without the edge, an unchanged value loaded
		//from a file would get restamped with whatever filter happened to be current (and the
		//deferred init in JASPControl::setInitialized would not wait for the selection either).
		if (JASPControl* selectionControl = control->selectionDependency())
			control->addDependency(selectionControl);		//guards self and already-known edges
	}

	for (JASPControl* control : controls)
	{
		JASPControls depends(control->depends().begin(), control->depends().end());

		// By adding at the end of the vector new dependencies, this makes sure that these dependencies of these new dependencies are
		// added and so on recursively, so that the 'depends' set of each control gets all (direct or indirect) controls it depends on.
		// (that's why we cannot use a for-each loop here or an iterator, because it loops on a vector that is growing during the loop).
		// Afterwards, if a control depends (directly or indirectly) of another control, the number of elements in its 'depends' set is then
		// automatically strictly bigger than the 'depends' set of all controls it depends on.
		// We have then simply to use the size of their 'depends' set, to sort the controls.
		// (this needs the direct dependencies of all controls, recorded in the loop above. Controls that do not depend on each
		// other can be tied: stable_sort keeps them in a deterministic order.)
		for (size_t index = 0; index < depends.size(); index++)
		{
			JASPControl					* depend		= depends[index];
			if (!depend)	//_depends should never hold nulls (see JASPControl::_addExplicitDependency), but never dereference one here either
				continue;
			const std::set<JASPControl*>	& dependdepends = depend->depends();

			for (JASPControl* dependdepend : dependdepends)
				if (dependdepend == control)
					addFormError(tq("Circular dependency between control %1 and %2").arg(control->name()).arg(depend->name()));
				else if (control->addDependency(dependdepend))
					depends.push_back(dependdepend);
		}
	}

	std::stable_sort(controls.begin(), controls.end(),
		[](JASPControl* a, JASPControl* b) {
			return a->depends().size() < b->depends().size();
		});
}

void AnalysisForm::setHasVolatileNotes(bool hasVolatileNotes)
{
	if (_hasVolatileNotes == hasVolatileNotes)
		return;

	_hasVolatileNotes = hasVolatileNotes;
	emit hasVolatileNotesChanged();
}

void AnalysisForm::clearAllErrors()
{
	for (QQuickItem* item : _controlErrorMessageCache)
	{
		JASPControl* control = item->property("control").value<JASPControl*>();
		if (control)
		{
			item->setProperty("control", QVariant());
			control->setHasError(false);
			control->setHasWarning(false);
		}
	}

	_formErrors.clear();
	_formWarnings.clear();
	emit errorsChanged();
	emit warningsChanged();
}

bool AnalysisForm::upgradeRSyntaxOptions(Json::Value & options, const Json::Value & version, Modules::DynamicModule * module, const std::string & function, Modules::UpgradeMsgs & msgs, std::string & errorMsg)
{
	// R gives a single string, but a vector of one is just as fine
	const Json::Value &	versionJson	= version.isArray() && version.size() == 1 ? version[0] : version;
	const std::string	versionStr	= versionJson.isString() || versionJson.isNumeric() ? versionJson.asString() : "";

	if (!module || versionStr.empty())
		return true; // Nothing that says the options are from an older version

	try
	{
		std::string upgradedFunction = function;

		if (module->upgradeOptions(upgradedFunction, Version(versionStr), options, msgs))
		{
			Log::log() << "The options of R syntax for '" << function << "' were upgraded from version " << versionStr << (upgradedFunction != function ? " and are now meant for '" + upgradedFunction + "'" : "") << std::endl;

			// parseRSyntaxOptions ran before the upgrade, so it did not know the list options that the upgrade renamed or added
			if (!_rSyntax->normalizeListOptions(options))
			{
				errorMsg = fq(getError(true));
				return false;
			}
		}
	}
	catch (const Version::encodingError &)
	{
		errorMsg = fq(tr("The version '%1' is not understood").arg(tq(versionStr)));
		return false;
	}
	catch (const Modules::upgradeError & e)
	{
		errorMsg = fq(tr("The options of version %1 could not be upgraded: %2").arg(tq(versionStr)).arg(tq(e.what())));
		return false;
	}

	// ChangeIncompatible: there is no way to get these options to work with the current version
	if (msgs.count(Modules::analysisLog) && !msgs[Modules::analysisLog].empty())
	{
		errorMsg = fq(tq(msgs[Modules::analysisLog]).join("\n"));
		return false;
	}

	return true;
}

void AnalysisForm::addUnknownOptionMsgs(const Json::Value & options, Modules::UpgradeMsgs & msgs) const
{
	// These would be dropped without a word when the options are bound: a typo, or an option of an older version that no Upgrade knows
	for (const QString & optionName : _rSyntax->optionsWithoutControl(options))
		msgs[""].push_back(fq(tr("The option '%1' is not known and is ignored").arg(optionName)));
}

void AnalysisForm::addUpgradeWarnings(const Modules::UpgradeMsgs & msgs)
{
	for (const auto & [optionName, optionMsgs] : msgs)
	{
		if (optionMsgs.empty() || optionName == Modules::analysisLog || optionName == Modules::logId)
			continue;

		if (optionName.empty())
		{
			for (const std::string & msg : optionMsgs)
				if (!msg.empty())
					addFormWarning(tq(msg));
		}
		else if (JASPControl * control = getControl(tq(optionName)))
			control->addControlWarning(msgsListToString(tq(optionMsgs)));
	}
}

bool AnalysisForm::parseOptions(std::string rawOptions, Json::Value& parsedOptions, std::string& errorMsg, const std::string & version, Modules::DynamicModule * module, const std::string & function, Modules::UpgradeMsgs * upgradeMsgs)
{
	Json::Reader jsonReader;

	jsonReader.parse(rawOptions, parsedOptions, false);

	clearAllErrors(); // Remove old error in case

	try
	{
		if (_rSyntax->parseRSyntaxOptions(parsedOptions))
		{
			// Options written for an older version of the module are first brought up to date, see runScriptRequestDone
			Modules::UpgradeMsgs msgs;

			if (!upgradeRSyntaxOptions(parsedOptions, version, module, function, msgs, errorMsg))
			{
				addFormError(tq(errorMsg));
				return false;
			}

			if (!version.empty()) // A wrapper always gives its version; without one the options are those of a caller that knows what it sends
				addUnknownOptionMsgs(parsedOptions, msgs);

			bindTo(parsedOptions);
			addUpgradeWarnings(msgs);

			if (upgradeMsgs)
				*upgradeMsgs = msgs;

			// report the options as GENERATED from the now-bound components
			//(Engine shape: values + send-time .meta minus provenance + the transient
			//`.filterIds` sidecar), not from a stored mirror. The syntax bridge feeds
			//this tree through prepareMultiDataSetRun and back to R, so it must carry the
			//sidecar the engine-side walk consumes (the mirror's meta stamps are dead input
			//from the flip on). For a form whose controls are all bound this is what the
			//mirror used to hold, modulo the provenance keys (equivalence harness pins it).
			parsedOptions = _analysis->createOptionsJson(BoundControl::Engine);
		}
	}
	catch (const Json::Exception & e)
	{
		//Malformed option values (e.g. numbers far out of range, or non-objects where
		//objects are expected) used to escape as raw Json::LogicErrors, which the RPC
		//dispatcher turned into -32603 "Internal error". They are just invalid input.
		errorMsg = std::string("Option values could not be parsed: ") + e.what();
		addFormError(tq(errorMsg));
		return false;
	}
	catch (const std::exception & e)
	{
		errorMsg = std::string("Option values could not be applied: ") + e.what();
		addFormError(tq(errorMsg));
		return false;
	}

	if (hasError())
	{
		errorMsg = fq(getError(true));
		return false;
	}

	return true;
}

QString AnalysisForm::parseOptionsToJson(const QString & rawOptions, const QString & version)
{
	Json::Value				parsedOptions,
							result(Json::objectValue);
	std::string				errorMsg;
	Modules::UpgradeMsgs	msgs;

	result["ok"]		= parseOptions(fq(rawOptions), parsedOptions, errorMsg, fq(version), nullptr, "", &msgs);
	result["error"]		= errorMsg;
	result["options"]	= parsedOptions;
	result["msgs"]		= Json::arrayValue;

	for (const std::string & msg : msgs[""])
		result["msgs"].append(msg);

	return tq(result.toStyledString());
}

void AnalysisForm::_setUp()
{
	QList<JASPControl*> controls = _controls.values();

	for (JASPControl* control : controls)
	{
		control->setUp();
		control->setVisibleByDebug(); // Now the analysis, and so whether debug controls are shown, is known
	}

	sortControls(controls);

	// setAnalysisUp sets the controls up again when the options are set again (setOptions): without clearing,
	// every control would be in this list once more, and bindTo would bind each control several times. That hid
	// any value a control loses during the bind, since its last bind restored it, unlike a JASP file or the syntax bridge.
	_dependsOrderedCtrls.clear();

	for (JASPControl* control : controls)
	{
		_dependsOrderedCtrls.push_back(control);
		connect(control, &JASPControl::helpMDChanged, this, &AnalysisForm::helpMDChanged);
	}

	_rSyntax->setUp();

	emit helpMDChanged(); //Because we just got info on our lovely children in _orderedControls
}

void AnalysisForm::reset()
{
	_analysis->reloadForm();
}

void AnalysisForm::exportResults()
{
	_analysis->exportResults();
}

QString AnalysisForm::msgsListToString(const QStringList & list) const
{
	if(list.length() == 0)
		return "";

	if (list.size() == 1)
		return list[0];

	QString text;
	for (const QString & msg : list)
		if(msg.size())
			text.append("<li>").append(msg).append("</li>");

	return !text.size() ? "" : "<ul style=\"margins:0px\">" + text + "</ul>";
}

void AnalysisForm::lockOptions()
{
	if(!_analysis)
		return;

	for (JASPControl* control : _dependsOrderedCtrls)
	{
		if(_analysis->optionLocked(control->name()))
			control->setEnabled(false);
	}
}

QString AnalysisForm::_getControlLabel(QString controlName)
{
	return _controls[controlName]->humanFriendlyLabel();
}

void AnalysisForm::_addLoadingError(QStringList wrongJson)
{
	if (wrongJson.size() > 0)
	{
		QString errorMsg;
		if (wrongJson.size() == 1)
		{
			errorMsg = tr("Component %1 was loaded with the wrong type of value and has been reset to its default value.").arg(_getControlLabel(wrongJson[0]));
			errorMsg += "<br>";
		}
		else if (wrongJson.size() < 4)
		{
			QString names = "<ul>";
			for(const QString & controlName : wrongJson)
				names += "<li>" + _getControlLabel(controlName) + "</li>";
			names += "</ul>";

			errorMsg = tr("These components were loaded with the wrong type of value and have been reset to their default values:%1").arg(names);
		}
		else
		{
			errorMsg = tr("Many components were loaded with the wrong type of value and have been reset to their default values.");
			errorMsg += "<br>";
		}

		errorMsg += tr("The file probably comes from an older version of JASP.");
		errorMsg += "<br>" + tr("That means that the results currently displayed do not correspond to the options selected.");
		errorMsg += "<br>" + tr("Refreshing the analysis may change the results.");
		addFormError(errorMsg);
	}
}

void AnalysisForm::bindTo(const Json::Value & defaultOptions)
{
	std::set<std::string> controlsJsonWrong;

	// While the options are written, a control bound to a value must keep it although a QML binding of its
	// default changes it, when a control that binding reads is bound after it (JASPControl::_resetBindingValue).
	_bindingOptions = true;
	// A control that depends on one that is not bound yet waits for it (JASPControl::setInitialized). The order of
	// sortControls ensures this for the controls of the form, but not for the controls of the rows of a list: these
	// are bound with their list, and can depend on controls of the form that come after it (a VariablesForm in a
	// TabView whose available list takes the variables of the main form). On a form that is already set up (R syntax,
	// every parse of jaspSyntax), all these controls are initialized, but with the values of the previous bind.
	_controlsToBind = std::set<const JASPControl*>(_dependsOrderedCtrls.begin(), _dependsOrderedCtrls.end());
	auto endOfBinding = qScopeGuard([this]() { _bindingOptions = false; _controlsToBind.clear(); });

	for (JASPControl* control : _dependsOrderedCtrls)
	{
		_controlsToBind.erase(control);

		BoundControl* boundControl = control->boundControl();
		Json::Value optionValue = Json::nullValue;
		std::string name = control->name().toStdString();

		if (boundControl)
		{
			//A stored/generated value can still be structurally wrong in ways isJsonValid
			//does not check (out-of-range numbers, non-object rows in arrays, ...). Do not
			//let one bad option abort the whole bind: bindTo also runs from setAnalysisUp/
			//file load/R-syntax rebinding, i.e. outside the RPC dispatcher where an escaping
			//exception would terminate the process instead of surfacing as an error.
			try
			{
				if (defaultOptions.isObject() && defaultOptions.isMember(name))
					optionValue = defaultOptions[name];

				// a late selection host stashed the resolved filter id for this
				//option at registration (successor of the direct mirror write); if the control
				//now binds and the tree carries nothing for it, the stash is its value. The
				//stash is request-scoped (cleared by setPendingDataSetSelectionRawValues), so a
				//following parse - where this host is registered and the bridge translates its
				//option properly - is never affected by it.
				if (optionValue == Json::nullValue && !name.empty())
					optionValue = takeResolvedSelectionOptionValue(tq(name));

				if (optionValue != Json::nullValue && !boundControl->isJsonValid(optionValue))
				{
					optionValue = Json::nullValue;
					control->setHasWarning(true);
					controlsJsonWrong.insert(name);
				}
			}
			catch (const Json::Exception &)
			{
				optionValue = Json::nullValue;
				control->setHasWarning(true);
				controlsJsonWrong.insert(name);
			}
		}

		try
		{
			control->setInitialized(optionValue);
		}
		catch (const Json::Exception &)
		{
			//Reset this one control to its defaults (setInitialized(null) uses createJson)
			//so the form stays coherent, and flag it like any other wrong-valued option.
			control->setInitialized(Json::nullValue);
			control->setHasWarning(true);
			controlsJsonWrong.insert(name);
		}
	}

	_addLoadingError(tql(controlsJsonWrong));

	//Ok we can only set the warnings on the components now, because otherwise _addLoadingError() will add a big fat red warning on top of the analysisform without reason...
	for (JASPControl* control : _dependsOrderedCtrls)
		control->addControlWarning(msgsListToString(tq(_analysis->upgradeMsgsForOption(fq(control->name())))));


	//Also check for a warning to show above the analysis:
	for(const QString & upgradeMsg : tq(_analysis->upgradeMsgsForOption("")))
		if(upgradeMsg != "")
			addFormWarning(upgradeMsg);

	//The messages are about the upgrade of the loaded options, which is done now: shown once is enough.
	//Otherwise a later bind (applying R syntax) shows them again, also after the user closed them.
	_analysis->clearUpgradeMsgs();
}

void AnalysisForm::addFormError(const QString & error)
{
	_formErrors.append(error);
	emit errorsChanged();
}

// The Engine `.meta` of the controls in the rows of a list control (e.g. a variables list in the rows of a
// ComponentsList): the walk of createOptionsJson only sees the controls of the form, so without this the values
// of such a row control are never encoded (and R gets column names it cannot find in its data).
// Like the deleted mirror did for every row control, the meta is placed under the names of its parent lists only
// (not under a row key): the encoder applies the meta of a list to each of its rows.
static void placeRowControlsEngineMeta(Json::Value & metaRoot, JASPControl * control, const QVector<std::string> & names)
{
	JASPListControl	*	listControl	= qobject_cast<JASPListControl*>(control);
	ListModel		*	model		= listControl ? listControl->model() : nullptr;

	if (!model)
		return;

	for (RowControls * rowControls : model->getAllRowControls())
	{
		if (!rowControls)
			continue;

		for (JASPControl * rowControl : rowControls->getJASPControlsMap())
		{
			if (!rowControl || !rowControl->isBound() || !rowControl->boundControl() || rowControl->name().isEmpty())
				continue;

			const std::string	rowName	= rowControl->name().toStdString();
			const Json::Value	rowMeta	= rowControl->boundControl()->createEngineMeta();

			if ((rowMeta.isObject() || rowMeta.isArray()) && rowMeta.size() > 0)
			{
				Json::Value * node = &metaRoot;
				for (const std::string & name : names)
					node = &((*node)[name]);

				Json::Value & slot = (*node)[rowName];

				if (slot.isObject() && rowMeta.isObject())
					for (const std::string & member : rowMeta.getMemberNames())
						slot[member] = rowMeta[member];	// keep the meta already placed for the controls of its own rows
				else
					slot = rowMeta;
			}

			QVector<std::string> rowNames = names;
			rowNames.push_back(rowName);
			placeRowControlsEngineMeta(metaRoot, rowControl, rowNames);
		}
	}
}

// see the header for the contract. This IS the options tree now (the
//the mirror-era equality proof is history (the mirror is deleted; the golden harness
//tst_generatedOptionsJson*.qml keeps the shape pinned). Two rules define it:
//  * placement: AnalysisBase::resolveOptionParent / placeOptionMeta / placeOptionFilterIds are
//    the ONE path implementation (the mirror's former code, now the generators' alone; the
//    filterIds variant adds the "$"-container collision demotion for provenanced row
//    children), and the walk order is bindTo's _dependsOrderedCtrls, so a nested row value lands
//    exactly where its parent row is;
//  * content: each control generates through the same builder its write path uses
//    (BoundControlBase::createEngineValue and the per-family overrides), and the Engine `.meta`
//    is createEngineMeta() (never dataSetId/filterId), so family meta additions (encodeThis,
//    loadFilteredData, isRCode, filterForValues) cannot drift out of the generated tree.
Json::Value AnalysisForm::createOptionsJson(BoundControl::JsonFormat format)
{
	Json::Value options		(Json::objectValue),
				metaRoot	(Json::objectValue),
				filterIdsRoot(Json::objectValue);

	for (JASPControl* control : _dependsOrderedCtrls)
	{
		if (!control || !control->isBound())
			continue;

		BoundControl* boundControl = control->boundControl();
		const std::string name		= control->name().toStdString();

		if (!boundControl || name.empty())
			continue;

		QVector<std::string> parentNames;
		bool				 found	= false;
		Json::Value &		 parent	= AnalysisBase::resolveOptionParent(options, control->getParentKeys(), parentNames, found, true);

		parent[name] = boundControl->createJson(format);

		if (format == BoundControl::Engine)
		{
			Json::Value optionMeta = boundControl->createEngineMeta();
			if ((optionMeta.isObject() || optionMeta.isArray()) && optionMeta.size() > 0)
				AnalysisBase::placeOptionMeta(metaRoot, parentNames, name, optionMeta);

			QVector<std::string> names = parentNames;
			names.push_back(name);
			placeRowControlsEngineMeta(metaRoot, control, names);

			Json::Value optionFilterIds = boundControl->createFilterIds();
			if (!optionFilterIds.isNull())
				AnalysisBase::placeOptionFilterIds(filterIdsRoot, parentNames, name, optionFilterIds);
		}
	}

	if (format == BoundControl::Engine)
	{
		if (metaRoot.size() > 0)
			options[".meta"]		= metaRoot;
		if (filterIdsRoot.size() > 0)
			options[".filterIds"]	= filterIdsRoot;
	}

	return options;
}

QString AnalysisForm::createOptionsJsonAsJson(int format)
{
	Json::Value options = createOptionsJson(format == 1 ? BoundControl::Storage : BoundControl::Engine);

	Json::StreamWriterBuilder builder;
	builder["indentation"] = "";
	return QString::fromStdString(Json::writeString(builder, options));
}

void AnalysisForm::addFormWarning(const QString & warning)
{
	_formWarnings.append(warning);
	emit warningsChanged();
}


//This should be moved to JASPControl maybe?
//Maybe even to full QML? Why don't we just use a loader...
void AnalysisForm::addControlError(JASPControl* control, QString message, bool temporary, bool warning, bool closeable)
{
	if (!control)
	{
		// Quite bad: write it at least to the log
		Log::log() << "Control error, but control not found: " << message << std::endl;
		return;
	}

	if (!message.isEmpty())
	{
		QQuickItem*	controlErrorMessageItem = nullptr;

		for (QQuickItem* item : _controlErrorMessageCache)
		{
			JASPControl* errorControl = item->property("control").value<JASPControl*>();
			if (errorControl == control || !errorControl)
			{
				controlErrorMessageItem = item;
				break;
			}
		}

		if (!controlErrorMessageItem)
		{
			// Cannot instantiate _controlErrorMessageComponent in the constructor (it crashes), and it might be too late in the formCompletedHandler since error can be generated earlier
			// So create it when it is needed for the first time.
			if (!_controlErrorMessageComponent)
				_controlErrorMessageComponent = new QQmlComponent(qmlEngine(this), "qrc:/jasp-stats.org/imports/JASP/Controls/components/JASP/Controls/ControlErrorMessage.qml");

			controlErrorMessageItem = qobject_cast<QQuickItem*>(_controlErrorMessageComponent->create(QQmlEngine::contextForObject(this)));
			if (!controlErrorMessageItem)
			{
				Log::log() << "Could not create Control Error Item!!" << std::endl;
				for (const QQmlError& error : _controlErrorMessageComponent->errors())
					Log::log() << "Error: " << error.description() << std::endl;
				return;
			}
			controlErrorMessageItem->setProperty("form", QVariant::fromValue(this));
			//The item has JavaScript ownership by default and nothing in QML retains it:
			//without CppOwnership the engine GC may collect it (this codebase already
			//carries one QV4 GC workaround) and every later cache iteration would
			//dereference freed memory.
			QQmlEngine::setObjectOwnership(controlErrorMessageItem, QQmlEngine::CppOwnership);
			_controlErrorMessageCache.append(controlErrorMessageItem);
		}

		QQuickItem* container = this;
		if (control->parentListView())
		{
			container = control->parentListView()->property("listGridView").value<QQuickItem*>();
			if (!container)
				container = control->parentListView();
		}

		controlErrorMessageItem->setProperty("control", QVariant::fromValue(control));
		controlErrorMessageItem->setProperty("warning", warning);
		controlErrorMessageItem->setProperty("closeable", closeable);
		controlErrorMessageItem->setProperty("messageError", message);
		controlErrorMessageItem->setParentItem(container);
		QMetaObject::invokeMethod(controlErrorMessageItem, "showMessage", Qt::QueuedConnection, Q_ARG(QVariant, temporary));
	}

	if (warning)	control->setHasWarning(true);
	else			control->setHasError(true);
}

QStringList AnalysisForm::dataSetSelectionOptionNames() const
{
	QStringList names;

	//Registry instead of a findChildren scan: hosts register when
	//their dataSetSelectionOption is set (or when the form becomes known to them after that),
	//so dynamically instantiated hosts are in here too. Dead hosts drop out at read time.
	for(auto it = _dataSetSelectionHosts.begin(); it != _dataSetSelectionHosts.end();)
	{
		if(!it->host)
		{
			it = _dataSetSelectionHosts.erase(it);
			continue;
		}

		if(!it->option.isEmpty() && !names.contains(it->option))
			names << it->option;

		++it;
	}

	return names;
}

void AnalysisForm::registerDataSetSelectionOption(const QString &option, JASPControl *host)
{
	if(option.isEmpty() || !host)
		return;

	for(const DataSetSelectionRegistration &registration : _dataSetSelectionHosts)
		if(registration.host == host && registration.option == option)
			return;   //already registered

	_dataSetSelectionHosts.append({QPointer<JASPControl>(host), option});

	// unregistering is eager - the registry is the introspection surface the VariableInfoProvider
	//aggregates over, so a dying host drops out on destruction, not only at the next read
	//(read-time pruning of null QPointers stays as the belt).
	connect(host, &QObject::destroyed, this, &AnalysisForm::handleSelectionHostDestroyed, Qt::UniqueConnection);

	// the provider aggregate (AnalysisBase over the registry) just grew a host.
	emit selectionHostsChanged();

	//Late host (ComponentsList async instantiation while a bridge parse left raw options
	//pending): resolve and apply its own option right now, before its DropDown binds.
	_applyPendingDataSetSelectionValue(option);
}

void AnalysisForm::handleSelectionHostDestroyed(QObject * host)
{
	bool removed = false;

	for(auto it = _dataSetSelectionHosts.begin(); it != _dataSetSelectionHosts.end();)
	{
		//inside destroyed() the host pointer is still the identity to match, while the QPointer
		//may or may not have been nulled yet - accept either signal, never dereference it here.
		if(it->host.isNull() || it->host.data() == host)
		{
			it = _dataSetSelectionHosts.erase(it);
			removed = true;
		}
		else
			++it;
	}

	if(removed)							// the provider aggregate just shrank
		emit selectionHostsChanged();
}

QList<JASPControl *> AnalysisForm::selectionHostControls() const
{
	QList<JASPControl *> hosts;

	//Live hosts in registration order; dead entries prune exactly like the names accessor does.
	for(auto it = _dataSetSelectionHosts.begin(); it != _dataSetSelectionHosts.end();)
	{
		if(!it->host)
		{
			it = _dataSetSelectionHosts.erase(it);
			continue;
		}

		if(!hosts.contains(it->host))
			hosts << it->host;

		++it;
	}

	return hosts;
}

// the controls' typed filterIds collected on demand - every bound control answers
//through the same createFilterIds() that places its `.filterIds` sidecar
//node, and the sidecar's leaf grammar (int | positional array) is exactly what
//ColumnEncoder::collectFilterIdsFromSidecar sweeps. Nothing is stored or cached: this is a
//generation, not a read, and it sees bindTo-copied foreign term provenance
//that no host selection would imply.
void AnalysisForm::collectFilterIds(std::set<int> & filterIds) const
{
	for (JASPControl* control : _dependsOrderedCtrls)
	{
		if (!control || !control->isBound())
			continue;

		if (const BoundControl* boundControl = control->boundControl())
			ColumnEncoder::collectFilterIdsFromSidecar(boundControl->createFilterIds(), filterIds);
	}
}

int AnalysisForm::selectionHostCount() const
{
	return int(selectionHostControls().size());
}

QVariantList AnalysisForm::selectionHosts() const
{
	QVariantList result;

	for(JASPControl * host : selectionHostControls())
		result << QVariant::fromValue(host);

	return result;
}

void AnalysisForm::unregisterDataSetSelectionOption(const QString &option, JASPControl *host)
{
	if(option.isEmpty() || !host)
		return;

	bool removed = false;

	for(auto it = _dataSetSelectionHosts.begin(); it != _dataSetSelectionHosts.end();)
	{
		if(it->host == host && it->option == option)
		{
			it = _dataSetSelectionHosts.erase(it);
			removed = true;
		}
		else
			++it;
	}

	if(removed)							// provider aggregate shrank (option rename path)
		emit selectionHostsChanged();
}

void AnalysisForm::setPendingDataSetSelectionRawValues(const Json::Value &rawOptions)
{
	_pendingSelectionRawOptions = rawOptions.isObject() ? rawOptions : Json::Value(Json::objectValue);
	_resolvedSelectionOptionValues = Json::Value(Json::objectValue);	// same request boundary for the resolved stash
}

Json::Value AnalysisForm::takeResolvedSelectionOptionValue(const QString & option)
{
	const std::string key = option.toStdString();

	Json::Value value = _resolvedSelectionOptionValues.get(key, Json::Value::null);
	_resolvedSelectionOptionValues.removeMember(key);
	return value;
}

Json::Value AnalysisForm::resolvedSelectionOptionValue(const QString & option) const
{
	return _resolvedSelectionOptionValues.get(option.toStdString(), Json::Value::null);
}

void AnalysisForm::_applyPendingDataSetSelectionValue(const QString &option)
{
	if(!_pendingSelectionRawOptions.isMember(option.toStdString()) || !_analysis)
		return;

	Workspace * workspace = Workspace::singleton();
	if(!workspace)
		return;

	int		   filterId = -1;
	QString    error;

	if(!workspace->resolveDataSetSelectionValue(option, _pendingSelectionRawOptions[option.toStdString()], filterId, error))
	{
		//Same contract as the bridge, but the parse itself already answered: all that is left
		//to do is leave the value untouched (the combo will hold it pending) and log.
		Log::log() << "AnalysisForm: late selection host for option '" << fq(option) << "' could not resolve its pending value: "
		           << fq(error) << std::endl;
		return;
	}

	//The resolved filter id waits in the form's stash (the successor of the direct
	//mirror write - the mirror is gone, and pending handoffs live on the form). The option's own
	//DropDown consumes it at its first bind (RowControls::_setValues falls back to the stash), so
	//a late control binds to the id, not the surface text; the dropdown then drives the host and
	//owns the value like every normal write. Selection options carry no .meta,
	//which the dropdown's own writes already honour.
	_resolvedSelectionOptionValues[option.toStdString()] = Json::Value(std::to_string(filterId));

	_pendingSelectionRawOptions.removeMember(option.toStdString());
}

QString AnalysisForm::resolveDataSetSelectionText(const QString &surfaceText) const
{
	Workspace * workspace = Workspace::singleton();

	int		   filterId = -1;
	QString    error;

	const Json::Value query(surfaceText.trimmed().toStdString());

	if(!workspace || !workspace->resolveDataSetSelectionValue("query", query, filterId, error))
		return QString();

	return QString::number(filterId);
}

bool AnalysisForm::hasError()
{
	// _controls have only controls created when the form is created, not the ones created dynamically afterwards
	// So here we use a workaround: check whether one errorMessage item in _controlErrorMessageCache has a control (do not use visible since it becomes visible too late).
	// Controls handling inside a form must indeed be done in anther way!

	for (QQuickItem* item : _controlErrorMessageCache)
		if (item->property("control").value<JASPControl*>() != nullptr && !item->property("warning").toBool())
			return true;

	return false;
}

QString AnalysisForm::getError(bool withControlName)
{
	QString message;

	for (QQuickItem* item : _controlErrorMessageCache)
	{
		JASPControl* control = item->property("control").value<JASPControl*>();
		if (control != nullptr)
		{
			if (!message.isEmpty()) message +=  ", ";
			if (withControlName && !control->name().isEmpty() && control->name() != rSyntaxControlName)
				message += control->name() + ": ";
			message += item->property("messageError").toString();
		}
	}

	return message;
}

void AnalysisForm::clearControlError(JASPControl* control)
{
	if (!control) return;

	for (QQuickItem * errorItem : _controlErrorMessageCache)
		if (control == errorItem->property("control").value<JASPControl*>())
			errorItem->setProperty("control", QVariant());

	control->setHasError(false);
	control->setHasWarning(false);
}

///The syntax that the message is about is gone with the R view, which starts again with the syntax of the form
void AnalysisForm::clearHiddenRSyntaxError()
{
	JASPControl* rSyntaxControl = getControl(rSyntaxControlName);

	if (PreferencesModelBase::preferences()->showRSyntax() || !rSyntaxControl || !rSyntaxControl->hasError())
		return;

	clearControlError(rSyntaxControl);

	if (_analysis)
		_analysis->refresh(); //It does not run while there is an error, so it can have missed other options, data or another filter
}

void AnalysisForm::clearFormErrors()
{
	_formErrors.clear();
	emit errorsChanged();

	for(auto & control : _controls)
	{
		control->setHasError(false);
		control->setHasWarning(false);
	}
}


void AnalysisForm::clearFormWarnings()
{
	_formWarnings.clear();
	emit warningsChanged();

	for(auto & control : _controls)
		control->setHasWarning(false);
}

void AnalysisForm::setAnalysis(AnalysisBase * analysis)
{
	if(_analysis == analysis) return;

	if(_analysis && analysis)
		throw std::runtime_error("An analysis of an analysisform was replaced by another analysis, this is decidedly NOT supported!");

	_analysis = analysis;

	Log::log() << "AnalysisForm " << this << " sets Analysis " << _analysis << " on itself" << std::endl;

	connectSelectionNamespaceSignals(_analysis);

	setAnalysisUp();
}

void AnalysisForm::connectSelectionNamespaceSignals(AnalysisBase * analysis)
{
	if(!analysis)
		return;

	// the analysis' VariableInfoProvider aggregates over THIS registry, so it
	//has to hear about registry changes (host joins/leaves) and host filter switches (after the
	//HostFilterSelection restamp walk has settled the namespace, see notifySelectionHostFilterChanged).
	//Unique: both pairing points (here and the dummy in setAnalysisUp) may run on the same pair.
	connect(this, &AnalysisForm::selectionHostsChanged,			analysis, &AnalysisBase::handleSelectionNamespaceMaybeChanged, Qt::UniqueConnection);
	connect(this, &AnalysisForm::selectionHostFilterChanged,	analysis, &AnalysisBase::handleSelectionNamespaceMaybeChanged, Qt::UniqueConnection);
}

void AnalysisForm::boundValueChangedHandler(JASPControl *)
{
	if (_valueChangedSignalsBlocked == 0 && _analysis)
		_analysis->boundValueChangedHandler();
	else
		_valueChangedEmittedButBlocked = true;
}

void AnalysisForm::setTitle(QString title)
{
	if (_analysis)
		_analysis->setTitle(fq(title.simplified()));
}

void AnalysisForm::setOptionNameConversion(const QVariantList & conv)
{
	if (_rSyntax->setControlNameToRSyntaxMap(conv))
		emit optionNameConversionChanged();
}

void AnalysisForm::formCompletedHandler()
{
	Log::log() << "AnalysisForm::formCompletedHandler for " << this << " called." << std::endl;

	_formCompleted = true;
	setAnalysisUp();
}

void AnalysisForm::setAnalysisUp()
{
	if(!_formCompleted)
		return;

	if (!_analysis)
	{
		if (qmlEngine(this)->rootContext()->contextProperty("NO_DESKTOP_MODE").toBool())
		{
			_analysis = new AnalysisBase(this); // Make dummy analysis: needed for Unit TestCases or R Syntax mode
			connectSelectionNamespaceSignals(_analysis);	// this path bypasses setAnalysis
		}
		else
			return;
	}

	Log::log() << "AnalysisForm::setAnalysisUp() for " << this << std::endl;

	{
		VariableInfoProvider* fallback = Workspace::singleton() ? Workspace::singleton()->shownFilter() : nullptr;
		if (_analysis->filter())
			varInfo()->setProvider(_analysis->filter());
		else if (fallback)
			varInfo()->setProvider(fallback);
	}

	blockValueChangeSignal(true);

	// When reading from a JASP file or reloading the QML file, the options have been PARKED as
	// pending JSON: take them once here - the parking is now empty and no
	// later path can read it - and bind each control to its initial value. The controls own the
	// state from here; the run/save/dataSpec paths generate from them, never from this tree.
	Json::Value initialOptions	= _analysis->takePendingOptions();

	_setUpControls();

	// The controls own their values: bindTo(initialOptions) resets each one to its
	// initial value (createJson() when the option is absent), so there is no stored tree left over
	// to clear - nothing is parked here once the form attached.
	bindTo(initialOptions);

	lockOptions();

	blockValueChangeSignal(false, false);

	_initialized = true;
	emit initializedChanged();

	// Don't bind boundValuesChanged before it is initialized: each setup of all controls will generate a boundValuesChanged
	connect(_analysis,					&AnalysisBase::boundValuesChanged,		this,			&AnalysisForm::rSyntaxTextChanged,				Qt::QueuedConnection	);
	connect(_analysis,					&AnalysisBase::filterChanged,			this,			&AnalysisForm::filterChanged	);

	emit analysisChanged();

	// AnalysisBase::referencedDataSets() defers (answers {}) until an
	//initialized form exists - the pending JSON is applied here and never read for behaviour
	//before that. Tell the consumers (results header, RPC dataSetIds, file-modified bookkeeping)
	//to re-read now that the component state - and with it the real references - exists.
	if (_analysis->multiDataSetAware())
		emit _analysis->dataSpecChanged();
}

void AnalysisForm::knownIssuesUpdated()
{
	if(!_formCompleted || !_analysis)
		return;

	if(KnownIssues::issues()->hasIssues(_analysis->module(), _analysis->moduleVersion(), _analysis->name()))
	{
		const std::vector<KnownIssues::issue> & issues = KnownIssues::issues()->getIssues(_analysis->module(),  _analysis->moduleVersion(), _analysis->name());

		for(const KnownIssues::issue & issue : issues)
		{
			for(const std::string & option : issue.options)
				if(_controls.count(tq(option)) > 0)
					_controls[tq(option)]->setHasWarning(true);

			_formWarnings.append(tq(issue.info));
		}

		emit warningsChanged();
	}
}

void AnalysisForm::setControlIsDependency(QString controlName, bool isDependency)
{
	if(_controls.count(controlName) > 0)
		_controls[controlName]->setProperty("isDependency", isDependency);
}

void AnalysisForm::setControlMustContain(QString controlName, QStringList containThis)
{
	if(_controls.count(controlName) > 0)
		_controls[controlName]->setProperty("dependencyMustContain", containThis);
}

void AnalysisForm::setMustBe(std::set<std::string> mustBe)
{
	if(mustBe == _mustBe)
		return;

	for(const std::string & mustveBeen : _mustBe)
		if(mustBe.count(mustveBeen) == 0)
			setControlIsDependency(mustveBeen, false);

	_mustBe = mustBe;

	for(const std::string & mustBecome : _mustBe)
		setControlIsDependency(mustBecome, true); //Its ok if it does it twice, others will only be notified on change
}

void AnalysisForm::setMustContain(std::map<std::string,std::set<std::string>> mustContain)
{
	if(mustContain == _mustContain)
		return;

	//For now ignore specific thing that must be contained
	for(const auto & nameContainsPair : _mustContain)
		if(mustContain.count(nameContainsPair.first) == 0)
			setControlMustContain(nameContainsPair.first, {});

	_mustContain = mustContain;

	for(const auto & nameContainsPair : _mustContain)
		setControlMustContain(nameContainsPair.first, nameContainsPair.second); //Its ok if it does it twice, others will only be notified on change

}

void AnalysisForm::setRunOnChange(bool change)
{
	if (change != _runOnChange)
	{
		_runOnChange = change;

		blockValueChangeSignal(change, false);

		emit runOnChangeChanged();
	}
}

void AnalysisForm::blockValueChangeSignal(bool block, bool notifyOnceUnblocked)
{
	if (block)
		_valueChangedSignalsBlocked++;
	else
	{
		_valueChangedSignalsBlocked--;

		if (_valueChangedSignalsBlocked < 0)
			_valueChangedSignalsBlocked = 0;

		if (_valueChangedSignalsBlocked == 0)
		{
			if(notifyOnceUnblocked && _analysis && _valueChangedEmittedButBlocked)
				_analysis->boundValueChangedHandler();

			_valueChangedEmittedButBlocked = false;

			if(_analysis && (notifyOnceUnblocked || _analysis->wasUpgraded())) //Maybe something was upgraded and we want to run the dropped rscripts (for instance for https://github.com/jasp-stats/INTERNAL-jasp/issues/1399)
			{
				while(_waitingRScripts.size() > 0)
				{
					const auto & front = _waitingRScripts.front();
					_analysis->sendRScript(std::get<0>(front), std::get<1>(front), std::get<2>(front));
					_waitingRScripts.pop();
				}

				for(const auto & filterName : _waitingFilters)
					_analysis->sendFilter(filterName);

				_waitingFilters.clear();
			}
			else //Otherwise just clean it up
			{
				_waitingRScripts = std::queue<std::tuple<QString, QString, bool>>();
				_waitingFilters.clear();
			}
		}
	}
}

QString AnalysisForm::rSyntaxText() const
{
	return generateRSyntax();
}

bool AnalysisForm::needsRefresh() const
{
	return _analysis ? _analysis->needsRefresh() : false;
}

bool AnalysisForm::isFormulaName(const QString& name) const
{
	return _rSyntax->getFormula(name) != nullptr;
}

bool AnalysisForm::isColumnFreeOrMine(const QString &name) const
{
	return _analysis ? _analysis->isColumnFreeOrMine(name) : false;
}

QString AnalysisForm::generateRSyntax(bool useHtml) const
{
	return _rSyntax->generateSyntax(!useHtml && showAllROptions(), useHtml);
}

QVariantList AnalysisForm::optionNameConversion() const
{
	return _rSyntax->controlNameToRSyntaxMap();
}

std::vector<std::vector<string> > AnalysisForm::getValuesFromRSource(const QString &sourceID, const QStringList &searchPath)
{
	if (!_analysis) return {};

	const Json::Value& jsonSource = _analysis->getRSource(fq(sourceID));
	return  _getValuesFromJson(jsonSource, searchPath);
}

std::vector<std::vector<string> > AnalysisForm::_getValuesFromJson(const Json::Value& jsonValues, const QStringList& searchPath)
{
	auto getValueFromJson = [](const Json::Value& jsonValue) -> std::vector<std::string>
	{
		if (jsonValue.isString())			return {jsonValue.asString()};
		else if (jsonValue.isIntegral())	return {std::to_string(jsonValue.asInt64())};
		else if (jsonValue.isNumeric())		return {std::to_string(jsonValue.asDouble())};
		else if (jsonValue.isArray())
		{
			std::vector<std::string> values;
			for (const Json::Value& oneValue: jsonValue)
			{
				if (oneValue.isString())	values.push_back(oneValue.asString());
				if (oneValue.isIntegral())	values.push_back(std::to_string(oneValue.asInt64()));
				if (oneValue.isNumeric())	values.push_back(std::to_string(oneValue.asDouble()));
			}
			return values;
		}
		else return {};
	};

	std::vector<std::vector<string> > result;

	if (jsonValues.isNull())
		return result;

	if (!jsonValues.isArray() && !jsonValues.isObject())
		return {getValueFromJson(jsonValues)};

	QString path;
	QStringList nextPaths;
	if (searchPath.length() > 0)
	{
		path = searchPath[0];
		nextPaths = searchPath;
		nextPaths.removeAt(0);
	}

	if (jsonValues.isObject())
	{
		if (path.isEmpty())
		{
			std::vector<std::string> keys = jsonValues.getMemberNames();
			for (const std::string& key : keys)
				result.push_back({key});
		}
		else
		{
			std::string key = fq(path);
			if (jsonValues.isMember(key))
				result = _getValuesFromJson(jsonValues[key], nextPaths);
			else if (key == "values")
			{
				for (const Json::Value& jsonValue : jsonValues)
				{
					std::vector<std::vector<string> > values = _getValuesFromJson(jsonValue, nextPaths);
					if (values.size() > 0)
						result.push_back(values[0]);
				}
			}
			else
				Log::log() << "Key " << key << " not found in R source " << jsonValues.toStyledString() << std::endl;
		}
	}
	else // jsonValues is an array
	{
		bool pathIsIndex = false;
		uint index = path.isEmpty() ? 0 : path.toUInt(&pathIsIndex);

		if (pathIsIndex)
		{
			if (jsonValues.size() > index)
				result = _getValuesFromJson(jsonValues[index], nextPaths);
			else
				Log::log() << "Cannot retrieve values from R Source: index (" << index << ") bigger than size of the source (" << jsonValues.size() << ")" << std::endl;
		}
		else
		{
			for (const Json::Value& jsonValue : jsonValues)
			{
				if (path.isEmpty())
					result.push_back(getValueFromJson(jsonValue));
				else if (jsonValue.isObject())
				{
					std::string key = fq(path);
					if (jsonValue.isMember(key))
					{
						std::vector<std::vector<string> > values =_getValuesFromJson(jsonValue[key], nextPaths);
						if (values.size() > 0)
							result.push_back(values[0]);
					}
					else
						Log::log() << "Key " << key << " not found in R source " << jsonValue.toStyledString() << std::endl;
				}
				else
					Log::log() << "Caanot find path " << path << " in R source " << jsonValue.toStyledString() << std::endl;
			}
		}
	}

	return result;
}

std::set<string> AnalysisForm::usedVariables()
{
	std::set<string> result;

	for (JASPControl* control : _controls)
	{
		JASPListControl* listControl = qobject_cast<JASPListControl*>(control);
		if (listControl)
		{
			std::vector<std::string> usedVariables = listControl->usedVariables();
			result.insert(usedVariables.begin(), usedVariables.end());
		}
	}

	return result;
}

///Generates documentation based on the "info" entered on each component
QString AnalysisForm::helpMD() const
{
	if(!_analysis || !initialized()) return "";

	QStringList markdown =
	{
		"# ", titleDefault(), "\n",
		_info, "\n"
	};

	QList<JASPControl*> orderedControls = JASPControl::getChildJASPControls(this);

	if (orderedControls.length() > 0 && orderedControls[0]->controlType() != JASPControl::ControlType::Expander)
		// If the first control is an Section, then it adds already a line
		markdown << "\n---\n";

	for(JASPControl * control : orderedControls)
	{
		if (control->hasInfoSomewhere())
			markdown << control->generateMDHelp() << "\n";
	}

	markdown << metaHelpMD();

	if(!_infoBottom.isEmpty())
		markdown << "\n\n---\n" << _infoBottom  << "\n";

	QString md = markdown.join("");

	_analysis->preprocessMarkdownHelp(md);

	return md;
}

///Collects "info" from results and lists them underneath the output in the help-md window
QString AnalysisForm::metaHelpMD() const
{
	std::function<QString(const Json::Value & meta, int deep)> metaMDer = [&metaMDer](const Json::Value & meta, int deep)
	{
		QStringList markdown;

		for(const Json::Value & entry : meta)
		{
			std::string entryType	= entry.get("type", "").asString();
			//Sadly enough the following "meta-types" aren't defined properly anywhere, this would be good to do at some point. The types are: table, image, collection, and optionally: htmlNode, column, json
			QString friendlyObject	= entryType == "table"		? tr("Table")
									: entryType == "image"		? tr("Plot")
									: entryType == "collection"	? tr("Collection")
									: tr("Result"); //Anything else we just call "Result"

			if(entry.get("info", "") != "")
			{
				for(int i=0; i<deep; i++) markdown << "#";
				markdown << " " << friendlyObject;
				if(entry.get("title", "") != "")	markdown << tq(" - *" + entry["title"].asString() + "*:\n");
				else								markdown << "\n";
				markdown << tq(entry["info"].asString() + "\n");
			}

			if(entry.get("meta", Json::nullValue).isArray())
				markdown << "\n" << metaMDer(entry["meta"], deep + 1);
		}

		return markdown.join("");
	};

	QString meta = metaMDer(_analysis->resultsMeta(), 2).trimmed();
	return meta.isEmpty() ? "" : "---\n# " + tr("Output") + "\n\n" + meta;
}

void AnalysisForm::setShowRButton(bool showRButton)
{
	if (_showRButton == showRButton)
		return;

	_showRButton = showRButton;

	emit showRButtonChanged();
}

bool AnalysisForm::showDebugControls() const
{
	// Only the analyses of the module loaded by developer mode show their debug controls, not the other modules.
	// Asked from the analysis and not from _developerMode, which is set only after the controls are set up.
	PreferencesModelBase	*	pref	= PreferencesModelBase::preferences();
	Modules::DynamicModule	*	module	= _analysis ? _analysis->dynamicModule() : nullptr;
	return pref && pref->developerMode() && module && module->isDevMod();
}

void AnalysisForm::setDeveloperMode(bool developerMode)
{
	if (_developerMode == developerMode)
		return;

	_developerMode = developerMode;

	emit developerModeChanged();
}

void AnalysisForm::sendRSyntax(QString text)
{
	PreferencesModelBase::preferences()->setShowRSyntax(true);
	_analysis->sendRScript(text, rSyntaxViewName, false);
}

bool AnalysisForm::showAllROptions() const
{
	return PreferencesModelBase::preferences()->showAllROptions();
}

void AnalysisForm::setShowAllROptions(bool showAllROptions)
{
	PreferencesModelBase::preferences()->setShowAllROptions(showAllROptions);
}

void AnalysisForm::_disableControls(QQuickItem * root, bool disable)
{
	QList<JASPControl*> controls = JASPControl::getChildJASPControls(root, false);

	for(JASPControl * control : controls)
	{
		// Do not disable the expanders (Section), because the user cannot open it, but disable the children of the expander
		if (control->controlType() == JASPControl::ControlType::Expander)
		{
			ExpanderButtonBase* expander = dynamic_cast<ExpanderButtonBase*>(control);
			_disableControls(expander->childControlsArea(), disable);
		}
		else if (control->name() != rSyntaxControlName)
			control->setEnabled(!disable);
	}
}

void AnalysisForm::setIsAnnotated(bool isAnnotated)
{
	_disableControls(this, isAnnotated);

	emit isAnnotatedChanged();
}

bool AnalysisForm::isAnnotated() const
{
	return _analysis ? _analysis->isAnnotated() : false;
}

bool AnalysisForm::relaxInputConstraints() const
{
	return _relaxInputConstraints;
}

void AnalysisForm::setRelaxInputConstraints(bool relax)
{
	if (_relaxInputConstraints != relax)
	{
		_relaxInputConstraints = relax;
		emit relaxInputConstraintsChanged(_relaxInputConstraints);
	}
}

Json::Value AnalysisForm::optionMeta(bool includeDescriptions) const
{
	Json::Value meta(Json::objectValue);

	for (JASPControl* ctrl : _dependsOrderedCtrls)
	{
		Json::Value entry = _controlOptionMeta(ctrl, includeDescriptions);
		if (entry.isNull()) continue;
		meta[ctrl->name().toStdString()] = entry;
	}

	return meta;
}

Json::Value AnalysisForm::_controlOptionMeta(JASPControl* ctrl, bool includeDescriptions) const
{
	if (!ctrl->isBound() || !ctrl->boundControl())
		return Json::nullValue;

	Json::Value entry(Json::objectValue);
	QString title = ctrl->humanFriendlyLabel();
	if (!title.isEmpty())
		entry["title"] = title.toStdString();

	if (includeDescriptions)
	{
		QString desc = ctrl->info();
		if (!desc.isEmpty())
			entry["description"] = desc.toStdString();
	}

	switch (ctrl->controlType())
	{
	case JASPControl::ControlType::CheckBox:
	case JASPControl::ControlType::Switch:
		entry["kind"] = "checkbox";
		if (includeDescriptions)
			entry["instruction"] = "Set to true or false.";
		entry["shape"] = ctrl->boundControl()->createJson();
		break;

	case JASPControl::ControlType::RadioButtonGroup:
	{
		entry["kind"] = "combo";
		if (includeDescriptions)
			entry["instruction"] = "Set to the exact string from one of the choices' 'value' fields (match case precisely).";
		entry["shape"] = ctrl->boundControl()->createJson();
		auto* group = qobject_cast<RadioButtonsGroupBase*>(ctrl);
		if (group)
		{
			Json::Value choices(Json::arrayValue);
			for (auto* button : group->buttons())
			{
				if (button->name().isEmpty()) continue;
				Json::Value choice(Json::objectValue);
				choice["value"] = button->name().toStdString();
				if (!button->title().isEmpty())
					choice["label"] = button->title().toStdString();
				if (includeDescriptions && !button->info().isEmpty())
					choice["info"] = button->info().toStdString();
				choices.append(choice);
			}
			entry["choices"] = choices;
		}
		break;
	}

	case JASPControl::ControlType::ComboBox:
	{
		entry["kind"] = "combo";
		if (includeDescriptions)
			entry["instruction"] = "Set to the exact string from one of the choices' 'value' fields (match case precisely).";
		entry["shape"] = ctrl->boundControl()->createJson();
		auto* combo = qobject_cast<ComboBoxBase*>(ctrl);
		if (combo && combo->model())
		{
			Json::Value choices(Json::arrayValue);
			for (const Term& term : combo->model()->terms())
			{
				if (term.value().isEmpty()) continue; // skip addEmptyValue placeholder
				Json::Value choice(Json::objectValue);
				choice["value"] = term.value().toStdString();
				if (!term.label().isEmpty())
					choice["label"] = term.label().toStdString();
				choices.append(choice);
			}
			if (choices.size() > 0)
				entry["choices"] = choices;
		}
		break;
	}

	case JASPControl::ControlType::VariablesListView:
	{
		entry["kind"] = "variables";
		if (includeDescriptions)
			entry["instruction"] = "Set to an object with types and value. types must be an array of strings from allowedTypes (e.g. [\"scale\",\"scale\"]), not the variable\'s actual column type. value is a variable name, or an array of names if single is false. Pick variables from the variables map that plausibly match allowedTypes; the system will coerce them.";
		entry["shape"] = ctrl->boundControl()->createJson();
		auto* listCtrl = qobject_cast<JASPListControl*>(ctrl);
		if (listCtrl)
		{
			Json::Value allowedTypes(Json::arrayValue);
			for (const QString& col : listCtrl->allowedColumns())
				allowedTypes.append(col.toStdString());
			entry["allowedTypes"] = allowedTypes;
			entry["single"] = listCtrl->maxRows() == 1;

			DataSet* ds = _analysis && _analysis->filter() ? _analysis->filter()->data() : nullptr;
			if (ds)
			{
				Json::Value vars(Json::objectValue);
				for (int i = 0; i < ds->columnCount(); i++)
				{
					Column* col = ds->column(size_t(i));
					if (col)
						vars[col->name()] = columnTypeToString(col->type());
				}
				entry["variables"] = vars;
			}
		}
		break;
	}

	case JASPControl::ControlType::Slider:
		entry["kind"] = "number";
		if (includeDescriptions)
			entry["instruction"] = "Set to a number.";
		entry["shape"] = ctrl->boundControl()->createJson();
		break;

	case JASPControl::ControlType::TextField:
	{
		entry["kind"] = "string";
		if (includeDescriptions)
			entry["instruction"] = "Set to a string.";
		entry["shape"] = ctrl->boundControl()->createJson();
		auto* textInput = qobject_cast<TextInputBase*>(ctrl);
		if (textInput)
		{
			switch (textInput->inputType())
			{
			case TextInputBase::IntegerInputType:
			{
				entry["kind"] = "integer";

				double min		= ctrl->property("min").toDouble();
				double max		= ctrl->property("max").toDouble();
				int inclusive	= ctrl->property("inclusive").toInt();

				// IntegerField sentinels: min = 0 or -2147483647, max = 2147483647
				static const double intSentinel = 2147483647.0;
				if (min > -intSentinel)
					entry["min"] = int(min);
				if (max < intSentinel)
					entry["max"] = int(max);

				if (inclusive == int(JASPControl::Inclusive::MinMax) || inclusive == int(JASPControl::Inclusive::MinOnly))
					entry["inclusiveMin"] = true;
				if (inclusive == int(JASPControl::Inclusive::MinMax) || inclusive == int(JASPControl::Inclusive::MaxOnly))
					entry["inclusiveMax"] = true;

				if (includeDescriptions)
				{
					QString instr = tr("Set to an integer");
					if (entry.isMember("min") || entry.isMember("max"))
					{
						instr += " ";
						instr += entry.get("inclusiveMin", false).asBool() ? "[" : "(";
						instr += entry.isMember("min") ? QString::number(int(min)) : QString::fromUtf8("-\u221E");
						instr += ", ";
						instr += entry.isMember("max") ? QString::number(int(max)) : QString::fromUtf8("+\u221E");
						instr += entry.get("inclusiveMax", false).asBool() ? "]" : ")";
					}
					instr += ".";
					entry["instruction"] = instr.toStdString();
				}
				break;
			}
			case TextInputBase::NumberInputType:
			{
				entry["kind"] = "number";

				double min		= ctrl->property("min").toDouble();
				double max		= ctrl->property("max").toDouble();
				int inclusive	= ctrl->property("inclusive").toInt();

				if (!std::isinf(min))
					entry["min"] = min;
				if (!std::isinf(max))
					entry["max"] = max;

				if (inclusive == int(JASPControl::Inclusive::MinMax) || inclusive == int(JASPControl::Inclusive::MinOnly))
					entry["inclusiveMin"] = true;
				if (inclusive == int(JASPControl::Inclusive::MinMax) || inclusive == int(JASPControl::Inclusive::MaxOnly))
					entry["inclusiveMax"] = true;

				if (includeDescriptions)
				{
					QString instr = tr("Set to a number");
					if (entry.isMember("min") || entry.isMember("max"))
					{
						instr += " ";
						instr += entry.get("inclusiveMin", false).asBool() ? "[" : "(";
						instr += entry.isMember("min") ? QString::number(min) : QString::fromUtf8("-\u221E");
						instr += ", ";
						instr += entry.isMember("max") ? QString::number(max) : QString::fromUtf8("+\u221E");
						instr += entry.get("inclusiveMax", false).asBool() ? "]" : ")";
					}
					instr += ".";
					entry["instruction"] = instr.toStdString();
				}
				break;
			}
			case TextInputBase::PercentIntputType:
			{
				entry["kind"] = "percent";

				// The bound value is divided by 100 (e.g. user enters 50 → 0.5 on the wire).
				// Reflect this in min/max so the LLM knows the wire format.
				double uiMin = ctrl->property("min").toDouble();
				double uiMax = ctrl->property("max").toDouble();

				entry["min"]			= uiMin / 100.0;
				entry["max"]			= uiMax / 100.0;
				entry["inclusiveMin"]	= true;
				entry["inclusiveMax"]	= true;

				if (includeDescriptions)
				{
					QString instr = tr("Set to a proportion between %1 and %2").arg(entry["min"].asDouble(), 0, 'f', 2).arg(entry["max"].asDouble(), 0, 'f', 2);
					instr += ".";
					entry["instruction"] = instr.toStdString();
				}
				break;
			}
			default:
				break;
			}
		}
		break;
	}

	case JASPControl::ControlType::TextArea:
		entry["kind"] = "string";
		if (includeDescriptions)
			entry["instruction"] = "Set to a string.";
		entry["shape"] = ctrl->boundControl()->createJson();
		break;

	case JASPControl::ControlType::ComponentsList:
	case JASPControl::ControlType::TabView: // TabView IS a ComponentsListBase: same rows, displayed as tabs
	{
		entry["kind"] = "array";
		auto* compList = qobject_cast<ComponentsListBase*>(ctrl);
		if (includeDescriptions)
		{
			const std::string rowIdKey = compList ? fq(compList->optionKeyValue()) : "value";
			entry["instruction"] = "Set to an array of objects. Each object requires a '" + rowIdKey + "' field (a unique row identifier). Additional properties per object are described in rowControls. If '" + rowIdKey + "' is missing or empty, the row is silently dropped.";
		}
		entry["shape"] = ctrl->boundControl()->createJson();
		if (compList)
			entry["rowKey"] = fq(compList->optionKeyValue());

		if (compList && compList->model())
		{
			const auto& allRowControls = compList->model()->getAllRowControls();
			if (!allRowControls.isEmpty())
			{
				Json::Value rowControls(Json::objectValue);
				Json::Value exampleRow(Json::objectValue);
				const RowControls* firstRow = allRowControls.cbegin().value();
				const auto& nestedMap = firstRow->getJASPControlsMap();
				for (auto it = nestedMap.begin(); it != nestedMap.end(); ++it)
				{
					JASPControl* rowCtrl = it.value();
					Json::Value rowEntry = _controlOptionMeta(rowCtrl, includeDescriptions);
					if (!rowEntry.isNull())
					{
						rowControls[rowCtrl->name().toStdString()] = rowEntry;

						// Pick a concrete example value for the shape
						if (rowEntry.isMember("choices") && rowEntry["choices"].size() > 0)
							exampleRow[rowCtrl->name().toStdString()] = rowEntry["choices"][0]["value"];
						else if (rowEntry.isMember("default"))
							exampleRow[rowCtrl->name().toStdString()] = rowEntry["default"];
					}
				}
				if (rowControls.size() > 0)
				{
					entry["rowControls"] = rowControls;

					// Rewrite shape with real example values instead of '#' placeholders
					if (exampleRow.size() > 0)
					{
						// Include the row-identifier key (defaults to "value")
						std::string rowKey = compList->optionKeyValue().toStdString();
						if (!rowKey.empty() && !exampleRow.isMember(rowKey))
						{
							// Use the first nested control's value as an example row id
							const auto& firstEntry = exampleRow.begin();
							exampleRow[rowKey] = firstEntry != exampleRow.end() ? *firstEntry : Json::Value("example");
						}
						Json::Value shaped(Json::arrayValue);
						shaped.append(exampleRow);
						entry["shape"] = shaped;
					}
				}
			}
		}
		break;
	}

	case JASPControl::ControlType::TableView:
	{
		entry["kind"] = "table";
		if (includeDescriptions)
			entry["instruction"] = "Set to an array of column objects: every object needs 'name' (column name string), 'levels' (array of row-name strings, identical for every column) and 'values' (array with exactly one entry per level: string, integer or double; null/bool/object entries become empty cells).";
		entry["shape"] = ctrl->boundControl()->createJson();
		break;
	}

	case JASPControl::ControlType::FactorsForm:
	{
		entry["kind"] = "factors";
		auto* factorsForm = qobject_cast<FactorsFormBase*>(ctrl);
		const std::string factorKey = factorsForm ? fq(factorsForm->optionKeyValue()) : "value";
		if (includeDescriptions)
			entry["instruction"] = "Set to an array of factor objects: every object needs 'name' (unique factor name string), 'title' (display title string) and '" + factorKey + "' (array of terms; a term is a variable name string, or an array of strings for an interaction).";
		entry["shape"] = ctrl->boundControl()->createJson();
		entry["rowKey"] = factorKey;
		break;
	}

	case JASPControl::ControlType::FactorLevelList:
	{
		entry["kind"] = "levels";
		if (includeDescriptions)
			entry["instruction"] = "Set to an array of factor objects: every object needs 'name' (factor name string) and 'levels' (array of level-name strings).";
		entry["shape"] = ctrl->boundControl()->createJson();
		auto* levelList = qobject_cast<FactorLevelListBase*>(ctrl);
		if (levelList)
		{
			if (!levelList->factorName().isEmpty())
				entry["factorName"] = levelList->factorName().toStdString();
			if (!levelList->levelName().isEmpty())
				entry["levelName"] = levelList->levelName().toStdString();
		}
		break;
	}

	case JASPControl::ControlType::InputListView:
	{
		entry["kind"] = "array";
		if (includeDescriptions)
			entry["instruction"] = "Set to an array of values: plain strings, or objects that carry the row key when rows have their own controls (see the shape example).";
		entry["shape"] = ctrl->boundControl()->createJson();
		break;
	}

	case JASPControl::ControlType::ColorPicker:
	{
		entry["kind"] = "string";
		if (includeDescriptions)
			entry["instruction"] = "Set to a color string.";
		entry["shape"] = ctrl->boundControl()->createJson();
		break;
	}

	default:
		return Json::nullValue; // Skip structural controls (Expander, GroupBox, etc.)
	}

	Json::Value defaultVal = ctrl->boundControl()->defaultBoundValue();
	if (defaultVal != Json::nullValue)
		entry["default"] = defaultVal;

	// If this is a combo and the default is empty or missing (typical of addEmptyValue placeholder),
	// point the LLM at the first real choice instead of an empty string.
	if (entry.isMember("kind") && entry["kind"] == "combo" && entry.isMember("choices") && entry["choices"].size() > 0)
	{
		if (!entry.isMember("default")
			|| !entry["default"].isString()
			|| entry["default"].asString().empty())
		{
			entry["default"] = entry["choices"][0]["value"];
		}
	}

	return entry;
}

void AnalysisForm::toggleRSyntax()
{
	PreferencesModelBase* pref = PreferencesModelBase::preferences();
	pref->setShowRSyntax(!pref->showRSyntax());
}

void AnalysisForm::setActiveJASPControl(JASPControl* control, bool hasActiveFocus)
{
	bool emitSignal = false;
	if (hasActiveFocus)
	{
		 if (_activeJASPControl != control) emitSignal = true;
		 _activeJASPControl = control;
	}
	else if (control == _activeJASPControl)
	{
		 if (_activeJASPControl) emitSignal = true;
		 _activeJASPControl = nullptr;
	}

	if (emitSignal)
		emit activeJASPControlChanged();
}
