//
// Copyright (C) 2013-2026 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 2 of the License, or
// (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with this program.  If not, see <http://www.gnu.org/licenses/>.
//

#include "log.h"
#include "utils.h"
#include "analysis.h"
#include "tempfiles.h"
#include "appinfo.h"
#include "filter.h"
#include "dirs.h"
#include "utils.h"
#include "qutils.h"
#include "appinfo.h"
#include "analysis.h"
#include "analyses.h"
#include "tempfiles.h"
#include "analysisform.h"
#include "columnencoder.h"
#include "workspace.h"
#include "utilities/settings.h"
#include "utilities/reporter.h"
#include "gui/preferencesmodel.h"
#include "results/resultsjsinterface.h"
#include "jsonutilities.h"
#include "utilities/messageforwarder.h"
#include "modules/description/description.h"
#include "gui/jaspConfiguration/jaspconfiguration.h"
#include <QAccessible>
#include <QScopeGuard>
#include <functional> // for std::function in deepOverwrite lambda

Analysis::Analysis(size_t id, Modules::AnalysisEntry * analysisEntry, const std::string & title, const Version & optionsVersion, const Json::Value & options) 
	: AnalysisBase(		Analyses::analyses())
	, _id(				id)
	, _name(				analysisEntry->function())
	, _qml(				analysisEntry->qml().empty() ? _name : analysisEntry->qml())
	, _titleDefault(		analysisEntry->title())
	, _title(				title == "" ? _titleDefault : title)
	, _moduleData(		analysisEntry)
	, _dynamicModule(		_moduleData ? _moduleData->dynamicModule() : nullptr)
{
	// If the optionsVersion parameter is given, this is the version this analysis was stored with (in a JASP file).
	// This version might be not the same as the current module version: in this case, the analysis will have to be refreshed.
	if(!optionsVersion.isEmpty() && _dynamicModule)
		_optionsFromDifferentVersion = _dynamicModule->version() != optionsVersion;

	if (options)
		setPendingOptions(options, true); //Same story as other constructor: park the file-load options, created-with-options

	_codedReferenceToAnalysisEntry	= analysisEntry->codedReference(); //We need to store this to be able to find the right analysisEntry after reloading the entries of a dynamic module (destroys analysisEntries). Or replacing the entry if a different version of the module gets loaded of course.
	_helpFile						= _dynamicModule ? _dynamicModule->helpFolderPath() + tq(analysisEntry->function()) : "";

	initAnalysis();
}

Analysis::Analysis(size_t id, Analysis * duplicateMe)
	: AnalysisBase(						Analyses::analyses(), duplicateMe				)
	, _status(							duplicateMe->_status							)
	, _results(							duplicateMe->_results							)
	, _resultsMeta(						_results.get(".meta", Json::arrayValue)			)
	, _imgResults(						duplicateMe->_imgResults						)
	, _userData(						duplicateMe->_userData							)
	, _plotEdits(						duplicateMe->_plotEdits							)
	// _pendingReEdits and _editQueue are not copied; the duplicate starts
	// with a clean edit pipeline.
	, _imgOptions(						duplicateMe->_imgOptions						)
	, _progress(						duplicateMe->_progress							)
	, _id(								id												)
	, _name(							duplicateMe->_name								)
	, _qml(								duplicateMe->_qml								)
	, _titleDefault(					duplicateMe->_titleDefault						)
	, _title(fq(tr("Copy of %1").arg(tq(duplicateMe->_title)))							)
	, _rfile(							duplicateMe->_rfile								)
	, _isDuplicate(						true										)
	, _isReport(						duplicateMe->_isReport							)
	, _moduleData(						duplicateMe->_moduleData						)
	, _dynamicModule(					duplicateMe->_dynamicModule						)
	, _codedReferenceToAnalysisEntry(	duplicateMe->_codedReferenceToAnalysisEntry		)
	, _helpFile(						duplicateMe->_helpFile							)
	, _rSources(						duplicateMe->_rSources							)
{
	_filter = duplicateMe->_filter;

	// Only preserve the read-only form lock when duplicating a frozen report —
	// never when duplicating a normal analysis temporarily locked via lockForm.
	if (_isReport)
		_isAnnotated = duplicateMe->_isAnnotated;

	initAnalysis();
}

Analysis::Analysis(size_t id, const std::string & title)
	: AnalysisBase(Analyses::analyses()),
	  _id(id),
	  _name("__report__"),
	  _qml(""),
	  _titleDefault(title),
	  _title(title),
	  _moduleData(nullptr),
	  _dynamicModule(nullptr),
	  _codedReferenceToAnalysisEntry(""),
	  _helpFile(tq(Dirs::resourcesDir() + "report/help")),
	  _isReport(true)
{
	initAnalysis();
}

void Analysis::initAnalysis()
{
	watchQmlForm();
	connect(&_QMLFileWatcher,	&QFileSystemWatcher::fileChanged,			this,	&Analysis::analysisQMLFileChanged,	Qt::UniqueConnection);
	connect(this,				&Analysis::createFormWhenYouHaveAMoment,	this,	&Analysis::createForm,				Qt::QueuedConnection);


	// the explicit created-with-options bool (set when the file-load/RPC/duplicate
	//path parked options into the pending-options parking) replaces the old mirror-shaped heuristic.
	bool isNewAnalysis = !createdWithOptions();

	if(!_isDuplicate && isNewAnalysis)
		_status = Empty;
	
	if(!_filter && DataSetPackage::filter())
		_filter = DataSetPackage::filter();
	
	if(_filter)
	{
		//Make sure we have some sort of filter if the one the analysis is using is deleted
		_filterDataSet = _filter->data();
		connect(_filter->data(), &DataSet::filterRemoved, this, &Analysis::filterRemoved, Qt::UniqueConnection);
	}
}


void Analysis::filterRemoved(Filter * f)
{
	if(_filter == f) 
	{
		_filter = _filterDataSet ? _filterDataSet->defaultFilter() : nullptr;
		refresh();
	}
}

DataSet * Analysis::dataSet() const
{
	//A multi-dataset aware analysis has no *single* dataset to hand out: components must go
	//through their (per-host) VariableInfo provider and the engine through the option
	//provenance. Returning _filterDataSet here would silently point at one of the many.
	if (multiDataSetAware())
	{
		_noSingleDataSet("dataSet()");
		return nullptr;
	}

	return _filterDataSet;
}

///One-shot complaint for the single-dataset API being used on a multi-dataset aware analysis.
void Analysis::_noSingleDataSet(const char * what) const
{
	Log::log() << "Analysis " << id() << ": " << what
	           << " was used on a multi-dataset aware analysis: it has no single dataset/filter,"
	           << " variable info must come through the (per-form) provider chain." << std::endl;
}

Analysis::~Analysis()
{
	setRefreshBlocked(true);
	if(form())
	{
		//~Analysis runs deferred (see Analyses::removeAnalysis), i.e. at an event-loop
		//quiet point after the QML delegate holding JS references to this form has been
		//destroyed, so a synchronous delete is safe here — and required, because the
		//deleteLater'd form would otherwise outlive this Analysis (its `analysis`
		//property would dangle for a loop pass).
		form()->setParent(nullptr);
		form()->setParentItem(nullptr);
		delete form();
	}

	if(DataSetPackage::pkg() && DataSetPackage::pkg()->hasDataSet())
	{
		for(DataSet * data : DataSetPackage::pkg()->workspace()->dataSets())
			for(Column * col : data->columns())
				if(col->analysisId() == id())
				{
					if(col->codeType() == computedColumnType::analysisNotComputed)
						col->setCodeType(computedColumnType::notComputed);
					else
						emit requestComputedColumnDestruction(col->name(), this);
				}
	}
}

bool Analysis::checkAnalysisEntry()
{
	/*
		This function is necessary because we have multiple datastructures representing the same data...

		The `RibbonModel` has its own copy and `Analysis` points there.
		We also have DynamicModule(s) which contains the original data as loaded from Description.qml and the Ribbon* objects are created based on that.

		This might mean that when a development module is installed the Analysis still has a pointer to the old RibbonButton/Model info and must be updated.
		Same for when Description.qml was changed and thus reloaded.

		To be able to find the right pointer we store a textual representation of which module+analysis is meant in Analysis::_codedAnalysisEntry.

		This function then corrects the pointers when necessary
	*/

	try
	{
		if(!_dynamicModule)
			return _isReport; // reports have no module — that's by design

		if(_codedReferenceToAnalysisEntry == "")
			Modules::ModuleException("???", "No coded reference stored...");

		_moduleData = _dynamicModule->retrieveCorrespondingAnalysisEntry(_codedReferenceToAnalysisEntry);

		bool updateTitleToDefault = _title == _titleDefault;

		_titleDefault = _moduleData->title();

		if(updateTitleToDefault)
			setTitle(_titleDefault);

		bool qmlFileChanged = _lastQmlFormPath != qmlFormPath(false, true);

		_lastQmlFormPath = qmlFormPath(false, true);

		if(qmlFileChanged)
		{
			Log::log() << "Analysis::checkAnalysisEntry() has a changed qml file path, calling watchQmlForm()" << std::endl;
			watchQmlForm();

			reloadForm();
		}

		return true;
	}
	catch (Modules::ModuleException & e)
	{
		Log::log() << "Analysis::checkAnalysisEntry() had a problem: " << e.what() << std::endl;

		_moduleData = nullptr;

		if(_QMLFileWatcher.files().size())
			_QMLFileWatcher.removePaths(_QMLFileWatcher.files());
		return false;
	}
}

QVariant Analysis::getConstant(const QString& key, const QVariant& defaultValue) const
{
	return JASPConfiguration::getInstance()->getConstant(key, defaultValue, tq(module()), tq(name()));
}

QVariant Analysis::getConstant(const QString& key, const QVariant& defaultValue, const QString& module, const QString& analysis) const
{
	return JASPConfiguration::getInstance()->getConstant(key, defaultValue, module, analysis);
}

bool Analysis::optionLocked(const QString& name) const
{
	return JASPConfiguration::getInstance()->optionLocked(tq(module()), tq(this->name()), name);
}

void Analysis::setTitle(const std::string& title)
{
	if (_title != title)
	{
		_title = title;
		if(_title == "")
			_title = _titleDefault;

		_results["title"] = _title;

		emit titleChanged();
	}
}

void Analysis::abort()
{
	setStatus(Aborting);
}

void Analysis::remove()
{
	abort();
	if (form())
		form()->cleanUpForm();
}


void Analysis::setResults(const Json::Value & results, Status status, const Json::Value & progress)
{
	_results		= results;
	_progress		= progress;
	_resultsMeta	= _results.get(".meta", Json::arrayValue);
	_hasReport		= !PreferencesModel::prefs()->reportingMode() ? false : Reporter::reporter()->analysisHasReportNeeded(this);

	// Two-phase plot-edit restoration after an engine re-run:
	// Phase 1: applyPlotEdits — injects saved editOptions and sizes into the
	//   fresh results tree, collecting names of plots whose stored dimensions
	//   differ from what the engine produced (these need a re-render).
	// Phase 2: applyPlotReEdits — dispatches re-edit requests to the engine for
	//   dimension-mismatched plots so they render at the correct stored size.
	// This avoids engine roundtrips when only editOptions changed (no dimension
	// change), since those are already fully applied to the results tree.
	std::set<std::string> reEditNames = applyPlotEdits();

	setStatus(status);

	if (!reEditNames.empty() && _restoringFromJaspFile)
		Log::log() << "setResults: restoring from .jasp file — skipping engine re-edits for " << reEditNames.size() << " plot(s); saved results already contain the edited plots" << std::endl;

	if (status == Analysis::Complete && !reEditNames.empty() && !_restoringFromJaspFile)
		applyPlotReEdits(reEditNames);

	emit resultsChangedSignal(this);

	processResultsForDependenciesToBeShown();

	if(_status == Analysis::Complete)
		checkForRSources();

	_wasUpgraded		= false;
	_storedWithoutState = false;

	setRSyntaxTextInResult(DataSetPackage::pkg()->workspaceShowRSyntax()); // At this point, we are sure that the analysis exists in the results
}

void Analysis::exportResults()
{
	emit Analyses::analyses()->analysesExportResults();
}

void Analysis::run()
{
	if (_isReport) return;
	Log::log() << "Analysis::run() for " << title() << "(" << id() << ")" << std::endl;
	setStatus(Empty);
}

void Analysis::refresh()
{
	// Reports never run, so do not delete their (possibly own) plot files either
	if (_isReport || (form() && form()->hasError()))
		return;

	TempFiles::deleteAll(int(_id));
	run();

	emit refreshTableViewModels();
}

void Analysis::saveImage(const Json::Value &options)
{
	setStatus(Analysis::SaveImg);
	_imgOptions = options;
}

void Analysis::imageSaved(const Json::Value & results)
{
	_imgResults = results;

	setStatus(Analysis::Complete);

	emit imageSavedSignal(this);
}

void Analysis::editImage(const Json::Value &options)
{
	// Serialise edits through a queue: only one image-edit RPC may be
	// in flight at a time. If the analysis is already in EditImg state,
	// queue the request and return — it will be dispatched when the
	// current edit completes (from imageEdited's queue drain).
	// If the last queued entry is a resize-only request for the same plot,
	// replace it instead of appending — avoids wasted engine roundtrips.
	if (!options.isMember("editOptions") && !_editQueue.empty())
	{
		Json::Value & last = _editQueue.back();
		if (!last.isMember("editOptions") && last.get("name", "").asString() == options.get("name", "").asString())
		{
			last = options;
			return;
		}
	}

	_editQueue.push_back(options);

	if (_status == EditImg)
	{
		Log::log() << "editImage: queued (edit in flight, queue size="
				   << _editQueue.size() << ")" << std::endl;
		return;
	}

	_dispatchEditImage(_editQueue.front());
}

void Analysis::_dispatchEditImage(const Json::Value &options)
{
	setStatus(Analysis::EditImg);
	_imgOptions = options;
}

void Analysis::imageEdited(const Json::Value & results)
{
	std::string name = _imgOptions.get("name", "").asString();
	_imgResults = results;
	Log::log() << "imageEdited: engine response w=" << _imgResults.get("width", -1).asInt() << " h=" << _imgResults.get("height", -1).asInt() << " hasData=" << results.isMember("data") << " hasInteractiveJson=" << results.isMember("interactiveJsonData") << std::endl;

	if (name != "")
	{
		Log::log() << "imageEdited: name='" << name << "'" << std::endl;

		// Determine what kind of edit this response belongs to:
		// - a user-initiated edit from the plot editor carries the full editor
		//   state in "editOptions",
		// - size-only restores from applyPlotReEdits are dispatched as "resize",
		// - batch re-edits are tracked in _pendingReEdits.
		// Only genuine user edits may touch the stored editOptions: a resize
		// must never persist the engine's editOptions, because those include
		// positional values (axis labels) that are only valid for the data
		// ordering of the current run (see INTERNAL-jasp issue 3366).
		bool wasResize = !_imgOptions.isMember("editOptions")
				&& _imgOptions.isMember("width") && _imgOptions.isMember("height");
		bool wasReEdit = _pendingReEdits.erase(name) > 0;

		if (!wasResize && !wasReEdit && _imgOptions.isMember("editOptions"))
		{
			if (_plotEdits.isMember(name) && _plotEdits[name].isMember("editOptions") && !_plotEdits[name].isMember("editOptionsDiff"))
			{
				// Legacy entry (full snapshot from an older .jasp file, not
				// migrated yet): keep the previous behavior of storing the
				// full merged options. The entry is converted to a patch by
				// applyPlotEdits on the first run after loading.
				//
				// Note: deepOverwrite is a recursive struct-merge, not a full
				// deep merge — arrays are replaced wholesale, not merged
				// element-by-element.
				Json::Value mergedEditOptions = results["editOptions"];

				// Guard against engine returning a non-object editOptions (e.g.
				// null, array, empty string). In that case start with an empty
				// object so the submitted options can be deep-merged in without
				// being lost.
				if (!mergedEditOptions.isObject())
					mergedEditOptions = Json::objectValue;

				std::function<void(Json::Value &, const Json::Value &)> deepOverwrite;
				deepOverwrite = [&deepOverwrite](Json::Value & target, const Json::Value & source)
				{
					if (!source.isObject() || !target.isObject()) return;
					for (const std::string & key : source.getMemberNames())
					{
						if (!target.isMember(key))
							target[key] = source[key];
						else if (target[key].isObject() && source[key].isObject())
							deepOverwrite(target[key], source[key]);
						else
							target[key] = source[key];
					}
				};
				deepOverwrite(mergedEditOptions, _imgOptions["editOptions"]);

				_plotEdits[name]["editOptions"] = mergedEditOptions;
			}
			else
				_storePlotEditDiff(name, _imgOptions["editOptions"]);
		}

		if (results.isMember("revision"))
			_updatePlotField(_results, name, "revision", results["revision"]);

		if (results.isMember("interactiveJsonData") && results["interactiveJsonData"].isString())
			_updatePlotField(_results, name, "interactiveJsonData", results["interactiveJsonData"]);

		if (results.isMember("data") && !results["data"].isNull())
			_updatePlotField(_results, name, "data", results["data"]);

		// Only store dimensions for user-initiated resize operations.
		// Edit operations send the current model width/height which are not
		// the user's explicit size intent and must not overwrite previously
		// stored resize dimensions.
		if (wasResize)
		{
			int w = _imgResults.get("width", -1).asInt(),
				h = _imgResults.get("height", -1).asInt();
			if (w > 0 && h > 0)
			{
				_updatePlotField(_results, name, "width",  w);
				_updatePlotField(_results, name, "height", h);
			}
		}

		if (!wasReEdit)
		{
			// Only persist dimensions from user-initiated resize operations
			// (same reasoning as above).
			if (wasResize)
			{
				int w = _imgOptions["width"].asInt(),
					h = _imgOptions["height"].asInt();
				if (w > 0 && h > 0)
				{
					_plotEdits[name]["width"]  = w;
					_plotEdits[name]["height"] = h;
				}
			}
			Log::log() << "imageEdited: stored _plotEdits for '" << name << "' (" << _plotEdits[name].getMemberNames().size() << " keys)" << std::endl;
		}
		else
		{
			Log::log() << "imageEdited: re-edit for '" << name << "' completed, not updating _plotEdits" << std::endl;

			// Interactive re-edits echo back the requested size but the
			// engine renders at its own default dimensions. If the actual
			// plot dimensions in _results differ from what _plotEdits
			// expects, queue a resize to get a properly-sized PNG.
			int actualW = -1, actualH = -1;
			if (_getPlotDimensions(_results, name, actualW, actualH))
			{
				int storedW = _plotEdits.isMember(name) ? _plotEdits[name].get("width", -1).asInt() : -1;
				int storedH = _plotEdits.isMember(name) ? _plotEdits[name].get("height", -1).asInt() : -1;

				if (storedW > 0 && storedH > 0 && (actualW != storedW || actualH != storedH))
				{
					Log::log() << "imageEdited: dimensions mismatch (actual=" << actualW << "x" << actualH << " stored=" << storedW << "x" << storedH << "), queuing resize" << std::endl;
					Json::Value resizeOpts;
					resizeOpts["name"]   = name;
					resizeOpts["type"]   = "resize";
					resizeOpts["width"]  = storedW;
					resizeOpts["height"] = storedH;
					editImage(resizeOpts);
				}
			}
		}
	}

	// Inject the plot name into _imgResults so JS can identify which image
	// to update via findImagePrimitive(name). The R engine returns name=null
	// because our imgOpts json has no "data" field (the engine relies on that
	// field for name resolution). Without this injection, insertNewImage in JS
	// cannot locate the correct image view in the volatile views tree.
	_imgResults["name"] = name;

	// Convert interactiveJsonData file paths to actual JSON objects for the front-end
	_imgResults = loadPlotlyJsonInResults(_imgResults);

	setStatus(Analysis::Complete);

	emit imageEditedSignal(this);
	emit imageChanged();

	// Drain the user-edit serialisation queue: pop the just-completed entry, dispatch next if any.
	if (!_editQueue.empty())
		_editQueue.pop_front();

	if (!_editQueue.empty())
	{
		Log::log() << "imageEdited: draining queue — dispatching next ("
				   << _editQueue.size() << " remaining)" << std::endl;
		_dispatchEditImage(_editQueue.front());
	}
}

// Stores the user's edit as a merge patch ("editOptionsDiff") relative to the
// engine's editOptions of the last run, never as a full snapshot. Engine-derived
// values such as axis labels are positional and change when the data changes, so
// they must keep coming from the fresh results: only what the user actually set
// (references, titles, limits, ...) ends up in the patch, and it is applied on
// every re-render (applyPlotReEdits).
void Analysis::_storePlotEditDiff(const std::string & uniqueName, const Json::Value & submittedEditOptions)
{
	// The diff base is the engine's editOptions as produced by the last run.
	// Normally applyPlotEdits stored it ("editOptionsBase"); if the entry does
	// not have one yet (the first edit creates the entry, and base capture in
	// applyPlotEdits ran before that), fall back to the engine's options in
	// _results, which are the same thing.
	//
	// The base is not necessarily a plain plot: a plot that a run reused from the
	// engine state keeps the edits applied to it, and so do its editOptions. The
	// patch is therefore never recomputed against the base, as that would drop
	// every earlier change the base already shows. Only what this edit changed
	// relative to its starting point (base + patch so far) is folded into it.
	Json::Value base;
	if (_plotEdits.isMember(uniqueName) && _plotEdits[uniqueName].isMember("editOptionsBase"))
		base = _plotEdits[uniqueName]["editOptionsBase"];
	else
		base = editOptionsOfPlot(uniqueName, false);

	if (!base.isObject())
		base = Json::objectValue;

	// "resetPlot" is editor-internal bookkeeping, not a plot option, and it must
	// not end up in the patch. A reset returns the plot to the engine's defaults,
	// so nothing user-set remains and the patch becomes empty.
	Json::Value submitted = submittedEditOptions;
	bool resetRequested = submitted.get("resetPlot", false).asBool();
	submitted.removeMember("resetPlot");

	Json::Value previousPatch = _plotEdits.isMember(uniqueName) ? _plotEdits[uniqueName].get("editOptionsDiff", Json::objectValue) : Json::Value(Json::objectValue);
	Json::Value patch = resetRequested ? Json::Value(Json::objectValue) : JsonUtilities::jsonExtendPatch(previousPatch, base, submitted);

	// If the entry somehow still holds a legacy full snapshot, it is superseded
	// by the patch computed here.
	Json::Value & entry = _plotEdits[uniqueName];
	entry["editOptionsBase"]	= base;
	entry["editOptionsDiff"]	= patch;
	entry.removeMember("editOptions");

	Log::log() << "imageEdited: stored editOptionsDiff for '" << uniqueName << "' (" << patch.getMemberNames().size() << " top-level keys, base has " << base.getMemberNames().size() << ")" << std::endl;
}

// Converts a legacy plotEdits entry (a full editOptions snapshot from an older
// .jasp file) into the diff format. Called from applyPlotEdits on the first real
// run after loading: only then do we have clean engine options to diff against,
// because the results stored in such a file are polluted with the same overrides.
// Salvages what the engine never produces itself (user additions such as
// references) and drops everything else, because there it cannot be told apart
// from stale engine output (axis labels etc. of the old data ordering).
void Analysis::_migrateLegacyPlotEdit(const std::string & uniqueName, const Json::Value & engineEditOptions)
{
	Json::Value additions = JsonUtilities::jsonKeysMissingFrom(_plotEdits[uniqueName]["editOptions"], engineEditOptions);

	Json::Value & entry = _plotEdits[uniqueName];
	entry["editOptionsBase"]	= engineEditOptions;
	entry["editOptionsDiff"]	= additions.isObject() ? additions : Json::objectValue;
	entry.removeMember("editOptions");

	Log::log() << "applyPlotEdits: migrated legacy plotEdits for '" << uniqueName << "' (" << entry["editOptionsDiff"].getMemberNames().size() << " salvaged top-level keys)" << std::endl;
}

// Applies saved plot edits after an engine re-run.
// Returns names of plots needing engine re-render.
//
// _results is kept pure — engine output is never modified.
// _plotEdits stores user edits as a merge patch ("editOptionsDiff") against the
// engine's editOptions of the last run ("editOptionsBase"):
//   - The base is refreshed from the fresh results on every real run, so that
//     patches computed later are relative to the run the user is looking at.
//     Skipped while restoring from a .jasp file (the stored base from the file
//     is authoritative, and the results in it may be polluted) and while
//     rewriting images (those results contain the engine's accumulated edits).
//   - Legacy entries (full snapshot, no patch) are migrated on the first real
//     run after loading.
//   - Plots with a non-empty patch are flagged for interactive re-edit.
//   - Plots with only dimension changes are flagged for re-edit if stored
//     dimensions differ from engine-computed ones.
//   - Width/height are stamped into _results (as before), editOptions are not.
std::set<std::string> Analysis::applyPlotEdits()
{
	std::set<std::string> reEditNames;

	if (_plotEdits.isNull())
	{
		Log::log() << "applyPlotEdits: _plotEdits is null, nothing to apply" << std::endl;
		return reEditNames;
	}

	Log::log() << "applyPlotEdits: _plotEdits has " << _plotEdits.getMemberNames().size() << " entries" << std::endl;

	for (const std::string & uniqueName : _plotEdits.getMemberNames())
	{
		// Look the plot up once: when the re-run did not produce it (e.g. the
		// split variable changed, so the per-level plot names are different
		// now), asking the engine to edit it would target a plot that does not
		// exist and crash in jaspBase:::editImage. Its stored edit is kept so it
		// is applied again if the plot comes back, but nothing is re-edited now.
		Json::Value engineEditOpts;
		bool plotInResults = _editOptionsOfPlot(_results, uniqueName, engineEditOpts);

		if (!plotInResults)
		{
			Log::log() << "applyPlotEdits: plot '" << uniqueName << "' not in results, skipping re-edit" << std::endl;
			continue;
		}

		if (!_restoringFromJaspFile && !_inImagesRewrite)
		{
			if (_plotEdits[uniqueName].isMember("editOptions") && !_plotEdits[uniqueName].isMember("editOptionsDiff"))
				_migrateLegacyPlotEdit(uniqueName, engineEditOpts);
			else
				_plotEdits[uniqueName]["editOptionsBase"] = engineEditOpts;
		}

		// Re-fetch: the migration above replaces the entry's options representation.
		const Json::Value & edit = _plotEdits[uniqueName];

		if (edit.isMember("editOptionsDiff") && edit["editOptionsDiff"].isObject() && edit["editOptionsDiff"].size() > 0)
		{
			// A re-run hands us a plain plot: jaspBase deliberately does not re-apply earlier
			// edits to a freshly drawn figure (see the disabled block in writeImage.R), so every
			// edited plot needs its patch rendered onto the new one again. Flagging only the plots
			// whose options differ from the engine's would miss precisely the edits the engine
			// knows nothing about: reference lines exist only in the editOptions the desktop
			// sends, never in the ones it receives, so nothing about them can ever differ.
			reEditNames.insert(uniqueName);
		}

		if (edit.isMember("width") && edit.isMember("height"))
		{
			int storedW = edit["width"].asInt(),
				storedH = edit["height"].asInt();

			if (storedW > 0 && storedH > 0)
			{
				int engineW = -1, engineH = -1;
				if (_getPlotDimensions(_results, uniqueName, engineW, engineH))
				{
					_updatePlotField(_results, uniqueName, "width",				storedW);
					_updatePlotField(_results, uniqueName, "height",			storedH);
					_updatePlotField(_results, uniqueName, "originalWidth",		engineW);
					_updatePlotField(_results, uniqueName, "originalHeight",	engineH);

					if (!edit.isMember("editOptionsDiff") && (storedW != engineW || storedH != engineH))
						reEditNames.insert(uniqueName);
				}
			}
		}
	}

	// The forced refresh (see loadResultsUserdataAndRSourcesFromJASPFile) has
	// served its purpose once a real run happened: every legacy entry whose plot
	// still exists has been migrated above, and any that remains belongs to a
	// plot that vanished from the results — it cannot be edited before it
	// reappears, and the applyPlotEdits of that later run migrates it first.
	if (_plotEditsNeedRefresh && !_restoringFromJaspFile && !_inImagesRewrite)
	{
		bool wasRefreshNeeded = needsRefresh();
		_plotEditsNeedRefresh = false;
		if (wasRefreshNeeded != needsRefresh())
			emit needsRefreshChanged();
	}

	return reEditNames;
}

void Analysis::applyPlotReEdits(const std::set<std::string> & plotNames)
{
	// Batch re-edits triggered after an engine re-run restore previously-saved
	// edits to freshly re-run engine output. They coexist with the user-edit
	// queue (_editQueue) — queued user edits are independent and will complete
	// naturally via the queue drain in imageEdited.
	_pendingReEdits.clear();

	for (const std::string & uniqueName : plotNames)
	{
		if (_plotEdits.isNull() || !_plotEdits.isMember(uniqueName))
			continue;

		const Json::Value & edit = _plotEdits[uniqueName];

		bool hasDiff = edit.isMember("editOptionsDiff") && edit["editOptionsDiff"].isObject() && edit["editOptionsDiff"].size() > 0;
		bool hasDims = edit.isMember("width") && edit.isMember("height");

		if (!hasDiff && !hasDims)
			continue;

		Json::Value imgOpts;
		imgOpts["name"] = uniqueName;

		if (hasDiff)
		{
			// Materialize the options to send from the engine's fresh output
			// plus the stored patch: engine-derived values (axis labels,
			// breaks) come from the fresh run, in the current data order,
			// while the user's changes come from the patch.
			Json::Value editOptions = editOptionsOfPlot(uniqueName, false);
			if (!editOptions.isObject())
				editOptions = Json::objectValue;
			JsonUtilities::jsonApplyPatch(editOptions, edit["editOptionsDiff"]);

			imgOpts["type"]			= "interactive";
			imgOpts["editOptions"]	= editOptions;
		}
		else
		{
			// Size-only restore: an interactive request without editOptions
			// errors in R ("argument is of length zero"), so send a plain
			// resize instead.
			imgOpts["type"] = "resize";
		}

		if (hasDims)
		{
			imgOpts["width"]	= edit["width"];
			imgOpts["height"]	= edit["height"];
		}

		_pendingReEdits.insert(uniqueName);

		Log::log() << "applyPlotReEdits: re-edit '" << uniqueName << "' type=" << imgOpts["type"].asString() << " w=" << imgOpts.get("width", -1).asInt() << " h=" << imgOpts.get("height", -1).asInt() << " hasEditOpts=" << imgOpts.isMember("editOptions") << std::endl;
		editImage(imgOpts);
	}
}

void Analysis::rewriteImages()
{
	setStatus(Analysis::RewriteImgs);
}

void Analysis::imagesRewritten(const Json::Value & results)
{
	// The rewritten results contain the engine's accumulated edits (the plots
	// are re-rendered from their edited objects), so they must not become the
	// diff base for new patches: applyPlotEdits skips base capture and legacy
	// migration meanwhile.
	_inImagesRewrite = true;
	setResults(results, Analysis::Complete);
	_inImagesRewrite = false;

	emit resultsChangedSignal(this);
	emit imageChanged();

}

Analysis::Status Analysis::parseStatus(std::string name)
{
	if		(name == "empty")			return Analysis::Empty;
	else if (name == "initializing")	return Analysis::Empty;		//For backwards compatibility
	else if (name == "waiting")			return Analysis::Running;	//For backwards compatibility
	else if (name == "running")			return Analysis::Running;
	else if (name == "runningImg")		return Analysis::RunningImg;
	else if (name == "complete")		return Analysis::Complete;
	else if (name == "RewriteImgs")		return Analysis::RewriteImgs;
	else if (name == "validationError")	return Analysis::ValidationError;
	else if (name == "aborted")			return Analysis::Aborted;
	else if (name == "SaveImg")			return Analysis::SaveImg;
	else if (name == "EditImg")			return Analysis::EditImg;
	else if (name == "aborting")		return Analysis::Aborting; //statusToString writes this, so parse it back too
	else
	{
		//A typo in a stored file used to become a silent FatalError; make it visible.
		Log::log() << "Analysis::parseStatus: unknown status string '" << name << "', treating as Empty (was: FatalError)." << std::endl;
		return Analysis::Empty;
	}
}

void Analysis::createForm(QQuickItem* parentItem)
{
	// Suppress accessibility (UI Automation) events during bulk form creation.
	// On Windows 11, background UIA clients such as Power Automate Desktop intercept
	// every text-change event via the OS accessibility infrastructure. Each setText()
	// on a QML TextField triggers a cross-process UIA notification through the kernel
	// (~65 ms overhead per call). With 35+ text fields per analysis form this causes
	// multi-second freezes that grow with the number of open analyses.
	// Installing a no-op update handler for the duration of form creation suppresses
	// these notifications. The handler is restored immediately afterwards so that
	// accessibility works normally during regular user interaction.
	auto previousAccessibilityUpdateHandler = QAccessible::installUpdateHandler([](QAccessibleEvent*) {});
	auto restoreAccessibilityHandler = qScopeGuard([&]() { QAccessible::installUpdateHandler(previousAccessibilityUpdateHandler); });

	AnalysisBase::createForm(parentItem);

	if (_analysisForm)
	{
		connect(this,					&Analysis::rSourceChanged,			_analysisForm,	&AnalysisForm::rSourceChanged				);
		connect(this,					&Analysis::refreshTableViewModels,	_analysisForm,	&AnalysisForm::refreshTableViewModels		);
		connect(this, 					&Analysis::titleChanged,			_analysisForm,	&AnalysisForm::titleChanged					);
		connect(this,					&Analysis::needsRefreshChanged,		_analysisForm,	&AnalysisForm::needsRefreshChanged			);
		connect(this,					&Analysis::needsRefreshChanged,		_analysisForm,	&AnalysisForm::rSyntaxTextChanged			);

		_analysisForm->setShowRButton(_moduleData ? _moduleData->hasWrapper() : false);
		_analysisForm->setDeveloperMode(_dynamicModule ? _dynamicModule->isDevMod() : false);

		if (isAnnotated())
			_analysisForm->setIsAnnotated();

		emit analysisInitialized();
	}

	_lastQmlFormPath = qmlFormPath(false, true); //dont leave this uninitialized
}

Analysis::Status Analysis::analysisResultsStatusToAnalysisStatus(analysisResultStatus result)
{
	switch(result)
	{
	case analysisResultStatus::changed:			return Analysis::KeepStatus; //changed is returned by the engine when it was killed by us, the desktop, so we return KeepStatus which tells the analysis that it shouldn't change status. A bit unwieldy but requires least changes.
	case analysisResultStatus::validationError:	return Analysis::ValidationError;
	case analysisResultStatus::fatalError:		return Analysis::FatalError;
	case analysisResultStatus::imageSaved:
	case analysisResultStatus::imageEdited:
	case analysisResultStatus::imagesRewritten:
	case analysisResultStatus::complete:		return Analysis::Complete;
	case analysisResultStatus::running:			return Analysis::Running;
	default:									throw std::logic_error("When you define new analysisResultStatuses like '" + analysisResultStatusToString(result)  +  "' you should add them to EngineRepresentation::analysisResultStatusToAnalysStatus!");
	}
}

std::string Analysis::statusToString(Status status)
{
	switch (status)
	{
	case Analysis::Empty:			return "empty";
	case Analysis::Running:			return "running";
	case Analysis::RunningImg:		return "runningImg";
	case Analysis::Complete:		return "complete";
	case Analysis::Aborted:			return "aborted";
	case Analysis::Aborting:		return "aborting";
	case Analysis::SaveImg:			return "SaveImg";
	case Analysis::EditImg:			return "EditImg";
	case Analysis::RewriteImgs:		return "RewriteImgs";
	case Analysis::ValidationError:	return "validationError";
	case Analysis::FatalError:		return "fatalError";
	case Analysis::KeepStatus:		return "keepStatus"; //never actually stored (setStatus ignores it), but the string form should say what it means
	default:						return "unknownAnalysisStatus";
	}
}

Json::Value Analysis::loadPlotlyJsonInResults(Json::Value  results) const
{
	auto loadFile = [this](const std::string & tempFileRelativePath)
	{
		QFile plotlyJsonFile(tq(TempFiles::sessionDirName() + "/" + tempFileRelativePath));

		if(plotlyJsonFile.open(QFile::OpenModeFlag::ReadOnly))
		{
			Json::Value plotlyJson;
			Json::Reader jsonReader;
			QByteArray fileData = plotlyJsonFile.readAll();

			jsonReader.parse(fileData.toStdString(), plotlyJson, false);

			if (fileData.size() > 0 && plotlyJson.isNull())
				Log::log() << "loadPlotlyJsonInResults: parse produced null from non-empty file '" << tempFileRelativePath << "'" << std::endl;

			//Decoding is context-free since plot files are written by R with encoded
			//names and never pass through the engine's sendString, but the desktop's global decode
			//table holds a block per live filter of every loaded dataset (plus extras), so ONE
			//sweep resolves them all - aware and non-aware runs alike.
			ColumnEncoder::decodeJson(plotlyJson);

			return plotlyJson;
		}
		Log::log() << "loadPlotlyJsonInResults: FAILED to open file '" << tempFileRelativePath << "'" << std::endl;
		return Json::Value();
	};


	std::function<void(Json::Value &)> recursiveFixer;

	recursiveFixer = [&loadFile, &recursiveFixer](Json::Value & results)
	{
		if(results.isObject() && results.isMember("interactiveJsonData") && results["interactiveJsonData"].isString())
		{
			std::string relPath = results["interactiveJsonData"].asString();
			if (QFileInfo::exists(tq(TempFiles::sessionDirName() + "/" + relPath)))
			{
				Json::Value loaded = loadFile(relPath);
				if (!loaded.isNull())
					results["interactiveJsonData"] = loaded;
			}
		}

		if(results.isObject())
			for(const std::string & member : results.getMemberNames())
				recursiveFixer(results[member]);
		else if(results.isArray())
			for(int arrayIndex = 0; arrayIndex < results.size(); arrayIndex++)
				recursiveFixer(results[arrayIndex]);
	};

	recursiveFixer(results);

	return results;
}

Json::Value Analysis::asJSON(bool withRSource)
{
	Json::Value analysisAsJson = Json::objectValue;

	analysisAsJson["id"]			= int(_id);
	analysisAsJson["name"]			= _name;
	analysisAsJson["title"]			= _title;
	analysisAsJson["titleDef"]		= _titleDefault;
	analysisAsJson["filterId"]		= filterId();
	analysisAsJson["dataSetId"]		= dataSet() ? dataSet()->id()			: -1;
	analysisAsJson["dataSet"]		= dataSet() ? fq(dataSet()->title())	: "";
	analysisAsJson["dataSpec"]		= fq(dataSpec());
	analysisAsJson["filter"]		= fq(filterName());
	analysisAsJson["filterTitle"]	= filter() ? fq(filter()->title())		: "";
	analysisAsJson["rfile"]			= _rfile;
	analysisAsJson["isReport"]		= _isReport;
	analysisAsJson["hasReport"]		= _hasReport;
	analysisAsJson["progress"]		= _progress;
	analysisAsJson["results"]		= loadPlotlyJsonInResults(_results);
	analysisAsJson["status"]		= statusToString(_status);
	// the saved options are GENERATED from the components in the STORAGE shape
	//): per-term `{name, filterId?, types}` objects for the term families (filterId omitted
	//when -1, provenance inside the term, same-name-different-filter twins immune to positional
	//drift), every other family its value tree - no `.meta` and no sidecar (both are send-time
	//artifacts). The Engine wire (createAnalysisRequestJson below) keeps the frozen
	//{value,types} + sidecar contract untouched. bindTo/Terms(json) re-apply this tree verbatim on
	//reload (the applier accepts both shapes); version STAYS 7.0.0 - the shape never shipped, so
	//released files (plain names, all-`-1` ⟹ host-bound fallbacks forever) and old bare-prefix result
	//tokens are handled by the legacy-token decode, no stamp migration.
	analysisAsJson["options"]		= createOptionsJson(BoundControl::Storage);
	analysisAsJson["userdata"]		= userData();
	analysisAsJson["plotEdits"]		= _plotEdits;
	analysisAsJson["dynamicModule"] = _moduleData ? _moduleData->asJsonForJaspFile() : Json::objectValue;
	analysisAsJson["saveState"]     = (_dynamicModule && _dynamicModule->descriptionQml()) ? (_dynamicModule->descriptionQml()->alwaysSaveState()  ? "always" : _dynamicModule->descriptionQml()->neverSaveState() ? "never" : "default") : "default";

	//Marker for older JASP versions (and for the file itself) that this analysis depends on the
	//multi-dataset machinery: its options carry dataSetId/filterId provenance in their .meta.
	//Those ids are straight from the storage db (which the .jasp restores verbatim), so a reopened
	//file resolves them again unchanged - no name-based side table or remapping is needed.
	if (multiDataSetAware())
		analysisAsJson["multiDataSetAware"] = true;
	

	if (withRSource)
		analysisAsJson["rSources"]	= rSources();
	
	
	analysisAsJson["columns"]		= Json::arrayValue;

	//Reachable with no dataset loaded (e.g. write_report before any data_load): the
	//resultsChanged chain calls asJSON on every update, so this must not deref null.
	if(DataSetPackage::pkg() && DataSetPackage::pkg()->dataSet())
		for(Column * column : DataSetPackage::pkg()->dataSet()->columns())
			if(column->analysisId() == _id)
				analysisAsJson["columns"].append(column->name());

	Log::log() << "Analysis::asJSON():\n" << analysisAsJson.toStyledString() << std::endl;

	return analysisAsJson;
}


void Analysis::checkDefaultTitleFromJASPFile(const Json::Value & analysisData)
{
	//Lets make sure the title changes if the default changed compared with last time. (and the user didnt change it manually of course)
	std::string oldTitleDefault = analysisData.get("titleDef", _titleDefault).asString();

	if(_title == oldTitleDefault && _titleDefault != oldTitleDefault)
		_title = _titleDefault;

	_preUpgraderVersion	= analysisData.get("preUpgradeVersion", _results.get("version", AppInfo::version.asString())).asString();
	_isReport			= analysisData.get("isReport", false).asBool();
}

void Analysis::loadResultsUserdataAndRSourcesFromJASPFile(const Json::Value & analysisData, Status status)
{
	Log::log() << "Now loading userdata results and R Sources for analysis " << _name << " from file." << std::endl;
	setUserData(analysisData["userdata"]);
	if (analysisData.isMember("plotEdits") && !analysisData["plotEdits"].isNull())
	{
		_plotEdits = analysisData["plotEdits"];
		Log::log() << "loadResultsUserdata: restored _plotEdits with " << _plotEdits.getMemberNames().size() << " entries" << std::endl;

		// Legacy plotEdits entries (a full editOptions snapshot from an older .jasp
		// file) cannot be migrated at load time: the results stored in such a file
		// are polluted with the same overrides, so there is nothing clean to diff
		// against. Instead, force a refresh through JASP's builtin refresh-needed
		// mechanism: the user is asked to refresh before resizing or editing, and
		// applyPlotEdits migrates the entries on that first refresh, when fresh
		// engine results provide the diff base.
		bool wasRefreshNeeded = needsRefresh();
		for (const std::string & uniqueName : _plotEdits.getMemberNames())
			if (_plotEdits[uniqueName].isMember("editOptions"))
			{
				_plotEditsNeedRefresh = true;
				Log::log() << "loadResultsUserdata: legacy plotEdits for '" << uniqueName << "' found, refresh required to migrate" << std::endl;
				break;
			}
		if (!wasRefreshNeeded && needsRefresh())
			emit needsRefreshChanged();
	}
	else
		Log::log() << "loadResultsUserdata: no plotEdits key in saved data (or null)" << std::endl;

	// Suppress engine re-edits while restoring: on file-open the engine has no
	// state for this analysis yet, so editImage requests would crash it. The
	// saved results already contain the edited/resized plots, so skipping the
	// re-render here is safe (and faster — no roundtrip per plot).
	_restoringFromJaspFile = true;
	auto restoringGuard = qScopeGuard([&]{ _restoringFromJaspFile = false; });
	setResults(analysisData["results"], status);
	setRSources(analysisData["rSources"]);

	//The rest is already taken in from Analyses::createFromJaspFileEntry
}

void Analysis::setStatus(Analysis::Status status)
{
	if(status == Analysis::KeepStatus)
	{
		Log::log() << "Analysis " << _id << " '" << _title << "' got setStatus(KeepStatus) so it ignores it." << std::endl;
		return;
	}

	if(_status == status)
		return;

	Log::log() << "Analysis " << title() << " (" << id() << ") changes status from: " << statusToString(_status);

	//Make sure old notes etc aren't lost on table/plot-renames, see: https://github.com/jasp-stats/jasp-test-release/issues/469
	if(_status == Analysis::Complete)									storeUserDataEtc();
	if( status == Analysis::Complete && _status == Analysis::Running)	fitOldUserDataEtc();

	if (status == Analysis::Running && needsRefresh())
	{
		bool neededRefresh = needsRefresh();

		TempFiles::deleteList(TempFiles::retrieveList(_id));

		_wasUpgraded		= false;
		_storedWithoutState	= false;
		_optionsFromDifferentVersion = false;

		if(neededRefresh != needsRefresh())
			emit needsRefreshChanged();
	}

	_status = status;

	Log::log(false) << " to: " << statusToString(_status) << std::endl;

	emit statusChanged(this);
}

void Analysis::boundValueChangedHandler()
{
	emit userModifiedSomething();
	incrementRevision(); // To make sure we always process all changed options we increment the revision whenever anything changes

	Log::log() << "Option changed for analysis '" << name() << "' and id " << id() << ", revision incremented to: " << _revision << std::endl;

	if (_refreshBlocked)
		return;

	if (form() && (form()->hasError() || !form()->runOnChange()))
		return;

	run();
}

void Analysis::requestComputedColumnCreationHandler(const std::string& columnName)
{
	if (multiDataSetAware()) { _noSingleDataSet("requestComputedColumnCreationHandler"); return; }
	emit requestComputedColumnCreation(columnName, this);
}

void Analysis::requestColumnCreationHandler(const std::string & columnName, columnType colType)
{
	if (multiDataSetAware()) { _noSingleDataSet("requestColumnCreationHandler"); return; }
	emit requestColumnCreation(columnName, this, colType);
}

void Analysis::requestComputedColumnDestructionHandler(const std::string& columnName)
{
	if (multiDataSetAware()) { _noSingleDataSet("requestComputedColumnDestructionHandler"); return; }
	emit requestComputedColumnDestruction(columnName, this);
}

performType Analysis::desiredPerformTypeFromAnalysisStatus() const
{
	switch(status())
	{
	case Analysis::Empty:		return(performType::run);
	case Analysis::SaveImg:		return(performType::saveImg);
	case Analysis::EditImg:		return(performType::editImg);
	case Analysis::RewriteImgs:	return(performType::rewriteImgs);
	case Analysis::Aborted:
	case Analysis::Aborting:	return(performType::abort);
	default:					return(performType::run);
	}
}

stringset Analysis::usedVariables()
{
	if (form())	return form()->usedVariables();

	return {};
}

stringset Analysis::createdVariables()
{
	stringset names;
	
	if(dataSet())
		for(Column * col : dataSet()->columns())
			if(col->analysisId() == id())
				names.insert(col->name());
	
	return names;
}

void Analysis::runScriptRequestDone(const QString& result, const QString& controlName, bool hasError)
{
	if (_analysisForm)
		_analysisForm->runScriptRequestDone(result, controlName, hasError);
}

void Analysis::filterByNameDone(int dataSetId, const QString &name, const QString &error)
{
	if (_analysisForm)
		_analysisForm->filterByNameDone(dataSetId, name, error);

	//The broadcast reaches every analysis (the reply comes from the engine as a queued
	//signal), so it may arrive on an analysis that has no filter at all (created before
	//the dataset loaded, or via RPC): dereferencing filter() crashed. And the match must
	//compare the dataset too - two datasets can have same-named filters, and then each
	//analysis re-ran on the other dataset's reply. This mirrors the request side in
	//Analyses::sendFilterHandler, which sends the analysis' own filter's dataset id.
	Filter * f = filter();
	const bool ownFilterReply = f && f->data() && f->data()->id() == dataSetId && name == f->name();

	Workspace * ws = Workspace::singleton();

	//Besides the analyses BOUND to the filter, every analysis that merely READS it (qualified
	//references in its options - stamped filterIds, any dataset) must re-run: the slice
	//content the references deliver just changed. Only the named filter's own reply triggers
	//this; a different filter's reply of the same dataset does not.
	Filter * named = nullptr;
	if(ws)
		if(DataSet * ds = ws->dataSetById(dataSetId))
			named = ds->filter(fq(name));

	if(!named)
		return;

	//A referencing analysis only re-runs once every filter it reads has settled (the same
	//guard checkForDependentAnalyses applies to columns): running on an intermediate reply
	//would use partially fresh input, and the last referenced filter's reply re-runs it
	//anyway. References exist only once the form attached - pending JSON is never read for
	//behaviour.
	std::set<int> referencedIds;
	if(_analysisForm && _analysisForm->initialized())
		_analysisForm->collectFilterIds(referencedIds);

	//When the result of the own filter changed DataSet::filterByNameDone refreshed the analysis already, and otherwise there
	//is nothing to run again: the filters of an older file run once after opening it, its analyses should not. Unless it also
	//reads others, because their replies can have come before this one.
	if(f)
		referencedIds.erase(f->id());

	if(referencedIds.empty() || !(ownFilterReply || referencedIds.count(named->id())))
		return;

	if(f && f->invalidated())
		return;

	if(ws)
		for(const int filterId : referencedIds)
			if(Filter * referenced = ws->filterByIdLive(filterId))
				if(referenced->invalidated())
					return;

	refresh(); //Not just run(), because the stored state of the results does not know that the rows changed
}

bool Analysis::shouldRun()
{
	// the run request is GENERATED from component state
	//(createAnalysisRequestJson -> AnalysisBase::createOptionsJson), so dispatch requires an
	//initialized form: before setAnalysisUp has attached and bound it there is no component
	//state, the pending JSON parks (and must never be read for a run), and staying Empty defers
	//the dispatch to a later sync pass - by then the form is up. QML load failure means no form
	//forever: no analysis, no state case.
	return !isWaitingForModule() && ( isSaveImg() || isEditImg() || isRewriteImgs() || isEmpty() ) && form() && form()->initialized() && !_isReport;
}

Json::Value Analysis::createAnalysisRequestJson()
{
	performType perform = desiredPerformTypeFromAnalysisStatus();

	switch(perform)
	{
	case performType::abort:		setStatus(Analysis::Aborted);	break;
	case performType::run:			setStatus(Analysis::Running);	break;
	case performType::saveImg:
	case performType::editImg:
	case performType::rewriteImgs:	setStatus(Analysis::RunningImg); break;
	default:														break;
	}

	Json::Value json = Json::Value(Json::objectValue);

	json["typeRequest"]			= engineStateToString(engineState::analysis);
	json["id"]					= int(id());
	json["perform"]				= performTypeToString(perform);
	//An aware analysis always runs preload-style (its datasets ride the queued reads), so the
	//forced true that used to live in Modules::AnalysisEntry::preloadData() is applied here,
	//from the live flag (the form is initialized by the time a request is generated).
	json["preloadData"]			= (_moduleData ? _moduleData->preloadData() : true) || multiDataSetAware();
	json["revision"]			= revision();
	json["rfile"]				= _moduleData == nullptr ? rfile() : "";
	json["dynamicModuleCall"]	= _moduleData == nullptr ? "" : _moduleData->getFullRCall();
	json["resultFont"]			= PreferencesModel::prefs()->resultFont().toStdString();

	if (!isAborted())
	{
		json["name"]			= name();
		json["title"]			= title();
		json["filter"]			= fq(filterName());
		json["dataSetId"]		= _filter ? _filter->data()->id() : -1;

		//A multi-dataset aware analysis encodes and loads per option: the transient `.filterIds`
		//sidecar of the GENERATED Engine json names the filter each option/term was selected
		//through (DataBridge::prepareMultiDataSetRun consumes it, the engine
		//strips it before R). The sidecar flip: the run request is no longer read from the
		//mirror-era read but generated from the components (AnalysisForm::createOptionsJson) -
		//shouldRun() only dispatches with an initialized form, so there is always component state
		//to generate from (no pre-attach request can read pending JSON). For non-aware
		//analyses the generated tree is byte-identical to the mirror (equivalence harness).
		if (multiDataSetAware())
			json["multiDataSetAware"]	= true;

		if (perform == performType::saveImg || perform == performType::editImg)
			json["image"]		= imgOptions();

		json["options"]		= createOptionsJson(BoundControl::Engine);
	}

	return json;
}

void Analysis::emitDuplicationSignals()
{
	emit resultsChangedSignal(this);
	emit titleChanged();
}

QString	Analysis::fullHelpPath(QString helpFileName)
{
	return _dynamicModule ? _dynamicModule->helpFolderPath() + helpFileName : QString();
}

void Analysis::duplicateMe()
{
	Analyses::analyses()->duplicateAnalysis(_id);
}

QString Analysis::generateWrapper()
{
	if (!_analysisForm || !_moduleData) return QString();
	//An aware analysis gets the datasets-style wrapper: the live flag decides (the form is
	//attached here), like the bridge path (syntaxbridge.cpp generateWrapper).
	return _analysisForm->generateWrapper(
					tq(_moduleData->dynamicModule()->name()),
					tq(_name),
					tq(_qml),
					tq(_title),
					_moduleData->preloadData() || multiDataSetAware(), //aware analyses always preload
					multiDataSetAware()
	);
}

void Analysis::showDependenciesOnQMLForObject(QString uniqueName)
{
	_showDepsName = uniqueName.toStdString();
	processResultsForDependenciesToBeShown();
}

bool Analysis::processResultsForDependenciesToBeShownMetaTraverser(const Json::Value & array)
{
	if(!array.isArray())
	{
		Log::log() << "metaTraverser in void Analysis::processResultsForDependenciesToBeShown() expects an array, but instead received: '" << array.toStyledString() << "'" << std::endl;
		return false;
	}

	for(const Json::Value & entry : array)
	{
		if(entry["name"].asString() == _showDepsName)
		{
			std::set<std::string> mustBe;
			for(const Json::Value & mustBeEntry : entry["mustBe"])
				mustBe.insert(mustBeEntry.asString());

			std::map<std::string, std::set<std::string>> mustContain;
			for(const std::string & mustContainName : entry["mustContain"].getMemberNames())
				for(const Json::Value & mustContainThis : entry["mustContain"][mustContainName])
					mustContain[mustContainName].insert(mustContainThis.asString());

			_analysisForm->setMustBe(mustBe);
			_analysisForm->setMustContain(mustContain);

			return true;
		}

		if(entry.isMember("meta") && processResultsForDependenciesToBeShownMetaTraverser(entry["meta"]))
			return true;
	}

	return false;
}

void Analysis::processResultsForDependenciesToBeShown()
{
	if(!_results.isMember(".meta") || !_analysisForm)
		return;

	if(_showDepsName == "")
	{
		_analysisForm->setMustBe({});
		_analysisForm->setMustContain({});
		return;
	}

	processResultsForDependenciesToBeShownMetaTraverser(_results[".meta"]);
}

Json::Value Analysis::editOptionsOfPlot(const std::string & uniqueName, bool emitError)
{
	Json::Value editOptions;

	if(!_editOptionsOfPlot(_results, uniqueName, editOptions))
	{
		if (emitError)
			MessageForwarder::showWarning(tr("Could not find edit options of plot %1 so plot editing will not work...").arg(tq(uniqueName)));
		editOptions = Json::nullValue;
	}

	return editOptions;
}

Json::Value Analysis::editOptionsOfPlotFromEdits(const std::string & uniqueName)
{
	if (_plotEdits.isMember(uniqueName))
	{
		const Json::Value & edit = _plotEdits[uniqueName];

		if (edit.isMember("editOptions"))
			return edit["editOptions"]; //legacy full snapshot, not migrated yet

		if (edit.isMember("editOptionsDiff"))
		{
			// Materialize what the editor should display: the engine's current
			// options with the user's patch applied. Engine-derived values
			// (labels) are always current this way, while user additions
			// persist. Because the patch was computed against the same base
			// the next diff will use, an untouched editor round-trips to an
			// empty patch.
			Json::Value editOptions = editOptionsOfPlot(uniqueName, false);
			if (!editOptions.isObject())
				editOptions = Json::objectValue;
			JsonUtilities::jsonApplyPatch(editOptions, edit["editOptionsDiff"]);
			return editOptions;
		}
	}

	return editOptionsOfPlot(uniqueName, false);
}

bool Analysis::_editOptionsOfPlot(const Json::Value & results, const std::string & uniqueName, Json::Value & editOptions)
{
	if(results.isArray())
		for(const Json::Value & entry : results)
			if(_editOptionsOfPlot(entry, uniqueName, editOptions))
				return true;

	if(results.isObject())
	{
		if(results.isMember("name") && results["name"].asString() == uniqueName && results.isMember("editOptions"))
		{
			editOptions = results["editOptions"];

			Log::log() << "Found editOptions of " << uniqueName << " (" << editOptions.getMemberNames().size() << " keys)" << std::endl;

			return true;
		}

		for(const std::string & member : results.getMemberNames())
			if(_editOptionsOfPlot(results[member], uniqueName, editOptions))
				return true;
	}

	return false;
}

bool Analysis::_getPlotDimensions(const Json::Value & results, const std::string & uniqueName, int & width, int & height) const
{
	if(results.isArray())
		for(const Json::Value & entry : results)
			if(_getPlotDimensions(entry, uniqueName, width, height))
				return true;

	if(results.isObject())
	{
		if(results.isMember("name") && results["name"].asString() == uniqueName && results.isMember("editOptions"))
		{
			// Prefer originalWidth/originalHeight (engine-computed native size
			// captured before we stamp the user's stored dimensions into width/height).
			// Fall back to width/height for bootstrapping: on the very first run
			// before applyPlotEdits has written originalWidth, width still holds
			// the engine's native size.
			width  = results.get("originalWidth",  results.get("width",  -1).asInt()).asInt();
			height = results.get("originalHeight", results.get("height", -1).asInt()).asInt();
			
			return true;
		}

		for(const std::string & member : results.getMemberNames())
			if(_getPlotDimensions(results[member], uniqueName, width, height))
				return true;
	}

	return false;
}

bool Analysis::_updatePlotField(Json::Value & results, const std::string & uniqueName, const std::string & fieldName, const Json::Value & value)
{
	if(results.isArray())
		for(Json::Value & entry : results)
			if(_updatePlotField(entry, uniqueName, fieldName, value))
				return true;

	if(results.isObject())
	{
		if(results.isMember("name") && results["name"].asString() == uniqueName && results.isMember("editOptions"))
		{
			Log::log() << "_updatePlotField: found '" << uniqueName << "' setting field='" << fieldName << "'" << std::endl;
			results[fieldName] = value;
			return true;
		}

		for(const std::string & member : results.getMemberNames())
			if(_updatePlotField(results[member], uniqueName, fieldName, value))
				return true;
	}

	return false;
}

void Analysis::setErrorInResults(const std::string & msg)
{
	Json::Value errorResults		= Json::objectValue;
	errorResults["error"]			= true;
	errorResults["errorMessage"]	= msg;
	errorResults["title"]			= title();

	setResults(errorResults, Status::FatalError);
}

bool Analysis::readyToCreateForm() const
{
	return dynamicModule() && dynamicModule()->readyForUse();
}

const stringvec & Analysis::upgradeMsgsForOption(const std::string & name) const
{
	if(_msgs.count(name) == 0)
		return emptyStringVec;

	return _msgs.at(name);
}

Json::Value Analysis::rSources() const
{
	Json::Value result(Json::objectValue);

	for (const auto& pair : _rSources)
		result[pair.first] = pair.second;

	return result;
}

bool Analysis::isOwnComputedColumn(const std::string & colName) const
{
	if (multiDataSetAware()) { _noSingleDataSet("isOwnComputedColumn"); return false; }

	Column * col = DataSetPackage::pkg()->dataSet() ? DataSetPackage::pkg()->dataSet()->column(colName) : nullptr;

	//column() returns nullptr for a name that does not exist (e.g. the column was removed
	//while the analysis was waiting): it must read as "not mine", not crash.
	return col && col->analysisId() == id();
}

void Analysis::storeUserDataEtc()
{
	if(!needsRefresh())
			return;

	_oldUserData = _userData;
	_oldMetaData = _results.get(".meta", Json::arrayValue);

	_tryToFixNotes = !_userData.isNull();
}

void Analysis::fitOldUserDataEtc()
{
	if(!_tryToFixNotes)
		return;

	_tryToFixNotes = false;

	try {
		const Json::Value & currMetaData = _results.get(".meta", Json::arrayValue);

		std::map<std::string, std::string> oldToNew;

		//Only do special fix for older ANOVA's
		if(module() == "ANOVA" && Version(_preUpgraderVersion) < Version("0.12"))
		{
			//Gotta do some manual repairing for https://github.com/jasp-stats/jasp-test-release/issues/649
			//All of these replacements are based on the unittests.

			if(name() == "AnovaRepeatedMeasures")
			{
				oldToNew =
				{
					{ "assumptionsObj",			"rmAnovaContainer_assumptionsContainer"						},
					{ "sphericity",				"rmAnovaContainer_assumptionsContainer_sphericityTable"		},
					{ "levene",					"rmAnovaContainer_assumptionsContainer_rmAnovaLevenesTable"	},
					{ "posthoc",				"rmAnovaContainer_postHocStandardContainer"					},
					{ "withinSubjectsEffects",	"rmAnovaContainer_withinAnovaTable"							},
					{ "betweenSubjectsEffects",	"rmAnovaContainer_betweenTable"								},
					{ "simpleEffects",			"rmAnovaContainer_simpleEffectsContainer_simpleEffectsTable"},
					{ "descriptivesTable",		"rmAnovaContainer_descriptivesContainer_tableDescriptives"	},
					{ "descriptivesObj",		"rmAnovaContainer_descriptivesContainer"					},
					{ "marginalMeans",			"rmAnovaContainer_marginalMeansContainer"					},
					{ "contrasts",				"rmAnovaContainer_contrastContainer"						},
					{ "friedman",				"rmAnovaContainer_nonparametricContainer_friedmanTable"		},
					{ "conover",				"rmAnovaContainer_nonparametricContainer_conoverContainer"	}
				};
			}
			else if(name() == "Ancova" || name() == "Anova")
			{
				oldToNew =
				{
					{ "anova",					"anovaContainer_anovaTable"									},
					{ "assumptionsObj",			"anovaContainer_assumptionsContainer"						},
					{ "sphericity",				"anovaContainer_assumptionsContainer_sphericityTable"		},
					{ "levene",					"anovaContainer_assumptionsContainer_rmAnovaLevenesTable"	},
					{ "posthoc",				"anovaContainer_postHocStandardContainer"					},
					{ "withinSubjectsEffects",	"anovaContainer_withinAnovaTable"							},
					{ "betweenSubjectsEffects",	"anovaContainer_betweenTable"								},
					{ "simpleEffects",			"anovaContainer_simpleEffectsContainer_simpleEffectsTable"	},
					{ "descriptivesTable",		"anovaContainer_descriptivesContainer_tableDescriptives"	},
					{ "descriptivesObj",		"anovaContainer_descriptivesContainer"						},
					{ "marginalMeans",			"anovaContainer_marginalMeansContainer"						},
					{ "contrasts",				"anovaContainer_contrastContainer"							},
					{ "friedman",				"anovaContainer_nonparametricContainer_friedmanTable"		},
					{ "conover",				"anovaContainer_nonparametricContainer_conoverContainer"	}
				};
			}

			/*else if(name() == "")
			{
				oldToNew =
				{

				};
			}*/
		}

		if(oldToNew.size() == 0) //little algorithm to fix misplaced notes for https://github.com/jasp-stats/jasp-test-release/issues/469
		{
			std::vector<std::string> oldTables, newTables, oldPlots, newPlots, oldCollections, newCollections;

			std::function<void					(const std::set<std::string> & elementTypes, std::vector<std::string> & elements, const Json::Value & meta)  > extractAndFlattenElements
				= [&extractAndFlattenElements]	(const std::set<std::string> & elementTypes, std::vector<std::string> & elements, const Json::Value & meta) -> void
			{
				//Log::log() << "Meta to flatten: " << meta.toStyledString() << std::endl;

				for(const Json::Value & entry : meta)
					if(entry.isArray()) // Sometimes some old files follow a non-monotonous pattern of meta-nesting :s
						extractAndFlattenElements(elementTypes, elements, entry);
					else if(entry.isObject())
					{
						if(elementTypes.count(entry.get("type", "").asString()) > 0)		elements.push_back(entry["name"].asString());
						if(entry.isMember("meta"))											extractAndFlattenElements(elementTypes, elements, entry["meta"]);
					}
			};

			extractAndFlattenElements({"image"},				oldPlots,		_oldMetaData);
			extractAndFlattenElements({"image"},				newPlots,		currMetaData);
			extractAndFlattenElements({"table"},				oldTables,		_oldMetaData);
			extractAndFlattenElements({"table"},				newTables,		currMetaData);
			extractAndFlattenElements({"collection", "object"},	oldCollections, _oldMetaData);
			extractAndFlattenElements({"collection", "object"},	newCollections, currMetaData);


			for(size_t i=0; i<oldPlots.size()		&& i<newPlots.size();		i++)	oldToNew[ oldPlots[i]		] = newPlots[i];
			for(size_t i=0; i<oldTables.size()		&& i<newTables.size();		i++)	oldToNew[ oldTables[i]		] = newTables[i];
			for(size_t i=0; i<oldCollections.size() && i<newCollections.size();	i++)	oldToNew[ oldCollections[i]	] = newCollections[i];
		}

		std::map<std::string, Json::Value>	nameToNote, orphanedNotes;


		std::function<void	(const Json::Value & userData, const std::function<std::string(const std::string &)> & nameConvertor)  > extractVolatileNotes
			= [&]			(const Json::Value & userData, const std::function<std::string(const std::string &)> & nameConvertor) -> void
		{
			if(userData.isNull())
				return;

			if(userData.isObject() && userData.isMember("children"))
				for(const std::string & childName : userData["children"].getMemberNames())
				{
					const Json::Value & child = userData["children"][childName];

					if(child.isMember("note"))
					{
						const std::string convertedName = nameConvertor(childName);

						if(nameToNote.count(convertedName) == 0)	nameToNote[convertedName] = child["note"];
						else if(convertedName != childName)			orphanedNotes[childName]  = child["note"]; //Only if converted name is different. Because otherwise it totally makes sense that the note is already filled, javascript will have done that.
					}

					extractVolatileNotes(child, nameConvertor);
				}
		};

		extractVolatileNotes(_userData,		[](const std::string & in) { return in; });
		extractVolatileNotes(_oldUserData, [&](const std::string & in) { return oldToNew.count(in) > 0 ? oldToNew[in] : "???"; });

		//Now we just need to convert these notes back to proper userData...
		std::function<Json::Value						(const Json::Value & meta)  > createNewUserDataChildren =
			[&createNewUserDataChildren, &nameToNote]	(const Json::Value & meta) -> Json::Value
		{
			Json::Value out(Json::objectValue);

			for(const Json::Value & entry : meta)
			{
				const std::string	name		= entry["name"].asString();
				Json::Value			children	= !entry.isMember("meta") ? Json::nullValue : createNewUserDataChildren(entry["meta"]);

				if(!children.isNull() || nameToNote.count(name) > 0)	out[name]				= Json::objectValue;
				if(!children.isNull())									out[name]["children"]	= children;
				if(nameToNote.count(name) > 0)							out[name]["note"]		= nameToNote[name];
			}

			if(out.size() == 0)	return Json::nullValue;
			else				return out;
		};

		Json::Value newUserdataChildren = createNewUserDataChildren(currMetaData);

		if(!newUserdataChildren.isNull())	_userData["children"]	= newUserdataChildren;
		else								_userData.removeMember("children");


		Json::Value orphans = Json::objectValue;
		for(const auto & nameNote : orphanedNotes)
		{
			Json::Value orphan					= Json::objectValue;
						orphan["note"]			= nameNote.second;
						orphans[nameNote.first]	= orphan;
		}

		if(orphans.size() > 0)
			_userData["orphanedNotes"] = orphans;

		emit userDataChangedSignal(this);
		Log::log() << "New userData after attempt to fix is: " << _userData.toStyledString() << std::endl;

	} catch (...) {
		//It's ok if this fails, we are just trying to fix the notes, no guarantees.
		Log::log() << "Trying to fix the notes for analysis (" << name() << " # " << id() << ") had an error, maybe something changed in the meta or the userdata? Or this is a very old jasp-file?" << std::endl;
	}
}

void Analysis::setUpgradeMsgs(const Modules::UpgradeMsgs &msgs)
{
	bool wasRefreshNeeded = needsRefresh();

	_msgs = msgs;
	_wasUpgraded = true;

	if(!wasRefreshNeeded)
		emit needsRefreshChanged();
}

bool Analysis::needsRefresh() const
{
	return _wasUpgraded || _storedWithoutState || _optionsFromDifferentVersion || _plotEditsNeedRefresh;
}

bool Analysis::isWaitingForModule()
{
	//if moduleData == nullptr we might still be waiting for the module to be reloaded after replacement. Because it doesnt know which Analyses it contains yet.
	return _dynamicModule ? !_dynamicModule->readyForUse() : false;
}


void Analysis::setUserData(Json::Value userData)
{
	_userData = userData;

	std::function<bool(const Json::Value & userData)> checkForVolatileNotes = [&checkForVolatileNotes](const Json::Value & userData) -> bool
	{
		if(!userData.isMember("children"))
			return false;

		for(const Json::Value & child : userData["children"])
			if(child.isMember("note") || checkForVolatileNotes(child))
				return true;

		return false;
	};

	if (_analysisForm) 
		_analysisForm->setHasVolatileNotes(checkForVolatileNotes(_userData));
}

void Analysis::setRSources(const Json::Value &rSources)
{
	_rSources.clear();
	if (rSources.isNull() || !rSources.isObject()) 
		return;

	for (const std::string &sourceName : rSources.getMemberNames())
		_rSources[sourceName] = rSources[sourceName];
}

void Analysis::setDynamicModule(Modules::DynamicModule * module)
{
	Log::log() << "Replacing module connected to analysis " << title() << " (" << id() << ") for module " << module->name() << std::endl;
	if(_dynamicModule != module)
	{
		_dynamicModule = module;
		emit dynamicModuleChanged();
	}

	checkAnalysisEntry();
}

void Analysis::watchQmlForm()
{
	if(PreferencesModel::prefs()->developerMode())
	{
		QString		filePath		= tq(Analysis::qmlFormPath(false, true));

		if(_QMLFileWatcher.files().size())
			_QMLFileWatcher.removePaths(_QMLFileWatcher.files());

		if(!_QMLFileWatcher.addPath(filePath))
			Log::log()  << "Analysis::watchQmlForm, could not watch: " << filePath << std::endl;
	}
}


void Analysis::reloadForm()
{
	QQuickItem* parentForm = nullptr;

	if(readyToCreateForm())
	{
		emit emptyQMLCache();
		emit createFormWhenYouHaveAMoment();		//Give Qml a moment to clean up
	}
}

void Analysis::analysisQMLFileChanged()
{
	Log::log() << "Analysis::analysisQMLFileChanged() for " << name() << " (" << id() << ")" << std::endl;

	if(form() && form()->formCompleted())	reloadForm();
	else if(qmlError() != "")				createForm(); //Last time it failed apparently
	else
		Log::log() << "Form (" << form() << ") wasn't complete " << ( form() ? std::to_string(form()->formCompleted()) : " because there was no form...") << " yet, and also did not have a QML error set yet, so ignoring it." << std::endl;
}

void Analysis::setRSyntaxTextInResult(bool show)
{
	if (!form() || !_moduleData || !_moduleData->hasWrapper() || !form()->initialized()) return;

	ResultsJsInterface::singleton()->setRSyntax(id(), show ? form()->generateRSyntax(true) : "");
}

void Analysis::onUsedVariablesChanged()
{
	DataSetPackage::pkg()->workspace()->updateComputedColumnDependenciesForAnalysis(id(), usedVariables());
}

void Analysis::checkForRSources()
{
	if(!_results.isMember(".meta"))
	{
		clearRSources();
		return;
	}

	//First check meta for qmlSources and collections
	QMap<std::string, std::string> sourceNamesMap; // Map source name to source ID
	std::set<std::string> isCollection;

	std::function<void(Json::Value & meta)> findNewSource = [&](Json::Value & meta) -> void
	{
		if(meta.isArray())
			for(Json::Value & entry : meta)
				findNewSource(entry);
		else if(meta.isObject())
		{
			//Here we collect the meta's names for collections and qmlSources
			if(meta.isMember("type"))
			{
				if(		meta["type"].asString() == "qmlSource")		sourceNamesMap[meta["name"].asString()] = meta.isMember("sourceID") ? meta["sourceID"].asString() : meta["name"].asString();
				else if(meta["type"].asString() == "collection")	isCollection.insert(meta["name"].asString());
			}

			if(meta.isMember("meta")) //means there is an array of more meta below there
				findNewSource(meta["meta"]);
		}
	};

	findNewSource(_results[".meta"]);

	//Then uses the found collections and qmlSources to create the new list of qmlSources
	std::map<std::string, Json::Value> newSources;

	std::function<void(Json::Value & meta)> collectSources = [&](Json::Value & results) -> void
	{
		if(results.isArray())
			for(Json::Value & entry : results)
				findNewSource(entry);

		else if(results.isObject())
		{
			if(results.isMember("name") && sourceNamesMap.count(results["name"].asString()) > 0)
				newSources[results["sourceID"].asString()] = results["json"]; //We take the json from this qmlSource as that is the value we want

			for(const std::string & memberName : results.getMemberNames())
				if(sourceNamesMap.count(memberName) > 0)
					newSources[results[memberName]["sourceID"].asString()] = results[memberName]["json"];

				else if(isCollection.count(memberName) > 0 && results[memberName].isMember("collection")) //Checking for "collection" is to avoid stupid crashes but shouldnt really be necessary anyhow
					collectSources(results[memberName]["collection"]);
		}
	};

	collectSources(_results);
	//And then calculate the delta
	std::set<std::string> removeAfterwards;

	QList<std::string> sourceIDs = sourceNamesMap.values();
	for(auto & sourceJson : _rSources)
		// The sourceIDs come from the meta values, newSources from the results
		// If a result of a source does not change, only its meta value is send, not its result.
		// So only when a source does not exist in the meta values, it can be removed
		if(sourceIDs.count(sourceJson.first) == 0)
		{
			removeAfterwards.insert(sourceJson.first);
			sourceJson.second = Json::nullValue;
			emit rSourceChanged(tq(sourceJson.first));
		}

	for(auto & newOptionJson : newSources)
	{
		//Make sure to only update rSource if it changes
		if(!_rSources.count(newOptionJson.first) ||  _rSources[newOptionJson.first] != newOptionJson.second)
		{
			_rSources[newOptionJson.first] = newOptionJson.second;
			emit rSourceChanged(tq(newOptionJson.first));
		}
	}

	for(const std::string & removeThis : removeAfterwards)
		_rSources.erase(removeThis);
}

void Analysis::clearRSources()
{
	for(auto & optionJson : _rSources)
	{
		optionJson.second = Json::nullValue;
		emit rSourceChanged(tq(optionJson.first));
	}

	_rSources.clear();
}

std::string Analysis::qmlFormPath(bool addFileProtocol, bool ignoreReadyForUse) const
{
	// Module-less reports use a generic report form
	if (_isReport && !_moduleData && !_dynamicModule)
		return (addFileProtocol ? "file:" : "") + Dirs::resourcesDir() + "report/ReportForm.qml";

	if(!ignoreReadyForUse && _dynamicModule && !_dynamicModule->readyForUse())
		return "";

	return (addFileProtocol ? "file:" : "") + (_moduleData != nullptr	?
				_moduleData->qmlFilePath()	:
				(_dynamicModule ? Dirs::resourcesDir() + "/" + module() + "/qml/"  + qml() : ""));
}

bool Analysis::isColumnFreeOrMine(const QString & columnName) const
{
	//Which dataset would "free" even refer to? Refuse rather than answer about the wrong one.
	if (multiDataSetAware()) { _noSingleDataSet("isColumnFreeOrMine"); return false; }

	//An analysis without a filter/dataset is not "mine": treat every column as free.
	if(!_filter || !_filter->data())
		return true;

	Column * col = _filter->data()->column(columnName);
	
	return !col || col->analysisId() == id();
}


