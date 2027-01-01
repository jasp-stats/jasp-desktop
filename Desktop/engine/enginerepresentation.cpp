#include "utilities/messageforwarder.h"
#include "utilities/enginesandbox.h"
#include "enginerepresentation.h"
#include "gui/preferencesmodel.h"
#include "data/datasetpackage.h"
#include "qutils.h"
#include "utils.h"
#include "log.h"

namespace
{
// stamp the transient `referencedFilterIds` sidecar (the desktop's scan of the
//run's code) onto a filter/compute request json. The engine consumes it for slice
//materialization and strips it before anything reaches R (the provenance doctrine); for legacy requests
//the set is empty and no member is written at all, keeping the json byte-identical.
void stampReferencedFilterIds(Json::Value & json, const std::set<int> & referencedFilterIds)
{
	if(!referencedFilterIds.empty())
		for(const int filterId : referencedFilterIds)
			json["referencedFilterIds"].append(filterId);
}
}

EngineRepresentation::EngineRepresentation(size_t channelNumber, QProcess * slaveProcess, QObject * parent)
	: QObject(parent), _channelNumber(channelNumber)
{
	setSlaveProcess(slaveProcess);
}


void EngineRepresentation::setSlaveProcess(QProcess * slaveProcess)
{
	Log::log() << "Setting new engine process to engineRepresentation Engine #" << _channelNumber << std::endl;

	_slaveCrashed = false;
	_slaveProcess = slaveProcess;
	_slaveProcess->setParent(this);

	_slaveFinishedConnection = connect(_slaveProcess, QOverload<int, QProcess::ExitStatus>::of(&QProcess::finished),	this, &EngineRepresentation::processFinished);
}

void EngineRepresentation::killProcess()
{
	if(_slaveProcess && _slaveProcess->state() == QProcess::ProcessState::Running)
	{
		try { _slaveProcess->terminate(); } catch (...) {}
		try { _slaveProcess->kill(); } catch (...) {}
	}

	if(_slaveProcess)
	{
		EngineSandbox::releaseScratchForProcess(_slaveProcess);
		_slaveProcess->setParent(nullptr);
		_slaveProcess->deleteLater();
		_slaveProcess = nullptr;
	}
}

bool EngineRepresentation::jaspEngineExited()
{
	if(!_slaveProcess)
		return false;

	//waitForFinished() would emit finished right away, running processFinished() and handleEngineCrash() inside our caller.
	//So we block the process' signals and leave handling the exit to the caller.
	QSignalBlocker blockSignals(_slaveProcess);

	if(!_slaveProcess->waitForFinished(0))
		return false;

	Log::log() << "Engine #" << _channelNumber << " exited while in state '" << _engineState << "' " << (_slaveProcess->exitStatus() == QProcess::ExitStatus::CrashExit ? "crashing" : "normally") << " and with exitCode " << _slaveProcess->exitCode() << "!" << std::endl;

	return true;
}

EngineRepresentation::~EngineRepresentation()
{
	Log::log() << "~EngineRepresentation() Engine #" << _channelNumber << std::endl;

	killProcess();
}

void EngineRepresentation::cleanUpAfterClose(bool forgetAnalyses)
{
	disconnect(_analysisInProgressStatusConnection); //Just in case

	Analysis * runMeLater = nullptr;
	if(!forgetAnalyses && _analysisAborted && (_analysisAborted->isAborted() || _analysisAborted->isAborting()))
		runMeLater = _analysisAborted;

	_analysisInProgress = nullptr;
	_analysisAborted	= nullptr;
	_idRemovedAnalysis	= -1;
	_lastRequestId		= -1;
	_abortTime			= -1;
	_pauseRequested		= false;
	_stopRequested		= false;
	_slaveCrashed		= false;
	_settingsChanged	= true;
	_abortAndRestart	= false;
	_lastCompColName	= "???";
	_lastCompColDataSet	= -1;


	//The R Commander's module is chosen in its window and never registered with EngineSync, so keep it when
	//the engine restarts (after a crash for instance): EngineSync::process loads it again once the engine is idle.
	if(!runsRCmd())
	{
		if(_dynModName != "")
			emit unregisterForModule(this, _dynModName);

		_dynModName		= "";
	}

	_moduleLoaded		= false;

	if(runMeLater)
		runMeLater->run();
}

void EngineRepresentation::sendString(const Json::Value & json)
{
#ifdef PRINT_ENGINE_MESSAGES
	Json::Value printData = json;
	if (printData.isObject() && printData.isMember("GITHUB_PAT"))
		printData["GITHUB_PAT"] = "********";
	
	Log::log() << "sending to jaspEngine: " << printData << "\n" << std::endl;
#endif
	//A string goes out as is, like Engine::sendString does: sendString("") must clear the channel with an empty message,
	//as toStyledString() would turn it into the json string "" that a freshly started engine reads as a request.
	_sendCount++;
	_resumedSinceSent = 0;
	_askedAgain = false;
	//NB: json may be a plain string (sendString("") clears the channel) or any other non-object;
	//isMember() on a non-object throws Json::LogicError, and an exception from here escapes into
	//EngineSync's timer slot (Application::notify -> fatalError -> wedge in headless mode).
	std::string typeDesc;
	if (json.isObject())
		typeDesc = json.isMember("typeRequest") ? json["typeRequest"].asString() : "<object w/o typeRequest>";
	else if (json.isString())
		typeDesc = "\"" + json.asString() + "\" (raw)";
	else
		typeDesc = "<non-object>";
	Log::log() << "ENGSTATE: engine #" << channelNumber() << " send #" << _sendCount << " typeRequest=" << typeDesc << std::endl;
	channel()->send(json.isString() ? json.asString() : json.toStyledString());
}

void EngineRepresentation::resend()
{
	Log::log() << "ENGSTATE: engine #" << channelNumber() << " resend() of last sent message" << std::endl;
	channel()->resend();
}



void EngineRepresentation::processFinished(int exitCode, QProcess::ExitStatus exitStatus)
{
	Log::log() << "Engine # " << channelNumber() << " finished while in state '" << _engineState << "' " << (exitStatus == QProcess::ExitStatus::NormalExit || stopped() ? "normally" : "crashing") << " and with exitCode " << exitCode << "!" << std::endl;

	if(_slaveProcess)
	{
		EngineSandbox::releaseScratchForProcess(_slaveProcess);
		_slaveProcess->deleteLater();
	}
	_slaveProcess = nullptr;
	_slaveCrashed = exitStatus == QProcess::ExitStatus::CrashExit && !(stopped() || killed());

	handleEngineCrash();
}

void EngineRepresentation::handleEngineCrash()
{
	Log::log() << "EngineRepresentation::handleEngineCrash():\n" << currentStateForDebug() << std::endl;

	switch(_engineState)
	{

	case engineState::analysis:
		if(_analysisInProgress)
		{
			_analysisInProgress->setErrorInResults(fq(tr("The engine crashed while trying to run this analysis...")));
			clearAnalysisInProgress();
		}
		break;

	case engineState::filter:
		//No filter-specific message: runtime filter errors are persisted by the engine and surface
		//through the DB revision round-trip (Filter::checkForUpdates -> dbLoadResultAndError), and the
		//generic engine-crash UI already informs the user here.
		break;

	case engineState::computeColumn:
		{
			DataSet * dataSet = Workspace::singleton()->dataSetById(_lastCompColDataSet);
			Column  * column  = dataSet ? dataSet->column(_lastCompColName) : nullptr;
			
			if(column)
				column->setError(fq(tr("The engine crashed while trying to compute this column...")));
		}
		break;

	case engineState::computeDataSet:
		{
			DataSet * dataSet = Workspace::singleton()->dataSetById(_lastCompDataSetId);
			
			if(dataSet)
				dataSet->setError(fq(tr("The engine crashed while trying to compute this dataset...")));
		}
		break;

	case engineState::rCode:
		emit rCodeReturned(tr("The engine crashed while trying to run rscript..."), _lastRequestId, true);
		break;

	case engineState::logCfg:
		//So if the engine crashes on log config change request then we can still continue because it will also get the proper settings on startup.
		//And if it is still broken then we will simply see a crash screen then...
		break;

	case engineState::idle:
	{
		//Per-engine counter (it used to be a function-local static, shared by every
		//engine for the whole app-lifetime, never reset): tolerate a couple of crashes,
		//because the engine might have died right after completing an analysis (e.g. via
		//.crashPlease()). Beyond the limit the fallthrough used to land in the
		//stopped/stopRequested cases below, which just return: no restart, no
		//engineTerminated - the channel stayed dead for the rest of the session.
		if(_idleCrashes++ < 3)
			break;
	}

	case engineState::stopped:
	case engineState::stopRequested:
		//It will be resumed manually
		Log::log() << "Engine #" << channelNumber() << " crashed too often in state " << engineStateToString(_engineState) << "; emitting engineTerminated so the user can act." << std::endl;
		emit engineTerminated();
		return;

	case engineState::killed:
		return; //It will be resumed by EngineSync::restartKilledEngines()

	default: //If not one of the above then let the engine crash and burn (https://www.youtube.com/watch?v=UtUpXPiSJEg)
		Log::log() << "emit  engineTerminated();" << std::endl;
		emit engineTerminated();
		return;
	}

	try {
		std::string tmp;
		channel()->receive(tmp, 50);
	} catch (...) {}
	setState(engineState::initializing);

	emit requestEngineRestartAfterCrash(this); //Only for actual crashes
}

void EngineRepresentation::clearAnalysisInProgress()
{
	Log::log() << "ENGSTATE: engine #" << channelNumber() << " clearAnalysisInProgress (analysis="
			   << (_analysisInProgress ? std::to_string(_analysisInProgress->id()) + ":" + Analysis::statusToString(_analysisInProgress->status()) : "none")
			   << ", aborted=" << (_analysisAborted ? std::to_string(_analysisAborted->id()) : "none")
			   << ", while state=" << engineStateToString(_engineState) << ")" << std::endl;

	disconnect(_analysisInProgressStatusConnection);
	_analysisInProgress = nullptr;
	setState(engineState::idle);

	//The engine just demonstrably finished an analysis: it works, so the tolerance for
	//transient idle-crashes (see handleEngineCrash) is restored.
	_idleCrashes = 0;
}

void EngineRepresentation::setAnalysisInProgress(Analysis* analysis)
{
	if(_engineState == engineState::analysis)
	{
		if(_analysisInProgress == analysis)
			return; //we are already busy with this analysis so everything is fine
		else
			throw std::runtime_error("Engine " + std::to_string(channel()->channelNumber()) + " is running another analysis. Yet you are trying to set an analysis in progress on it..");
	}

	if(_engineState != engineState::idle)
		throw std::runtime_error("Engine " + std::to_string(channel()->channelNumber()) + " is not idle! Yet you are trying to set an analysis in progress on it..");

	if(_dynModName	!= analysis->dynamicModule()->name())
		throw std::runtime_error("Engine " + std::to_string(channel()->channelNumber()) + " is assigned to module '" + _dynModName + "'! Yet you are trying to set an analysis from '" + analysis->dynamicModule()->name() + "' in progress on it..");

	_analysisInProgress = analysis;

	setState(engineState::analysis, "dispatch analysis #" + std::to_string(analysis->id()) + " rev " + std::to_string(analysis->revision()));

	_analysisInProgressStatusConnection = connect(_analysisInProgress, &Analysis::statusChanged, this, &EngineRepresentation::analysisStatusChanged);

}

void EngineRepresentation::setDynamicModule(const std::string & name)
{
	if(!_runsAnalysis)
		throw std::runtime_error("Cannot register engine " + std::to_string(channelNumber()) + " for dynamic module '" + name + "' to engine not meant for analyses!");

	_dynModName		= name;
	_moduleLoaded	= false;

	emit moduleChanged();
}

void EngineRepresentation::moduleLoad()
{
	if(_dynModName == "" || moduleLoaded() || moduleLoading())
		return;


	if(!idle())
		return;

	runModuleLoadRequestOnProcess(DynamicModules::dynMods()->dynamicModule(_dynModName)->requestJsonForPackageLoadingRequest());
}

void EngineRepresentation::processReplies()
{
	if(!channel())
	{
		Log::log() << "EngineRepresentation::processReplies() for engine #" << channelNumber() << " called but no channel available." << std::endl;
		return;
	}

	if(!_slaveProcess)
		return; //No point in receiving replies from an engine that isn't running is there?

	if(_engineState == engineState::idle)
	{

		if		(_stopRequested)	sendStopEngine();
		else if	(_pauseRequested)	sendPauseEngine();

		if(_idleStartSecs < 0)
		{
			_idleStartSecs = Utils::currentSeconds();
			Log::log() << "ENGSTATE: engine #" << channelNumber() << " idle-gate ENTERS, channel no longer read (stopRequested=" << _stopRequested
					   << ", pauseRequested=" << _pauseRequested
					   << ", analysis=" << (_analysisInProgress ? std::to_string(_analysisInProgress->id()) + ":" + Analysis::statusToString(_analysisInProgress->status()) : "none")
					   << ", aborted=" << (_analysisAborted ? std::to_string(_analysisAborted->id()) : "none")
					   << ", idRemoved=" << _idRemovedAnalysis << ")" << std::endl;
		}

		return;
	}

	_idleStartSecs = -1;

	std::string data;

	if (channel()->receive(data))
	{
#ifdef PRINT_ENGINE_MESSAGES
		{
			const int _maxDataChars = 300;//I do not want to keep scrolling forever all the time...
			if(data != "")	Log::log() << "message received from engine #" << channelNumber() << ": " << (data.size() < _maxDataChars ? data : data.substr(0, _maxDataChars)) + "..." << std::endl;
			else			Log::log() << "Engine #" << channelNumber() << " cleared its send-buffer." << std::endl;
		}
#endif

		if(data == "")
			return;

		Json::Value json;
		bool		jsonIsOK		= false,
					jsonMakesSense	= false;
		std::string jsonParseError;

		try
		{
			Json::Reader reader;
			jsonIsOK = reader.parse(data, json);

			jsonParseError = reader.getFormattedErrorMessages();

			jsonMakesSense = jsonIsOK && (json.get("typeRequest", Json::nullValue).isString() || _engineState == engineState::analysis);
		}
		catch(std::exception & e)
		{
			Log::log() << "Parsing/checking json had exception: " << e.what() << std::endl;
		}

		//A reply that cannot be parsed, an unknown typeRequest or a handler that throws must
		//never escape into the Qt event loop: EngineSync::process() (and the stop/pause/
		//resume busy-loops) call this with no try/catch anywhere up the call chain, so a
		//single malformed message would abort the whole application - with unsaved user
		//work. The offending message is dropped instead: the engine heartbeat and the
		//abort-kill-timers recover a genuinely dead engine, and the mailbox is latest-wins,
		//so the next receive() starts from a fresh message.
		try
		{
			if(!jsonIsOK)
			{
				Log::log() << "Malformed reply from engine in state " << _engineState << ": '" << data << "', problem was: '" << jsonParseError << "'" << std::endl;
				return;
			}

			if(!jsonMakesSense)
			{
				Log::log() << "Json doesnt make sense?" << std::endl;
			}

			engineState typeRequest = engineStateFromString(json.get("typeRequest", "analysis").asString());

			Log::log() << "ENGSTATE: engine #" << channelNumber() << " recv " << engineStateToString(typeRequest)
					   << " while " << engineStateToString(_engineState)
					   << " (analysis=" << (_analysisInProgress ? std::to_string(_analysisInProgress->id()) + ":" + Analysis::statusToString(_analysisInProgress->status()) : "none")
					   << ", aborted=" << (_analysisAborted ? std::to_string(_analysisAborted->id()) : "none")
					   << ", idRemoved=" << _idRemovedAnalysis << ")" << std::endl;

			if(_engineState == engineState::initializing)
			{
				Log::log() << "Engine #" << channelNumber() << " still initializing and got " + engineStateToString(typeRequest) << std::endl;

				if(typeRequest == engineState::resuming)
					_engineState = engineState::idle;
			}
			else
				switch(typeRequest)
				{
				case engineState::filter:				processFilterReply(json);			break;
				case engineState::filterByName:			processFilterByNameReply(json);		break;
				case engineState::rCode:				processRCodeReply(json);			break;
				case engineState::analysis:				processAnalysisReply(json);			break;
				case engineState::computeColumn:		processComputeColumnReply(json);	break;
				case engineState::computeDataSet:		processComputeDataSetReply(json);	break;
				case engineState::paused:				processEnginePausedReply();			break;
				case engineState::resuming:				processEngineResumedReply(json);	break;
				case engineState::stopped:				processEngineStoppedReply();		break;
				case engineState::moduleUninstallRequest:
				case engineState::moduleInstallRequest:
				case engineState::moduleLoadRequest:	processModuleRequestReply(json);	break;
				case engineState::logCfg:				processLogCfgReply();				break;
				case engineState::settings:				processSettingsReply();				break;
				case engineState::loadingData:			processLoadingDataReply(json);			break;
				default:								throw std::logic_error("If you define/send-from-engine new engineStates ("+engineStateToString(typeRequest)+") you should add them to the switch in EngineRepresentation::processReplies()!");
				}
		}
		catch(std::exception & e)
		{
			Log::log() << "Engine #" << channelNumber() << " threw while handling a reply in state " << _engineState << " (" << e.what() << "); dropping the message and carrying on." << std::endl;
		}
		catch(...)
		{
			Log::log() << "Engine #" << channelNumber() << " threw a non-std exception while handling a reply in state " << _engineState << "; dropping the message and carrying on." << std::endl;
		}
	}
	else if(_engineState == engineState::initializing && !_stopRequested)
		resumeEngine();


	if(!_stopRequested && _analysisAborted && _analysisInProgress && _abortTime >= 0 && _abortTime + ENGINE_KILLTIME < Utils::currentMillis()) //We wait a second or two before we kill the engine if it does not want to abort.
	{
		if(jaspEngineStillRunning())
			killEngine();

		restartAbortedAnalysis();
	}
}

void EngineRepresentation::runScriptOnProcess(RFilterStore * filterStore)
{
	Json::Value json = Json::Value(Json::objectValue);

	setState(engineState::filter);

	json["typeRequest"]		= engineStateToString(_engineState);
	json["generatedFilter"] = filterStore->generatedfilter.toStdString();
	json["requestId"]		= filterStore->requestId;
	json["dataSetId"]		= filterStore->dataSetId;

	_lastRequestId			= filterStore->requestId;

	QString dataFilter = filterStore->script == "" ? "generatedFilter" : filterStore->script;
	json["filter"] = dataFilter.toStdString();

	stampReferencedFilterIds(json, filterStore->referencedFilterIds);

	Log::log() << "sending filter with requestID " << filterStore->requestId << " to engine" << std::endl;

	sendString(json);
}

void EngineRepresentation::runScriptOnProcess(RFilterByNameStore *filterStore)
{
	Json::Value json = Json::Value(Json::objectValue);

	setState(engineState::filterByName);

	json["typeRequest"]		= engineStateToString(_engineState);
	json["name"]			= filterStore->name.toStdString();
	json["dataSetId"]		= filterStore->dataSetId;
	json["requestId"]		= filterStore->requestId;

	stampReferencedFilterIds(json, filterStore->referencedFilterIds);

	//Remember which request we sent out: replies for superseded requests (a newer
	//input change queued another run while this one was in flight) must be dropped,
	//otherwise they would be treated as the freshest result of the filter.
	_lastFilterByNameRequestId = filterStore->requestId;

	sendString(json);
}

void EngineRepresentation::processFilterReply(Json::Value & json)
{
	checkIfExpectedReplyType(engineState::filter);
	setState(engineState::idle);

#ifdef PRINT_ENGINE_MESSAGES
			Log::log() << "msg is filter reply" << std::endl;
#endif

	int requestId = json.get("requestId", -1).asInt();

	//Ignore stale replies (from a request that has since been superseded): only the reply for the
	//most recently dispatched filter may update the filter state.
	if(requestId != _lastRequestId)
		return;

	//Emit filterDone unconditionally so the scheduler always resets _filterRunning, even when the
	//engine signalled a failed filter run through the "error" field (otherwise a failed filter would
	//wedge the engine scheduler forever). The error itself is persisted by the engine in the filter's
	//DB row and surfaces to the UI through the normal checkForUpdates round-trip below.
	emit filterDone(requestId);

	Workspace::singleton()->checkForUpdates();
}

void EngineRepresentation::processFilterByNameReply(Json::Value &json)
{
	checkIfExpectedReplyType(engineState::filterByName);

	setState(engineState::idle);

#ifdef PRINT_ENGINE_MESSAGES
	Log::log() << "msg is filter by name reply" << std::endl;
#endif

	std::string name	= json.get("name",			"???").asString(),
				error	= json.get("errorMessage", "").asString();
	int			dataSet = json.get("dataSetId", -1).asInt();
	int			requestId = json.get("requestId", -1).asInt();

	//Drop stale replies: only the reply for the most recently dispatched filterByName may
	//update filter results / clear the stale flag. When either side is -1 we cannot match
	//(mixed old-engine/desktop builds) so we let it through as before.
	if(_lastFilterByNameRequestId != -1 && requestId != -1 && requestId != _lastFilterByNameRequestId)
	{
		Log::log() << "Dropping stale filterByName reply for '" << name << "' (requestId " << requestId << " != " << _lastFilterByNameRequestId << ")" << std::endl;
		return;
	}

	Workspace::singleton()->checkForUpdates();
	emit filterByNameDone(dataSet, tq(name), tq(error));
}

void EngineRepresentation::runScriptOnProcess(const QString & rCmdCode, bool columnsByName)
{
	RScriptStore * script = new RScriptStore(DataSetPackage::pkg()->dataSet() ? DataSetPackage::pkg()->dataSet()->id() : -1, -1, rCmdCode, "", engineState::rCode, false, true, columnsByName);

	runScriptOnProcess(script);

	delete script;
}

void EngineRepresentation::runScriptOnProcess(RScriptStore * scriptStore)
{
	switch(scriptStore->typeScript)
	{
	default:
	{
		Json::Value json = Json::Value(Json::objectValue);

		setState(engineState::rCode);

		json["typeRequest"]		= engineStateToString(_engineState);
		json["rCode"]			= scriptStore->script.toStdString();
		json["requestId"]		= scriptStore->requestId;
		json["useDataSetEnv"]	= scriptStore->useDataSetEnv;
		json["returnLog"]		= scriptStore->returnLog;
		json["dataSetId"]		= scriptStore->dataSetId;
		json["columnsByName"]	= scriptStore->columnsByName;

		_lastRequestId			= scriptStore->requestId;

		sendString(json);

		return;
	}

	case engineState::filter:			runScriptOnProcess(static_cast<RFilterStore*>(scriptStore));			return;
	case engineState::filterByName:		runScriptOnProcess(static_cast<RFilterByNameStore*>(scriptStore));		return;
	case engineState::computeColumn:	runScriptOnProcess(static_cast<RComputeColumnStore*>(scriptStore));		return;
	case engineState::computeDataSet:	runScriptOnProcess(static_cast<RComputeDataSetStore*>(scriptStore));	return;
	}
}


void EngineRepresentation::processRCodeReply(Json::Value & json)
{
	checkIfExpectedReplyType(engineState::rCode);

	setState(engineState::idle);

	std::string rCodeResult = json.get("rCodeResult", "").asString();
	std::string rCodeError	= json.get("rCodeError", "").asString();
	int requestId			= json.get("requestId", -1).asInt();
	bool hasError			= !rCodeError.empty();

	if (hasError) rCodeResult = rCodeError;

	if(!runsRCmd())			emit rCodeReturned(		tq(rCodeResult), requestId, hasError);
	else					emit rCodeReturnedLog(	tq(rCodeResult), hasError);

	Log::log() << "rCode reply for request (" << requestId << ") returned: " << rCodeResult << " with error: '" << json.get("rCodeError", "no error") << "'\n" <<  std::flush;
}


void EngineRepresentation::runScriptOnProcess(RComputeColumnStore * computeColumnStore)
{
	Json::Value json = Json::Value(Json::objectValue);

	setState(engineState::computeColumn);

	json["typeRequest"]		= engineStateToString(_engineState);
	json["columnName"]		= computeColumnStore->_columnName.toStdString();
	json["computeCode"]		= computeColumnStore->script.toStdString();
	json["columnType"]		= columnTypeToString(computeColumnStore->_columnType);
	json["dataSetId"]		= computeColumnStore->dataSetId;

	stampReferencedFilterIds(json, computeColumnStore->referencedFilterIds);

	_lastCompColName		= json["columnName"].asString();
	_lastCompColDataSet		= computeColumnStore->dataSetId;

	sendString(json);
}


void EngineRepresentation::processComputeColumnReply(Json::Value & json)
{
	checkIfExpectedReplyType(engineState::computeColumn);

	setState(engineState::idle);

	if(_askedAgain && json["result"] == "FALSE")
		json["result"] = "TRUE"; //No changes the second time, but the lost reply may have told about some

	std::string columnName	= json.get("columnName", "").asString();
	std::string warning		= json.get("error", "").asString();
	std::string result		= json.get("result", "").asString();

	//The engine reports success as the stringified R logical "TRUE"; anything else (explicit "fail",
	//or "FALSE" from a failed .setColumnData* without an R error) is a failure, so surface a non-empty
	//warning so the coordinator leaves the column invalidated instead of silently validating it.
	bool dataChanged = result == "TRUE";
	if(!dataChanged && warning.empty())
		warning = "The computed column could not be produced by the engine.";

	emit computeColumnSucceeded(_lastCompColDataSet, tq(columnName), tq(warning), dataChanged);
	emit checkDataSetForUpdates();
}

void EngineRepresentation::runScriptOnProcess(RComputeDataSetStore * computeDataSetStore)
{
	Json::Value json = Json::Value(Json::objectValue);

	setState(engineState::computeDataSet);

	json["typeRequest"]				= engineStateToString(_engineState);
	json["computeCode"]				= computeDataSetStore->script.toStdString();
	json["dataSetId"]				= computeDataSetStore->dataSetId;
	json["defaultInputFilterId"]	= computeDataSetStore->_defaultInputFilterId;

	stampReferencedFilterIds(json, computeDataSetStore->referencedFilterIds);

	_lastCompDataSetId				= computeDataSetStore->dataSetId;

	sendString(json);
}

void EngineRepresentation::processComputeDataSetReply(Json::Value & json)
{
	checkIfExpectedReplyType(engineState::computeDataSet);

	setState(engineState::idle);

	std::string warning		= json.get("error", "").asString();
	std::string result		= json.get("result", "").asString();

	//The engine reports success as the stringified R logical "TRUE"; anything else (explicit "fail",
	//or "FALSE" from a failed .setDataSet without an R error) is a failure, so surface a non-empty
	//warning so the coordinator leaves the dataset invalidated instead of silently validating it.
	bool dataChanged = result == "TRUE";
	if(!dataChanged && warning.empty())
		warning = "The computed dataset could not be produced by the engine.";

	emit computeDataSetSucceeded(_lastCompDataSetId, tq(warning), dataChanged);
	emit checkDataSetForUpdates();
}

void EngineRepresentation::runAnalysisOnProcess(Analysis *analysis)
{
#ifdef PRINT_ENGINE_MESSAGES
	Log::log() << "send request for analysis-id #" << analysis->id() << " to jaspEngine on channel #" << channelNumber() << std::endl;
#endif

	setAnalysisInProgress(analysis);

	Json::Value json(analysis->createAnalysisRequestJson());

#ifdef PRINT_ENGINE_MESSAGES
	Log::log() << "sending: " << json.toStyledString() << std::endl;
#endif

	sendString(json);

}

void EngineRepresentation::analysisRemoved(Analysis * analysis)
{
//	Log::log() << "Analysis removed" << " it was " << (_analysisAborted == analysis ? "" : " not " ) << "_analysisAborted" << std::endl;
	if(_analysisAborted == analysis)
		_analysisAborted = nullptr;

	if(_engineState != engineState::analysis || _analysisInProgress != analysis)
		return;

	_idRemovedAnalysis = analysis->id();
	abortAnalysisInProgress(false);
	_analysisInProgress = nullptr; //Because it will be deleted!
	disconnect(_analysisInProgressStatusConnection);
	//But we keep the engineState at analysis to make sure another analysis won't try to run until the aborted one gets the message!
}

void EngineRepresentation::processAnalysisReply(Json::Value & json)
{
#ifdef PRINT_ENGINE_MESSAGES
	Log::log() << "Analysis reply: " << json.toStyledString() << std::endl;
#endif

	if(_engineState == engineState::paused || _engineState == engineState::resuming || _engineState == engineState::idle)
	{
		Log::log() << "Do not process analysis reply because engineState is paused, resuming or idle" << std::endl;
		return;
	}

	if(_engineState != engineState::analysis)
	{
		Log::log() << "The engineState is not analysis!!!" << std::endl;
		return;
	}

	int id						= json.get("id",		-1).asInt();
	int revision				= json.get("revision",	-1).asInt();
	
	Json::Value progress		= json.get("progress",	Json::nullValue);
	Json::Value results			= json.get("results",	Json::nullValue);

	analysisResultStatus status	= analysisResultStatusFromString(json.get("status", "???").asString());

	if(_analysisInProgress == nullptr && id == _idRemovedAnalysis)
	{
		Log::log() << "Reply was for an analysis that was removed, we now check if it was done or not, the resultstatus was: " << analysisResultStatusToString(status) << std::endl;
		switch(status)
		{
		case analysisResultStatus::changed:
		case analysisResultStatus::complete:
		case analysisResultStatus::fatalError:
		case analysisResultStatus::validationError:
		case analysisResultStatus::aborted:
			setState(engineState::idle);
			_idRemovedAnalysis	= -1;

			//If an analysis really was just removed we probably don't care about _analysisAborted
			_analysisAborted = nullptr;

			Log::log() << "Analysis got the message and we now reset the engineStatus to idle!" << std::endl;
			break;

		default:
			Log::log() << "Analysis ignores the abort it got and keeps going..." << std::endl;
			break;
		}
		return;
	}

	Analysis *analysis			= _analysisInProgress;

	//Stale reply for an analysis we no longer track (e.g. removed earlier, whose
	//_idRemovedAnalysis bookkeeping was already cleared): _analysisInProgress is null
	//here and dereferencing it used to be a null-pointer crash.
	if (!analysis)
	{
		Log::log() << "Analysis reply (id " << id << ") arrived but nothing is in progress and it is not the tracked removed analysis; ignoring it." << std::endl;
		return;
	}

	if (analysis->id() != id || analysis->revision() < revision)
		throw std::runtime_error("Received results for wrong analysis!");

	if(analysis->revision() > revision && status != analysisResultStatus::imagesRewritten) //imagesRewritten always has revision 0
	{
		Log::log() << "Analysis reply was for an older revision (" << revision << ") than the one currently requested (" << analysis->revision() << "), so it can be ignored.\n";
		Log::log() << "Current status of analysis is: " << analysis->statusQ() << std::endl;

		if(_pauseRequested || _analysisAborted == analysis)
		{
			Log::log() << "A pause was requested or some setting changed, so the analysis was aborted." << std::endl;
			clearAnalysisInProgress();
		}
		else if(analysis->isEmpty())
		{
			//The revision was bumped desktop-side (re-run requested) while state was still
			//analysis, so the newer request could not be dispatched yet and the engine was
			//still working on the older one. The engine has now finished that older request
			//(it just replied) and is idle: if we keep the in-progress bookkeeping here the
			//scheduler can never dispatch the newer revision (willProcessAnalysis requires
			//idle()) and the pair strands in state=analysis with an Empty tracked analysis,
			//from where handleRunningAnalysisStatusChanges can only fire aborts (which, for
			//an engine that is idle, used to go unanswered and degenerate into the
			//kill+restart loop). Clearing returns the engine to idle so the newer revision
			//is dispatched normally.
			Log::log() << "Tracked analysis is Empty (revision bumped while undispatchable) and the engine finished the older request: clearing in-progress bookkeeping so the newer revision can be dispatched." << std::endl;
			clearAnalysisInProgress();
		}

		return;
	}

	Log::log() << "Resultstatus of analysis was " << analysisResultStatusToString(status) << " and it will now be processed." << std::endl;

	switch(status)
	{
	case analysisResultStatus::imageSaved:
		if (results.get("error", false).asBool())
		{
			MessageForwarder::showWarning(tr("Error saving plot"), tr("Unfortunately the plot could not be saved.\n\nError message:\n%1\n\nIf the problem persists, please report the message above at: https://jasp-stats.org/bug-reports").arg(tq(results.get("errorMessage", "").asString())));
			analysis->setStatus(Analysis::Complete);
		}
		else
			analysis->imageSaved(results);
		clearAnalysisInProgress();
		break;


	case analysisResultStatus::imageEdited:

		if (results.get("error", false).asBool())
		{
			if (results.get("resized", false).asBool())
				MessageForwarder::showWarning(tr("Error resizing plot"), tr("Unfortunately the plot could not be resized.\n\nError message:\n%1\n\nIf the problem persists, please report the message above at: https://jasp-stats.org/bug-reports").arg(tq(results.get("errorMessage", "").asString())));
			else // plot editing
				MessageForwarder::showWarning(tr("Error editing plot"), tr("Unfortunately the plot could not be edited.\n\nError message:\n%1\n\nIf the problem persists, please report the message above at: https://jasp-stats.org/bug-reports").arg(tq(results.get("errorMessage", "").asString())));
		}
		analysis->imageEdited(results); // if an error occurs js needs to resize the plot back to the old size
		emit plotEditorRefresh();

		clearAnalysisInProgress();
		break;

	case analysisResultStatus::imagesRewritten:
		analysis->imagesRewritten(results);
		clearAnalysisInProgress();
		break;

	case analysisResultStatus::validationError:
	case analysisResultStatus::fatalError:
	case analysisResultStatus::complete:
		analysis->setResults(results, status);
		clearAnalysisInProgress();
		checkForComputedColumns(analysis->dataSet(), results);
		emit checkDataSetForUpdates(); //Maybe the analysis wrote some stuff?

		break;

	case analysisResultStatus::running:
		if(!(analysis->isRunningImg()))
			analysis->setResults(results, status, progress);
		break;

	case analysisResultStatus::aborted:
		//The engine acknowledged our abort: just clear the in-progress bookkeeping
		//(and go back to scheduling). The analysis is already in the state the desktop
		//gave it (Empty/Aborted/removed), so its results must not be touched here.
		//Before the engine sent this ack, every abort ended in the ENGINE_KILLTIME
		//kill+restart cycle.
		clearAnalysisInProgress();
		break;

	default:
		analysis->setResults(results, status, progress);
		break;
	}
}

void EngineRepresentation::checkForComputedColumns(DataSet * dataSet, const Json::Value & results)
{
	if(!dataSet)
		return;

	if(results.isArray())
	{
		for(const Json::Value & row : results)
			checkForComputedColumns(dataSet, row);
	}
	else if(results.isObject())
	{
		auto members = results.getMemberNames();
		std::set<std::string> memberset(members.begin(), members.end());

		if(memberset.count("columnName") > 0 && memberset.count("columnType") > 0 && memberset.count("dataChanged") > 0)
		{
			//An analysis reported that it (re)wrote one or more computed columns; treat that like a
			//successful compute: pick the values back up from the DB, validate the column and let the
			//columns depending on it proceed.
			std::string		columnName	= results["columnName"].asString();
			//A type-only rewrite (e.g. ordinal -> nominal) must still propagate to dependents even
			//when the values themselves are identical, so typeChanged counts as a change too.
			bool			dataChanged	= results["dataChanged"].asBool() || results.get("typeChanged", Json::Value(false)).asBool();

			//The analysis reports the encoded column name; translate it to the real one. Decoding is
			//context-free: the global table answers for every live filter of every
			//loaded dataset (and extras), unknown tokens stay raw.
			std::string	decoded = ColumnEncoder::decode(columnName);

			//The R side is responsible for deleting the DB row (and bumping revision) when a column is
			//removed, and for bumping revision when its type changes. checkDataSetForUpdates() below then
			//picks both up from the shared database, so no explicit removed/typeChanged event is needed.
			if(dataSet->column(decoded))
				Workspace::singleton()->computedColumnSucceeded(dataSet->id(), tq(decoded), "", dataChanged);

			emit checkDataSetForUpdates();
		}
		else
			for(const std::string & member : members)
				checkForComputedColumns(dataSet, results[member]);
	}
}

void EngineRepresentation::handleRunningAnalysisStatusChanges()
{
	if (_engineState != engineState::analysis || _idRemovedAnalysis >= 0)
		return;

	if(		(_analysisInProgress->isEmpty() || _analysisInProgress->isAborted() )
			&& _analysisAborted != _analysisInProgress)
		abortAnalysisInProgress(_analysisInProgress->isEmpty());
}

void EngineRepresentation::killEngine(bool beCareful)
{
	Log::log() << "Killing Engine #" << channelNumber() << std::endl; //" and " << (disconnectFinished ? "disconnecting" : "leaving attached") << " it's finished signal." << std::endl;

	if(beCareful && _analysisInProgress)
		abortAnalysisInProgress(true);

	setState(engineState::killed);

	if(_slaveProcess)
	{
		//Always disconnect finished because if the engine is to be killed by JASP jasp should not show a "crashed" msgbox
		//if(disconnectFinished)
			//We must make sure we do not get a popup, and while processFinished checks for "killed" or not it doesnt help that that needs the eventloop to be processed
			//I want pause and resume all engines to be done in a single function call without returning to the eventloop, so we just disconnect "finished" if we want to kill the engine.
		disconnect(_slaveProcess, QOverload<int, QProcess::ExitStatus>::of(&QProcess::finished),	this, &EngineRepresentation::processFinished);

		killProcess();
	}

	EngineRepresentation::processFinished();
}

void EngineRepresentation::stopEngine()
{
	Log::log() << "Engine #" << _channelNumber << " stopEngine(), _stopRequested will be set" << std::endl;
	_stopRequested = true;
}

void EngineRepresentation::shutEngineDown()
{
	if(!_slaveFinishedConnection || !_slaveProcess)
	{
		Log::log() << "Engine #" << _channelNumber << " shutEngineDown() requested, but connection is already severed so engine is probably already down." << std::endl;
		return;
	}

	Log::log() << "Engine #" << _channelNumber << " shutEngineDown()" << std::endl;

	if(_analysisInProgress)
	{
		Log::log() << "An analysis is running, so we abort it and wait for the response." << std::endl;
		abortAnalysisInProgress(true);	

		stopEngine();
		
		//Wait for the engine to get the message.
		while(_analysisAborted && _analysisInProgress && _abortTime + ENGINE_KILLTIME > Utils::currentMillis())
			processReplies();
		
		if(!killed() && !stopped())
			killEngine();
	}
	else
	{
		int64_t stopTime = Utils::currentMillis();
		stopEngine();
		
		while(!stopped() && stopTime + ENGINE_KILLTIME > Utils::currentMillis())
			processReplies();
		
		if(!stopped())
			killEngine();
	}
}

void EngineRepresentation::sendStopEngine()
{
	Json::Value json		= Json::Value(Json::objectValue);
	setState(engineState::stopRequested);
	json["typeRequest"]		= engineStateToString(_engineState);

	Log::log() << "informing engine #" << channelNumber() << " that it ought to stop" << std::endl;

	sendString(json);
}

void EngineRepresentation::restartEngine(QProcess * jaspEngineProcess)
{
	Log::log() << "informing engine #" << channelNumber() << " that it ought to restart" << std::endl;

	if(_slaveProcess != nullptr && _slaveProcess != jaspEngineProcess)
	{
		Log::log() << "Killing and deleting old engine process and replacing it with fresh one" << std::endl;

		if(jaspEngineStillRunning())
			shutEngineDown();

		killProcess();

		if(_engineState != engineState::killed && _engineState != engineState::stopped)
			Log::log() << "EngineRepresentation::restartEngine says: Engine already had jaspEngine process that is now replaced!" << std::endl;
	}

	sendString("");
	cleanUpAfterClose();
	setSlaveProcess(jaspEngineProcess);

	setState(engineState::initializing);
}

int64_t EngineRepresentation::idleFor() const
{
	return _idleStartSecs >= 0 ? Utils::currentSeconds() - _idleStartSecs : 0;
}

bool EngineRepresentation::isBored() const 
{ 
	
	return _idleStartSecs >= 0 && (_idleStartSecs + ENGINE_BORED_SHUTDOWN < Utils::currentSeconds());
}

bool EngineRepresentation::busyWithData() const
{
	switch(_engineState)
	{
	case engineState::analysis:
	case engineState::computeColumn:
	case engineState::computeDataSet:
	case engineState::filter:
	case engineState::rCode:
		return true;

	default:
		return false;
	}
}

void EngineRepresentation::pauseEngine(bool unloadData)
{
	if(initializing())
		return;
	
	_pauseRequested  = true;
	_pauseUnloadData = unloadData;
	abortAnalysisInProgress(true);
}

void EngineRepresentation::sendPauseEngine()
{
	Json::Value json		= Json::Value(Json::objectValue);
	setState(engineState::pauseRequested);
	json["typeRequest"]		= engineStateToString(_engineState);
	json["unloadData"]		= _pauseUnloadData;

	Log::log() << "informing engine #" << channelNumber() << " that it ought to pause for a bit" << std::endl;

	sendString(json);
}

void EngineRepresentation::resumeEngine(bool setResuming)
{
	
	if(!(_engineState == engineState::resuming || _engineState == engineState::idle) && _engineState != engineState::paused && _engineState != engineState::stopped && _engineState != engineState::initializing)
		throw unexpectedEngineReply("Attempt to resume engine #" + std::to_string(channelNumber()) + " made but it isn't paused, initializing or stopped");

	if(setResuming)
		setState(engineState::resuming);

	_pauseRequested			= false;
	Json::Value json		= Json::Value(Json::objectValue);
	json["typeRequest"]		= engineStateToString(engineState::resuming);

	addSettingsToJson(json);

	Log::log() << "informing engine #" << channelNumber() << " that it may resume." << std::endl;

	sendString(json);
}

void EngineRepresentation::processEnginePausedReply()
{
	Log::log() << "EngineRepresentation::processEnginePausedReply() for engine #" << channelNumber() << std::endl;
	checkIfExpectedReplyType(engineState::pauseRequested);

	setState(engineState::paused);
}

void EngineRepresentation::processEngineResumedReply(Json::Value & json)
{
	Log::log() << "EngineRepresentation::processEngineResumedReply() for engine #" << channelNumber() << std::endl;

	if(json.get("justReloadedData", false))
		_loadingProgress = 0.0;

	//An idle engine reloads the data now and then, and its messages about that stay unread as long as we are idle too.
	//So this is from before the engine got to our request, and the reply is still to come.
	//At most two can come before it, one that was not read yet and one of a reload that was busy. After more the reply itself got lost.
	if(waitsForReply())
	{
		if(++_resumedSinceSent <= 2)
			return;

		_resumedSinceSent = 0;

		//R code and modules are not asked for twice, as that could repeat something like an installation: those give up their reply and the engine goes on
		if(_engineState != engineState::rCode && _engineState != engineState::moduleInstallRequest && _engineState != engineState::moduleUninstallRequest && _engineState != engineState::moduleLoadRequest)
		{
			_askedAgain = true;
			resend();
			return;
		}
	}

	if(_engineState != engineState::resuming && _engineState != engineState::initializing && _engineState != engineState::loadingData && _engineState != engineState::idle)
	{
	//	throw unexpectedEngineReply("Received an unexpected engine #" + std::to_string(channelNumber()) + " resumed reply (current state is " + engineStateToString(_engineState) +")!");

		//A resumed reply means the engine (re)started and has NOTHING running. If we were
		//waiting for a genuinely running analysis, resend its (possibly lost) request.
		//But if the last message was an abort request (analysis aborting or removed),
		//resending it here used to create an endless loop: the engine acks the abort
		//(analysisResultStatus::aborted), yet that ack is overwritten in the single-slot
		//IPC mailbox by the engine's idle-reload messages before we read it, so we kept
		//resending aborts forever while the scheduler saw a never-idle engine and no
		//analysis was ever scheduled again.
		if(_analysisInProgress && (_analysisInProgress->status() == Analysis::Status::Running || _analysisInProgress->status() == Analysis::Status::RunningImg))
			resend();
		else
		{
			//The engine has no analysis in flight: recover to idle and let the scheduler
			//re-dispatch. If an analysis was removed while aborting, its bookkeeping can
			//be cleared too: the engine received the abort (and any ack it sent is moot).
			if(_analysisInProgress == nullptr && _idRemovedAnalysis >= 0)
			{
				_idRemovedAnalysis	= -1;
				_analysisAborted	= nullptr;
			}
			clearAnalysisInProgress();
			restartAbortedAnalysis();
		}
	}
	else
	{
		//The same guard the analysis-state branch above applies: the engine's periodic
		//background reload (beIdle re-sends loadingData/resumed pairs every 15s) can
		//overwrite an unanswered analysis reply in the single-slot mailbox and drag the
		//desktop state through loadingData. If an analysis is genuinely still waiting
		//for its results, its request must be resent - otherwise the blind
		//setState(idle) below enters the idle gate in processReplies(), which never
		//reads the channel again: the known wedge where the desktop re-sends the
		//dataset forever while the scheduler sees a never-idle engine.
		if(_analysisInProgress && (_analysisInProgress->status() == Analysis::Status::Running || _analysisInProgress->status() == Analysis::Status::RunningImg))
			resend();
		else
		{
			setState(engineState::idle);

			restartAbortedAnalysis();
		}
	}
}

void EngineRepresentation::processEngineStoppedReply()
{
	Log::log() << "EngineRepresentation::processEngineStoppedReply() for engine #" << channelNumber() << std::endl;
	//checkIfExpectedReplyType(engineState::stopRequested);

	setState(engineState::stopped);

	disconnect(_slaveFinishedConnection);
}


void EngineRepresentation::processLoadingDataReply(Json::Value & json)
{
	float progress = json.get("progress", 0.0).asFloat();
	if(std::abs(progress - _loadingProgress) > 0.001f)
	{
		_loadingProgress = progress;
		emit loadingProgressChanged();
	}

	//See processEngineResumedReply. The reply of an analysis or to a pause is only accepted in its own state.
	if(!waitsForReply() && _engineState != engineState::analysis && _engineState != engineState::pauseRequested)
		setState(engineState::loadingData);
}


void EngineRepresentation::runModuleInstallRequestOnProcess(Json::Value request)
{
	setState(engineState::moduleInstallRequest);
	request["typeRequest"]	= engineStateToString(_engineState);

	_requestModName	= request["moduleName"].asString();

	sendString(request);
}

void EngineRepresentation::runModuleUnInstallRequestOnProcess(Json::Value request)
{
	setState(engineState::moduleUninstallRequest);
	request["typeRequest"]	= engineStateToString(_engineState);

	_requestModName	= request["moduleName"].asString();

	sendString(request);
}

void EngineRepresentation::runModuleLoadRequestOnProcess(Json::Value request)
{
	_moduleLoaded = false;
	setState(engineState::moduleLoadRequest);
	request["typeRequest"]	= engineStateToString(_engineState);

	_requestModName	= request["moduleName"].asString();

	sendString(request);
}

void EngineRepresentation::processModuleRequestReply(Json::Value & json)
{
	checkIfExpectedReplyType(_engineState);

	setState(engineState::idle);

	moduleStatus moduleRequest	= moduleStatusFromString(json["moduleRequest"].asString());
	bool succes					= json["succes"].asBool();
	QString moduleName			= QString::fromStdString(json["moduleName"].asString());
	QString result				= QString::fromStdString(json["result"].asString());
	auto getError				= [&](){ return QString::fromStdString(json.get("error", "Unknown error").asString()); };

	if(_requestModName != fq(moduleName))
		throw std::runtime_error("Received answer for a module request, as expected, but from the wrong module... '" + _requestModName + "' was expected, but got '" + fq(moduleName) + "' instead.");
	_requestModName = "";

	switch(moduleRequest)
	{
	case moduleStatus::installNeeded:
		if(succes)	emit moduleInstallationSucceeded(result);
		else		emit moduleInstallationFailed(moduleName, getError());
		break;

	case moduleStatus::uninstallNeeded:
		if(succes)	emit moduleUninstallationSucceeded(result);
		else		emit moduleUninstallationFailed(moduleName, getError());
		break;

	case moduleStatus::loading:
		if(succes)	{ emit moduleLoadingSucceeded(moduleName, channelNumber());				_dynModName = fq(moduleName);		_moduleLoaded = true;	}
		else		{ emit moduleLoadingFailed(moduleName, getError(), channelNumber());	_dynModName = "";											}
		break;

	default:
		throw std::runtime_error("Unsupported module request reply to EngineRepresentation::processModuleRequestReply!");
	}

	// If the engine isn't loading then probably an error occured like "cannot open connection" and this is often solved by restarting the engine,
	// so unless someone figures out why the connections sometimes isnt there this is a reasonable workaround
	if(!succes && moduleRequest == moduleStatus::loading)
		emit stopAndDestroyEngine(this);

	if(moduleRequest == moduleStatus::installNeeded)
		emit stopModuleEngine(moduleName);
}

void EngineRepresentation::sendLogCfg()
{
	Log::log() << "EngineRepresentation::sendLogCfg()" << std::endl;

	if(_engineState != engineState::idle)
		throw std::runtime_error("EngineRepresentation::sendLogCfg() expects to be run from an idle engine.");

	setState(engineState::logCfg);
	Json::Value msg		= Log::createLogCfgMsg();
	msg["typeRequest"]	= engineStateToString(_engineState);

	sendString(msg);
}

void EngineRepresentation::processLogCfgReply()
{
	setState(engineState::idle);

	emit logCfgReplyReceived(this);
}

std::string EngineRepresentation::currentStateForDebug() const
{
	try {
		std::stringstream out;

		out << "**Engine # " << channelNumber() << "** process ";

		if(_slaveCrashed)		out << "*crashed*";
		else if(!_slaveProcess)	out << "*does not exist (anymore)*";
		else
			switch(_slaveProcess->state())
			{
			case QProcess::ProcessState::NotRunning:	out << " is *not running*";		break;
			case QProcess::ProcessState::Running:		out << " is *running*";			break;
			case QProcess::ProcessState::Starting:		out << " is *starting*";		break;
			}

		out << " and it's state is *" << engineStateToString(_engineState) << "*.";

		if(_engineState == engineState::analysis)
			try			{	out << " Analysis is " << (_analysisInProgress ? ("**" + _analysisInProgress->name() + "** with status *" + Analysis::statusToString(_analysisInProgress->status()) + "*") : "*???*") << ""; }
			catch(...)	{	out << " Something is wrong with the analysis..."; }

		return out.str();
	}
	catch (...)
	{
		return "EngineRepresentation::currentStateForDebug() didn't work...";
	}
}

void EngineRepresentation::abortAnalysisInProgress(bool restartAfterwards)
{
	if(_engineState == engineState::analysis && _analysisInProgress != nullptr)
	{
		Log::log() << "ENGSTATE: engine #" << channelNumber() << " ABORT dispatch for analysis #" << _analysisInProgress->id()
				   << " (status was " << Analysis::statusToString(_analysisInProgress->status()) << "), restartAfterwards=" << restartAfterwards << std::endl;

		if(_analysisInProgress->status() != Analysis::Status::Aborting && _analysisInProgress->status() != Analysis::Status::Aborted)
			_analysisInProgress->setStatus(Analysis::Status::Aborting);

		runAnalysisOnProcess(_analysisInProgress);

		_analysisAborted	= _analysisInProgress;
		_abortTime			= Utils::currentMillis(); //We'll give it some time to abort, so we need to remember when we gave the order.
		_abortAndRestart	= restartAfterwards;
	}
}

void EngineRepresentation::settingsChanged()
{
	Log::log() << "void EngineRepresentation::settingsChanged()" << std::endl;
	_settingsChanged = true;
	abortAnalysisInProgress(true);
}

void EngineRepresentation::setRunsAnalysis(bool runsAnalysis)
{
	if (_runsAnalysis == runsAnalysis)
		return;

	_runsAnalysis = runsAnalysis;
	emit runsAnalysisChanged(_runsAnalysis);
}

void EngineRepresentation::setRunsUtility(bool runsUtility)
{
	if (_runsUtility == runsUtility)
		return;

	_runsUtility = runsUtility;
	emit runsUtilityChanged(_runsUtility);
}

void EngineRepresentation::setRunsRCmd(bool runsRCmd)
{
	if (_runsRCmd == runsRCmd)
		return;

	_runsRCmd = runsRCmd;
	emit runsRCmdChanged(_runsRCmd);
}

void EngineRepresentation::sendSettings()
{
	Log::log() << "EngineRepresentation::sendSettings()" << std::endl;

	if(_engineState != engineState::idle)
		throw std::runtime_error("EngineRepresentation::sendSettings() expects to be run from an idle engine.");

	setState(engineState::settings);
	Json::Value msg			= Json::objectValue;
	msg["typeRequest"]		= engineStateToString(_engineState);
	addSettingsToJson(msg);
	sendString(msg);

	_settingsChanged = false;
}

void EngineRepresentation::addSettingsToJson(Json::Value & msg)
{
	if(!PreferencesModel::prefs()) //During testing only!
		return;
	
	msg["ppi"]					=	 PreferencesModel::prefs()->plotPPI();
	msg["developerMode"]		=	 PreferencesModel::prefs()->developerMode();
	msg["imageBackground"]		= fq(PreferencesModel::prefs()->plotBackground());
	msg["languageCode"]			= fq(PreferencesModel::prefs()->languageCode());
	msg["localeQt"]				= fq(PreferencesModel::prefs()->localeQt().bcp47Name());
	msg["use1000Seps"]			=	 PreferencesModel::prefs()->useThousandSeparators();
	msg["currencyCode"]			= fq(PreferencesModel::prefs()->currencyCode());
	msg["currencySymbol"]		= fq(PreferencesModel::prefs()->currencySymbol());
	// Only pass GITHUB_PAT to privileged engines (module install / R console); sandboxed engines must never receive credentials.
	if (_isPrivileged)
		msg["GITHUB_PAT"]		= fq(PreferencesModel::prefs()->githubPatResolved());
	msg["numDecimals"]			=	 PreferencesModel::prefs()->numDecimals();
	msg["fixedDecimals"]		=	 PreferencesModel::prefs()->fixedDecimals();
	msg["exactPValues"]			=	 PreferencesModel::prefs()->exactPValues();
	msg["normalizedNotation"]	=	 PreferencesModel::prefs()->normalizedNotation();
	msg["resultFont"]			= fq(PreferencesModel::prefs()->resultFont());
}

void EngineRepresentation::processSettingsReply()
{
	setState(engineState::idle);
	restartAbortedAnalysis();
}

void EngineRepresentation::restartAbortedAnalysis()
{
	if(_analysisAborted && _abortAndRestart)
		_analysisAborted->run();

	_analysisAborted = nullptr;
}

bool EngineRepresentation::willProcessAnalysis(Analysis * analysis)
{
	if(_stopRequested || !channel() || !analysis || !idle() || !analysis->shouldRun())
		return false;

	return runsAnalysis() && _dynModName == analysis->dynamicModule()->name() && _moduleLoaded;
}

void canIRegisterModule(const std::string & name);

bool EngineRepresentation::waitsForReply() const
{
	switch(_engineState)
	{
	case engineState::filter:
	case engineState::filterByName:
	case engineState::rCode:
	case engineState::computeColumn:
	case engineState::computeDataSet:
	case engineState::moduleInstallRequest:
	case engineState::moduleUninstallRequest:
	case engineState::moduleLoadRequest:
	case engineState::logCfg:
	case engineState::settings:
		return true;

	default:
		return false;
	}
}

bool EngineRepresentation::idleSoon() const
{
	switch(_engineState)
	{
	case engineState::resuming:
	case engineState::paused:
	case engineState::initializing:
	case engineState::settings:
	case engineState::logCfg:
	case engineState::moduleLoadRequest:
	case engineState::loadingData:
	case engineState::idle:
		return true;
	
	default:
		return false;
	}
}

void EngineRepresentation::setState(engineState newState, const std::string & reason)
{
	if (_engineState == newState)
		return;

	Log::log() << "ENGSTATE: engine #" << channelNumber() << " " << engineStateToString(_engineState) << " -> " << engineStateToString(newState)
			   << (reason.empty() ? "" : " [" + reason + "]")
			   << " (analysis=" << (_analysisInProgress ? std::to_string(_analysisInProgress->id()) + ":" + Analysis::statusToString(_analysisInProgress->status()) : "none")
			   << ", aborted=" << (_analysisAborted ? std::to_string(_analysisAborted->id()) : "none")
			   << ", idRemoved=" << std::to_string(_idRemovedAnalysis) << ")" << std::endl;

	_engineState = newState;

	emit stateChanged();
}

const QString EngineRepresentation::analysisStatus() const
{
	return _analysisInProgress ? _analysisInProgress->statusQ() : "NA";
}

