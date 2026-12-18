//
// AutostatReportManager implementation — see autostatreportmanager.h for API docs.
//

#include "autostatreportmanager.h"

#include "analysis/analyses.h"
#include "analysis/analysis.h"
#include "engine/enginesync.h"
#include "engine/enginerepresentation.h"
#include "gui/preferencesmodel.h"
#include "mainwindow.h"
#include "modules/dynamicmodules.h"
#include "rpc/jasprpcserver.h"

#include "log.h"
#include "dirs.h"
#include "utilities/appdirs.h"
#include "utilities/messageforwarder.h"

#include <QDir>
#include <QString>
#include <QFile>
#include <QMessageBox>
#include <QRegularExpression>
#include <QTimer>
#include <algorithm>

AutostatReportManager* AutostatReportManager::_singleton = nullptr;

/// How long a request queued while the RCmdEngine starts up may wait for it to become idle.
static constexpr int kPendingTimeoutMs = 60000;

AutostatReportManager::AutostatReportManager(QObject* parent)
	: QObject(parent)
{
	_pendingTimeout = new QTimer(this);
	_pendingTimeout->setSingleShot(true);
	_pendingTimeout->setInterval(kPendingTimeoutMs);
	connect(_pendingTimeout, &QTimer::timeout, this, [this]() { _tryRunPending(true); });

	if (DynamicModules* dm = DynamicModules::dynMods())
	{
		auto bumpScripts = [this]()
		{
			++_scriptsRevision;
			emit scriptsChanged();
		};
		connect(dm, &DynamicModules::dynamicModuleAdded,       this, bumpScripts);
		connect(dm, &DynamicModules::dynamicModuleChanged,     this, bumpScripts);
		connect(dm, &DynamicModules::dynamicModuleUninstalled, this, bumpScripts);
		connect(dm, &DynamicModules::dynamicModuleReplaced,    this, bumpScripts);
		connect(dm, &DynamicModules::loadedModulesChanged,     this, bumpScripts);
	}
}

AutostatReportManager::~AutostatReportManager()
{
	if (MainWindow::singleton())
		_unlockTrackedAnalyses();
	else
		_lockedAnalysisIds.clear();

	if (_singleton == this)
		_singleton = nullptr;
}

void AutostatReportManager::trackLockedAnalysis(int analysisId)
{
	if (!_singleton || _singleton->_activeId < 0)
		return;

	auto& ids = _singleton->_lockedAnalysisIds;
	if (std::find(ids.begin(), ids.end(), analysisId) == ids.end())
		ids.push_back(analysisId);
}

void AutostatReportManager::init(QObject* parent)
{
	if (_singleton)
		return;

	_singleton = new AutostatReportManager(parent);
	Log::log() << "[AutostatReport] Manager initialized." << std::endl;
}

bool AutostatReportManager::hasScript(const std::string& module, const std::string& analysis)
{
	if (!_singleton)
		return false;

	return !_singleton->_resolveScriptPath(module, analysis).isEmpty();
}

bool AutostatReportManager::hasScriptForAnalysis(int analysisId)
{
	if (!Analyses::analyses())
		return false;

	Analysis* a = Analyses::analyses()->get(static_cast<size_t>(analysisId));
	if (!a)
		return false;

	return hasScript(a->module(), a->name());
}

void AutostatReportManager::runForAnalysis(int analysisId)
{
	if (!_singleton)
	{
		Log::log() << "[AutostatReport] runForAnalysis called before init — ignoring analysis "
				  << analysisId << std::endl;
		return;
	}

	_singleton->_runForAnalysis(analysisId);
	_singleton->_releaseRpcServer(); // no-op while the report runs or is queued
}

void AutostatReportManager::_runForAnalysis(int analysisId)
{
	if (!PreferencesModel::prefs() || !PreferencesModel::prefs()->autostatReportEnabled())
	{
		Log::log() << "[AutostatReport] Autostat Report is disabled in preferences — ignoring analysis "
				  << analysisId << std::endl;
		emit scriptFinished(analysisId, false, "Autostat Report is disabled");
		return;
	}

	// 1. Resolve the analysis.
	Analysis* a = Analyses::analyses() ? Analyses::analyses()->get(static_cast<size_t>(analysisId)) : nullptr;
	if (!a)
	{
		Log::log() << "[AutostatReport] Analysis " << analysisId << " not found." << std::endl;
		emit scriptFinished(analysisId, false, "Analysis not found");
		return;
	}

	std::string module = a->module();
	std::string name   = a->name();

	// 2. Resolve the script path.
	QString scriptPath = _resolveScriptPath(module, name);
	if (scriptPath.isEmpty())
	{
		Log::log() << "[AutostatReport] No script for " << module << "::" << name
				  << " (analysis " << analysisId << ")." << std::endl;
		MessageForwarder::showWarning(tr("Autostat Report"),
			tr("No Autostat Report script is available for %1::%2.").arg(
				QString::fromStdString(module), QString::fromStdString(name)),
			QMessageBox::Icon::Information);
		emit scriptFinished(analysisId, false,
			QString::fromStdString("No Autostat Report script available for " + module + "::" + name));
		return;
	}

	// 2b. Parse metadata + log version info (non-blocking).
	ScriptMetadata meta = _parseScriptMetadata(scriptPath);
	_checkVersion(meta, module);

	// 3. Ensure the RPC server is listening (the script talks to it over HTTP).
	quint16 port = _ensureRpcServer();
	if (port == 0)
	{
		Log::log() << "[AutostatReport] Failed to start the JASP-RPC server." << std::endl;
		MessageForwarder::showWarning(tr("Autostat Report"),
			tr("Could not start the JASP-RPC server required for report generation."));
		emit scriptFinished(analysisId, false, "JASP-RPC server failed to start");
		return;
	}

	// 4. Ensure the RCmdEngine exists and its signals are wired.
	_ensureEngine();
	if (!_engine)
	{
		Log::log() << "[AutostatReport] No RCmdEngine available." << std::endl;
		MessageForwarder::showWarning(tr("Autostat Report"),
			tr("Could not start the R engine required for report generation."));
		emit scriptFinished(analysisId, false, "RCmdEngine not available");
		return;
	}

	// 5. A request is already waiting for the engine to start up: reject consistently.
	if (_pendingId >= 0)
	{
		_reportBusy(analysisId, "R engine is starting up");
		return;
	}

	// 5b. Guard against contention with RCommander — they share the single engine.
	//     idleSoon() is false while the engine runs R code, an analysis, a module install, etc.
	if (_activeId >= 0 || !_engine->idleSoon())
	{
		_reportBusy(analysisId, "R engine is busy");
		return;
	}

	// 5c. Not idle but idle soon: a freshly created engine is still starting up (initializing,
	//     resuming, loading data...). Queue the request; _tryRunPending fires it once idle.
	if (!_engine->idle())
	{
		Log::log() << "[AutostatReport] RCmdEngine still starting up (state "
				  << engineStateToString(_engine->state()) << ") — queueing Autostat Report for analysis "
				  << analysisId << "." << std::endl;
		_pendingId = analysisId;
		_pendingTimeout->start();
		return;
	}

	// 6. Fire the script.
	QString rpcHost = QStringLiteral("127.0.0.1");
	if (MainWindow* mw = MainWindow::singleton(); mw && mw->rpcServer())
	{
		const QString boundHost = mw->rpcServer()->activeHost();
		if (boundHost == QStringLiteral("0.0.0.0"))
			rpcHost = QStringLiteral("127.0.0.1");
		else if (boundHost == QStringLiteral("::"))
			rpcHost = QStringLiteral("::1");
		else if (!boundHost.isEmpty())
			rpcHost = boundHost;
	}
	if (rpcHost.contains(QLatin1Char(':')) && !rpcHost.startsWith(QLatin1Char('[')))
		rpcHost = QLatin1Char('[') + rpcHost + QLatin1Char(']');

	QString wrapper = _buildRWrapper(scriptPath, analysisId, rpcHost, port);

	Log::log() << "[AutostatReport] Launching script for " << module << "::" << name
			  << " (analysis " << analysisId << "):\n"
			  << wrapper.toStdString() << std::endl;

	_lockedAnalysisIds.clear();
	_activeId = analysisId;
	emit scriptStarted(analysisId);

	_engine->runScriptOnProcess(wrapper);
}

QString AutostatReportManager::_resolveScriptPath(const std::string& module, const std::string& analysis) const
{
	QString analysisFile = QString::fromStdString(analysis + ".R");

	// 1. Highest priority: user override in the app-data autostatreport folder.
	//    <appData>/autostatreport/<module>/<AnalysisName>.R — lets a user (or a
	//    developer testing a script) override the copy shipped with a module.
	QString userPath = AppDirs::autostatreportDir()
	                 + QString::fromStdString(module) + "/" + analysisFile;
	if (QFile::exists(userPath))
		return userPath;

	// 2. Module package's scripts/autostatreport/ folder.
	//    This lives in inst/scripts/autostatreport/ in the module source and
	//    becomes <module_library>/<module>/scripts/autostatreport/ after install.
	if (DynamicModules::dynMods())
	{
		Modules::DynamicModule* dynMod = DynamicModules::dynMods()->dynamicModule(module);
		if (dynMod)
		{
			QString path = QString::fromStdString(dynMod->moduleInstFolder())
			             + "scripts/autostatreport/" + analysisFile;
			if (QFile::exists(path))
				return path;
		}
	}

	// 3. Lowest priority: Resources/autostatreport/<module>/<AnalysisName>.R.
	//    Bundled with the app, so a demo can ship a script even when the
	//    target module ships none. Wins only if neither the app-data override
	//    nor the module provides the script.
	QString resourcesPath = QString::fromStdString(
		Dirs::resourcesDir() + "autostatreport/" + module + "/" + analysis + ".R");
	if (QFile::exists(resourcesPath))
		return resourcesPath;

	return {};
}

AutostatReportManager::ScriptMetadata AutostatReportManager::_parseScriptMetadata(const QString& path) const
{
	ScriptMetadata meta;

	QFile f(path);
	if (!f.open(QIODevice::ReadOnly | QIODevice::Text))
		return meta;

	// Metadata lives in the comment block at the top of the file.
	// Only scan the first 30 lines.
	for (int i = 0; i < 30 && !f.atEnd(); ++i)
	{
		QString line = QString::fromUtf8(f.readLine());

		// Only parse comment lines.
		if (!line.startsWith('#'))
			break;

		// Strip the leading '#' characters and whitespace.
		QString content = line.mid(line.indexOf('#') + 1);
		while (content.startsWith('#') || content.startsWith(' ') || content.startsWith('-'))
			content = content.mid(1);
		content = content.trimmed();

		// "Autostat Report Script: <name>" — the script title line.
		static const QString scriptTitleKey = "Autostat Report Script:";
		if (content.startsWith(scriptTitleKey, Qt::CaseInsensitive))
			meta.name = content.mid(scriptTitleKey.size()).trimmed();
		else if (content.startsWith("Target:", Qt::CaseInsensitive))
			meta.target = content.mid(7).trimmed();
		else if (content.startsWith("Version:", Qt::CaseInsensitive))
			meta.version = content.mid(8).trimmed();
		else if (content.startsWith("Description:", Qt::CaseInsensitive))
			meta.description = content.mid(12).trimmed();
	}

	return meta;
}

void AutostatReportManager::_checkVersion(const ScriptMetadata& meta, const std::string& module) const
{
	if (meta.version.isEmpty())
		return;

	if (!DynamicModules::dynMods())
		return;

	Modules::DynamicModule* dynMod = DynamicModules::dynMods()->dynamicModule(module);
	if (!dynMod)
		return;

	QString moduleVersion = QString::fromStdString(dynMod->version().asString());

	// Non-blocking: just log. The script runs regardless.
	// A full version-constraint parser can be added later.
	Log::log() << "[AutostatReport] Script \"" << meta.name.toStdString()
	          << "\" requires " << meta.version.toStdString()
	          << ", module " << module << " is "
	          << moduleVersion.toStdString() << std::endl;
}

void AutostatReportManager::_ensureEngine()
{
	if (_engine)
		return;

	// No (live) engine: connections to a previous, destroyed engine died with it.
	_wired = false;

	_engine = EngineSync::singleton()->createRCmdEngine();
	if (!_engine)
	{
		Log::log() << "[AutostatReport] createRCmdEngine() returned null." << std::endl;
		return;
	}

	if (!_wired)
	{
		// The RCmdEngine emits rCodeReturnedLog (NOT rCodeReturned) when R
		// code finishes — see EngineRepresentation::processRCodeReply():
		//   if(runsRCmd()) emit rCodeReturnedLog(...)  else emit rCodeReturned(...)
		//
		// The RCmdEngine wraps R code in withCallingHandlers that prints
		// "Error: <msg>" to the log but does NOT set hasError. So we detect
		// script failures by scanning the log for that sentinel. The engine's
		// hasError flag only fires for engine-level failures (crashes, etc).
		connect(_engine.data(), &EngineRepresentation::rCodeReturnedLog, this,
			[this](const QString& log, bool hasError)
			{
				if (_activeId < 0)
					return;

				emit scriptOutput(_activeId, log);

				int finishedId = _activeId;
				_activeId = -1;

				// Unlock any analysis created with lockForm=true that was not frozen as a report.
				_unlockTrackedAnalyses();

				// Detect R-level errors via the sentinel emitted by _buildRWrapper()'s tryCatch
				// (avoiding false positives from ordinary stats output like "Std. Error: 0.12").
				static const QRegularExpression kErrorSentinel(
					QStringLiteral("(?:^|\\r?\\n)AUTOSTATREPORT_ERROR: ([^\\r\\n]*)"));
				const QRegularExpressionMatch errMatch = kErrorSentinel.match(log);
				const bool scriptError = errMatch.hasMatch();

				if (hasError || scriptError)
				{
					QString msg = scriptError ? errMatch.captured(1).trimmed() : log.trimmed();

					Log::log() << "[AutostatReport] Script failed for analysis " << finishedId
					          << ": " << msg.toStdString() << std::endl;
					if (MainWindow::singleton())
						MessageForwarder::showWarning(tr("Autostat Report failed"),
							tr("The Autostat Report script failed with the following error:\n\n%1").arg(msg));
					emit scriptFinished(finishedId, false, msg);
				}
				else
				{
					Log::log() << "[AutostatReport] Script completed for analysis " << finishedId << std::endl;
					emit scriptFinished(finishedId, true, QString());
				}

				_releaseRpcServer();
			});

		// The RCmdEngine reports a finished script through rCodeReturnedLog; rCodeReturned only reaches
		// us when the engine crashed while running it. Without this the report would stay "active"
		// (and every later request "busy") until JASP restarts.
		connect(_engine.data(), &EngineRepresentation::rCodeReturned, this,
			[this](const QString& result, int /*requestId*/, bool /*hasError*/)
			{
				if (_activeId >= 0)
					emit scriptOutput(_activeId, result);
				_failActive(tr("The R engine stopped while the report script was running."));
			});

		// A request queued while the engine starts up runs once the engine reports idle.
		// Queued so it never runs inside EngineSync's handling of the reply that changed the state.
		connect(_engine.data(), &EngineRepresentation::stateChanged, this,
			[this]() { _tryRunPending(false); }, Qt::QueuedConnection);

		// An engine that died for good will never become idle: drop a queued request right away.
		// The same goes for a script that was running on it.
		auto engineGone = [this]()
		{
			_tryRunPending(true);
			_failActive(tr("The R engine stopped while the report script was running."));
		};
		connect(_engine.data(), &EngineRepresentation::engineTerminated,	this, engineGone);
		connect(_engine.data(), &QObject::destroyed,						this, engineGone);

		_wired = true;
	}
}

void AutostatReportManager::_tryRunPending(bool giveUp)
{
	if (_pendingId < 0)
		return;

	if (!MainWindow::singleton())
	{
		_takePending();
		_releaseRpcServer();
		return;
	}

	if (_engine && _engine->idle())
	{
		int analysisId = _takePending();
		Log::log() << "[AutostatReport] RCmdEngine ready — running queued Autostat Report for analysis "
				  << analysisId << "." << std::endl;
		_runForAnalysis(analysisId); // re-resolves analysis + script; the engine is idle now
		_releaseRpcServer();		 // no-op when the report is running now
		return;
	}

	// Still starting up and still in time: wait for the next state change.
	if (!giveUp && _engine && _engine->idleSoon())
		return;

	int analysisId = _takePending();
	Log::log() << "[AutostatReport] RCmdEngine did not become ready (state "
			  << (_engine ? engineStateToString(_engine->state()) : std::string("destroyed"))
			  << ") — dropping queued Autostat Report for analysis " << analysisId << "." << std::endl;
	_releaseRpcServer();
	MessageForwarder::showWarning(tr("Autostat Report"),
		tr("The R engine did not start in time, so the report was not created. Please try again."));
	emit scriptFinished(analysisId, false, "R engine did not become ready");
}

void AutostatReportManager::_failActive(const QString& reason)
{
	if (_activeId < 0)
		return;

	int failedId = _activeId;
	_activeId = -1;

	_unlockTrackedAnalyses();

	Log::log() << "[AutostatReport] Script failed for analysis " << failedId << ": " << reason.toStdString() << std::endl;
	_releaseRpcServer();
	if (MainWindow::singleton())
		MessageForwarder::showWarning(tr("Autostat Report failed"), reason);
	emit scriptFinished(failedId, false, reason);
}

int AutostatReportManager::_takePending()
{
	int analysisId = _pendingId;
	_pendingId = -1;
	_pendingTimeout->stop();
	return analysisId;
}

void AutostatReportManager::_reportBusy(int analysisId, const QString& reason)
{
	Log::log() << "[AutostatReport] RCmdEngine busy — cannot run Autostat Report for analysis "
			  << analysisId << " right now (" << reason.toStdString() << ")." << std::endl;
	MessageForwarder::showWarning(tr("Autostat Report"),
		tr("The R engine is currently busy. Please wait for any running R commands to finish and try again."));
	emit scriptFinished(analysisId, false, reason);
}

quint16 AutostatReportManager::_ensureRpcServer()
{
	MainWindow* mw = MainWindow::singleton();
	if (!mw || !mw->rpcServer())
	{
		Log::log() << "[AutostatReport] No MainWindow/RPC server available." << std::endl;
		return 0;
	}

	JaspRpcServer* srv = mw->rpcServer();
	quint16 port = srv->serverPort();
	if (port != 0)
		return port; // already listening

	// Start an ephemeral loopback-only listener so we never expose an unauthenticated
	// RPC server on a configured LAN/0.0.0.0 interface when the user disabled RPC.
	if (!srv->startLocalOnly())
	{
		Log::log() << "[AutostatReport] JaspRpcServer::startLocalOnly() failed." << std::endl;
		return 0;
	}

	port = srv->serverPort();
	_startedRpcServer = true;
	Log::log() << "[AutostatReport] Started ephemeral loopback JASP-RPC server on 127.0.0.1:" << port << std::endl;
	return port;
}

void AutostatReportManager::_releaseRpcServer()
{
	// Only a server this manager started, and only once no report runs or waits for the engine.
	if (!_startedRpcServer || _activeId >= 0 || _pendingId >= 0)
		return;

	_startedRpcServer = false;

	MainWindow* mw = MainWindow::singleton();
	if (!mw || !mw->rpcServer())
		return;

	mw->rpcServer()->stop();

	// If the user switched the RPC server on in preferences while the report ran,
	// restart it now on their configured host/port.
	if (PreferencesModel::prefs() && PreferencesModel::prefs()->rpcServerEnabled())
	{
		mw->rpcServer()->start();
		Log::log() << "[AutostatReport] Switched ephemeral RPC server to user-configured host/port." << std::endl;
	}
	else
	{
		Log::log() << "[AutostatReport] Stopped the ephemeral JASP-RPC server started for the report." << std::endl;
	}
}

void AutostatReportManager::_unlockTrackedAnalyses()
{
	if (_lockedAnalysisIds.empty())
		return;

	Analyses* analyses = Analyses::analyses();
	for (int id : _lockedAnalysisIds)
	{
		Analysis* a = analyses ? analyses->get(static_cast<size_t>(id)) : nullptr;
		if (a && !a->isReport() && a->isAnnotated())
		{
			Log::log() << "[AutostatReport] Unlocking analysis " << id
			           << " (locked during report run that did not freeze it)." << std::endl;
			a->setIsAnnotated(false);
		}
	}
	_lockedAnalysisIds.clear();
}

QString AutostatReportManager::_autostatReportLibDir()
{
#ifdef _WIN32
	return QDir::cleanPath(AppDirs::programDir().absoluteFilePath(QStringLiteral("Modules/Tools/jaspAutostatReport_library")));
#elif defined(FLATPAK_USED)
	return QStringLiteral("/app/Modules/Tools/jaspAutostatReport_library");
#else
	return QDir::cleanPath(AppDirs::programDir().absoluteFilePath(QStringLiteral("../Modules/Tools/jaspAutostatReport_library")));
#endif
}

QString AutostatReportManager::_buildRWrapper(const QString& scriptPath, int analysisId,
                                          const QString& rpcHost, quint16 rpcPort) const
{
	// Escape backslashes before single quotes for safe embedding in R single-quoted strings.
	auto escapeRString = [](QString s)
	{
		s.replace(QStringLiteral("\\"), QStringLiteral("\\\\"));
		s.replace(QStringLiteral("'"), QStringLiteral("\\'"));
		return s;
	};

	const QString escapedLib  = escapeRString(_autostatReportLibDir());
	const QString escapedPath = escapeRString(scriptPath);
	const QString escapedHost = escapeRString(rpcHost);

	// Append jaspAutostatReport_library to .libPaths() only inside the RCmdEngine so analysis
	// engines never see its R packages ahead of JASP's own libraries. Wrap run_script() in
	// tryCatch to emit the AUTOSTATREPORT_ERROR sentinel reliably (RCmdEngine's
	// withCallingHandlers prints errors to the log with hasError=false).
	return QString(
		"tryCatch({\n"
		"  .jasp_ar_lib <- '%1'\n"
		"  if (dir.exists(.jasp_ar_lib) && !(.jasp_ar_lib %in% .libPaths()))\n"
		"    .libPaths(c(.libPaths(), .jasp_ar_lib))\n"
		"  jaspAutostatReport::run_script(\n"
		"    path       = '%2',\n"
		"    analysisId = %3L,\n"
		"    rpcHost    = '%4',\n"
		"    rpcPort    = %5L\n"
		"  )\n"
		"}, error = function(e) {\n"
		"  cat('\\nAUTOSTATREPORT_ERROR: ', conditionMessage(e), '\\n', sep = '')\n"
		"})\n"
	).arg(escapedLib)
	 .arg(escapedPath)
	 .arg(analysisId)
	 .arg(escapedHost)
	 .arg(rpcPort);
}
