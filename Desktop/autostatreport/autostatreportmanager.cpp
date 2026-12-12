//
// AutostatReportManager implementation — see autostatreportmanager.h for API docs.
//

#include "autostatreportmanager.h"

#include "analysis/analyses.h"
#include "analysis/analysis.h"
#include "engine/enginesync.h"
#include "engine/enginerepresentation.h"
#include "mainwindow.h"
#include "modules/dynamicmodules.h"
#include "rpc/jasprpcserver.h"

#include "log.h"
#include "dirs.h"
#include "utilities/appdirs.h"
#include "utilities/messageforwarder.h"

#include <QString>
#include <QFile>
#include <QMessageBox>

AutostatReportManager* AutostatReportManager::_singleton = nullptr;

AutostatReportManager::AutostatReportManager(QObject* parent)
	: QObject(parent)
{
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
}

void AutostatReportManager::_runForAnalysis(int analysisId)
{
	// 1. Resolve the analysis.
	Analysis* a = Analyses::analyses()->get(static_cast<size_t>(analysisId));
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

	// 5. Guard against contention with RCommander — they share the single engine.
	if (!_engine->idle() || _activeId >= 0)
	{
		Log::log() << "[AutostatReport] RCmdEngine busy — cannot run Autostat Report for analysis "
				  << analysisId << " right now." << std::endl;
		MessageForwarder::showWarning(tr("Autostat Report"),
			tr("The R engine is currently busy. Please wait for any running R commands to finish and try again."));
		emit scriptFinished(analysisId, false, "R engine is busy");
		return;
	}

	// 6. Fire the script.
	QString wrapper = _buildRWrapper(scriptPath, analysisId, "127.0.0.1", port);

	Log::log() << "[AutostatReport] Launching script for " << module << "::" << name
			  << " (analysis " << analysisId << "):\n"
			  << wrapper.toStdString() << std::endl;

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
		connect(_engine, &EngineRepresentation::rCodeReturnedLog, this,
			[this](const QString& log, bool hasError)
			{
				if (_activeId < 0)
					return;

				emit scriptOutput(_activeId, log);

				int finishedId = _activeId;
				_activeId = -1;

				// Detect R-level errors: the engine's withCallingHandlers prints
				// "Error: <message>" but keeps hasError=false.
				int errIdx = log.indexOf("Error: ");
				bool scriptError = (errIdx >= 0);

				if (hasError || scriptError)
				{
					QString msg = log.trimmed();
					if (scriptError)
						msg = log.mid(errIdx + 7).trimmed(); // skip "Error: "

					Log::log() << "[AutostatReport] Script failed for analysis " << finishedId
					          << ": " << msg.toStdString() << std::endl;
					MessageForwarder::showWarning(tr("Autostat Report failed"),
						tr("The Autostat Report script failed with the following error:\n\n%1").arg(msg));
					emit scriptFinished(finishedId, false, msg);
				}
				else
				{
					Log::log() << "[AutostatReport] Script completed for analysis " << finishedId << std::endl;
					emit scriptFinished(finishedId, true, QString());
				}
			});

		// rCodeReturned fires for non-RCmd engines (analysis engines).
		// Keep a connection as a safety net — unlikely to fire but harmless.
		connect(_engine, &EngineRepresentation::rCodeReturned, this,
			[this](const QString& result, int requestId, bool hasError)
			{
				if (_activeId < 0)
					return;
				emit scriptOutput(_activeId, result);
			});

		_wired = true;
	}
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

	if (!srv->start())
	{
		Log::log() << "[AutostatReport] JaspRpcServer::start() failed." << std::endl;
		return 0;
	}

	port = srv->serverPort();
	Log::log() << "[AutostatReport] Started JASP-RPC server on port " << port << std::endl;
	return port;
}

QString AutostatReportManager::_buildRWrapper(const QString& scriptPath, int analysisId,
                                          const QString& rpcHost, quint16 rpcPort) const
{
	// Escape single quotes in the path for safe embedding in R single-quoted string.
	QString escapedPath = scriptPath;
	escapedPath.replace("'", "\\'");

	// Build typed R that calls run_script() directly (Decision #14: no env vars).
	// R errors propagate naturally: the engine captures them via
	// jaspRCPP_getLastErrorMsg() and reports hasError=true in rCodeReturnedLog.
	return QString(
		"jaspAutostatReport::run_script(\n"
		"  path       = '%1',\n"
		"  analysisId = %2L,\n"
		"  rpcHost    = '%3',\n"
		"  rpcPort    = %4L\n"
		")\n"
	).arg(escapedPath)
	 .arg(analysisId)
	 .arg(rpcHost)
	 .arg(rpcPort);
}
