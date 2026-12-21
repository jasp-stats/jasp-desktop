//
// AutostatReportManager — launches deterministic R "Autostat Report" scripts.
//
// Autostat Report scripts are R files that drive the JASP RPC toolset (the same
// JSON-RPC methods the AI agent uses) to generate annotated statistical
// reports.
//
// Script resolution order (first match wins):
//   1. <appData>/autostatreport/<module>/<AnalysisName>.R        (user override)
//   2. <module package>/scripts/autostatreport/<AnalysisName>.R  (shipped with module)
//   3. Resources/autostatreport/<module>/<AnalysisName>.R        (app-bundled demo fallback)
//
// Each script defines `autostatreport_main(analysisId)` and is executed by
// `jaspAutostatReport::run_script()` inside the shared RCmdEngine.
//
// This singleton:
//   - Resolves (module, analysis) -> script path by convention.
//   - Ensures the JaspRpcServer is listening (scripts talk to it over HTTP).
//   - Ensures the RCmdEngine exists (shared with RCommander via EngineSync).
//   - Generates typed R code that calls run_script() and fires it.
//   - Streams script output via signals.
//
// Modeled on AgentStateTracker (Desktop/ai/agentstatetracker.h) and the
// RCommander engine-driving pattern (Desktop/qquick/rcommander.cpp).
//
// Lifetime: created in MainWindow. Always exists; idempotent init.
//

#ifndef AUTOSTATREPORTMANAGER_H
#define AUTOSTATREPORTMANAGER_H

#include <QObject>
#include <QString>
#include <QPointer>
#include <vector>

class EngineRepresentation;
class QTimer;

class AutostatReportManager : public QObject
{
	Q_OBJECT
	Q_PROPERTY(int scriptsRevision READ scriptsRevision NOTIFY scriptsChanged)

public:
	~AutostatReportManager() override;

	/// Monotonically incremented when dynamic modules load/change so QML bindings
	/// to hasScriptForAnalysis() re-evaluate.
	int scriptsRevision() const { return _scriptsRevision; }

	/// Null-safe accessor. Returns nullptr before init() / after shutdown.
	static AutostatReportManager* manager() { return _singleton; }

	/// Lazily create the singleton. Safe to call multiple times.
	/// @param parent  Optional QObject parent (e.g. MainWindow).
	static void init(QObject* parent = nullptr);

	/// Null-safe entry point. Resolves the script for the given analysis,
	/// ensures the engine + RPC server are ready, and fires the script.
	/// No-ops (with a log line) if no script exists or the singleton is null.
	static void runForAnalysis(int analysisId);

	/// True if an Autostat Report script exists for (module, analysis).
	static bool hasScript(const std::string& module, const std::string& analysis);

	/// Record an analysis locked via RPC analysis_create(lockForm=true) while a
	/// report script is running so it can be unlocked if the script fails before
	/// freezing it as a report.
	static void trackLockedAnalysis(int analysisId);

	/// QML entry point: run the report for the analysis with this id.
	/// Thin instance wrapper over the null-safe static runForAnalysis().
	Q_INVOKABLE void runAnalysis(int analysisId) { runForAnalysis(analysisId); }

	/// QML entry point: true if an Autostat Report script exists for the analysis
	/// with this id. Lets the button bind its visibility to script presence.
	Q_INVOKABLE bool hasScriptForAnalysis(int analysisId);

signals:
	/// Emitted when a script begins executing for the given analysis.
	void scriptStarted(int analysisId);

	/// Emitted for each line/block of R output (from rCodeReturnedLog).
	void scriptOutput(int analysisId, const QString& line);

	/// Emitted when the script finishes. success is false if the engine
	/// reported an error or an AUTOSTATREPORT_ERROR sentinel was seen.
	void scriptFinished(int analysisId, bool success, const QString& errorMsg);

	/// Emitted when the set of available module scripts may have changed.
	void scriptsChanged();

private:
	explicit AutostatReportManager(QObject* parent);

	/// Instance-level run (assumes _singleton != nullptr).
	void _runForAnalysis(int analysisId);

	/// Resolve the script path for (module, analysis).
	/// Tries the user app-data autostatreport folder first, then the module
	/// package scripts/ folder, then the app-bundled Resources/ fallback.
	/// Returns empty string if not found.
	QString _resolveScriptPath(const std::string& module, const std::string& analysis) const;

	/// Parse metadata from the script header (Name, Target, Version, Description).
	struct ScriptMetadata { QString name, target, version, description; };
	ScriptMetadata _parseScriptMetadata(const QString& path) const;

	/// Log a warning if the script's version constraint isn't met by the module.
	/// Non-blocking — the script still runs regardless.
	void _checkVersion(const ScriptMetadata& meta, const std::string& module) const;

	/// Lazily create the RCmdEngine (via EngineSync) and wire its signals once.
	void _ensureEngine();

	/// Run the request queued while the engine was starting up once the engine is idle,
	/// or drop it with the busy warning when the engine cannot get there (or giveUp: timeout/engine died).
	void _tryRunPending(bool giveUp);

	/// Forget the queued request (stops its timeout); returns its analysisId, or -1.
	int _takePending();

	/// Ends the running report as failed (engine crashed or went away) so later requests are not refused as busy.
	void _failActive(const QString& reason);

	/// Warn that the engine is busy and emit scriptFinished(false) for analysisId.
	void _reportBusy(int analysisId, const QString& reason);

	/// Ensure the JaspRpcServer is listening; start it if necessary.
	/// Returns the port in use, or 0 on failure.
	quint16 _ensureRpcServer();

	/// Stop the JASP-RPC server again if _ensureRpcServer started it and no report runs or waits any more
	/// (not when the user enabled the server in the preferences meanwhile).
	void _releaseRpcServer();

	/// Unlock any analysis locked via lockForm during the current run that did not
	/// become a read-only report (e.g. script errored or engine crashed mid-run).
	void _unlockTrackedAnalyses();

	/// Return the path to the bundled jaspAutostatReport R library directory.
	static QString _autostatReportLibDir();

	/// Build the R wrapper code that calls jaspAutostatReport::run_script().
	QString _buildRWrapper(const QString& scriptPath, int analysisId,
	                       const QString& rpcHost, quint16 rpcPort) const;

	QPointer<EngineRepresentation>	_engine;					///< nulls itself if EngineSync destroys the engine
	bool							_startedRpcServer = false;	///< this manager started the ephemeral loopback RPC server
	bool							_wired			= false;	///< signals connected to _engine
	int								_activeId		= -1;		///< analysisId currently running, or -1
	int								_pendingId		= -1;		///< analysisId waiting for the engine to finish starting up, or -1
	int								_scriptsRevision = 0;		///< bumped on module load/unload to refresh QML bindings
	std::vector<int>				_lockedAnalysisIds;			///< analyses locked via lockForm during the active run
	QTimer						*	_pendingTimeout	= nullptr;	///< gives up on _pendingId if the engine does not become idle in time

	static AutostatReportManager* _singleton;
};

#endif // AUTOSTATREPORTMANAGER_H
