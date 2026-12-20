#ifndef DATASETSYNCER_H
#define DATASETSYNCER_H

#include <QElapsedTimer>
#include <QFileSystemWatcher>
#include <QObject>
#include <QTimer>
#include <json/json.h>

#include "databaseconnectioninfo.h"

class DataSet;

class DataSetSyncer : public QObject
{
	Q_OBJECT
public:
	static constexpr int	DEFAULT_DEBOUNCE_MS = 400;

	DataSetSyncer(DataSet * dataSet, QObject * parent = nullptr);
	~DataSetSyncer();

	void					startFileSyncing(const QString & filePath);
	void					stopFileSyncing(bool isExit = false);
	bool					isFileSyncing()								const { return _fileWatcher && !_watchedFilePath.isEmpty() && (!_fileWatcher->directories().isEmpty() || !_fileWatcher->files().isEmpty()); }
	QString					watchedFilePath()							const { return _watchedFilePath; }
	QString					watchedDirectoryPath()						const { return _watchedDirPath; }

	void					setDebounceMs(int ms)						{ _debounceMs = ms < 0 ? 0 : ms; }
	int						debounceMs()								const { return _debounceMs; }

	void					startDatabaseSyncing(const Json::Value & dbJson, bool syncImmediately = false);
	void					stopDatabaseSyncing(bool isExit = false);
	bool					isDatabaseSyncing()							const { return _dbInfo && _dbInfo->synching(); }
	const Json::Value &		databaseJson()								const { return _databaseJson; }

	void					syncNow();
	/// Called by the file/database IO machinery once a sync actually completes, so that
	/// syncingFinished(int,bool) reflects the real end of the sync (not the request launch).
	void					setSyncingResult(bool success, const QString & errorMessage = QString());

signals:
	void					syncingStarted(int dataSetId);
	void					syncingFinished(int dataSetId, bool success);

	void					askUserForRelink(int dataSetId);
	QString					askPassword(int dataSetId, QString title, QString message);
	bool					askYesNo(int dataSetId, QString title, QString message);
	void					showWarning(int dataSetId, QString title, QString message);

	void					syncRequired(DataSet * dataSet, QString locator, QString extension, QString databaseJson);

private slots:
	void					onDirectoryChanged(const QString & dirPath);
	void					fileChanged(const QString & path);
	void					onDebounceTimeout();
	void					databaseSyncIntervalPassed();

private:
	void					ensureDebounceTimer();
	void					handleWatchedFileEvent(const QString & path, bool bypassDebounce, bool forceManual = false);
	void					doSync();

	DataSet				*	_dataSet				= nullptr;
	QFileSystemWatcher	*	_fileWatcher			= nullptr;
	QTimer				*	_debounceTimer			= nullptr;
	DatabaseConnectionInfo	*	_dbInfo				= nullptr;
	Json::Value				_databaseJson			= Json::nullValue;
	QString					_watchedFilePath;
	QString					_watchedDirPath;
	int						_debounceMs				= DEFAULT_DEBOUNCE_MS;
	bool					_isSyncing				= false;
	bool					_isPendingFileSync		= false; //a file change arrived while a sync was in flight
	bool					_manualSyncRequested	= false;

	qint64					_lastSyncedMTimeMs		= -1;
	qint64					_lastSyncedFileSize		= -1;
	qint64					_lastFailedMTimeMs		= -1;
	qint64					_lastFailedFileSize		= -1;
	qint64					_inFlightSec			= -1;
	qint64					_inFlightMTimeMs		= -1;
	qint64					_inFlightFileSize		= -1;

	QElapsedTimer			_lastWarningTimer;
	QString					_lastWarningMessage;
};

#endif // DATASETSYNCER_H
