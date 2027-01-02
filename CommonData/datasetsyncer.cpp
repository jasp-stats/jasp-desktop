#include "datasetsyncer.h"
#include "dataset.h"
#include "log.h"

#include <QDir>
#include <QFileInfo>
#include <QThread>

namespace
{
constexpr qint64 kWarningCooldownMs = 10000;

bool samePath(const QString & a, const QString & b)
{
#ifdef _WIN32
	return QDir::cleanPath(a).compare(QDir::cleanPath(b), Qt::CaseInsensitive) == 0;
#else
	return QDir::cleanPath(a) == QDir::cleanPath(b);
#endif
}

bool containsPath(const QStringList & list, const QString & target)
{
	for (const QString & entry : list)
		if (samePath(entry, target))
			return true;
	return false;
}
} // namespace

DataSetSyncer::DataSetSyncer(DataSet * dataSet, QObject * parent)
	: QObject(parent), _dataSet(dataSet)
{
}

DataSetSyncer::~DataSetSyncer()
{
	stopFileSyncing(true);
	stopDatabaseSyncing(true);
}

void DataSetSyncer::ensureDebounceTimer()
{
	if (!_debounceTimer)
	{
		_debounceTimer = new QTimer(this);
		_debounceTimer->setSingleShot(true);
		connect(_debounceTimer, &QTimer::timeout, this, &DataSetSyncer::onDebounceTimeout);
	}
}

void DataSetSyncer::startFileSyncing(const QString & filePath)
{
	Q_ASSERT(QThread::currentThread() == thread());

	QFileInfo fi(filePath);
	if (!fi.exists())
	{
		Log::log() << "DataSetSyncer::startFileSyncing: File does not exist: " << filePath.toStdString() << std::endl;
		return;
	}

	const QString absPath = fi.absoluteFilePath();
	const QString absDir  = fi.absolutePath();

	//Captured before any (re)stamping below: it is the timestamp the dataset was last synced from,
	//and the catch-up guards further down compare the file's mtime against exactly that.
	const qint64 previousTimestamp = _dataSet->dataFileTimestamp();
	const qint64 curSec            = fi.lastModified().toSecsSinceEpoch();
	const qint64 curMs             = fi.lastModified().toMSecsSinceEpoch();
	const qint64 curSize           = fi.size();
	const bool   needsCatchUp      = curSec > previousTimestamp;

	const bool alreadyWatchingSameFile = _fileWatcher
		&& !_watchedFilePath.isEmpty()
		&& samePath(_watchedFilePath, absPath)
		&& containsPath(_fileWatcher->directories(), absDir);

	if (alreadyWatchingSameFile)
	{
		if (!containsPath(_fileWatcher->files(), absPath))
			_fileWatcher->addPath(absPath);

		//The watcher can still be in place while the synching itself was turned off (a manual edit does
		//exactly that, see DataSet::setManualEdits), so turn it back on instead of doing nothing.
		_lastFailedMTimeMs  = -1;
		_lastFailedFileSize = -1;

		if (_isSyncing)
		{
			_dataSet->setDataFileSynch(true);
			if (needsCatchUp || curMs != _inFlightMTimeMs || curSize != _inFlightFileSize)
				_isPendingFileSync = true;
			return;
		}

		if (needsCatchUp)
		{
			_dataSet->setDataFile(absPath.toStdString());
			_dataSet->setDataFileSynch(true);
			_inFlightSec      = curSec;
			_inFlightMTimeMs  = curMs;
			_inFlightFileSize = curSize;
			doSync();
		}
		else
		{
			_dataSet->setDataFile(absPath.toStdString(), curSec);
			_dataSet->setDataFileSynch(true);
			_lastSyncedMTimeMs  = curMs;
			_lastSyncedFileSize = curSize;
		}
		return;
	}

	if (_debounceTimer)
		_debounceTimer->stop();

	//Watch BOTH the parent directory AND the file itself:
	//- On Windows, QFileSystemWatcher::addPath(dir) uses FILE_NOTIFY_CHANGE_FILE_NAME (catching
	//  atomic save/rename/delete/create bursts like Excel + OneDrive, even when the per-file watch
	//  is dropped on rename), while addPath(file) uses FILE_NOTIFY_CHANGE_LAST_WRITE | SIZE
	//  (catching in-place overwrites like CSV/LibreOffice saves).
	if (!_fileWatcher)
	{
		_fileWatcher = new QFileSystemWatcher(this);
		connect(_fileWatcher, &QFileSystemWatcher::directoryChanged, this, &DataSetSyncer::onDirectoryChanged);
		connect(_fileWatcher, &QFileSystemWatcher::fileChanged,      this, &DataSetSyncer::fileChanged);
	}
	else
	{
		if (!_fileWatcher->directories().isEmpty())
			_fileWatcher->removePaths(_fileWatcher->directories());
		if (!_fileWatcher->files().isEmpty())
			_fileWatcher->removePaths(_fileWatcher->files());
	}

	_fileWatcher->addPath(absDir);
	_fileWatcher->addPath(absPath);
	_watchedFilePath    = absPath;
	_watchedDirPath     = absDir;
	_lastFailedMTimeMs  = -1;
	_lastFailedFileSize = -1;

	//Same catch-up as the already-watched branch above: while nobody was watching (JASP was closed, or
	//the synching was switched off) the file may have changed, and then the dataset is stale and the
	//file leads. Only an actually newer mtime may trigger the re-import, though: callers that know the
	//data matches the file as it is right now (a fresh import, a generated data file) have already
	//stamped the current mtime, so for them this is a no-op.
	if (needsCatchUp)
	{
		//Do NOT advance _dataFileTimestamp before doSync() succeeds: if the sync fails transiently,
		//advancing the timestamp early would suppress future retries on the same version.
		_dataSet->setDataFile(absPath.toStdString());
		_dataSet->setDataFileSynch(true);
		if (_isSyncing)
		{
			_isPendingFileSync = true;
		}
		else
		{
			_inFlightSec      = curSec;
			_inFlightMTimeMs  = curMs;
			_inFlightFileSize = curSize;
			doSync();
		}
	}
	else
	{
		_dataSet->setDataFile(absPath.toStdString(), curSec);
		_dataSet->setDataFileSynch(true);
		_lastSyncedMTimeMs  = curMs;
		_lastSyncedFileSize = curSize;
	}
}

void DataSetSyncer::stopFileSyncing(bool isExit)
{
	if (_debounceTimer)
		_debounceTimer->stop();

	if (_fileWatcher)
	{
		if (!_fileWatcher->directories().isEmpty())
			_fileWatcher->removePaths(_fileWatcher->directories());
		if (!_fileWatcher->files().isEmpty())
			_fileWatcher->removePaths(_fileWatcher->files());
		delete _fileWatcher;
		_fileWatcher = nullptr;
	}

	_watchedFilePath.clear();
	_watchedDirPath.clear();
	_isPendingFileSync  = false;
	_lastSyncedMTimeMs  = -1;
	_lastSyncedFileSize = -1;
	_lastFailedMTimeMs  = -1;
	_lastFailedFileSize = -1;

	if (!isExit && _dataSet)
		_dataSet->setDataFileSynch(false);
}

void DataSetSyncer::startDatabaseSyncing(const Json::Value & dbJson, bool syncImmediately)
{
	_databaseJson = dbJson;

	stopDatabaseSyncing();

	if (dbJson == Json::nullValue)
		return;

	_dbInfo = new DatabaseConnectionInfo(dbJson, this);

	connect(_dbInfo, &DatabaseConnectionInfo::synchingIntervalPassed, this, &DataSetSyncer::databaseSyncIntervalPassed);
	connect(_dbInfo, &DatabaseConnectionInfo::askPassword, [this](QString title, QString message) -> QString {
		return emit askPassword(_dataSet->id(), title, message);
	});
	connect(_dbInfo, &DatabaseConnectionInfo::showYesNo, [this](QString title, QString message) -> bool {
		return emit askYesNo(_dataSet->id(), title, message);
	});
	connect(_dbInfo, &DatabaseConnectionInfo::showWarning, [this](QString title, QString message) {
		emit showWarning(_dataSet->id(), title, message);
	});

	_dataSet->setDatabaseJson(dbJson.toStyledString());

	if (_dbInfo->_interval > 0)
		_dbInfo->startSynching(syncImmediately);
}

void DataSetSyncer::stopDatabaseSyncing(bool isExit)
{
	if (_dbInfo)
	{
		_dbInfo->stopSynching();
		_dbInfo->deleteLater();
		_dbInfo = nullptr;
	}

	if (!isExit && _dataSet)
		_dataSet->setDatabaseJson(Json::nullValue);
}

void DataSetSyncer::syncNow()
{
	Q_ASSERT(QThread::currentThread() == thread());

	if (!_dbInfo && _dataSet && _dataSet->databaseJson() != Json::nullValue) //Opening a file only starts this for the data set that is shown
		startDatabaseSyncing(Json::Value(_dataSet->databaseJson())); //A copy, because it is cleared on the way

	if (_dbInfo) //Also with interval 0, when isDatabaseSyncing() is false
	{
		_manualSyncRequested = true;
		doSync();
	}
	else if (isFileSyncing() && !_watchedFilePath.isEmpty())
	{
		_lastFailedMTimeMs   = -1;
		_lastFailedFileSize  = -1;
		_manualSyncRequested = true;
		handleWatchedFileEvent(_watchedFilePath, /*bypassDebounce=*/true, /*forceManual=*/true);
	}
	else if (_dataSet)
		emit askUserForRelink(_dataSet->id());
}

void DataSetSyncer::onDirectoryChanged(const QString & dirPath)
{
	Q_ASSERT(QThread::currentThread() == thread());
	Q_UNUSED(dirPath);

	if (_watchedFilePath.isEmpty())
		return;

	//Re-arm the per-file watch if an atomic swap (Excel/OneDrive) caused Qt to drop it.
	if (_fileWatcher && QFileInfo::exists(_watchedFilePath) && !containsPath(_fileWatcher->files(), _watchedFilePath))
		_fileWatcher->addPath(_watchedFilePath);

	if (!_dataSet || !_dataSet->dataFileSynch())
		return;

	handleWatchedFileEvent(_watchedFilePath, /*bypassDebounce=*/false);
}

void DataSetSyncer::fileChanged(const QString & path)
{
	Q_ASSERT(QThread::currentThread() == thread());

	if (_fileWatcher && !_watchedFilePath.isEmpty() && QFileInfo::exists(_watchedFilePath) && !containsPath(_fileWatcher->files(), _watchedFilePath))
		_fileWatcher->addPath(_watchedFilePath);

	handleWatchedFileEvent(path, /*bypassDebounce=*/false);
}

void DataSetSyncer::onDebounceTimeout()
{
	Q_ASSERT(QThread::currentThread() == thread());

	if (_watchedFilePath.isEmpty())
		return;

	if (_fileWatcher && QFileInfo::exists(_watchedFilePath) && !containsPath(_fileWatcher->files(), _watchedFilePath))
		_fileWatcher->addPath(_watchedFilePath);

	handleWatchedFileEvent(_watchedFilePath, /*bypassDebounce=*/true);
}

void DataSetSyncer::handleWatchedFileEvent(const QString & path, bool bypassDebounce, bool forceManual)
{
	Log::log() << "[DataSetSyncer::fileChanged] START: path=" << path.toStdString()
	           << ", dataFileSynch=" << (_dataSet ? _dataSet->dataFileSynch() : false)
	           << ", bypassDebounce=" << bypassDebounce << std::endl;

	//Manual edits disable file synching (DataSet::setDataFileSynch(false)); honour that here so a
	//stale watcher doesn't overwrite the user's edits on the next external modification.
	if (!_dataSet || !_dataSet->dataFileSynch())
	{
		Log::log() << "[DataSetSyncer::fileChanged] dataFileSynch is false, returning early" << std::endl;
		return;
	}

	QFileInfo fi(path);
	if (!fi.exists())
	{
		Log::log() << "DataSetSyncer: Synced file temporarily absent or missing: " << path.toStdString() << std::endl;
		//During Excel's atomic save the target path can vanish for a few ms before the temp file
		//is renamed into place; schedule a trailing re-check rather than giving up.
		if (!bypassDebounce && _debounceMs > 0)
		{
			ensureDebounceTimer();
			_debounceTimer->start(_debounceMs);
		}
		return;
	}

	const qint64 curSec  = fi.lastModified().toSecsSinceEpoch();
	const qint64 curMs   = fi.lastModified().toMSecsSinceEpoch();
	const qint64 curSize = fi.size();

	if (!forceManual)
	{
		const qint64 storedSec         = _dataSet->dataFileTimestamp();
		const bool   newerThanStored   = curSec > storedSec;
		const bool   changedSinceSync  = (_lastSyncedMTimeMs >= 0) && (curMs != _lastSyncedMTimeMs || curSize != _lastSyncedFileSize);

		if (!newerThanStored && !changedSinceSync)
		{
			Log::log() << "[DataSetSyncer::fileChanged] unchanged (curSec=" << curSec
			           << ", storedSec=" << storedSec << ", curMs=" << curMs
			           << ", lastSyncedMs=" << _lastSyncedMTimeMs << ", size=" << curSize << "), returning early" << std::endl;
			return;
		}

		//Avoid retrying the exact same unreadable/encrypted file version over and over on unrelated
		//directory notifications (e.g., OneDrive post-upload metadata touches). A fresh save (new mtime/size),
		//a manual syncNow(), or an explicit timestamp reset (storedSec == 0) clears this guard.
		if (storedSec != 0 && _lastFailedMTimeMs >= 0 && curMs == _lastFailedMTimeMs && curSize == _lastFailedFileSize)
		{
			Log::log() << "[DataSetSyncer::fileChanged] unchanged failed version (curMs=" << curMs
			           << ", size=" << curSize << "), skipping duplicate retry" << std::endl;
			return;
		}
	}

	//Never touch _dataSet / SQLite while a sync is in flight: remember the missed change and replay
	//it once setSyncingResult() releases the guard.
	if (_isSyncing)
	{
		Log::log() << "[DataSetSyncer::fileChanged] sync in flight, marking _isPendingFileSync=true" << std::endl;
		_isPendingFileSync = true;
		return;
	}

	if (!bypassDebounce && _debounceMs > 0)
	{
		ensureDebounceTimer();
		_debounceTimer->start(_debounceMs);
		return;
	}

	//Do NOT call _dataSet->setDataFile() / dbUpdate() before doSync() succeeds: updating the stored
	//timestamp early would suppress retries if this sync fails transiently, and doing a GUI-thread
	//SQLite write on watcher bursts risks contending with background writes.
	_inFlightSec      = curSec;
	_inFlightMTimeMs  = curMs;
	_inFlightFileSize = curSize;

	Log::log() << "[DataSetSyncer::fileChanged] Calling doSync() (curSec=" << curSec
	           << ", curMs=" << curMs << ", size=" << curSize << ")" << std::endl;
	doSync();
	Log::log() << "[DataSetSyncer::fileChanged] doSync() returned" << std::endl;
}

void DataSetSyncer::databaseSyncIntervalPassed()
{
	//Manual edits stop the synching, just like they do for a data file. Otherwise they would silently be replaced. syncNow() starts it again.
	if (_dataSet && !_dataSet->manualEdits())
		doSync();
}

void DataSetSyncer::doSync()
{
	Q_ASSERT(QThread::currentThread() == thread());

	Log::log() << "[DataSetSyncer::doSync] START: _dataSet=" << (_dataSet ? QString::number(_dataSet->id()) : "NULL") << ", _isSyncing=" << _isSyncing << std::endl;

	if (!_dataSet || _isSyncing)
	{
		Log::log() << "[DataSetSyncer::doSync] No dataset or already syncing, returning" << std::endl;
		return;
	}

	_isSyncing = true;
	int id = _dataSet->id();
	Log::log() << "[DataSetSyncer::doSync] Emitting syncingStarted for datasetId=" << id << std::endl;
	emit syncingStarted(id);

	QString locator;
	QString extension;
	QString dbJson;

	Log::log() << "[DataSetSyncer::doSync] Building sync parameters" << std::endl;

	if (_databaseJson != Json::nullValue)
	{
		Log::log() << "[DataSetSyncer::doSync] Database sync detected" << std::endl;
		locator   = QString::fromStdString(_dataSet->dataFilePath());
		extension = "DATABASE";
		dbJson    = QString::fromStdString(_databaseJson.toStyledString());
	}
	else
	{
		Log::log() << "[DataSetSyncer::doSync] File sync detected" << std::endl;
		locator   = !_watchedFilePath.isEmpty() ? _watchedFilePath : QString::fromStdString(_dataSet->dataFilePath());
		extension = QFileInfo(locator).suffix();
	}

	Log::log() << "[DataSetSyncer::doSync] Emitting syncRequired: datasetId=" << _dataSet->id() << ", locator=" << locator.toStdString() << ", extension=" << extension.toStdString() << std::endl;
	emit syncRequired(_dataSet, locator, extension, dbJson);
	Log::log() << "[DataSetSyncer::doSync] syncRequired emitted" << std::endl;
}

void DataSetSyncer::setSyncingResult(bool success, const QString & errorMessage)
{
	Q_ASSERT(QThread::currentThread() == thread());

	Log::log() << "[DataSetSyncer::setSyncingResult] START: success=" << success
	           << ", _isSyncing=" << _isSyncing
	           << ", _isPendingFileSync=" << _isPendingFileSync
	           << ", error=" << errorMessage.toStdString() << std::endl;

	//The re-entrancy guard is only released on *real* completion (or an explicit abort),
	//not when the request is launched, so overlapping syncs can't start while one is in flight.
	_isSyncing = false;

	const bool wasManual = _manualSyncRequested;
	_manualSyncRequested = false;

	if (success)
	{
		if (_inFlightMTimeMs >= 0)
		{
			_lastSyncedMTimeMs  = _inFlightMTimeMs;
			_lastSyncedFileSize = _inFlightFileSize;
		}
		else if (!_watchedFilePath.isEmpty())
		{
			QFileInfo fi(_watchedFilePath);
			if (fi.exists())
			{
				_lastSyncedMTimeMs  = fi.lastModified().toMSecsSinceEpoch();
				_lastSyncedFileSize = fi.size();
			}
		}

		if (_dataSet && !_watchedFilePath.isEmpty() && _inFlightSec > _dataSet->dataFileTimestamp())
			_dataSet->setDataFile(_watchedFilePath.toStdString(), _inFlightSec);

		_lastFailedMTimeMs  = -1;
		_lastFailedFileSize = -1;
		_lastWarningMessage.clear();
		_lastWarningTimer.invalidate();
	}
	else
	{
		if (_inFlightMTimeMs >= 0)
		{
			_lastFailedMTimeMs  = _inFlightMTimeMs;
			_lastFailedFileSize = _inFlightFileSize;
		}

		if (_dataSet && !errorMessage.isEmpty())
		{
			const bool shouldWarn = wasManual
				|| !_lastWarningTimer.isValid()
				|| _lastWarningMessage != errorMessage
				|| _lastWarningTimer.elapsed() >= kWarningCooldownMs;

			if (shouldWarn)
			{
				_lastWarningMessage = errorMessage;
				_lastWarningTimer.restart();
				emit showWarning(
					_dataSet->id(),
					tr("Data synchronization failed"),
					tr("Could not synchronize data file:\n\n%1\n\nYour existing data has been preserved.").arg(errorMessage));
			}
		}
	}

	_inFlightSec      = -1;
	_inFlightMTimeMs  = -1;
	_inFlightFileSize = -1;

	//Pick up any file change that arrived during the just-finished sync.
	if (_isPendingFileSync)
	{
		Log::log() << "[DataSetSyncer::setSyncingResult] _isPendingFileSync is true, scheduling replay" << std::endl;
		_isPendingFileSync = false;
		if (_debounceMs > 0 && !_watchedFilePath.isEmpty())
		{
			ensureDebounceTimer();
			_debounceTimer->start(_debounceMs);
		}
		else
		{
			doSync();
		}
	}

	Log::log() << "[DataSetSyncer::setSyncingResult] Emitting syncingFinished: datasetId=" << (_dataSet ? QString::number(_dataSet->id()) : "-1") << ", success=" << success << std::endl;
	emit syncingFinished(_dataSet ? _dataSet->id() : -1, success);
	Log::log() << "[DataSetSyncer::setSyncingResult] END" << std::endl;
}
