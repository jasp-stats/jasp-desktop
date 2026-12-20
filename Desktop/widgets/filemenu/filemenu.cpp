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

#include "filemenu.h"

#include <QDateTime>
#include <QFileInfo>
#include "utilities/settings.h"
#include "utilities/messageforwarder.h"
#include "log.h"
#include "data/datasetpackage.h"
#include "mainwindow.h"
#include "utilities/appdirs.h"
#include "data/jaspencryptiondata.h"
#include "data/fileeventrouter.h"

FileMenu::FileMenu(QObject *parent) : FileEventRouter(parent)
{
	_mainWindow				= qobject_cast<MainWindow*>(parent);
	_recentFiles			= new RecentFiles			(this);
	_currentDataFile		= new CurrentDataFile		(this);
	_autoSaves				= new AutoSaves				(this);
	_computer				= new Computer				(this);
	_OSF					= new OSF					(this);
	_database				= new DatabaseFileMenu		(this);
	_batch					= new BatchFileMenu			(this);
	_dataLibrary			= new DataLibrary			(this);
	_actionButtons			= new ActionButtons			(this);
	_resourceButtons		= new ResourceButtons		(this);
	_resourceButtonsVisible	= new ResourceButtonsVisible(this, _resourceButtons);
	

	_syncDebounceTimer.setSingleShot(true);
	connect(&_syncDebounceTimer, &QTimer::timeout,								this,			&FileMenu::onSyncDebounceTimeout	);
	connect(&_watcher,			&QFileSystemWatcher::directoryChanged,			this,			&FileMenu::watchedDirectoryChanged	);
	connect(&_watcher,			&QFileSystemWatcher::fileChanged,				this,			&FileMenu::dataFileModifiedHandler	);
	connect(_actionButtons,		&ActionButtons::buttonClicked,				this,			&FileMenu::actionButtonClicked		);
	connect(_actionButtons,		&ActionButtons::selectedActionChanged,		this,			&FileMenu::setFileoperation			);
	connect(_resourceButtons,	&ResourceButtons::selectedButtonChanged,	this,			&FileMenu::resourceButtonClicked	);
	if (_mainWindow)
		connect(_currentDataFile,	&CurrentDataFile::setCheckAutomaticSync,	_mainWindow,	&MainWindow::setCheckAutomaticSync	);

	_actionButtons->setEnabled(ActionButtons::New,				true);
	_actionButtons->setEnabled(ActionButtons::Open,				true);
	_actionButtons->setEnabled(ActionButtons::Save,				false);
	_actionButtons->setEnabled(ActionButtons::SaveAs,			false);
	_actionButtons->setEnabled(ActionButtons::ExportResults,	false);
	_actionButtons->setEnabled(ActionButtons::ExportData,		false);
	_actionButtons->setEnabled(ActionButtons::SyncData,			false);
	_actionButtons->setEnabled(ActionButtons::Close,			false);
	_actionButtons->setEnabled(ActionButtons::Preferences,		true);
	// Contact/Community: no setEnabled here — the rows are dropped entirely
	// by ActionButtons::loadButtonData() when externalLinksEnabled is off.
	_actionButtons->setEnabled(ActionButtons::About,			true);

	setResourceButtonsVisibleFor(_fileoperation);
}

FileMenu::~FileMenu()
{
	//FileEventRouter's destructor unregisters this menu as the current router, so events created
	//afterwards log about the missing target instead of connecting into freed memory.
}

void FileMenu::setFileoperation(ActionButtons::FileOperation fo)
{
	if(_fileoperation == fo)
		return;

	_fileoperation = fo;
	emit fileoperationChanged();

	setResourceButtonsVisibleFor(fo);
}

void FileMenu::setResourceButtonsVisibleFor(ActionButtons::FileOperation fo)
{
	_resourceButtons->setOnlyTheseButtonsVisible(_actionButtons->resourceButtonsForButton(fo));
}


void FileMenu::setMode(FileEvent::FileMode mode)
{
	_mode = mode;
	_OSF->setCurrentFileName(getDefaultOutFileName());

	emit modeChanged(_mode);
}

void FileMenu::setOnlineDataManager(OnlineDataManager *odm)
{
	_odm = odm;
	_OSF->setOnlineDataManager(odm);
}

FileEvent *FileMenu::open(const QString &path)
{
	FileEvent *event = new FileEvent(this, FileEvent::FileOpen);
	event->setPath(path);
	event->starts();

	return event;
}

FileEvent *FileMenu::open(const Json::Value & dbJson)
{
	FileEvent *event = new FileEvent(this, FileEvent::FileOpen);
	event->setDatabase(dbJson);
	event->setFileType(Utils::FileType::database);
	event->starts();

	return event;
}

FileEvent *FileMenu::saveAs()
{
    FileEvent* event = _computer->browseSave();
    return event;
}

FileEvent *FileMenu::newData()
{
	FileEvent *event = new FileEvent(this, FileEvent::FileNew);

	event->starts();

	return event;
}

FileEvent *FileMenu::save()
{
	if (_currentFileType != Utils::FileType::jasp || DataSetPackage::pkg()->currentJaspFileIsNonSaveable())
		return saveAs();

	FileEvent *event = new FileEvent(this, FileEvent::FileSave);
	if (!event->setPath(_currentFilePath))
	{
		MessageForwarder::showWarning(tr("File Types"), event->getLastError());
		event->setComplete(false, tr("Failed to open file from OSF"));
	}
	else
		event->starts();

	return event;
}

void FileMenu::sync()
{
	if(DataSetPackage::pkg()->databaseJson() != Json::nullValue)
	{
		FileEvent *event = new FileEvent(this, FileEvent::FileSyncData);
	
		event->setDatabase(DataSetPackage::pkg()->databaseJson());
	}
	else
	{
		QString path = _currentDataFile->getCurrentFilePath();
	
		if (path.isEmpty())
		{
			if(!MessageForwarder::showYesNo(tr("No associated data file"),
						tr("JASP has no associated data file to be synchronized with.\nDo you want to search for such a data file on your computer?\nNB: You can also set this data file via menu File/Sync Data.")))
				return;
	
			path =  MessageForwarder::browseOpenFile(tr("Find Data File"), "", tr("Data File").arg("*.csv *.txt *.tsv *.sav *.zsav *.ods *.xls *.xlsx *.dta *.por *.sas7bdat *.sas7bcat *.xpt *.rdata *.rds *.mwx *.mpx"));
		}
	
		_lastSyncWasAuto = false;
		_lastAttemptedMTimeMs  = -1;
		_lastAttemptedFileSize = -1;
		if (_mainWindow)
			_mainWindow->setCheckAutomaticSync(false);
		setSyncRequest(path);
	}	
}

void FileMenu::close()
{
	FileEvent *event = new FileEvent(this, FileEvent::FileClose);
	event->starts();

	setMode(FileEvent::FileOpen);
	_actionButtons->setSelectedAction(ActionButtons::FileOperation::Open);
}

void FileMenu::armWatcherForFile(const QString &path, bool stampCurrentState)
{
	disarmWatcher();

	if (path.isEmpty() || _currentDataFile->isOnlineFile(path) || path.startsWith("http"))
		return;

	QFileInfo fi(path);
	const QString absPath = fi.absoluteFilePath();
	const QString absDir  = fi.absolutePath();

#ifdef _WIN32
	const bool sameFile = (_watchedFilePath.compare(absPath, Qt::CaseInsensitive) == 0);
#else
	const bool sameFile = (_watchedFilePath == absPath);
#endif

	_watchedFilePath = absPath;
	_watchedDirPath  = absDir;

	if (stampCurrentState || !sameFile)
	{
		_lastAttemptedMTimeMs  = -1;
		_lastAttemptedFileSize = -1;
		if (fi.exists())
		{
			_lastSyncedMTimeMs  = fi.lastModified().toMSecsSinceEpoch();
			_lastSyncedFileSize = fi.size();
		}
		else
		{
			_lastSyncedMTimeMs  = -1;
			_lastSyncedFileSize = -1;
		}
	}

	if (!absDir.isEmpty())
		_watcherArmed = _watcher.addPath(absDir);
	// Also watch the file itself: on Windows, directory watches only fire on create/delete/rename
	// (Excel atomic saves), while file watches fire on in-place writes (CSV / LibreOffice saves).
	if (fi.exists())
		_watcher.addPath(absPath);

	Log::log() << "[FileMenu::armWatcherForFile] Watching parent dir '" << absDir.toStdString()
	           << "' and file '" << absPath.toStdString() << "' (armed=" << _watcherArmed << ")" << std::endl;
}

void FileMenu::disarmWatcher()
{
	_syncDebounceTimer.stop();
	_pendingSync = false;

	if (!_watcher.directories().isEmpty())
		_watcher.removePaths(_watcher.directories());
	if (!_watcher.files().isEmpty())
		_watcher.removePaths(_watcher.files());

	_watcherArmed = false;
}

bool FileMenu::hasWatchedFileChangedSinceLastSync(qint64 *mtimeMsOut, qint64 *sizeOut) const
{
	if (_watchedFilePath.isEmpty())
		return false;

	QFileInfo fi(_watchedFilePath);
	if (!fi.exists())
		return false;

	const qint64 curMtimeMs = fi.lastModified().toMSecsSinceEpoch();
	const qint64 curSize    = fi.size();

	if (mtimeMsOut) *mtimeMsOut = curMtimeMs;
	if (sizeOut)    *sizeOut    = curSize;

	if (_lastSyncedMTimeMs < 0)
		return true;

	if (curMtimeMs == _lastSyncedMTimeMs && curSize == _lastSyncedFileSize)
		return false;

	if (_lastAttemptedMTimeMs >= 0 && curMtimeMs == _lastAttemptedMTimeMs && curSize == _lastAttemptedFileSize)
		return false;

	return true;
}

void FileMenu::setCurrentDataFile(const QString &path)
{
	disarmWatcher();

	bool setCurrentPath = true;
	if (!path.isEmpty())
	{
		if (checkSyncFileExists(path))
		{
			const bool sync = DataSetPackage::pkg()->synchingExternally();
			if (sync)
				armWatcherForFile(path, /*stampCurrentState=*/true);
			else
			{
				QFileInfo fi(path);
				_watchedFilePath    = fi.absoluteFilePath();
				_watchedDirPath     = fi.absolutePath();
				_lastSyncedMTimeMs  = fi.exists() ? fi.lastModified().toMSecsSinceEpoch() : -1;
				_lastSyncedFileSize = fi.exists() ? fi.size() : -1;
			}
		}
		else
			setCurrentPath = false;
	}
	else
	{
		_watchedFilePath.clear();
		_watchedDirPath.clear();
		_lastSyncedMTimeMs  = -1;
		_lastSyncedFileSize = -1;
	}

	if (setCurrentPath)
		_currentDataFile->setCurrentFilePath(path);
}

void FileMenu::setDataFileWatcher(bool watch)
{
	QString path = _currentDataFile->getCurrentFilePath();
	if (path.isEmpty())
	{
		if (!watch)
			disarmWatcher();
		return;
	}

	if (!(watch && !_currentDataFile->isOnlineFile(path)))
	{
		disarmWatcher();
		return;
	}

	const QString absPath = QFileInfo(path).absoluteFilePath();
#ifdef _WIN32
	const bool alreadyArmedSame = _watcherArmed && (_watchedFilePath.compare(absPath, Qt::CaseInsensitive) == 0);
#else
	const bool alreadyArmedSame = _watcherArmed && (_watchedFilePath == absPath);
#endif
	if (alreadyArmedSame)
		return;

	armWatcherForFile(absPath, /*stampCurrentState=*/false);
	if (_watcherArmed && (DataSetPackage::pkg()->manualEdits() || _lastSyncedMTimeMs < 0 || hasWatchedFileChangedSinceLastSync()))
	{
		_lastSyncWasAuto = true;
		if (_mainWindow)
			_mainWindow->setCheckAutomaticSync(false);
		syncDataFile(absPath, true);
	}
}


QString FileMenu::getDefaultOutFileName()
{
	QString path				= getCurrentFilePath(),
			DefaultOutFileName	= "";

	if (path != "")
	{
		QString name	= QFileInfo(path).completeBaseName(),
				ext		= QFileInfo(path).suffix();
		switch (_mode)
		{
		case FileEvent::FileSave:			ext = "jasp";	break;
		case FileEvent::FileExportResults:	ext = "html";	break;
		case FileEvent::FileExportData:
		case FileEvent::FileGenerateData:	ext = "csv";	break;
		default:											break;
		}
		DefaultOutFileName = name + "." + ext;
	}

	return DefaultOutFileName;	
}

void FileMenu::enableButtonsForOpenedWorkspace(bool enableSaveButton)
{
	_actionButtons->setEnabled(ActionButtons::Save,				enableSaveButton);
	_actionButtons->setEnabled(ActionButtons::SaveAs,			true);
    _actionButtons->setEnabled(ActionButtons::SaveAsEncrypt,		true);
	_actionButtons->setEnabled(ActionButtons::ExportResults,	true);
	_actionButtons->setEnabled(ActionButtons::ExportData,		true);
	_actionButtons->setEnabled(ActionButtons::SyncData,			true);
	_actionButtons->setEnabled(ActionButtons::Close,			true);
}

void FileMenu::buttonsForEmptyWorkspace()
{
	_actionButtons->setEnabled(ActionButtons::Save,				false);
	_actionButtons->setEnabled(ActionButtons::SaveAs,			false);
	_actionButtons->setEnabled(ActionButtons::ExportResults,	false);
	_actionButtons->setEnabled(ActionButtons::ExportData,		false);
	_actionButtons->setEnabled(ActionButtons::SyncData,			false);
	_actionButtons->setEnabled(ActionButtons::Close,			false);
}

void FileMenu::startFileEvent()
{
	FileEvent* event = qobject_cast<FileEvent*>(sender());
	if(!event)
		return;

	Log::log() << "[FileMenu::startFileEvent] START: event->operation()=" << event->operation() << ", event->isSuccessful()=" << event->isSuccessful() << std::endl;

	if (event->operation() == FileEvent::FileSyncData)
		_syncInFlight = true;

	if (_mainWindow)
		_mainWindow->fileEventRequestHandler(event);

}

void FileMenu::finalizeFileEvent()
{
	FileEvent* event = qobject_cast<FileEvent*>(sender());
	if(!event)
		return;

	//An event that never started (FileMenu::save's OSF failure path completes it on the spot) has
	//no request side behind it; finalizing it would run the failure handling twice.
	if(!event->isStarted())
	{
		event->cleanUp();
		return;
	}

	if(event->operation() != FileEvent::FileClose)
		setVisible(false); //If we just did something we are now done with the filemenu right? Except if we just closed a file

	if (event->operation() == FileEvent::FileSave || event->operation() == FileEvent::FileOpen)
	{
		if (event->isSuccessful() && !event->isTmp())
		{
			//  don't add database to the recent list
			if (!event->isDatabase())
			{
				_recentFiles->pushRecentFilePath(event->path());
				if (!event->isExample())
					_computer->addRecentFolder(event->path());
			}

			if(event->operation() == FileEvent::FileSave || (event->operation() == FileEvent::FileOpen && !event->isReadOnly()))
			{
				QString datafile = event->dataFilePath();
				if (datafile.isEmpty())
					datafile = QString::fromStdString(DataSetPackage::pkg()->dataFilePath());
				setCurrentDataFile(datafile);

				if	(	event->operation() == FileEvent::FileOpen
					&& !event->isReadOnly()
					&&	event->type() == FileTypeBase::jasp
					&& !DataSetPackage::pkg()->dataFileReadOnly()
					&&	DataSetPackage::pkg()->dataSet()->dataFileSynch()
				)
					DataSetPackage::pkg()->setSynchingExternally(true);
			}

			// all this stuff is a hack
			QFileInfo info(event->path());

			_computer->setFileName(info.dir() != QDir(AppDirs::autoSaveDir()) ? info.completeBaseName() : DataSetPackage::pkg()->autoSavedFileName());

			_currentFilePath		= event->path();
			_currentFileType		= event->type();

			_OSF->setProcessing(false);
		}
	}
	else if (event->operation() == FileEvent::FileSyncData)
	{
		_syncInFlight = false;

		if (event->isSuccessful())
		{
			_lastAutoSyncWarnMs = 0;
			_lastAutoSyncWarnMsg.clear();
			setCurrentDataFile(event->dataFilePath());
		}
		else
		{
			const QString errorMsg = !event->message().isEmpty() ? event->message() : event->getLastError();
			Log::log() << "Sync failed: " << errorMsg.toStdString() << std::endl;
		}
	}
	else if (event->operation() == FileEvent::FileClose)
	{
		_computer->clearFileName();
		_currentFilePath		= "";
		_currentFileType		= Utils::FileType::unknown;
        JaspEncryptionData::getInstance()->reset();
		clearSyncData();
	}

	_resourceButtons->setButtonEnabled(ResourceButtons::CurrentFile, !_currentDataFile->getCurrentFilePath().isEmpty());

	if (event->isSuccessful() && !event->isTmp())
	{
		switch(event->operation())
		{
		case FileEvent::FileOpen:
		case FileEvent::FileSave:
			enableButtonsForOpenedWorkspace(
						(!event->isReadOnly() && event->type() == Utils::FileType::jasp)
						&&
						(event->operation() == FileEvent::FileOpen && !DataSetPackage::pkg()->filePathIsNonSaveable(event->path()) ));
			break;

		case FileEvent::FileClose:
			Log::log() << "[FileMenu::finalizeFileEvent] FileClose operation" << std::endl;
			buttonsForEmptyWorkspace();
			setMode(FileEvent::FileOpen);
			break;

		default:
			Log::log() << "[FileMenu::finalizeFileEvent] Default case (operation=" << event->operation() << ")" << std::endl;
			//Do nothing?
			break;
		}
	}

	const bool isSyncEvent = (event->operation() == FileEvent::FileSyncData);
	const bool syncSucceeded = event->isSuccessful();

	if (_mainWindow)
		_mainWindow->fileEventRequestFinalize(event);

	event->cleanUp();

	if (isSyncEvent && _pendingSync)
	{
		_pendingSync = false;
		if (_watcherArmed && !_watchedFilePath.isEmpty() && DataSetPackage::pkg()->synchingExternally())
		{
			QFileInfo fi(_watchedFilePath);
			if (fi.exists())
			{
				const qint64 curMtimeMs = fi.lastModified().toMSecsSinceEpoch();
				const qint64 curSize    = fi.size();
				const bool shouldRetry = syncSucceeded
					? hasWatchedFileChangedSinceLastSync()
					: (curMtimeMs != _lastAttemptedMTimeMs || curSize != _lastAttemptedFileSize);
				if (shouldRetry)
					_syncDebounceTimer.start(std::max(_syncDebounceMs, 0));
			}
		}
	}
}

void FileMenu::syncDataFile(const QString& path, bool waitForExistence)
{
	bool autoSync = DataSetPackage::pkg()->synchingExternally();
	if (autoSync)
		setSyncRequest(path, waitForExistence);
	Log::log() << "[FileMenu::syncDataFile] END" << std::endl;
}

bool FileMenu::shouldShowSyncFailureWarning(const QString &errorMessage)
{
	if (!_lastSyncWasAuto)
		return true;

	constexpr qint64 kAutoSyncWarningCooldownMs = 10000;
	const qint64 nowMs = QDateTime::currentMSecsSinceEpoch();
	if (_lastAutoSyncWarnMs > 0
		&& (nowMs - _lastAutoSyncWarnMs) < kAutoSyncWarningCooldownMs
		&& errorMessage == _lastAutoSyncWarnMsg)
		return false;

	_lastAutoSyncWarnMs  = nowMs;
	_lastAutoSyncWarnMsg = errorMessage;
	return true;
}

void FileMenu::refresh()
{
	_resourceButtons->refresh();
	_actionButtons->refresh();
	_dataLibrary->refres();
}

void FileMenu::watchedDirectoryChanged(const QString &dirPath)
{
	Q_UNUSED(dirPath);

	if (!_watcherArmed || _watchedFilePath.isEmpty() || !DataSetPackage::pkg()->synchingExternally())
		return;

	QFileInfo fi(_watchedFilePath);
	if (!fi.exists())
	{
		// Excel's 4-step atomic save briefly renames the original file away before renaming the temp
		// file into place. Keep watching the parent directory so the rename-in event triggers sync.
		Log::log() << "[FileMenu::watchedDirectoryChanged] Target temporarily absent (mid-swap?): " << _watchedFilePath.toStdString() << std::endl;
		return;
	}

	// Re-arm the per-file watch if an atomic swap caused Qt to drop it.
	bool fileWatched = false;
	for (const QString &entry : _watcher.files())
	{
#ifdef _WIN32
		if (QDir::cleanPath(entry).compare(QDir::cleanPath(_watchedFilePath), Qt::CaseInsensitive) == 0)
#else
		if (QDir::cleanPath(entry) == QDir::cleanPath(_watchedFilePath))
#endif
		{
			fileWatched = true;
			break;
		}
	}
	if (!fileWatched)
		_watcher.addPath(_watchedFilePath);

	if (!hasWatchedFileChangedSinceLastSync())
		return;

	if (_syncDebounceMs > 0)
		_syncDebounceTimer.start(_syncDebounceMs);
	else
		onSyncDebounceTimeout();
}

void FileMenu::onSyncDebounceTimeout()
{
	if (_watchedFilePath.isEmpty() || !DataSetPackage::pkg()->synchingExternally())
		return;

	QFileInfo fi(_watchedFilePath);
	if (!fi.exists())
		return;

	qint64 curMtimeMs = -1;
	qint64 curSize    = -1;
	if (!hasWatchedFileChangedSinceLastSync(&curMtimeMs, &curSize))
		return;

	if (_syncInFlight)
	{
		Log::log() << "[FileMenu::onSyncDebounceTimeout] Sync already in flight; queueing pending sync" << std::endl;
		_pendingSync = true;
		return;
	}

	_lastAttemptedMTimeMs  = curMtimeMs;
	_lastAttemptedFileSize = curSize;
	_lastSyncWasAuto       = true;

	if (_mainWindow)
		_mainWindow->setCheckAutomaticSync(false);
	syncDataFile(_watchedFilePath, true);
}

void FileMenu::dataFileModifiedHandler(QString path)
{
	if (!DataSetPackage::pkg()->synchingExternally())
		return;

	if (_watchedFilePath.isEmpty() && !path.isEmpty())
		_watchedFilePath = QFileInfo(path).absoluteFilePath();

	if (_syncDebounceMs > 0)
		_syncDebounceTimer.start(_syncDebounceMs);
	else
		onSyncDebounceTimeout();
}

void FileMenu::analysisAdded(Analysis *analysis)
{
	_actionButtons->setEnabled(ActionButtons::Close,			true);
	_actionButtons->setEnabled(ActionButtons::SaveAs,			true);
    _actionButtons->setEnabled(ActionButtons::SaveAsEncrypt,		true);
	_actionButtons->setEnabled(ActionButtons::ExportResults,	true);
}

void FileMenu::workspaceModified()
{
	if(DataSetPackage::pkg()->isLoaded() && getCurrentFileType() == Utils::FileType::jasp && !DataSetPackage::pkg()->currentJaspFileIsNonSaveable())
		_actionButtons->setEnabled(ActionButtons::Save, DataSetPackage::pkg()->isModified());
}

void FileMenu::setSyncFile(FileEvent *event)
{
	if (event->isSuccessful())
		setCurrentDataFile(event->path());
}

void FileMenu::analysesExportResults()
{
	_computer->analysesExportResults();
}

void FileMenu::actionButtonClicked(const ActionButtons::FileOperation action)
{	
	switch (action)
	{
	case ActionButtons::FileOperation::Open:				setMode(FileEvent::FileOpen);			break;
	case ActionButtons::FileOperation::SaveAs:				setMode(FileEvent::FileSave);			break;
	case ActionButtons::FileOperation::ExportResults:		setMode(FileEvent::FileExportResults);	break;
	case ActionButtons::FileOperation::ExportData:  		setMode(FileEvent::FileExportData);		break;
	case ActionButtons::FileOperation::SyncData:			setMode(FileEvent::FileSyncData);		break;
	case ActionButtons::FileOperation::Close:				close();								break;
	case ActionButtons::FileOperation::Save:
		if (getCurrentFileType() == Utils::FileType::jasp && !DataSetPackage::pkg()->currentJaspFileIsNonSaveable())
			save();
		else
			setMode(FileEvent::FileSave);			
		break;
	case ActionButtons::FileOperation::New:
			newData();
		break;

	case ActionButtons::FileOperation::About:
		setVisible(false);
		showAboutRequest();
		break;

	case ActionButtons::FileOperation::Contact:
		setVisible(false);
		showContactRequest();
		break;


	case ActionButtons::FileOperation::Community:
		setVisible(false);
		showCommunity();
		break;

	default:
		break;
	}
}

void FileMenu::resourceButtonClicked(const int buttonType)
{
	switch(buttonType)
	{
	case ResourceButtons::OSF:
		_OSF->attemptToConnect();
		break;

	case ResourceButtons::AutoSaves:
		_autoSaves->listModel()->refresh();
		break;

	case ResourceButtons::Batch:
		_batch->refresh();
		break;
	}

}

void FileMenu::showAboutRequest()
{
	emit showAbout();
}

void FileMenu::showContactRequest()
{
	emit showContact();
}

void FileMenu::setSyncRequest(const QString& path, bool waitForExistence)
{
	if (path.isEmpty() || !DataSetPackage::pkg()->hasDataSet() || !checkSyncFileExists(path, waitForExistence))
		return;

	emit syncRequestDispatched(path);

	FileEvent *event = new FileEvent(this, FileEvent::FileSyncData);
	event->setPath(path);
	event->starts();
}

bool FileMenu::checkSyncFileExists(const QString &path, bool waitForExistence)
{
	if (path.startsWith("http"))
		return true;

	auto checkExists = [](const QString& path) { return QFileInfo::exists(path); };
	auto checkNotEmpty = [](const QString& path) { return Utils::getFileSize(path.toStdString()) > 0; };

	auto checkFn = [&](std::function<bool(const QString&)> fn)
	{
		if (!waitForExistence) return fn(path);

		for (int i = 0; i < 10; i++)
		{
			if (fn(path))	return true;
			Utils::sleep(100);
		}
		return false;
	};

	bool result = checkFn(checkExists) && checkFn(checkNotEmpty);

	if (!result)
	{
		Log::log() << "Could not find a valid Sync file in " << path << std::endl;
		// For watcher-driven syncs (waitForExistence == true), do NOT tear down the watcher or
		// clear the synced file path: Excel/OneDrive atomic saves can leave the file transiently
		// absent or 0 bytes before replacing it.
		if (!waitForExistence)
			clearSyncData();
	}

	return result;
}


void FileMenu::clearSyncData()
{
	setDataFileWatcher(false); // must be done before setting the current to empty.
	_watchedFilePath.clear();
	_watchedDirPath.clear();
	_lastSyncedMTimeMs     = -1;
	_lastSyncedFileSize    = -1;
	_lastAttemptedMTimeMs  = -1;
	_lastAttemptedFileSize = -1;
	_currentDataFile->setCurrentFilePath(QString());
}

bool FileMenu::clearOSFFromRecentList(QString path)
{
	return OnlineDataManager::determineProvider(path) != OnlineDataManager::OSF;
}

void FileMenu::setVisible(bool visible)
{
	if (_visible == visible)
		return;

	_visible = visible;
	emit visibleChanged(_visible);

	if(!_visible)
	{
		_resourceButtons->setSelectedButton(ResourceButtons::None);
		_actionButtons->setSelectedAction(ActionButtons::None);
	}
}

void FileMenu::showFileOpenMenu()
{
	setVisible(true);
	_actionButtons->setSelectedAction(ActionButtons::Open);
}

void FileMenu::showPreferences()
{
	setVisible(true);
	_actionButtons->setSelectedAction(ActionButtons::Preferences);
}

void FileMenu::showAdvancedPreferences()
{
	setVisible(true);
	_actionButtons->setSelectedAction(ActionButtons::Preferences);
	_resourceButtons->setSelectedButton(ResourceButtons::PrefsAdvanced);
}

void FileMenu::exportResultsInteractive()
{
	actionButtonClicked(ActionButtons::ExportResults);
	_computer->browseMostRecent();
}
