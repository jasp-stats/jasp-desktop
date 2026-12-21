//
// Copyright (C) 2018 University of Amsterdam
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

#include "osf.h"
#include <QRegularExpression>
#include <QQmlEngine>
#include <QFileInfo>


#include "utilities/settings.h"
#include "qutils.h"
#include "utilities/messageforwarder.h"
#include "auth/secretvault.h"
#include "osf/onlineusernodeosf.h"
#include "filemenu.h"

namespace {

/// The vault slot of the remembered OSF password: one stable key, overwritten
/// when the password changes and cleared whenever the password is forgotten.
QString osfPasswordVaultKey()
{
	return SecretVault::key({ QStringLiteral("OSF") }, QStringLiteral("password"));
}

/// The remembered OSF password, with a one-time lazy migration out of the
/// legacy store: vault first, else decrypt the legacy value (obfuscated
/// QSettings, SimpleCrypt with a key shipped in the repo) and copy it into the
/// vault. The legacy value is deliberately *not* removed after a successful
/// copy: OnlineDataManager still reads and re-seeds it for the reconnect path
/// (OSFFileSystem::attemptToConnect goes through OnlineDataManager::getPassword),
/// so removing it here would only break auto-reconnect for one session and be
/// undone by the next login. Its removal belongs to the OnlineDataManager
/// migration, which must precede any cleanup of the OSF_PASSWORD setting.
QString loadRememberedOsfPassword(const QString &legacyEncrypted, bool rememberMe)
{
	const QString vaultKey = osfPasswordVaultKey();

	const QByteArray stored = SecretVault::read(vaultKey);
	if (!stored.isEmpty())
		return QString::fromUtf8(stored);

	const QString legacyPlain = decrypt(legacyEncrypted);

	//Migrate into the vault only when the user actually asked to be remembered. Without
	//this gate the chain "remember-me OFF + manual login (ODM::savePassword re-seeds the
	//legacy key unconditionally) + one unclean exit (legacy survives) + next start
	//migrates -> every clean exit wipes legacy but never the vault" would persist the
	//password in the keychain indefinitely against the user's explicit choice.
	if (!legacyPlain.isEmpty() && rememberMe)
		SecretVault::write(vaultKey, legacyPlain.toUtf8(), SecretVault::Degrade::ToEncryptedSettings);

	return legacyPlain;
}

} // namespace

OSF::OSF(FileMenu *parent): FileMenuObject(parent)
{

	setBreadCrumbs(new OSFBreadCrumbsListModel(this, QChar('/')));

	_osfFileSystem = new OSFFileSystem(parent , OSFFileSystem::rootelementname);

	setListModel(new OSFListModel(this, _osfFileSystem, _osfBreadCrumbsListModel));

	connect(parent,                     &FileMenu::modeChanged,                         this,           &OSF::onModeChanged);
	connect(_osfFileSystem,				&OSFFileSystem::authenticationSucceeded,		this,			&OSF::updateUserDetails);
	connect(_osfFileSystem,				&OSFFileSystem::authenticationFailed,			this,			&OSF::authenticationeFailed);
	connect(_osfFileSystem,				&OSFFileSystem::authenticationClear,			this,			&OSF::updateUserDetails);
	connect(_osfFileSystem,				&OSFFileSystem::entriesChanged,					this,			&OSF::resetOSFListModel);
	connect(_osfFileSystem,				&OSFFileSystem::stopProcessing,					this,			&OSF::stopProcessing);
	connect(_osfListModel,				&OSFListModel::startProcessing,					this,			&OSF::startProcessing);
	connect(_osfFileSystem,				&OSFFileSystem::newLoginRequired,				this,			&OSF::newLoginRequired);

	connect(this,						&OSF::openFileRequest,							this,			&OSF::notifyDataSetOpened);
	connect(_osfBreadCrumbsListModel,	&OSFBreadCrumbsListModel::crumbIndexChanged,	_osfListModel,	&OSFListModel::changePathCrumbIndex);


	_mRememberMe	= Settings::value(Settings::OSF_REMEMBER_ME).toBool();
	_mUserName		= Settings::value(Settings::OSF_USERNAME).toString();
	_mPassword		= loadRememberedOsfPassword(Settings::value(Settings::OSF_PASSWORD).toString(), _mRememberMe);

	setShowfiledialog(false);
	setProcessing(false);

	_sortedMenuModel = new SortMenuModel(_osfFileSystem, {Sortable::None, Sortable::SortByNameAZ, Sortable::SortByNameZA, Sortable::SortByDate});
	_sortedMenuModel->setCurrentEntry(static_cast<Sortable::SortType>(Settings::value(Settings::OSF_SORTORDER).toInt()));
}

void OSF::setLoggedin(const bool loggedin)
{
	if(_mLoggedin == loggedin)
		return;

	_mLoggedin =  loggedin;
	emit loggedinChanged();

}

void OSF::setProcessing(const bool processing)
{
	if(_mProcessing == processing)
		return;

	_mProcessing = processing;
	emit processingChanged();
}

void OSF::setSavefilename(const QString &savefilename)
{
	if(_mSaveFileName == savefilename)
		return;

	_mSaveFileName = savefilename;
	emit savefilenameChanged();
}

void OSF::setSavefoldername(const QString &savefoldername)
{
	if(_mSaveFolderName == savefoldername)
		return;

	_mSaveFolderName = savefoldername;
	emit savefoldernameChanged();
}

void OSF::setShowfiledialog(const bool showdialog)
{
	if(_mShowFileDialog == showdialog)
		return;

	_mShowFileDialog = showdialog;
	emit showfiledialogChanged();
}

void OSF::setRememberme(const bool rememberme)
{
	if (_mRememberMe ==  rememberme)
		return;

	_mRememberMe = rememberme;

	emit remembermeChanged();

	Settings::setValue(Settings::OSF_REMEMBER_ME, _mRememberMe);

	if (!_mRememberMe)
	{
		Settings::remove(Settings::OSF_USERNAME);
		Settings::remove(Settings::OSF_PASSWORD);
		SecretVault::remove(osfPasswordVaultKey());
	}
	else
	{
		Settings::setValue(Settings::OSF_USERNAME, _mUserName);
		SecretVault::write(osfPasswordVaultKey(), _mPassword.toUtf8(), SecretVault::Degrade::ToEncryptedSettings);
		//OnlineDataManager::getPassword (OSFFileSystem::attemptToConnect) still reads the
		//LEGACY key for auto-reconnect and refuses to connect when it is empty: keep
		//seeding it until onlinedatamanager.cpp is migrated to the vault. Writing only
		//the vault here would silently break reconnect after an off->on toggle.
		if(!_mPassword.isEmpty())
		{
			Settings::setValue(Settings::OSF_PASSWORD, encrypt(_mPassword));
			Settings::setValue(Settings::OSF_ENCRYPTION, SimpleCryptEncryption);
		}
	}

	Settings::sync();

}

void OSF::setUsername(const QString &username)
{
	if (_mUserName == username)
		return;

	_mUserName = username;
	emit usernameChanged();

	if (_mRememberMe)
		Settings::setValue(Settings::OSF_USERNAME, _mUserName);
	else
		Settings::remove(Settings::OSF_USERNAME);

	Settings::sync();
}

void OSF::setPassword(const QString &password)
{
	if (_mPassword == password)
		return;

	_mPassword = password;
	emit passwordChanged();

	if (_mRememberMe)
	{
		//The remembered password goes to the platform credential store.
		SecretVault::write(osfPasswordVaultKey(), password.toUtf8(), SecretVault::Degrade::ToEncryptedSettings);
	}
	else
	{
		Settings::remove(Settings::OSF_PASSWORD);
		SecretVault::remove(osfPasswordVaultKey());
	}

	Settings::sync();

}

void OSF::checkErrorMessageOSF(QNetworkReply *reply)
{
	QNetworkReply::NetworkError error = reply->error();

	if (error != QNetworkReply::NoError)
	{
		QString err = reply->errorString();

		switch(error)
		{
		case QNetworkReply::AuthenticationRequiredError:	err = tr("Username and/or password are not correct. Please try again.");		break;
		case QNetworkReply::HostNotFoundError:				err = tr("OSF service not available. Please check your internet connection.");	break;
		case QNetworkReply::TimeoutError:					err = tr("Connection Timeout error. Please check your internet connection.");	break;
		default:											err = tr("Unknown error");														break;
		}

		MessageForwarder::showWarning(tr("OSF Error"), err);
	}
}

void OSF::setOnlineDataManager(OnlineDataManager *odm)
{
	_odm = odm;
	_osfFileSystem->setOnlineDataManager(_odm);

	connect(_odm, SIGNAL(startUploading()), this, SLOT(startProcessing()));
	connect(_odm, SIGNAL(finishedUploading()), this, SLOT(stopProcessing()));
}

void OSF::attemptToConnect()
{
	if (!processing())
	{
		setProcessing(true);
		_osfFileSystem->attemptToConnect();
		setLoggedin(_osfFileSystem->isAuthenticated());
	}
}

void OSF::setCurrentFileName(QString currentFileName)
{
	_currentFileName = currentFileName;
	setSavefilename(currentFileName);
}

void OSF::onModeChanged(FileEvent::FileMode mode)
{
	setShowfiledialog(mode == FileEvent::FileExportResults || mode == FileEvent::FileGenerateData || mode == FileEvent::FileExportData || mode == FileEvent::FileSave);
}

SortMenuModel *OSF::sortedMenuModel() const
{
	return _sortedMenuModel;
}

//private slots

void OSF::notifyDataSetSelected(QString path)
{
	setSavefilename(QFileInfo(path).fileName());
}


void OSF::notifyDataSetOpened(QString path)
{
	OSFFileSystem::OnlineNodeData nodeData = _osfFileSystem->getNodeData(path);
	openSaveFile(nodeData.nodePath, nodeData.name, path);
}

void OSF::authenticationeFailed(QString message)
{
	MessageForwarder::showWarning(tr("Login"), message);
}

void OSF::saveClicked()
{
	OSFFileSystem::OnlineNodeData currentNodeData = _osfFileSystem->currentNodeData();

	if (currentNodeData.canCreateFiles == false)
	{
		if (currentNodeData.level == 0)			MessageForwarder::showWarning(tr("Projects"),			tr("Files cannot be added to the projects list.\n\nTo add a new project please use the online OSF services."));
		else if (currentNodeData.level == 1)	MessageForwarder::showWarning(tr("Data Providers"),		tr("Files cannot be added to a projects data providers list.\n\nTo add a new data provider (eg. google drive) please use the online OSF services."));
		else									MessageForwarder::showWarning(currentNodeData.name,		tr("Files cannot be added to '%1' for an unknown reason.").arg(currentNodeData.name));
		return;
	}

	QString filename = _mSaveFileName;

	if (checkEntryName(filename, "File", true) == false)
		return;

	QString path;

	if (_osfFileSystem->hasFileEntry(filename.toLower(), path))
	{
		bool storedata = (mode() == FileEvent::FileSave || mode() == FileEvent::FileExportResults || mode() == FileEvent::FileExportData);

		if (storedata && !MessageForwarder::showYesNo(
					tr("Overwrite file"),
					tr("A file named '%1' already exists here on OSF.\nIf you continue it will be replaced by a new version of your file.\n\nDo you want to continue?").arg(filename)))
			return;

		notifyDataSetOpened(path);
	}
	else
		openSaveFile(currentNodeData.nodePath, filename, _osfFileSystem->path());
}

void OSF::openSaveFile(const QString & nodePath, const QString & filename, const QString & osfPath)
{
	bool storedata = (mode() == FileEvent::FileSave || mode() == FileEvent::FileExportResults || mode() == FileEvent::FileExportData);

	FileEvent *event = new FileEvent(this, mode());

	event->setOsfPath(osfPath);

	setProcessing(true);

	if (event->setPath(nodePath + "#file://" + filename))
	{
		if (storedata)
		{
			setSavefilename(filename);

            connect(event, &FileEvent::completed, this, &OSF::openSaveCompleted);
		}
	}
	else
	{
		MessageForwarder::showWarning(tr("File Types"), event->getLastError());
		event->setComplete(false, tr("Failed to open file from OSF"));
		setProcessing(false); //every exit path must reset this, else the OSF page stays stuck on the spinner (only Logout escapes)
		return;
	}

	event->starts();
}

void OSF::userDetailsReceived()
{
	OnlineUserNode *userNode = qobject_cast<OnlineUserNode*>(sender());

	userNode->deleteLater();
}

void OSF::openSaveCompleted()
{
    FileEvent* event = qobject_cast<FileEvent*>(sender());
	if(!event)
		return;

	if (event->isSuccessful())
		_osfFileSystem->refresh();

	setProcessing(false);
}


void OSF::updateUserDetails()
{
	if (_osfFileSystem->isAuthenticated())
	{
		OnlineUserNode *userNode = _odm->getOnlineUserData("https://api.osf.io/v2/users/me/", "fsbmosf");

		userNode->initialise();

		connect(userNode, &OnlineDataNode::finished , this, &OSF::userDetailsReceived);

		setLoggedin(true);
	}
	else
	{
		setLoggedin(false);
	}

}

void OSF::newFolderCreated()
{
	OnlineDataNode *node = qobject_cast<OnlineDataNode *>(sender());

	if (node->error())
		MessageForwarder::showWarning("", tr("An error occured and the folder could not be created."));
	else
		_osfFileSystem->refresh();

	setSavefoldername(QString());
	setProcessing(false);
}

void OSF::newFolderClicked()
{
	OSFFileSystem::OnlineNodeData currentNodeData = _osfFileSystem->currentNodeData();

	if (currentNodeData.canCreateFolders == false)
	{
		if (currentNodeData.level == 0)			MessageForwarder::showWarning(tr("Projects"),			tr("A new folder cannot be added to the projects list.<br>To add a new project please use the online OSF services."));
		else if (currentNodeData.level == 1)	MessageForwarder::showWarning(tr("Data Providers"),		tr("A new folder cannot be added to a projects data providers list.<br>To add a new data provider (eg. google drive) please use the online OSF services."));
		else									MessageForwarder::showWarning(currentNodeData.name,		tr("A new folder cannot be added to '%1' for an unknown reason.").arg(currentNodeData.name));

		return;
	}

	QString name = savefoldername();
	bool ok = checkEntryName(name, tr("Folder"), false);

	if (ok)
	{
		//Detect an already existing folder before anything else: no node is created for it, so
		//newFolderCreated would never fire and processing would stay stuck.
		if (_osfFileSystem->hasFolderEntry(name.toLower()))
		{
			MessageForwarder::showWarning(tr("Folder"), tr("A folder with the name '%1' already exists.\nPlease choose a different name.").arg(name));
			return;
		}

		setProcessing(true);

		emit newFolderRequested(name);

		OnlineDataNode *node = _odm->createNewFolderAsync(_osfFileSystem->currentNodeData().nodePath + "#folder://" + name, name, "createNewFolder");
		connect(node, &OnlineDataNode::finished , this, &OSF::newFolderCreated);
	}
}

void OSF::closeFileDialog()
{
	setShowfiledialog(false);
}

void OSF::newLoginRequired()
{
	_osfFileSystem->clearAuthentication();		//drops the remembered password from the legacy store (OnlineDataManager::removePassword)
	SecretVault::remove(osfPasswordVaultKey());	//the stored password just expired: forget it, exactly like the legacy store does
	_osfFileSystem->refresh();
	_osfBreadCrumbsListModel->indexChanged(0);
	setLoggedin(false);
	setProcessing(false);
}

void OSF::handleAuthenticationResult(bool success)
{
	_osfFileSystem->updateAuthentication(success);

	if(!success)
	{
		_odm->removePassword(OnlineDataManager::OSF);
		SecretVault::remove(osfPasswordVaultKey());	//the remembered password just failed to authenticate: forget it (removePassword only clears the legacy store)
		Settings::sync();
	}

	setProcessing(false);
}

void OSF::resetOSFListModel()
{
	_osfListModel->reload();
	setProcessing(false);
}

// public slots
void OSF::logoutClicked()
{
	_osfFileSystem->clearAuthentication();		//drops the remembered password from the legacy store (OnlineDataManager::removePassword)
	SecretVault::remove(osfPasswordVaultKey());	//logging out forgets the password, so the vault keeps no copy either
	_osfFileSystem->refresh();
	_osfBreadCrumbsListModel->indexChanged(0);

	setLoggedin(false);
	setProcessing(false);
}

void OSF::loginRequested(const QString &username, const QString &password)
{

	if  (password == "" || username =="" )
	{
		MessageForwarder::showWarning(tr("Login"), tr("User or password cannot be empty."));
		return;
	}

	setProcessing(true);

	_odm->saveUsername(OnlineDataManager::OSF, username);
	_odm->savePassword(OnlineDataManager::OSF, password);
	_odm->setAuthentication(OnlineDataManager::OSF, username, password);

	OnlineUserNodeOSF *userNode = (OnlineUserNodeOSF *)_odm->getOnlineUserData("https://api.osf.io/v2/users/me/", "fsbmosf");
	userNode->login();

	connect(userNode, &OnlineUserNodeOSF::authenticationResult, this, &OSF::handleAuthenticationResult);

}

void OSF::openFile(const QString &path)
{
	emit openFileRequest(path);
}

void OSF::saveFile(const QString &name)
{
	_mSaveFileName = name;
	saveClicked();

}

void OSF::saveFolder(const QString &name)
{
	_mSaveFolderName = name;
	newFolderClicked();
}

void OSF::startProcessing()
{
	setProcessing(true);
}

void OSF::stopProcessing()
{
	setProcessing(false);
}

//private
bool OSF::checkEntryName(QString name, QString entryTitle, bool allowFullStop)
{
	if (name.trimmed() == "")
	{
		MessageForwarder::showWarning(tr("Entry name cannot be empty."));
		return false;
	}
	else
	{
		QRegularExpression r("[^\\w\\s" + (QString)(allowFullStop ? "\\.-" : "-") + "]");
		if (r.match(name).hasMatch())
		{
			MessageForwarder::showWarning(tr("%1 name can only contain the following characters A-Z a-z 0-9 _ %2").arg(entryTitle).arg((allowFullStop ? ". -" : "-")));
			return false;
		}
	}

	return true;
}


void OSF::setListModel(OSFListModel * listModel)
{
	if (_osfListModel == listModel)
		return;

	_osfListModel = listModel;

	connect(_osfListModel, &OSFListModel::openFileRequest, this, &OSF::openFileRequest);

	emit listModelChanged(_osfListModel);
}

void OSF::setBreadCrumbs(OSFBreadCrumbsListModel * breadCrumbs)
{
	if (_osfBreadCrumbsListModel == breadCrumbs)
		return;

	_osfBreadCrumbsListModel = breadCrumbs;
	emit breadCrumbsChanged(_osfBreadCrumbsListModel);
}
