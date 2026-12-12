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


#ifndef DYNAMICMODULE_H
#define DYNAMICMODULE_H

#include <set>
#include <QDir>
#include <QFile>
#include <QObject>
#include "version.h"
#include <QFileInfo>
#include <QDateTime>
#include <QQmlEngine>
#include <json/json.h>
#include "analysisentry.h"
#include "qutils.h"
#include "enginedefinitions.h"
#include "upgrader/upgradeDefinitions.h"
#include "enginedefinitions.h"

class TestAll;

namespace Modules
{

typedef std::set<std::string> stringset;
typedef std::map<std::string, Modules::DynamicModule*> ModulesMap;


struct ModuleException : public std::runtime_error
{
	ModuleException(std::string moduleName, std::string problemDescription);
	
	std::string moduleName, problemDescription;
};

class Description;
class Upgrades;
class DataLibraryDescription;

///
/// Contains all relevant information for a single (dynamic) module
/// These can be either included with the jasp installation or installed later.
class DynamicModule : public QObject
{
	Q_OBJECT
	Q_PROPERTY(QString		installLog			READ installLog										NOTIFY installLogChanged		)
	Q_PROPERTY(QString		status				READ statusQ										NOTIFY statusChanged			)
	Q_PROPERTY(bool			installed			READ installed			WRITE setInstalled			NOTIFY installedChanged			)
	Q_PROPERTY(bool			installing			READ installing			WRITE setInstalling			NOTIFY installingChanged		)
	Q_PROPERTY(bool			initialized			READ initialized		WRITE setInitialized		NOTIFY initializedChanged		)
	Q_PROPERTY(bool			isBundled			READ isBundled			WRITE setBundled			NOTIFY bundledChanged			)
	Q_PROPERTY(bool			isCommon			READ isCommon			WRITE setIsCommon			NOTIFY isCommonChanged			)
	Q_PROPERTY(bool			isDevMod			READ isDevMod										CONSTANT						)
	Q_PROPERTY(bool			readyForUse			READ readyForUse									NOTIFY readyForUseChanged		)
	Q_PROPERTY(QStringList	importsR			READ importsRQ										NOTIFY importsRChanged			)
	Q_PROPERTY(bool			error				READ error											NOTIFY errorChanged				)
	Q_PROPERTY(QString		title				READ titleQ											NOTIFY titleChanged				)

public:
	//To do make the constructors less misleading (std::string vs QString does not do the same thing at all!) Some kind of a static MakeDynamicModule function and making the constructors private should do the trick
	///This constructor takes the path to an installed jasp-module as path (aka a directory that contains a library of R packages, one of which is the actual module with QML etc)
	explicit DynamicModule(QString moduleDirectory, QObject *parent, bool isBundled, bool isCommon);

	///This constructor takes the path to an R-package as first argument, this R-package must also be a jasp-module and will be installed to the app-directory for the particular OS it runs on.
	explicit DynamicModule(QQmlContext * context, std::string modulePackageFile, QObject *parent, bool unpack = true);

	///This constructor is meant specifically for development modules initialized form a libpaths
	explicit DynamicModule(QObject *parent, QQmlContext * context, QString libpath, bool isDevMod = true);


	~DynamicModule() override
	{
		for(auto * entry : _menuEntries)
			delete entry;
		_menuEntries.clear();
	}


	static std::string  developmentModuleName()			{ return _developmentModuleName;	}
	static std::string  defaultDevelopmentModuleName()  { return "DevelopmentModule";		}
	static std::wstring defaultDevelopmentModuleNameW() { return L"DevelopmentModule";		}
	static std::string	getQmlDescriptionFilename()		{ return "Description.qml";			}
	static std::string	getQmlUpgradesFilename()		{ return "Upgrades.qml";			}
	static QString		getQmlDataLibraryFilename()		{ return "DataLibrary.qml";			}
	static QFileInfo	developmentModuleFolder();
	static bool			isDescriptionFile(const std::string & filename);
	static bool			isDescriptionFile(const QString		& filename);

	const std::string &	name()				const { return _name;									}
	QString				nameQ()				const { return QString::fromStdString(name());			}
	std::string			title()				const { return (isDevMod() ? "Dev: " : "") + _title;	}
	QString				titleQ()			const { return QString::fromStdString(title());			}
	bool				requiresData()		const { return AnalysisEntry::requiresDataEntries(_menuEntries); }
	const QString	&	author()			const;
	const Version	&	version()			const;
	const Version	&	minJaspVersion()	const { return _minJaspVersion;							}
	const Version	&	maxJaspVersion()	const { return _maxJaspVersion;							}
	bool				isCompatibleWithJasp(const Version & jaspVersion)	const;
	void				checkJaspVersion()	const;
	const QUrl		&	website()			const;
	const QString	&	license()			const;
	const QString	&	maintainer()		const;
	const QString	&	description()		const;
	Description		*	descriptionQml()	const { return _description;							}
	std::string			modulePackage()		const { return _modulePackage;							}
	bool				isCommon()			const { return _isCommon;								}
	bool				hasWrappers()		const { return _hasWrappers;							}
	bool				useSubMenus()		const;
	bool				isDevMod()			const { return _isDeveloperMod;							}
	bool				isSource()			const { return _isSource;								}
	bool				error()				const { return _status == moduleStatus::error;			}
	bool				readyForUse()		const { return _status == moduleStatus::readyForUse;	}
	bool				installNeeded()		const { return _status == moduleStatus::installNeeded;	}
	QString				moduleRLibrary()	const { return  _moduleFolder.absolutePath();			}
	const stringset &	importsR()			const { return _importsR;						}
	QStringList			importsRQ()			const { return tql(_importsR);					}
	
	std::string			getLibPathsToUse()	const;
	std::string			getPkgMapToUse()	const;	//!<Named R vector pkg => lib dir (or "character(0)"), sent with the module-load request for the find.package map fast-path
	void				setIsCommon(bool common);

	bool				requiresModule(const std::string & moduleName) { return _importsR.count(moduleName) > 0; }

	std::string			moduleInstFolder()									const; //Where is the "inst" folder?
	std::string			qmlFilePath(	const std::string & qmlFileName)	const;
	std::string			qmlFolder()											const;
	std::string			iconFilePath(std::string whichIcon = "")			const;
	std::string			iconFolder()										const;
	std::string			rModuleCall(	const std::string & function)		const;
	QString				helpFolderPath()									const;
	QString				instFilePath(const QString & name, bool searchInRootFolder = false) const;

	bool						hasDataLibrary()								const { return !dataLibraryFolder().isEmpty(); }
	const QString			&	dataLibraryFolder()								const; ///< Canonical folder of the DataLibrary.qml of the module, empty if it has none
	DataLibraryDescription	*	dataLibrary(QQmlContext * context);

	std::string			generateModuleLoadingR(bool shouldReturnSucces = true);
	std::string			generateModuleUnloadingR();
	std::string			generateModuleUninstallingR();

	Json::Value			requestJsonForPackageLoadingRequest();
	Json::Value			requestJsonForPackageUninstallingRequest();

	void				setInstalled(bool installed);
	void				setInstallingSucces(bool succes);
	void				setReadyForUse();
	void				setStatus(moduleStatus newStatus);

	const AnalysisEntries & menu()		const	{ return _menuEntries; }

	AnalysisEntry*		retrieveCorrespondingAnalysisEntry(const Json::Value & jsonFromJaspFile)	const;
	AnalysisEntry*		retrieveCorrespondingAnalysisEntry(const std::string & codedReference)		const;
	Json::Value			asJsonForJaspFile(const std::string & function)								const;

	static std::string	succesResultString() { return "succes!"; }

	QString			installLog()	const	{ return QString::fromStdString(_installLog);	}
	QString			statusQ();
	moduleStatus	status()		const	{ return _status;		}

	bool shouldUninstallPackagesInRForUninstall();

	bool installed()	const { return _installed;		}
	bool installing()	const { return _installing;		}
	bool initialized()	const { return _initialized;	}
	bool isBundled()	const { return _bundled;		}

	void initialize(QQmlContext * context);
	void loadDescriptionQml(QQmlContext * context, const QString		& descriptionTxt,	const QUrl		& url);
	void loadDESCRIPTION(		  QString		  descriptionText);
	void loadUpgradesQML(	QQmlContext * context, const QString		& upgradesTxt,		const QUrl		& url);
	bool hasUpgradesToApply(const std::string	& function,			const Version	& version);
	void applyUpgrade(		const std::string	& function,			const Version	& version, Json::Value & analysesJson, UpgradeMsgs & msgs, StepsTaken & stepsTaken, bool sparseOptions = false);

	/// Brings options that were written for `fromVersion` of `function` up to date with the Upgrades.qml of this module, one Upgrade after the other.
	/// This is what R syntax needs (AnalysisForm::upgradeRSyntaxOptions): only the module of the analysis itself is involved, so no Upgrader and no ModulesMap.
	/// Returns whether any Upgrade was applied, `function` is then the (possibly renamed) function the options are now meant for. Throws upgradeError when an upgrade loops.
	bool upgradeOptions(	std::string			& function,			const Version	& fromVersion, Json::Value & options, UpgradeMsgs & msgs);

	void loadDescriptionFromFolder(									QQmlContext * context, const std::string & folderPath, bool onlyIfNotLoadedYet = true);
	void loadDescriptionFromArchive(								QQmlContext * context, const std::string & archivePath);
	void loadRequiredModulesFromFolder(								const std::string & folderPath)			{ loadRequiredModulesFromDESCRIPTIONTxt( tq( getDESCRIPTIONFromFolder ( folderPath  ) ) ); }
	void loadRequiredModulesFromArchive(							const std::string & archivePath)		{ loadRequiredModulesFromDESCRIPTIONTxt( tq( getDESCRIPTIONFromArchive( archivePath ) ) ); }
	void loadRequiredModulesFromDESCRIPTIONTxt(						const QString	  & DESCRIPTION);
	static QString		getFileFromFolder(							const QString     & filepath,	const QString     & searchMe);
	static std::string	getFileFromFolder(							const std::string & folderPath, const std::string & searchMe);
	static std::string	getDESCRIPTIONFromArchive(					const std::string & archivePath);
	static std::string	getDESCRIPTIONFromFolder(					const std::string & folderPath);
	static std::string	getDescriptionQmlFromArchive(				const std::string & archivePath);
	static std::string	getDescriptionQmlFromFolder(				const std::string & folderPath);
	static std::string	extractPackageNameFromArchive(				QQmlContext * context, const std::string & archivePath);
	static std::string	extractPackageNameFromFolder(				QQmlContext * context, const std::string & folderPath);
	static std::string	extractPackageNameFromDESCRIPTIONTxt(		const std::string & DESCRIPTION);
	static std::string	extractPackageNameFromDescriptionQmlTxt(	QQmlContext * context, const std::string & descriptionQmlTxt);
	static std::string	extractPackageNameFromDescriptionJsonTxt(	const std::string & descriptionJsonTxt);

	///Make sure url ends with the actual filename of the qml you are loading, otherwise translations will not work! Also make it with QUrl::fromLocalFile otherwise Windows messes things up
	static Description	* instantiateDescriptionQml(QQmlContext * context, const QString & descriptionTxt, const QUrl & url, const std::string & moduleName);
	static Upgrades		* instantiateUpgradesQml(	QQmlContext * context, const QString & upgradesTxt,	const QUrl & url, const std::string & moduleName);

	std::string toString();
	void loadInfoFromDescriptionItem(Description * description);
	void preprocessMarkdownHelp(QString & md) const;

public slots:
	void reloadDescription(QQmlContext * context);
	void setInstalling(			bool		installing);
	void setInitialized(		bool		initialized);
	void setBundled(			bool		isBundled);
	void setInstallLog(			std::string installLog);
	void setImportsR(			stringset	importsR);

signals:
	void		installLogChanged();
	void		loadLogChanged();
	void		statusChanged();
	void		requiredPackagesChanged();
	void		readyForUseChanged();
	void		loadedChanged(		bool loaded);
	void		installedChanged(	bool installed);
	void		loadingChanged(		bool loading);
	void		installingChanged(	bool installing);
	void		initializedChanged(	bool initialized);
	void		bundledChanged(		bool isBundled);
	void		registerForInstalling(const std::string & moduleName);
	void		descriptionReloaded(Modules::DynamicModule * dynMod);
	void		dataLibraryChanged();
	void		importsRChanged();
	void		errorChanged(bool error);
	void		readyChanged(bool ready);	
	void		titleChanged();
	void		isCommonChanged(bool);
	
private:
	QFileInfo			_moduleFolder;
	moduleStatus		_status				= moduleStatus::initializing;
	std::string			_name,
						_title,
						_icon,
						_installLog			= "",
						_modulePackage		= "";
	bool				_installing			= false,
						_installed			= false,
						_isDeveloperMod		= false,
						_isSource			= false,
						_initialized		= false,
						_bundled			= false,
						_isCommon			= false,
						_hasWrappers		= false;
	Version				_minJaspVersion,
						_maxJaspVersion;
	AnalysisEntries		_menuEntries;
	stringset			_importsR;
	Description		*	_description		= nullptr;
	Upgrades		*	_upgrades			= nullptr;
	DataLibraryDescription	*	_dataLibrary			= nullptr;
	bool						_dataLibraryLoadTried	= false;
	mutable QString				_dataLibraryFolder;
	mutable bool				_dataLibraryFolderSet	= false;

	static std::string			_developmentModuleName;

	friend class ::TestAll; ///< marks a test module as the development module (Upgrade::isModuleDev) without a developer-mode library path
	static const std::string	_moduleDirPostfix;

	QString patchLibPathHelperFunc(QString libpath);
	void	resetDataLibrary();
};


}

#endif // DYNAMICMODULE_H
