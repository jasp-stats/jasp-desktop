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


#include "log.h"
#include <QThread>
#include "qutils.h"
#include <iostream>
#include <QQmlContext>
#include <QQmlIncubator>
#include "dynamicmodule.h"
#include <QRegularExpression>
#include "utilities/extractarchive.h"
#include "utilities/messageforwarder.h"
#include "description/description.h"
#include "datalibrary/datalibrarydescription.h"
#include "upgrader/upgrades.h"
#include "utilities/appdirs.h"
#include "utilities/qmlutils.h"
#include "preferencesmodelbase.h"
#include "appinfo.h"

#ifdef __APPLE__
#include "otoolstuff.h"
#include <filesystem>
#endif

namespace Modules
{

ModuleException::ModuleException(std::string moduleName, std::string problemDescription)
	: std::runtime_error("Module \"" + moduleName + "\" had a problem: " + problemDescription), moduleName(moduleName), problemDescription(problemDescription)
{}

const char * standardRIndent = "  ";

std::string DynamicModule::_developmentModuleName = "?";

///This constructor takes the path to an installed jasp-module as path (aka a directory that contains a library of R packages, one of which is the actual module with QML etc)
DynamicModule::DynamicModule(QString moduleDirectory, QObject *parent, bool bundled, bool isCommon)
	: QObject(parent), _moduleFolder(moduleDirectory), _bundled(bundled), _isCommon(isCommon)
{
	QDir moduleDir(_moduleFolder.absoluteDir());
	if(!moduleDir.exists())
		throw ModuleException("???", "Module folder '" + moduleDir.absolutePath().toStdString() + "' does not exist so cannot load from there!");

	_name		= stringUtils::stripNonAlphaNum(moduleDir.dirName().toStdString());

	setInstalled(true);
}

///This constructor takes the path to an R-package as first argument, this R-package must also be a jasp-module and will be installed to the app-directory for the particular OS it runs on.
DynamicModule::DynamicModule(QQmlContext * context, std::string modulePackageFile, QObject *parent, bool unpack) : QObject(parent), _modulePackage(modulePackageFile)
{
	_name			= extractPackageNameFromArchive(context, modulePackageFile);
	_moduleFolder	= QFileInfo(AppDirs::userModulesDir() + QString::fromStdString(_name) + "/");

	loadDescriptionFromArchive(context, _modulePackage);
	loadDESCRIPTION(tq(getDESCRIPTIONFromArchive(_modulePackage)));
}

QFileInfo DynamicModule::developmentModuleFolder()
{
	return QFileInfo(AppDirs::userModulesDir() + QString::fromStdString(defaultDevelopmentModuleName()) + "/");
}

///This constructor is meant specifically for the development module from a libpath, or for loading a module from source
DynamicModule::DynamicModule(QObject * parent, QQmlContext * context, QString libpath, bool isDevMod ) : QObject(parent), _isDeveloperMod(isDevMod), _isSource(!isDevMod)
{
	if (isDevMod)
	{
		libpath = patchLibPathHelperFunc(libpath);
		_modulePackage	= fq(libpath + "/" + PreferencesModelBase::preferences()->developerModeName() + "/");
		_moduleFolder	= QFileInfo(libpath + "/");
		_name = extractPackageNameFromFolder(context, _modulePackage);

		if(_name == "") _name = defaultDevelopmentModuleName();

		Log::log() << "Development Module is constructed with name: '" << _name << "' and will intialized from libpath: " << _moduleFolder.absoluteFilePath().toStdString() << std::endl;

		_developmentModuleName = _name;
	}
	else
	{
		_modulePackage = fq(libpath);
		_moduleFolder	= QFileInfo(libpath + "/");
		_name = extractPackageNameFromFolder(context, _modulePackage);
		Log::log() << "Module is constructed with name: '" << _name << "' and will intialized from libpath: " << _moduleFolder.absoluteFilePath().toStdString() << std::endl;
	}

	loadDescriptionFromFolder(context, _modulePackage);
	loadDESCRIPTION(tq(getDESCRIPTIONFromFolder(_modulePackage)));
	setInstalled(true);
}


void DynamicModule::initialize(QQmlContext * context)
{

	//Log::log() << "DynamicModule::initialize() called for " << _moduleFolder.absolutePath() << std::endl;
	//Check some stuff
	_moduleFolder.makeAbsolute();

	if(!_moduleFolder.exists())				throw std::runtime_error(_moduleFolder.absolutePath().toStdString() + " does not exist!");
	else if(!_moduleFolder.isDir())			throw std::runtime_error(_moduleFolder.absolutePath().toStdString() + " is not a directory!");
//	else if(!_moduleFolder.isWritable())	throw std::runtime_error(_moduleFolder.absolutePath().toStdString() + " is not writable!");

	setInitialized(true);
	auto checkForExistence = [&](std::string name, bool isFile = false, bool searchInRootFolder = false)
	{
		QString		modPath	= instFilePath(tq(name), searchInRootFolder);
		QFileInfo checkInfo(modPath);

		std::string errorMsg = "";

		if(!checkInfo.exists())	errorMsg = name + " is missing from " + modPath.toStdString();

		if(errorMsg == "" && !isFile	&& !checkInfo.isDir())	errorMsg = name + " is not, as expected, a directory";
		if(errorMsg == "" &&  isFile	&& !checkInfo.isFile())	errorMsg = name + " is not, as expected, a file";
		if(errorMsg != "")
		{
			throw std::runtime_error(errorMsg);
		}

		return checkInfo;
	};

	checkForExistence("icons");
	checkForExistence("qml");
	//checkForExistence("R"); The module is now a package so there is no point in checking for R code because what kind of R package has *no* r-code?

	//Ok everything seems to be in order, let's load!
	QString qmlTxt = "";
	
	QUrl url;
	try
	{
		QFileInfo descriptionInfo = checkForExistence(getQmlDescriptionFilename(), true);
		
		url = QUrl::fromLocalFile(descriptionInfo.absoluteFilePath());

		QFile descriptionFile(descriptionInfo.absoluteFilePath());
		descriptionFile.open(QFile::ReadOnly);

		qmlTxt = descriptionFile.readAll();

		if(qmlTxt == "")
			throw std::runtime_error(getQmlDescriptionFilename() + " is empty!");
	}
	catch(std::runtime_error & qmlNotFound)
	{
		throw std::runtime_error("Couldn't find " + getQmlDescriptionFilename());
	}
	
	loadDescriptionQml(context, qmlTxt, url);

	try
	{
		QFileInfo upgradesInfo = checkForExistence(getQmlUpgradesFilename(), true);
		
		url = QUrl::fromLocalFile(upgradesInfo.absoluteFilePath());

		QFile upgradesFile(upgradesInfo.absoluteFilePath());
	
		if(!upgradesFile.open(QFile::ReadOnly))
			Log::log() << "Cannot open upgradesFile: " << upgradesFile.fileName() << " with error: " << upgradesFile.errorString() << std::endl;

		qmlTxt = upgradesFile.readAll();

		if(qmlTxt == "")
			throw std::runtime_error(getQmlUpgradesFilename() + " is empty!");
		
		loadUpgradesQML(context, qmlTxt, url);
	
	}
	catch(ModuleException & upgradeLoadError)
	{
		MessageForwarder::showWarning(tr("Loading upgrades for module %1 failed").arg(nameQ()), tr("Loading upgrades gave the following error(s): %1").arg(tq(upgradeLoadError.what())));
	}
	catch(qmlLoadError & loadError)
	{
		MessageForwarder::showWarning(tr("Loading upgrades for module %1 failed").arg(nameQ()), tr("Loading upgrades gave the following error(s): %1").arg(tq(loadError.what())));
	}
	catch(std::runtime_error & qmlNotFound)
	{
		; //Doesn't matter if this file couldn't be found or whatever
		Log::log() << "Loading " << getQmlUpgradesFilename() << " had the following std:runtime_error: '" << qmlNotFound.what() << "' this will be ignored." << std::endl;
	}
	
	QFile DESCRIPTION(checkForExistence("DESCRIPTION", true, true).absoluteFilePath());

	if(!DESCRIPTION.open(QFile::ReadOnly))
		Log::log() << "Cannot load DESCRIPTION: " << DESCRIPTION.fileName() << " with error code: " << DESCRIPTION.error() << std::endl;

	QString txt = DESCRIPTION.readAll();
	loadDESCRIPTION(txt);
	loadRequiredModulesFromDESCRIPTIONTxt(txt);
}

void DynamicModule::loadDescriptionFromFolder(QQmlContext * context, const std::string & folderPath, bool onlyIfNotLoadedYet)
{
	if(onlyIfNotLoadedYet && _description)
		return;

	std::string descriptionQml  = getDescriptionQmlFromFolder(folderPath);

	if(descriptionQml == "")
		throw ModuleException(name(), fq(tr("No %1 file found in folder %2").arg(getQmlDescriptionFilename()).arg(folderPath)));
	
	QUrl url = QUrl(".");
	
	loadDescriptionQml(context, tq(descriptionQml), url);
	
	loadRequiredModulesFromFolder(_modulePackage);
}

void DynamicModule::loadDescriptionFromArchive(QQmlContext * context, const std::string & archivePath)
{
	std::string descriptionQml  = getDescriptionQmlFromArchive(archivePath);

	if(descriptionQml == "")
		throw std::runtime_error("No description found in archive " + archivePath);

	QUrl url = QUrl(".");
	
	loadDescriptionQml(context, tq(descriptionQml), url);
	
	loadRequiredModulesFromArchive(archivePath);
}

///Very simple parse to go through list of imports and see if any modules are in it. Because we can't really know what is a module and what isn't... We just get em all.
void DynamicModule::loadRequiredModulesFromDESCRIPTIONTxt(const QString & DESCRIPTION)
{
	stringset reqModules;
	
	
	static QRegularExpression isItImports("Imports:");
	

	QRegularExpressionMatch m;
	m = isItImports.match(DESCRIPTION);
	
	if(!m.hasMatch()) return;
	
	size_t importsEnd = m.capturedEnd();

	//Aka check for stuff like "name (...),", "name (...)", "name," or "name" 
	static QRegularExpression pkgEx("[[:space:]]*([[:alnum:].]+)[[:space:]]*(\\([^)]\\))?(,)?");
	
	QRegularExpressionMatchIterator pkgMIt = pkgEx.globalMatch(DESCRIPTION, importsEnd);

	while(pkgMIt.hasNext())
	{
		QRegularExpressionMatch pkgM = pkgMIt.next();
		reqModules.insert(fq(pkgM.captured(1)));
		
		if(pkgM.captured(3) == "") //Not a comma so last one
			break;
	}		
	
	/*Log::log() << "loadRequiredModulesFromDESCRIPTIONTxt found: ";
	for(const std::string & reqM : reqModules)
		Log::log(false) << reqM << "\t";
	Log::log(false) << std::endl;*/
	
	setImportsR(reqModules);
}


void DynamicModule::loadDESCRIPTION(QString descriptionText)
{
	assert(_description);
	
	std::map<QString, QString> entries;

#ifdef _WIN32
	descriptionText.replace('\r', "");
#endif
	static QRegularExpression entriesRegex("(\\S+):\\s*(.+(\\n\\s.+)*)\\n"); // \\r? is because of windows *sigh*
	

	for(auto & m : entriesRegex.globalMatch(descriptionText))
	{
		QString entryName = m.captured(1),
				entryText = m.captured(2);
		
		entries[entryName] = entryText;
	}
	
	_description->setVersion(		entries["Version"]);
	_description->setAuthor(		entries["Author"]);
	_description->setMaintainer(	entries["Maintainer"]);
	_description->setWebsite(		entries["Website"]);
	_description->setLicense(		entries["License"]);	
}


Description * DynamicModule::instantiateDescriptionQml(QQmlContext* context, const QString & descriptionTxt, const QUrl & url, const std::string & moduleName)
{
	Description * description = qobject_cast<Description*>(instantiateQml(descriptionTxt, url, moduleName, "Description", getQmlDescriptionFilename(), context));

	return description;
}


Upgrades * DynamicModule::instantiateUpgradesQml(QQmlContext* context, const QString & upgradesTxt, const QUrl & url, const std::string & moduleName)
{
	Upgrades * upgrades = qobject_cast<Upgrades*>(instantiateQml(upgradesTxt, url, moduleName, "Upgrades", getQmlUpgradesFilename(), context));

	//Log::log() << "Dynamic module " << moduleName << " got upgrades? " << ( upgrades ? "yes!" : "no...") << std::endl;

	if(upgrades)
		upgrades->setModule(tq(moduleName));

	return upgrades;
}


void DynamicModule::loadDescriptionQml(QQmlContext * context, const QString & descriptionTxt, const QUrl & url)
{
	Description * description = instantiateDescriptionQml(context, descriptionTxt, url, name());

	if(!description)
		throw ModuleException(name(), getQmlDescriptionFilename() + " must have Description item as root!");

	description->setDynMod(this);

	loadInfoFromDescriptionItem(description);

	checkJaspVersion();
}

bool DynamicModule::isCompatibleWithJasp(const Version & jaspVersion) const
{
	return	(_minJaspVersion.isEmpty() || _minJaspVersion <= jaspVersion) &&
			(_maxJaspVersion.isEmpty() || jaspVersion <= _maxJaspVersion);
}

void DynamicModule::checkJaspVersion() const
{
	if(isCompatibleWithJasp(AppInfo::version))
		return;

	QString required;

	if		(!_minJaspVersion.isEmpty() && !_maxJaspVersion.isEmpty())	required = tr("JASP %1 up to and including %2").arg(tq(_minJaspVersion.asString())).arg(tq(_maxJaspVersion.asString()));
	else if	(!_minJaspVersion.isEmpty())								required = tr("JASP %1 or newer").arg(tq(_minJaspVersion.asString()));
	else																required = tr("JASP %1 or older").arg(tq(_maxJaspVersion.asString()));

	throw ModuleException(name(), fq(tr("This module requires %1, but this is JASP %2.").arg(required).arg(tq(AppInfo::version.asString()))));
}

void DynamicModule::loadUpgradesQML(QQmlContext * context, const QString & upgradesTxt, const QUrl & url)
{
	Upgrades::takeLoadErrors(); //Nothing left over from an earlier failed load should end up in this one

	Upgrades * upgrades = instantiateUpgradesQml(context, upgradesTxt, url, name());

	if(!upgrades)
		throw ModuleException(name(), getQmlUpgradesFilename() + " could not be instantiated!\nIt must have Upgrades item as root and, well not contain any errors.\nCheck the log for more details.");

	//The errors found while creating the QML, see Upgrades::addLoadError
	QStringList loadErrors = tq(Upgrades::takeLoadErrors());

	if(loadErrors.size())
		throw ModuleException(name(), fq(loadErrors.join("\n")));

	_upgrades = upgrades;
}

bool DynamicModule::hasUpgradesToApply(const std::string & function, const Version & version)
{
	return _upgrades != nullptr && _upgrades->hasUpgradesToApply(function, version);
}

void DynamicModule::applyUpgrade(const std::string	& function,	const Version & version, Json::Value & analysesJson, UpgradeMsgs & msgs, StepsTaken & stepsTaken, bool sparseOptions)
{
	if(!analysesJson.isMember("dynamicModule"))
		analysesJson["dynamicModule"] = asJsonForJaspFile(function);

	_upgrades->applyUpgrade(function, version, analysesJson, msgs, stepsTaken, sparseOptions);
}

bool DynamicModule::upgradeOptions(std::string & function, const Version & fromVersion, Json::Value & options, UpgradeMsgs & msgs)
{
	if(!_upgrades)
		return false;

	//The Upgrade items work on an analysis as it is stored in a jasp file, so give them one:
	Json::Value analysisJson(Json::objectValue);

	analysisJson["name"]							= function;
	analysisJson["options"]							= options;
	analysisJson["dynamicModule"]					= asJsonForJaspFile(function);
	analysisJson["dynamicModule"]["moduleVersion"]	= fromVersion.asString();

	StepsTaken	stepsTaken; //Upgrade::applyUpgrade throws when it would take a step for the second time
	Version		version		= fromVersion;
	const bool	hadMeta		= options.isMember(".meta");

	while(hasUpgradesToApply(function, version))
	{
		applyUpgrade(function, version, analysisJson, msgs, stepsTaken, true); //R syntax only gives the options that differ from the defaults

		function	= analysisJson["dynamicModule"]["analysisEntry"].asString();
		version		= Version(analysisJson["dynamicModule"]["moduleVersion"].asString());
	}

	//These are only meant for the log, see Upgrader::_upgradeOptionsFromJaspFile
	if(msgs.count(logId))
	{
		for(const std::string & optionLog : msgs[logId])
			Log::log() << optionLog << std::endl;

		msgs.erase(logId);
	}

	if(stepsTaken.empty())
		return false;

	options = analysisJson["options"];

	//Upgrade::applyUpgrade also tries each change on .meta, which makes one up when there was none (as in options that come from R syntax)
	if(!hadMeta)
		options.removeMember(".meta");

	return true;
}

void DynamicModule::loadInfoFromDescriptionItem(Description * description)
{
	if(_description && _description != description)
		delete _description;

	_description = description;

	//if(_name != fq(description->name()))
		//Log::log() << "Description has different name (" << description->name() << ") from DynMod (" << _name << ")" << std::endl;

	const std::string oldTitle		= _title;

	_title							= fq(description->title());
	_icon							= fq(description->icon());
	_hasWrappers					= description->hasWrappers();
	_minJaspVersion					= description->minJaspVersion();
	_maxJaspVersion					= description->maxJaspVersion();

	for(auto * menuEntry : _menuEntries)
		delete menuEntry;
	_menuEntries.clear();

	_menuEntries = description->menuEntries();

	emit descriptionReloaded(this);

	if(oldTitle != _title)
		emit titleChanged();
	
	emit readyChanged(installed());
}



void DynamicModule::setReadyForUse()
{
	if(_status != moduleStatus::installNeeded)
		setStatus(moduleStatus::readyForUse);
}

Json::Value	DynamicModule::requestJsonForPackageLoadingRequest()
{
	Json::Value requestJson(Json::objectValue);

	requestJson["moduleRequest"]	= moduleStatusToString(moduleStatus::loading);
	requestJson["moduleName"]		= _name;
	requestJson["moduleLibPaths"]   =  getLibPathsToUse();
	requestJson["modulePkgMap"]	=  getPkgMapToUse();
	requestJson["moduleCode"]		= generateModuleLoadingR();

	return requestJson;
}

std::string DynamicModule::getLibPathsToUse() const
{
	//The module's own library dir comes first: for bundled modules it is the module_libs entry in
	//the install tree, for user-installed ones their entry in the user modules dir. Then follow any
	//direct binary_pkgs/<hash>/<pkg> libpaths from the module's own manifest (AppDirs::moduleExtraLibPaths):
	//these serve every plain R dep, so module_libs entries only carry real copies of the module package
	//and its JASP-module deps (their QML is imported positionally) (jasp-issues#4586). R's own library
	//goes last so module-pinned versions win over it.
	QStringList libPaths;
	libPaths << moduleRLibrary();
	libPaths << AppDirs::moduleExtraLibPaths(moduleRLibrary(), QString::fromStdString(_name));
	libPaths << (AppDirs::rHome() + "/library");

	std::string rVector = "c(";
	for (int i = 0; i < libPaths.size(); i++)
	{
		if (i > 0)
			rVector += ", ";
		rVector += "'" + libPaths.at(i).toStdString() + "'";
	}
	rVector += ")";

	return rVector;
}

std::string DynamicModule::getPkgMapToUse() const
{
	//Named R character vector pkg => lib dir ("c('abind'='...', ...)"), or "character(0)" when the
	//module has no micro-libraries (non-Windows, or an old-layout install). Sent once with the
	//module-load request; the engine stores it in options(JASP.find.package.map) and installs a thin
	//find.package fast-path so package lookups skip the sweep across all ~300-400 libpaths
	//(see AppDirs::modulePkgMap and windows-binary-pkgs-libpaths.md).
	const auto &	pkgMap = AppDirs::modulePkgMap(moduleRLibrary(), QString::fromStdString(_name));

	if (pkgMap.isEmpty())
		return "character(0)";

	std::string rVector = "c(";
	for (int i = 0; i < pkgMap.size(); i++)
	{
		if (i > 0)
			rVector += ", ";
		rVector += "'" + pkgMap.at(i).first.toStdString() + "'='" + pkgMap.at(i).second.toStdString() + "'";
	}
	rVector += ")";

	return rVector;
}

void DynamicModule::setIsCommon(bool common)
{
	if(_isCommon == common)
		return;
	
	_isCommon = common;
	
	emit isCommonChanged(_isCommon);
}


std::string DynamicModule::generateModuleLoadingR(bool shouldReturnSucces)
{
	std::stringstream R;

	R << standardRIndent << "library('" << _name << "');\n";

	if(shouldReturnSucces)
		R << "return('"+succesResultString()+"')";


	return R.str();
}

std::string DynamicModule::generateModuleUnloadingR()
{
	std::stringstream out;

	out << _name << " <- NULL; gc(); return('"+succesResultString()+"')";

	//Log::log() << "DynamicModule(" << _name << ")::generateModuleUnloadingR() generated:\n" << out.str() << std::endl;

	return out.str();
}

std::string DynamicModule::generateModuleUninstallingR()
{
	QDir myLibrary(moduleRLibrary());

	if(!myLibrary.exists())
		return "";

	QStringList libraries = myLibrary.entryList(QDir::Filter::NoDotAndDotDot | QDir::Filter::Dirs);
	if(libraries.size() == 0)
		return "";

	std::stringstream out;

	for(const QString & library : libraries)
	{
		if(out.str().size() > 0)
			out << ", ";

		out << "'" << library.toStdString() << "'";
	}

	return "remove.packages(c(" + out.str() + ", lib='" + moduleRLibrary().toStdString() + "'); R.utils::gcDLLs(gc=TRUE, quiet=TRUE);";
}

std::string DynamicModule::moduleInstFolder() const
{
	//A module is loaded from an R-library and therefore there is no more inst folder:
	return moduleRLibrary().toStdString() + "/" + _name + "/";
}

std::string	DynamicModule::qmlFilePath(const std::string & qmlFileName)	const
{
	return qmlFolder() + qmlFileName;
}

std::string	DynamicModule::qmlFolder()	const
{
	return moduleInstFolder() + "/qml/";
}

std::string DynamicModule::iconFolder() const
{
	return moduleInstFolder() + "/icons/";
}

std::string DynamicModule::rModuleCall( const std::string & function) const
{
	//The engine session already carries the module's .libPaths() from its moduleLoadRequest, and
	//nothing resets them mid-session (a respawned engine re-loads the module first), so re-sending
	//the ~400-entry vector on every analysis call was pure waste — and the reason AppDirs cached
	//libpaths/map results, which in turn served stale entries after in-session reinstalls.
	//Those caches are gone; this is only ever evaluated in an engine that has loaded the module.
	return _name + "::" + function;
}

std::string	DynamicModule::iconFilePath(std::string whichIcon)	const
{
	if(!installed()) return "";

	return iconFolder() + (whichIcon == "" ? _icon : whichIcon);
}

QString DynamicModule::helpFolderPath() const
{
	return tq(moduleInstFolder() + "/help/");
}

QString DynamicModule::instFilePath(const QString & name, bool searchInRootFolder) const
{
	// The files of a module from source are in inst/, those of an installed package (e.g. the one covr tests) at its root
	const bool	inInst	= isSource() && !searchInRootFolder && QFileInfo(_moduleFolder.absolutePath() + "/inst").isDir();

	return _moduleFolder.absolutePath() + (isSource() ? (inInst ? "/inst" : "") : ("/" + nameQ())) + "/" + name;
}

const QString & DynamicModule::dataLibraryFolder() const
{
	if(!_dataLibraryFolderSet && initialized())
	{
		const QFileInfo dataLibraryFile(instFilePath(getQmlDataLibraryFilename()));

		_dataLibraryFolder		= dataLibraryFile.isFile() ? dataLibraryFile.canonicalPath() : "";
		_dataLibraryFolderSet	= true;
	}

	return _dataLibraryFolder;
}

///Loads the DataLibrary.qml of the module the first time it is asked, it describes the examples of the module in the Data Library
DataLibraryDescription * DynamicModule::dataLibrary(QQmlContext * context)
{
	if(_dataLibraryLoadTried || !context)
		return _dataLibrary;

	_dataLibraryLoadTried = true;

	if(!hasDataLibrary())
		return nullptr;

	const QString dataLibraryFile = dataLibraryFolder() + "/" + getQmlDataLibraryFilename();

	try
	{
		QObject * obj	= instantiateQml(QUrl::fromLocalFile(dataLibraryFile), _name, context);
		_dataLibrary	= qobject_cast<DataLibraryDescription *>(obj);

		if(!_dataLibrary)
		{
			Log::log() << getQmlDataLibraryFilename() << " of module " << _name << " should have DataLibrary as root item." << std::endl;
			delete obj;
			return nullptr;
		}
	}
	catch(std::runtime_error & error)
	{
		Log::log() << "Loading " << getQmlDataLibraryFilename() << " of module " << _name << " failed: " << error.what() << std::endl;
		return nullptr;
	}

	_dataLibrary->setParent(this);
	_dataLibrary->setFolder(dataLibraryFolder());

	connect(_dataLibrary, &DataLibraryDescription::changed, this, &DynamicModule::dataLibraryChanged);

	return _dataLibrary;
}

void DynamicModule::resetDataLibrary()
{
	_dataLibraryFolderSet = false;

	if(!_dataLibraryLoadTried)
		return;

	delete _dataLibrary;
	_dataLibrary			= nullptr;
	_dataLibraryLoadTried	= false;

	emit dataLibraryChanged();
}


const QString &	DynamicModule::author()	const
{
	return _description->author();
}

const Version & DynamicModule::version() const
{
	return _description->version();
}

const QUrl & DynamicModule::website() const
{
	return _description->website();
}

const QString & DynamicModule::license() const
{
	return _description->license();
}

const QString & DynamicModule::maintainer()	const
{
	return _description->maintainer();
}

const QString & DynamicModule::description() const
{
	return _description->description();
}


///The helpcontents might contain relative paths, this is sadly enough not easy to solve because the HelpWindow relies on its url to find relevant things in Resources
///What we can do however is preprocess the markdown and replace certain string(s), in this case "%HELP_FOLDER%"
void DynamicModule::preprocessMarkdownHelp(QString & md) const
{
	md.replace("%HELP_FOLDER%",  helpFolderPath());
}


AnalysisEntry* DynamicModule::retrieveCorrespondingAnalysisEntry(const Json::Value & jsonFromJaspFile) const
{
	std::string moduleName		= jsonFromJaspFile.get("moduleName", "Modulename wasn't actually filled!").asString(),
				moduleVersion	= jsonFromJaspFile.get("moduleVersion", "0.0.1337").asString();

	if(moduleName != name())
		throw ModuleException(name(), "Tried to load an AnalysisEntry for module (" + moduleName +") from me...");

	if(Version(moduleVersion) != version())
		std::cerr << "Loading analysis based on different version of module(" << moduleName << "), but going ahead anyway. Analysis based on version: " << moduleVersion << " and actual loaded version of module is: " << version().asString() << std::endl;

	std::string codedReference = jsonFromJaspFile.get("analysisEntry", "AnalysisEntry's coded reference wasn't actually specified!").asString();

	return retrieveCorrespondingAnalysisEntry(codedReference);
}

AnalysisEntry* DynamicModule::retrieveCorrespondingAnalysisEntry(const std::string & codedReference) const
{
	auto parts = stringUtils::split(codedReference, '~');

	std::string moduleName		= parts.size() > 1 ? parts[0] : "",
				function		= parts.size() > 1 ? parts[1] : parts[0];

	if(!moduleName.empty() && _name != moduleName)
		throw Modules::ModuleException(_name, "This coded reference belongs to a different dynamic module, this one: "+moduleName);

	for (AnalysisEntry * menuEntry : _menuEntries)
		if (menuEntry->isAnalysis() && menuEntry->function() == function)
			return menuEntry;

	throw Modules::ModuleException(_name, "Cannot find analysis with function " + function + "...");
}

void DynamicModule::setInstallLog(std::string installLog)
{
	if (_installLog == installLog)
		return;

	_installLog = installLog;
	emit installLogChanged();
}

void DynamicModule::setInstallingSucces(bool succes)
{
	if(!succes)
		setStatus(moduleStatus::error);

	setInstallLog(installLog().toStdString() + "Installation " + (succes ? "succeeded" : "failed") + "\n");

	setInstalled(succes);
	setInstalling(false);
}


void DynamicModule::setInstalled(bool installed)
{
	if(_installed != installed)
	{
		_installed = installed;
		emit installedChanged(_installed);
	}

	if(installing())
		setInstalling(false);

	if(installed)
		setStatus(moduleStatus::readyForUse);
}

void DynamicModule::setInstalling(bool installing)
{
	if (_installing == installing)
		return;

	_installing = installing;
	emit installingChanged(_installing);
}

void DynamicModule::setInitialized(bool initialized)
{
	if (_initialized == initialized)
		return;

	_initialized = initialized;
	emit initializedChanged(_initialized);
}

void DynamicModule::setStatus(moduleStatus newStatus)
{
	if(_status != newStatus && (_status == moduleStatus::error || newStatus == moduleStatus::error))
		errorChanged(error());

	if(_status == moduleStatus::installNeeded)
		return;

	bool readyForUseInvolved = ( newStatus == moduleStatus::readyForUse ) || ( _status == moduleStatus::readyForUse );

	_status = newStatus;

	switch(_status)
	{
	case moduleStatus::installNeeded:			emit registerForInstalling(_name);			setInstalled(false);					break;
	case moduleStatus::error:					Log::log() << "Just set an error on the status of module "<< _name << std::endl;	break;
	default:																				break;
	}

	emit statusChanged();

	if(readyForUseInvolved)
		emit readyForUseChanged();
}

void DynamicModule::reloadDescription(QQmlContext * context)
{
	try
	{
		std::string folder = fq(_moduleFolder.absoluteFilePath() + "/" + nameQ() + "/");
		loadDescriptionFromFolder(context, folder, false);
		loadDESCRIPTION(tq(getDESCRIPTIONFromFolder(folder)));
		resetDataLibrary(); //It will be reloaded when the Data Library asks for it
	}
	catch(std::runtime_error e) { return; } //If it doesnt work then never mind.
}

std::string DynamicModule::getDESCRIPTIONFromArchive(const std::string &  filepath)
{
	try {			return ExtractArchive::extractSingleTextFileFromArchive(filepath, "DESCRIPTION"); }
	catch (...) {	return "";	}
}

std::string DynamicModule::getDESCRIPTIONFromFolder(const std::string & filepath)
{
	return getFileFromFolder(QString::fromStdString(filepath), "DESCRIPTION").toStdString();
}

std::string DynamicModule::getDescriptionQmlFromArchive(const std::string &  filepath)
{
	try {
		return ExtractArchive::extractSingleTextFileFromArchive(filepath, getQmlDescriptionFilename());
	} catch (...) {
		return "";
	}
}

std::string DynamicModule::getDescriptionQmlFromFolder(const std::string &  filepath)
{
	return getFileFromFolder(filepath, getQmlDescriptionFilename());
}

QString DynamicModule::getFileFromFolder(const QString &  filepath, const QString & searchMe)
{
	Log::log() << "Trying to find '" << searchMe.toStdString() << "' in folder: '" << filepath.toStdString() << "'" << std::endl;

	QDir dir(filepath);

	if(!dir.exists())
		return "";

	for(QString entry : dir.entryList(QDir::Filter::NoDotAndDotDot | QDir::Filter::Files))
		if(entry == searchMe)
		{
			Log::log() << "Found " << searchMe << "!" << std::endl;
			QFile foundIt(dir.absoluteFilePath(entry));
			if(!foundIt.open(QFile::ReadOnly))
				Log::log() << "Cannot open foundIt: " << foundIt.fileName() << " with error: " << foundIt.errorString() << std::endl;

			return foundIt.readAll();
		}

	for(QString entry : dir.entryList(QDir::Filter::NoDotAndDotDot | QDir::Filter::Dirs))
	{
		QString foundThis = getFileFromFolder(dir.absoluteFilePath(entry), searchMe);
		if(foundThis != "")
			return foundThis;
	}

	return "";
}

std::string DynamicModule::getFileFromFolder(const std::string &  filepath, const std::string & searchMe)
{
	return getFileFromFolder(QString::fromStdString(filepath), QString::fromStdString(searchMe)).toStdString();
}


std::string DynamicModule::extractPackageNameFromDescriptionQmlTxt(QQmlContext * context, const std::string & descriptionTxt)
{
	std::string foundName = "";

	if(descriptionTxt == "")
		return foundName;

	try
	{
		Description * desc = instantiateDescriptionQml(context, tq(descriptionTxt), QUrl::fromLocalFile(tq(getQmlDescriptionFilename())), "???");

		foundName = fq(desc->name());

		delete desc;
	}
	catch(Modules::ModuleException & e) { throw e; } //If qml cannot be parsed I want this error  in the users face
	catch(...){}

	return foundName;
}

std::string DynamicModule::extractPackageNameFromDescriptionJsonTxt(const std::string & descriptionTxt)
{
	std::string foundName = "";

	if(descriptionTxt != "")
	{
		Json::Value descriptionJson;
		Json::Reader().parse(descriptionTxt, descriptionJson);

		try
		{
			Json::Value & moduleDescription = descriptionJson["moduleDescription"];

			foundName = moduleDescription.get("name", "").asString();

			if(foundName == "")
				foundName = stringUtils::stripNonAlphaNum(moduleDescription.get("title", "").asString());
		}
		catch(...)
		{ }
	}

	return foundName;
}

std::string DynamicModule::extractPackageNameFromDESCRIPTIONTxt(const std::string & DESCRIPTION)
{
	const std::string PackageField = "Package:";

	auto PackagePos = DESCRIPTION.find_first_of(PackageField);

	std::string foundName = "";

	if(!(PackagePos == std::string::npos || PackagePos + PackageField.size() >= DESCRIPTION.size()))
	{
		//throw std::runtime_error("Trying to find package/module name in " + filepath + " but it cannot be found, make sure DESCRIPTION is available inside the archive and contains the field " + PackageField);

		PackagePos += PackageField.size();

		QString PackageName = QString::fromStdString(DESCRIPTION.substr(PackagePos, DESCRIPTION.find_first_of("\n", PackagePos) - PackagePos )).trimmed();

		if(PackageName != "")
			foundName = PackageName.toStdString();
	}

	return foundName;
}

std::string DynamicModule::extractPackageNameFromArchive(QQmlContext * context, const std::string & archiveFilepath)
{
	Log::log() << "Trying to extract package name from archive '" << archiveFilepath << "'" << std::endl;

	std::string foundName = extractPackageNameFromDESCRIPTIONTxt(getDESCRIPTIONFromArchive(archiveFilepath));

	if(foundName == "") //Ok, so lets find it in QML ?
		foundName = extractPackageNameFromDescriptionQmlTxt(context, getDescriptionQmlFromArchive(archiveFilepath));

	if(foundName == "") //Then we will just use the archive name and see if that works..
	{
		const std::string	targz	= ".tar.gz",
							tgz		= ".tgz",
							zip		= ".zip";

		std::string fileName = archiveFilepath.find_last_of('/') == std::string::npos ? archiveFilepath : archiveFilepath.substr(archiveFilepath.find_last_of('/') + 1);

		auto removeExtension = [&](const std::string & ext){
			if(fileName.size() - ext.size() > 0 && fileName.substr(fileName.size() - ext.size()) == ext)
			{
				foundName = stringUtils::stripNonAlphaNum(fileName.substr(0, fileName.size() - ext.size()));
				return false;
			}
			return true;
		};

		removeExtension(targz) || removeExtension(tgz) || removeExtension(zip);
	}

	if(foundName == "") //what the hell?
		throw std::runtime_error("Trying to find package/module name in " + archiveFilepath + " but I can't...");

	Log::log() << "Found name: '" << foundName << "'" << std::endl;

	return foundName;
}

std::string DynamicModule::extractPackageNameFromFolder(QQmlContext * context, const std::string & folderFilepath)
{
	Log::log() << "Trying to extract package name from folder '" << folderFilepath << "'" << std::endl;

	std::string foundName = extractPackageNameFromDescriptionQmlTxt(context, getDescriptionQmlFromFolder(folderFilepath));

	if(foundName == "") //Ok lets try to find DESCRIPTION then
		foundName = extractPackageNameFromDESCRIPTIONTxt(getDESCRIPTIONFromFolder(folderFilepath));

	if(foundName == "") //Then we will just use the folder name and see if that works..
	{
		QDir folder(QString::fromStdString(folderFilepath));

		foundName = folder.dirName().toStdString();
	}

	if(foundName == "") //what the hell?
		throw std::runtime_error("Trying to find package/module name in " + folderFilepath + " but I can't...");

	Log::log() << "Found name: '" << foundName << "'" << std::endl;

	return foundName;
}

Json::Value DynamicModule::asJsonForJaspFile(const std::string & analysisFunction) const
{
	Json::Value json(Json::objectValue);

	json["moduleName"]			= name();
	json["moduleVersion"]		= version().asString();
	json["moduleMaintainer"]	= fq(maintainer());
	json["moduleWebsite"]		= fq(website().toString());
	json["analysisEntry"]		= analysisFunction;

	return json;
}

QString DynamicModule::statusQ()
{
	return moduleStatusToQString(_status);
}

bool DynamicModule::isDescriptionFile(const std::string & filename)
{
	return isDescriptionFile(tq(filename));
}

bool DynamicModule::isDescriptionFile(const QString & filename)
{
	//We force it all to lower to make sure we get the right result on mac or windows because their filesystems aren't case sensitive... But it would still be wrong I guess?
	return filename.toLower() == tq(getQmlDescriptionFilename()).toLower();
}

void DynamicModule::setBundled(bool bundled)
{
	if (_bundled == bundled)
		return;

	_bundled = bundled;
	emit bundledChanged(_bundled);
}

std::string DynamicModule::toString()
{
	std::stringstream out;
	out << "DynamicModule " << _name << "(0x" << std::hex << size_t(static_cast<void *>(this)) << ")" ;
	return out.str();
}

void DynamicModule::setImportsR(stringset importsR)
{
	if(importsR != _importsR)
	{
		_importsR = importsR;
		emit importsRChanged();
	}
}


bool DynamicModule::useSubMenus() const
{
	return _description->useSubMenus();
}

QString DynamicModule::patchLibPathHelperFunc(QString libpath) {
#ifdef __APPLE__
	
	if(QFileInfo::exists(QDir::cleanPath(libpath + "/READY"))) {
		return libpath;
	}

	//we copy everything because we need to patch and resign it all
	const std::string devMod = fq(PreferencesModelBase::preferences()->developerModeName());
	if(devMod.empty())
		throw std::runtime_error("No development module name set!");


	//remove pkgs no longer present in libpath from our patched libpath
	auto patchedPath = std::filesystem::path(AppDirs::devModulePatchDir().toStdString()) / devMod;
	if(!std::filesystem::exists(patchedPath))
		std::filesystem::create_directories(patchedPath);

	std::filesystem::path stdLibpath{libpath.toStdString()};
	for (auto const& pkg : std::filesystem::directory_iterator{patchedPath}) {
		auto libpathDirEntry = stdLibpath / pkg.path().filename();
		if(!std::filesystem::exists(libpathDirEntry)) { //not in libpath so should not exist in patchlibpath
			std::filesystem::remove_all(pkg.path());
		}
	}

	
	//find the changed/new dirs/pkgs in libpath
	std::vector<std::filesystem::path> pkgPatchList;
	for (auto const& pkg : std::filesystem::directory_iterator{stdLibpath}) {
		auto libpathModified = std::filesystem::last_write_time(pkg.path());

		auto patchedDirEntry = patchedPath / pkg.path().filename();
		if(!std::filesystem::exists(patchedDirEntry)) { //new pkg
			pkgPatchList.push_back(pkg.path());
			continue;
		}

		auto patchModified = std::filesystem::last_write_time(patchedDirEntry);
		if(patchModified < libpathModified) //modified since last time
			pkgPatchList.push_back(pkg.path());

	}

	for (const auto& pkg : pkgPatchList) {
		std::filesystem::remove_all(patchedPath / pkg.filename());
		copy(pkg, patchedPath / pkg.filename(), std::filesystem::copy_options::recursive);
	}
	
	try {
		_moduleLibraryFixer(patchedPath, true, true, true);
	} catch (std::exception& e) {
		MessageForwarder::showWarning(e.what());
	}

	return tq(patchedPath.generic_string());
#else
	return libpath;
#endif

}


}




