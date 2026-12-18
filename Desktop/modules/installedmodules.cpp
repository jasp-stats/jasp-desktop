#include "installedmodules.h"
#include "appinfo.h"
#include "utilities/appdirs.h"
#include <QString>
#include <QDir>
#include <json/json.h>
#include <fstream>
#include "gui/preferencesmodel.h"
#include "gui/jaspConfiguration/jaspconfiguration.h"
#include "log.h"
#include "resultstesting/compareresults.h"
#include "jsonutilities.h"
#include "qutils.h"

const std::string InstalledModules::settingsPath = "modules-settings.json";

std::string InstalledModules::_versionAsString(const Json::Value& version) {
	//Accepts every shape the bundle manager ever wrote: "0.99.0",
	//{"Version": "0.99.0"}, [[0, 99, 0]] (rjson's rendering of a package_version)
	//and [0, 99, 0].
	if(version.isString())
		return version.asString();

	if(version.isObject()) //isMember throws on non-objects (jsoncpp find() asserts), so guard the type before asking
		return version.isMember("Version") ? version["Version"].asString() : "";

	if(!version.isArray())
		return "";

	const Json::Value& parts = version.size() > 0 && version[Json::UInt(0)].isArray() ? version[Json::UInt(0)] : version;

	std::string strVersion;
	for(Json::ArrayIndex i = 0; i < parts.size(); i++)
		strVersion += parts[i].asString() + (i + 1 < parts.size() ? "." : "");
	return strVersion;
}

void InstalledModules::parseModuleInfo(const std::string& path, InstalledModules::ModuleInfo& info) {
	InstalledModules::ModuleInfo module;

	std::ifstream in(path);
	Json::Value root;
	Json::Reader reader;
	bool parseOk = reader.parse(in, root);
	
	if(!parseOk)
		throw std::runtime_error("Failed to parse manifest JSON: " + reader.getFormattedErrorMessages());

	std::string strVersion = "";
	if(root.isMember("version"))
		strVersion = _versionAsString(root["version"]);

	info.name = root["name"].asString();
	info.version = BundleVersion(strVersion);

	if(root.isMember("minJaspVersion")) {
		std::string strMinJasp = _versionAsString(root["minJaspVersion"]);
		if(!strMinJasp.empty() && strMinJasp[0] == 'v')
			strMinJasp.erase(0, 1);
		auto suffixPos = strMinJasp.find_first_of("-+");
		if(suffixPos != std::string::npos)
			strMinJasp = strMinJasp.substr(0, suffixPos);
		if(!strMinJasp.empty())
			info.minJaspVersion = Version(strMinJasp);
	}
}

std::vector<InstalledModules::ModuleInfo> InstalledModules::getAllAvailableModules() {
	std::vector<InstalledModules::ModuleInfo> modules = {};

	auto parseManifests = [&](const std::string& path, bool bundled = false) {
		auto dir = QDir(path.c_str());
		dir.cdUp(); dir.cd("manifests");
		if(!dir.exists())
			return;

		auto manifests = dir.entryList({"jasp*.json"}, QDir::Files);
		for(auto& manifest : manifests) {
			InstalledModules::ModuleInfo info;
			try {
				parseModuleInfo(dir.filePath(manifest).toStdString(), info);
			}
			catch(std::exception & e) { 
				Log::log() << "Could not parse module manifest, error: " << e.what() << std::endl;
				continue; 
			}
			if(!bundled && !info.minJaspVersion.isEmpty() && AppInfo::version < info.minJaspVersion) {
				Log::log() << "Skipping module " << info.name << " (requires JASP >= "
						   << info.minJaspVersion.asString(3) << ", running "
						   << AppInfo::version.asString(3) << ")" << std::endl;
				continue;
			}
			info.libpath = QDir(path.c_str()).filePath(info.name.c_str()).toStdString();
			info.bundled = bundled;
			modules.push_back(info);
		}
	};

	parseManifests(AppDirs::bundledModulesLibDir().toStdString(), true);
	parseManifests(AppDirs::userModulesLibDir().toStdString());
	return modules;
}


std::vector<InstalledModules::ModuleInfo> InstalledModules::getModules() {

	auto modulesAll = getAllAvailableModules();
	std::map<std::string, InstalledModules::ModuleInfo> modules;
	for(const auto& module : modulesAll) { //remove duplicates take highest version
		if(modules.find(module.name) == modules.end() || modules[module.name] < module) {
			modules[module.name] = module;
		}
	}

	if(!PreferencesModel::prefs()->developerMode() && !resultXmlCompare::compareResults::theOne()->testMode())
		modules.erase("jaspTestModule");


	//get the module orders and groupings form the modules settings file
	//This will probably be replaced with org specific settings from toml file in future
	std::string settings = AppDirs::bundledModulesDir().toStdString() + settingsPath;
	std::ifstream in(settings);
	Json::Value root;
 	Json::Reader().parse(in, root);
 	Json::Value						commonNamesJson = root.get("common", Json::arrayValue),
 									extraNamesJson	= root.get("extra", Json::arrayValue);
 	if(!commonNamesJson.isArray())	commonNamesJson = Json::arrayValue;
 	if(!extraNamesJson.isArray())	extraNamesJson	= Json::arrayValue;
 	
 	// Check if OverrideCommon is specified in configuration from toml
 	QStringList overrideCommonList = [&](const QStringList * ql) { return ql ? *ql : QStringList(); }(JASPConfiguration::getInstance()->getOverrideCommon());
	
	if(!overrideCommonList.isEmpty())
	{
		QStringList all		= tq(JsonUtilities::jsonStringArrayToVec(commonNamesJson));	
		all.append(tq(JsonUtilities::jsonStringArrayToVec(extraNamesJson)));
		all.sort();
				
		commonNamesJson.clear();
		extraNamesJson.clear();
		
		commonNamesJson = JsonUtilities::vecToJsonArray(fq(overrideCommonList));
		for(QString & n : all)
			extraNamesJson.append(fq(n));
	}
	
	std::vector<InstalledModules::ModuleInfo> orderedModules = {};
	for(auto & name : commonNamesJson) 
		if(modules.find(name.asString()) != modules.end()) {
			modules[name.asString()].common = true;
			orderedModules	.push_back(modules[name.asString()]);
			modules			.erase(name.asString());
		}
	
	for(auto & name : extraNamesJson)
		if(modules.find(name.asString()) != modules.end()) {
			orderedModules	.push_back(modules[name.asString()]);
			modules			.erase(name.asString());
		}

	//insert leftover modules
	for(auto& module : modules)
		orderedModules.push_back(module.second);

	return orderedModules;
}

std::vector<std::string> InstalledModules::missingDefaultModules()
{
	std::ifstream in(AppDirs::bundledModulesDir().toStdString() + settingsPath);
	Json::Value settings;
	Json::Reader().parse(in, settings);
	const auto * overrideCommon = JASPConfiguration::getInstance()->getOverrideCommon();
	auto defaults = overrideCommon && !overrideCommon->isEmpty()
		? fq(*overrideCommon)
		: JsonUtilities::jsonStringArrayToVec(settings.get("common", Json::arrayValue));
	const auto installed = getInstalledModuleVersions();
	std::erase_if(defaults, [&](const std::string & name) { return installed.contains(name); });
	return defaults;
}



std::map<std::string, std::string> InstalledModules::getInstalledModuleVersions()
{
	std::map<std::string, std::string> moduleVersionMap;
	auto modules = getModules();
	for(auto& module : modules) {
		moduleVersionMap[module.name] = module.version.asString(3);
	}
	return moduleVersionMap;
}


