//
// Copyright (C) 2013-2026 University of Amsterdam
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
// You should have received a copy of the GNU Affero General Public License
// along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//
#include "processhelper.h"
#include "utilities/appdirs.h"
#include "qutils.h"
#include "log.h"
#include "dirs.h"

#include <QDir>
#include <QFileInfo>
#include <QLibraryInfo>
#include <QStringList>

namespace
{

void copyIfPresent(const QProcessEnvironment & src, QProcessEnvironment & dst, const QString & key)
{
	if (src.contains(key))
		dst.insert(key, src.value(key));
}

QString detectBundledJagsHome(const QDir & programDir, const QDir & rHome)
{
#ifdef _WIN32
	const QString candidates[] = {
		rHome.absoluteFilePath(QStringLiteral("opt/jags")),
		programDir.absoluteFilePath(QStringLiteral("R/opt/jags"))
	};
#else
	const QString candidates[] = {
		rHome.absoluteFilePath(QStringLiteral("opt/jags/lib/JAGS")),
		rHome.absoluteFilePath(QStringLiteral("opt/jags"))
	};
#endif
	for (const QString & cand : candidates)
	{
		if (QFileInfo(cand).isDir())
			return QDir::cleanPath(cand);
	}
	return {};
}

} // namespace

QProcessEnvironment ProcessHelper::buildCleanEngineEnvironment(const QProcessEnvironment & hostEnv,
															   const QString & runnerTmp,
															   const QString & runnerHome)
{
	QDir				programDir	= AppDirs::programDir();
	QString				engineExe	= programDir.absoluteFilePath(QStringLiteral("JASPEngine"));
	QDir				rHome		= AppDirs::rHome();
	QString				tzDir		= AppDirs::rHome() + QStringLiteral("/share/zoneinfo");
	QProcessEnvironment env; // Start completely empty!

	// 1. Minimal OS runtime passthrough (copied from host ONLY if present)
#ifdef _WIN32
	static const QStringList kPassthrough = {
		QStringLiteral("SystemRoot"),
		QStringLiteral("WINDIR"),
		QStringLiteral("ComSpec"),
		QStringLiteral("NUMBER_OF_PROCESSORS"),
		QStringLiteral("PROCESSOR_ARCHITECTURE"),
		QStringLiteral("OMP_NUM_THREADS"),
		QStringLiteral("OPENBLAS_NUM_THREADS"),
	};
#else
	static const QStringList kPassthrough = {
		QStringLiteral("LANG"),
		QStringLiteral("LC_ALL"),
		QStringLiteral("LC_CTYPE"),
		QStringLiteral("LC_MESSAGES"),
		QStringLiteral("LC_NUMERIC"),
		QStringLiteral("LC_COLLATE"),
		QStringLiteral("LC_TIME"),
		QStringLiteral("TZ"),
		QStringLiteral("LD_LIBRARY_PATH"),
		QStringLiteral("DYLD_LIBRARY_PATH"),
		QStringLiteral("FONTCONFIG_PATH"),
		QStringLiteral("FONTCONFIG_FILE"),
		QStringLiteral("OMP_NUM_THREADS"),
		QStringLiteral("OPENBLAS_NUM_THREADS"),
		QStringLiteral("R_DEFAULT_PACKAGES"),
	};
#endif
	for (const QString & key : kPassthrough)
		copyIfPresent(hostEnv, env, key);

	QString customRLibrary;
#ifdef JASP_DEBUG
	if (hostEnv.contains(QStringLiteral("JASP_R_Library")))
		customRLibrary = QStringLiteral(":") + hostEnv.value(QStringLiteral("JASP_R_Library"));
#endif

	// 2. Private scratch & fake home
	if (!runnerTmp.isEmpty())
	{
		env.insert(QStringLiteral("TMPDIR"), runnerTmp);
		env.insert(QStringLiteral("TEMP"),   runnerTmp);
		env.insert(QStringLiteral("TMP"),    runnerTmp);
		env.insert(QStringLiteral("R_USER_CACHE_DIR"), QDir(runnerTmp).absoluteFilePath(QStringLiteral("rcache")));
#ifndef _WIN32
		env.insert(QStringLiteral("XDG_CACHE_HOME"), QDir(runnerTmp).absoluteFilePath(QStringLiteral("xdg_cache")));
#endif
	}

	if (!runnerHome.isEmpty())
	{
#ifdef _WIN32
		env.insert(QStringLiteral("USERPROFILE"),  runnerHome);
		env.insert(QStringLiteral("LOCALAPPDATA"), QDir(runnerHome).absoluteFilePath(QStringLiteral("AppData/Local")));
		env.insert(QStringLiteral("APPDATA"),      QDir(runnerHome).absoluteFilePath(QStringLiteral("AppData/Roaming")));
#else
		env.insert(QStringLiteral("HOME"),            runnerHome);
		env.insert(QStringLiteral("XDG_CONFIG_HOME"), QDir(runnerHome).absoluteFilePath(QStringLiteral(".config")));
		env.insert(QStringLiteral("XDG_DATA_HOME"),   QDir(runnerHome).absoluteFilePath(QStringLiteral(".local/share")));
#endif
	}

	// 3. Neutralize user R startup files (never read ~/.Rprofile, ~/.Renviron, ~/.Rhistory)
	env.insert(QStringLiteral("R_PROFILE_USER"), QString());
	env.insert(QStringLiteral("R_ENVIRON_USER"), QString());
	env.insert(QStringLiteral("R_HISTFILE"),     QString());

	// 4. Classic JASP engine & R variables
	env.insert(QStringLiteral("JASPENGINE_LOCATION"), engineExe);
	env.insert(QStringLiteral("JASP_TMP_DIR"),        tq(Dirs::tempDir()));
	env.insert(QStringLiteral("R_HOME"),              rHome.absolutePath());
	env.insert(QStringLiteral("TZDIR"),               tzDir);

	// Sandboxed analysis engines must save the jaspResults RDS as well: Autostat Report reads its results from it.
	env.insert(QString::fromLatin1(kResultsRdsEnvVar), QStringLiteral("1"));

	// 5. Clean PATH and platform-specific R / JAGS settings (NEVER inherit host JAGS_HOME!)
	const QString bundledJags = detectBundledJagsHome(programDir, rHome);
	if (!bundledJags.isEmpty())
		env.insert(QStringLiteral("JAGS_HOME"), bundledJags);

#ifdef _WIN32
	if (runnerTmp.isEmpty())
		env.insert(QStringLiteral("TMPDIR"), AppDirs::RtmpDir());

	const QString rArch =
#ifdef _WIN64
		QStringLiteral("x64");
#else
		QStringLiteral("i386");
#endif
	QStringList winPath = {
		programDir.absolutePath(),
		rHome.absoluteFilePath(QStringLiteral("bin")),
		rHome.absoluteFilePath(QStringLiteral("bin/") + rArch),
		rHome.absoluteFilePath(QStringLiteral("R/library/Rcpp/libs/") + rArch),
		rHome.absoluteFilePath(QStringLiteral("R/library/RInside/libs/") + rArch),
	};
	const QString jagsBinA = rHome.absoluteFilePath(QStringLiteral("opt/jags/") + rArch + QStringLiteral("/bin"));
	const QString jagsBinB = programDir.absoluteFilePath(QStringLiteral("R/opt/jags/") + rArch + QStringLiteral("/bin"));
	if (QFileInfo(jagsBinA).isDir())
		winPath.append(jagsBinA);
	else if (QFileInfo(jagsBinB).isDir())
		winPath.append(jagsBinB);

	const QString qtDir = hostEnv.value(QStringLiteral("QTDIR"));
	if (!qtDir.isEmpty())
	{
		const QString qtBin = QDir(qtDir).absoluteFilePath(QStringLiteral("bin"));
		if (QFileInfo(qtBin).isDir())
			winPath.append(qtBin);
	}

	// JASPEngine.exe links Qt directly (Qt6Core/Qt6Gui/Qt6Sql): on a dev tree the Qt DLLs
	// are not beside the engine but in the Qt install that built it, and the host's QTDIR
	// is not always set (e.g. RPC/gate harnesses) — the sandboxed engine then died at
	// startup with 0xC0000135 (STATUS_DLL_NOT_FOUND). Also consult the compiled-in Qt
	// binaries path: in an installed JASP the DLLs sit next to the engine (programDir,
	// above) and a nonexistent built-in path is simply skipped.
	const QString qtBinBuiltIn = QLibraryInfo::path(QLibraryInfo::BinariesPath);
	if (!qtBinBuiltIn.isEmpty() && QFileInfo(qtBinBuiltIn).isDir() && !winPath.contains(qtBinBuiltIn))
		winPath.append(qtBinBuiltIn);

	const QString sysRoot = hostEnv.value(QStringLiteral("SystemRoot"), QStringLiteral("C:\\Windows"));
	winPath.append(QDir(sysRoot).absoluteFilePath(QStringLiteral("System32")));
	winPath.append(sysRoot);
	env.insert(QStringLiteral("PATH"), winPath.join(QLatin1Char(';')));

	env.insert(QStringLiteral("R_LIBS"),
			   programDir.absoluteFilePath(QStringLiteral("Modules/Tools/R_cpp_includes_library")) + QStringLiteral(";") + rHome.absoluteFilePath(QStringLiteral("library")));
	env.insert(QStringLiteral("R_ENVIRON"), QStringLiteral("something-which-doesn't-exist"));
	env.insert(QStringLiteral("R_PROFILE"), QStringLiteral("something-which-doesn't-exist"));
#else
	QStringList unixPath;
	const QString rBin = rHome.absoluteFilePath(QStringLiteral("bin"));
	if (QFileInfo(rBin).isDir())
		unixPath.append(rBin);
	const QString jagsBin = rHome.absoluteFilePath(QStringLiteral("opt/jags/bin"));
	if (QFileInfo(jagsBin).isDir())
		unixPath.append(jagsBin);
	for (const QString & sysDir : { QStringLiteral("/app/bin"), QStringLiteral("/usr/local/bin"), QStringLiteral("/usr/bin"), QStringLiteral("/bin") })
	{
		if (QFileInfo(sysDir).isDir() && !unixPath.contains(sysDir))
			unixPath.append(sysDir);
	}
	env.insert(QStringLiteral("PATH"), unixPath.join(QLatin1Char(':')));

#ifdef __APPLE__
	env.insert(QStringLiteral("RHOME"),       rHome.absolutePath());
	env.insert(QStringLiteral("JASP_R_HOME"), rHome.absolutePath());
	env.insert(QStringLiteral("R_LIBS"),
			   programDir.absoluteFilePath(QStringLiteral("../Modules/Tools/R_cpp_includes_library")) + QStringLiteral(":") +
			   rHome.absoluteFilePath(QStringLiteral("library")) + QStringLiteral(":") +
			   programDir.absoluteFilePath(QStringLiteral("R/library")) + customRLibrary);
	env.insert(QStringLiteral("LC_CTYPE"), QStringLiteral("UTF-8"));
#elif defined(FLATPAK_USED)
	env.insert(QStringLiteral("R_LIBS"),          QStringLiteral("/app/Modules/Tools/R_cpp_includes_library:/app/lib64/R/library") + customRLibrary);
	env.insert(QStringLiteral("LD_LIBRARY_PATH"), QStringLiteral("/app/Modules/Tools/R_cpp_includes_library/RInside/lib/:/app/lib64/R/lib/"));
#else // Linux
	env.insert(QStringLiteral("R_LIBS"),
			   programDir.absoluteFilePath(QStringLiteral("../Modules/Tools/R_cpp_includes_library")) + QStringLiteral(":") +
			   programDir.absoluteFilePath(QStringLiteral("R/library")) + customRLibrary);
#endif
#endif

	env.insert(QStringLiteral("R_LIBS_SITE"), QString());
	env.insert(QStringLiteral("R_LIBS_USER"), AppDirs::userRLibrary());

#ifdef LINUX_LOCAL_BUILD
	env.insert(QStringLiteral("R_LIBS_USER"), AppDirs::programDir().absolutePath() + QStringLiteral("/../R/library"));
#endif

	return env;
}

QProcessEnvironment ProcessHelper::getProcessEnvironmentForJaspEngine(bool privileged,
																	  const QString & runnerTmp,
																	  const QString & runnerHome)
{
	if (!privileged && (!runnerTmp.isEmpty() || !runnerHome.isEmpty()))
	{
		QProcessEnvironment env = buildCleanEngineEnvironment(QProcessEnvironment::systemEnvironment(), runnerTmp, runnerHome);
		Log::log() << "Sandboxed engine env:" << "\n"
				   << "  PATH:            " << env.value("PATH") << "\n"
				   << "  R_HOME:          " << env.value("R_HOME") << "\n"
				   << "  R_LIBS:          " << env.value("R_LIBS") << "\n"
				   << "  R_LIBS_USER:     " << env.value("R_LIBS_USER") << "\n"
				   << "  TMPDIR:          " << env.value("TMPDIR") << "\n"
				   << "  LD_LIBRARY_PATH: " << env.value("LD_LIBRARY_PATH") << "\n"
				   << std::endl;
		return env;
	}

	QDir				programDir	= AppDirs::programDir();
	QString				engineExe	= programDir.absoluteFilePath("JASPEngine");
	QProcessEnvironment env			= QProcessEnvironment::systemEnvironment();
	
	env.insert("R_REMOTES_NO_ERRORS_FROM_WARNINGS", "true"); //Otherwise installing dependencies for modules can crap out on ridiculous warnings
	env.insert("RENV_PATHS_ROOT",					AppDirs::renvRootLocation());
	env.insert("RENV_PATHS_CACHE",					AppDirs::renvCacheLocations());
	env.insert("RENV_CONFIG_INSTALL_VERBOSE",		"TRUE"); // force renv package installation to be verbose (see https://rstudio.github.io/renv/reference/config.html#renv-config-install-verbose)

	
	//Seems a bit weird but we need to tell this to jaspBase so it can tell renv to run it again because that will be running in a subprocess. 
	//Which also means we have the following process -> subprocess structure while installing a dynamic module:
	// jasp -> JASPEngine with R-embedded -> Separate R -> separate instances of JASPEngine...
	env.insert("JASPENGINE_LOCATION",				engineExe);

	// Ask jaspBase to save the jaspResults RDS for finished analyses —
	// Autostat Report reads its results back from that file.
	env.insert(kResultsRdsEnvVar, "1");

	QString TZDIR		= AppDirs::rHome() + "/share/zoneinfo";
	QString rHomePath	= AppDirs::rHome();
	QDir	rHome		= rHomePath ;

	QString custom_R_library = "";
#ifdef JASP_DEBUG
	// allow an environment variables to specify the location of packages
	if (env.contains("JASP_R_Library"))
		custom_R_library = ":" + env.value("JASP_R_Library");
#endif
		env.insert("JASP_TMP_DIR", QString(Dirs::tempDir().c_str()));
#ifdef _WIN32
		//set R_TMP_DIR to appdata dir for win appcontainers if anyone ever change tmp behaviour it will fallback to this
		env.insert("TMPDIR", AppDirs::RtmpDir());
#if defined(ARCH_32)
#define ARCH_SUBPATH "i386"
#else
#define ARCH_SUBPATH "x64"
#endif

	ProcessHelper::fixPATHForWindows(env);

	QString _R_HOME		= rHome.absolutePath(),
			JAGS_HOME	= programDir.absoluteFilePath("R/opt/jags/");

	Log::log() << "R_HOME set to " << _R_HOME << std::endl;

	env.insert("R_HOME",			_R_HOME);
	env.insert("JAGS_HOME",			JAGS_HOME);
	
#undef ARCH_SUBPATH


	env.insert("R_LIBS",			programDir.absoluteFilePath("Modules/Tools/R_cpp_includes_library") + ";" + _R_HOME + "/library");

	env.insert("R_ENVIRON",			"something-which-doesn't-exist");
	env.insert("R_PROFILE",			"something-which-doesn't-exist");
	env.insert("R_PROFILE_USER",	"something-which-doesn't-exist");
	env.insert("R_ENVIRON_USER",	"something-which-doesn't-exist");
	env.insert("TZDIR",				TZDIR);

	//Lets set LC_ALL to utf8 before the process starts.
	//env.insert("LC_ALL", ".UTF8");			  
	//Actually we already set ACP to utf8 and that is enough!
	//Also setting this breaks the check for the output of R CMD config CC we use to avoid problems on mac...

#elif __APPLE__
	env.insert("PATH",				rHome.absoluteFilePath("bin") + ":" + env.value("PATH"));
	env.insert("R_HOME",			rHome.absolutePath());
	env.insert("RHOME",				rHome.absolutePath()); //For Rscript
	env.insert("JASP_R_HOME",		rHome.absolutePath()); //Used by the modified R script in jasp-required-files/Framework/etc/bin to make sure we use the actual R of JASP! (https://github.com/jasp-stats/INTERNAL-jasp/issues/452)
	env.insert("R_LIBS",			programDir.absoluteFilePath("../Modules/Tools/R_cpp_includes_library") + ":" + rHome.absoluteFilePath("library") + ":" + programDir.absoluteFilePath("R/library") + custom_R_library);
	env.insert("JAGS_HOME",			rHome.absolutePath() + "/opt/jags/lib/JAGS/");

	env.insert("LC_CTYPE",			"UTF-8"); //This isn't really a locale but seems necessary to get proper output from gettext on mac
	env.insert("TZDIR",				TZDIR);
#elif FLATPAK_USED
	env.insert("R_HOME",			rHome.absolutePath());
	env.insert("R_LIBS",			"/app/Modules/Tools/R_cpp_includes_library:/app/lib64/R/library" + custom_R_library);
	env.insert("LD_LIBRARY_PATH",	"/app/Modules/Tools/R_cpp_includes_library/RInside/lib/:/app/lib64/R/lib/");
#else  // linux
	env.insert("R_HOME",			rHome.absolutePath());
	env.insert("R_LIBS",			programDir.absoluteFilePath("../Modules/Tools/R_cpp_includes_library") + ":" + programDir.absoluteFilePath("R/library") + custom_R_library);
#endif

	env.insert("R_LIBS_SITE",		"");
	env.insert("R_LIBS_USER",		AppDirs::userRLibrary().toStdString().c_str());

#ifdef LINUX_LOCAL_BUILD
	// Sorry Joris, I still had to do this because I couldn't get your method to work!
	env.insert("R_LIBS_USER", (AppDirs::programDir().absolutePath().toStdString() + "/../R/library").c_str());
#endif

	Log::log() <<	"PATH:            "	<< env.value("PATH")			<< "\n" <<
					"R_HOME:          "	<< env.value("R_HOME")			<< "\n" <<
					"R_LIBS:          "	<< env.value("R_LIBS")			<< "\n" <<
					"R_LIBS_USER:     "	<< env.value("R_LIBS_USER")		<< "\n" <<
					"LD_LIBRARY_PATH: "	<< env.value("LD_LIBRARY_PATH") << "\n" <<
					std::endl;

	return(env);	
}

#ifdef _WIN32 
///Overwrites the PATH with a simple clean one
void ProcessHelper::fixPATHForWindows(QProcessEnvironment & env, bool inheritHostPath)
{
	const QString R_ARCH =
#ifdef _WIN64
		"x64";
#else
		"i386";
#endif

	QStringList pathEntries = {
		AppDirs::programDir().absolutePath(),
		QDir(AppDirs::rHome()).absoluteFilePath("bin"),
		QDir(AppDirs::rHome()).absoluteFilePath("bin/" + R_ARCH),
		QDir(AppDirs::rHome()).absoluteFilePath("R/library/Rcpp/libs/"  + R_ARCH),
		QDir(AppDirs::rHome()).absoluteFilePath("R/library/RInside/libs/"  + R_ARCH),
	};
	if (inheritHostPath && !env.value("PATH").isEmpty())
		pathEntries.append(env.value("PATH"));

	env.insert("PATH", pathEntries.join((";")));

	Log::log() << "Windows PATH was changed to: '" << env.value("PATH", "???") << "'" << std::endl;
}
#endif 
