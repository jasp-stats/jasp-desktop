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
// along with this program.  If not, see <http://www.gnu.org/licenses/>.
//

#ifdef _WIN32
// Keep all Win32 headers strictly in this compilation unit!

#include "wincontainermanager.h"
#include "processhelper.h"
#include "utilities/appdirs.h"
#include "dirs.h"
#include "log.h"
#include "qutils.h"

#include <windows.h>
#include <accctrl.h>
#include <aclapi.h>
#include <appmodel.h>
#include <sddl.h>
#include <userenv.h>

#include <QDir>
#include <QFileInfo>
#include <QLibraryInfo>
#include <QMutex>
#include <QMutexLocker>

#include <memory>
#include <set>
#include <string>
#include <utility>
#include <vector>

namespace
{

constexpr wchar_t kUnpackagedContainerName[] = L"_JASP_JASPENGINE_V1";
constexpr wchar_t kProfileInitMutexName[]    = L"Local\\JASP_AppContainerProfile_Init";

constexpr ACCESS_MASK kRoAccessMask = FILE_GENERIC_READ | FILE_GENERIC_EXECUTE;
constexpr ACCESS_MASK kRwAccessMask = FILE_GENERIC_READ | FILE_GENERIC_WRITE | FILE_GENERIC_EXECUTE | DELETE;

struct AppContainerIdentity
{
	PSID         sid       = nullptr;
	std::wstring sidString;
	std::wstring containerName;
	bool         packaged  = false;
	bool         valid     = false;
	QString      error;
};

QMutex g_aclCacheMutex;
std::set<std::pair<std::wstring, bool>> g_grantedAcls;
std::set<std::wstring> g_grantedAppPkgAcls;

std::wstring stripExtendedPathPrefix(std::wstring path)
{
	if (path.rfind(L"\\\\?\\UNC\\", 0) == 0)
		return L"\\\\" + path.substr(8);
	if (path.rfind(L"\\\\?\\", 0) == 0)
		return path.substr(4);
	return path;
}

std::wstring canonicalWindowsPath(const QString & path)
{
	const QString canon = EngineSandbox::canonicalOrAbsolutePath(path);
	return stripExtendedPathPrefix(QDir::toNativeSeparators(canon).toStdWString());
}

bool equalsIgnoreCase(const std::wstring & a, const wchar_t * b)
{
	return ::_wcsicmp(a.c_str(), b) == 0;
}

AppContainerIdentity resolveIdentityOnce()
{
	AppContainerIdentity id;

	// 1. Detect MSIX package family identity
	UINT32 familyLen = 0;
	LONG pkgRc = ::GetCurrentPackageFamilyName(&familyLen, nullptr);
	if (pkgRc == ERROR_INSUFFICIENT_BUFFER && familyLen > 1)
	{
		std::vector<wchar_t> buf(familyLen);
		pkgRc = ::GetCurrentPackageFamilyName(&familyLen, buf.data());
		if (pkgRc == ERROR_SUCCESS && familyLen > 1)
		{
			id.packaged      = true;
			id.containerName = std::wstring(buf.data(), familyLen - 1);
		}
	}

	if (!id.packaged)
		id.containerName = kUnpackagedContainerName;

	// 2. Serialize CreateAppContainerProfile across concurrent processes (avoids transient E_UNEXPECTED)
	HANDLE mtx = ::CreateMutexW(nullptr, FALSE, kProfileInitMutexName);
	bool acquired = false;
	if (mtx)
	{
		const DWORD waitRc = ::WaitForSingleObject(mtx, 5000);
		acquired = (waitRc == WAIT_OBJECT_0 || waitRc == WAIT_ABANDONED);
	}

	constexpr HRESULT kAlreadyExists = HRESULT_FROM_WIN32(ERROR_ALREADY_EXISTS);
	for (int attempt = 0; attempt < 4; ++attempt)
	{
		PSID createdSid = nullptr;
		const HRESULT hr = ::CreateAppContainerProfile(
			id.containerName.c_str(),
			id.containerName.c_str(),
			id.containerName.c_str(),
			nullptr,
			0,
			&createdSid);

		// CRITICAL for packaged apps: CreateAppContainerProfile returns a child SID instead of
		// the package-family SID, so always free and discard it and derive below.
		if (createdSid)
			::FreeSid(createdSid);

		if (SUCCEEDED(hr) || hr == kAlreadyExists)
			break;

		if (hr == E_UNEXPECTED && attempt < 3)
		{
			::Sleep(static_cast<DWORD>(50 * (attempt + 1)));
			continue;
		}

		Log::log() << "WinContainerManager: CreateAppContainerProfile returned hr=0x"
				   << std::hex << static_cast<unsigned long>(hr) << std::dec << std::endl;
		break;
	}

	if (acquired)
		::ReleaseMutex(mtx);
	if (mtx)
		::CloseHandle(mtx);

	// 3. Derive SID with WindowsAppSDK#787 SHA-256 fallback
	PSID derivedSid = nullptr;
	const HRESULT deriveHr = ::DeriveAppContainerSidFromAppContainerName(id.containerName.c_str(), &derivedSid);
	if (SUCCEEDED(deriveHr) && derivedSid != nullptr)
	{
		id.sid = derivedSid;
		LPWSTR strSid = nullptr;
		if (::ConvertSidToStringSidW(id.sid, &strSid) && strSid)
		{
			id.sidString = strSid;
			::LocalFree(strSid);
		}
		id.valid = true;
		return id;
	}

	// Fallback: manual SHA-256 over lowercase UTF-16LE containerName -> S-1-15-2-<7 uint32s>
	const QString computedSid = EngineSandbox::deriveAppContainerSidString(QString::fromStdWString(id.containerName));
	id.sidString = computedSid.toStdWString();
	PSID convertedSid = nullptr;
	if (::ConvertStringSidToSidW(id.sidString.c_str(), &convertedSid) && convertedSid != nullptr)
	{
		id.sid   = convertedSid;
		id.valid = true;
		Log::log() << "WinContainerManager: derived AppContainer SID via SHA-256 fallback ("
				   << fq(computedSid) << ", packaged=" << (id.packaged ? "true" : "false") << ")" << std::endl;
		return id;
	}

	id.error = QStringLiteral("Failed to derive AppContainer SID (deriveHr=0x%1, ConvertStringSidToSidW=%2)")
				   .arg(static_cast<unsigned long>(deriveHr), 8, 16, QLatin1Char('0'))
				   .arg(::GetLastError());
	return id;
}

const AppContainerIdentity & cachedIdentity()
{
	static const AppContainerIdentity s_id = resolveIdentityOnce();
	return s_id;
}

HANDLE cachedJobObject()
{
	static HANDLE s_job = []() -> HANDLE
	{
		HANDLE job = ::CreateJobObjectW(nullptr, nullptr);
		if (!job)
			return nullptr;
		JOBOBJECT_EXTENDED_LIMIT_INFORMATION info{};
		info.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
		if (!::SetInformationJobObject(job, JobObjectExtendedLimitInformation, &info, sizeof(info)))
		{
			::CloseHandle(job);
			return nullptr;
		}
		return job;
	}();
	return s_job;
}

ACCESS_MASK expandGenericFileRights(ACCESS_MASK mask)
{
	if (mask & GENERIC_ALL)
		mask |= FILE_GENERIC_READ | FILE_GENERIC_WRITE | FILE_GENERIC_EXECUTE | DELETE;
	if (mask & GENERIC_READ)
		mask |= FILE_GENERIC_READ;
	if (mask & GENERIC_WRITE)
		mask |= FILE_GENERIC_WRITE;
	if (mask & GENERIC_EXECUTE)
		mask |= FILE_GENERIC_EXECUTE;
	return mask;
}

bool daclGrantsSid(PACL dacl, PSID targetSid, bool isDir, ACCESS_MASK requiredMask)
{
	if (!dacl || !targetSid)
		return false;

	ACL_SIZE_INFORMATION aclInfo{};
	if (!::GetAclInformation(dacl, &aclInfo, sizeof(aclInfo), AclSizeInformation))
		return false;

	ACCESS_MASK selfMask  = 0;
	ACCESS_MASK childMask = 0;

	for (DWORD i = 0; i < aclInfo.AceCount; ++i)
	{
		LPVOID acePtr = nullptr;
		if (!::GetAce(dacl, i, &acePtr) || !acePtr)
			continue;

		const auto * header = static_cast<const ACE_HEADER *>(acePtr);
		if (header->AceType != ACCESS_ALLOWED_ACE_TYPE)
			continue;

		const auto * ace = static_cast<const ACCESS_ALLOWED_ACE *>(acePtr);
		PSID aceSid = const_cast<PSID>(reinterpret_cast<const void *>(&ace->SidStart));
		if (::EqualSid(aceSid, targetSid) == FALSE)
			continue;

		const ACCESS_MASK expanded = expandGenericFileRights(ace->Mask);
		if ((header->AceFlags & INHERIT_ONLY_ACE) == 0)
			selfMask |= expanded;
		if (isDir && (header->AceFlags & (OBJECT_INHERIT_ACE | CONTAINER_INHERIT_ACE)) == (OBJECT_INHERIT_ACE | CONTAINER_INHERIT_ACE))
			childMask |= expanded;
	}

	const bool selfOk  = (selfMask & requiredMask) == requiredMask;
	const bool childOk = !isDir || ((childMask & requiredMask) == requiredMask);
	return selfOk && childOk;
}

bool daclAlreadyGrants(const std::wstring & cleanPath, PSID appContainerSid, bool isDir, bool writable)
{
	PACL oldDacl = nullptr;
	PSECURITY_DESCRIPTOR sd = nullptr;
	const DWORD rc = ::GetNamedSecurityInfoW(
		cleanPath.c_str(),
		SE_FILE_OBJECT,
		DACL_SECURITY_INFORMATION,
		nullptr,
		nullptr,
		&oldDacl,
		nullptr,
		&sd);
	if (rc != ERROR_SUCCESS || !oldDacl)
	{
		if (sd)
			::LocalFree(sd);
		return false;
	}

	auto freeSd = std::unique_ptr<void, decltype(&::LocalFree)>(sd, &::LocalFree);

	const ACCESS_MASK requiredMask = writable ? kRwAccessMask : kRoAccessMask;
	if (daclGrantsSid(oldDacl, appContainerSid, isDir, requiredMask))
		return true;

	if (!writable)
	{
		BYTE anyPkgBuf[SECURITY_MAX_SID_SIZE]{};
		DWORD anyPkgSize = sizeof(anyPkgBuf);
		if (::CreateWellKnownSid(WinBuiltinAnyPackageSid, nullptr, anyPkgBuf, &anyPkgSize))
		{
			if (daclGrantsSid(oldDacl, reinterpret_cast<PSID>(anyPkgBuf), isDir, requiredMask))
				return true;
		}
	}

	return false;
}

// Shared executable / Qt runtime directories (e.g. an extracted portable ZIP in Downloads or QTDIR/bin)
// are loaded by both JASPEngine.exe (our AppContainer) and QtWebEngineProcess.exe (Chromium's own
// AppContainer / LPAC sandbox). Adding only JASP's single AppContainer SID to such a directory without
// ALL APPLICATION PACKAGES (S-1-15-2-1) and ALL RESTRICTED APP PACKAGES (S-1-15-2-2) breaks Chromium's
// sandboxed renderer with 0xC0000135 (STATUS_DLL_NOT_FOUND). Granting both standard package SIDs RX
// matches C:\Program Files' default ACL while leaving user/session directories scoped strictly to JASP's SID.
bool isSharedRuntimeBinaryDir(const QString & rawPath)
{
	const QFileInfo fi(rawPath);
	if (!fi.exists() || !fi.isDir())
		return false;

	const std::wstring target = canonicalWindowsPath(rawPath);
	if (target.empty())
		return false;

	auto matchesCanonical = [&target](const QString & candidate) -> bool
	{
		if (candidate.isEmpty())
			return false;
		const std::wstring c = canonicalWindowsPath(candidate);
		return !c.empty() && equalsIgnoreCase(target, c.c_str());
	};

	if (matchesCanonical(AppDirs::programDir().absolutePath())
		|| matchesCanonical(QLibraryInfo::path(QLibraryInfo::LibrariesPath))
		|| matchesCanonical(QLibraryInfo::path(QLibraryInfo::PluginsPath))
		|| matchesCanonical(QLibraryInfo::path(QLibraryInfo::BinariesPath)))
		return true;

	const QString qtDirEnv = qEnvironmentVariable("QTDIR");
	if (!qtDirEnv.isEmpty())
	{
		const QDir qtDir(qtDirEnv);
		if (matchesCanonical(qtDir.absolutePath())
			|| matchesCanonical(qtDir.absoluteFilePath(QStringLiteral("bin")))
			|| matchesCanonical(qtDir.absoluteFilePath(QStringLiteral("lib"))))
			return true;
	}

	const QDir dir(rawPath);
	return QFileInfo::exists(dir.filePath(QStringLiteral("QtWebEngineProcess.exe")))
		|| QFileInfo::exists(dir.filePath(QStringLiteral("Qt6WebEngineCore.dll")))
		|| QFileInfo::exists(dir.filePath(QStringLiteral("Qt6Core.dll")));
}

bool ensureAppPackagesReadAccess(const QString & rawPath)
{
	if (rawPath.isEmpty())
		return true;

	const QFileInfo fi(rawPath);
	if (!fi.exists())
		return true;

	const bool isDir = fi.isDir();
	const std::wstring cleanPath = canonicalWindowsPath(rawPath);
	if (cleanPath.empty())
		return true;

	{
		QMutexLocker lock(&g_aclCacheMutex);
		if (g_grantedAppPkgAcls.count(cleanPath) > 0)
			return true;
	}

	PSID anyPkgSid        = nullptr;
	PSID restrictedPkgSid = nullptr;
	const bool haveAny        = ::ConvertStringSidToSidW(L"S-1-15-2-1", &anyPkgSid) != FALSE && anyPkgSid != nullptr;
	const bool haveRestricted = ::ConvertStringSidToSidW(L"S-1-15-2-2", &restrictedPkgSid) != FALSE && restrictedPkgSid != nullptr;
	auto freeAny        = std::unique_ptr<void, decltype(&::LocalFree)>(anyPkgSid, &::LocalFree);
	auto freeRestricted = std::unique_ptr<void, decltype(&::LocalFree)>(restrictedPkgSid, &::LocalFree);

	if (!haveAny)
		return false;

	PACL oldDacl = nullptr;
	PSECURITY_DESCRIPTOR sd = nullptr;
	DWORD status = ::GetNamedSecurityInfoW(
		cleanPath.c_str(),
		SE_FILE_OBJECT,
		DACL_SECURITY_INFORMATION,
		nullptr,
		nullptr,
		&oldDacl,
		nullptr,
		&sd);

	if (status != ERROR_SUCCESS)
	{
		if (sd)
			::LocalFree(sd);
		Log::log() << "WinContainerManager: GetNamedSecurityInfoW failed on '"
				   << fq(QString::fromStdWString(cleanPath)) << "' (err=" << status << ")" << std::endl;
		return false;
	}

	auto freeSd = std::unique_ptr<void, decltype(&::LocalFree)>(sd, &::LocalFree);

	const bool anyOk        = daclGrantsSid(oldDacl, anyPkgSid, isDir, kRoAccessMask);
	const bool restrictedOk = !haveRestricted || daclGrantsSid(oldDacl, restrictedPkgSid, isDir, kRoAccessMask);
	if (anyOk && restrictedOk)
	{
		QMutexLocker lock(&g_aclCacheMutex);
		g_grantedAppPkgAcls.insert(cleanPath);
		g_grantedAcls.insert(std::make_pair(cleanPath, false));
		return true;
	}

	std::vector<EXPLICIT_ACCESSW> entries;
	auto appendGrant = [&](PSID sid)
	{
		EXPLICIT_ACCESSW access{};
		access.grfAccessMode                    = GRANT_ACCESS;
		access.grfAccessPermissions             = kRoAccessMask;
		access.grfInheritance                   = isDir ? (OBJECT_INHERIT_ACE | CONTAINER_INHERIT_ACE) : NO_INHERITANCE;
		access.Trustee.MultipleTrusteeOperation = NO_MULTIPLE_TRUSTEE;
		access.Trustee.pMultipleTrustee         = nullptr;
		access.Trustee.TrusteeForm              = TRUSTEE_IS_SID;
		access.Trustee.TrusteeType              = TRUSTEE_IS_WELL_KNOWN_GROUP;
		access.Trustee.ptstrName                = reinterpret_cast<LPWSTR>(sid);
		entries.push_back(access);
	};

	if (!anyOk)
		appendGrant(anyPkgSid);
	if (haveRestricted && !restrictedOk)
		appendGrant(restrictedPkgSid);

	PACL newDacl = nullptr;
	status = ::SetEntriesInAclW(static_cast<ULONG>(entries.size()), entries.data(), oldDacl, &newDacl);
	if (status == ERROR_SUCCESS && newDacl)
	{
		std::wstring mutablePath = cleanPath;
		status = ::SetNamedSecurityInfoW(
			mutablePath.data(),
			SE_FILE_OBJECT,
			DACL_SECURITY_INFORMATION,
			nullptr,
			nullptr,
			newDacl,
			nullptr);
		::LocalFree(newDacl);
	}

	if (status == ERROR_SUCCESS)
	{
		QMutexLocker lock(&g_aclCacheMutex);
		g_grantedAppPkgAcls.insert(cleanPath);
		g_grantedAcls.insert(std::make_pair(cleanPath, false));
		return true;
	}

	Log::log() << "WinContainerManager: SetNamedSecurityInfoW (AppPackages RO) failed on '"
			   << fq(QString::fromStdWString(cleanPath)) << "' (err=" << status << ")" << std::endl;
	return false;
}

bool ensureAccess(PSID appContainerSid, const QString & rawPath, bool writable)
{
	if (rawPath.isEmpty())
		return true;

	const QFileInfo fi(rawPath);
	if (!fi.exists())
		return true;

	const bool isDir = fi.isDir();
	const std::wstring cleanPath = canonicalWindowsPath(rawPath);
	if (cleanPath.empty())
		return true;

	const auto cacheKey = std::make_pair(cleanPath, writable);
	{
		QMutexLocker lock(&g_aclCacheMutex);
		if (g_grantedAcls.count(cacheKey) > 0)
			return true;
		// A cached RW grant already subsumes RO
		if (!writable && g_grantedAcls.count(std::make_pair(cleanPath, true)) > 0)
			return true;
	}

	if (daclAlreadyGrants(cleanPath, appContainerSid, isDir, writable))
	{
		QMutexLocker lock(&g_aclCacheMutex);
		g_grantedAcls.insert(cacheKey);
		return true;
	}

	PACL oldDacl = nullptr;
	PACL newDacl = nullptr;
	PSECURITY_DESCRIPTOR sd = nullptr;

	DWORD status = ::GetNamedSecurityInfoW(
		cleanPath.c_str(),
		SE_FILE_OBJECT,
		DACL_SECURITY_INFORMATION,
		nullptr,
		nullptr,
		&oldDacl,
		nullptr,
		&sd);

	if (status != ERROR_SUCCESS)
	{
		if (sd)
			::LocalFree(sd);
		Log::log() << "WinContainerManager: GetNamedSecurityInfoW failed on '"
				   << fq(QString::fromStdWString(cleanPath)) << "' (err=" << status << ")" << std::endl;
		return false;
	}

	auto freeSd = std::unique_ptr<void, decltype(&::LocalFree)>(sd, &::LocalFree);

	EXPLICIT_ACCESSW access{};
	access.grfAccessMode        = GRANT_ACCESS;
	access.grfAccessPermissions = writable ? kRwAccessMask : kRoAccessMask;
	access.grfInheritance       = isDir ? (OBJECT_INHERIT_ACE | CONTAINER_INHERIT_ACE) : NO_INHERITANCE;
	access.Trustee.MultipleTrusteeOperation = NO_MULTIPLE_TRUSTEE;
	access.Trustee.pMultipleTrustee         = nullptr;
	access.Trustee.TrusteeForm              = TRUSTEE_IS_SID;
	access.Trustee.TrusteeType              = TRUSTEE_IS_GROUP;
	access.Trustee.ptstrName                = reinterpret_cast<LPWSTR>(appContainerSid);

	status = ::SetEntriesInAclW(1, &access, oldDacl, &newDacl);
	if (status == ERROR_SUCCESS && newDacl)
	{
		std::wstring mutablePath = cleanPath;
		status = ::SetNamedSecurityInfoW(
			mutablePath.data(),
			SE_FILE_OBJECT,
			DACL_SECURITY_INFORMATION,
			nullptr,
			nullptr,
			newDacl,
			nullptr);
		::LocalFree(newDacl);
	}

	if (status == ERROR_SUCCESS)
	{
		QMutexLocker lock(&g_aclCacheMutex);
		g_grantedAcls.insert(cacheKey);
		return true;
	}

	Log::log() << "WinContainerManager: SetNamedSecurityInfoW (" << (writable ? "RW" : "RO")
			   << ") failed on '" << fq(QString::fromStdWString(cleanPath))
			   << "' (err=" << status << ")" << std::endl;
	return false;
}

// Custom/restricted desktop fix (prevents 0xC0000142 STATUS_DLL_INIT_FAILED in user32!DllMain)
std::wstring resolveSafeDesktopName()
{
	auto queryObjectName = [](HANDLE h) -> std::wstring
	{
		if (!h)
			return {};
		DWORD needed = 0;
		::GetUserObjectInformationW(h, UOI_NAME, nullptr, 0, &needed);
		if (needed == 0)
			return {};
		std::vector<wchar_t> buf((needed / sizeof(wchar_t)) + 1, 0);
		if (!::GetUserObjectInformationW(h, UOI_NAME, buf.data(), needed, &needed))
			return {};
		return std::wstring(buf.data());
	};

	const std::wstring winsta  = queryObjectName(::GetProcessWindowStation());
	const std::wstring desktop = queryObjectName(::GetThreadDesktop(::GetCurrentThreadId()));

	if (equalsIgnoreCase(winsta, L"WinSta0") && !equalsIgnoreCase(desktop, L"Default"))
	{
		HDESK hDefault = ::OpenDesktopW(L"Default", 0, FALSE, READ_CONTROL);
		if (hDefault)
		{
			::CloseDesktop(hDefault);
			return L"WinSta0\\Default";
		}
	}
	return {};
}

class ScopedAppContainerStartupInfo
{
public:
	explicit ScopedAppContainerStartupInfo(PSID sid)
	{
		_sc.AppContainerSid = sid;
		_sc.Capabilities    = nullptr;
		_sc.CapabilityCount = 0;
		_sc.Reserved        = 0;

		_si.StartupInfo.cb = sizeof(STARTUPINFOEXW);

		SIZE_T attrSize = 0;
		::InitializeProcThreadAttributeList(nullptr, 1, 0, &attrSize);
		if (attrSize == 0)
			return;

		_attrBuf.resize(attrSize);
		_si.lpAttributeList = reinterpret_cast<LPPROC_THREAD_ATTRIBUTE_LIST>(_attrBuf.data());
		if (!::InitializeProcThreadAttributeList(_si.lpAttributeList, 1, 0, &attrSize))
			return;
		_attrInitialized = true;

		if (!::UpdateProcThreadAttribute(
				_si.lpAttributeList,
				0,
				PROC_THREAD_ATTRIBUTE_SECURITY_CAPABILITIES,
				&_sc,
				sizeof(_sc),
				nullptr,
				nullptr))
		{
			return;
		}

		_desktopName = resolveSafeDesktopName();
		if (!_desktopName.empty())
			_si.StartupInfo.lpDesktop = _desktopName.data();

		_valid = true;
	}

	~ScopedAppContainerStartupInfo()
	{
		if (_attrInitialized && _si.lpAttributeList)
			::DeleteProcThreadAttributeList(_si.lpAttributeList);
	}

	ScopedAppContainerStartupInfo(const ScopedAppContainerStartupInfo &) = delete;
	ScopedAppContainerStartupInfo & operator=(const ScopedAppContainerStartupInfo &) = delete;

	bool isValid() const { return _valid; }
	LPSTARTUPINFOW startupInfo() { return &_si.StartupInfo; }

private:
	SECURITY_CAPABILITIES _sc{};
	STARTUPINFOEXW        _si{};
	std::vector<BYTE>     _attrBuf;
	std::wstring          _desktopName;
	bool                  _attrInitialized = false;
	bool                  _valid           = false;
};

enum class ProbeMode { ReadOnly, ReadWrite };

QString describeProbeFailure(int exitCode, const QStringList & paths)
{
	static const char * stageNames[] = {
		"",
		"enumerate directory",
		"open existing file",
		"read existing file",
		"create probe file",
		"write probe file",
		"reopen probe file",
		"read back probe file",
		"delete probe file"
	};

	if (exitCode == -1)
		return QStringLiteral("checker usage error (wrong arguments)");

	const int stage     = (exitCode >> 24) & 0xFF;
	const int pathIndex = (exitCode >> 16) & 0xFF;
	const int winError  = exitCode & 0xFFFF;
	const QString path  = (pathIndex >= 0 && pathIndex < paths.size()) ? paths[pathIndex] : QStringLiteral("?");
	const QString stageName = (stage > 0 && stage < 9) ? QString::fromLatin1(stageNames[stage]) : QStringLiteral("unknown stage");

	return QStringLiteral("stage='%1' path='%2' winError=%3").arg(stageName, path).arg(winError);
}

bool runPermissionProbe(PSID sid, const QStringList & paths, ProbeMode mode, QString & failureReason)
{
	const QString checkerExecutable = AppDirs::programDir().absoluteFilePath(QStringLiteral("ContainerFilePermissionChecker"));
	ScopedAppContainerStartupInfo scopedSi(sid);
	if (!scopedSi.isValid())
	{
		failureReason = QStringLiteral("failed to initialize AppContainer attribute list");
		return false;
	}

	QProcess checkProc;
	QProcessEnvironment env = QProcessEnvironment::systemEnvironment();
	ProcessHelper::fixPATHForWindows(env);
	checkProc.setProcessEnvironment(env);

	QStringList args;
	args << (mode == ProbeMode::ReadWrite ? QStringLiteral("-rw") : QStringLiteral("-r"));
	for (const QString & p : paths)
		args << p;

	checkProc.setCreateProcessArgumentsModifier([&scopedSi](QProcess::CreateProcessArguments * cpa)
	{
		cpa->inheritHandles = false;
		cpa->flags |= EXTENDED_STARTUPINFO_PRESENT | CREATE_NO_WINDOW;
		cpa->startupInfo = scopedSi.startupInfo();
	});

	checkProc.start(checkerExecutable, args);
	checkProc.setCreateProcessArgumentsModifier({});

	if (!checkProc.waitForFinished(5000))
	{
		checkProc.kill();
		checkProc.waitForFinished(1000);
		failureReason = QStringLiteral("permission checker timed out on [%1]").arg(paths.join(QStringLiteral(", ")));
		return false;
	}

	if (checkProc.exitStatus() != QProcess::NormalExit)
	{
		failureReason = QStringLiteral("permission checker crashed (exitCode=%1)").arg(checkProc.exitCode());
		return false;
	}

	const int exitCode = checkProc.exitCode();
	if (exitCode != 0)
	{
		failureReason = describeProbeFailure(exitCode, paths);
		return false;
	}
	return true;
}

bool checkAnyPathEfsEncrypted(const QStringList & paths)
{
	bool anyEncrypted = false;
	for (const QString & p : paths)
	{
		const std::wstring wpath = canonicalWindowsPath(p);
		const DWORD attrs = ::GetFileAttributesW(wpath.c_str());
		if (attrs == INVALID_FILE_ATTRIBUTES)
		{
			Log::log() << "EFS check: could not read attributes of '" << fq(p) << "'" << std::endl;
		}
		else if (attrs & FILE_ATTRIBUTE_ENCRYPTED)
		{
			anyEncrypted = true;
			Log::log() << "EFS check: '" << fq(p) << "' is EFS-ENCRYPTED; ACL grants alone cannot decrypt EFS!" << std::endl;
		}
	}
	return anyEncrypted;
}

} // namespace

SandboxStatus WinContainerManager::probe()
{
	const AppContainerIdentity & id = cachedIdentity();
	if (!id.valid || !id.sid)
	{
		return {
			SandboxState::Degraded,
			QStringLiteral("windows_appcontainer"),
			{},
			id.error.isEmpty() ? QStringLiteral("Failed to resolve AppContainer SID") : id.error
		};
	}

	const QString programDir  = AppDirs::programDir().absolutePath();
	const QString tempDir     = tq(Dirs::tempDir());
	const QString sandboxDocs = AppDirs::sandboxedDocuments();
	const QString rtmpDir     = AppDirs::RtmpDir();

	const QStringList roProbePaths = { programDir };
	const QStringList rwProbePaths = { tempDir, sandboxDocs };

	const bool efsEncrypted = checkAnyPathEfsEncrypted({ programDir, tempDir, sandboxDocs, rtmpDir });

	// Ensure minimal ACLs before probing (daclAlreadyGrants makes repeated runs / Program Files instant).
	// programDir holds QtWebEngineProcess.exe and Qt DLLs, so grant ALL APPLICATION PACKAGES +
	// ALL RESTRICTED APP PACKAGES RX rather than only JASP's single engine AppContainer SID.
	if (!id.packaged)
		ensureAppPackagesReadAccess(programDir);
	for (const QString & rw : { tempDir, sandboxDocs, rtmpDir })
		ensureAccess(id.sid, rw, /*writable=*/true);

	QString failure;
	if (!runPermissionProbe(id.sid, roProbePaths, ProbeMode::ReadOnly, failure))
	{
		return {
			SandboxState::Degraded,
			QStringLiteral("windows_appcontainer"),
			{},
			QStringLiteral("RO probe failed (%1; packaged=%2, efs_encrypted=%3)")
				.arg(failure, id.packaged ? QStringLiteral("true") : QStringLiteral("false"), efsEncrypted ? QStringLiteral("true") : QStringLiteral("false"))
		};
	}

	if (!runPermissionProbe(id.sid, rwProbePaths, ProbeMode::ReadWrite, failure))
	{
		return {
			SandboxState::Degraded,
			QStringLiteral("windows_appcontainer"),
			{},
			QStringLiteral("RW probe failed (%1; packaged=%2, efs_encrypted=%3)")
				.arg(failure, id.packaged ? QStringLiteral("true") : QStringLiteral("false"), efsEncrypted ? QStringLiteral("true") : QStringLiteral("false"))
		};
	}

	return {
		SandboxState::Active,
		QStringLiteral("windows_appcontainer"),
		{ QStringLiteral("fs_allowlist"), QStringLiteral("net_deny"), QStringLiteral("ipc_scope"), QStringLiteral("signal_scope") },
		QString()
	};
}

bool WinContainerManager::launchSandboxedEngine(QProcess * engineProcess,
												const QString & engineExe,
												const QStringList & args,
												const SandboxPolicy & policy)
{
	if (!engineProcess)
		return false;

	const AppContainerIdentity & id = cachedIdentity();
	if (!id.valid || !id.sid)
	{
		Log::log() << "WinContainerManager: cannot launch sandboxed engine without valid AppContainer SID: "
				   << fq(id.error) << std::endl;
		return false;
	}

	// Narrow RO grants (cached + daclAlreadyGrants pre-check avoids touching system-owned Program Files / WindowsApps).
	// Process shared runtime binary dirs (programDir, QTDIR/bin, etc.) first using ALL APPLICATION PACKAGES +
	// ALL RESTRICTED APP PACKAGES RX so Chromium's sandboxed QtWebEngineProcess.exe can load Qt DLLs too, and so
	// engineExe inherits S-1-15-2-1 without adding a lone engine-only ACE.
	const QString programDirPath = QDir::cleanPath(AppDirs::programDir().absolutePath());
	for (const QString & ro : policy.roPaths)
	{
		const QString cleanRo = QDir::cleanPath(ro);
		if (id.packaged && (cleanRo.compare(programDirPath, Qt::CaseInsensitive) == 0
							|| cleanRo.startsWith(programDirPath + QLatin1Char('/'), Qt::CaseInsensitive)))
			continue;
		if (isSharedRuntimeBinaryDir(ro))
			ensureAppPackagesReadAccess(ro);
		else
			ensureAccess(id.sid, ro, /*writable=*/false);
	}
	ensureAccess(id.sid, engineExe, /*writable=*/false);

	// Narrow RW grants (DELETE + FILE_GENERIC_*, never FILE_ALL_ACCESS, never wholesale appData)
	for (const QString & rw : policy.rwPaths)
		ensureAccess(id.sid, rw, /*writable=*/true);
	ensureAccess(id.sid, policy.runnerTmp,  /*writable=*/true);
	ensureAccess(id.sid, policy.runnerHome, /*writable=*/true);

	ScopedAppContainerStartupInfo scopedSi(id.sid);
	if (!scopedSi.isValid())
	{
		Log::log() << "WinContainerManager: failed to initialize STARTUPINFOEXW attribute list" << std::endl;
		return false;
	}

	engineProcess->setCreateProcessArgumentsModifier([&scopedSi](QProcess::CreateProcessArguments * cpa)
	{
		cpa->inheritHandles = false;
		cpa->flags |= EXTENDED_STARTUPINFO_PRESENT | CREATE_NO_WINDOW;
		cpa->startupInfo = scopedSi.startupInfo();
	});

	engineProcess->start(engineExe, args);
	engineProcess->setCreateProcessArgumentsModifier({});

	const qint64 pid = engineProcess->processId();
	if (pid <= 0 && engineProcess->state() == QProcess::NotRunning)
	{
		Log::log() << "WinContainerManager: failed to start '" << fq(engineExe)
				   << "': " << fq(engineProcess->errorString()) << std::endl;
		return false;
	}

	// Assign to KILL_ON_JOB_CLOSE Job Object (best-effort; do NOT use CREATE_SUSPENDED with QProcess)
	if (HANDLE job = cachedJobObject(); job && pid > 0)
	{
		HANDLE hProc = ::OpenProcess(PROCESS_SET_QUOTA | PROCESS_TERMINATE, FALSE, static_cast<DWORD>(pid));
		if (hProc)
		{
			::AssignProcessToJobObject(job, hProc);
			::CloseHandle(hProc);
		}
	}

	Log::log() << "JASPEngine Windows AppContainer containment set! (packaged="
			   << (id.packaged ? "true" : "false") << ", sid="
			   << fq(QString::fromStdWString(id.sidString)) << ")" << std::endl;
	return true;
}

#endif // _WIN32
