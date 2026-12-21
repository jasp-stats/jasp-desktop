//
// Copyright (C) 2013-2024 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 2 of the License, or
// (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with this program.  If not, see <http://www.gnu.org/licenses/>.
//

#include "excel.h"
#include "qutils.h"
#include "tempfiles.h"
#include "log.h"
#include <stringutils.h>
#include <columnutils.h>
#include <QFileInfo>
#include <QDir>
#include <QFile>
#include <QUuid>
#include <QDebug>

#include <algorithm>
#include <array>
#include <cerrno>
#include <chrono>
#include <cstring>
#include <filesystem>
#include <mutex>
#include <stdexcept>
#include <thread>
#include <vector>

#ifdef _WIN32
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#endif

namespace
{
constexpr std::array<unsigned char, 8> kOle2Magic = {0xD0, 0xCF, 0x11, 0xE0, 0xA1, 0xB1, 0x1A, 0xE1};
constexpr size_t kZipEocdMinSize = 22;
constexpr size_t kZipEocdMaxTail = 65557; // 22-byte EOCD + max 65535-byte ZIP comment

std::mutex &retryConfigMutex()
{
	static std::mutex m;
	return m;
}

std::vector<int> &configuredRetryDelaysMs()
{
	static std::vector<int> delays = {100, 250, 500, 1000, 2000};
	return delays;
}

std::vector<int> currentRetryDelaysMs()
{
	std::lock_guard<std::mutex> lock(retryConfigMutex());
	return configuredRetryDelaysMs();
}

const char *freexlErrorName(int code)
{
	switch (code)
	{
	case FREEXL_OK:								return "FREEXL_OK";
	case FREEXL_FILE_NOT_FOUND:					return "FREEXL_FILE_NOT_FOUND";
	case FREEXL_NULL_HANDLE:					return "FREEXL_NULL_HANDLE";
	case FREEXL_INVALID_HANDLE:					return "FREEXL_INVALID_HANDLE";
	case FREEXL_INSUFFICIENT_MEMORY:			return "FREEXL_INSUFFICIENT_MEMORY";
	case FREEXL_NULL_ARGUMENT:					return "FREEXL_NULL_ARGUMENT";
	case FREEXL_INVALID_INFO_ARG:				return "FREEXL_INVALID_INFO_ARG";
	case FREEXL_INVALID_CFBF_HEADER:			return "FREEXL_INVALID_CFBF_HEADER";
	case FREEXL_CFBF_READ_ERROR:				return "FREEXL_CFBF_READ_ERROR";
	case FREEXL_CFBF_SEEK_ERROR:				return "FREEXL_CFBF_SEEK_ERROR";
	case FREEXL_CFBF_INVALID_SIGNATURE:			return "FREEXL_CFBF_INVALID_SIGNATURE";
	case FREEXL_CFBF_INVALID_SECTOR_SIZE:		return "FREEXL_CFBF_INVALID_SECTOR_SIZE";
	case FREEXL_CFBF_EMPTY_FAT_CHAIN:			return "FREEXL_CFBF_EMPTY_FAT_CHAIN";
	case FREEXL_CFBF_ILLEGAL_FAT_ENTRY:			return "FREEXL_CFBF_ILLEGAL_FAT_ENTRY";
	case FREEXL_BIFF_INVALID_BOF:				return "FREEXL_BIFF_INVALID_BOF";
	case FREEXL_BIFF_INVALID_SST:				return "FREEXL_BIFF_INVALID_SST";
	case FREEXL_BIFF_ILLEGAL_SST_INDEX:			return "FREEXL_BIFF_ILLEGAL_SST_INDEX";
	case FREEXL_BIFF_WORKBOOK_NOT_FOUND:		return "FREEXL_BIFF_WORKBOOK_NOT_FOUND";
	case FREEXL_BIFF_ILLEGAL_SHEET_INDEX:		return "FREEXL_BIFF_ILLEGAL_SHEET_INDEX";
	case FREEXL_BIFF_UNSELECTED_SHEET:			return "FREEXL_BIFF_UNSELECTED_SHEET";
	case FREEXL_INVALID_CHARACTER:				return "FREEXL_INVALID_CHARACTER";
	case FREEXL_UNSUPPORTED_CHARSET:			return "FREEXL_UNSUPPORTED_CHARSET";
	case FREEXL_ILLEGAL_CELL_ROW_COL:			return "FREEXL_ILLEGAL_CELL_ROW_COL";
	case FREEXL_ILLEGAL_RK_VALUE:				return "FREEXL_ILLEGAL_RK_VALUE";
	case FREEXL_INVALID_MINI_STREAM:			return "FREEXL_INVALID_MINI_STREAM";
	case FREEXL_CFBF_ILLEGAL_MINI_FAT_ENTRY:	return "FREEXL_CFBF_ILLEGAL_MINI_FAT_ENTRY";
	case FREEXL_CRAFTED_FILE:					return "FREEXL_CRAFTED_FILE";
	case FREEXL_INVALID_XLSX:					return "FREEXL_INVALID_XLSX";
	case FREEXL_XLSX_ILLEGAL_SHEET_INDEX:		return "FREEXL_XLSX_ILLEGAL_SHEET_INDEX";
	case FREEXL_XSLX_UNSELECTED_SHEET:			return "FREEXL_XSLX_UNSELECTED_SHEET";
	case FREEXL_XLSX_INVALID_SST:				return "FREEXL_XLSX_INVALID_SST";
	case FREEXL_XLSX_ILLEGAL_SST_INDEX:			return "FREEXL_XLSX_ILLEGAL_SST_INDEX";
	default:									return "FREEXL_UNKNOWN_ERROR";
	}
}

bool containsZipEocd(const std::vector<unsigned char> &tail)
{
	if (tail.size() < kZipEocdMinSize)
		return false;

	for (size_t i = tail.size() - kZipEocdMinSize + 1; i-- > 0;)
	{
		if (tail[i] == 0x50 && tail[i + 1] == 0x4B && tail[i + 2] == 0x05 && tail[i + 3] == 0x06)
			return true;
	}
	return false;
}

std::filesystem::path fsPathFromUtf8(const std::string &utf8)
{
#ifdef _WIN32
	return std::filesystem::path(tq(utf8).toStdWString());
#else
	return std::filesystem::path(utf8);
#endif
}

#ifdef _WIN32
bool isRetryableWin32Error(DWORD err)
{
	return err == ERROR_SHARING_VIOLATION
		|| err == ERROR_LOCK_VIOLATION
		|| err == ERROR_ACCESS_DENIED
		|| err == ERROR_FILE_NOT_FOUND
		|| err == ERROR_PATH_NOT_FOUND;
}

struct ScopedWinHandle
{
	HANDLE h = INVALID_HANDLE_VALUE;
	void reset() noexcept
	{
		if (h != INVALID_HANDLE_VALUE)
		{
			CloseHandle(h);
			h = INVALID_HANDLE_VALUE;
		}
	}
	~ScopedWinHandle() { reset(); }
};

bool isAsciiOnly(const std::string &s)
{
	return std::all_of(s.begin(), s.end(), [](unsigned char c) { return c < 0x80; });
}

bool tryConvertToAcp(const std::wstring &wPath, std::string &acpOut)
{
	const UINT acp = GetACP();
	if (acp == CP_UTF8)
		return false;

	BOOL usedDefault = FALSE;
	const DWORD flags = (acp == 54936 /* GB18030 */) ? 0 : WC_NO_BEST_FIT_CHARS;
	BOOL *usedDefaultPtr = (flags == 0) ? nullptr : &usedDefault;
	const int needed = WideCharToMultiByte(acp, flags, wPath.c_str(), -1, nullptr, 0, nullptr, usedDefaultPtr);
	if (needed <= 1 || usedDefault)
		return false;

	std::string out(static_cast<size_t>(needed), '\0');
	const int written = WideCharToMultiByte(acp, flags, wPath.c_str(), -1, out.data(), needed, nullptr, usedDefaultPtr);
	if (written <= 1 || usedDefault)
		return false;

	out.resize(static_cast<size_t>(written - 1));
	acpOut = std::move(out);
	return true;
}

std::string freexlOpenablePath(const std::string &utf8Path, bool *guaranteedOpenable = nullptr)
{
	if (isAsciiOnly(utf8Path))
	{
		if (guaranteedOpenable)
			*guaranteedOpenable = true;
		return utf8Path;
	}

	const std::wstring wPath = tq(utf8Path).toStdWString();
	DWORD needed = GetShortPathNameW(wPath.c_str(), nullptr, 0);
	if (needed > 0)
	{
		std::wstring shortW(needed, L'\0');
		DWORD written = GetShortPathNameW(wPath.c_str(), shortW.data(), needed);
		if (written > 0 && written < needed)
		{
			shortW.resize(written);
			const std::string shortUtf8 = fq(QString::fromStdWString(shortW));
			if (isAsciiOnly(shortUtf8))
			{
				if (guaranteedOpenable)
					*guaranteedOpenable = true;
				return shortUtf8;
			}
		}
	}

	// JASP.exe embeds <activeCodePage>UTF-8</activeCodePage> in Desktop/JASP.exe.manifest, so on
	// Windows 10 1903+/11 FreeXL's fopen() accepts UTF-8 directly even when 8.3 short names are disabled.
	if (GetACP() == CP_UTF8)
	{
		if (guaranteedOpenable)
			*guaranteedOpenable = true;
		return utf8Path;
	}

	// Binaries without the UTF-8 manifest (e.g. test executables or older Windows) interpret
	// fopen() paths in CP_ACP; convert if lossless.
	std::string acpPath;
	if (tryConvertToAcp(wPath, acpPath))
	{
		if (guaranteedOpenable)
			*guaranteedOpenable = true;
		return acpPath;
	}

	if (guaranteedOpenable)
		*guaranteedOpenable = false;
	return utf8Path;
}
#endif

std::string makePrivateSnapshotDir()
{
	auto makeQtTempDir = []() -> std::string
	{
		const QString dirPath = QDir::tempPath() + "/jasp_excel_" + QUuid::createUuid().toString(QUuid::Id128);
		QDir().mkpath(dirPath);
		return fq(dirPath) + "/";
	};

	if (!TempFiles::sessionDirName().empty())
	{
		const std::string sessionTmp = TempFiles::createTmpFolder();
#ifdef _WIN32
		bool sessionOpenable = false;
		freexlOpenablePath(sessionTmp, &sessionOpenable);
		if (!sessionOpenable)
		{
			const std::string qtTmp = makeQtTempDir();
			bool qtOpenable = false;
			freexlOpenablePath(qtTmp, &qtOpenable);
			if (qtOpenable)
			{
				std::error_code ec;
				std::filesystem::remove_all(fsPathFromUtf8(sessionTmp), ec);
				return qtTmp;
			}
			std::error_code ec;
			std::filesystem::remove_all(fsPathFromUtf8(qtTmp), ec);
		}
#endif
		return sessionTmp;
	}

	return makeQtTempDir();
}
} // namespace

Excel::Excel(const std::string &locator)
	: _path(locator)
{
}

Excel::~Excel()
{
	close();
}

void Excel::setRetryDelaysMsForTesting(const std::vector<int> &delaysMs)
{
	std::lock_guard<std::mutex> lock(retryConfigMutex());
	configuredRetryDelaysMs() = delaysMs;
}

void Excel::resetRetryDelaysMsForTesting()
{
	std::lock_guard<std::mutex> lock(retryConfigMutex());
	configuredRetryDelaysMs() = {100, 250, 500, 1000, 2000};
}

void Excel::removeSnapshot() noexcept
{
	std::error_code ec;
	if (!_snapshotPath.empty())
	{
		std::filesystem::remove(fsPathFromUtf8(_snapshotPath), ec);
		_snapshotPath.clear();
	}
	if (!_snapshotDir.empty())
	{
		std::filesystem::remove_all(fsPathFromUtf8(_snapshotDir), ec);
		_snapshotDir.clear();
	}
}

bool Excel::trySnapshotFile(bool isXlsx, std::string &errorOut, bool &retryableOut)
{
	removeSnapshot();
	retryableOut = false;
	errorOut.clear();

	const std::string dir = makePrivateSnapshotDir();
	const std::string dstPath = dir + (isXlsx ? "snapshot.xlsx" : "snapshot.xls");

	std::array<unsigned char, 8> header{};
	size_t headerLen = 0;
	std::vector<unsigned char> tail;
	uint64_t totalBytes = 0;

	auto updateTail = [&](const unsigned char *buf, size_t n)
	{
		if (headerLen < header.size())
		{
			const size_t take = std::min(header.size() - headerLen, n);
			std::memcpy(header.data() + headerLen, buf, take);
			headerLen += take;
		}
		if (n >= kZipEocdMaxTail)
		{
			tail.assign(buf + (n - kZipEocdMaxTail), buf + n);
		}
		else
		{
			if (tail.size() + n > kZipEocdMaxTail)
			{
				const size_t drop = (tail.size() + n) - kZipEocdMaxTail;
				tail.erase(tail.begin(), tail.begin() + static_cast<std::ptrdiff_t>(drop));
			}
			tail.insert(tail.end(), buf, buf + n);
		}
	};

	std::vector<unsigned char> ioBuf(64 * 1024);

#ifdef _WIN32
	const std::wstring wSrc = tq(_path).toStdWString();
	ScopedWinHandle src;
	src.h = CreateFileW(
		wSrc.c_str(),
		GENERIC_READ,
		FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
		nullptr,
		OPEN_EXISTING,
		FILE_ATTRIBUTE_NORMAL | FILE_FLAG_SEQUENTIAL_SCAN,
		nullptr);

	if (src.h == INVALID_HANDLE_VALUE)
	{
		const DWORD err = GetLastError();
		retryableOut = isRetryableWin32Error(err);
		errorOut = fq(tr("Could not open Excel file for reading (Windows error %1)").arg(err));
		std::error_code ec;
		std::filesystem::remove_all(fsPathFromUtf8(dir), ec);
		return false;
	}

	LARGE_INTEGER liSize{};
	if (!GetFileSizeEx(src.h, &liSize) || liSize.QuadPart <= 0)
	{
		src.reset();
		retryableOut = true;
		errorOut = fq(tr("File is empty or still being written"));
		std::error_code ec;
		std::filesystem::remove_all(fsPathFromUtf8(dir), ec);
		return false;
	}

	const std::wstring wDst = tq(dstPath).toStdWString();
	ScopedWinHandle dst;
	dst.h = CreateFileW(
		wDst.c_str(),
		GENERIC_WRITE,
		0,
		nullptr,
		CREATE_ALWAYS,
		FILE_ATTRIBUTE_TEMPORARY,
		nullptr);

	if (dst.h == INVALID_HANDLE_VALUE)
	{
		const DWORD err = GetLastError();
		src.reset();
		retryableOut = false;
		errorOut = fq(tr("Could not create temporary snapshot for Excel file (Windows error %1)").arg(err));
		std::error_code ec;
		std::filesystem::remove_all(fsPathFromUtf8(dir), ec);
		return false;
	}

	while (true)
	{
		DWORD bytesRead = 0;
		if (!ReadFile(src.h, ioBuf.data(), static_cast<DWORD>(ioBuf.size()), &bytesRead, nullptr))
		{
			const DWORD err = GetLastError();
			retryableOut = isRetryableWin32Error(err);
			errorOut = fq(tr("Could not read Excel file (Windows error %1)").arg(err));
			dst.reset();
			src.reset();
			std::error_code ec;
			std::filesystem::remove_all(fsPathFromUtf8(dir), ec);
			return false;
		}
		if (bytesRead == 0)
			break;

		DWORD totalWritten = 0;
		while (totalWritten < bytesRead)
		{
			DWORD written = 0;
			if (!WriteFile(dst.h, ioBuf.data() + totalWritten, bytesRead - totalWritten, &written, nullptr) || written == 0)
			{
				const DWORD err = GetLastError();
				retryableOut = false;
				errorOut = fq(tr("Could not write temporary snapshot for Excel file (Windows error %1)").arg(err));
				dst.reset();
				src.reset();
				std::error_code ec;
				std::filesystem::remove_all(fsPathFromUtf8(dir), ec);
				return false;
			}
			totalWritten += written;
		}

		updateTail(ioBuf.data(), bytesRead);
		totalBytes += bytesRead;
	}
	// Close both handles before any validation failure path attempts to delete the snapshot on Windows.
	dst.reset();
	src.reset();
#else
	QFile src(tq(_path));
	if (!src.open(QIODevice::ReadOnly))
	{
		const int errNo = errno;
		retryableOut = (errNo == ENOENT || errNo == EACCES || errNo == EAGAIN || errNo == EBUSY || !QFileInfo::exists(tq(_path)));
		errorOut = fq(tr("Could not access Excel file: %1").arg(src.errorString()));
		std::error_code ec;
		std::filesystem::remove_all(fsPathFromUtf8(dir), ec);
		return false;
	}

	QFile dst(tq(dstPath));
	if (!dst.open(QIODevice::WriteOnly | QIODevice::Truncate))
	{
		retryableOut = false;
		errorOut = fq(tr("Could not create temporary snapshot for Excel file: %1").arg(dst.errorString()));
		std::error_code ec;
		std::filesystem::remove_all(fsPathFromUtf8(dir), ec);
		return false;
	}

	while (!src.atEnd())
	{
		const qint64 n = src.read(reinterpret_cast<char *>(ioBuf.data()), static_cast<qint64>(ioBuf.size()));
		if (n < 0)
		{
			retryableOut = true;
			errorOut = fq(tr("Could not read Excel file: %1").arg(src.errorString()));
			dst.close();
			std::error_code ec;
			std::filesystem::remove_all(fsPathFromUtf8(dir), ec);
			return false;
		}
		if (n == 0)
			break;

		if (dst.write(reinterpret_cast<const char *>(ioBuf.data()), n) != n)
		{
			retryableOut = false;
			errorOut = fq(tr("Could not write temporary snapshot for Excel file: %1").arg(dst.errorString()));
			dst.close();
			std::error_code ec;
			std::filesystem::remove_all(fsPathFromUtf8(dir), ec);
			return false;
		}

		updateTail(ioBuf.data(), static_cast<size_t>(n));
		totalBytes += static_cast<uint64_t>(n);
	}
	dst.close();
	src.close();
#endif

	_snapshotDir = dir;
	_snapshotPath = dstPath;
	_fileSize = static_cast<long>(totalBytes);

	if (totalBytes == 0)
	{
		removeSnapshot();
		retryableOut = true;
		errorOut = fq(tr("File is empty"));
		return false;
	}

	if (isXlsx)
	{
		if (headerLen >= kOle2Magic.size() && std::equal(kOle2Magic.begin(), kOle2Magic.end(), header.begin()))
		{
			removeSnapshot();
			retryableOut = false;
			errorOut = fq(tr("This Excel file appears to be encrypted or password-protected (e.g. Microsoft Purview sensitivity label or workbook encryption) and cannot be read directly by JASP. Remove protection or export as CSV."));
			return false;
		}

		if (headerLen < 2 || header[0] != 'P' || header[1] != 'K' || !containsZipEocd(tail))
		{
			removeSnapshot();
			retryableOut = true;
			errorOut = fq(tr("Excel file appears incomplete or not a valid .xlsx archive (the file may still be saving)"));
			return false;
		}
	}
	else if (headerLen < 8)
	{
		removeSnapshot();
		retryableOut = true;
		errorOut = fq(tr("Excel file appears incomplete (the file may still be saving)"));
		return false;
	}

	return true;
}

void Excel::open()
{
	const QString extension = QFileInfo(tq(_path)).suffix().toLower();
	if (extension != "xls" && extension != "xlsx")
		throw std::runtime_error(fq(tr("Unsupported file format: %1").arg(extension)));

	const bool isXlsx = (extension == "xlsx");
	const std::vector<int> delays = currentRetryDelaysMs();

	std::string lastError;
	for (size_t attempt = 0; attempt <= delays.size(); ++attempt)
	{
		bool retryable = false;
		if (trySnapshotFile(isXlsx, lastError, retryable))
		{
			if (attempt > 0)
				Log::log() << "Excel::open: succeeded after " << attempt << " retries for '" << _path << "'" << std::endl;
			return;
		}

		if (!retryable || attempt == delays.size())
			break;

		Log::log() << "Excel::open: transient failure on attempt " << (attempt + 1) << " for '" << _path
		           << "' (" << lastError << "); retrying in " << delays[attempt] << " ms" << std::endl;
		std::this_thread::sleep_for(std::chrono::milliseconds(delays[attempt]));
	}

	throw std::runtime_error(lastError.empty() ? fq(tr("Could not access Excel file")) : lastError);
}

void Excel::openWorkbook()
{
	const QString extension = QFileInfo(tq(_path)).suffix().toLower();
	if (extension != "xls" && extension != "xlsx")
		throw std::runtime_error(fq(tr("Unsupported file format: %1").arg(extension)));

	if (_snapshotPath.empty())
		open();

	const std::vector<int> delays = currentRetryDelaysMs();
	int ret = FREEXL_FILE_NOT_FOUND;

	for (size_t attempt = 0; attempt <= delays.size(); ++attempt)
	{
		if (_handle)
		{
			freexl_close(_handle);
			_handle = nullptr;
		}

#ifdef _WIN32
		bool openPathOpenable = false;
		const std::string openPath = freexlOpenablePath(_snapshotPath, &openPathOpenable);
#else
		const std::string openPath = _snapshotPath;
#endif

		if (extension == "xls")
			ret = freexl_open(openPath.c_str(), &_handle);
		else
			ret = freexl_open_xlsx(openPath.c_str(), &_handle);

		if (ret == FREEXL_OK)
			return;

		if (_handle)
		{
			freexl_close(_handle);
			_handle = nullptr;
		}

#ifdef _WIN32
		// If the snapshot lives under a non-ASCII temp path that neither 8.3 short names nor the
		// process code page can hand to FreeXL's fopen(), fall back to opening the source path
		// directly when the source path itself is FreeXL-openable.
		if (ret == FREEXL_FILE_NOT_FOUND && !openPathOpenable)
		{
			bool fallbackOpenable = false;
			const std::string fallbackPath = freexlOpenablePath(_path, &fallbackOpenable);
			if (fallbackOpenable && fallbackPath != openPath)
			{
				Log::log() << "Excel::openWorkbook: snapshot path not openable by FreeXL; falling back to source path '"
				           << _path << "'" << std::endl;
				if (extension == "xls")
					ret = freexl_open(fallbackPath.c_str(), &_handle);
				else
					ret = freexl_open_xlsx(fallbackPath.c_str(), &_handle);

				if (ret == FREEXL_OK)
					return;

				if (_handle)
				{
					freexl_close(_handle);
					_handle = nullptr;
				}
			}
		}
#endif

		if (ret != FREEXL_FILE_NOT_FOUND || attempt == delays.size())
			break;

		Log::log() << "Excel::openWorkbook: FreeXL returned " << freexlErrorName(ret) << " (" << ret
		           << ") on attempt " << (attempt + 1) << "; refreshing snapshot in " << delays[attempt] << " ms" << std::endl;
		std::this_thread::sleep_for(std::chrono::milliseconds(delays[attempt]));
		open();
	}

	throw std::runtime_error(fq(
		tr("Unexpected error while loading Excel file: %1 (error code: %2)")
			.arg(QString::fromLatin1(freexlErrorName(ret)))
			.arg(ret)));
}

void Excel::selectActiveWorksheet()
{
	int ret = freexl_select_active_worksheet(_handle, 0);  // import the first worksheet(index=0) by default.
	if (ret != FREEXL_OK)
		throw std::runtime_error(fq(
			tr("Could not select active worksheet: %1 (error code: %2)")
				.arg(QString::fromLatin1(freexlErrorName(ret)))
				.arg(ret)));
}

void Excel::getWorksheetDimensions(uint32_t &rows, uint16_t &cols)
{
	int ret = freexl_worksheet_dimensions(_handle, &rows, &cols);

	if (ret != FREEXL_OK)
		throw std::runtime_error(fq(
			tr("Could not read worksheet dimensions: %1 (error code: %2)")
				.arg(QString::fromLatin1(freexlErrorName(ret)))
				.arg(ret)));

	_numCols = cols; //get cols count while read sheet
}

void Excel::getCellValue(uint32_t &row, uint16_t &col, std::string &cellValue)
{
	FreeXL_CellValue cell{};
	int ret = freexl_get_cell_value(_handle, row, col, &cell);

	if (ret != FREEXL_OK)
	{
		cellValue = "ERROR " + std::to_string(ret);
		return;
	}

	switch (cell.type)
	{
	//DATE ('YYYY-MM-DD'), DATETIME ('YYYY-MM-DD HH:MM:SS') and TIME ('HH:MM:SS') arrive as text:
	//the freexl package detects datetime number formats and hands us the ISO spelling. Stored as
	//strings; the base ImportColumn::getColumnType detects the column as date/datetime from them
	//(there is no time columnType, so a column of time-only cells stays a text column).
	case FREEXL_CELL_TEXT:
	case FREEXL_CELL_SST_TEXT:
	case FREEXL_CELL_DATE:
	case FREEXL_CELL_DATETIME:
	case FREEXL_CELL_TIME:
		cellValue = cell.value.text_value ? cell.value.text_value : "";
		cellValue = stringUtils::trimAndRemoveEscapes(cellValue);
		break;
	case FREEXL_CELL_INT:
		cellValue = std::to_string(cell.value.int_value);
		break;
	case FREEXL_CELL_DOUBLE:
		cellValue = ColumnUtils::doubleToStringMaxPrec(cell.value.double_value, false);
		break;
	case FREEXL_CELL_NULL:
	default:
		cellValue = "";
		break;
	}
}

uint16_t Excel::countCols()
{
	return _numCols;
}

void Excel::close()
{
	if (_handle)
	{
		freexl_close(_handle);
		_handle = nullptr;
	}
	removeSnapshot();
}
