#define ENUM_DECLARATION_CPP
#include "log.h"
#include <cstdio>
#include <iostream>
#include <chrono>
#ifdef WIN32
#include <io.h>
#endif
#include <iomanip>
#include <fstream>
#include "utils.h"
#include <stdexcept>
#include <mutex>
#include <fstream>

std::ofstream Log::_logFile;// = bofstream();

std::ostream* Log::_nullStream = &std::cout;

std::string Log::logFileNameBase	= "";

logType		Log::_where				= logType::cout;
std::string	Log::_logFilePath		= "";
logError	Log::_logError			= logError::noProblem;
int			Log::_stdoutfd			= -1;
int			Log::_engineNo			= -1;


logType		Log::_default			=
#ifdef JASP_DEBUG
	logType::cout;
#else
	logType::null;
#endif

void Log::setDefaultDestination(logType newDestination)
{
	if(newDestination == logType::file) //It doesnt make any sense to have the default non-file logType be file...
		newDestination = logType::cout;

	if(_default == newDestination)
		return;

	bool setNewDefaultToWhere = _where == _default;

	_default = newDestination;

	if(setNewDefaultToWhere)
		redirectStdOut();
}

void Log::setWhere(logType where)
{
	log() << std::flush;

	if(where == _where)
		return;

	_where = where;

	redirectStdOut();
}

void Log::setLoggingToFile(bool logToFile)
{
	setWhere(logToFile ? logType::file : _default);
}

void Log::setLogFileName(const std::string & filePath)
{
	if(_logFilePath == filePath)
		return;

	_logFilePath = filePath;

	if(_where == logType::file)
		redirectStdOut();
}

void Log::init(std::ostream* nullStream)
{
	_where			= _default;
	_nullStream		= nullStream;
}

namespace
{
///Claims to have written everything while dropping it, so the stream stays good (unlike std::ostream(nullptr), which sets badbit).
class NullBuffer : public std::streambuf
{
protected:
	int_type		overflow(int_type ch)							override { return traits_type::not_eof(ch); }
	std::streamsize	xsputn(const char *, std::streamsize count)		override { return count; }
};
}

std::ostream & Log::nullStream()
{
	static NullBuffer	buffer;
	static std::ostream	stream(&buffer);
	return stream;
}

void Log::redirectStdOut()
{
	switch(_where)
	{
	default:
		break;

	case logType::file:
	{
		if(_logFilePath == "")
		{
			_logError = logError::filePathNotSet;
			_where    = _default;
			redirectStdOut();
			return;
		}

		//_currentFile = freopen(_logFilePath.c_str(), "a", stdout);
		//if(!_currentFile)

		_logFile.open(_logFilePath.c_str(), std::ios_base::app | std::ios_base::out);

		if(_logFile.fail())
		{
			_logError	= logError::fileNotOpen;
			_where		= _default;
			redirectStdOut();
			return;
		}
		break;
	};
	}

	_logError = logError::noProblem;
}

Json::Value	Log::createLogCfgMsg()
{
	Json::Value json	= Json::objectValue;

	json["where"]		= logTypeToString(_where);

	return json;
}

void Log::parseLogCfgMsg(const Json::Value & json)
{
	setWhere(logTypeFromString(json["where"].asString()));
}

const char * Log::getTimestamp()
{
	static char buf[13];
	static auto startTime = std::chrono::time_point_cast<std::chrono::milliseconds>(std::chrono::system_clock::now());

	std::chrono::milliseconds duration = std::chrono::time_point_cast<std::chrono::milliseconds>(std::chrono::system_clock::now()) - startTime;

	long	durationMilli	= (std::chrono::duration_cast<std::chrono::milliseconds>(duration)).count(),
			durationSec		= durationMilli / 1000,
			durationMin		= durationSec	/ 60,
			durationHour	= durationMin	/ 60;

	int	milli	= durationMilli % 1000,
		sec		= durationSec	% 60,
		min		= durationMin	% 60,
		hour	= durationHour	% 60;

	std::snprintf(buf, 13, "%02u:%02u:%02u.%03u", hour, min, sec, milli);

	return buf;
}

std::string Log::getLocalTime()
{
	std::time_t now = std::chrono::system_clock::to_time_t(std::chrono::system_clock::now());
	
	std::stringstream ss;
	ss << std::put_time(std::localtime(&now), "%Y-%m-%d %H:%M:%S");
	return ss.str();
}

std::ostream & Log::log(bool addTimestamp)
{
	switch(_where)
	{
	case logType::null:
	{
		return *_nullStream;
	}
	case logType::file:
	{
		if (addTimestamp) _logFile << Log::getTimestamp() << ": ";
		return _logFile;
	}
	case logType::cout:
	default:
	{
		if (addTimestamp) std::cout << ( _engineNo < 0 ? std::string("Desktop:\t") : "Engine#" + std::to_string(_engineNo) + ":\t");
		return std::cout;
	}
	}
}

std::ostream & operator<<(std::ostream & os, const std::wstring & wStr)
{
	// std::wstring_convert<std::codecvt_utf8_utf16<wchar_t>> is deprecated (C++17) without a
	// replacement in the standard library, so the conversion is done manually. This reproduces
	// the previous behaviour exactly: Unicode scalar values are emitted as UTF-8 (UTF-16
	// surrogate pairs are combined, which matters on Windows where wchar_t is 16 bits), an
	// invalid sequence (a high surrogate not followed by a low one, a stray low surrogate, or a
	// value above U+10FFFF) throws std::range_error, and a *trailing* high surrogate ends the
	// conversion with a partial result - byte for byte what wstring_convert::to_bytes did
	// (verified against libstdc++ over the full code point range).
	std::string utf8;
	utf8.reserve(wStr.size());

	const auto encodeCodePoint = [&utf8](char32_t c)
	{
		if		(c <= 0x7F)		utf8.push_back(char(c));
		else if	(c <= 0x7FF)	{ utf8.push_back(char(0xC0 | (c >> 6)));	utf8.push_back(char(0x80 | (c         & 0x3F))); }
		else if	(c <= 0xFFFF)	{ utf8.push_back(char(0xE0 | (c >> 12)));	utf8.push_back(char(0x80 | ((c >> 6)  & 0x3F))); utf8.push_back(char(0x80 | (c        & 0x3F))); }
		else					{ utf8.push_back(char(0xF0 | (c >> 18)));	utf8.push_back(char(0x80 | ((c >> 12) & 0x3F))); utf8.push_back(char(0x80 | ((c >> 6) & 0x3F))); utf8.push_back(char(0x80 | (c & 0x3F))); }
	};

	for (size_t i = 0; i < wStr.size(); i++)
	{
		const char32_t c = char32_t(wStr[i]);

		if (c >= 0xD800 && c <= 0xDBFF) // high surrogate
		{
			if (i + 1 >= wStr.size())
				break; // trailing high surrogate: to_bytes ended in a partial conversion and returned the prefix converted so far

			if (wStr[i + 1] < 0xDC00 || wStr[i + 1] > 0xDFFF)
				throw std::range_error("operator<<(std::ostream&, const std::wstring&): high surrogate not followed by low surrogate");

			const char32_t low = char32_t(wStr[++i]);
			encodeCodePoint(0x10000 + ((c - 0xD800) << 10) + (low - 0xDC00));
		}
		else if (c >= 0xDC00 && c <= 0xDFFF) // stray low surrogate
			throw std::range_error("operator<<(std::ostream&, const std::wstring&): lone low surrogate cannot be converted to UTF-8");
		else if (c > 0x10FFFF)
			throw std::range_error("operator<<(std::ostream&, const std::wstring&): code point above U+10FFFF cannot be converted to UTF-8");
		else
			encodeCodePoint(c);
	}

	return os << utf8;
};
