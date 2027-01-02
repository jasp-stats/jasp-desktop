//
// Copyright (C) 2013-2018 University of Amsterdam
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

#include "archivereader.h"

#include <boost/algorithm/string/predicate.hpp>

#include <sstream>
#include <filesystem>
#include "tempfiles.h"
#include <fstream>
#include <fcntl.h>
#include <archive_entry.h>
#include "log.h"
#include "utils.h"

using namespace std;


ArchiveReader::ArchiveReader(const string &archivePath, const string &entryPath)
{
	_entryPath		= entryPath;
	_archivePath	= archivePath;

	openEntry(archivePath, entryPath);
}

ArchiveReader::~ArchiveReader()
{
	close();
}

void ArchiveReader::openEntry(const string &archivePath, const string &entryPath)
{
	std::filesystem::path pathArchive = archivePath;

    Log::log() << "ArchiveReader::openEntry('" << archivePath << "', '" << entryPath << "');" << std::endl;
	
	_archiveExists = std::filesystem::exists(pathArchive);

	if (_archiveExists)
	{
		_archive = archive_read_new();
		archive_read_support_filter_all(_archive);
		archive_read_support_format_all(_archive);

#ifdef _WIN32
		int r = archive_read_open_filename_w(_archive, Utils::stringToWString(pathArchive.string()).c_str(), 10240);
#else
		int r = archive_read_open_filename(_archive, pathArchive.c_str(), 10240);
#endif

		if (r == ARCHIVE_OK)
		{
					_isOpen = true;
			bool	success = false;

            archive_entry * entry;
			while (archive_read_next_header(_archive, &entry) == ARCHIVE_OK)
			{
                if (string(archive_entry_pathname(entry)) == entryPath)
				{
					
					_size	= archive_entry_size(entry);
					_exists = true;
					success = true;
					break;
				}
			}

			if (!success)
				throw runtime_error("No entry (" + entryPath + ") found in archive file.");
		}
		else
			throw runtime_error("Archive entry access failed.");
	}

}

void ArchiveReader::writeEntryToTempFiles(std::function<void(float)> progressCallback)
{
    if(!_isOpen)
        throw runtime_error("No archive loaded for writeEntryToTempFiles!");

    if(!_exists)
        throw runtime_error("No entry '"+_entryPath+"' loaded for writeEntryToTempFiles!");

    if (bytesAvailable() <= 0)
	{
		Log::log() << "Entry '" << _entryPath << "' has zero bytes data, skipping it..." << std::endl;
		return;
	}

    //The division base for progress fractions: check before dividing (the old code
    //divided first, so a zero/negative declared size became inf). The streaming copy
    //below writes no more than the entry actually contains - no big allocation, so a
    //multi-GB legitimate entry and a hostile declared-huge header are both safe here.
    const float totalBytes = 1.0f / float(bytesAvailable());


    std::ofstream file(TempFiles::createSpecific("", _entryPath).c_str(),  std::ios::out | std::ios::binary);
	if (!file.is_open())
		throw runtime_error("Could not open temporary archive entry '" + _entryPath + "' for writing.");

    static char streamBuff[8192 * 32];
    file.rdbuf()->pubsetbuf(streamBuff, sizeof(streamBuff)); //Set the buffer manually to make it much faster our issue https://github.com/jasp-stats/INTERNAL-jasp/issues/436 and solution from:  https://stackoverflow.com/a/15177770

    static char copyBuff[8192 * 4];
    int64_t		bytes		= 0;
    int         errorCode	= 0;
    float       tallyBytes  = 0;
    do
    {
        bytes = readData(copyBuff, sizeof(copyBuff), errorCode);

        tallyBytes += bytes;

        if(progressCallback)
            progressCallback(tallyBytes * totalBytes);

        if(bytes > 0 && errorCode == 0)		file.write(copyBuff, bytes);
        else                                break;

		if (!file.good())
			throw runtime_error("Could not write temporary archive entry '" + _entryPath + "'.");
    }
    while (true);

	if (errorCode != 0)
		throw runtime_error("Could not read archive entry '" + _entryPath + "'.");

    file.flush();
	if (!file.good())
		throw runtime_error("Could not flush temporary archive entry '" + _entryPath + "'.");

    file.close();
}

string ArchiveReader::fileName() const
{
	size_t last = _entryPath.find_last_of("/");

	if (last == std::string::npos)
		return _entryPath;

	if (last == _entryPath.length() - 1)
		return string();

	return _entryPath.substr(last + 1);
}

string ArchiveReader::extension() const
{
	string filename = fileName();
	size_t last = filename.find_first_of(".");

	if (last == std::string::npos || last == filename.length() - 1)
		return string();

	return filename.substr(last + 1);
}


int64_t ArchiveReader::readData(char *data, int64_t maxSize, int &errorCode)
{
	if (!_exists)
		return 0;

    int64_t    bytesAvailable	= _size - _currentRead,
                toRead			= std::min(maxSize, bytesAvailable);

	if (toRead <= 0)
		return 0;

    int64_t count = archive_read_data(_archive, data, toRead);

	if (count > 0)
	{
		_currentRead += count;
		errorCode = 0;
	}
	else
		errorCode = count;

	if (_currentRead >= _size)
		close();

	return count;
}

std::string ArchiveReader::readAllData(int blockSize, int &errorCode)
{
    errorCode = 0;

    //Archive headers are untrusted: an entry can declare an absurd size, and the old
    //`new char[declaredSize]` turned that into bad_alloc or OOM. Memory now scales with
    //the data actually read - libarchive itself stops at the entry's real end - so a
    //legitimate multi-GB resource (a big internal.sqlite, say) still works while a
    //hostile declaration costs nothing. Appending also means binary-safe content and
    //no reads of never-filled buffer tails.
    std::string out;
    if(const int64_t declared = bytesAvailable(); declared > 0)
        out.reserve(size_t(std::min<int64_t>(declared, 64 * 1024 * 1024)));

    std::vector<char> block(size_t(std::max(blockSize, 8192)));
    while (true)
    {
        const int64_t count = readData(block.data(), int(block.size()), errorCode);
        if (count <= 0 || errorCode != 0)
            break;
        out.append(block.data(), size_t(count));
    }

    return out;
}


void ArchiveReader::close()
{
	if (_isOpen)
	{
		int r = archive_read_free(_archive);
		if (r != ARCHIVE_OK)
			   throw runtime_error("Closing jasp archive failed");
	}

	_isOpen = false;
}

void ArchiveReader::reset()
{
	if (_isOpen)
		close();

	openEntry(_archivePath, _entryPath);
}


vector<string> ArchiveReader::getEntryPaths(const string &archivePath, const string &entryBaseDirectory)
{
	vector<string> files = vector<string>();

	std::filesystem::path pathArchive = (archivePath);

	bool archiveExists = std::filesystem::exists(pathArchive);

	if (archiveExists)
	{
		struct archive *a = archive_read_new();
		archive_read_support_filter_all(a);
		archive_read_support_format_all(a);

#ifdef _WIN32
		int r = archive_read_open_filename_w(a, Utils::stringToWString(pathArchive.string()).c_str(), 10240);
#else
		int r = archive_read_open_filename(a, pathArchive.c_str(), 10240);
#endif

		if (r == ARCHIVE_OK)
		{
			struct archive_entry *entry;
			string entryPath;

			while (archive_read_next_header(a, &entry) == ARCHIVE_OK)
			{
				entryPath = string(archive_entry_pathname(entry));
				if (entryBaseDirectory.empty() || boost::starts_with(entryPath, entryBaseDirectory))
					files.push_back(entryPath);
			}
		}

		archive_read_free(a);
	}
	return files;
}

ManifestInfo::ManifestInfo(const std::string & _jaspArchiveVersion, const std::string & _jaspVersion) :
	jaspArchiveVersion{_jaspArchiveVersion}, jaspVersion{_jaspVersion}
{
}

ManifestInfo ArchiveReader::readManifest(const std::string &path)
{
	static const std::string manifestName = "manifest.json";

	ManifestInfo info;
	ArchiveReader	manifestReader;
	manifestReader.openEntry(path, manifestName); //separate from constructor to avoid a failed close (because an exception in constructor messes up destructor)
	int64_t         size				= manifestReader.bytesAvailable();
	int             errorCode;

	if (size > 0)
	{
		std::string manifestStr = manifestReader.readAllData(sizeof(char), errorCode);

		if (errorCode != 0)
			throw std::runtime_error("Could not read manifest of JASP archive.");

		Json::Reader    parser;
		Json::Value     manifest;
		if(!parser.parse(manifestStr, manifest))
			throw std::runtime_error("The manifest of the JASP archive is damaged.");

		info.jaspArchiveVersion	= manifest.get("jaspArchiveVersion", "").asString();
		info.jaspVersion		= manifest.get("jaspVersion",		"").asString();
	}

	if (info.jaspArchiveVersion.empty())
		throw std::runtime_error("Archive missing version information.");

	return info;
}

bool ArchiveReader::parseJsonEntry(Json::Value &root, const std::string &path,  const std::string &entry, bool required)
{
	//Not particularly happy about the way we need to add a delete at every return here. Would be better to not use `new` and just instantiate a scoped var
	//But that would require removing some `std::runtime_error` from `openEntry` in the `ArchiveReader` constructor.
	// And this is not the time to rewrite too many things.
	ArchiveReader * dataEntry = NULL;
	try
	{
		dataEntry = new ArchiveReader(path, entry);
	}
	catch(...)
	{
		return false;
	}

	if (!dataEntry->archiveExists())
	{
		delete dataEntry;
		throw std::runtime_error("The selected JASP archive '" + path + "' could not be found.");
	}

	if (!dataEntry->exists())
	{
		delete dataEntry;

		if (required)
			throw std::runtime_error("Entry '" + entry + "' could not be found in JASP archive.");

		return false;
	}

	int64_t size = dataEntry->bytesAvailable();
	if (size > 0)
	{
		//Same untrusted-declared-size treatment as readAllData: grow with the data actually
		//read (libarchive stops at the entry's real end) and never parse past it - the old
		//code parsed uninitialized memory whenever an entry delivered fewer bytes than its
		//header declared, and pre-allocated whatever the header claimed.
		std::string data;
		data.reserve(size_t(std::min<int64_t>(size, 64 * 1024 * 1024)));

		int errorCode = 0;
		std::vector<char> block(8016);
		while (true)
		{
			const int64_t count = dataEntry->readData(block.data(), int(block.size()), errorCode);
			if (count <= 0 || errorCode != 0)
				break;
			data.append(block.data(), size_t(count));
		}

		if (errorCode < 0)
		{
			delete dataEntry;
			throw std::runtime_error("Could not read Entry '" + entry + "' in JASP archive.");
		}

		Json::Reader jsonReader;
		jsonReader.parse(data.data(), data.data() + data.size(), root);
	}

	dataEntry->close();

	delete dataEntry;
	return true;
}

