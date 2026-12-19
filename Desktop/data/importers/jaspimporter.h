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

#ifndef JASPIMPORTER_H
#define JASPIMPORTER_H

#include <boost/function.hpp>
#include <string>
#include <vector>
#include <QCoreApplication>
#include "version.h"
#include <json/json.h>
#include "importer.h"

///
/// Loads a jasp file
/// From 0.18 onwards this is simplified by having an sqlite file as the main container of data.
class JASPImporter
{
	Q_DECLARE_TR_FUNCTIONS(JASPImporter)
public:
	enum class Compatibility { NotCompatible, Limited, Compatible };

	static const Version minJaspVersion;
	///< The upper bound of the intermediate-version window (see the too-old message): kept next to minJaspVersion so the two bounds move together.
	static const Version lastIntermediateJaspVersion;

	static void loadDataSet(const std::string &path, std::function<void(int)> progressCallback);
	static Compatibility isCompatible(const std::string &path);

private:
	static void loadDataArchive(		const std::string &path, std::function<void(int)> progressCallback);
	static void loadJASPArchive(		const std::string &path, std::function<void(int)> progressCallback);

	static Compatibility isCompatible();

};

#endif // JASPIMPORTER_H
