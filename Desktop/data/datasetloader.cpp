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
// You should have received a copy of the GNU Affero General Public
// License along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//
#include "datasetloader.h"

#include "importers/databaseimporter.h"
#include "importers/csvimporter.h"
#include "importers/jaspimporter.h"
#include "importers/odsimporter.h"
#include "importers/readstatimporter.h"
#include "importers/excelimporter.h"
#include "importers/rdataimporter.h"
#include "importers/minitabimporter.h"
#include "asyncloader.h"

#include <QFileInfo>
#include <QJsonDocument>
#include <QJsonObject>
#include <QScopeGuard>
#include <memory>

#include "timers.h"
#include "utils.h"
#include "log.h"
#include "utilities/desktopcommunicator.h"
#include "qutils.h"
#include "datasetpackage.h"

using namespace std;
using namespace ods;

string DataSetLoader::getExtension(const string &locator, const string &extension)
{
	std::filesystem::path path(locator);
	string ext = path.extension().generic_string();

	if (!ext.length()) ext=extension;
	return ext;
}

Importer* DataSetLoader::getImporter(const string & locator, const string &ext)
{
	const QString lowerExt = tq(ext).toLower();

	if(	ext == "DATABASE")									return new DatabaseImporter();
	if(	lowerExt == ".csv" ||
		lowerExt == ".txt" ||
		lowerExt == ".tsv")									return new CSVImporter();
	if(	lowerExt == ".ods")									return new ODSImporter();
	if( lowerExt == ".xls" ||
		lowerExt == ".xlsx")								return new ExcelImporter();
	if(	ReadStatImporter::extSupported(ext))				return new ReadStatImporter(ext);
	if( lowerExt == ".rdata" ||
		lowerExt == ".rds")									return new RDataImporter();
	if( lowerExt == ".mwx" ||
		lowerExt == ".mpx")									return new MinitabImporter();

	return nullptr; //If NULL then JASP will try to load it as a .jasp file (if the extension matches)
}

///The delimiter, the locale and the per-column type decisions of a csv reach its importer through DesktopCommunicator, and hold for
///that one load or sync only. So they are forgotten afterwards, whichever way it ends: left behind, the next csv opened would not show
///the preview but take them over (see DesktopCommunicator::askCsvDelimiter)
static auto forgetCsvChoicesAfterwards()
{
	return qScopeGuard([]
	{
		DesktopCommunicator::singleton()->setKnownCsvDelimiter('\0');
		DesktopCommunicator::singleton()->setKnownImportLocale(std::nullopt);
		DesktopCommunicator::singleton()->setKnownCsvColumnTypes(QVariant());
	});
}

void DataSetLoader::loadPackage(const string &locator, const string &extension, std::function<void(int)> progress)
{
	JASPTIMER_RESUME(DataSetLoader::loadPackage);

	//Also after a .jasp file: a delimiter can be known beforehand, to open a csv without its preview (see data_load in MainWindow)
	auto forgetThem = forgetCsvChoicesAfterwards();

	std::unique_ptr<Importer> importer(getImporter(locator, extension)); //Also freed when the load fails, with the ImportDataSet it holds (a child of it)

	if (importer)
	{
		DesktopCommunicator * communicator = DesktopCommunicator::singleton();

		DataSet * dataSet = DataSetPackage::pkg()->createDataSet();
		importer->loadDataSet(locator, dataSet, progress);

		//A freshly imported dataset takes its user-facing title from the file it came from
		//("survey 2024" from "survey 2024.csv"). Database imports have no file to name themselves
		//after and stay untitled; a .jasp file's datasets carry their own titles and never reach
		//this importer path at all.
		if(dataSet)
			dataSet->setTitle(QFileInfo(tq(locator)).completeBaseName());

		//Remember what the csv preview chose, so that synchronising the data later reads the file the same way again
		const char						delimiter		= communicator->knownCsvDelimiter();
		const std::optional<QLocale>	locale			= communicator->knownImportLocale();
		const QVariant					columnTypes		= communicator->knownCsvColumnTypes();	//Keyed by column name by the importer (see CSVImporter::loadFile)
		const QVariantMap				columnTypesMap	= columnTypes.toMap();

		if ((delimiter != '\0' || locale) && dataSet)
			dataSet->setCsvChoices(	delimiter,
									locale ? fq(locale->bcp47Name()) : "",
									!columnTypesMap.isEmpty() ? QString::fromUtf8(QJsonDocument(QJsonObject::fromVariantMap(columnTypesMap)).toJson(QJsonDocument::Compact)).toStdString() : "");

		DataSetPackage::pkg()->workspace()->setShownDataSet(dataSet);
		DataSetPackage::pkg()->workspace()->refresh();
	}
	else if(tq(extension).compare(".jasp", Qt::CaseInsensitive) == 0 || tq(extension).compare("jasp", Qt::CaseInsensitive) == 0)
		JASPImporter::loadDataSet(locator, progress);
	else
		throw LoaderException("JASP does not support loading the file-type \"" + extension + '"');

	JASPTIMER_STOP(DataSetLoader::loadPackage);

}

void DataSetLoader::syncPackage(const string &locator, const string &extension, DataSet * dataSet, std::function<void(int)> progress)
{
	std::unique_ptr<Importer> importer(getImporter(locator, extension)); //Also freed when the sync fails

	if (importer)
	{
		DesktopCommunicator	*	communicator	= DesktopCommunicator::singleton();
		auto					forgetThem		= forgetCsvChoicesAfterwards();

		//Read the file the way the csv preview chose when the data was imported: split differently, or with its numbers read in another locale,
		//or with other column types, a sync would silently change the data. That holds for any file synchronised into this data, a batch run
		//feeds its template files like the first.
		communicator->setKnownCsvDelimiter(dataSet ? dataSet->csvDelimiter() : '\0');
		communicator->setKnownImportLocale(dataSet && !dataSet->importLocale().empty() ? std::optional<QLocale>(QLocale(tq(dataSet->importLocale()))) : std::nullopt);
		communicator->setKnownCsvColumnTypes(dataSet && !dataSet->csvColumnTypes().empty()
											? QVariant(QJsonDocument::fromJson(QByteArray::fromStdString(dataSet->csvColumnTypes())).object().toVariantMap())
											: QVariant());

		importer->syncDataSet(locator, dataSet, progress);
	}
	else
	{
		Log::log() << "[DataSetLoader::syncPackage] No importer found for extension=" << extension << std::endl;
	}
	Log::log() << "[DataSetLoader::syncPackage] END" << std::endl;
}
