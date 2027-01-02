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
#include "importers/minitaboldimporter.h"
#include "asyncloader.h"

#include <QFileInfo>
#include <QJsonDocument>
#include <QJsonObject>
#include <QMetaObject>
#include <QScopeGuard>
#include <QThread>
#include <memory>
#include <optional>

#include "timers.h"
#include "utils.h"
#include "log.h"
#include "appinfo.h"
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

	//The classic Minitab reader is an Enterprise (PRO) feature: outside PRO mode the file types stay
	//unknown to JASP, and the file-dialog filters do not offer them either (see the file menu sources).
	if(	AppInfo::proMode() && MinitabOldImporter::extSupported(ext))
															return new MinitabOldImporter(ext);

	return nullptr; //If NULL then JASP will try to load it as a .jasp file (if the extension matches)
}

///The delimiter and the locale of a csv reach its importer through DesktopCommunicator, and hold for
///that one load or sync only. So they are forgotten afterwards, whichever way it ends: left behind, the next csv opened would not show
///the preview but take them over (see DesktopCommunicator::askCsvDelimiter)
static auto forgetCsvChoicesAfterwards()
{
	return qScopeGuard([]
	{
		DesktopCommunicator::singleton()->setKnownCsvDelimiter('\0');
		DesktopCommunicator::singleton()->setKnownImportLocale(std::nullopt);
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
		DesktopCommunicator	*	communicator	= DesktopCommunicator::singleton();
		DataSetPackage		*	package			= DataSetPackage::pkg();
		DataSet				*	shownBefore		= package->workspace() ? package->workspace()->shownDataSet() : nullptr;

		std::optional<DataSetBaseNode::Provisional> provisional(std::in_place); //Nothing changed yet when the import is cancelled

		DataSet * dataSet = package->createDataSet();
		const int dataSetId = dataSet ? dataSet->id() : -1;
		//createDataSet reuses the shown dataset while it is still empty; only a newly added dataset may be deleted again on failure
		const bool createdNewDataSet = dataSet && dataSet != shownBefore;

		try
		{
			importer->loadDataSet(locator, dataSet, progress);

			//A freshly imported dataset takes its user-facing title from the file it came from
			//("survey 2024" from "survey 2024.csv"). Database imports have no file to name themselves
			//after and stay untitled; a .jasp file's datasets carry their own titles and never reach
			//this importer path at all.
			if(dataSet)
				dataSet->setTitle(QFileInfo(tq(locator)).completeBaseName());

			//Remember what the csv preview chose for the file itself, so that synchronising it later splits and reads its numbers the same way
			//again. Column types need no such memory: the importer detects them from the file's own content (see CSVImportColumn::detectColumnType),
			//and each Column keeps whatever type the user gave it.
			const char						delimiter		= communicator->knownCsvDelimiter();
			const std::optional<QLocale>	locale			= communicator->knownImportLocale();

			if ((delimiter != '\0' || locale) && dataSet)
				dataSet->setCsvChoices(	delimiter,
										locale ? fq(locale->bcp47Name()) : "");

			package->workspace()->setShownDataSet(dataSet);
			package->workspace()->refresh();

			provisional.reset();
			emit package->workspace()->somethingModified();
		}
		catch (...)
		{
			//A failed or cancelled import must not leave its half-loaded (possibly empty) dataset behind, nor touch any dataset that was already there.
			//Workspace lives on the GUI thread (Workspace::onFilterRemoved asserts workspace-thread affinity), so run deleteDataSet on its thread.
			DataSetPackage * afterPackage = DataSetPackage::pkg();
			Workspace * afterWorkspace = afterPackage ? afterPackage->workspace() : nullptr;

			if(createdNewDataSet && afterWorkspace)
			{
				auto deleteHalfLoaded = [afterWorkspace, dataSetId, dataSet]()
				{
					DataSetBaseNode::Provisional provisional; //Possibly on another thread than the import
					if(afterWorkspace->dataSetById(dataSetId) == dataSet)
						afterWorkspace->deleteDataSet(dataSetId);
				};

				if(QThread::currentThread() == afterWorkspace->thread())
					deleteHalfLoaded();
				else
					QMetaObject::invokeMethod(afterWorkspace, deleteHalfLoaded, Qt::BlockingQueuedConnection);
			}

			throw;
		}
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

		//Read the file the way the csv preview chose for the file itself when the data was imported: split differently, or with its numbers
		//read in another locale, a sync would silently change the data. Column types are not part of that: the importer detects them from
		//the file's own content, and each Column keeps the type the user gave it. That holds for any file synchronised into this data, a
		//batch run feeds its template files like the first.
		communicator->setKnownCsvDelimiter(dataSet ? dataSet->csvDelimiter() : '\0');
		communicator->setKnownImportLocale(dataSet && !dataSet->importLocale().empty() ? std::optional<QLocale>(QLocale(tq(dataSet->importLocale()))) : std::nullopt);

		importer->syncDataSet(locator, dataSet, progress);
	}
	else
	{
		Log::log() << "[DataSetLoader::syncPackage] No importer found for extension=" << extension << std::endl;
	}
	Log::log() << "[DataSetLoader::syncPackage] END" << std::endl;
}
