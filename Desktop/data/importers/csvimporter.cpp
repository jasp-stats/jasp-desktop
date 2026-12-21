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
#include "csvimporter.h"
#include "csv/csvimportcolumn.h"
#include "csv/csv.h"
#include "timers.h"
#include "utilities/desktopcommunicator.h"
#include "qutils.h"
#include "columnutils.h"

#include <set>

using namespace std;


CSVImporter::CSVImporter(bool askForDelimeter) : Importer(), _askForDelimeter{askForDelimeter}
{
}

ImportDataSet* CSVImporter::loadFile(const string &locator, std::function<void(int)> progressCallback)
{
	JASPTIMER_RESUME(CSVImporter::loadFile);
	
	ImportDataSet* result = new ImportDataSet(this);
	stringvec colNames;
	CSV csv(locator);
    csv.open();

	// Try to detect delimiter first
	char detectedDelimiter = csv.delimiter();
	char delimiter = detectedDelimiter;

	if (!_synching && _askForDelimeter)
	{
		try {
			delimiter = DesktopCommunicator::singleton()->askCsvDelimiter(delimiter, QString::fromStdString(csv.firstRowsPlease()));
		} catch (...) {
			delimiter = detectedDelimiter;
		}

		if (!delimiter)
			return nullptr;

		DesktopCommunicator::singleton()->setKnownCsvDelimiter(delimiter);
	}
	else
	{
		char knownDelimiter = DesktopCommunicator::singleton()->knownCsvDelimiter();
		if (knownDelimiter != '\0')
		{
			if (knownDelimiter != detectedDelimiter && _askForDelimeter && !_synching)
			{
				try {
					delimiter = DesktopCommunicator::singleton()->askCsvDelimiter(detectedDelimiter, QString::fromStdString(csv.firstRowsPlease()));
				} catch (...) {
					delimiter = detectedDelimiter;
				}

				if (!delimiter)
					return nullptr;

				DesktopCommunicator::singleton()->setKnownCsvDelimiter(delimiter);
			}
			else
				delimiter = knownDelimiter;
		}
		else if (_askForDelimeter && !_synching)
		{
			try {
				delimiter = DesktopCommunicator::singleton()->askCsvDelimiter(delimiter, QString::fromStdString(csv.firstRowsPlease()));
			} catch (...) {
				delimiter = detectedDelimiter;
			}

			if (!delimiter)
				return nullptr;

			DesktopCommunicator::singleton()->setKnownCsvDelimiter(delimiter);
		}
	}

	//The preview dialog also picked the locale the numbers of this file are written in (see CsvPreviewModel), and every column reads its numbers that way
	const std::optional<QLocale> &	importLocale	= DesktopCommunicator::singleton()->knownImportLocale();
	ColumnUtils::toDoubleF			readNumbersAs	= importLocale ? QColumnUtils::stringToDoubleFor(*importLocale) : nullptr;

	//Duplicate column names silently break name-keyed resolution downstream (DataSet::column
	//returns the first match, analyses bind the wrong variable): dedup every generated name
	//against everything seen so far, in both the header loop and the ragged-row growth below.
	std::set<std::string> usedNames;

	csv.setDelimiter(delimiter);
	csv.readLine(colNames);
	vector<CSVImportColumn *> importColumns;
	importColumns.reserve(colNames.size());

	int colNo = 0;
	for (stringvec::iterator it = colNames.begin(); it != colNames.end(); ++it, ++colNo)
	{
		string colName = *it;
        
		if (colName == "")
			colName = "V" + std::to_string(colNo+1);
		else
		{
			// Colname should not be just an integer
			try
			{
				if(std::to_string(std::stoi(colName)) == colName) //Check if it is a number or has more afterwards (stoi won't fail if it starts with numbers. To avoid it converting "1hahaha" into "V1hahaha")
					colName = "V" + colName;
			}
            catch (...) {}
		}

		//Dedup against ALL previously seen names (and re-check the renamed candidate): the
		//old single-pass check left "A, A_2" both becoming "A_2", silently colliding.
		while(!usedNames.insert(colName).second)
			colName = colName + "_" + std::to_string(colNo + 1);

		*it = colName;

		importColumns.push_back(new CSVImportColumn(result, colName, csv.numRows(), readNumbersAs));
	}

	unsigned long long lastProgress = -1;

	size_t columnCount = importColumns.size();

	stringvec line;
	while (csv.readLine(line))
	{
		unsigned long long progress = 50 * csv.pos() / csv.size();
		if (progress != lastProgress)
		{
			progressCallback(progress);
			lastProgress = progress;
		}

		if (line.empty()) continue;

		if (line.size() > columnCount)
		{
			size_t currentRowCount = importColumns.empty() ? 0 : importColumns[0]->size();

			for (size_t i = columnCount; i < line.size(); ++i)
			{
				string newColName = "V" + std::to_string(i + 1);
				while(!usedNames.insert(newColName).second)	//a header like "V3" would otherwise collide with the ragged-growth name
					newColName += "_";

				CSVImportColumn* newColumn = new CSVImportColumn(result, newColName, csv.numRows());

				for (size_t row = 0; row < currentRowCount; ++row)
					newColumn->addValue("");

				importColumns.push_back(newColumn);
			}
			columnCount = line.size();
		}

		for (size_t i = 0; i < columnCount; ++i)
			importColumns[i]->addValue(i < line.size() ? line[i] : "");

		line.clear();
	}

	for (auto* col : importColumns)
		result->addColumn(col);

	// Build dictionary for sync.
	result->buildDictionary();

	JASPTIMER_STOP(CSVImporter::loadFile);

	return result;
}
