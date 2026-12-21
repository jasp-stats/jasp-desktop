#include "minitaboldimporter.h"
#include "data/importers/minitabold/minitaboldimportcolumn.h"
#include "mtw.h" //resolves through the mtw_ffi imported target's include dir: Libraries/MTW-FFI/crates/mtw-ffi
#include "columnutils.h"
#include "log.h"
#include "qutils.h"

#include <cmath>
#include <limits>
#include <memory>
#include <set>
#include <vector>
#include <QFileInfo>

MinitabOldImporter::~MinitabOldImporter() {}

bool MinitabOldImporter::extSupported(const std::string & ext)
{
	return extsSupported().count(stringUtils::toLower(ext.length() > 0 && ext.substr(0, 1) == "." ? ext.substr(1) : ext)) > 0;
}

stringset MinitabOldImporter::extsSupported()
{
	static const std::set<std::string> supportedExts({"mtw", "mpj", "mtp"});

	return supportedExts;
}

namespace
{

///Closes the mtw-ffi document handle no matter how loadFile leaves it.
struct MtwDocGuard
{
	MtwDoc * doc;
	explicit	MtwDocGuard(MtwDoc * d) : doc(d) {}
				~MtwDocGuard()	{ mtw_close(doc); }
};

///The mtw-ffi handlers report failures as a negative error code, with the human
///readable message in the thread-local last-error slot. Turn that into the
///message JASP shows the user.
std::string mtwErrorToMessage(const std::string & whatHappened, int32_t errorCode)
{
	std::string message = mtw_last_error_message();

	return whatHappened + " (" + std::to_string(errorCode) + (message.empty() ? ")" : ": " + message + ")");
}

}

ImportDataSet* MinitabOldImporter::loadFile(const std::string &locator, std::function<void(int)> progressCallback)
{
	JASPTIMER_RESUME(MinitabOldImporter::loadFile);

	Log::log() << "MinitabOldImporter loads " << locator << std::endl;

	if(mtw_abi_version() != 1) //defensive: the submodule's mtw.h and the linked library must agree (CMake also probes this at configure time)
		throw std::runtime_error(fq(tr("The mtw-ffi library linked into JASP has ABI version %1, but this build expects version 1. Please reinstall or rebuild JASP.").arg(mtw_abi_version())));

	MtwDoc * doc = mtw_open(locator.c_str());

	if(!doc)
		throw std::runtime_error(fq(tr("Cannot read %1 as a Minitab file: %2").arg(tq(QFileInfo(tq(locator)).fileName().toStdString())).arg(tq(mtw_last_error_message()))));

	MtwDocGuard closeIt(doc);
	ImportDataSet * data = new ImportDataSet(this);

	try
	{
		//JASP loads one dataset per file (like the Excel importer reads the active
		//worksheet), so a project (.mpj) with several worksheets contributes its
		//first worksheet here. All worksheets of the file remain described by
		//mtw_metadata_json for tooling.
		int32_t sheet = 0;

		progressCallback(5);

		int32_t rowCount = mtw_row_count(doc, sheet),
				colCount = mtw_column_count(doc, sheet);

		if(rowCount < 0)	throw std::runtime_error(mtwErrorToMessage(fq(tr("Cannot read the number of rows of %1").arg(tq(locator))), -rowCount));
		if(colCount < 0)	throw std::runtime_error(mtwErrorToMessage(fq(tr("Cannot read the number of columns of %1").arg(tq(locator))), -colCount));
		if(colCount == 0)	throw std::runtime_error(fq(tr("The Minitab file contains no valid columns.")));

		//Read the shape of every column first: well-formed files have
		//mtw_column_row_count == mtw_row_count for each column, but a malformed
		//column that outgrew its worksheet wins, because its data exists. Every
		//column of the dataset gets the same length, the surplus rows are missing.
		std::vector<std::string>	colNames(colCount);
		std::vector<int32_t>		colKinds(colCount),
									colDataTypes(colCount),
									colRows(colCount);
		size_t						dataSetRows = rowCount > 0 ? size_t(rowCount) : 0;

		for(int32_t col = 0; col < colCount; col++)
		{
			char * colName = mtw_column_name(doc, sheet, col);
			colNames[col] = colName ? colName : "";
			if(colName)		mtw_free(colName);

			colKinds[col] = mtw_column_kind(doc, sheet, col); //negative for the rare <unparsed> columns: they import as empty columns
			//The file's declared data type (0 = empty/placeholder, 1 = numeric, 2 = date,
			//3 = text); -1 when the grammar has no such field (legacy-era files, MTP,
			//<unparsed> columns) - an absence, not an error.
			colDataTypes[col] = mtw_column_data_type(doc, sheet, col);
			int32_t rows  = mtw_column_row_count(doc, sheet, col);
			colRows[col]  = rows < 0 ? rowCount : rows;

			if(colRows[col] > 0 && size_t(colRows[col]) > dataSetRows)
				dataSetRows = size_t(colRows[col]);
		}

		progressCallback(20);

		//Columns are handed to the ImportDataSet as soon as they are built (like the
		//ReadStat importers do): the dataset owns and deletes them, so a throw mid-import
		//(e.g. a failing mtw_read_numeric) cannot leak the already-built columns.
		for(int32_t col = 0; col < colCount; col++)
		{
			MinitabOldImportColumn	* column	= nullptr;
			const int32_t				rows	= colRows[col];

			if(colKinds[col] == 1) //numeric storage: one FFI call reads the whole column, missing cells arrive as NaN
			{
				std::vector<double> values(rows > 0 ? size_t(rows) : 0);

				if(rows > 0)
				{
					int32_t errorCode = mtw_read_numeric(doc, sheet, col, values.data(), rows);

					if(errorCode != 0)
						throw std::runtime_error(mtwErrorToMessage(fq(tr("Cannot read column %1 of %2").arg(tq(colNames[col])).arg(tq(locator))), -errorCode));
				}

				//The file's own type opinion (mtw_column_data_type) decides, like the ReadStat
				//importers keep the file's declared print formats: 2 = date (day serials,
				//Excel-compatible epoch), 1 = numeric. When the grammar has no such field
				//(legacy-era files, MTP) the storage kind stands in. The date opinion is refined
				//from the whole column first: any serial with a fractional part means datetimes
				//rather than dates, and datetimes convert to seconds instead of days.
				columnType	type			= columnType::unknown;
				double		valueOffset		= 0.0,
							valueScale		= 1.0;

				if(colDataTypes[col] == 2)
				{
					bool hasTimePart = false;

					for(int32_t row = 0; row < rows; row++)
						if(!std::isnan(values[size_t(row)]) && values[size_t(row)] != std::floor(values[size_t(row)]))
						{
							hasTimePart = true;
							break;
						}

					type			= hasTimePart ? columnType::datetime : columnType::date;
					valueOffset		= hasTimePart ? -MinitabOldImportColumn::minitabEpochOffsetDays() * 86400.0
													: -MinitabOldImportColumn::minitabEpochOffsetDays();
					valueScale		= hasTimePart ? 86400.0 : 1.0;
				}
				else if(colDataTypes[col] == 1 || (colDataTypes[col] < 0 && colKinds[col] == 1))
					type = columnType::scale;

				column = new MinitabOldImportColumn(data, colNames[col], type, valueOffset, valueScale);

				for(int32_t row = 0; row < rows; row++)
					column->addValue(values[size_t(row)]);

				for(size_t row = size_t(rows); row < dataSetRows; row++) //a malformed column shorter than the worksheet
					column->addValue(std::numeric_limits<double>::quiet_NaN());
			}
			else if(colKinds[col] == 2) //text: cell by cell, blanks ("") stay blanks
			{
				//The file declares text (data type 3); legacy-era files and MTP have no data-type
				//field, their text storage kind stands in: nominal, exactly as before.
				column = new MinitabOldImportColumn(data, colNames[col], colDataTypes[col] != 0 ? columnType::nominal : columnType::unknown);

				for(int32_t row = 0; row < rows; row++)
				{
					const char * cell = mtw_read_text_cell(doc, sheet, col, row);

					column->addValue(cell ? cell : "");
				}

				for(size_t row = size_t(rows); row < dataSetRows; row++)
					column->addValue("");
			}
			else //empty (or unparsed) column: Minitab stores no data and (in practice) no name for it.
				//The cells are blanks, so a nameless one is dropped by buildDictionary exactly like a
				//completely blank csv column, and a named one imports as an all-missing column.
			{
				column = new MinitabOldImportColumn(data, colNames[col], columnType::unknown);

				for(size_t row = 0; row < dataSetRows; row++)
					column->addValue("");
			}

			data->addColumn(column);

			progressCallback(20 + int(70 * (col + 1) / colCount));
		}

		data->buildDictionary();
	}
	catch(const std::exception &)
	{
		//ImportDataSet does not own its columns (Importer::importColumnFinished deletes
		//them one by one on the success path), so on the error path they must be deleted
		//here or every column built so far leaks.
		for(ImportColumn * column : *data)
			delete column;
		delete data;
		throw;
	}

	progressCallback(100);
	JASPTIMER_STOP(MinitabOldImporter::loadFile);

	return data;
}
