#include "readstatimporter.h"
#include <iostream>
#include "readstat/readstatimportdataset.h"
#include "log.h"
#include "readstat/readstat_custom_io.h"

ReadStatImporter::~ReadStatImporter() {}

int handle_metadata(readstat_metadata_t *metadata, void *ctx)
{
	ReadStatImportDataSet * data = static_cast<ReadStatImportDataSet*>(ctx);

	data->setVariableCount(readstat_get_var_count(metadata));
	data->setExpectedRows(readstat_get_row_count(metadata));

	return READSTAT_HANDLER_OK;
}

int handle_variable(int, readstat_variable_t *variable, const char *val_labels, void *ctx)
{
	ReadStatImportDataSet * data			= static_cast<ReadStatImportDataSet*>(ctx);
	int 					var_index		= readstat_variable_get_index(variable);
	std::string				name			= readstat_variable_get_name(variable),
							title			= readstat_variable_get_label(variable) ? readstat_variable_get_label(variable) : "",
							labelsID		= val_labels != NULL ? val_labels : "";
	readstat_measure_t		colMeasure		= readstat_variable_get_measure(variable);
	columnType				colType;

	switch(colMeasure)
	{
	case READSTAT_MEASURE_UNKNOWN:	colType = columnType::unknown;	break;
	case READSTAT_MEASURE_NOMINAL:	colType = columnType::nominal;	break;
	case READSTAT_MEASURE_ORDINAL:	colType = columnType::ordinal;	break;
	case READSTAT_MEASURE_SCALE:	colType = columnType::scale;	break;
	}

	// The print format carries date/datetime/currency semantics the measure cannot express
	// (an SPSS "DATE11" column measures as scale, a "DOLLAR12.2" one too). When the format
	// classifies to one of the new types it wins over the measure, and date/datetime values
	// get rewritten from the source epoch to JASP's canonical one.
	const char * rawFormat = readstat_variable_get_format(variable);
	if(rawFormat && *rawFormat)
	{
		columnType	fmtType			= columnType::unknown;
		std::string	currencyCode;
		bool		convert			= false;
		double		valueOffset		= 0.0,
					valueScale		= 1.0;

		ReadStatImportColumn::classifyReadStatFormat(rawFormat, data->formatFamily(), fmtType, currencyCode, convert, valueOffset, valueScale);

		if(	fmtType == columnType::currency || fmtType == columnType::date || fmtType == columnType::datetime)
			colType = fmtType;

		ReadStatImportColumn * col = new ReadStatImportColumn(variable, data, name, title, labelsID, colType);

		if(convert)
			col->setNumericConversion(valueOffset, valueScale);

		if(!currencyCode.empty() || fmtType == columnType::currency)
			col->setCurrencyCode(currencyCode);

		data->addColumn(var_index, col);

		return READSTAT_HANDLER_OK;
	}

	data->addColumn(var_index, new ReadStatImportColumn(variable, data, name, title, labelsID, colType));

	return READSTAT_HANDLER_OK;
}

int handle_value(int , readstat_variable_t *variable, readstat_value_t value, void *ctx)
{
	ReadStatImportDataSet *	data			= static_cast<ReadStatImportDataSet*>(ctx);
	int						var_index		= readstat_variable_get_index(variable);
	ReadStatImportColumn  *	col				= data->column(var_index);

	if(var_index == 0) data->incrementRow();

	col->addValue(value);

	return READSTAT_HANDLER_OK;
}

int handle_value_label(const char *val_labels, readstat_value_t value, const char *label, void *ctx)
{
	ReadStatImportDataSet * data = static_cast<ReadStatImportDataSet*>(ctx);

	data->addLabelKeyValue(val_labels, value, label);

	return READSTAT_HANDLER_OK;
}

int handle_note(int note_index, const char *note, void *ctx)
{
	ReadStatImportDataSet * data = static_cast<ReadStatImportDataSet*>(ctx);

	data->addNote(note_index, note);

	return READSTAT_HANDLER_OK;
}

bool ReadStatImporter::extSupported(const std::string & ext)
{
	return extsSupported().count(stringUtils::toLower(ext.length() > 0 && ext.substr(0, 1) == "." ? ext.substr(1) : ext)) > 0;
}

stringset ReadStatImporter::extsSupported()
{
	static const std::set<std::string> supportedExts({"dta", "por", "sav", "zsav", "sas7bdat", "sas7bcat", "xpt"});

	return supportedExts;
}


ImportDataSet* ReadStatImporter::loadFile(const std::string &locator, std::function<void(int)> progressCallback)
{
	Log::log() << "ReadStatImporter loads " << locator << std::endl;

	std::string extFound = _ext;

	for(const std::string & ext : extsSupported())
		if(stringUtils::endsWith(locator, "." + ext))
			extFound = stringUtils::toLower(ext);
	
	ReadStatImportDataSet	*	data	= new ReadStatImportDataSet(this, progressCallback);
	readstat_error_t			error	= READSTAT_OK;
	readstat_parser_t		*	parser	= readstat_parser_init();

	//Same format spellings mean different epochs per package, so the classifier needs to know
	//which family this file belongs to before any handle_variable fires:
	if		(extFound == "sav" || extFound == "zsav" || extFound == "por")	data->setFormatFamily(readstatFamily::spss);
	else if	(extFound == "dta")												data->setFormatFamily(readstatFamily::stata);
	else																	data->setFormatFamily(readstatFamily::sas);

	//typedef int (*readstat_note_handler)(int note_index, const char *note, void *ctx); //Could be nice to have the notes from whatever file in JASP? Although I am not sure where we would show the data.
	//typedef int (*readstat_value_label_handler)(const char *val_labels, readstat_value_t value, const char *label, void *ctx);

#ifdef WIN32
	init_io_handlers(parser);
#endif

	Log::log() << "Setting up readstat handlers" << std::endl;
	
	readstat_set_metadata_handler(		parser, &handle_metadata	);
	readstat_set_variable_handler(		parser, &handle_variable	);
	readstat_set_value_handler(			parser, &handle_value		);
	readstat_set_value_label_handler(	parser, &handle_value_label	);
	readstat_set_note_handler(			parser, &handle_note		);

	if		(extFound == "sav")			error = readstat_parse_sav(		parser, locator.c_str(), data);
	else if	(extFound == "zsav")		error = readstat_parse_sav(		parser, locator.c_str(), data);
	else if	(extFound == "dta")			error = readstat_parse_dta(		parser, locator.c_str(), data);
	else if	(extFound == "por")			error = readstat_parse_por(		parser, locator.c_str(), data);
	else if	(extFound == "sas7bdat")	error = readstat_parse_sas7bdat(parser, locator.c_str(), data);
	else if	(extFound == "sas7bcat")	error = readstat_parse_sas7bcat(parser, locator.c_str(), data);
	else if	(extFound == "xpt")			error = readstat_parse_xport(	parser, locator.c_str(), data);
	else								throw std::runtime_error("JASP does not support extension " + extFound);

	Log::log() << "Done parsing file" << std::endl;

	Log::log() << "Setting labels to columns" << std::endl;
	data->setLabelsToColumns();

	if (error != READSTAT_OK)
		throw std::runtime_error("Error processing " + locator + " " + readstat_error_message(error));

	Log::log() << "Building dictionary" << std::endl;
	data->buildDictionary(); //Not necessary for opening this file but synching will break otherwise...

	Log::log() << "Freeing readstat structs" << std::endl;
	readstat_parser_free(parser);

#ifdef WIN32
	io_cleanup();
#endif

	Log::log() << "Returning data" << std::endl;
	return data;
}

