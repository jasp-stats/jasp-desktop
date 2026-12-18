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
#include "rbridge.h"
#include <json/json.h>
#include "dataset.h"
#include "sorteddata.h"
#include "filter.h"
#include "appinfo.h"
#include "tempfiles.h"
#include "log.h"
#include "qutils.h"
#include "timers.h"
#include "r_functionwhitelist.h"
#include "otoolstuff.h"
#include "databridge.h"
#include "r_functionwhitelist.h"
#include <sstream>
#include <cassert>


#ifdef _WIN32
#include <windows.h>
#endif

DataBridge					*	data_bridge				= nullptr;
DataSet						*	rbridge_dataSet			= nullptr;
RCallback						rbridge_callback		= NULL;
std::set<std::string>			filterColumnsUsed;
std::vector<std::string>		columnNamesInDataSet;
ColumnEncoder				*	extraEncodings			= nullptr;
ColumnEncoder::colsPlusTypes	datasetWanted;
std::string						computedColumnFilter	= "";

char** rbridge_getLabels(const Labels &levels, size_t &nbLevels);
char** rbridge_getLabels(const std::vector<std::string> &levels, size_t &nbLevels);

//The row-sorted variants of the read entries: the analysis reads deliver the rows in the order
//the filter's sort defines (what the data view shows is what R gets delivered), while the
//computed-column environment reads stay in raw row order - their R result is written back
//positionally per filter mask (Column::overwriteDataAndType), a sorted delivery there would
//scramble the values over the rows. Analysis writes (computed == false) DO get unscrambled
//through the shown filter's SortedData delivery order.
static RBridgeColumn * rbridge_readDataSetImpl(RBridgeColumnType* colHeaders, size_t colMax, bool obeyFilter, bool sortedDelivery, const std::vector<DataBridge::ReservedSliceRef> & reservedRefs = {});
static RBridgeColumn * rbridge_readDataSetRequestedImpl(size_t * colMax, bool obeyFilter, bool sortedDelivery);

size_t _logWriteFunction(const void * buf, size_t len)
{
	try 
	{
		if(len > 0 && buf)
			Log::log(false).write(static_cast<const char *>(buf), len) << std::flush;
	} 
	catch (...) 
	{
		Log::log() << "there was a problem writing to buffer from R" << std::endl;
	}
	
	return len;
}

void rbridge_setDataBridge(DataBridge * dataBridge)
{
	data_bridge = dataBridge;
	rbridge_dataSet = nullptr;
	extraEncodings = dataBridge ? dataBridge->extraEncodings() : nullptr;
}

void rbridge_clearDataBridge()
{
	rbridge_setDataBridge(nullptr);
}

const std::string jaspBaseDistributionSamplersR =
		#include "jaspBase_distributionSamplers.h"
		;

const std::string jaspBaseFriendlyConstructorFunctionsR =
		#include "jaspBase_friendlyConstructorFunctions.h"
		;

const std::string jaspBaseTransformFunctionsR =
		#include "jaspBase_transformFunctions.h"
		;


const std::string jaspBaseTransformBoxCoxR =
		#include "jaspBase_transformBoxCox.h"
		;

const std::string jaspBaseTransformJohnsonR =
		#include "jaspBase_transformJohnson.h"
		;

const std::string jaspBaseTransformYeoJohnsonR =
		#include "jaspBase_transformYeoJohnson.h"
		;

const std::string jaspBaseTransformPowerR =
		#include "jaspBase_transformPower.h"
		;

const std::string jaspBaseColumnFormulaR =
		#include "jaspBase_columnFormula.h"
		;

const std::string jaspEncodedFrameR =
		#include "jaspEncodedFrame.h"
		;

const std::string batchAnalysisR =
		#include "batchAnalysis.h"
		;

void rbridge_init(DataBridge * dataBridge, sendFuncDef sendToDesktopFunction, pollMessagesFuncDef pollMessagesFunction, const char * resultFont, bool insideJasp)
{
	JASPTIMER_SCOPE(rbridge_init);

	Log::log() << "Setting DataBridge and extraEncodings." << std::endl;
	rbridge_setDataBridge(dataBridge);

	Log::log() << "Collecting RBridgeCallBacks." << std::endl;
	RBridgeCallBacks callbacks = {
		rbridge_readDataSet,
		rbridge_readDataSetRequested,
		rbridge_readDataColumnNames,
		rbridge_readDataSetDescription,
		rbridge_requestStateFileSource,
		rbridge_requestTempFileName,
		rbridge_requestSpecificFileName,
		rbridge_requestTempRootName,
		rbridge_runCallback,
		rbridge_readFullDataSet,
		rbridge_readFullFilteredDataSet,
		rbridge_readDataSetForFiltering,
		rbridge_readDataSetForComputedColumns,
		rbridge_requestJaspResultsFileSource,
		rbridge_getColumnType,
		rbridge_createColumn,
		rbridge_deleteColumn,
		rbridge_getColumnAnalysisId,
		rbridge_getColumnOriginalIndex,
		rbridge_setColumnDataAndType,
		rbridge_dataSetRowCount,
		rbridge_encodeColumnName,
		rbridge_decodeColumnName,
		rbridge_encodeAllColumnNames,
		rbridge_decodeAllColumnNames,
		rbridge_decodeColumnType,
		rbridge_shouldEncodeColumnName,
		rbridge_shouldDecodeColumnName,
		rbridge_allColumnNames,
		rbridge_computedColumnFilterIs,
		rbridge_setDataSetData,
		rbridge_suggestColumnNames,
		rbridge_getColumnCurrencyCode,
		rbridge_getColumnTimezone
	};

	JASPTIMER_START(jaspRCPP_init);

	static std::string tempDirStatic = TempFiles::createTmpFolder();
	static std::string initRCode					=
			jaspBaseDistributionSamplersR			+ "\n" +
			jaspBaseFriendlyConstructorFunctionsR	+ "\n" +
			jaspBaseTransformFunctionsR				+ "\n" +
			jaspBaseTransformBoxCoxR				+ "\n" +
			jaspBaseTransformJohnsonR				+ "\n" +
			jaspBaseTransformYeoJohnsonR			+ "\n" +
			jaspBaseTransformPowerR					+ "\n" +
			jaspBaseColumnFormulaR					+ "\n" +
			jaspEncodedFrameR						+ "\n" +
			batchAnalysisR;
	// SyntaxInterface uses insideJasp=false for parse/dataset replay and only
	// needs the native callbacks; the Engine still receives the full R helpers.
	const char * initRCodeForMode = insideJasp ? initRCode.c_str() : "";

	Log::log() << "Entering jaspRCPP_init." << std::endl;
	jaspRCPP_init(	AppInfo::getBuildYear()		.c_str(),
					AppInfo::version.asString()	.c_str(),
					&callbacks,
					sendToDesktopFunction,
					pollMessagesFunction,
					[](){ Log::log(false).flush(); return 0;},
					_logWriteFunction,
					rbridge_system,
					rbridge_moduleLibraryFixer,
					resultFont,
					tempDirStatic.c_str(),
					initRCodeForMode,
					insideJasp
	);
	JASPTIMER_STOP(jaspRCPP_init);

}

//These are called from R-Interface, which on Windows is a separate DLL built with Rtools' GCC: an MSVC
//exception cannot be caught there and corrupts the heap while unwinding through R. So a name that is not a
//column gives a nullptr instead, and R-Interface turns that into its own exception (and thus an R error).
//rbridge_decodeColumnName does not throw: unknown tokens stay raw.
extern "C" const char * STDCALL rbridge_encodeColumnName(const char * in)
{
	static std::string out;

	try
	{
		if(extraEncodings->shouldEncode(in))	out = extraEncodings->encode(in);
		else									out = ColumnEncoder::columnEncoder()->encode(in);
	}
	catch(std::exception & e)
	{
		Log::log() << "rbridge_encodeColumnName: " << e.what() << std::endl;
		return nullptr;
	}

	return out.c_str();
}

extern "C" const char * STDCALL rbridge_decodeColumnName(const char * in)
{
	//The hand-rolled "extras first, then current encoder" chain is gone: the ONE
	//global strict decode table holds the extras block as a first-class citizen, so a
	//single context-free lookup covers extras, every live filter of every loaded dataset and the
	//fallback encoder. Unknown tokens stay raw - R guards with shouldDecode where it needs
	//to tell the difference.
	static std::string out;
	out = ColumnEncoder::decode(in);

	return out.c_str();
}

extern "C" const char * STDCALL rbridge_suggestColumnNames(const char * in)
{
	//Joined by the ASCII unit separator so the R-Interface can split them again without a list crossing the C boundary
	static std::string out;
	out.clear();

	for(const std::string & suggestion : ColumnEncoder::suggestColumnNames(in))
		out += (out.empty() ? "" : "\x1f") + suggestion;

	return out.c_str();
}

extern "C" int STDCALL rbridge_decodeColumnType(const char * in)
{
	static columnType colType;
	colType = ColumnEncoder::columnTypeFromEncoded(in);

	return int(colType);
}

extern "C" bool STDCALL rbridge_shouldEncodeColumnName(const char * in)
{
	return (extraEncodings && extraEncodings->shouldEncode(in)) || ColumnEncoder::columnEncoder()->shouldEncode(in);
}

extern "C" bool STDCALL rbridge_shouldDecodeColumnName(const char * in)
{
	return ColumnEncoder::shouldDecode(in);
}

extern "C" const char * STDCALL rbridge_encodeAllColumnNames(const char * in)
{
	static std::string out;
	out = ColumnEncoder::columnEncoder()->encodeAll(in);
	return out.c_str();
}

extern "C" const char * STDCALL rbridge_decodeAllColumnNames(const char * in)
{
	static std::string out;
	out = ColumnEncoder::decodeAll(in);
	return out.c_str();
}

extern "C" bool STDCALL rbridge_requestJaspResultsFileSource(const char** root, const char **relativePath)
{
	if (!data_bridge)
		return false;

	static std::string _root;
	static std::string _relativePath;

	data_bridge->provideJaspResultsFileName(_root, _relativePath);

	*root = _root.c_str();
	*relativePath = _relativePath.c_str();
	return true;
}


extern "C" bool STDCALL rbridge_requestStateFileSource(const char** root, const char **relativePath)
{
	if (!data_bridge)
		return false;

	static std::string _root;
	static std::string _relativePath;

	data_bridge->provideStateFileName(_root, _relativePath);

	*root = _root.c_str();
	*relativePath = _relativePath.c_str();
	return true;
}

extern "C" bool STDCALL rbridge_requestTempFileName(const char* extensionAsString, const char** root, const char** relativePath)
{
	if (!data_bridge)
		return false;

	static std::string _root, _relativePath;

	data_bridge->provideTempFileName(extensionAsString, _root, _relativePath);
	*root			= _root.c_str();
	*relativePath	= _relativePath.c_str();
	return true;
}

extern "C" bool STDCALL rbridge_requestSpecificFileName(const char* specificFilename, const char** root, const char** relativePath)
{
	if (!data_bridge)
		return false;

	static std::string _root, _relativePath, _specific;

	_specific = specificFilename;

	data_bridge->provideSpecificFileName(_specific, _root, _relativePath);

	*root			= _root.c_str();
	*relativePath	= _relativePath.c_str();
	return true;
}

extern "C" const char* STDCALL rbridge_requestTempRootName()
{
	static std::string _root;
	_root = TempFiles::sessionDirName();

	return _root.c_str();
}

extern "C" bool STDCALL rbridge_runCallback(const char* in, int progress, const char** out)
{
	if (!rbridge_callback)
		return false;

	static std::string staticOut;
	staticOut = rbridge_callback(in, progress);
	*out = staticOut.c_str();

	return true;
}

void rbridge_setWantedCols(const ColumnEncoder::colsPlusTypes& datasetColsTypes)
{
	datasetWanted = datasetColsTypes;
}

std::string rbridge_runModuleCall(const std::string &name, const std::string &title, const std::string &moduleCall, const std::string &dataKey, const std::string &options, const std::string &stateKey, int analysisID, int analysisRevision, bool developerMode, ColumnEncoder::colsPlusTypes datasetColsTypes, bool preloadData, const std::string & multiDataSetJson)
{
	rbridge_callback	= NULL; //Only jaspResults here so callback is not needed
	if (data_bridge != nullptr)
		rbridge_dataSet		= data_bridge->provideAndUpdateDataSet();
	
	datasetWanted = datasetColsTypes;

	return jaspRCPP_runModuleCall(name.c_str(), title.c_str(), moduleCall.c_str(), dataKey.c_str(), options.c_str(), stateKey.c_str(), analysisID, analysisRevision, developerMode, preloadData, multiDataSetJson.c_str());
}

extern "C" RBridgeColumn* STDCALL rbridge_readFullDataSet(size_t * colMax)
{
	return 	rbridge_readFullDataSetHelper(colMax, false);
}

extern "C" RBridgeColumn* STDCALL rbridge_readFullFilteredDataSet(size_t * colMax)
{
	return 	rbridge_readFullDataSetHelper(colMax, true);
}

extern "C" RBridgeColumn* STDCALL rbridge_readFullDataSetHelper(size_t * colMax, bool obeyFilter)
{
	rbridge_dataSet = data_bridge->provideAndUpdateDataSet();

	if(rbridge_dataSet == nullptr)
		return nullptr;

	const Columns & columns = rbridge_dataSet->columns();

	(*colMax) = columns.size();
	RBridgeColumnType* colHeaders = (RBridgeColumnType*)calloc((*colMax), sizeof(RBridgeColumnType));

	for(int i=0; i<(*colMax); i++)
	{
		colHeaders[i].name = strdup(ColumnEncoder::columnEncoder()->encode(columns[i]->name()).c_str());
		colHeaders[i].type = (int)columns[i]->type();
	}

	RBridgeColumn * returnThis = rbridge_readDataSetImpl(colHeaders, (*colMax), obeyFilter, true);

	for(int i=0; i<(*colMax); i++)
		free(colHeaders[i].name);

	free(colHeaders);

	return returnThis;
}

static RBridgeColumn * rbridge_readDataSetForFilteringCompColWrapped(size_t * colMax, bool obeyFilter);

extern "C" RBridgeColumn* STDCALL rbridge_readDataSetForComputedColumns(size_t * colMax)
{
	//So yeah, to select a different filter the obeyFilter should be replaced with a filter name, and then that applied.
	//But given that the dropdown only shows using a filter or not and I dont want to make this PR bigger than it already is we take a shortcut here:
	//We just obeyFilter if there is a filter selected. And then later on we can rewrite some more stuff here
	return rbridge_readDataSetForFilteringCompColWrapped(colMax, computedColumnFilter != "");
}

extern "C" RBridgeColumn* STDCALL rbridge_readDataSetForFiltering(size_t * colMax)
{
	return rbridge_readDataSetForFilteringCompColWrapped(colMax, false);
}

///The own frame's read failure, recorded by the two wrapped entry points above and consumed
///by the run paths right after their setup read: a C++ throw from inside the frame-read
///script cannot propagate - Rcpp turns it into an R error and jaspRCPP_runScript (R_tryEval)
///logs and SWALLOWS it, so a throwing read would otherwise leave the run to die later on the
///frame with R's inferior "object '...' not found" instead of the typed message. Recorded
///here, the run paths abort loudly with exactly the thrown message. INVARIANT: only the run
///paths touch this - each clears it right before its setup read and reads it right after, so
///a stale message can never leak into a later run (the "*"-code early return in
///rbridge_applyFilter neither clears nor reads it, which is safe under that invariant).
static std::string rbridge_ownFrameReadError;

static RBridgeColumn * rbridge_readDataSetForFilteringCompColWrapped(size_t * colMax, bool obeyFilter)
{
	try							{ return rbridge_readDataSetForFilteringCompCol(colMax, obeyFilter); }
	catch(std::exception & e)	{ rbridge_ownFrameReadError = e.what(); *colMax = 0; return nullptr; }	//colMax was already advanced by the read; zero it so the R-side wrapper returns an empty frame instead of reading a null array
}

///Whether rbridge_readDataSet may stamp the native R classes on date/datetime columns. True for
///the analysis dataset reads, switched off for the filter/computed-column frames (see
///NativeDeliveryOff) so their generated code keeps seeing raw doubles.
static bool	rbridge_nativeDelivery = true;

///Native date/datetime delivery (the R `Date`/`POSIXct` classes) is for the dataset reads an
///analysis does (the preload/aware requested reads, `.readDataSetToEnd`, `.readFullDataset`).
///Filter and computed-column frames keep the raw doubles: their generated code does arithmetic
///on the values and must not see its own data change class mid-run. RAII so a throwing read
///cannot leave native delivery off for the next analysis.
struct NativeDeliveryOff
{
	NativeDeliveryOff()		: _was(rbridge_nativeDelivery) { rbridge_nativeDelivery = false; }
	~NativeDeliveryOff()	{ rbridge_nativeDelivery = _was; }

	bool _was;
};

extern "C" RBridgeColumn* STDCALL rbridge_readDataSetForFilteringCompCol(size_t * colMax, bool obeyFilter)
{
	rbridge_dataSet = data_bridge->provideAndUpdateDataSet();

	//The filter and computed-column code mentions the columns it uses through encodeRScript; only
	//those are loaded, resolved to the columns and types they ask for.
	datasetWanted = ColumnEncoder::columnEncoder()->colsPlusTypesFor(filterColumnsUsed);

	NativeDeliveryOff noNative;

	return rbridge_readDataSetRequestedImpl(colMax, obeyFilter, false);
}

static RBridgeColumn*	datasetStatic = nullptr;
static int				datasetColMax = 0;

extern "C" RBridgeColumn* STDCALL rbridge_readDataSet(RBridgeColumnType* colHeaders, size_t colMax, bool obeyFilter)
{
	return rbridge_readDataSetImpl(colHeaders, colMax, obeyFilter, true);
}

///Materialize one filter-as-data column of the OWN frame: the referenced filter's logical mask
///(its row vector) aligned to the frame's delivered rows. The frame holds the slice filter's
///KEPT raw rows (compute runs) or all raw rows (filter runs), and `rowNumbers` carries exactly
///those raw row indices - 1-based, in delivery order, the very same numbers R gets as the
///frame's row names (built by the row-number loop below, both the sorted and the mask path) -
///so mask[rowNumbers[i] - 1] aligns the referenced filter's verdict with the frame's row i for
///either run kind. Same-dataset references only: a foreign filter's mask indexes ITS dataset's
///raw rows, which share no row space with this frame no matter the lengths, so that fails
///loudly (the same doctrine as the cross-slice length guardrails).
///
///Delivery as 0/1 doubles: the DataFrame converter has no logical channel (an ints column would
///arrive as a zero-level factor, on which R's & errors out), and a numeric mask keeps the
///boolean semantics of the code that references it (&, |, !, which, ifelse all coerce 0/1).
static void rbridge_materializeReservedColumn(RBridgeColumn & resultCol, const std::string & token, const std::vector<DataBridge::ReservedSliceRef> & reservedRefs, size_t frameRows, const int * rowNumbers, DataSet * frameDataSet, Workspace * workspace)
{
	resultCol.nbRows		= frameRows;
	resultCol.isScale		= true;
	resultCol.isDate		= false;
	resultCol.isDatetime	= false;
	resultCol.timezone		= nullptr;
	resultCol.doubles		= frameRows == 0 ? nullptr : static_cast<double*>(calloc(frameRows, sizeof(double)));

	if(frameRows == 0)
		return;

	//Which reference does this token name? The reserved shape can only enter a read's column
	//list through prepareSliceRunScript's rewrite, so an unmatched token is an internal
	//inconsistency - loud, never a silent empty column.
	const DataBridge::ReservedSliceRef * ref = nullptr;

	for(const auto & candidate : reservedRefs)
		if((candidate.rowNumbers ? ColumnEncoder::rowNumbersToken(candidate.dataSetId, candidate.filterId)
								: ColumnEncoder::filterVectorToken(candidate.dataSetId, candidate.filterId)) == token)
		{
			ref = &candidate;
			break;
		}

	if(!ref || !workspace || ref->rowNumbers)
		throw std::runtime_error("rbridge_readDataSet got the reserved token '" + token + "' but this run's slices do not carry that reference");

	//The mask over the referenced filter's dataset's RAW rows: the engine's live vector first
	//(resolve the filter per use - the no-caching landmine - and note the prepare pass ran
	//checkForUpdates on its dataset, which syncs EVERY filter's live mask from the db -
	//Filter::checkForUpdates -> dbLoad, named filters included - so live is at least as fresh
	//as the db here), the persisted vector (written on every Filter::setFilterVector ->
	//filterWrite) as the fallback. NB: a filter that never RAN still has a full-size stored
	//vector - its FilterValues column is created as DEFAULT 1 (keep everything), which is
	//exactly the verdict its default rFilter would produce on a first run - so "never run"
	//is NOT an error case; a mask is unavailable only when the filter id is genuinely stale
	//(e.g. the filter was deleted after the request was built). A mask shorter than its
	//dataset cannot be honored (the lagging-mask doctrine) and neither source yielding one
	//fails loudly, naming the filter.
	Filter *	refFilter		= workspace->filterById(ref->filterId);
	const size_t refDataSetRows	= refFilter && refFilter->data() ? refFilter->data()->rowCount() : 0;

	//Same-dataset only, and checked BEFORE the mask is loaded: a cross-dataset reference can
	//never succeed no matter how fresh its mask is, so its error must not be masked (pun
	//intended) by a "run the filter first" that cannot help. The mask counts the referenced
	//filter's dataset's rows, the frame indexes its own dataset's rows - different datasets
	//share no row space, whatever the lengths happen to be. (A filter that no longer resolves
	//at all stays on the mask-unavailable path below - prepare already guaranteed it existed,
	//so that is an availability problem, not a dataset mismatch.)
	if(refFilter && (!frameDataSet || !refFilter->data() || refFilter->data()->id() != frameDataSet->id()))
		throw std::runtime_error("The filter referenced as data (filter " + std::to_string(ref->filterId) + ", " + token + ") belongs to another dataset: its dataset has " + std::to_string(refDataSetRows) + " rows but this run's frame has " + std::to_string(frameRows) + " - filters can only be combined as data within the same dataset.");

	boolvec		mask;
	bool		haveMask		= false;

	if(refFilter && refFilter->filtered().size() == refDataSetRows)
	{
		mask		= refFilter->filtered();
		haveMask	= true;
	}

	if(!haveMask && refFilter)
	{
		try						{ workspace->db().filterSelect(ref->filterId, mask); }	//resizes to the filter's dataset's row count
		catch(std::exception &)	{ mask.clear(); }										//the loud error below names the filter either way

		if(refDataSetRows > 0 && mask.size() == refDataSetRows)
			haveMask = true;
	}

	if(!haveMask)
		throw std::runtime_error("The mask of filter " + std::to_string(ref->filterId) + " (referenced as data by the code, " + token + ") is not available: no full-size filter vector could be loaded for it, live or from the database (the filter id may be stale, e.g. the filter was deleted).");

	for(size_t row = 0; row < frameRows; row++)
	{
		const size_t rawRow = size_t(rowNumbers[row] - 1);	//the delivered row's raw index, 1-based in the row numbers

		if(rawRow >= mask.size())
			throw std::runtime_error("The mask of filter " + std::to_string(ref->filterId) + " does not cover raw row " + std::to_string(rawRow) + " of this run's frame (it has " + std::to_string(mask.size()) + " rows)");

		resultCol.doubles[row] = mask[rawRow] ? 1.0 : 0.0;
	}
}

static RBridgeColumn* rbridge_readDataSetImpl(RBridgeColumnType* colHeaders, size_t colMax, bool obeyFilter, bool sortedDelivery, const std::vector<DataBridge::ReservedSliceRef> & reservedRefs)
{
	if (colHeaders == nullptr)
		return nullptr;

	rbridge_dataSet = data_bridge->provideAndUpdateDataSet();

	if(rbridge_dataSet == nullptr)
		return nullptr;

	//The filter vector can lag the dataset: empty when it has not been computed/synced yet in
	//this engine, or shorter than the rows after a growth whose engine reply has not landed
	//(DataSet::setRowCount resets only the default filter's mask). That is distinct from a
	//legitimate filter that selects zero rows (a full-size, all-false vector). A lagging mask
	//cannot be honored: dataAsRDoubles/dataAsRLevels expect the mask to be rowCount-sized or
	//empty, and the row buffers are sized by filteredRowCount while the delivery would gather
	//every row beyond the mask's end. Fall back to an unfiltered read instead - which also
	//keeps the sorted delivery below consistent (deliveryRows() over all rows).
	if (obeyFilter && rbridge_dataSet->rowCount() > 0 && rbridge_dataSet->shownFilter()->filtered().size() != rbridge_dataSet->rowCount())
		obeyFilter = false;

	size_t filteredRowCount = obeyFilter ? rbridge_dataSet->shownFilter()->filteredRowCount() : rbridge_dataSet->rowCount();

	//Sorted delivery: when the filter of this read carries a row sort, the rows must reach R in
	//exactly the order the data view shows them for that filter ("a filter is a dataset view") -
	//the filter's SortedData owns that order (view and delivery share it). Without a sort nothing
	//changes: the mask path below runs exactly as it always did.
	//
	//The sorted order is only served when it has exactly the row count the buffers below are
	//sized for: deliveryRows() accepts rows *beyond the end of the mask*, so any mask/dataset
	//mismatch that somehow still reaches this point (the lagging-mask fallback above catches
	//the known case) must not run past the buffers - the bounded mask path runs instead.
	intvec sortedDeliveryOrder;
	if(sortedDelivery && rbridge_dataSet->shownFilter())
		sortedDeliveryOrder = rbridge_dataSet->shownFilter()->sortedData()->deliveryRows();

	//NOTE: this runs even when obeyFilter fell back to false above. That is the point: the view
	//shows all rows (sorted) whenever the mask is empty or lagging, so the delivery must too -
	//the size gate right below keeps the sorted order only when it matches the row count.

	const bool useSortedDelivery = !sortedDeliveryOrder.empty() && sortedDeliveryOrder.size() == filteredRowCount;

	const Columns & columns = rbridge_dataSet->columns();

	if (datasetStatic != nullptr)
		freeRBridgeColumns();

	datasetColMax = colMax;
	datasetStatic = static_cast<RBridgeColumn*>(calloc(datasetColMax + 1, sizeof(RBridgeColumn)));

	//The mask path gathers the values per accepted row in raw row order, while the sorted delivery
	//is a permutation of exactly those accepted rows: to reorder the gathered values we need each
	//raw row's position among the accepted rows.
	intvec acceptedRank;
	if(useSortedDelivery)
	{
		acceptedRank.resize(rbridge_dataSet->rowCount(), -1);

		for(size_t row = 0, accepted = 0; row < acceptedRank.size(); row++)
			if(rbridge_dataSet->shownFilter()->acceptsRow(row))
				acceptedRank[row] = int(accepted++);
	}

	// lets make some rownumbers/names for R that takes into account being filtered or not!
	datasetStatic[colMax].ints		= filteredRowCount == 0 ? nullptr : static_cast<int*>(calloc(filteredRowCount, sizeof(int)));
	datasetStatic[colMax].nbRows	= filteredRowCount;

	if(useSortedDelivery)
		for(size_t rowNo = 0; rowNo < sortedDeliveryOrder.size(); rowNo++)
			datasetStatic[colMax].ints[rowNo] = sortedDeliveryOrder[rowNo] + 1; //R needs 1-based index
	else
	{
		int filteredRow = 0;

		//If you change anything here, make sure that "label outliers" in Descriptives still works properly (including with filters)
		for(size_t i=0; i<rbridge_dataSet->rowCount() && filteredRow < datasetStatic[colMax].nbRows; i++)
			if(
				!obeyFilter ||
						(rbridge_dataSet->shownFilter()->filtered().size() > i && rbridge_dataSet->shownFilter()->filtered()[i])
			)
				datasetStatic[colMax].ints[filteredRow++] = int(i + 1); //R needs 1-based index
	}

	//std::cout << "reading " << colMax << " columns!\nRowCount: " << filteredRowCount << "" << std::endl;

	for (int colNo = 0; colNo < colMax; colNo++)
	{
		RBridgeColumnType	&	columnInfo		= colHeaders[colNo];
		RBridgeColumn		&	resultCol		= datasetStatic[colNo];
		std::string				columnName		= ColumnEncoder::decode(columnInfo.name);	//context-free table
								resultCol.name	= strdup(columnInfo.name);

		//A filter-as-data column: its reserved token names a referenced filter's logical mask,
		//not a column of this dataset (the token is deliberately outside the mint/decode
		//namespace, so a column lookup could never find it) - materialize the mask instead.
		//The delivered rows are already established above (row numbers + buffers), so the
		//materialization aligns by raw row index through them.
		if(ColumnEncoder::isRowNumbersToken(columnInfo.name))
		{
			//"Row" as data: the delivered rows' 1-based raw indices - the very numbers the
			//frame's row names carry, computed above. Self-contained: no catalog, no lookup.
			resultCol.nbRows		= filteredRowCount;
			resultCol.isScale		= true;
			resultCol.isDate		= false;
			resultCol.isDatetime	= false;
			resultCol.timezone		= nullptr;
			resultCol.doubles		= filteredRowCount == 0 ? nullptr : static_cast<double*>(calloc(filteredRowCount, sizeof(double)));

			for(size_t row = 0; row < filteredRowCount; row++)
				resultCol.doubles[row] = datasetStatic[colMax].ints[row];

			continue;
		}

		if(ColumnEncoder::isFilterVectorToken(columnInfo.name))
		{
			rbridge_materializeReservedColumn(resultCol, columnInfo.name, reservedRefs, filteredRowCount, datasetStatic[colMax].ints, rbridge_dataSet, data_bridge ? data_bridge->workspace() : nullptr);
			continue;
		}

		Column				*	column			= rbridge_dataSet->column(columnName);

		if(!column)
			throw std::runtime_error("rbridge_readDataSet gets '" + std::string(columnInfo.name) + "' but it does not name a column of the current dataset");

		columnType				colType			= column->type(),
								requestedType	= columnType(columnInfo.type);

		if (requestedType == columnType::unknown)
			requestedType = colType;

		resultCol.nbRows		= filteredRowCount;
		resultCol.dropLevels	= column->shouldDropLevels();

		//The values are gathered with the very same filter mask as the unsorted path (so the level
		//list matches byte-for-byte) and only then scattered into the delivery order.
		boolvec filterToUse;
		if(obeyFilter)
			filterToUse = rbridge_dataSet->shownFilter()->filtered();

		resultCol.isDate		= false;
		resultCol.isDatetime	= false;
		resultCol.timezone		= nullptr;

		//The doubles path serves the numeric-like requests whose values the stored doubles already
		//represent: scale (as always), currency (plain amounts - money identity does not ride the
		//values), and date/datetime requested as themselves (explicitly, or implicitly through the
		//`unknown` fallback resolving to the column's own type). The last two additionally get the
		//native R classes stamped on in jasprcpp. Any other request - a date asked of a datetime
		//column or vice versa, or of strings - would need a real conversion (the remaining cells
		//of the read-variant matrix (column type x requested variant)) and keeps the old levels path: no silent reinterpretation
		//at read time.
		const bool	doublesRequest	=	requestedType == columnType::scale
										||	(requestedType == columnType::currency && columnTypeIsNumeric(colType))
										||	(requestedType == columnType::date     && colType == columnType::date)
										||	(requestedType == columnType::datetime && colType == columnType::datetime);

		if (doublesRequest)
		{
			int rowNo = 0;

			resultCol.isScale	= true;
			resultCol.doubles	= (double*)calloc(filteredRowCount, sizeof(double));
			resultCol.isDate	= rbridge_nativeDelivery && requestedType == columnType::date;
			resultCol.isDatetime= rbridge_nativeDelivery && requestedType == columnType::datetime;
			//Only the datetime delivery consumes the timezone ("" means UTC on the R side), so
			//the plain numeric cases do not pay for the copy. The id is normalized (see
			//QColumnUtils::timeZoneIdFor): an unknown id becomes "UTC", what every desktop read
			//path resolves it to as well.
			resultCol.timezone	= resultCol.isDatetime ? strdup(QColumnUtils::timeZoneIdFor(column->timezone()).c_str()) : nullptr;

			doublevec values = column->dataAsRDoubles(filterToUse);

			//Bounded like the row numbers above: a lagging mask makes dataAsRDoubles return all rows
			//(its filter contract is size == rowCount or empty), which must not run past the buffer.
			if(useSortedDelivery && values.size() == sortedDeliveryOrder.size())
				for(size_t delivered = 0; delivered < sortedDeliveryOrder.size(); delivered++)
					resultCol.doubles[rowNo++] = values[acceptedRank[sortedDeliveryOrder[delivered]]];
			else
				for(double value : values)
				{
					if(rowNo >= filteredRowCount)
						break;

					resultCol.doubles[rowNo++] = value;
				}
		}
		else // if (requestedType != ColumnType::scale)
		{
			resultCol.isScale	= false;
			resultCol.ints		= filteredRowCount == 0 ? nullptr : static_cast<int*>(calloc(filteredRowCount, sizeof(int)));
			resultCol.isOrdinal = (requestedType == columnType::ordinal);
			
			intvec vals;
			stringvec levels = column->dataAsRLevels(vals, filterToUse);

			//Bounded like the doubles path: vals can hold more entries than the buffer was sized for
			//when the mask lags the dataset.
			if(useSortedDelivery && vals.size() == sortedDeliveryOrder.size())
				for(size_t delivered = 0; delivered < sortedDeliveryOrder.size(); delivered++)
					resultCol.ints[delivered] = vals[acceptedRank[sortedDeliveryOrder[delivered]]];
			else
				memcpy(resultCol.ints, vals.data(), std::min(vals.size(), filteredRowCount) * sizeof(int));
			
			resultCol.labels = rbridge_getLabels(levels, resultCol.nbLabels);
		}
	}

	return datasetStatic;
}

//This is straight up copied from jasprcpp, but thanks to the split between rbridge and jasprcpp this is how its gonna be...
void __freeRBridgeColumnType(RBridgeColumnType *columns, size_t colMax)
{
	for (int i = 0; i < colMax; i++)
		free(columns[i].name);

	delete[](columns);
}

static RBridgeColumn* rbridge_readDataSetRequestedImpl(size_t * colMax, bool obeyFilter, bool sortedDelivery)
{
	//Point the process-global ColumnEncoder at the shown dataset before encoding the wanted columns
	//below. rbridge_readDataSet() at the end of this function does this too, but by then the names
	//have already been encoded - against the empty fallback encoder if nothing else provided the
	//dataset first. See the invariant documented in DataBridge::provideAndUpdateDataSet().
	//
	//In a multi-dataset aware run the queued slices are handed out one read at a time: jaspBase's
	//runJaspResults calls this once per referenced dataset and we switch the engine over to that
	//dataset, its selected filter and its wanted columns before reading.
	const DataBridge::MultiDataSetSlice * slice = data_bridge ? data_bridge->takeMultiDataSetSlice() : nullptr;

	//The reserved-token references (masks, row numbers) ride the frame of their own namespace
	//(prepareSliceRunScript queues them per slice): their reserved-token columns are appended
	//to the read below, so the substituted code resolves them through this very frame.
	const std::vector<DataBridge::ReservedSliceRef> reservedRefs = slice ? slice->reservedRefs : std::vector<DataBridge::ReservedSliceRef>();

	// on a queued slice read, the wanted columns are encoded through the SLICE
	//FILTER's explicit view handle - not through whatever the process-global current encoder
	//happens to point at. The re-anchoring of currentEncoder below stays for the legacy encode
	//callbacks R fires during the read (the fallback indirection), but the slice encode here no
	//longer depends on that ordering.
	ColumnEncoder * sliceEncoder = nullptr;

	if(slice)
	{
		rbridge_dataSet = data_bridge->provideAndUpdateDataSet(slice->dataSetId);

		if(rbridge_dataSet)
		{
			Filter * filter = slice->filterId >= 0 && data_bridge->workspace() ? data_bridge->workspace()->filterById(slice->filterId) : nullptr;

			//Apply the filter recorded for this slice explicitly (and fall back to the default one):
			//the dataset may still have some other filter shown from a previous run. Only show
			//filters that exist; showFilter(name) would fabricate unknown ones (see Engine::runAnalysis).
			if(filter && filter->data() == rbridge_dataSet && rbridge_dataSet->filter(filter->name()))
			{
				rbridge_dataSet->showFilter(filter->name());
				sliceEncoder = filter->columnEncoder();			//the explicit handle of the slice's own filter
			}
			else if(rbridge_dataSet->defaultFilter())
			{
				rbridge_dataSet->showFilter(rbridge_dataSet->defaultFilter());
				sliceEncoder = rbridge_dataSet->defaultFilter()->columnEncoder();
			}

			//showFilter() ran after provideAndUpdateDataSet() re-pointed the indirection, so anchor
			//it at the slice's own view now too - same handle sliceEncoder resolves to above, kept
			//for the R-side legacy encode entries.
			if(ColumnEncoder * view = rbridge_dataSet->shownEncoder())
				ColumnEncoder::setCurrentEncoder(view);

			datasetWanted = slice->cols;
		}
	}
	else if(data_bridge)
		rbridge_dataSet = data_bridge->provideAndUpdateDataSet();

	*colMax = 0;
	RBridgeColumnType * requestedColumns = new RBridgeColumnType[datasetWanted.size() + reservedRefs.size()];

    for(const auto & nameType : datasetWanted)
    {
		ColumnEncoder * encoder = sliceEncoder ? sliceEncoder : ColumnEncoder::columnEncoder();

		//Make sure this is encodable/decodable
		if(!encoder->shouldEncode(nameType.first) && !ColumnEncoder::shouldDecode(nameType.first))
			throw std::runtime_error("rbridge_readDataSetRequested gets '" + nameType.first + "' but its not a columnname at all");

		requestedColumns[*colMax].name = strdup(encoder->encodeAll(nameType.first).c_str());
        requestedColumns[*colMax].type = int(nameType.second);

        (*colMax)++;
    }

	//The reserved-token columns come last: named by their reserved tokens (exactly what the
	//reference catalog rewrote the chains into, so the substituted code resolves them through
	//THIS frame) and materialized by rbridge_readDataSetImpl. Deliberately not encoded here:
	//they are no columns of any dataset and must stay outside the encode namespace (which is
	//also why they bypass the shouldEncode check above).
	for(const auto & reservedRef : reservedRefs)
	{
		const std::string reservedToken = reservedRef.rowNumbers
										? ColumnEncoder::rowNumbersToken(reservedRef.dataSetId, reservedRef.filterId)
										: ColumnEncoder::filterVectorToken(reservedRef.dataSetId, reservedRef.filterId);

		requestedColumns[*colMax].name = strdup(reservedToken.c_str());
		requestedColumns[*colMax].type = int(columnType::unknown);

		(*colMax)++;
	}

	//A throwing read (e.g. a filter-as-data reference that cannot be materialized) must not
	//leak the strdup'd names: free the column-type array (which also deletes the array
	//itself) on the way out, then rethrow. The pre-existing throw sites below the read shared
	//this leak; the materializer added more.
	RBridgeColumn * theData = nullptr;

	try							{ theData = rbridge_readDataSetImpl(requestedColumns, *colMax, obeyFilter, sortedDelivery, reservedRefs); }
	catch(...)					{ __freeRBridgeColumnType(requestedColumns, *colMax); throw; }

	__freeRBridgeColumnType(requestedColumns, *colMax);

	return theData;
}

extern "C" RBridgeColumn* STDCALL rbridge_readDataSetRequested(size_t * colMax, bool obeyFilter)
{
	return rbridge_readDataSetRequestedImpl(colMax, obeyFilter, true);
}

extern "C" char** STDCALL rbridge_readDataColumnNames(size_t * colMax)
{
	rbridge_dataSet = data_bridge->provideAndUpdateDataSet();

	if(!rbridge_dataSet)
	{
		*colMax = 0;
		return nullptr;
	}

	const Columns &	columns			= rbridge_dataSet->columns();
	static int		staticColMax	= 0;
	static char	**	staticResult	= nullptr;

	if (staticResult)
	{
		for (int i = 0; i < staticColMax; i++)
			free(staticResult[i]);
		free(staticResult);
	}
	staticColMax = rbridge_dataSet->columnCount();
	staticResult = (char**)calloc(staticColMax, sizeof(char*));

	int colNo = 0;
	for (const Column * column: columns)
		staticResult[colNo++] = strdup(ColumnEncoder::columnEncoder()->encode(column->name()).c_str());

	*colMax = staticColMax;
	return staticResult;
}

extern "C" RBridgeColumnDescription* STDCALL rbridge_readDataSetDescription(RBridgeColumnType* columnsType, size_t colMax)
{
	if (!columnsType)
		return nullptr;

	static size_t						lastColMax = 0;
	static RBridgeColumnDescription	*	resultCols = nullptr;

	if (resultCols != nullptr)
		freeRBridgeColumnDescription(resultCols, lastColMax);

	lastColMax				= colMax;
	resultCols				= static_cast<RBridgeColumnDescription*>(calloc(colMax, sizeof(RBridgeColumnDescription)));
	rbridge_dataSet			= data_bridge->provideAndUpdateDataSet();
	const Columns & columns	= rbridge_dataSet->columns();

	for (int colNo = 0; colNo < colMax; colNo++)
	{
		RBridgeColumnType			&	columnInfo		= columnsType[colNo];
		RBridgeColumnDescription	&	resultCol		= resultCols[colNo];
		//Context-free table decode. The old instance-rooted decode threw on a
		//miss; the table keeps unknown tokens raw, so translate that failure mode into the same
		//explicit error instead of dereferencing a null column below.
		std::string					columnName		= ColumnEncoder::decode(columnInfo.name);
										resultCol.name	= strdup(columnInfo.name);
		Column						*	column			= rbridge_dataSet->column(columnName);

		if(!column)
			throw std::runtime_error("rbridge_readDataSetDescription gets '" + std::string(columnInfo.name) + "' but it does not name a column of the current dataset");

		columnType						colType			= column->type(),
										requestedType	= columnType(columnInfo.type);

		if (requestedType == columnType::unknown)
			requestedType = colType;

		//Same resolution as rbridge_readDataSet: the empty header vector is numeric for scale and
		//currency requests, carries the native R classes for date/datetime requests of columns of
		//that type (checked before isScale in jasprcpp), and stays a labels-factor for everything
		//else (see the delivery path for the exact rule).
		const bool	doublesRequest	=	requestedType == columnType::scale
										||	(requestedType == columnType::currency && columnTypeIsNumeric(colType))
										||	(requestedType == columnType::date     && colType == columnType::date)
										||	(requestedType == columnType::datetime && colType == columnType::datetime);

		resultCol.isScale	= doublesRequest;
		resultCol.isOrdinal = requestedType == columnType::ordinal;
		resultCol.isDate	= doublesRequest && requestedType == columnType::date;
		resultCol.isDatetime= doublesRequest && requestedType == columnType::datetime;
		resultCol.timezone	= resultCol.isDatetime ? strdup(QColumnUtils::timeZoneIdFor(column->timezone()).c_str()) : nullptr;
		resultCol.labels 	= rbridge_getLabels(column->labels(), resultCol.nbLabels);
	}

	return resultCols;
}

///Sneaky variable declaration of colName! Decoding is the context-free global table.
#define JASP_COLUMN_DECODE_HERE_STORED_colName std::string colName(ColumnEncoder::decode(columnName))

extern "C" int STDCALL rbridge_getColumnType(const char * columnName)
{
	if(!ColumnEncoder::shouldDecode(columnName))
		return data_bridge->getColumnType(columnName);

	JASP_COLUMN_DECODE_HERE_STORED_colName;
	return data_bridge->getColumnType(colName);
}

///The two format accessors behind jaspGetColumnFormat(): the per-column metadata JASP keeps for
///currency (ISO 4217 code) and datetime (IANA timezone id) columns. Empty string when the column
///does not exist or the property does not apply to its type, exactly like the delivery side in
///rbridge_readDataSet keeps them unset there.
extern "C" const char * STDCALL rbridge_getColumnCurrencyCode(const char * columnName)
{
	static std::string lastCurrencyCode;

	if(!ColumnEncoder::shouldDecode(columnName))
	{
		lastCurrencyCode = data_bridge->getColumnCurrencyCode(columnName);
		return lastCurrencyCode.c_str();
	}

	JASP_COLUMN_DECODE_HERE_STORED_colName;
	lastCurrencyCode = data_bridge->getColumnCurrencyCode(colName);
	return lastCurrencyCode.c_str();
}

extern "C" const char * STDCALL rbridge_getColumnTimezone(const char * columnName)
{
	static std::string lastTimezone;

	if(!ColumnEncoder::shouldDecode(columnName))
	{
		lastTimezone = data_bridge->getColumnTimezone(columnName);
		return lastTimezone.c_str();
	}

	JASP_COLUMN_DECODE_HERE_STORED_colName;
	lastTimezone = data_bridge->getColumnTimezone(colName);
	return lastTimezone.c_str();
}

extern "C" int STDCALL rbridge_getColumnAnalysisId(const char * columnName)
{
	if(!ColumnEncoder::shouldDecode(columnName))
		return  data_bridge->getColumnAnalysisId(columnName);

	JASP_COLUMN_DECODE_HERE_STORED_colName;
	return data_bridge->getColumnAnalysisId(colName);
}


extern "C" int STDCALL rbridge_getColumnOriginalIndex(const char * columnName)
{
	if(!ColumnEncoder::shouldDecode(columnName))
		return  data_bridge->getColumnOriginalIndex(columnName);

	JASP_COLUMN_DECODE_HERE_STORED_colName;
	return data_bridge->getColumnOriginalIndex(colName);
}

extern "C" const char * STDCALL rbridge_createColumn(const char * columnName, bool computed)
{
	static std::string lastColumnName;
	lastColumnName = data_bridge->createColumn(columnName, computed);

	return lastColumnName.c_str();
}

extern "C" bool STDCALL rbridge_deleteColumn(const char * columnName)
{
	return data_bridge->deleteColumn(columnName);
}

extern "C" bool STDCALL rbridge_setColumnDataAndType(const char* columnName, const char ** nominalData, size_t length, int _columnType, bool computed)
{
	JASP_COLUMN_DECODE_HERE_STORED_colName;

	std::vector<std::string> nominals(nominalData, nominalData + length);

	return data_bridge->setColumnDataAndType(colName, nominals, columnType(_columnType), computed);
}

extern "C" bool STDCALL rbridge_setDataSetData(const char* datasetName, const char ** columnNames, const int * columnTypes, const char *** columnData, const size_t * columnLengths, size_t colCount)
{
	std::vector<std::string>							names;
	std::vector<columnType>								types;
	std::vector<std::vector<std::string>>				data;

	types.reserve(colCount);
	data.reserve(colCount);
	names.reserve(colCount);

	for(size_t i=0; i<colCount; i++)
	{
		//The R data.frame's column names are encoded (the user code was encoded before evaluation);
		//decode them back to the plain names (no type suffix) so the output dataset gets the real
		//column titles. New/user-authored names are not in the decode table, so keep them as-is.
		const std::string & colName = columnNames[i];
		names.push_back(ColumnEncoder::shouldDecode(colName)
			? ColumnEncoder::decode(colName)
			: colName);

		types.push_back(columnType(columnTypes[i]));
		data.emplace_back(columnData[i], columnData[i] + columnLengths[i]);
	}

	return data_bridge->setDataSet(datasetName, names, types, data);
}

extern "C" int	STDCALL rbridge_dataSetRowCount()
{
	return data_bridge->dataSetRowCount();
}

void rbridge_memoryCleaning()
{
	freeRBridgeColumns();
	jaspRCPP_purgeGlobalEnvironment();
}

void rbridge_clearDataSet()
{
	rbridge_dataSet = nullptr;
}

void freeRBridgeColumns()
{
	if(datasetStatic == nullptr)
		return;

	for (int i = 0; i < datasetColMax; i++)
	{
		RBridgeColumn& column = datasetStatic[i];
		free(column.name);
		free(column.timezone);
		if (column.isScale)	free(column.doubles);
		else				free(column.ints);

		if (!column.isScale)
			freeLabels(column.labels, column.nbLabels);
	}
	free(datasetStatic[datasetColMax].ints); //rownames/numbers
	free(datasetStatic);

	datasetStatic	= nullptr;
	datasetColMax	= 0;
}

void freeRBridgeColumnDescription(RBridgeColumnDescription* columns, size_t colMax)
{
	for (int i = 0; i < colMax; i++)
	{
		RBridgeColumnDescription& column = columns[i];
		free(column.name);
		free(column.timezone);
		//rbridge_readDataSetDescription always fills labels through rbridge_getLabels, isScale or
		//not, so free them unconditionally (this also fixes the leak the old isScale-only free
		//had for scale requests).
		freeLabels(column.labels, column.nbLabels);
	}
	free(columns);
}

void freeLabels(char** labels, size_t nbLabels)
{
	for (int i = 0; i < nbLabels; i++)
		free(labels[i]);
	free(labels);
}

char** rbridge_getLabels(const Labels & levels, size_t &nbLevels)
{
	char** results = nullptr;
	nbLevels = 0;
	if (levels.size() == 0)
	{
		results = (char**)calloc(1, sizeof(char*));
		results[0] = strdup(".");
	}
	else
	{
		size_t levelsNotEmpty = levels.size();
		for(const Label * label : levels)
			if(label->isEmptyValue())
				levelsNotEmpty--;
		
		results = (char**)calloc(levelsNotEmpty, sizeof(char*));
		int i = 0;
		for (const Label * level: levels)
		if(!level->isEmptyValue())
			results[i++] = strdup(level->label().c_str());
		nbLevels = i;
	}

	return results;
}

char** rbridge_getLabels(const std::vector<std::string> &levels, size_t &nbLevels)
{
	char** results = nullptr;
	nbLevels = 0;
	if (levels.size() == 0)
	{
		results = (char**)calloc(1, sizeof(char*));
		results[0] = strdup(".");
	}
	else
	{
		results = (char**)calloc(levels.size(), sizeof(char*));
		int i = 0;
		for (const std::string &level: levels)
			results[i++] = strdup(level.c_str());
		nbLevels = i;
	}

	return results;
}

std::string	rbridge_encodeColumnNamesInScript(const std::string & filterCode, ColumnEncoder * sliceEncoder)
{
	// slice-aware callers pass the run's OWN filter view (the host-bound fallback
	//namespace of the run - what its bare names mean); nullptr keeps the legacy fallback,
	//the process-global current encoder, for callers that are not aware (byte-identical to
	//the legacy behaviour). The found columns land in filterColumnsUsed either way - that set is what
	//the own data read wants.
	return (sliceEncoder ? sliceEncoder : ColumnEncoder::columnEncoder())->encodeRScript(filterCode, &filterColumnsUsed);
}

void rbridge_setupRCodeEnv(int rowCount, const std::string & dataname)
{
	static std::string setupFilterEnv;

	setupFilterEnv =	"rowcount    <- " + std::to_string(rowCount) +  ";";
	jaspRCPP_runScript(setupFilterEnv.c_str());

	rbridge_setupRCodeEnvReadData(dataname, ".readCompColDatasetToEnd()");
}

void rbridge_setupRCodeFilterEnv(int rowCount, const std::string & dataname)
{
	static std::string setupFilterEnv;

	setupFilterEnv =	"rowcount    <- " + std::to_string(rowCount) +  ";";
	jaspRCPP_runScript(setupFilterEnv.c_str());

	rbridge_setupRCodeEnvReadData(dataname, ".readFilterDatasetToEnd()");
}


void rbridge_setupRCodeEnvReadData(const std::string & dataname, const std::string & readFunction)
{
	static std::string setupFilterEnv;

	//The frame gets the jaspEncodedFrame class so that string-literal column references (data[["x"]])
	//are resolved to columns at lookup time by the [[ override (see CommonData/R/jaspEncodedFrame.R).
	setupFilterEnv =	dataname + " <- .encodedFrame(" + readFunction + ");\n"
						"attach(" + dataname + ");"																"\n"
						"options(warn=1, showWarnCalls=TRUE, showErrorCalls=TRUE, show.error.messages=TRUE);"	"\n";

	jaspRCPP_runScript(setupFilterEnv.c_str());
}

void rbridge_detachRCodeEnv(const std::string & dataname)
{
	static std::string detacher;
	detacher = "detach("+dataname+")";
	jaspRCPP_runScript(detacher.c_str());	//and afterwards we make sure it is detached to avoid superfluous messages and possible clobbering of analyses
}

bool rbridge_prepareSliceRunScript(const std::string & code, Filter * ownFilter, Workspace * workspace, const std::vector<int> & referencedFilterIds, std::string & encodedScript, std::vector<DataBridge::MultiDataSetSlice> & slices, std::string & error)
{
	// The engine-side consumption of a filter/compute run's
	//code. The desktop scanned this very text at request build (Workspace::
	//referencedFilterIdsInCode) and stamped the transient `referencedFilterIds` sidecar onto
	//the request; this function re-scans the code (one shared scanner, so the two sides cannot
	//disagree about what a reference IS), resolves every reference against the engine's own
	//workspace, rewrites each surface form into the referenced filter view's token and queues
	//the slices. The strip discipline (mirroring the last-moment placement): the
	//sidecar ids live only in this function's inputs and the queue it produces - the returned
	//`encodedScript` is what R evaluates, and it carries tokens (the sanctioned
	//provenance-in-name namespace), never the sidecar, never surface forms.
	encodedScript.clear();
	slices.clear();
	error.clear();

	if(!ownFilter || !ownFilter->data() || !workspace || !ownFilter->columnEncoder())
	{
		error = "The run has no slice context to encode its code against (own filter, dataset or encoder missing).";
		return false;
	}

	DataSet * ownDataSet	= ownFilter->data();
	const int ownFilterId	= ownFilter->id();

	//Load every sidecar-referenced dataset once BEFORE resolving: the engine workspace only
	//skeletonises datasets it has never provided (Workspace::checkForUpdates creates the
	//DataSet but the first per-dataset checkForUpdates does the actual dbLoad), so a foreign
	//dataset that no request has touched yet would make every resolution below fail with a
	//bogus unknownDataSet. Same "load every involved dataset" pass prepareMultiDataSetRun
	//does before it encodes against the slices.
	for(const int filterId : referencedFilterIds)
		if(filterId != ownFilterId)
		{
			const int refDataSetId = workspace->db().filterGetDataSetId(filterId);

			if(refDataSetId >= 0)
				if(DataSet * refDataSet = workspace->dataSetById(refDataSetId))
					refDataSet->checkForUpdates();
		}

	std::string worked = code;

	//Per referenced FOREIGN filter: the columns the code references there (name -> the
	//resolved type, type segment wins), plus the reserved tokens its frame must materialize.
	std::map<int, ColumnEncoder::colsPlusTypes> colsPerForeignFilter;
	std::map<int, std::vector<DataBridge::ReservedSliceRef>> reservedPerForeignFilter;

	//Qualified SELF-references (resolved to the run's own filter) ride the own slice: their
	//columns must be read into the own data frame even though they arrive as chains - the scan
	//rewrites them into the own view's tokens, and a token is not a name the encode pass would
	//recognize (which is exactly why the scan and the read share the catalog below).
	ColumnEncoder::colsPlusTypes ownQualifiedCols;

	//The reserved tokens the run's OWN frame must materialize: the masks the code references
	//as data (always own-dataset - the read fails loudly for cross-dataset masks) and the
	//own-dataset row numbers ("Row" as data).
	std::vector<DataBridge::ReservedSliceRef> ownReserved;

	//The reference catalog: every resolvable chain of the extended bare-name grammar, resolved
	//LIVE against this workspace (the no-caching landmine). Combined with the run's own filter
	//view (the host-bound fallback: what its bare names mean) into ONE key set - a single scan
	//now does what the qualified rewrite and the bare pass used to do separately. The boundary
	//checks make longer keys swallow their inner substrings ("Col" can never match inside
	//"DS.F.Col", the char before it is a dot), so bare names and chains coexist in one pass;
	//the own names overlay the catalog last (the own namespace is the primary one).
	const std::vector<WorkspaceChainReference> catalog = workspace->referenceChainCatalog(ownFilterId);
	std::map<std::string, const WorkspaceChainReference *> chainMeta;
	std::map<std::string, std::string> chainTokens;

	for(const WorkspaceChainReference & ref : catalog)
	{
		chainMeta[ref.chain] = &ref;
		chainTokens[ref.chain] = ref.token;
	}

	//One scan rewrites everything (own bare names, typed variants and chains alike) and
	//reports what it found; the catalog metadata turns each found chain into its slice
	//bookkeeping. The encoder merges the chains under the own namespace (own names win) and
	//reports the chain keys that lost to an own bare name, so the loop below reads those
	//matches as the own columns they are. NB: filterColumnsUsed is a static shared with the
	//legacy encode entry point - clear it here, the scan only ever adds.
	filterColumnsUsed.clear();

	std::set<std::string> foundKeys, shadowedChainKeys;
	worked = ownFilter->columnEncoder()->encodeRScriptWithChains(worked, chainTokens, &foundKeys, &shadowedChainKeys);

	for(const std::string & shadowed : shadowedChainKeys)
		chainMeta.erase(shadowed);

	for(const std::string & key : foundKeys)
	{
		const auto metaIt = chainMeta.find(key);

		if(metaIt == chainMeta.end())
		{
			//A bare own name (or its typed variant, or a whole-string reference): the own
			//read's business, exactly what the bare pass used to collect.
			filterColumnsUsed.insert(key);
			continue;
		}

		const WorkspaceChainReference & ref = *metaIt->second;
		const bool selfReference = ref.filterId == ownFilterId;

		if(!selfReference && std::find(referencedFilterIds.begin(), referencedFilterIds.end(), ref.filterId) == referencedFilterIds.end())
		{
			// the desktop owns provenance - it scanned this code at request build
			//and stamped the sidecar. A reference outside it means the request is stale (the
			//code or the workspace changed since the request was queued). Refusing to guess
			//beats silently evaluating against a slice that was never materialized.
			//Mask and row references are in the same sidecar: the desktop's scan collects
			//every resolved reference's filter id, also when it is only used as data.
			error = "The reference " + key + " resolves to filter " + std::to_string(ref.filterId)
					+ ", which this run's request did not list as a referenced slice (stale request?). Trigger the run again to refresh it.";
			return false;
		}

		//Resolve the live filter per use (the no-caching landmine).
		Filter * refFilter = workspace->filterById(ref.filterId);	//materialises named filters of reopened files

		if(!refFilter || !refFilter->data() || !refFilter->columnEncoder())
		{
			error = "The reference " + key + " resolves to filter " + std::to_string(ref.filterId) + ", which is no longer available in the engine's workspace.";
			return false;
		}

		if(ref.kind == WorkspaceChainReference::Kind::mask)
		{
			if(selfReference)
			{
				// LOUD self-reference guard, typed and ready-to-show, no crash. Two different
				//reasons share the rejection: on a FILTER run the code would read its own mask,
				//which does not exist while the filter is being computed (and the persisted vector
				//would be the PREVIOUS run's result, silently stale); on a COMPUTE/dataset run the
				//"own" filter is the run's context filter, whose mask restricted to the kept-rows
				//frame is trivially all-TRUE - useless as data either way.
				error = "The filter " + key + " cannot be used as data by this run: the code is evaluated against that filter's own slice, so its verdict on this frame is trivially TRUE (for a filter run, referencing itself would be circular).";
				return false;
			}

			//The mask rides the OWN frame (it indexes the referenced dataset's raw rows; the
			//read fails loudly for cross-dataset masks - no row space to align them in).
			ownReserved.push_back({ ref.dataSetId, ref.filterId, false });
			continue;
		}

		if(ref.kind == WorkspaceChainReference::Kind::rowNumbers)
		{
			//Row as data rides the frame of its own namespace: the own dataset's rows in the
			//own frame, a foreign slice's kept rows in that slice's frame.
			if(ref.dataSetId == ownDataSet->id())
				ownReserved.push_back({ ref.dataSetId, ref.filterId, true });
			else
				reservedPerForeignFilter[ref.filterId].push_back({ ref.dataSetId, ref.filterId, true });
			continue;
		}

		//kind == column
		if(selfReference)
			ownQualifiedCols.insert({ ref.columnName, ref.type });
		else
			colsPerForeignFilter[ref.filterId].insert({ ref.columnName, ref.type });
	}

	//The queue: one read-slice per referenced FOREIGN filter, in the sidecar's order (the
	//desktop scan deduplicated), each with the columns the code references in it - plus any
	//reserved tokens its frame must materialize (a "Row"-only reference makes a legitimate
	//columns-less slice).
	for(const int filterId : referencedFilterIds)
	{
		if(filterId == ownFilterId)
			continue;	//self-references ride the own slice; no foreign frame for them

		const auto cols = colsPerForeignFilter.find(filterId);
		const auto reserved = reservedPerForeignFilter.find(filterId);

		if(cols == colsPerForeignFilter.end() && reserved == reservedPerForeignFilter.end())
			continue;	//the sidecar names it but the code does not reference it (cannot happen on the same text; belt)

		Filter * sliceFilter = workspace->filterById(filterId);

		if(!sliceFilter || !sliceFilter->data())
		{
			//A dead slice in the sidecar: the code cannot reference it (that reference failed
			//resolution above), so skipping is safe - same doctrine as prepareMultiDataSetRun.
			Log::log() << "rbridge_prepareSliceRunScript: the referenced filter " << filterId << " does not resolve to a dataset anymore; its slice is skipped." << std::endl;
			continue;
		}

		slices.push_back({ sliceFilter->data()->id(), filterId,
							cols == colsPerForeignFilter.end() ? ColumnEncoder::colsPlusTypes() : cols->second,
							reserved == reservedPerForeignFilter.end() ? std::vector<DataBridge::ReservedSliceRef>() : reserved->second });
	}

	//The run's OWN slice, LAST: the setup read pops it, so the own data frame is encoded in
	//ownFilter's view (the output name and the data frame must share the
	//same namespace). Its wanted columns are exactly what the scan found - the same set
	//the legacy rbridge_readDataSetForFilteringCompCol built from filterColumnsUsed, typed
	//from the own dataset.
	ColumnEncoder::colsPlusTypes ownCols = ownFilter->columnEncoder()->colsPlusTypesFor(filterColumnsUsed);

	//Plus whatever the chains resolved to the run's own filter demand (see ownQualifiedCols above).
	ownCols.insert(ownQualifiedCols.begin(), ownQualifiedCols.end());

	//And the reserved tokens the OWN frame must materialize: the masks and the own-dataset
	//row numbers the code references as data (materialized by the read, see
	//rbridge_materializeReservedColumn and the row-numbers branch next to it).
	slices.push_back({ ownDataSet->id(), ownFilterId, ownCols, ownReserved });

	//The single scan already rewrote everything (bare names, typed variants, chains and the
	//deprecated quoted compat keys): encodedScript IS the worked text.
	encodedScript = worked;

	return true;
}

void rbridge_attachReferencedSlices(const std::vector<DataBridge::MultiDataSetSlice> & slices)
{
	// The new producer of slice queues for filter/compute
	//runs. `slices` (foreign slices first, the run's own last) becomes THE queue that
	//rbridge_readDataSetRequested's slice handling (unchanged) consumes one read
	//per slice; every FOREIGN slice is attached as its own frame under its slice key so the
	//foreign tokens resolve on R's search path. The OWN slice stays queued: the setup read
	//(`.readFilterDatasetToEnd()`/`.readCompColDatasetToEnd()`) pops it, which also re-points
	//the shown dataset back home after the foreign reads and anchors the legacy R-side encode
	//indirection at the own view.
	if(!data_bridge || slices.empty())
		return;

	data_bridge->setMultiDataSetQueue(slices);

	for(size_t i = 0; i + 1 < slices.size(); ++i)
	{
		const std::string frame = "slice_" + std::to_string(slices[i].filterId);

		//A previous aborted run may have left the frame attached; detach it best-effort first
		//(attach() would otherwise stack a masked version 2 of the same name). NB: the read
		//entry is called directly (it is registered in the runScript-visible rEnvironment like
		//.readCompColDatasetToEnd et al.) - .fromRCPP is a jaspBase-namespace function and NOT
		//reachable from these raw scripts.
		jaspRCPP_runScript(("try(detach('" + frame + "'), silent=TRUE); "
							+ frame + " <- .readDataSetRequestedNative(); "
							+ "attach(" + frame + ");").c_str());
	}
}

void rbridge_detachReferencedSlices(const std::vector<DataBridge::MultiDataSetSlice> & slices)
{
	if(slices.empty())
		return;

	for(size_t i = 0; i + 1 < slices.size(); ++i)
		jaspRCPP_runScript(("try(detach('slice_" + std::to_string(slices[i].filterId) + "'), silent=TRUE);").c_str());
}

std::vector<bool> rbridge_applyFilter(const std::string & filterCode, const std::string & generatedFilterCode, Filter * ownFilter, const std::vector<int> & referencedFilterIds)
{
	rbridge_dataSet = data_bridge->provideAndUpdateDataSet();

	if(rbridge_dataSet == nullptr)
		throw filterException("rbridge_dataSet == nullptr!");

	int rowCount = rbridge_dataSet->rowCount();

	if(filterCode == "*" || filterCode == "") //if * then there is no filter so everything is fine :)
		return std::vector<bool>(rowCount, true);

	static std::string errorMsg;

	// the run's slice context is the filter BEING RUN - fixes the filter
	//expression's bare-name fallback to its own dataset's filter - so the code encodes
	//through THAT filter's view, not the process-global current encoder. `ownFilter` is it;
	//the legacy fallback (nullptr) is the shown filter, which is the same filter on every
	//caller that shows it first (runFilterByName does).
	Filter * contextFilter = ownFilter ? ownFilter : rbridge_dataSet->shownFilter();

	std::string								filter64,
											prepError;
	std::vector<DataBridge::MultiDataSetSlice>	slices;

	if(!rbridge_prepareSliceRunScript(generatedFilterCode + "\n" + filterCode, contextFilter, data_bridge->workspace(), referencedFilterIds, filter64, slices, prepError))
		throw filterException(prepError.c_str());	//loud: a reference that does not resolve fails the run

	filter64 = "local({" + filter64 + "})";

	R_FunctionWhiteList::scriptIsSafe(filter64); //can throw filterExceptions

	bool * arrayPointer = nullptr;

	rbridge_attachReferencedSlices(slices);	//foreign frames attached; the own slice queued for the setup read
	rbridge_ownFrameReadError.clear();		//this run's setup read owns the flag (see the wrapped read entries)
	rbridge_setupRCodeFilterEnv(rowCount);

	//The setup read builds the own frame: if it failed (e.g. a filter-as-data reference whose
	//mask cannot be materialized), fail the run with the recorded typed message instead of
	//letting the code evaluation die on the incomplete frame with R's "object not found".
	//Detach first: a failed run must not leave its foreign frames / data attached (the same
	//cleanup the success path does below).
	if(!rbridge_ownFrameReadError.empty())
	{
		rbridge_detachReferencedSlices(slices);
		rbridge_detachRCodeEnv();
		throw filterException(rbridge_ownFrameReadError.c_str());
	}

	int arrayLength	= jaspRCPP_runFilter(filter64.c_str(), &arrayPointer);
	rbridge_detachReferencedSlices(slices);
	rbridge_detachRCodeEnv();

	if(arrayLength < 0)
	{
		errorMsg = ColumnEncoder::decodeAll(jaspRCPP_getLastErrorMsg());

		if(errorMsg == "")
			errorMsg = "Filter returned something incomprehensible, make sure you entered all columnnames *exactly* right.";

		throw filterException(errorMsg.c_str());
	}
	
	std::vector<bool> returnThis;

	

	if(arrayLength != rowCount)
	{
		std::stringstream msg;
		msg << "Filter did not return a logical vector of length " << rowCount << " as expected, instead it returned a logical vector of length " << arrayLength << std::endl;
		errorMsg = msg.str();
		throw filterException(errorMsg);
	}
	
	for(size_t i=0; i<arrayLength; i++)
		returnThis.push_back(arrayPointer[i]);
	
	jaspRCPP_freeArrayPointer(&arrayPointer);

	return returnThis;
}

std::string rbridge_evalRCodeWhiteListed(const std::string & rCode, bool setWd, Filter * ownFilter, const std::vector<int> & referencedFilterIds)
{
	rbridge_dataSet = data_bridge->provideAndUpdateDataSet();
	int rowCount	= rbridge_dataSet == nullptr ? 0 : rbridge_dataSet->rowCount();

	jaspRCPP_resetErrorMsg();

	// (design decision 6): the encode runs against an EXPLICIT slice context -
	//the caller's filter, else the shown dataset's shown filter (exactly what
	//provideAndUpdateDataSet anchored the legacy indirection at) - closing the process-global
	//side door: this path no longer READS the current encoder, whatever it points at.
	Filter * contextFilter = ownFilter ? ownFilter : (rbridge_dataSet ? rbridge_dataSet->shownFilter() : nullptr);

	std::string rCode64;

	std::vector<DataBridge::MultiDataSetSlice>	slices;

	if(contextFilter)
	{
		std::string prepared,
					prepError;

		if(!rbridge_prepareSliceRunScript(rCode, contextFilter, data_bridge->workspace(), referencedFilterIds, prepared, slices, prepError))
		{
			//Loud: an unresolvable reference fails the eval with the
			//typed message - never a silent fallback.
			jaspRCPP_setErrorMsg(prepError.c_str());
			return "The R code could not be run: " + prepError;
		}

		rCode64 = "local({" + prepared + "})";
	}
	else
		rCode64 = "local({" + rbridge_encodeColumnNamesInScript(rCode) + "})";	//no dataset at all: nothing to slice, the legacy encode (empty encoder, as before)

	try							{ R_FunctionWhiteList::scriptIsSafe(rCode64); }
	catch(filterException & e)	{ jaspRCPP_setErrorMsg(e.what()); return std::string("R code is not safe because of: ") + e.what();	}


	rbridge_attachReferencedSlices(slices);
	rbridge_setupRCodeEnv(rowCount);
	std::string result = jaspRCPP_evalRCode(rCode64.c_str(), setWd);
	rbridge_detachReferencedSlices(slices);
	jaspRCPP_runScript("detach(data)");	//and afterwards we make sure it is detached to avoid superfluous messages and possible clobbering of analyses

	jaspRCPP_setErrorMsg(ColumnEncoder::decodeAll(jaspRCPP_getLastErrorMsg()).c_str());

	return result;
}


std::string rbridge_evalRComputedColumn(const std::string &rCode, const std::string & setColumnFunc, const std::string & filterToUse, Filter * ownFilter, const std::vector<int> & referencedFilterIds)
{
	rbridge_dataSet = data_bridge->provideAndUpdateDataSet();
	
	if(!rbridge_dataSet)
		return "null"; // How would doing a computed column make any sense without data?
	
	computedColumnFilter = filterToUse == "" ? DEFAULT_FILTER_NAME : filterToUse;
	
	rbridge_dataSet->showFilter(computedColumnFilter);

	//The row count of the run's OWN slice - captured before any referenced slice is
	//materialized (those reads re-point the shown dataset; the returned boolvec must be this
	//long, rbridge.cpp's own length check is the O3 loud guardrail for row-mismatched
	//element-wise foreign references).
	int rowCount	= rbridge_dataSet->shownFilter()->filteredRowCount();

	jaspRCPP_resetErrorMsg();

	// The run's slice context is the COMPUTE FILTER - the
	//caller resolved it (`ownFilter`); the fallback is the filter just shown (the same thing).
	//The data frame R reads and the output-name encode (Engine::runComputeColumn) use this
	//same view; the process-global current encoder is no longer consulted on this path.
	Filter * contextFilter = ownFilter ? ownFilter : rbridge_dataSet->shownFilter();

	std::string								prepared,
											prepError;
	std::vector<DataBridge::MultiDataSetSlice>	slices;

	if(!rbridge_prepareSliceRunScript(rCode, contextFilter, data_bridge->workspace(), referencedFilterIds, prepared, slices, prepError))
	{
		//Loud: fail the run with the typed message, no silent fallback.
		computedColumnFilter = "";
		throw filterException(prepError.c_str());
	}

	std::string rCode64(prepared);
	
	try							{ R_FunctionWhiteList::scriptIsSafe(rCode64); }
	catch(filterException & e)	{ jaspRCPP_setErrorMsg(e.what()); computedColumnFilter = ""; return std::string("R code is not safe because of: ") + e.what();	}


	rbridge_attachReferencedSlices(slices);

	rbridge_ownFrameReadError.clear();		//this run's setup read owns the flag (see the wrapped read entries)
	rbridge_setupRCodeEnv(rowCount);

	//The setup read builds the own frame: if it failed (e.g. a filter-as-data reference whose
	//mask cannot be materialized), fail the run with the recorded typed message instead of
	//letting the code evaluation die on the incomplete frame with R's "object not found".
	//Detach first: a failed run must not leave its foreign frames / data attached (the same
	//cleanup the success path does below).
	if(!rbridge_ownFrameReadError.empty())
	{
		rbridge_detachReferencedSlices(slices);
		rbridge_detachRCodeEnv();
		computedColumnFilter = "";
		throw filterException(rbridge_ownFrameReadError.c_str());
	}

	std::string result = jaspRCPP_evalComputedColumn(rCode64.c_str(), setColumnFunc.c_str());
	rbridge_detachReferencedSlices(slices);
	jaspRCPP_runScript("detach(data)");	//a	nd afterwards we make sure it is detached to avoid superfluous messages and possible clobbering of analyses

	jaspRCPP_setErrorMsg(ColumnEncoder::decodeAll(jaspRCPP_getLastErrorMsg()).c_str());

	computedColumnFilter = "";
	
	return result;
}

std::string rbridge_evalRComputedDataSet(const std::string & rCode, const std::string & outputDataSetName, const std::string & filterToUse, Filter * ownFilter, const std::vector<int> & referencedFilterIds)
{
	rbridge_dataSet = data_bridge->provideAndUpdateDataSet();

	if(!rbridge_dataSet)
		return "null";

	computedColumnFilter = filterToUse.empty() ? DEFAULT_FILTER_NAME : filterToUse;

	rbridge_dataSet->showFilter(computedColumnFilter);

	int rowCount	= rbridge_dataSet->shownFilter()->filteredRowCount();

	jaspRCPP_resetErrorMsg();

	// The run's slice context is the INPUT filter (the
	//existing defaultInputFilterId dropdown is that anchor); the caller resolved it. Same
	//explicit-handle discipline as the computed-column path above.
	Filter * contextFilter = ownFilter ? ownFilter : rbridge_dataSet->shownFilter();

	std::string								prepared,
											prepError;
	std::vector<DataBridge::MultiDataSetSlice>	slices;

	if(!rbridge_prepareSliceRunScript(rCode, contextFilter, data_bridge->workspace(), referencedFilterIds, prepared, slices, prepError))
	{
		//Loud: fail the run with the typed message, no silent fallback.
		computedColumnFilter = "";
		throw filterException(prepError.c_str());
	}

	std::string rCode64(prepared);

	try							{ R_FunctionWhiteList::scriptIsSafe(rCode64); }
	catch(filterException & e)	{ jaspRCPP_setErrorMsg(e.what()); computedColumnFilter = ""; return std::string("R code is not safe because of: ") + e.what();	}

	rbridge_attachReferencedSlices(slices);

	rbridge_ownFrameReadError.clear();		//this run's setup read owns the flag (see the wrapped read entries)
	rbridge_setupRCodeEnv(rowCount);

	//The setup read builds the own frame: if it failed (e.g. a filter-as-data reference whose
	//mask cannot be materialized), fail the run with the recorded typed message instead of
	//letting the code evaluation die on the incomplete frame with R's "object not found".
	//Detach first: a failed run must not leave its foreign frames / data attached (the same
	//cleanup the success path does below).
	if(!rbridge_ownFrameReadError.empty())
	{
		rbridge_detachReferencedSlices(slices);
		rbridge_detachRCodeEnv();
		computedColumnFilter = "";
		throw filterException(rbridge_ownFrameReadError.c_str());
	}

	//The user code is expected to produce a data.frame (kept in .jaspResult), which is then written
	//into the output (computed) dataset by name. The name is user-editable, so escape it for use inside
	//a single-quoted R string to avoid breaking the generated code on ' \ or newlines.
	std::string escapedName = outputDataSetName;
	{
		std::string out;
		out.reserve(escapedName.size());
		for (char c : escapedName)
		{
			switch (c)
			{
			case '\\':	out += "\\\\";	break;
			case '\'':	out += "\\'";	break;
			case '\n':	out += "\\n";	break;
			case '\r':	out += "\\r";	break;
			case '\t':	out += "\\t";	break;
			default:	out += c;		break;
			}
		}
		escapedName = out;
	}
	//Wrap in toString() because .setDataSet returns an R logical, and
	//jaspRCPP_parseEvalStringReturn only returns a string result (else "null").
	std::string setDataSetCode = "toString(.setDataSet('" + escapedName + "', .jaspResult))";
	std::string result = jaspRCPP_evalComputedDataSet(rCode64.c_str(), setDataSetCode.c_str());
	rbridge_detachReferencedSlices(slices);
	jaspRCPP_runScript("detach(data)");	//afterwards we make sure it is detached to avoid superfluous messages and possible clobbering of analyses

	jaspRCPP_setErrorMsg(ColumnEncoder::decodeAll(jaspRCPP_getLastErrorMsg()).c_str());

	computedColumnFilter = "";

	return result;
}

//Isn't used anywhere at the moment but is meant to be called from jaspRCPP that is why const char * instead of std::string
bool rbridge_rCodeSafe(const char * rCode)
{
	std::string rCode64("local({" +rbridge_encodeColumnNamesInScript(rCode) + "})");

	try							{ R_FunctionWhiteList::scriptIsSafe(rCode64); }
	catch(filterException & e)	{ return false;	}

	return true;
}

void rbridge_setLANG(const std::string & lang)
{
	jaspRCPP_evalRCode(("Sys.setenv(LANG='" + lang + "');\nSys.setenv(LANGUAGE='" + lang + "');\nprint(Sys.getlocale());").c_str(), false);
}

extern "C" const char *	 STDCALL rbridge_system(const char * cmd)
{
	static std::string storage;

	storage = _system(cmd);

	return storage.c_str();
}

extern "C" void STDCALL rbridge_moduleLibraryFixer(const char * moduleLibrary)
{
	_moduleLibraryFixer(moduleLibrary);
}

extern "C" const char ** STDCALL rbridge_allColumnNames(size_t & numCols, bool encoded)
{
	static std::vector<std::string> cols;
	static const char **			names = nullptr;
	
	if(names)	free(names);
	
	cols	= encoded ? ColumnEncoder::columnNamesEncoded() : ColumnEncoder::columnNames();
	numCols	= cols.size();
	names	= static_cast<const char **>(malloc(sizeof(char*) * cols.size()));
	
	for(size_t i=0; i<numCols; i++)
		names[i] = cols[i].c_str();
	
	return names;
}


extern "C" const char * STDCALL rbridge_computedColumnFilterIs()
{
	return computedColumnFilter.c_str();
}
