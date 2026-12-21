# This will build the CommonData library
#
# On Linux,
#   - We need to link to the `librt.so`, and for some reason, CMake cannot find it
#     easily, so, Libraries module tries to find it and provides it to CommonData here.
#   - Since we are not using Conan, I link to the libjsoncpp, using the PkgConfig variables
#
#
list(APPEND CMAKE_MESSAGE_CONTEXT CommonData)

make_includable(internalDbDefinition.sql  internalDbDefinition.h)
make_includable(createIndexes.sql		  createIndexes.h)

make_includable(../Engine/jaspBase/R/distributionSamplers.R				jaspBase_distributionSamplers.h)
make_includable(../Engine/jaspBase/R/friendlyConstructorFunctions.R		jaspBase_friendlyConstructorFunctions.h)
make_includable(../Engine/jaspBase/R/transformFunctions.R				jaspBase_transformFunctions.h)
make_includable(../Engine/jaspBase/R/transformBoxCox.R					jaspBase_transformBoxCox.h)
make_includable(../Engine/jaspBase/R/transformJohnson.R					jaspBase_transformJohnson.h)
make_includable(../Engine/jaspBase/R/transformYeoJohnson.R				jaspBase_transformYeoJohnson.h)
make_includable(../Engine/jaspBase/R/transformPower.R					jaspBase_transformPower.h)
make_includable(../Engine/jaspBase/R/columnFormula.R					jaspBase_columnFormula.h)

make_includable(R/jaspEncodedFrame.R									jaspEncodedFrame.h)
make_includable(R/batchAnalysis.R										batchAnalysis.h)


# enumerated explicitly; add new files by hand (no more globbing)
set(HEADER_FILES
	"archivereader.h"
	"base64.h"
	"batchAnalysis.h"
	"column.h"
	"columnrefclassifier.h"
	"columnutils.h"
	"createIndexes.h"
	"databaseconnectioninfo.h"
	"databaseinterface.h"
	"databridge.h"
	"dataenums.h"
	"dataset.h"
	"datasetbasenode.h"
	"datasetrecipes.h"
	"datasetsyncer.h"
	"datasettablemodel.h"
	"emptyvalues.h"
	"filter.h"
	"filtereddata.h"
	"internalDbDefinition.h"
	"ipcchannel.h"
	"jaspBase_columnFormula.h"
	"jaspBase_distributionSamplers.h"
	"jaspBase_friendlyConstructorFunctions.h"
	"jaspBase_transformBoxCox.h"
	"jaspBase_transformFunctions.h"
	"jaspBase_transformJohnson.h"
	"jaspBase_transformPower.h"
	"jaspBase_transformYeoJohnson.h"
	"jaspEncodedFrame.h"
	"jsonutilities.h"
	"label.h"
	"labelfiltergenerator.h"
	"qutils.h"
	"rbridge.h"
	"recipeparamsmodel.h"
	"rowsorter.h"
	"scriptconstructormodel.h"
	"scriptconstructorregistry.h"
	"scriptnode.h"
	"simplecrypt.h"
	"sorteddata.h"
	"undostack.h"
	"variableinfo.h"
	"varinfomodelproxy.h"
	"workspace.h"
)

# enumerated explicitly; add new files by hand (no more globbing)
set(SOURCE_FILES
	"archivereader.cpp"
	"column.cpp"
	"columnrefclassifier.cpp"
	"columnutils.cpp"
	"databaseconnectioninfo.cpp"
	"databaseinterface.cpp"
	"databridge.cpp"
	"dataenums.cpp"
	"dataset.cpp"
	"datasetbasenode.cpp"
	"datasetrecipes.cpp"
	"datasetsyncer.cpp"
	"datasettablemodel.cpp"
	"emptyvalues.cpp"
	"filter.cpp"
	"filtereddata.cpp"
	"ipcchannel.cpp"
	"jsonutilities.cpp"
	"label.cpp"
	"labelfiltergenerator.cpp"
	"qutils.cpp"
	"rbridge.cpp"
	"recipeparamsmodel.cpp"
	"rowsorter.cpp"
	"scriptconstructormodel.cpp"
	"scriptconstructorregistry.cpp"
	"scriptnode.cpp"
	"scriptnodeenums.cpp"
	"simplecrypt.cpp"
	"sorteddata.cpp"
	"undostack.cpp"
	"variableinfo.cpp"
	"varinfomodelproxy.cpp"
	"workspace.cpp"
)

# enumerated explicitly; add new files by hand (no more globbing)
set(SQL_FILES
	"createIndexes.sql"
	"internalDbDefinition.sql"
)

# these globs never matched anything: CommonData/jaspBase does not exist, jaspBase lives in Engine/jaspBase
set(JASPRESULTS_HEADER_FILES)
set(JASPRESULTS_SOURCE_FILES)

# this target is not compiled and only exists so that the sources and headers of jaspResults show up in the project and can be opened with Ctrl+k
add_custom_target(jaspResults ALL SOURCES ${JASPRESULTS_SOURCE_FILES} ${JASPRESULTS_HEADER_FILES})


add_library(CommonData STATIC ${SOURCE_FILES} ${HEADER_FILES} ${SQL_FILES})

#add_dependencies(CommonData R-Interface)

target_include_directories(
	CommonData
	PUBLIC # JASP
	${PROJECT_SOURCE_DIR}/R-Interface
	${PROJECT_SOURCE_DIR}/Common
	# R
	${R_INCLUDE_PATH}
	${R_HOME_PATH}/include
	${RCPP_PATH}/include
	${Boost_INCLUDE_DIRS}
	PRIVATE
	SQLite3::SQLite3
	)

target_link_libraries(
    CommonData
    PUBLIC
	Qt::Core
	Qt::Gui
    Qt::Qml
    Qt::Sql
    Qt::Quick
    LibArchive::LibArchive
    SQLite3::SQLite3
	PRIVATE
	$<$<PLATFORM_ID:Windows>:${_LIB_R_INTERFACE_STATIC_DLL_A}>
	$<$<NOT:$<PLATFORM_ID:Windows>>:R-Interface>

)
if(MSVC)
  target_compile_options(CommonData PRIVATE /EHsc)
endif()
target_compile_definitions(
  CommonData
  PUBLIC 
  $<$<BOOL:${JASP_PRINT_ENGINE_MESSAGES}>:PRINT_ENGINE_MESSAGES>
  BUILDING_JASP_ENGINE R_HOME=${R_HOME_PATH}
  $<$<BOOL:${JASP_TIMER_USED}>:PROFILE_JASP>
  JSONCPP_NO_LOCALE_SUPPORT	
  JASP_USES_QT_HERE
)

if(APPLE OR WINDOWS)
  target_compile_definitions(CommonData PUBLIC BOOST_INTERPROCESS_SHARED_DIR_FUNC)
endif()

if(WINDOWS)
  target_compile_definitions(
    CommonData
    PUBLIC BOOST_INTERPROCESS_BOOTSTAMP_IS_SESSION_MANAGER_BASED
           BOOST_WINDOWS
           NOMINMAX
           WIN32_LEAN_AND_MEAN)
endif()

if(IWYU_EXECUTABLE AND RUN_IWYU)
  set_target_properties(CommonData PROPERTIES CXX_INCLUDE_WHAT_YOU_USE
                                          ${IWYU_EXECUTABLE})
endif()

list(POP_BACK CMAKE_MESSAGE_CONTEXT)
