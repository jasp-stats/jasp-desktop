# Configures and builds JASP executable.
#
# Notes:
#   - There are way too many Qt libraries are linked, some are not necessary; however,
#     this is because `qtdeployqt` is not doing a great job at collecting and deploying
#     all the necessary libraries. So, if I don't include some of those, the deployment
#     process fails to create a proper package!
#   - We can either add the resources using the `.qrc` files, or ask CMake to
#     build them for us based on the directory that they are in. This can be
#     simplified with some GLOBing, then we can just create a new files, and
#     don't worry about keeping the `.qrc` files up-to-date. Alternatively, we can
#     maintain the QRC files and add them like this.
#
#     set(RESOURCE_FILES
#         html/html.qrc
#         resources/icons.qrc
#         resources/resources.qrc
#         qml.qrc)
#
list(APPEND CMAKE_MESSAGE_CONTEXT Desktop)

if(APPLE)
  configure_file(${CMAKE_SOURCE_DIR}/Tools/macOS/Info.plist.in
                 ${CMAKE_BINARY_DIR}/Info.plist)
endif()

configure_file(${CMAKE_CURRENT_LIST_DIR}/gui/githubpat.h.in
               ${CMAKE_CURRENT_LIST_DIR}/gui/githubpat.h)
message(STATUS "githubpat.h is successfully generated...")

set(MD_FOLDER "${CMAKE_CURRENT_LIST_DIR}/resources/help")
set(ALLHELP_FOLDER "${CMAKE_CURRENT_LIST_DIR}/utilities")
include(HelpGenerator)

# Header files, enumerated explicitly (add new files by hand).
set(HEADER_FILES
	"ai/agentstatetracker.h"
	"ai/aiBridge.h"
	"analysis/analyses.h"
	"analysis/analysis.h"
	"auth/apitokenprovider.h"
	"auth/browsertokenprovider.h"
	"auth/encryptedsettingsstore.h"
	"auth/secretvault.h"
	"auth/tokenprovider.h"
	"autostatreport/autostatreportmanager.h"
	"batchresult.h"
	"communitydefs.h"
	"data/asyncloader.h"
	"data/asyncloaderthread.h"
	"data/columnmodel.h"
	"data/columnsmodel.h"
	"data/datasetloader.h"
	"data/datasetpackage.h"
	"data/expanddataproxymodel.h"
	"data/exporters/dataexporter.h"
	"data/exporters/exporter.h"
	"data/exporters/jaspexporter.h"
	"data/exporters/resultexporter.h"
	"data/fileevent.h"
	"data/fileeventrouter.h"
	"data/fileeventstatus.h"
	"data/filtermodel.h"
	"data/importers/csv/csv.h"
	"data/importers/csv/csvimportcolumn.h"
	"data/importers/csv/csvparser.h"
	"data/importers/csvimporter.h"
	"data/importers/database/clickhousesqldriver.h"
	"data/importers/database/databaseimportcolumn.h"
	"data/importers/databaseimporter.h"
	"data/importers/excel/excel.h"
	"data/importers/excel/excelimportcolumn.h"
	"data/importers/excelimporter.h"
	"data/importers/importcolumn.h"
	"data/importers/importdataset.h"
	"data/importers/importer.h"
	"data/importers/jaspimporter.h"
	"data/importers/minitab/minitabimportcolumn.h"
	"data/importers/minitab/mwx.h"
	"data/importers/minitabimporter.h"
	"data/importers/minitabold/minitaboldimportcolumn.h"
	"data/importers/ods/odsimportcolumn.h"
	"data/importers/ods/odsimportdataset.h"
	"data/importers/ods/odssheetcell.h"
	"data/importers/ods/odstypes.h"
	"data/importers/ods/odsxmlcontentshandler.h"
	"data/importers/ods/odsxmlhandler.h"
	"data/importers/ods/odsxmlmanifesthandler.h"
	"data/importers/odsimporter.h"
	"data/importers/rdata/rdataimportcolumn.h"
	"data/importers/rdata/rdataimportdataset.h"
	"data/importers/rdataimporter.h"
	"data/importers/readstat/readstat_custom_io.h"
	"data/importers/readstat/readstat_io_unistd.h"
	"data/importers/readstat/readstat_windows_helper.h"
	"data/importers/readstat/readstatimportcolumn.h"
	"data/importers/readstat/readstatimportdataset.h"
	"data/importers/readstatimporter.h"
	"data/jaspencrypt.h"
	"data/jaspencryptiondata.h"
	"data/workspacemodel.h"
	"engine/enginerepresentation.h"
	"engine/enginesync.h"
	"engine/rscriptstore.h"
	"exporttype.h"
	"gui/aboutmodel.h"
	"gui/aiconfigmodel.h"
	"gui/aipersonamodel.h"
	"gui/encryptionsettingsmodel.h"
	"gui/githubpat.h"
	"gui/jaspConfiguration/configtype.h"
	"gui/jaspConfiguration/jaspconfiguration.h"
	"gui/jaspConfiguration/jaspconfigurationparser.h"
	"gui/jaspConfiguration/jaspconfigurationtomlparser.h"
	"gui/jaspConfiguration/parserlibs/toml.h"
	"gui/jaspversionchecker.h"
	"gui/pdfdefinition.h"
	"gui/preferencesmodel.h"
	"mainwindow.h"
	"modules/dynamicmodules.h"
	"modules/installedmodules.h"
	"modules/menumodel.h"
	"modules/modulelibrary.h"
	"modules/ribbonbutton.h"
	"modules/ribbonmodel.h"
	"modules/ribbonmodelfiltered.h"
	"modules/ribbonmodeluncommon.h"
	"osf/onlinedataconnection.h"
	"osf/onlinedatamanager.h"
	"osf/onlinedatanode.h"
	"osf/onlinedatanodeosf.h"
	"osf/onlinenode.h"
	"osf/onlineusernode.h"
	"osf/onlineusernodeosf.h"
	"osf/osfnam.h"
	"parsedarguments.h"
	"qquick/datasetview.h"
	"qquick/rcommander.h"
	"qquick/scriptconstructorview.h"
	"qquick/scriptnodeitem.h"
	"results/ploteditoraxismodel.h"
	"results/ploteditormodel.h"
	"results/ploteditorreferencelines.h"
	"results/resultmenuentry.h"
	"results/resultmenumodel.h"
	"results/resultsjsinterface.h"
	"resultstesting/compareresults.h"
	"resultstesting/resultscomparetable.h"
	"rpc/jasprpcdispatcher.h"
	"rpc/jasprpcserver.h"
	"rpc/rpcschema.h"
	"utilities/allhelp.h"
	"utilities/application.h"
	"utilities/codepageswindows.h"
	"utilities/csvpreviewmodel.h"
	"utilities/currencytable.h"
	"utilities/enginesandbox.h"
	"utilities/helpmodel.h"
	"utilities/imgschemehandler.h"
	"utilities/languagemodel.h"
	"utilities/linuxsandboxmanager.h"
	"utilities/macsandboxmanager.h"
	"utilities/personaschemehandler.h"
	"utilities/plotschemehandler.h"
	"utilities/processhelper.h"
	"utilities/qmlgcrescan.h"
	"utilities/reporter.h"
	"utilities/schemehandlerutils.h"
	"utilities/settings.h"
	"utilities/wincontainermanager.h"
	"widgets/filemenu/actionbuttons.h"
	"widgets/filemenu/autosavefilelistmodel.h"
	"widgets/filemenu/autosavefilesystem.h"
	"widgets/filemenu/autosaves.h"
	"widgets/filemenu/batchfilemenu.h"
	"widgets/filemenu/batchinputsmodel.h"
	"widgets/filemenu/computer.h"
	"widgets/filemenu/computerfilesystem.h"
	"widgets/filemenu/computerlistmodel.h"
	"widgets/filemenu/currentdatafile.h"
	"widgets/filemenu/currentfilefilesystem.h"
	"widgets/filemenu/currentfilelistmodel.h"
	"widgets/filemenu/databasefilemenu.h"
	"widgets/filemenu/datalibrary.h"
	"widgets/filemenu/datalibrarybreadcrumbsmodel.h"
	"widgets/filemenu/datalibraryfilesystem.h"
	"widgets/filemenu/datalibrarylistmodel.h"
	"widgets/filemenu/filemenu.h"
	"widgets/filemenu/filemenubasiclistmodel.h"
	"widgets/filemenu/filemenulistitem.h"
	"widgets/filemenu/filemenuobject.h"
	"widgets/filemenu/filesystem.h"
	"widgets/filemenu/filesystementry.h"
	"widgets/filemenu/osf.h"
	"widgets/filemenu/osfbreadcrumbslistmodel.h"
	"widgets/filemenu/osffilesystem.h"
	"widgets/filemenu/osflistmodel.h"
	"widgets/filemenu/recentfiles.h"
	"widgets/filemenu/recentfilesfilesystem.h"
	"widgets/filemenu/recentfileslistmodel.h"
	"widgets/filemenu/resourcebuttons.h"
	"widgets/filemenu/resourcebuttonsvisible.h"
)

# Source files, enumerated explicitly (add new files by hand). main.cpp and container_permission_checker/main.cpp are intentionally not part of the library sources.
set(SOURCE_FILES
	"ai/agentstatetracker.cpp"
	"ai/aiBridge.cpp"
	"analysis/analyses.cpp"
	"analysis/analysis.cpp"
	"auth/apitokenprovider.cpp"
	"auth/browsertokenprovider.cpp"
	"auth/encryptedsettingsstore.cpp"
	"auth/secretvault.cpp"
	"autostatreport/autostatreportmanager.cpp"
	"data/asyncloader.cpp"
	"data/asyncloaderthread.cpp"
	"data/columnmodel.cpp"
	"data/columnsmodel.cpp"
	"data/datasetloader.cpp"
	"data/datasetpackage.cpp"
	"data/expanddataproxymodel.cpp"
	"data/exporters/dataexporter.cpp"
	"data/exporters/exporter.cpp"
	"data/exporters/jaspexporter.cpp"
	"data/exporters/resultexporter.cpp"
	"data/fileevent.cpp"
	"data/fileeventrouter.cpp"
	"data/fileeventstatus.cpp"
	"data/filtermodel.cpp"
	"data/importers/csv/csv.cpp"
	"data/importers/csv/csvimportcolumn.cpp"
	"data/importers/csv/csvparser.cpp"
	"data/importers/csvimporter.cpp"
	"data/importers/database/clickhousesqldriver.cpp"
	"data/importers/database/databaseimportcolumn.cpp"
	"data/importers/databaseimporter.cpp"
	"data/importers/excel/excel.cpp"
	"data/importers/excel/excelimportcolumn.cpp"
	"data/importers/excelimporter.cpp"
	"data/importers/importcolumn.cpp"
	"data/importers/importdataset.cpp"
	"data/importers/importer.cpp"
	"data/importers/jaspimporter.cpp"
	"data/importers/minitab/minitabimportcolumn.cpp"
	"data/importers/minitab/mwx.cpp"
	"data/importers/minitabimporter.cpp"
	"data/importers/minitabold/minitaboldimportcolumn.cpp"
	"data/importers/minitaboldimporter.cpp"
	"data/importers/ods/odsimportcolumn.cpp"
	"data/importers/ods/odsimportdataset.cpp"
	"data/importers/ods/odssheetcell.cpp"
	"data/importers/ods/odstypes.cpp"
	"data/importers/ods/odsxmlcontentshandler.cpp"
	"data/importers/ods/odsxmlhandler.cpp"
	"data/importers/ods/odsxmlmanifesthandler.cpp"
	"data/importers/odsimporter.cpp"
	"data/importers/rdata/rdataimportcolumn.cpp"
	"data/importers/rdata/rdataimportdataset.cpp"
	"data/importers/rdataimporter.cpp"
	"data/importers/readstat/readstat_custom_io.cpp"
	"data/importers/readstat/readstatimportcolumn.cpp"
	"data/importers/readstat/readstatimportdataset.cpp"
	"data/importers/readstatimporter.cpp"
	"data/jaspencrypt.cpp"
	"data/jaspencryptiondata.cpp"
	"data/workspacemodel.cpp"
	"engine/enginerepresentation.cpp"
	"engine/enginesync.cpp"
	"exporttype.cpp"
	"gui/aboutmodel.cpp"
	"gui/aiconfigmodel.cpp"
	"gui/aipersonamodel.cpp"
	"gui/encryptionsettingsmodel.cpp"
	"gui/jaspConfiguration/configtype.cpp"
	"gui/jaspConfiguration/jaspconfiguration.cpp"
	"gui/jaspConfiguration/jaspconfigurationparser.cpp"
	"gui/jaspConfiguration/jaspconfigurationtomlparser.cpp"
	"gui/jaspversionchecker.cpp"
	"gui/pdfdefinition.cpp"
	"gui/preferencesmodel.cpp"
	"mainwindow.cpp"
	"modules/dynamicmodules.cpp"
	"modules/installedmodules.cpp"
	"modules/menumodel.cpp"
	"modules/modulelibrary.cpp"
	"modules/ribbonbutton.cpp"
	"modules/ribbonmodel.cpp"
	"modules/ribbonmodelfiltered.cpp"
	"modules/ribbonmodeluncommon.cpp"
	"osf/onlinedataconnection.cpp"
	"osf/onlinedatamanager.cpp"
	"osf/onlinedatanode.cpp"
	"osf/onlinedatanodeosf.cpp"
	"osf/onlinenode.cpp"
	"osf/onlineusernode.cpp"
	"osf/onlineusernodeosf.cpp"
	"osf/osfnam.cpp"
	"parsedarguments.cpp"
	"qquick/datasetview.cpp"
	"qquick/rcommander.cpp"
	"qquick/scriptconstructorview.cpp"
	"qquick/scriptnodeitem.cpp"
	"results/ploteditoraxismodel.cpp"
	"results/ploteditormodel.cpp"
	"results/ploteditorreferencelines.cpp"
	"results/resultmenuentry.cpp"
	"results/resultmenumodel.cpp"
	"results/resultsjsinterface.cpp"
	"resultstesting/compareresults.cpp"
	"resultstesting/resultscomparetable.cpp"
	"rpc/jasprpcdispatcher.cpp"
	"rpc/jasprpcserver.cpp"
	"rpc/rpcschema.cpp"
	"utilities/allhelp.cpp"
	"utilities/application.cpp"
	"utilities/codepageswindows.cpp"
	"utilities/csvpreviewmodel.cpp"
	"utilities/currencytable.cpp"
	"utilities/enginesandbox.cpp"
	"utilities/helpmodel.cpp"
	"utilities/imgschemehandler.cpp"
	"utilities/languagemodel.cpp"
	"utilities/linuxsandboxmanager.cpp"
	"utilities/macsandboxmanager.cpp"
	"utilities/personaschemehandler.cpp"
	"utilities/plotschemehandler.cpp"
	"utilities/processhelper.cpp"
	"utilities/qmlgcrescan.cpp"
	"utilities/reporter.cpp"
	"utilities/settings.cpp"
	"utilities/wincontainermanager.cpp"
	"widgets/filemenu/actionbuttons.cpp"
	"widgets/filemenu/autosavefilelistmodel.cpp"
	"widgets/filemenu/autosavefilesystem.cpp"
	"widgets/filemenu/autosaves.cpp"
	"widgets/filemenu/batchfilemenu.cpp"
	"widgets/filemenu/batchinputsmodel.cpp"
	"widgets/filemenu/computer.cpp"
	"widgets/filemenu/computerfilesystem.cpp"
	"widgets/filemenu/computerlistmodel.cpp"
	"widgets/filemenu/currentdatafile.cpp"
	"widgets/filemenu/currentfilefilesystem.cpp"
	"widgets/filemenu/currentfilelistmodel.cpp"
	"widgets/filemenu/databasefilemenu.cpp"
	"widgets/filemenu/datalibrary.cpp"
	"widgets/filemenu/datalibrarybreadcrumbsmodel.cpp"
	"widgets/filemenu/datalibraryfilesystem.cpp"
	"widgets/filemenu/datalibrarylistmodel.cpp"
	"widgets/filemenu/filemenu.cpp"
	"widgets/filemenu/filemenubasiclistmodel.cpp"
	"widgets/filemenu/filemenuobject.cpp"
	"widgets/filemenu/filesystem.cpp"
	"widgets/filemenu/osf.cpp"
	"widgets/filemenu/osfbreadcrumbslistmodel.cpp"
	"widgets/filemenu/osffilesystem.cpp"
	"widgets/filemenu/osflistmodel.cpp"
	"widgets/filemenu/recentfiles.cpp"
	"widgets/filemenu/recentfilesfilesystem.cpp"
	"widgets/filemenu/recentfileslistmodel.cpp"
	"widgets/filemenu/resourcebuttons.cpp"
	"widgets/filemenu/resourcebuttonsvisible.cpp"
)

# Bundle resources, enumerated explicitly (add new files by hand); absolute form because they live outside Desktop/ and are passed straight into qt_add_executable().
set(BUNDLE_RESOURCES
	"${CMAKE_SOURCE_DIR}/Resources/Data Sets/Big 5 (Dolan, Oort, Stoel & Wicherts, 2009).csv"
	"${CMAKE_SOURCE_DIR}/Resources/Data Sets/Bugs (Ryan, Wilde & Crist, 2013).csv"
	"${CMAKE_SOURCE_DIR}/Resources/Data Sets/Data Library/Books/Field - Discovering Statistics/license.txt"
	"${CMAKE_SOURCE_DIR}/Resources/Data Sets/Data Library/Books/Moore, McCabe, & Craig - Introduction to the Practice of Statistics/license.txt"
	"${CMAKE_SOURCE_DIR}/Resources/Data Sets/DataLibrary.qml"
	"${CMAKE_SOURCE_DIR}/Resources/Data Sets/Kitchen Rolls.csv"
	"${CMAKE_SOURCE_DIR}/Resources/Data Sets/Political Democracy (Bollen, 1989).csv"
	"${CMAKE_SOURCE_DIR}/Resources/Data Sets/Tooth Growth.csv"
	"${CMAKE_SOURCE_DIR}/Resources/Data Sets/debug.csv"
	"${CMAKE_SOURCE_DIR}/Resources/Help/darkTheme.css"
	"${CMAKE_SOURCE_DIR}/Resources/Help/filemenu/SqlServerConnectionExample.png"
	"${CMAKE_SOURCE_DIR}/Resources/Help/filemenu/SqliteImport.png"
	"${CMAKE_SOURCE_DIR}/Resources/Help/filemenu/SqliteImported.png"
	"${CMAKE_SOURCE_DIR}/Resources/Help/goric/restriktorSyntax.md"
	"${CMAKE_SOURCE_DIR}/Resources/Help/index.html"
	"${CMAKE_SOURCE_DIR}/Resources/Help/index.md"
	"${CMAKE_SOURCE_DIR}/Resources/Help/lightTheme.css"
	"${CMAKE_SOURCE_DIR}/Resources/Help/marked-hljs-ext.js"
	"${CMAKE_SOURCE_DIR}/Resources/Help/other/ComputedColumnHeight.gif"
	"${CMAKE_SOURCE_DIR}/Resources/Help/other/ComputedColumnHeightCategoryDragNDrop.gif"
	"${CMAKE_SOURCE_DIR}/Resources/Help/other/ComputedColumnPopularVote.gif"
	"${CMAKE_SOURCE_DIR}/Resources/Help/other/CreatingComputedColumn.gif"
	"${CMAKE_SOURCE_DIR}/Resources/Help/other/FilteringAgeConditional.gif"
	"${CMAKE_SOURCE_DIR}/Resources/Help/other/FilteringExtraConditional.gif"
	"${CMAKE_SOURCE_DIR}/Resources/Help/other/FilteringMajorOccAndAge.gif"
	"${CMAKE_SOURCE_DIR}/Resources/Help/other/FilteringParticipant.gif"
	"${CMAKE_SOURCE_DIR}/Resources/Help/other/FilteringSex.gif"
	"${CMAKE_SOURCE_DIR}/Resources/Help/other/FilteringStandardDeviation.gif"
	"${CMAKE_SOURCE_DIR}/Resources/Help/other/help.css"
	"${CMAKE_SOURCE_DIR}/Resources/JASP_Capabilities.json"
	"${CMAKE_SOURCE_DIR}/Resources/JASP_RPC.json"
	"${CMAKE_SOURCE_DIR}/Resources/OSF/img/file_extension_jasp.png"
	"${CMAKE_SOURCE_DIR}/Resources/PersonaImages/Alfred.png"
	"${CMAKE_SOURCE_DIR}/Resources/PersonaImages/Evelyn.png"
	"${CMAKE_SOURCE_DIR}/Resources/PersonaImages/Socrates.png"
	"${CMAKE_SOURCE_DIR}/Resources/PersonaImages/jaspAI.png"
	"${CMAKE_SOURCE_DIR}/Resources/PersonaImages/userPersona1.png"
	"${CMAKE_SOURCE_DIR}/Resources/PersonaImages/userPersona2.png"
	"${CMAKE_SOURCE_DIR}/Resources/PersonaImages/userPersona3.png"
	"${CMAKE_SOURCE_DIR}/Resources/PersonaImages/userPersona4.png"
	"${CMAKE_SOURCE_DIR}/Resources/PersonaImages/userPersona5.png"
	"${CMAKE_SOURCE_DIR}/Resources/PersonaImages/userPersona6.png"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-ar.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-bo.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-de.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-eo.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-es.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-eu.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-fa.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-fr.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-gl.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-hu.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-id.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-it.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-ja.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-mk.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-nl.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-pl.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-pt.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-pt_BR.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-ru.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-sr.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-ta.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-tr.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-zh_Hans.qm"
	"${CMAKE_SOURCE_DIR}/Resources/Translations/jaspDesktop-zh_Hant.qm"
	"${CMAKE_SOURCE_DIR}/Resources/autostatreport/jaspAnova/Anova.R"
	"${CMAKE_SOURCE_DIR}/Resources/autostatreport/jaspRegression/Correlation.R"
	"${CMAKE_SOURCE_DIR}/Resources/autostatreport/jaspRegression/CorrelationBayesian.R"
	"${CMAKE_SOURCE_DIR}/Resources/autostatreport/jaspRegression/RegressionLinear.R"
	"${CMAKE_SOURCE_DIR}/Resources/autostatreport/jaspRegression/RegressionLinearBayesian.R"
	"${CMAKE_SOURCE_DIR}/Resources/autostatreport/jaspTTests/TTestBayesianIndependentSamples.R"
	"${CMAKE_SOURCE_DIR}/Resources/autostatreport/jaspTTests/TTestIndependentSamples.R"
	"${CMAKE_SOURCE_DIR}/Resources/defaultPersonas.json"
	"${CMAKE_SOURCE_DIR}/Resources/defaultProviders.json"
	"${CMAKE_SOURCE_DIR}/Resources/report/ReportForm.qml"
	"${CMAKE_SOURCE_DIR}/Resources/report/help.md"
)

# The embedded executable icon must follow the PRO flag, otherwise the
# enterprise build carries the community logo in the taskbar (the loose
# icon.ico next to the executable is already swapped by Install.cmake —
# this covers the resource compiled into JASP.exe itself).
if(PRO)
  set(JASP_ICON_RC icon-pro.rc)
else()
  set(JASP_ICON_RC icon.rc)
endif()

qt_add_library(
  JASPDesktopLib
  STATIC
  ${SOURCE_FILES}
  ${HEADER_FILES}
)

qt_add_executable(
  JASP
  ${SYSTEM_TYPE}
  ${BUNDLE_RESOURCES}
  ${CMAKE_SOURCE_DIR}/Desktop/main.cpp
  $<$<PLATFORM_ID:Windows>:${CMAKE_CURRENT_LIST_DIR}/${JASP_ICON_RC}>
  $<$<PLATFORM_ID:Darwin>:${_R_Framework}>
  $<$<PLATFORM_ID:Windows>:${CMAKE_SOURCE_DIR}/Desktop/JASP.exe.manifest>
)

set(
    QML_IMPORT_PATH
	"${PROJECT_SOURCE_DIR}/Desktop/components" 
	"${PROJECT_SOURCE_DIR}/QMLComponents/components"
    CACHE
    PATH
	"Path used to locate QML modules by Qt Creator"
    FORCE
)


if(IWYU_EXECUTABLE AND RUN_IWYU)
  set_target_properties(JASP PROPERTIES CXX_INCLUDE_WHAT_YOU_USE
                                        ${IWYU_EXECUTABLE})
endif()


add_custom_command(
  TARGET JASP
  POST_BUILD
  WORKING_DIRECTORY ${CMAKE_SOURCE_DIR}
  COMMAND ${CMAKE_COMMAND} -E copy_directory Resources/
          ${CMAKE_BINARY_DIR}/Resources
  BYPRODUCTS ${CMAKE_BINARY_DIR}/Resources
  COMMENT "------ Updating the Resources")

add_dependencies(JASP JASPEngine JASPDesktopLib)

if(WINDOWS)
  # this little program checks for file permissions
  message(STATUS "We will build the windows app container permission checker")
  add_executable(ContainerFilePermissionChecker "${CMAKE_CURRENT_LIST_DIR}/container_permission_checker/main.cpp")
  add_dependencies(JASP ContainerFilePermissionChecker)

  set_target_properties(JASP PROPERTIES OUTPUT_NAME "JASPDesktop") # https://github.com/jasp-stats/jasp-issues/issues/1030
endif()

if(INSTALL_R_MODULES AND NOT FLATPAK_USED)
  add_dependencies(JASP Modules)
  if(NOT LINUX)
    add_dependencies(JASPDesktopLib jags)
  endif()
endif()

if(LOCAL_MODULES_BUILD)
  add_dependencies(JASP ModulesBuild)
endif()

if(APPLE)
  add_dependencies(JASPDesktopLib readstat)
endif()

target_include_directories(
    JASPDesktopLib
    PUBLIC
    ${CMAKE_CURRENT_LIST_DIR}
    ${PROJECT_SOURCE_DIR}/Common
    ${PROJECT_SOURCE_DIR}/CommonData
    ${PROJECT_SOURCE_DIR}/QMLComponents
    ${LIBREADSTAT_INCLUDE_DIRS}
    ${LIBRDATA_INCLUDE_DIRS}
    # JSONCPP
    $<$<PLATFORM_ID:Linux>:${_PKGCONFIG_LIB_JSONCPP_INCLUDEDIR}>
    $<$<BOOL:${FLATPAK_USED}>:/app/include/QtWebEngineQuick>
    $<$<BOOL:${FLATPAK_USED}>:/app/include/QtWebEngineCore>
    ${LIBFREEXL_INCLUDE_DIRS}
    ${libsodium_INCLUDE_DIR}
)

target_include_directories(
    JASP
    PUBLIC
    JASPDesktopLib
)

target_link_libraries(
    JASPDesktopLib
	PUBLIC
  	QMLComponentsplugin
    CommonData
    Common
    $<$<PLATFORM_ID:Darwin>:compression>
    Qt::Core
    Qt::Gui
    Qt::OpenGL
    Qt::Widgets
    Qt::Qml
    Qt::WebEngineQuick
    Qt::WebChannel
    Qt::WebChannelQuick
    Qt::Svg
    Qt::Network
    Qt::NetworkAuth
    Qt6::HttpServer
	#? Qt::PrintSupport
    Qt::Xml
    Qt::Sql
    Qt::Quick
    Qt::QuickPrivate
    Qt::QuickLayouts
    Qt::QuickControls2
    Qt::QuickControls2Impl
    Qt::QuickTemplates2Private
    Qt::QuickWidgets
    Qt::QuickTemplates2
    Qt::DBus
    Qt::QmlWorkerScript
    Qt::LabsFolderListModel
    # System
    ZLIB::ZLIB
    Iconv::Iconv
    OpenSSL::SSL
    OpenSSL::Crypto
    # FreeXL
    ${LIBFREEXL_LIBRARIES}
    ${libsodium_LIBRARIES}
    $<$<NOT:$<BOOL:${LINUX}>>:freexl::freexl>
    # ReadStat -----------------------------------
    ${LIBREADSTAT_LIBRARIES}
    # Rtools's ReadStat
    $<$<PLATFORM_ID:Windows>:${RTOOLS_LIBREADSTAT_DLL_A}>
    # librdata -----------------------------------
    ${LIBRDATA_LIBRARIES}
    $<$<PLATFORM_ID:Windows>:${RTOOLS_LIBRDATA_DLL_A}>
    $<$<PLATFORM_ID:Darwin>:librdata::librdata>
    # mtw-ffi (MinitabOldImporter) ----------------
    mtw_ffi
    # JSONCPP
         #$<$<PLATFORM_ID:Linux>:${_PKGCONFIG_LIB_JSONCPP_LIBRARIES}>
         #$<$<PLATFORM_ID:Linux>:${_PKGCONFIG_LIB_JSONCPP_LINK_LIBRARIES}>
    # R-Framework --------------------------------
    $<$<PLATFORM_ID:Darwin>:${_R_Framework}>
)

target_link_libraries(JASPDesktopLib PRIVATE Qt::QmlPrivate) #Only qmlgcrescan.cpp uses Qt's private QML API
target_link_libraries(JASPDesktopLib PRIVATE Qt6::QuickEffectsPrivate) #Only scriptnodeitem's type chooser uses the effects shadow (RectangularShadow)

target_link_libraries(
    JASP
	PUBLIC
    JASPDesktopLib
  )

if(WINDOWS)
  # AppContainer profile/SID/ACL/JobObject APIs in Desktop/utilities/wincontainermanager.cpp
  target_link_libraries(JASPDesktopLib PRIVATE userenv advapi32)
endif()

if(APPLE)
  # Keychain backend in Desktop/auth/secretvault.cpp (SecItemAdd et al.)
  target_link_libraries(JASPDesktopLib PUBLIC "-framework Security")
  # Managed preferences (MDM) in Desktop/utilities/settings.cpp (CFPreferencesAppValueIsForced et al.)
  target_link_libraries(JASPDesktopLib PUBLIC "-framework CoreFoundation")
endif()

if(APPLE)
  # Re-sign the freshly linked JASP binary with a stable identity so the
  # Keychain (SecretVault) recognises it across rebuilds — the linker's ad-hoc
  # signature changes on every build, re-prompting for the login password.
  # SignJasp.cmake resolves the best available identity at build time and
  # falls back to ad-hoc when none is available, so this never breaks a build.
  add_custom_command(TARGET JASP POST_BUILD
    COMMAND ${CMAKE_COMMAND}
            -DFILE=$<TARGET_FILE:JASP>
            -DIDENTITY=${APPLE_CODESIGN_IDENTITY}
            -P ${CMAKE_SOURCE_DIR}/Tools/CMake/SignJasp.cmake
    VERBATIM
    COMMENT "------ Signing JASP")

  # POST_BUILD only runs when the target relinks — a binary last signed by an
  # environment without the identity (CI, a sandboxed terminal) keeps its
  # ad-hoc signature through every subsequent no-op build. This always-run
  # target re-signs on every default ("all") build, so a machine that does
  # hold the identity repairs a stale ad-hoc signature on the first build.
  add_custom_target(JaspResign ALL
    DEPENDS JASP
    COMMAND ${CMAKE_COMMAND}
            -DFILE=$<TARGET_FILE:JASP>
            -DIDENTITY=${APPLE_CODESIGN_IDENTITY}
            -P ${CMAKE_SOURCE_DIR}/Tools/CMake/SignJasp.cmake
    VERBATIM
    COMMENT "------ Signing JASP (always)")
endif()

target_compile_definitions(JASPDesktopLib PUBLIC JASP_USES_QT_HERE)
target_compile_definitions(JASP           PUBLIC JASP_USES_QT_HERE)

if(INTERACTIVE_PLOTS)
target_compile_definitions(JASPDesktopLib PUBLIC INTERACTIVE_PLOTS)
target_compile_definitions(JASP           PUBLIC INTERACTIVE_PLOTS)
endif()

# Test hooks (e.g. the ScriptTrashItem debug counters) change class layout, so the define must
# be identical for JASPDesktopLib itself and every consumer: set it PUBLIC here (only when
# tests are built) rather than on individual test executables.
if(BUILD_TESTS)
target_compile_definitions(JASPDesktopLib PUBLIC JASP_TESTHOOKS)
endif()

if(NOT WINDOWS)
  target_compile_options(JASPDesktopLib PUBLIC -Wno-deprecated-declarations)
  target_compile_options(JASP           PUBLIC -Wno-deprecated-declarations)

  target_link_libraries(
    JASPDesktopLib
	PUBLIC
    # When using Conan, we need to provide the static libraries directly, for some reason!
    ${Iconv_LIBRARY_LIST})
endif()

if(LINUX)
  if(LINUX_LOCAL_BUILD)
    target_compile_definitions(JASPDesktopLib PUBLIC LINUX_LOCAL_BUILD)
  endif()

  if(FLATPAK_USED)
    target_compile_definitions(JASPDesktopLib PUBLIC FLATPAK_USED)
  endif()
endif()

# HTML resources enumerated explicitly (was file(GLOB_RECURSE) over html/*); add new files by hand
set(HTML_RESOURCE_FILES
	"${CMAKE_CURRENT_LIST_DIR}/html/chat.html"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/bootstrap.min.css"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/darkTheme-jasp.css"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/etch.css"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/highlight-default.min.css"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/animated-overlay.gif"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/darkTheme/arrowsmalldownbtn.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/darkTheme/closer.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/darkTheme/collapse.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/darkTheme/empty-plot.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/darkTheme/expand.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/darkTheme/menu-indicator.svg"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/darkTheme/resizer.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/darkTheme/running-large.gif"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/darkTheme/running.gif"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/darkTheme/waiting-large.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/darkTheme/waiting.gif"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/darkTheme/waiting.svg"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/editor_icons.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/lightTheme/arrowsmalldownbtn.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/lightTheme/closer.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/lightTheme/collapse.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/lightTheme/empty-plot.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/lightTheme/expand.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/lightTheme/menu-indicator.svg"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/lightTheme/resizer.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/lightTheme/running-large.gif"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/lightTheme/running.gif"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/lightTheme/waiting-large.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/lightTheme/waiting.gif"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/lightTheme/waiting.svg"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/ui-bg_flat_0_aaaaaa_40x100.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/ui-bg_flat_75_ffffff_40x100.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/ui-bg_glass_55_fbf9ee_1x400.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/ui-bg_glass_65_ffffff_1x400.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/ui-bg_glass_75_dadada_1x400.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/ui-bg_glass_75_e6e6e6_1x400.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/ui-bg_glass_95_fef1ec_1x400.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/ui-bg_highlight-soft_75_cccccc_1x100.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/ui-icons_444444_256x240.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/ui-icons_555555_256x240.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/ui-icons_777620_256x240.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/ui-icons_777777_256x240.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/ui-icons_cc0000_256x240.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/images/ui-icons_ffffff_256x240.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/jasp.css"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/jquery-ui-1.13.2.custom.css"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/lightTheme-jasp.css"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/printing.css"
	"${CMAKE_CURRENT_LIST_DIR}/html/css/quill.snow.css"
	"${CMAKE_CURRENT_LIST_DIR}/html/img/jasp-logo-black.svg"
	"${CMAKE_CURRENT_LIST_DIR}/html/img/jasp-logo.svg"
	"${CMAKE_CURRENT_LIST_DIR}/html/img/jasp-wave-down-blue-120-squat.svg"
	"${CMAKE_CURRENT_LIST_DIR}/html/img/jasp-wave-down-blue-120.svg"
	"${CMAKE_CURRENT_LIST_DIR}/html/img/jasp-wave-down-blue-150.svg"
	"${CMAKE_CURRENT_LIST_DIR}/html/img/jasp-wave-up-green-100.svg"
	"${CMAKE_CURRENT_LIST_DIR}/html/img/jasp-wave-up-green-120.svg"
	"${CMAKE_CURRENT_LIST_DIR}/html/img/round-information.svg"
	"${CMAKE_CURRENT_LIST_DIR}/html/img/snow.gif"
	"${CMAKE_CURRENT_LIST_DIR}/html/img/triangle-exclamation.svg"
	"${CMAKE_CURRENT_LIST_DIR}/html/img/ul-orange-dot.png"
	"${CMAKE_CURRENT_LIST_DIR}/html/index-jasp.html"
	"${CMAKE_CURRENT_LIST_DIR}/html/index.html"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/analyses.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/analysis.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/backbone-1.5.0.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/chat-bridge.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/chat-themes.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/collection.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/column.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/crosstalk-1.2.1/css/crosstalk.min.css"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/crosstalk-1.2.1/js/crosstalk.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/crosstalk-1.2.1/js/crosstalk.js.map"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/crosstalk-1.2.1/js/crosstalk.min.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/crosstalk-1.2.1/js/crosstalk.min.js.map"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/crosstalk-1.2.1/scss/crosstalk.scss"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/deepChat.bundle.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/etch.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/highlight-r.min.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/highlight.min.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/htmlNode.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/htmltools-fill-0.5.8.1/fill.css"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/htmlwidgets-1.6.4/htmlwidgets.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/image.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/jaspA11y.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/jaspNotes.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/jaspwidgets.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/jquery-3.5.1/jquery.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/jquery-3.5.1/jquery.min.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/jquery-3.5.1/jquery.min.map"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/jquery-3.7.0.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/jquery-ui-1.13.2.custom.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/main.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/marked.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/mathjax-config.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/mathjax-tex-svg-full.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/md_table_enhance.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/md_text.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/mrkdwn.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/object.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly-binding-4.10.4/plotly.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly-htmlwidgets-css-2.11.1/plotly-htmlwidgets.css"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly-main-2.11.1/plotly-latest.min.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/colourpicker/LICENSE"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/colourpicker/colourpicker.min.css"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/colourpicker/colourpicker.min.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/mathjax/cdn.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/LICENSE"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/af.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/am.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/ar-dz.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/ar-eg.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/ar.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/az.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/bg.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/bs.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/ca.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/cs.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/cy.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/da.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/de-ch.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/de.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/el.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/eo.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/es-ar.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/es-pe.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/es.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/et.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/eu.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/fa.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/fi.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/fo.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/fr-ch.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/fr.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/gl.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/gu.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/he.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/hi-in.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/hr.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/hu.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/hy.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/id.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/is.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/it.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/ja.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/ka.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/km.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/ko.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/lt.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/lv.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/me-me.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/me.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/mk.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/ml.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/ms.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/mt.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/nl-be.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/nl.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/no.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/pa.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/pl.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/pt-br.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/pt-pt.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/rm.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/ro.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/ru.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/sk.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/sl.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/sq.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/sr-sr.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/sr.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/sv.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/sw.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/ta.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/th.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/tr.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/tt.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/uk.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/ur.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/vi.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/zh-cn.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/zh-hk.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/locales/zh-tw.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/plotly-htmlwidgets.css"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/plotlyjs/plotly-latest.min.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/selectize/selectize.bootstrap3.css"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/selectize/selectize.min.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/setprototypeof/LICENSE"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/setprototypeof/setprototypeof.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/typedarray/LICENSE"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/lib/typedarray/typedarray.min.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/plotly0/plotly.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/quill-blot-formatter.min.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/quill.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/qwebchannel.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/reportNode.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/table.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/typedarray-0.1/typedarray.min.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/underscore-min.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/utils-test.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/js/utils.js"
	"${CMAKE_CURRENT_LIST_DIR}/html/readme.txt"
	"${CMAKE_CURRENT_LIST_DIR}/html/test.html"
	)
qt_add_resources(
  JASPDesktopLib
  "html"
  PREFIX
  "/html"
  BASE
  "${CMAKE_CURRENT_LIST_DIR}/html"
  FILES
  ${HTML_RESOURCE_FILES})

# Translation flag images enumerated explicitly (was file(GLOB_RECURSE) over translations/*.png); add new files by hand
set(TRANSLATION_RESOURCE_FILES
	"${CMAKE_CURRENT_LIST_DIR}/translations/images/flag_en.png"
	"${CMAKE_CURRENT_LIST_DIR}/translations/images/flag_fr.png"
	"${CMAKE_CURRENT_LIST_DIR}/translations/images/flag_ge.png"
	"${CMAKE_CURRENT_LIST_DIR}/translations/images/flag_nl.png"
	)
qt_add_resources(
  JASPDesktopLib
  "translations"
  PREFIX
  "/translations"
  BASE
  "${CMAKE_CURRENT_LIST_DIR}/translations"
  FILES
  ${TRANSLATION_RESOURCE_FILES})

# QML component files enumerated explicitly (was file(GLOB_RECURSE) over components/*); add new files by hand
set(QML_RESOURCE_FILES
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Style/ToolTip.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Style/qmldir"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Theme/DarkTheme.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Theme/Theme.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Theme/qmldir"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/AboutWindow.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/AnalysisFormExpander.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/AnalysisForms.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/ChatWindow.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/ColumnBasicInfo.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/CommunityWindow.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/ComputeColumnWindow.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/ContactWindow.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/CreateComputeColumnDialog.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/CsvPreview.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/CustomMenu.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/DataPanel.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/DataSetTabButton.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/DataSetWindow.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/DataTableView.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/DataTableViewColumnHeader.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/DataTableViewColumnHeaderComputedColumnInfo.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/DataTableViewEdit.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/DataTableViewFind.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/DataTableViewItem.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/DataTableViewRowHeader.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/EncryptionSettingsWindow.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/EnginesWindow.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/ErrorMessage.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/AutoSaves.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/Batch.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/BreadCrumbs.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/Computer.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/CurrentFile.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/DataLibrary.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/DataLibraryBreadCrumbs.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/Database.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/FileList.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/FileMenu.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/ListItem.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/MenuHeader.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/OSF.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/OSFLogin.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/PrefsAI.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/PrefsAdvanced.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/PrefsData.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/PrefsGroupRect.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/PrefsLanguage.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/PrefsMissingValues.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/PrefsResults.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/PrefsScrollView.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/PrefsTextInput.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/PrefsUI.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FileMenu/RecentFiles.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FilterWindow.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/FilterWindowTabButton.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/HelpWindow.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/ImageInverter.frag"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/ImageInverter.frag.qsb"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/ImageInverter.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/ImageInverter.vert"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/ImageInverter.vert.qsb"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/JASPDataView.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/JASPMouseAreaToolTipped.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/JASPSplitHandle.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/LabelEditorWindow.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/LoadingIndicator.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/MainPage.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/MainWindow.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/MessageBox.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/ModuleInstaller.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/ModulesMenu.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/PlotEditor/PlotEditTabHead.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/PlotEditor/PlotEditingAxis.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/PlotEditor/PlotEditingReferenceLines.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/PlotEditor/PlotEditor.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/ProgressBarHolder.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/RCommanderWindow.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/ResizeDataDialog.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/Ribbon/MenuArrowButton.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/Ribbon/RibbonBar.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/Ribbon/RibbonButton.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/Ribbon/Ribbons.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/SaveDiscardCancelDialog.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/SpinBox.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/Supporters.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/Tutorial.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/UIScaleNotifier.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/VariablesWindow.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/WavyWindow.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/WelcomePage.qml"
	"${CMAKE_CURRENT_LIST_DIR}/components/JASP/Widgets/qmldir"
	)
qt_add_resources(
  JASPDesktopLib
  "widgetsandtheme"
  PREFIX
  "/"
  BASE
  ${CMAKE_CURRENT_LIST_DIR}
  FILES
  ${QML_RESOURCE_FILES})

# and some random stuff
set(RESOURCES_RESOURCE_FILES
    "resources/fonts/FiraCode-Retina.ttf" "resources/fonts/FreeSans.ttf")

qt_add_resources(
  JASPDesktopLib
  "resources"
  PREFIX
  "/"
  BASE
  "${CMAKE_CURRENT_LIST_DIR}/resources"
  FILES
  ${RESOURCES_RESOURCE_FILES})

list(POP_BACK CMAKE_MESSAGE_CONTEXT)
