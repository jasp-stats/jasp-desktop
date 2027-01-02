if(BUILD_TESTS)

find_package(Qt6 REQUIRED COMPONENTS Test QuickTest Qml Core)

qt_add_executable(JASPTestBatchResult testbatchresult.cpp)
target_link_libraries(JASPTestBatchResult PRIVATE JASPDesktopLib Qt::Test)
qt_add_executable(JASPTestBatchInputsModel testbatchinputsmodel.cpp)
target_link_libraries(JASPTestBatchInputsModel PRIVATE JASPDesktopLib Qt::Test)
qt_add_executable(JASPTestSandbox testsandbox.cpp)
target_link_libraries(JASPTestSandbox PRIVATE JASPDesktopLib Qt::Test)

qt_add_executable(
  JASPTest
  ${SYSTEM_TYPE}
  testall.h
  testall.cpp
  numbersinlocales.h
  $<$<PLATFORM_ID:Darwin>:${_R_Framework}>
  $<$<PLATFORM_ID:Windows>:${CMAKE_SOURCE_DIR}/Desktop/JASP.exe.manifest>
  testinfo.h
)

if(MSVC)
  target_compile_options(JASPTest PRIVATE /bigobj) # testall.cpp is too large otherwise (error C1128)
endif()

qt_add_executable(
  JASPTestDebugData
  ${SYSTEM_TYPE}
  $<$<PLATFORM_ID:Darwin>:${_R_Framework}>
  $<$<PLATFORM_ID:Windows>:${CMAKE_SOURCE_DIR}/Desktop/JASP.exe.manifest>
  testdebugdata.h testdebugdata.cpp
)

qt_add_executable(
  JASPTestEditing
  ${SYSTEM_TYPE}
  $<$<PLATFORM_ID:Darwin>:${_R_Framework}>
  $<$<PLATFORM_ID:Windows>:${CMAKE_SOURCE_DIR}/Desktop/JASP.exe.manifest>
  testediting.h testediting.cpp
)

qt_add_executable(
  JASPTestEngine
  ${SYSTEM_TYPE}
  $<$<PLATFORM_ID:Darwin>:${_R_Framework}>
  $<$<PLATFORM_ID:Windows>:${CMAKE_SOURCE_DIR}/Desktop/JASP.exe.manifest>
  testengine.h testengine.cpp
)

qt_add_executable(
  JASPTestEngineImages
  ${SYSTEM_TYPE}
  $<$<PLATFORM_ID:Darwin>:${_R_Framework}>
  $<$<PLATFORM_ID:Windows>:${CMAKE_SOURCE_DIR}/Desktop/JASP.exe.manifest>
  testengineimages.h testengineimages.cpp
)

qt_add_executable(
  JASPQuickTest
  ${SYSTEM_TYPE}
  testqml.h
  testqml.cpp
  $<$<PLATFORM_ID:Darwin>:${_R_Framework}>
  $<$<PLATFORM_ID:Windows>:${CMAKE_SOURCE_DIR}/Desktop/JASP.exe.manifest>
)

qt_add_executable(
  JASPTestCsvPrev
  ${SYSTEM_TYPE}
  testcsvpreviewmodel.h
  testcsvpreviewmodel.cpp
  numbersinlocales.h
  $<$<PLATFORM_ID:Darwin>:${_R_Framework}>
  $<$<PLATFORM_ID:Windows>:${CMAKE_SOURCE_DIR}/Desktop/JASP.exe.manifest>
)

qt_add_executable(
  JASPTestColumnEncoderContext
  ${SYSTEM_TYPE}
  testcolumnencodercontext.h
  testcolumnencodercontext.cpp
  $<$<PLATFORM_ID:Darwin>:${_R_Framework}>
  $<$<PLATFORM_ID:Windows>:${CMAKE_SOURCE_DIR}/Desktop/JASP.exe.manifest>
)

qt_add_executable(
  JASPTestDbMigration
  ${SYSTEM_TYPE}
  testdatabasemigration.h
  testdatabasemigration.cpp
  $<$<PLATFORM_ID:Darwin>:${_R_Framework}>
  $<$<PLATFORM_ID:Windows>:${CMAKE_SOURCE_DIR}/Desktop/JASP.exe.manifest>
)


qt_add_executable(
  JASPTestParsedArgs
  ${SYSTEM_TYPE}
  testparsedarguments.h
  testparsedarguments.cpp
  $<$<PLATFORM_ID:Darwin>:${_R_Framework}>
  $<$<PLATFORM_ID:Windows>:${CMAKE_SOURCE_DIR}/Desktop/JASP.exe.manifest>
)

qt_add_executable(
  JASPTestJsonDiff
  ${SYSTEM_TYPE}
  testjsondiff.h
  testjsondiff.cpp
  $<$<PLATFORM_ID:Darwin>:${_R_Framework}>
  $<$<PLATFORM_ID:Windows>:${CMAKE_SOURCE_DIR}/Desktop/JASP.exe.manifest>
)

add_dependencies(JASPTest           JASPDesktopLib)
add_dependencies(JASPTestDebugData  JASPDesktopLib)
add_dependencies(JASPTestEditing    JASPDesktopLib)
add_dependencies(JASPTestEngine     JASPDesktopLib)
add_dependencies(JASPTestEngineImages JASPDesktopLib)
add_dependencies(JASPQuickTest      JASPDesktopLib)
add_dependencies(JASPTestCsvPrev    JASPDesktopLib)
add_dependencies(JASPTestDbMigration JASPDesktopLib)
add_dependencies(JASPTestColumnEncoderContext Common)
add_dependencies(JASPTestParsedArgs   JASPDesktopLib)
add_dependencies(JASPTestJsonDiff     JASPDesktopLib)

target_include_directories(
  JASPTest
  PUBLIC
  JASPDesktopLib
)

target_include_directories(
  JASPTestDebugData
  PUBLIC
  JASPDesktopLib

  PRIVATE
  Qt6::Core
)

target_include_directories(
  JASPTestEditing
  PUBLIC
  JASPDesktopLib
)

target_include_directories(
  JASPTestEngine
  PUBLIC
  JASPDesktopLib
)

target_include_directories(
  JASPTestEngineImages
  PUBLIC
  JASPDesktopLib
)

target_include_directories(
  JASPQuickTest
  PUBLIC
  JASPDesktopLib
)

target_include_directories(
  JASPTestCsvPrev
  PUBLIC
  JASPDesktopLib
)

target_include_directories(
  JASPTestDbMigration
  PUBLIC
  JASPDesktopLib
)

target_include_directories(
  JASPTestColumnEncoderContext
  PUBLIC
  ${PROJECT_SOURCE_DIR}/Common
)

target_include_directories(
  JASPTestParsedArgs
  PUBLIC
  JASPDesktopLib
)

target_link_libraries(
  JASPTest
  PUBLIC
  JASPDesktopLib
  Qt::Test

  PRIVATE
  Qt6::Core
)

target_link_libraries(
  JASPTestDebugData
  PUBLIC
  JASPDesktopLib
  Qt::Test

  PRIVATE
  Qt6::Core
)

target_link_libraries(
  JASPTestEditing
  PUBLIC
  JASPDesktopLib
  Qt::Test
)

target_link_libraries(
  JASPQuickTest
  PUBLIC
  JASPDesktopLib
  Qt::QuickTest

  PRIVATE
  Qt6::Core
  Qt6::Qml

  Qt::WebEngineQuick
  Qt::WebChannel
  Qt::WebChannelQuick
)

target_link_libraries(
  JASPTestEngine
  PUBLIC
  JASPDesktopLib
  Qt::Test
)

target_link_libraries(
  JASPTestEngineImages
  PUBLIC
  JASPDesktopLib
  Qt::Test
)

target_link_libraries(
  JASPTestCsvPrev
  PUBLIC
  JASPDesktopLib
  Qt::Test
)

target_link_libraries(
  JASPTestDbMigration
  PUBLIC
  JASPDesktopLib
  Qt::Test
)

target_link_libraries(
  JASPTestColumnEncoderContext
  PUBLIC
  Common
  Qt::Test
)

target_link_libraries(
  JASPTestParsedArgs
  PUBLIC
  JASPDesktopLib
  Qt::Test

  PRIVATE
  Qt6::Core
)

target_link_libraries(
  JASPTestJsonDiff
  PUBLIC
  JASPDesktopLib
  Qt::Test
)

target_compile_definitions(
  JASPTest
  PUBLIC TESTLIBRARY_DIR=${CMAKE_SOURCE_DIR}/Tests/TestLibrary
  PRIVATE JASP_TESTHOOKS
)

target_compile_definitions(
  JASPTestDebugData
  PUBLIC TESTLIBRARY_DIR=${CMAKE_SOURCE_DIR}/Tests/TestLibrary
)

target_compile_definitions(
  JASPTestEditing
  PUBLIC TESTLIBRARY_DIR=${CMAKE_SOURCE_DIR}/Tests/TestLibrary
)

target_compile_definitions(
  JASPTestEngine
  PUBLIC TESTLIBRARY_DIR=${CMAKE_SOURCE_DIR}/Tests/TestLibrary
)

target_compile_definitions(
  JASPTestEngineImages
  PUBLIC TESTLIBRARY_DIR=${CMAKE_SOURCE_DIR}/Tests/TestLibrary
)

target_compile_definitions(
  JASPTestCsvPrev
  PUBLIC TESTLIBRARY_DIR=${CMAKE_SOURCE_DIR}/Tests/TestLibrary
)

target_compile_definitions(
  JASPTestParsedArgs
  PUBLIC TESTLIBRARY_DIR=${CMAKE_SOURCE_DIR}/Tests/TestLibrary
)



target_compile_definitions(
  JASPQuickTest
  PUBLIC 
  TESTLIBRARY_DIR=${CMAKE_SOURCE_DIR}/Tests/TestLibrary
  -DQUICK_TEST_SOURCE_DIR="${CMAKE_CURRENT_SOURCE_DIR}/qmlTests/"
)

enable_testing(true)

add_test(NAME testBatchResult COMMAND JASPTestBatchResult)
add_test(NAME testBatchInputsModel COMMAND JASPTestBatchInputsModel)
add_test(NAME testSandbox COMMAND JASPTestSandbox)

add_test(NAME testDataImport               COMMAND JASPTest)
add_test(NAME testParsedArgs               COMMAND JASPTestParsedArgs)
add_test(NAME testCsvPreview               COMMAND JASPTestCsvPrev)
add_test(NAME testDbMigration              COMMAND JASPTestDbMigration)
add_test(NAME testDebugData                COMMAND JASPTestDebugData)
add_test(NAME testEditing                  COMMAND JASPTestEditing)
add_test(NAME testEngine                   COMMAND JASPTestEngine)
add_test(NAME testEngineImages             COMMAND JASPTestEngineImages)
add_test(NAME testQuick                    COMMAND JASPQuickTest)
add_test(NAME testColumnEncoderContext     COMMAND JASPTestColumnEncoderContext)
add_test(NAME testJsonDiff                 COMMAND JASPTestJsonDiff)

# --- RPC gate/fuzz smokes (Tests/gatetest) ---
# These launch the full JASP app with `-platform offscreen` and drive it over its
# RPC/MCP API (see Tests/gatetest/README.md); run_gatetest.sh builds the Python
# venv and installs the pinned jasp-mcp submodule on first use. They need no
# xvfb-run (the scripts handle their own platform) but do need a built JASP.
# All three carry the `gatetest` label: exclude them from a normal run with
# `ctest -LE gatetest` (first run also needs network for the venv bootstrap).
# JASP_BIN is passed explicitly so the smokes work from any build-tree name.
add_test(NAME gateSmoke
	COMMAND ${CMAKE_CURRENT_SOURCE_DIR}/gatetest/run_gatetest.sh
			--module jaspTTests --timeout-per-analysis 120
			--skip-file ${CMAKE_CURRENT_SOURCE_DIR}/gatetest/skip-list.txt
			--report ${CMAKE_CURRENT_BINARY_DIR}/gateSmoke.json)
set_tests_properties(gateSmoke PROPERTIES TIMEOUT 1800 LABELS gatetest
	ENVIRONMENT "JASP_BIN=${CMAKE_BINARY_DIR}/Desktop/JASP")

add_test(NAME fuzzSmoke
	COMMAND ${CMAKE_CURRENT_SOURCE_DIR}/gatetest/run_gatetest.sh
			--module jaspTTests --runs-per-analysis 2
			--skip-file ${CMAKE_CURRENT_SOURCE_DIR}/gatetest/skip-list.txt
			--report ${CMAKE_CURRENT_BINARY_DIR}/fuzzSmoke.json)
set_tests_properties(fuzzSmoke PROPERTIES TIMEOUT 1800 LABELS gatetest
	ENVIRONMENT "GATETEST_SCRIPT=fuzztest.py;JASP_BIN=${CMAKE_BINARY_DIR}/Desktop/JASP")

# Full sweep (every analysis of every module): opt-in, since it runs for hours.
if(BUILD_GATETEST)
	add_test(NAME gateTest
		COMMAND ${CMAKE_CURRENT_SOURCE_DIR}/gatetest/run_gatetest.sh
				--restart-on-death
				--skip-file ${CMAKE_CURRENT_SOURCE_DIR}/gatetest/skip-list.txt
				--report ${CMAKE_CURRENT_BINARY_DIR}/gateTest.json)
	set_tests_properties(gateTest PROPERTIES TIMEOUT 14400 LABELS gatetest
		ENVIRONMENT "GATETEST_SCRIPT=fuzztest.py;JASP_BIN=${CMAKE_BINARY_DIR}/Desktop/JASP")
endif()

# --- Full-testmode parts (Tests/verificationtest) ---
# The verification-project comparison runs the verification repo's own harness
# (submodule Tests/verificationtest/jasp-verification-project, see its README);
# the wrapper only checks prerequisites (submodule cloned, JASP built) and
# skips gracefully when they are missing. The data-library check drives the
# app's own compareResults testmode (`JASP --unitTest <file.jasp>`) over every
# module bundle's Data Library examples. Both carry the `verificationtest`
# label: exclude them from a normal run with `ctest -LE verificationtest`.
add_test(NAME verificationProjectTest
	COMMAND ${CMAKE_CURRENT_SOURCE_DIR}/verificationtest/run_verification.sh)
set_tests_properties(verificationProjectTest PROPERTIES TIMEOUT 7200 LABELS verificationtest
	ENVIRONMENT "JASP_BIN=${CMAKE_BINARY_DIR}/Desktop/JASP;VERIFICATION_REPORT=${CMAKE_CURRENT_BINARY_DIR}/verificationProjectTest.json")

add_test(NAME dataLibraryTest
	COMMAND ${CMAKE_CURRENT_SOURCE_DIR}/verificationtest/datalibrarytest.py
			--jasp-bin ${CMAKE_BINARY_DIR}/Desktop/JASP
			--modules-dir ${CMAKE_BINARY_DIR}/Modules
			--report ${CMAKE_CURRENT_BINARY_DIR}/dataLibraryTest.json)
set_tests_properties(dataLibraryTest PROPERTIES TIMEOUT 14400 LABELS verificationtest)

# The orchestrator: unit-test executables + verification project + data
# library, one consolidated report (build/fulltestmode-runs/<timestamp>/).
add_test(NAME fullRegression
	COMMAND ${CMAKE_CURRENT_SOURCE_DIR}/verificationtest/run_full_regression.sh
			--report ${CMAKE_CURRENT_BINARY_DIR}/fullRegression.json)
set_tests_properties(fullRegression PROPERTIES TIMEOUT 21600 LABELS verificationtest)

# Multi-dataset mode logic lives in jaspBase's R; check it directly with Rscript (no package install needed).
find_program(RSCRIPT_EXECUTABLE Rscript)
if(RSCRIPT_EXECUTABLE)
  add_test(NAME testMultiDataSetRLogic     COMMAND ${RSCRIPT_EXECUTABLE} --slave --file ${CMAKE_CURRENT_SOURCE_DIR}/R/test_multidataset_rlogic.R)
  set_tests_properties(testMultiDataSetRLogic PROPERTIES ENVIRONMENT "JASP_SOURCE_DIR=${CMAKE_SOURCE_DIR}")
endif()



endif()
