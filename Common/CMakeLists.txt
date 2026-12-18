# This will build the Common library
#
# On Linux,
#   - We need to link to the `librt.so`, and for some reason, CMake cannot find it
#     easily, so, Libraries module tries to find it and provides it to Common here.
#   - Since we are not using Conan, I link to the libjsoncpp, using the PkgConfig variables
#
#
list(APPEND CMAKE_MESSAGE_CONTEXT Common)

set(APPINFO_CPP "${CMAKE_CURRENT_BINARY_DIR}/appinfo.cpp")
configure_file(${CMAKE_CURRENT_LIST_DIR}/appinfo.cpp.in
               ${APPINFO_CPP})
message(STATUS "appinfo.cpp is successfully generated...")

# enumerated explicitly; add new files by hand (no more globbing)
set(HEADER_FILES
	"appinfo.h"
	"columnencoder.h"
	"columnencodercontext.h"
	"columntype.h"
	"common.h"
	"dirs.h"
	"enginedefinitions.h"
	"enumutilities.h"
	"log.h"
	"otoolstuff.h"
	"processinfo.h"
	"r_functionwhitelist.h"
	"stringutils.h"
	"tempfiles.h"
	"timers.h"
	"utilenums.h"
	"utils.h"
	"version.h"
)

# enumerated explicitly; add new files by hand (no more globbing)
set(SOURCE_FILES
	"columnencoder.cpp"
	"columnencodercontext.cpp"
	"columntype.cpp"
	"dirs.cpp"
	"enginedefinitions.cpp"
	"log.cpp"
	"otoolstuff.cpp"
	"processinfo.cpp"
	"r_functionwhitelist.cpp"
	"tempfiles.cpp"
	"timers.cpp"
	"utilenums.cpp"
	"utils.cpp"
	"version.cpp"
)

# enumerated explicitly; add new files by hand (no more globbing)
set(JSON_SOURCES
	"json/json_reader.cpp"
	"json/json_value.cpp"
	"json/json_writer.cpp"
)

# no list(FILTER) for appinfo.cpp needed anymore: the explicit list cannot pick it up,
# appinfo.cpp is generated into the binary dir (APPINFO_CPP above), never in the source tree

list(APPEND SOURCE_FILES ${JSON_SOURCES} ${APPINFO_CPP})

add_library(Common STATIC ${SOURCE_FILES} ${HEADER_FILES})

target_include_directories(
  Common
  PUBLIC
  # R
  ${R_INCLUDE_PATH}
  ${R_HOME_PATH}/include
  ${RCPP_PATH}/include
  ${Boost_INCLUDE_DIRS}
	)

target_link_libraries(
	Common
	PUBLIC
	$<$<BOOL:${WINDOWS}>:ntdll>
  )

target_compile_definitions(
  Common PUBLIC
                $<$<BOOL:${JASP_TIMER_USED}>:PROFILE_JASP>
        JSONCPP_NO_LOCALE_SUPPORT	)

if(WINDOWS)
  target_compile_definitions(
    Common
    PUBLIC NOMINMAX
           WIN32_LEAN_AND_MEAN)
endif()

if(IWYU_EXECUTABLE AND RUN_IWYU)
  set_target_properties(Common PROPERTIES CXX_INCLUDE_WHAT_YOU_USE ${IWYU_EXECUTABLE})
endif()


list(POP_BACK CMAKE_MESSAGE_CONTEXT)
