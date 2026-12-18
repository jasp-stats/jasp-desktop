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

file(GLOB_RECURSE HEADER_FILES "${CMAKE_CURRENT_LIST_DIR}/*.h")
file(GLOB_RECURSE SOURCE_FILES "${CMAKE_CURRENT_LIST_DIR}/*.cpp")
list(REMOVE_ITEM SOURCE_FILES "${CMAKE_CURRENT_LIST_DIR}/container_permission_checker/main.cpp")
list(REMOVE_ITEM SOURCE_FILES "${CMAKE_CURRENT_LIST_DIR}/main.cpp")

file(GLOB_RECURSE BUNDLE_RESOURCES "${CMAKE_SOURCE_DIR}/Resources/*")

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

if(LOCAL_MODULES_BUILD AND NOT FLATPAK_USED)
  add_dependencies(JASP ModulesBuild)
elseif(INSTALL_R_MODULES AND NOT FLATPAK_USED)
  add_dependencies(JASP Modules)
endif()

if(INSTALL_R_MODULES AND NOT FLATPAK_USED AND NOT LINUX)
  add_dependencies(JASPDesktopLib jags)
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

file(GLOB_RECURSE HTML_RESOURCE_FILES "${CMAKE_CURRENT_LIST_DIR}/html/*")
qt_add_resources(
  JASPDesktopLib
  "html"
  PREFIX
  "/html"
  BASE
  "${CMAKE_CURRENT_LIST_DIR}/html"
  FILES
  ${HTML_RESOURCE_FILES})

file(GLOB_RECURSE TRANSLATION_RESOURCE_FILES
     "${CMAKE_CURRENT_LIST_DIR}/translations/*.png")
qt_add_resources(
  JASPDesktopLib
  "translations"
  PREFIX
  "/translations"
  BASE
  "${CMAKE_CURRENT_LIST_DIR}/translations"
  FILES
  ${TRANSLATION_RESOURCE_FILES})

file(GLOB_RECURSE QML_RESOURCE_FILES "${CMAKE_CURRENT_LIST_DIR}/components/*")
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
