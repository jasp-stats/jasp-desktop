# Install.cmake takes care of the installation process.
# The `install` stage is where you specify all the files that you want to ship
# with your software. It's being used as the basis for the `packaging` stage,
# and on Linux it can be used directly to install on `/usr/local/`, etc.
#
# You can run this either by running `cmake --build . --target install`
# from the build/ directory. In addition, you can select the `install` target from
# the Qt Creator Build setting, and that should triggers the install as well.
#
# > Be aware that this creates a folder called "Install" inside your build folder,
#   unless you specify a different path for it using the `-DCMAKE_INSTALL_PREFIX`
#
#
# On macOS,
#   - Here I hoped that CMake can create the `JASP.app` but that was quite problematic
#     since the whole bundle should behave and with R.framework in there, we had no
#     chance; so, instead, I'm setting up a proper directory structure and copy everything
#   - Since `macdeployqt` is a mess, I need to perform some extra cleanup at the end. This
#     is done by `Cleaner.sh` and removes a few debugger artifacts, and left over files
#
# On Linux,
#   - Generally, I don't expect anyone to trigger the install unless it's us trying to
#     install on Flatpak. So, the install script is very bare and I'm trusting Linux to
#     handle most of the heavy lifting.
#
# On Windows,
#   - In addition to the normal installation process, we need to install some of the
#     MinGW libraries. They can all be found with `RTOOLS_*_DLL` pattern.
#   - The install process configure a few Batch files for performing a few tasks, e.g.,
#     creating WIX installer. Those files need to be configured using the NATIVE directory
#     paths. Those `cmake_paths` are doing exactly that.
#   - CMake doesn't copy JASP Modules, `jasp*`, into the install folder. The Windows staged
#     module tree contains no links at all: module_libs entries are real directory copies and
#     everything else loads from binary_pkgs micro-libraries
#
# ------------------------------------------------------------------------------
# Notes
#   - There are quite some overlaps between the install stage in different OSes, but
#     for now, I would like to keep it like this for debugging, when the build is
#     stable I can start removing the redundancies.

list(APPEND CMAKE_MESSAGE_CONTEXT Install)

# Notes
#   - On macOS, gfortran is being installed by CMake, and it's being used during the build,
#     and here we exclude it.
set(FILES_EXCLUDE_PATTERN
    ".*(\\.bib|\\.Rnw|\\.cpp|\\.c|\\.pdf|\\.html|\\.f|\\.dSYM|\\.log|\\.bak|\\.deb|\\.DS_Store|\\.Rhistory|\\.pdb|/MD5)$"
)
# Header-only include/ dirs of the binary_pkgs are dead weight in installs:
# nothing compiles against them at runtime (jaspBase sets
# install.packages.compile.from.source = "never" and no sourceCpp is used).
set(FOLDERS_EXCLUDE_PATTERN
 ".*(/doc|/examples|/man|/html|/demo|/i386|/bib|/gfortran|/BH|/announce|/test|/tinytest|/tests)$|binary_pkgs/[^/]*/include$|binary_pkgs/[^/]*/[^/]*/include$|module_libs/[^/]*/include$|module_libs/[^/]*/[^/]*/include$|binary_pkgs/[^/]*/[^/]*/help$|module_libs/[^/]*/[^/]*/help$"
)

# The module install rules drop every `examples` folder (FOLDERS_EXCLUDE_PATTERN): this puts back those of
# the JASP module packages (their inst/examples, used by their DataLibrary.qml). Call it right after the
# module install rule, so it runs after it and before any cleaning or signing of the install tree.
function(jasp_install_module_examples)
  install(CODE "
    set(JASP_MODULES_SOURCE_DIR \"${MODULES_BINARY_PATH}\")
    set(JASP_MODULES_INSTALL_DIR \"${JASP_INSTALL_MODULEDIR}\")
    include(\"${CMAKE_SOURCE_DIR}/Tools/CMake/InstallModuleExamples.cmake\")
  ")
endfunction()

# See here, http://cmake.org/cmake/help/v3.22/variable/CMAKE_INSTALL_PREFIX_INITIALIZED_TO_DEFAULT.html
# I'm still experimenting with the install sequence, I would like to have a
# staging installation without messing up users' preference if it's defined
if(CMAKE_INSTALL_PREFIX_INITIALIZED_TO_DEFAULT AND (NOT LINUX))
  set(CMAKE_INSTALL_PREFIX
      "${CMAKE_BINARY_DIR}/Install"
      CACHE STRING "Directory to install JASP after building" FORCE)
  cmake_print_variables(CMAKE_INSTALL_PREFIX)
endif()

if(APPLE)
  set(MACOS_BUNDLE_NAME JASP)
  set(JASP_INSTALL_PREFIX "${CMAKE_INSTALL_PREFIX}/${MACOS_BUNDLE_NAME}.app")
  set(JASP_INSTALL_BINDIR "${JASP_INSTALL_PREFIX}/Contents/MacOS")
  set(JASP_INSTALL_RESOURCEDIR "${JASP_INSTALL_PREFIX}/Contents/Resources")
  set(JASP_INSTALL_FRAMEWORKDIR "${JASP_INSTALL_PREFIX}/Contents/Frameworks")
  set(JASP_INSTALL_MODULEDIR "${JASP_INSTALL_PREFIX}/Contents/Modules")
  set(JASP_INSTALL_DOCDIR "${JASP_INSTALL_RESOURCEDIR}")

  install(FILES "${CMAKE_SOURCE_DIR}/Tools/macOS/JASP.icns"
                "${CMAKE_SOURCE_DIR}/Tools/macOS/Document.icns"
          DESTINATION ${JASP_INSTALL_RESOURCEDIR})

  install(
    TARGETS JASP JASPEngine
    RUNTIME DESTINATION ${JASP_INSTALL_BINDIR}
    BUNDLE DESTINATION .)

  install(DIRECTORY ${CMAKE_SOURCE_DIR}/Resources/
          DESTINATION ${JASP_INSTALL_RESOURCEDIR})

  set(R_FRAMEWORK_INSTALL_PATH ${JASP_INSTALL_FRAMEWORKDIR})

  set(BUNDLE_NAME "${MACOS_BUNDLE_NAME}.app")
  set(BUNDLE_DIRS "${CMAKE_PREFIX_PATH}/lib")

  set(JASP_QML_FILES "${CMAKE_SOURCE_DIR}/Desktop")
  set(PARALLEL_SIGNER "${CMAKE_BINARY_DIR}/ParallelSigner.sh")

  configure_file(${CMAKE_SOURCE_DIR}/Tools/macOS/ParallelSigner.sh.in
                 ${CMAKE_BINARY_DIR}/ParallelSigner.sh @ONLY)

  configure_file(${CMAKE_SOURCE_DIR}/Tools/CMake/Sign.cmake.in
                 ${CMAKE_BINARY_DIR}/Sign.cmake @ONLY)

  configure_file(${CMAKE_SOURCE_DIR}/Tools/CMake/Deploy.mac.cmake.in
                 ${CMAKE_BINARY_DIR}/Deploy.mac.cmake @ONLY)

  install(SCRIPT ${CMAKE_BINARY_DIR}/Deploy.mac.cmake)

  set(R_PROGRAMS_PATTERN ".*/bin/(BATCH|build|check|COMPILE|config|exec/R|fc-cache|INSTALL|javareconf|libtool|LINK|mkinstalldirs|pager|qpdf|R|Rcmd|Rd2pdf|Rdconv|Rdiff|REMOVE|Rprof|Rscript|rtags|SHLIB|Stangle|Sweave)")

  install(
    DIRECTORY ${_R_Framework}
    DESTINATION ${JASP_INSTALL_FRAMEWORKDIR}
    REGEX ${FILES_EXCLUDE_PATTERN} EXCLUDE
    REGEX ${FOLDERS_EXCLUDE_PATTERN} EXCLUDE
    REGEX ${R_PROGRAMS_PATTERN} EXCLUDE
  )

  #copy R executables separately as PROGRAMS so they have execution permissions
  file(GLOB R_EXECUTABLES LIST_DIRECTORIES false "${_R_Framework}/Resources/bin/*")
  install(
    PROGRAMS ${R_EXECUTABLES}
    DESTINATION ${JASP_INSTALL_FRAMEWORKDIR}/R.Framework/Resources/bin/
  )

  install(
    PROGRAMS ${_R_Framework}/Resources/bin/exec/R
    DESTINATION ${JASP_INSTALL_FRAMEWORKDIR}/R.Framework/Resources/bin/exec/
  )


  if(CMAKE_OSX_ARCHITECTURES STREQUAL "arm64")
    install(
    FILES ${_R_Framework}/Resources/opt/R/arm64/gfortran/lib/libgfortran.5.dylib
    DESTINATION ${JASP_INSTALL_FRAMEWORKDIR}/R.Framework/Resources/opt/R/arm64/gfortran/lib/
   )
    install(
    FILES ${_R_Framework}/Resources/opt/R/arm64/gfortran/lib/libgfortran.dylib
    DESTINATION ${JASP_INSTALL_FRAMEWORKDIR}/R.Framework/Resources/opt/R/arm64/gfortran/lib/
   )
    install(
    FILES ${_R_Framework}/Resources/opt/R/arm64/gfortran/lib/libquadmath.0.dylib
    DESTINATION ${JASP_INSTALL_FRAMEWORKDIR}/R.Framework/Resources/opt/R/arm64/gfortran/lib/
   )
    install(
    FILES ${_R_Framework}/Resources/opt/R/arm64/gfortran/lib/libquadmath.dylib
    DESTINATION ${JASP_INSTALL_FRAMEWORKDIR}/R.Framework/Resources/opt/R/arm64/gfortran/lib/
   )
    install(
    FILES ${_R_Framework}/Resources/opt/R/arm64/gfortran/lib/libgcc_s.1.1.dylib
    DESTINATION ${JASP_INSTALL_FRAMEWORKDIR}/R.Framework/Resources/opt/R/arm64/gfortran/lib/
   )
  endif()
  if(CMAKE_OSX_ARCHITECTURES STREQUAL "x86_64")
    install(
    FILES ${_R_Framework}/Resources/opt/R/x86_64/gfortran/lib/libgfortran.5.dylib
    DESTINATION ${JASP_INSTALL_FRAMEWORKDIR}/R.Framework/Resources/opt/R/x86_64/gfortran/lib/
   )
    install(
    FILES ${_R_Framework}/Resources/opt/R/x86_64/gfortran/lib/libgfortran.dylib
    DESTINATION ${JASP_INSTALL_FRAMEWORKDIR}/R.Framework/Resources/opt/R/x86_64/gfortran/lib/
   )
    install(
    FILES ${_R_Framework}/Resources/opt/R/x86_64/gfortran/lib/libquadmath.0.dylib
    DESTINATION ${JASP_INSTALL_FRAMEWORKDIR}/R.Framework/Resources/opt/R/x86_64/gfortran/lib/
   )
    install(
    FILES ${_R_Framework}/Resources/opt/R/x86_64/gfortran/lib/libquadmath.dylib
    DESTINATION ${JASP_INSTALL_FRAMEWORKDIR}/R.Framework/Resources/opt/R/x86_64/gfortran/lib/
   )
    install(
    FILES ${_R_Framework}/Resources/opt/R/x86_64/gfortran/lib/libgcc_s.1.1.dylib
    DESTINATION ${JASP_INSTALL_FRAMEWORKDIR}/R.Framework/Resources/opt/R/x86_64/gfortran/lib/
   )
  endif()


  # I had to do this manually, since `macdeployqt` misses it.
  # See here: https://bugreports.qt.io/browse/QTBUG-100686
  #
  # Feel free to remove it when the bug is fixed
  #install(FILES ${_LIB_BROTLICOMMON} DESTINATION ${JASP_INSTALL_FRAMEWORKDIR})

  install(
    DIRECTORY ${MODULES_BINARY_PATH}/binary_pkgs ${MODULES_BINARY_PATH}/manifests ${MODULES_BINARY_PATH}/module_libs ${MODULES_BINARY_PATH}/Tools
    DESTINATION ${JASP_INSTALL_MODULEDIR}
    REGEX ${FILES_EXCLUDE_PATTERN} EXCLUDE
    REGEX ${FOLDERS_EXCLUDE_PATTERN} EXCLUDE)
  jasp_install_module_examples()

  install(
    FILES ${MODULES_BINARY_PATH}/modules-settings.json
    DESTINATION ${JASP_INSTALL_MODULEDIR}
  )

  install(FILES ${CMAKE_BINARY_DIR}/Info.plist
          DESTINATION ${JASP_INSTALL_PREFIX}/Contents)

  configure_file(${CMAKE_SOURCE_DIR}/Tools/macOS/Cleaner.sh.in
                 ${CMAKE_BINARY_DIR}/Cleaner.sh @ONLY)

  configure_file(${CMAKE_SOURCE_DIR}/Tools/CMake/Clean.cmake.in
                 ${CMAKE_BINARY_DIR}/Clean.cmake @ONLY)

  configure_file(${CMAKE_SOURCE_DIR}/Tools/macOS/Nightlies.plist.in
                 ${CMAKE_BINARY_DIR}/Nightlies.plist @ONLY)

  configure_file(${CMAKE_SOURCE_DIR}/Tools/macOS/Nightlies.sh.in
                 ${CMAKE_BINARY_DIR}/Nightlies.sh @ONLY)

  install(SCRIPT ${CMAKE_BINARY_DIR}/Clean.cmake)

  install(SCRIPT ${CMAKE_BINARY_DIR}/Sign.cmake)

endif()

# ---- Linux / Flatpak

if(LINUX)

  if(EXISTS /app/bin)
    set(JASP_INSTALL_PREFIX "/app")
    message(STATUS "Flatpak environment is detected.")
  else()
    set(JASP_INSTALL_PREFIX "${CMAKE_INSTALL_PREFIX}")
  endif()
  set(JASP_INSTALL_BINDIR "${JASP_INSTALL_PREFIX}/bin")
  set(JASP_INSTALL_RESOURCEDIR "${JASP_INSTALL_PREFIX}/Resources")
  set(JASP_INSTALL_MODULEDIR "${JASP_INSTALL_PREFIX}/Modules")

  install(
    TARGETS JASP JASPEngine
    RUNTIME DESTINATION ${JASP_INSTALL_BINDIR}
    BUNDLE DESTINATION .)

  install(DIRECTORY ${CMAKE_SOURCE_DIR}/Resources/
          DESTINATION ${JASP_INSTALL_RESOURCEDIR})

  install(
    DIRECTORY ${MODULES_BINARY_PATH}/binary_pkgs ${MODULES_BINARY_PATH}/manifests ${MODULES_BINARY_PATH}/module_libs ${MODULES_BINARY_PATH}/Tools
    DESTINATION ${JASP_INSTALL_MODULEDIR}
    REGEX ${FILES_EXCLUDE_PATTERN} EXCLUDE
    REGEX ${FOLDERS_EXCLUDE_PATTERN} EXCLUDE)
  jasp_install_module_examples()

  install(
    FILES ${MODULES_BINARY_PATH}/modules-settings.json
    DESTINATION ${JASP_INSTALL_MODULEDIR}
  )
  # we do not need renv-root in an install
  #install(DIRECTORY ${MODULES_RENV_ROOT_PATH}/
  #        DESTINATION ${JASP_INSTALL_PREFIX}/lib64/renv-root)

  if(NOT FLATPAK_USED) #because flatpak already puts renv-cache in /app/lib64 anyway
    install(DIRECTORY ${MODULES_RENV_CACHE_PATH}/
          DESTINATION ${JASP_INSTALL_PREFIX}/lib64/renv-cache)
  endif()

  #Flatpak wrapper that sets some environment variables that JASP needs
  install(PROGRAMS ${CMAKE_SOURCE_DIR}/Tools/flatpak/org.jaspstats.JASP
          DESTINATION ${JASP_INSTALL_BINDIR})

  # Flatpak Misc.

  install(FILES ${CMAKE_SOURCE_DIR}/Tools/flatpak/org.jaspstats.JASP.desktop
          DESTINATION ${JASP_INSTALL_PREFIX}/share/applications)

  # install app icons
  install(FILES ${CMAKE_SOURCE_DIR}/Tools/flatpak/org.jaspstats.JASP.svg
          DESTINATION ${JASP_INSTALL_PREFIX}/share/icons/hicolor/scalable/apps)

  install(FILES ${CMAKE_SOURCE_DIR}/Tools/flatpak/64/org.jaspstats.JASP.png
          DESTINATION ${JASP_INSTALL_PREFIX}/share/icons/hicolor/64x64/apps)

  install(FILES ${CMAKE_SOURCE_DIR}/Tools/flatpak/128/org.jaspstats.JASP.png
          DESTINATION ${JASP_INSTALL_PREFIX}/share/icons/hicolor/128x128/apps)

  # mime type .jasp icon
  install(FILES ${CMAKE_SOURCE_DIR}/Tools/flatpak/org.jaspstats.JASP.svg
          DESTINATION ${JASP_INSTALL_PREFIX}/share/icons/hicolor/scalable/mimetypes
          RENAME application-x-jaspstats-jasp.svg)

  install(FILES ${CMAKE_SOURCE_DIR}/Tools/flatpak/64/org.jaspstats.JASP.png
          DESTINATION ${JASP_INSTALL_PREFIX}/share/icons/hicolor/64x64/mimetypes
          RENAME application-x-jaspstats-jasp.png)

  install(FILES ${CMAKE_SOURCE_DIR}/Tools/flatpak/128/org.jaspstats.JASP.png
          DESTINATION ${JASP_INSTALL_PREFIX}/share/icons/hicolor/128x128/mimetypes
          RENAME application-x-jaspstats-jasp.png)

  install(FILES ${CMAKE_SOURCE_DIR}/Tools/flatpak/org.jaspstats.JASP.appdata.xml
          DESTINATION ${JASP_INSTALL_PREFIX}/share/metainfo)

  install(FILES ${CMAKE_SOURCE_DIR}/Tools/flatpak/org.jaspstats.JASP.mime.xml
          DESTINATION ${JASP_INSTALL_PREFIX}/share/mime/packages)

  #clean up flatpak
  if(FLATPAK_USED)
    install(CODE "execute_process(COMMAND ${CMAKE_SOURCE_DIR}/Tools/flatpak/cleanFlatpak.sh WORKING_DIRECTORY ${CMAKE_BINARY_DIR})")
  endif()

endif()

# ---- Windows

if(WIN32)
  set(JASP_INSTALL_PREFIX "${CMAKE_INSTALL_PREFIX}")
  set(JASP_INSTALL_BINDIR "${JASP_INSTALL_PREFIX}")
  set(JASP_INSTALL_RESOURCEDIR "${JASP_INSTALL_PREFIX}/Resources")
  set(JASP_INSTALL_MODULEDIR "${JASP_INSTALL_PREFIX}/Modules")
  set(JASP_INSTALL_DOCDIR "${JASP_INSTALL_RESOURCEDIR}")

  # if(MSVC AND (CMAKE_BUILD_TYPE STREQUAL "Debug"))
  #   set(CMAKE_INSTALL_DEBUG_LIBRARIES ON)
  # endif()
  # set(CMAKE_INSTALL_SYSTEM_RUNTIME_LIBS_NO_WARNINGS ON)
  # set(CMAKE_INSTALL_SYSTEM_RUNTIME_DESTINATION "${JASP_INSTALL_PREFIX}")

  # include(InstallRequiredSystemLibraries)
  # install(PROGRAMS ${CMAKE_INSTALL_SYSTEM_RUNTIME_LIBS} DESTINATION .)

  install(TARGETS JASP JASPEngine ContainerFilePermissionChecker RUNTIME DESTINATION .)

  set(JASP_QML_FILES "${CMAKE_SOURCE_DIR}/Desktop")
  if(CMAKE_BUILD_TYPE STREQUAL "Debug")
    set(WINDEPLOY_QT_BUILD_TYPE "--debug")
  elseif(CMAKE_BUILD_TYPE STREQUAL "Release" OR CMAKE_BUILD_TYPE STREQUAL "RelWithDebInfo" OR CMAKE_BUILD_TYPE STREQUAL "MinSizeRel")
    set(WINDEPLOY_QT_BUILD_TYPE "--release")
  endif()
  configure_file(${CMAKE_SOURCE_DIR}/Tools/CMake/Deploy.win.cmake.in
                 ${CMAKE_BINARY_DIR}/Deploy.win.cmake @ONLY)
  configure_file(${CMAKE_SOURCE_DIR}/Tools/windows/deploy.cmd.in
                ${CMAKE_BINARY_DIR}/deploy.cmd @ONLY)

  cmake_path(
    NATIVE_PATH
    JASP_SOURCE_DIR
    NORMALIZE
    JASP_SOURCE_DIR_NATIVE)
  cmake_path(
    NATIVE_PATH
    JASP_BINARY_DIR
    NORMALIZE
    JASP_BINARY_DIR_NATIVE)
  cmake_path(
    NATIVE_PATH
    JASP_INSTALL_PREFIX
    NORMALIZE
    JASP_INSTALL_DIR_NATIVE)

  cmake_path(
    NATIVE_PATH
    R_HOME_PATH
    NORMALIZE
    R_HOME_PATH_NATIVE)
  cmake_path(
    NATIVE_PATH
    RINSIDE_PATH
    NORMALIZE
    RINSIDE_PATH_NATIVE)
  cmake_path(
    NATIVE_PATH
    RCPP_PATH
    NORMALIZE
    RCPP_PATH_NATIVE)
  cmake_path(
    NATIVE_PATH
    R_BIN_PATH
    NORMALIZE
    R_BIN_PATH_NATIVE)

  #Guard rails for the zip pack: fail the `zip` target when the shipped tree explodes
  #(e.g. junctions dereferenced into real copies while packing, jasp-issues #4586).
  set(ZIP_MAX_ENTRIES 100000 CACHE STRING "Max number of entries allowed in the packed JASP zip")
  set(ZIP_MAX_SIZE_GB 4 CACHE STRING "Max size in GB allowed for the packed JASP zip")

  configure_file(${CMAKE_SOURCE_DIR}/Tools/windows/zip/ZIP.cmd.in
                 ${CMAKE_BINARY_DIR}/ZIP.cmd @ONLY)
  #msix stuff
  configure_file(${CMAKE_SOURCE_DIR}/Tools/windows/msix/AppxManifest-store.xml.in
                ${CMAKE_BINARY_DIR}/AppxManifest-store.xml @ONLY)
  configure_file(${CMAKE_SOURCE_DIR}/Tools/windows/msix/AppxManifest-store-beta.xml.in
                ${CMAKE_BINARY_DIR}/AppxManifest-store-beta.xml @ONLY)
  configure_file(${CMAKE_SOURCE_DIR}/Tools/windows/msix/AppxManifest-standalone.xml.in
                ${CMAKE_BINARY_DIR}/AppxManifest-standalone.xml @ONLY)
  configure_file(${CMAKE_SOURCE_DIR}/Tools/windows/msix/AppxManifest-nightly.xml.in
                ${CMAKE_BINARY_DIR}/AppxManifest-nightly.xml @ONLY)
  configure_file(${CMAKE_SOURCE_DIR}/Tools/windows/msix/msix.cmd.in
                ${CMAKE_BINARY_DIR}/msix.cmd @ONLY)
  install(FILES ${CMAKE_INSTALL_SYSTEM_RUNTIME_LIBS} DESTINATION . COMPONENT MSIX EXCLUDE_FROM_ALL)
  install(DIRECTORY ${CMAKE_SOURCE_DIR}/Tools/windows/msix/Assets DESTINATION . COMPONENT MSIX EXCLUDE_FROM_ALL)

  install(SCRIPT ${CMAKE_BINARY_DIR}/Deploy.win.cmake)

  install(
    DIRECTORY ${CMAKE_BINARY_DIR}/R
    DESTINATION .
    REGEX ${FILES_EXCLUDE_PATTERN} EXCLUDE
    REGEX ${FOLDERS_EXCLUDE_PATTERN} EXCLUDE)

  install(DIRECTORY ${CMAKE_SOURCE_DIR}/Resources/ DESTINATION Resources)
  if(PRO)
    install(FILES ${CMAKE_SOURCE_DIR}/Desktop/icon-pro.ico DESTINATION . RENAME icon.ico)
  else()
    install(FILES ${CMAKE_SOURCE_DIR}/Desktop/icon.ico DESTINATION .)
  endif()

  install(
    FILES ${RTOOLS_LIBGCC_S_SEH_DLL}
          ${RTOOLS_LIBSTDCPP_DLL}
          ${RTOOLS_MSYS_DLL}
          ${RTOOLS_LIBWINPTHREAD_DLL}
          #${RTOOLS_LIBJSONCPP_DLL}
          ${RTOOLS_LIBREADSTAT_DLL}
          ${RTOOLS_LIBRDATA_DLL}
          ${RTOOLS_ZLIB_DLL}
          ${RTOOLS_LIBBZ2_DLL}
          ${RTOOLS_LIBLZMA_DLL}
          ${RTOOLS_LIBICONV_DLL}
          ${SYSTEM_ICU_DLL}
          ${_LIB_R_INTERFACE_DLL}
    DESTINATION .)


  #modules
  #module_libs ships real directory copies on Windows now (module package + JASP-module deps for
  #positional QML imports, written by jaspModuleBundleManager at build time); the engine reads the
  #install tree directly and nothing recreates entries in appData anymore (jasp-issues #4586).
  install(
  DIRECTORY ${MODULES_BINARY_PATH}/binary_pkgs ${MODULES_BINARY_PATH}/manifests ${MODULES_BINARY_PATH}/module_libs ${MODULES_BINARY_PATH}/Tools
  DESTINATION ${JASP_INSTALL_MODULEDIR}
  REGEX ${FILES_EXCLUDE_PATTERN} EXCLUDE
  REGEX ${FOLDERS_EXCLUDE_PATTERN} EXCLUDE)
  jasp_install_module_examples()

  install(
  FILES ${MODULES_BINARY_PATH}/modules-settings.json
  DESTINATION ${JASP_INSTALL_MODULEDIR}
 )

endif()

list(POP_BACK CMAKE_MESSAGE_CONTEXT)
