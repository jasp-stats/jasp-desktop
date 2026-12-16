# Run at install time (see Install.cmake): installs the .jasp and .csv files of the examples folder of every JASP module package,
# i.e. the module's inst/examples, which holds the data files and .jasp files its DataLibrary.qml refers to.
#
# The module install rules exclude every `examples` folder (FOLDERS_EXCLUDE_PATTERN), because those of
# ordinary R packages are dead weight. A regex cannot tell the module's own folder apart: R installs
# inst/examples as <pkg>/examples, and on macOS/Linux the package root is binary_pkgs/<hash>, so the path
# carries neither "inst" nor the package name. What does tell it apart is the DataLibrary.qml next to it.
#
# Expects JASP_MODULES_SOURCE_DIR (the staged Modules folder) and JASP_MODULES_INSTALL_DIR.

file(GLOB _jaspDataLibraries
  "${JASP_MODULES_SOURCE_DIR}/binary_pkgs/*/DataLibrary.qml"     # macOS/Linux: binary_pkgs/<hash> is the package
  "${JASP_MODULES_SOURCE_DIR}/binary_pkgs/*/*/DataLibrary.qml"   # Windows: binary_pkgs/<hash>/<pkg>
  "${JASP_MODULES_SOURCE_DIR}/module_libs/*/*/DataLibrary.qml")  # Windows: module_libs/<module>/<pkg> real copies

foreach(_jaspDataLibrary IN LISTS _jaspDataLibraries)
  cmake_path(GET _jaspDataLibrary PARENT_PATH _jaspPkgDir)

  # module_libs entries are symlinks into binary_pkgs on macOS/Linux: the link itself is installed as is,
  # its target gets its examples through binary_pkgs.
  if(IS_SYMLINK "${_jaspPkgDir}" OR NOT IS_DIRECTORY "${_jaspPkgDir}/examples")
    continue()
  endif()

  file(RELATIVE_PATH _jaspPkgRelDir "${JASP_MODULES_SOURCE_DIR}" "${_jaspPkgDir}")
  file(INSTALL "${_jaspPkgDir}/examples"
       DESTINATION "${JASP_MODULES_INSTALL_DIR}/${_jaspPkgRelDir}"
       FILES_MATCHING
       PATTERN "*.jasp"
       PATTERN "*.csv")
endforeach()
