install ( EXPORT ${PACKAGE_NAME}-targets
  NAMESPACE ${PACKAGE_NAME}::
  DESTINATION "${EXPORT_INSTALL_DIR}" )

include ( CMakePackageConfigHelpers ) # Standard CMake module
write_basic_package_version_file( "${PROJECT_BINARY_DIR}/${PACKAGE_NAME}-config-version.cmake"
  VERSION ${PROJECT_VERSION}
  COMPATIBILITY SameMajorVersion )

# provides COMPILER_CONSISTENCY_CHECK
include ( ${PROJECT_SOURCE_DIR}/cmake/FCompilerConsistencyCheck.cmake )

# The same config file template is used for both the installed
# package and the build tree. CONFIG_TARGETS_DIR and CONFIG_MOD_DIR
# are the locations of the targets file and the module files.

# install package config file
set ( CONFIG_TARGETS_DIR "${EXPORT_INSTALL_DIR}" )
set ( CONFIG_MOD_DIR     "${INSTALL_MOD_DIR}" )
configure_package_config_file (
  "${PROJECT_SOURCE_DIR}/cmake/${PROJECT_NAME}-config.cmake.in"
  "${PROJECT_BINARY_DIR}/pkg/${PACKAGE_NAME}-config.cmake"
  INSTALL_DESTINATION "${EXPORT_INSTALL_DIR}"
  PATH_VARS CONFIG_TARGETS_DIR CONFIG_MOD_DIR )

# Install the config and version files so that we can find this project with others
install ( FILES
  "${PROJECT_BINARY_DIR}/pkg/${PACKAGE_NAME}-config.cmake"
  "${PROJECT_BINARY_DIR}/${PACKAGE_NAME}-config-version.cmake"
  DESTINATION "${EXPORT_INSTALL_DIR}" )

#----------------------------------------------
# Make build tree targets accessible for import
#----------------------------------------------
export ( EXPORT ${PACKAGE_NAME}-targets
  NAMESPACE ${PACKAGE_NAME}::
  FILE "${PROJECT_BINARY_DIR}/${PACKAGE_NAME}-targets.cmake" )

# build tree package config file, NOT installed
set ( CONFIG_TARGETS_DIR "${PROJECT_BINARY_DIR}" )
set ( CONFIG_MOD_DIR     "${MODULE_DIR}" )
configure_package_config_file (
  "${PROJECT_SOURCE_DIR}/cmake/${PROJECT_NAME}-config.cmake.in"
  "${PROJECT_BINARY_DIR}/${PACKAGE_NAME}-config.cmake"
  INSTALL_DESTINATION "${PROJECT_BINARY_DIR}"
  INSTALL_PREFIX "${PROJECT_BINARY_DIR}"
  PATH_VARS CONFIG_TARGETS_DIR CONFIG_MOD_DIR )

set ( ENABLE_BUILD_TREE_EXPORT FALSE CACHE BOOL
  "Add the ${PACKAGE_NAME} build tree to the CMake package registry?" )
if ( ENABLE_BUILD_TREE_EXPORT )
  export ( PACKAGE ${PACKAGE_NAME} )
endif ()

# pkg-config stuff
# The full paths of the library and module directories. Note that the
# .pc file doesn't define a `prefix` variable: with `--define-prefix` (the
# default for some builds of pkg-config, e.g., conda-forge's), pkg-config
# replaces the prefix with a value guessed from the location of the .pc file,
# which is only correct if it is installed in <prefix>/lib/pkgconfig
# (this isn't the case for the default layout, or for an absolute
# CMAKE_INSTALL_LIBDIR with USE_GNU_INSTALL_CONVENTION).
foreach ( dir IN ITEMS LIB MOD )
  if ( IS_ABSOLUTE "${INSTALL_${dir}_DIR}" )
    set ( PKGCONFIG_${dir}_DIR "${INSTALL_${dir}_DIR}" )
  else ()
    set ( PKGCONFIG_${dir}_DIR "${CMAKE_INSTALL_PREFIX}/${INSTALL_${dir}_DIR}" )
  endif ()
endforeach ()
configure_file(
   "${PROJECT_SOURCE_DIR}/json-fortran.pc.cmake.in"
   "${CMAKE_CURRENT_BINARY_DIR}/json-fortran.pc"
   @ONLY
)
install(FILES
   "${CMAKE_CURRENT_BINARY_DIR}/json-fortran.pc"
   DESTINATION "${INSTALL_LIB_DIR}/pkgconfig"
)

if(MSVC_IDE)
   INCLUDE_DIRECTORIES("src")
   SET(CMAKE_Fortran_FLAGS "${CMAKE_Fortran_FLAGS} -fpp")
endif()