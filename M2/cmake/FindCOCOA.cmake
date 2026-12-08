# Copyright (C) 2016-2017 Winfried Bruns, Bogdan Ichim, Christof Soeger
# (Normaliz), licensed under the GNU General Public License, version 3 or
# later.
#
# Adapted from Normaliz 3.6.3's FindCOCOA.cmake:
# https://github.com/Normaliz/Normaliz/blob/v3.6.3/source/cmake/Modules/FindCOCOA.cmake
# with the following changes:
#  - search for "cocoa" instead of "lib/libcocoa.a" and "libcocoa", since
#    find_library only adds the "lib" prefix and ".so" suffix to bare names,
#    so a shared libcocoa.so was never found
#  - rename COCOA_LIBRARY to COCOA_LIBRARIES, which is what we link against
#    in Macaulay2/{d,e}/CMakeLists.txt
#
# - Try to find the COCOA libraries
# This module defines:
#  COCOA_FOUND             - system has COCOA lib
#  COCOA_INCLUDE_DIR       - the COCOA include directory
#  COCOA_LIBRARY_DIR     - directory where the COCOA libraries are located
#  COCOA_LIBRARIES       - Link these to use COCOA

include(FindPackageHandleStandardArgs)

if(COCOA_INCLUDE_DIR)
  set(COCOA_in_cache TRUE)
else()
  set(COCOA_in_cache FALSE)
endif()
if(NOT COCOA_LIBRARIES)
  set(COCOA_in_cache FALSE)
endif()

# Is it already configured?
if (COCOA_in_cache)

  set(COCOA_FOUND TRUE)

else()

  find_path(COCOA_INCLUDE_DIR
            NAMES CoCoA/library.H
            HINTS ENV COCOA_INC_DIR
                  ENV COCOA_DIR
            PATH_SUFFIXES include
                DOC "The directory containing the COCOA header files"
           )

  find_library(COCOA_LIBRARIES NAMES cocoa
    HINTS ENV COCOA_LIB_DIR
          ENV COCOA_DIR
    PATH_SUFFIXES lib
    DOC "Path to the COCOA library"
    )

  if ( COCOA_LIBRARIES )
    get_filename_component(COCOA_LIBRARY_DIR ${COCOA_LIBRARIES} PATH CACHE )
  endif()

  # Attempt to load a user-defined configuration for COCOA if couldn't be found
  if ( NOT COCOA_INCLUDE_DIR OR NOT COCOA_LIBRARY_DIR )
    include( COCOAConfig OPTIONAL )
  endif()

  find_package_handle_standard_args(COCOA "DEFAULT_MSG" COCOA_LIBRARIES COCOA_INCLUDE_DIR)

endif()
