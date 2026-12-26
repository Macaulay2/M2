# Find mathicgb through its installed CMake config or pkg-config metadata.
# Adapted from mathicgb's FindMemtailor.cmake and FindMathic.cmake.
# See https://github.com/Macaulay2/mathicgb
#
# Defines MATHICGB_FOUND, MATHICGB_VERSION, MATHICGB_TARGET,
# MATHICGB_INCLUDE_DIR, MATHICGB_LIBRARIES and MATHICGB_DEBUG.
# MATHICGB_TARGET carries the installed library's ABI flags and dependencies.
#
# Copyright (c) 2020, Mahrud Sayrafi, <mahrud@umn.edu>
# Redistribution and use is allowed according to the terms of the BSD license.

include(MathicLibraryChecks)

set(MATHICGB_TARGET "")
set(MATHICGB_VERSION "")
set(MATHICGB_DEBUG UNKNOWN)
set(MATHICGB_ABI_OK FALSE)
set(MATHICGB_NOT_FOUND_MESSAGE "no compatible mathicgb CMake or pkg-config package found")

# Bare headers and libraries do not describe the installed Debug ABI.
_mathic_find_config(mathicgb "${Mathicgb_FIND_VERSION}")
if(mathicgb_FOUND AND TARGET mathicgb::mathicgb)
  set(MATHICGB_TARGET mathicgb::mathicgb)
  set(MATHICGB_VERSION "${mathicgb_VERSION}")
else()
  find_package(PkgConfig QUIET)
  if(PKG_CONFIG_FOUND)
    set(_mathicgb_module mathicgb)
    if(Mathicgb_FIND_VERSION)
      string(APPEND _mathicgb_module ">=${Mathicgb_FIND_VERSION}")
    endif()
    unset(PC_MATHICGB_FOUND CACHE)
    pkg_check_modules(PC_MATHICGB QUIET IMPORTED_TARGET ${_mathicgb_module})
    if(PC_MATHICGB_FOUND AND TARGET PkgConfig::PC_MATHICGB)
      set(MATHICGB_TARGET PkgConfig::PC_MATHICGB)
      set(MATHICGB_VERSION "${PC_MATHICGB_VERSION}")
    endif()
  endif()
endif()

set(MATHICGB_INCLUDE_DIR "")
set(MATHICGB_LIBRARIES "${MATHICGB_TARGET}")
if(MATHICGB_TARGET)
  get_target_property(MATHICGB_INCLUDE_DIR ${MATHICGB_TARGET} INTERFACE_INCLUDE_DIRECTORIES)
  _mathic_check_abi(${MATHICGB_TARGET} mathicgb MATHICGB_DEBUG MATHICGB_DEBUG)
  if(NOT MATHICGB_DEBUG STREQUAL "UNKNOWN")
    set(MATHICGB_ABI_OK TRUE)
  else()
    set(MATHICGB_NOT_FOUND_MESSAGE "installed mathicgb failed its compile/link check")
  endif()
endif()

include(FindPackageHandleStandardArgs)
find_package_handle_standard_args(Mathicgb
  REQUIRED_VARS MATHICGB_TARGET MATHICGB_ABI_OK
  VERSION_VAR MATHICGB_VERSION
  REASON_FAILURE_MESSAGE "${MATHICGB_NOT_FOUND_MESSAGE}")
