# Find mathic through its installed CMake config or pkg-config metadata.
# Adapted from mathicgb's FindMemtailor.cmake and FindMathic.cmake.
# See https://github.com/Macaulay2/mathic
#
# Defines MATHIC_FOUND, MATHIC_VERSION, MATHIC_TARGET,
# MATHIC_INCLUDE_DIR, MATHIC_LIBRARIES and MATHIC_DEBUG.
# MATHIC_TARGET carries the installed library's ABI flags and dependencies.
#
# Copyright (c) 2020, Mahrud Sayrafi, <mahrud@umn.edu>
# Redistribution and use is allowed according to the terms of the BSD license.

include(MathicLibraryChecks)

set(MATHIC_TARGET "")
set(MATHIC_VERSION "")
set(MATHIC_DEBUG UNKNOWN)
set(MATHIC_ABI_OK FALSE)
set(MATHIC_NOT_FOUND_MESSAGE "no compatible mathic CMake or pkg-config package found")

# Bare headers and libraries do not describe the installed Debug ABI.
_mathic_find_config(mathic "${Mathic_FIND_VERSION}")
if(mathic_FOUND AND TARGET mathic::mathic)
  set(MATHIC_TARGET mathic::mathic)
  set(MATHIC_VERSION "${mathic_VERSION}")
else()
  find_package(PkgConfig QUIET)
  if(PKG_CONFIG_FOUND)
    set(_mathic_module mathic)
    if(Mathic_FIND_VERSION)
      string(APPEND _mathic_module ">=${Mathic_FIND_VERSION}")
    endif()
    unset(PC_MATHIC_FOUND CACHE)
    pkg_check_modules(PC_MATHIC QUIET IMPORTED_TARGET ${_mathic_module})
    if(PC_MATHIC_FOUND AND TARGET PkgConfig::PC_MATHIC)
      set(MATHIC_TARGET PkgConfig::PC_MATHIC)
      set(MATHIC_VERSION "${PC_MATHIC_VERSION}")
    endif()
  endif()
endif()

set(MATHIC_INCLUDE_DIR "")
set(MATHIC_LIBRARIES "${MATHIC_TARGET}")
if(MATHIC_TARGET)
  get_target_property(MATHIC_INCLUDE_DIR ${MATHIC_TARGET} INTERFACE_INCLUDE_DIRECTORIES)
  _mathic_check_abi(${MATHIC_TARGET} mathic MATHIC_DEBUG MATHIC_DEBUG)
  if(NOT MATHIC_DEBUG STREQUAL "UNKNOWN")
    set(MATHIC_ABI_OK TRUE)
  else()
    set(MATHIC_NOT_FOUND_MESSAGE "installed mathic failed its compile/link check")
  endif()
endif()

include(FindPackageHandleStandardArgs)
find_package_handle_standard_args(Mathic
  REQUIRED_VARS MATHIC_TARGET MATHIC_ABI_OK
  VERSION_VAR MATHIC_VERSION
  REASON_FAILURE_MESSAGE "${MATHIC_NOT_FOUND_MESSAGE}")
