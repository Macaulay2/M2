# Find memtailor through its installed CMake config or pkg-config metadata.
# Adapted from mathicgb's FindMemtailor.cmake and FindMathic.cmake.
# See https://github.com/Macaulay2/memtailor
#
# Defines MEMTAILOR_FOUND, MEMTAILOR_VERSION, MEMTAILOR_TARGET,
# MEMTAILOR_INCLUDE_DIR, MEMTAILOR_LIBRARIES and MEMTAILOR_DEBUG.
# MEMTAILOR_TARGET carries the installed library's ABI flags and dependencies.
#
# Copyright (c) 2020, Mahrud Sayrafi, <mahrud@umn.edu>
# Redistribution and use is allowed according to the terms of the BSD license.

include(MathicLibraryChecks)

set(MEMTAILOR_TARGET "")
set(MEMTAILOR_VERSION "")
set(MEMTAILOR_DEBUG UNKNOWN)
set(MEMTAILOR_ABI_OK FALSE)
set(MEMTAILOR_NOT_FOUND_MESSAGE "no compatible memtailor CMake or pkg-config package found")

# Bare headers and libraries do not describe the installed Debug ABI.
_mathic_find_config(memtailor "${Memtailor_FIND_VERSION}")
if(memtailor_FOUND AND TARGET memtailor::memtailor)
  set(MEMTAILOR_TARGET memtailor::memtailor)
  set(MEMTAILOR_VERSION "${memtailor_VERSION}")
else()
  find_package(PkgConfig QUIET)
  if(PKG_CONFIG_FOUND)
    set(_memtailor_module memtailor)
    if(Memtailor_FIND_VERSION)
      string(APPEND _memtailor_module ">=${Memtailor_FIND_VERSION}")
    endif()
    unset(PC_MEMTAILOR_FOUND CACHE)
    pkg_check_modules(PC_MEMTAILOR QUIET IMPORTED_TARGET ${_memtailor_module})
    if(PC_MEMTAILOR_FOUND AND TARGET PkgConfig::PC_MEMTAILOR)
      set(MEMTAILOR_TARGET PkgConfig::PC_MEMTAILOR)
      set(MEMTAILOR_VERSION "${PC_MEMTAILOR_VERSION}")
    endif()
  endif()
endif()

set(MEMTAILOR_INCLUDE_DIR "")
set(MEMTAILOR_LIBRARIES "${MEMTAILOR_TARGET}")
if(MEMTAILOR_TARGET)
  get_target_property(MEMTAILOR_INCLUDE_DIR ${MEMTAILOR_TARGET} INTERFACE_INCLUDE_DIRECTORIES)
  _mathic_check_abi(${MEMTAILOR_TARGET} memtailor MEMT_DEBUG MEMTAILOR_DEBUG)
  if(NOT MEMTAILOR_DEBUG STREQUAL "UNKNOWN")
    set(MEMTAILOR_ABI_OK TRUE)
  else()
    set(MEMTAILOR_NOT_FOUND_MESSAGE "installed memtailor failed its compile/link check")
  endif()
endif()

include(FindPackageHandleStandardArgs)
find_package_handle_standard_args(Memtailor
  REQUIRED_VARS MEMTAILOR_TARGET MEMTAILOR_ABI_OK
  VERSION_VAR MEMTAILOR_VERSION
  REASON_FAILURE_MESSAGE "${MEMTAILOR_NOT_FOUND_MESSAGE}")
