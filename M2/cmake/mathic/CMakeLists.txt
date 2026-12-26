# Keep rejected imported targets private to this directory. Bundled libraries
# define the same namespaces, so AUTO must not leave rejected config targets
# visible to Macaulay2/e. Only selected imports are promoted below.
set(CMAKE_FIND_PACKAGE_TARGETS_GLOBAL FALSE)

set(_m2_mathic_macro_memtailor MEMT_DEBUG)
set(_m2_mathic_macro_mathic MATHIC_DEBUG)
set(_m2_mathic_macro_mathicgb MATHICGB_DEBUG)

# These releases include the installed CMake ABI metadata.
set(_m2_mathic_version_memtailor 1.5)
set(_m2_mathic_version_mathic 1.6)
set(_m2_mathic_version_mathicgb 1.5)

# Submodules are initialized later in build-libraries.cmake. Keep bundled as the
# default when updates are enabled, including on a fresh, unpopulated checkout.
foreach(package IN ITEMS Memtailor Mathic Mathicgb)
  string(TOLOWER ${package} lib)
  string(TOUPPER ${package} upper)
  if(GIT_SUBMODULE OR EXISTS ${PROJECT_SOURCE_DIR}/Macaulay2/e/${lib}/CMakeLists.txt)
    set(_default_provider BUNDLED)
  else()
    set(_default_provider SYSTEM)
  endif()
  set(${upper}_PROVIDER ${_default_provider} CACHE STRING "${lib} provider: BUNDLED, SYSTEM, or AUTO")
  set_property(CACHE ${upper}_PROVIDER PROPERTY STRINGS AUTO SYSTEM BUNDLED)
  if(NOT ${upper}_PROVIDER MATCHES "^(AUTO|SYSTEM|BUNDLED)$")
    message(FATAL_ERROR "${upper}_PROVIDER must be AUTO, SYSTEM, or BUNDLED")
  endif()
  set(_${lib}_external FALSE)
  set(_${lib}_reason "requested bundled library")
  if(${upper}_PROVIDER STREQUAL "BUNDLED")
    continue()
  endif()

  find_package(${package} ${_m2_mathic_version_${lib}} QUIET)
  # Snapshot each direct selection before another package's find_dependency can
  # change the find-module variables (or discover a deliberately bundled dep).
  set(_${lib}_external ${${upper}_FOUND})
  set(_${lib}_target "${${upper}_TARGET}")
  set(_${lib}_debug "${${upper}_DEBUG}")
  set(_${lib}_reason "${${upper}_NOT_FOUND_MESSAGE}")
  if(_${lib}_external)
    message(STATUS "${lib}: detected ${${upper}_VERSION} (${_${lib}_target}; ${_m2_mathic_macro_${lib}}=${_${lib}_debug})")
  endif()
endforeach()

# Check transitive ABI flags and mathicgb's TBB setting. Each candidate must
# describe the same dependencies M2 selected directly and the requested TBB mode.
foreach(lib IN ITEMS mathic mathicgb)
  if(NOT _${lib}_external)
    continue()
  endif()
  set(dependencies memtailor)
  if(lib STREQUAL "mathicgb")
    list(APPEND dependencies mathic)
  endif()
  foreach(dep IN LISTS dependencies)
    if(NOT _${dep}_external)
      continue()
    endif()
    _mathic_check_abi(${_${lib}_target} ${dep} ${_m2_mathic_macro_${dep}} _dependency_debug)
    if(NOT _dependency_debug STREQUAL _${dep}_debug)
      set(_${lib}_external FALSE)
      set(_${lib}_reason "its ${_m2_mathic_macro_${dep}} metadata disagrees with the selected ${dep}")
    endif()
  endforeach()
endforeach()
if(_mathicgb_external)
  _mathic_check_abi(${_mathicgb_target} mathicgb MATHICGB_NO_TBB _mathicgb_no_tbb)
  if(_mathicgb_no_tbb STREQUAL "UNKNOWN" OR
      (WITH_TBB AND _mathicgb_no_tbb) OR
      (NOT WITH_TBB AND NOT _mathicgb_no_tbb))
    set(_mathicgb_external FALSE)
    set(_mathicgb_reason "installed MATHICGB_NO_TBB=${_mathicgb_no_tbb} disagrees with WITH_TBB=${WITH_TBB}")
  endif()
endif()

# Settle compatible provider choices before e/CMakeLists.txt creates targets.
# Never link an installed library with a second, bundled copy of its dependency.
# A bundled Debug mathic/mathicgb also forces its dependencies' debug layouts.
# Repeat because rejecting a dependency can also disqualify its consumers.
set(_selection_changed TRUE)
while(_selection_changed)
  set(_selection_changed FALSE)
  if(_mathic_external AND NOT _memtailor_external)
    set(_mathic_external FALSE)
    set(_mathic_reason "system mathic requires system memtailor")
    set(_selection_changed TRUE)
  endif()
  if(_mathicgb_external AND (NOT _mathic_external OR NOT _memtailor_external))
    set(_mathicgb_external FALSE)
    set(_mathicgb_reason "system mathicgb requires system mathic and memtailor")
    set(_selection_changed TRUE)
  endif()
  if(CMAKE_BUILD_TYPE STREQUAL "Debug" OR "Debug" IN_LIST CMAKE_CONFIGURATION_TYPES)
    if(_memtailor_external AND NOT _memtailor_debug AND
        (NOT _mathic_external OR NOT _mathicgb_external))
      set(_memtailor_external FALSE)
      set(_memtailor_reason "bundled Debug mathic/mathicgb requires MEMT_DEBUG=ON")
      set(_selection_changed TRUE)
    endif()
    if(_mathic_external AND NOT _mathic_debug AND NOT _mathicgb_external)
      set(_mathic_external FALSE)
      set(_mathic_reason "bundled Debug mathicgb requires MATHIC_DEBUG=ON")
      set(_selection_changed TRUE)
    endif()
  endif()
endwhile()

# SYSTEM is strict; AUTO can fall back to the bundled source.
foreach(lib IN ITEMS memtailor mathic mathicgb)
  string(TOUPPER ${lib} upper)
  if(${upper}_PROVIDER STREQUAL "SYSTEM" AND NOT _${lib}_external)
    message(FATAL_ERROR "Cannot use system ${lib}: ${_${lib}_reason}")
  endif()
endforeach()

get_property(_imported_targets DIRECTORY PROPERTY IMPORTED_TARGETS)
foreach(lib IN ITEMS memtailor mathic mathicgb)
  if(_${lib}_external)
    # A config can refer to a dependency's config target even when that
    # dependency was selected directly through pkg-config.
    foreach(target IN ITEMS ${lib}::${lib} ${_${lib}_target})
      if(target IN_LIST _imported_targets)
        set_property(TARGET ${target} PROPERTY IMPORTED_GLOBAL TRUE)
      endif()
    endforeach()
  endif()
  foreach(suffix IN ITEMS external target debug reason)
    set(_${lib}_${suffix} "${_${lib}_${suffix}}" PARENT_SCOPE)
  endforeach()
  set(_m2_mathic_macro_${lib} "${_m2_mathic_macro_${lib}}" PARENT_SCOPE)
endforeach()
