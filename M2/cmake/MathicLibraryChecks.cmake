# Compile and link against an imported library using its installed ABI flags.
# Do not infer its layout from the consumer's build configuration.
include_guard(GLOBAL)
include(CMakePushCheckState)
include(CheckCXXSourceCompiles)

# Installed configs should find their dependencies through configs too. On a
# case-insensitive filesystem, find_dependency(memtailor) can otherwise re-enter
# FindMemtailor.cmake. Keep this preference local to the config lookup.
function(_mathic_find_config package version)
  set(CMAKE_FIND_PACKAGE_PREFER_CONFIG TRUE)
  find_package(${package} ${version} CONFIG QUIET)
  set(${package}_FOUND "${${package}_FOUND}" PARENT_SCOPE)
  set(${package}_VERSION "${${package}_VERSION}" PARENT_SCOPE)
endfunction()

function(_mathic_check_abi target header macro result)
  cmake_push_check_state(RESET)
  set(CMAKE_REQUIRED_LIBRARIES ${target})
  set(CMAKE_REQUIRED_QUIET TRUE)
  foreach(value IN ITEMS ON OFF)
    if(value)
      set(condition "ifndef")
    else()
      set(condition "ifdef")
    endif()
    unset(_m2_probe CACHE)
    check_cxx_source_compiles("#include <${header}.h>
#${condition} ${macro}
#error unexpected ABI flag
#endif
int main() { lib${header}IsPresent(); }" _m2_probe)
    if(_m2_probe)
      unset(_m2_probe CACHE)
      set(${result} ${value} PARENT_SCOPE)
      cmake_pop_check_state()
      return()
    endif()
  endforeach()
  unset(_m2_probe CACHE)
  set(${result} UNKNOWN PARENT_SCOPE)
  cmake_pop_check_state()
endfunction()
