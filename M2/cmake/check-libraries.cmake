###############################################################################
## This script is responsible for finding location of libraries and programs.
## - force building those components:
##     cmake -DBUILD_LIBRARES="X Y Z" -DBUILD_PROGRAMS="A B C" .
##
## - list NTL variables:        cmake -LA . | grep NTL
##    reconfigure NTL variables: cmake -U*NTL* .

# These are some of the libraries linked with Macaulay2 in Macaulay2/{d,e,bin}/CMakeLists.txt
# Others, like TBB::tbb, FFI::ffi, and Boost::regex, are linked as imported libraries in those files.
# TODO: turn all these libraries into imported libraries and find incompatibilities another way.
set(PKGLIB_LIST    FFLAS_FFPACK GIVARO)
set(LIBRARIES_LIST MPSOLVE FROBBY NORMALIZ FACTORY FLINT NTL MPFI MPFR GMP GLPK BDWGC LAPACK)
set(LIBRARY_LIST   READLINE HISTORY GDBM JANSSON)

message(CHECK_START " Checking for existing libraries and programs")

###############################################################################
## Program requirements: (git and bison are checked for elsewhere)
find_package(PkgConfig	REQUIRED QUIET)
find_program(MAKE  NAMES gmake make)
find_program(ETAGS NAMES etags)
find_program(NPM   NAMES npm)

if(BUILD_DOCS)
  find_package(Doxygen)
  find_package(Sphinx)
endif()

###############################################################################
## Requirement	Debian package	RPM package	Homebrew package
#   Threads	libc6-dev	glibc-headers	N/A
#   LAPACK	libopenblas-dev	openblas-devel	N/A (Accelerate)
#   Boost	libboost-dev    boost-devel     boost (Regex and Stacktrace)
#   TBB 	libtbb-dev	tbb-devel	tbb (Optional)
#   OpenMP	libomp-dev	libomp-devel	libomp (Optional)
#   GDBM	libgdbm-dev	gdbm-devel	gdbm
#   jansson	libjansson-dev	jansson-devel	jansson

# Set this variable to specify the linear algebra library.
# See `cmake --help-module FindLAPACK` for the list of options
#set(BLA_VENDOR OpenBLAS)

find_package(Threads	REQUIRED QUIET)
find_package(LAPACK	REQUIRED QUIET)

if(STATIC_BOOST)
  message(STATUS "Using static Boost, if Boost is installed but not found, try setting STATIC_BOOST to OFF")
endif()
set(Boost_USE_STATIC_LIBS ${STATIC_BOOST})
find_package(Boost	REQUIRED QUIET COMPONENTS regex
  OPTIONAL_COMPONENTS stacktrace_backtrace)

# Finding a component only proves the Boost library exists, not that its backend can work.
check_library_exists(backtrace backtrace_create_state "" LIBBACKTRACE)
find_program(ADDR2LINE	NAMES	addr2line llvm-addr2line)

if(Boost_STACKTRACE_BACKTRACE_FOUND AND LIBBACKTRACE)
  set(Boost_stacktrace_lib Boost::stacktrace_backtrace backtrace)
  set(Boost_stacktrace_definitions BOOST_STACKTRACE_LINK)
elseif(ADDR2LINE)
  # only header-only mode reads BOOST_STACKTRACE_USE_* and lets us set the addr2line path
  set(Boost_stacktrace_definitions BOOST_STACKTRACE_USE_ADDR2LINE
    BOOST_STACKTRACE_ADDR2LINE_LOCATION=${ADDR2LINE})
endif()

set(CMAKE_REQUIRED_INCLUDES "${Boost_INCLUDE_DIRS}")
check_include_files(boost/math/tools/atomic.hpp
  HAVE_BOOST_MATH_TOOLS_ATOMIC_HPP LANGUAGE CXX) # C++ only header

# TODO: replace gdbm, see https://github.com/Macaulay2/M2/issues/594
find_package(GDBM	REQUIRED QUIET) # See FindGDBM.cmake

if (WITH_JANSSON)
  find_package(Jansson REQUIRED)
endif()

if(WITH_OMP)
  find_package(OpenMP REQUIRED)
else()
  find_package(OpenMP)
endif()
foreach(lang IN ITEMS C CXX)
  foreach(_dir IN LISTS OpenMP_${lang}_INCLUDE_DIRS)
    set(OpenMP_${lang}_FLAGS "${OpenMP_${lang}_FLAGS} -I${_dir}")
  endforeach()
  foreach(_lib IN LISTS OpenMP_${lang}_LIB_NAMES)
    get_filename_component(_libdir "${OpenMP_${_lib}_LIBRARY}" DIRECTORY)
    # TODO: remove when this is fixed: https://gitlab.kitware.com/cmake/cmake/-/issues/20934
    string(REGEX REPLACE "^lib" "" _lib "${_lib}")
    set(OpenMP_${lang}_LDLIBS "${OpenMP_${lang}_LDLIBS} -L${_libdir} -Wl,-rpath,${_libdir} -l${_lib}")
  endforeach()
endforeach()

if(WITH_TBB)
  find_package(TBB REQUIRED)
endif()

if(WITH_FFI)
  find_package(FFI REQUIRED QUIET)
else()
  set(FFI_VERSION "not present")
endif()

###############################################################################
## Platform dependent requirements:
#   readline, history, termcap, ...
#    (provided by libreadline-dev on Ubuntu and readline )

# TODO: replace these two with libedit, see https://github.com/Macaulay2/M2/issues/825
find_package(Readline	REQUIRED QUIET) # See FindReadline.cmake
find_package(History	REQUIRED QUIET) # See FindHistory.cmake

###############################################################################
## Multi-precision arithmetic requirements:
#   gmp		GNU Multiple Precision Arithmetic Library
# Note: MPIR is now deprecated.

find_package(GMP	6.0.0 REQUIRED)

###############################################################################
## Libraries we build as a part of engine
#   memtailor	special purpose memory allocators	(needs googletest + thread)
#   mathic	symbolic algebra data structures	(needs memtailor  + thread)
#   mathicgb	signature Groebner bases library	(needs mathic     + thread, tbb)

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

###############################################################################
## Libraries we can download and build:
#   eigen3	C++ template library for linear algebra
#   bdw-gc	Boehm-Demers-Weiser conservative C/C++ Garbage Collector
#   mpfr	Multiple Precision Floating Point	(needs gmp)
#   mpfi	Multiple Precision F.-P. Interval	(needs gmp, mpfr)
#   ntl		Victor Shoup's Number Theory Library	(needs gmp, mpfr)
#   flint	Fast Library for Number Theory		(needs gmp, mpfr, ntl)
#   factory	Multivariate Polynomal Package		(needs gmp, mpfr, ntl, flint)
#   Nauty	automorphism groups of graphs
#   Normaliz	Discrete convex geometry		(needs gmp, nauty, OpenMB)
#   frobby	Computations With Monomial Ideals	(needs gmp)
#   cddlib	Double Description Method of Motzkin	(needs gmp)
#   msolve	Multivariate polynomial system solver	(needs gmp, mpfr, flint)
#   mpsolve	Multiprecision Polynomial SOLVEr	(needs gmp, mpfr)
#   googletest	C++ unit-testing library
#   glpk	GNU Linear Programming Kit              (needs gmp)
#   givaro	prime field and algebraic computations	(needs gmp)
#  fflas_ffpack	Finite Field Linear Algebra Routines	(needs gmp, givaro + LAPACK)

set(LIBRARY_OPTIONS
  Eigen3 BDWGC MPFR MPFI NTL Flint Factory Frobby cddlib MPSolve
  GTest GLPK Givaro FFLAS_FFPACK Normaliz)

# A cached <Package>_DIR outranks CMAKE_PREFIX_PATH, so drop it for anything we
# intend to build ourselves before searching for it below.
string(TOUPPER "${BUILD_LIBRARIES}" BUILD_LIBRARIES)
foreach(_library IN LISTS LIBRARY_OPTIONS)
  string(TOUPPER "${_library}" _name)
  if(BUILD_LIBRARIES MATCHES "(ALL|ON)" OR "${_name}" IN_LIST BUILD_LIBRARIES)
    unset(${_library}_DIR CACHE)
  endif()
endforeach()

# Prior to 3.4.1, find_package for Eigen3 doesn't support version ranges
# but Ubuntu only has 3.4.0 right now, so we should support it
# For Eigen 5.0 and later, the way the version checking is setup, specifying
# a version of 3.4.0 or similar won't find version 5.0
find_package(Eigen3	3.4.0 PATHS ${M2_HOST_PREFIX} QUIET)
if(NOT EIGEN3_FOUND)
  find_package(Eigen3	3.4.1...5.0 PATHS ${M2_HOST_PREFIX})
  # FindEigen3 doesn't set EIGEN3_FOUND, and instead we should check
  # if the target Eigen3::Eigen is defined, so we set EIGEN3_FOUND
  # for compatibility with the rest of the build code
  if(TARGET Eigen3::Eigen)
    set(EIGEN3_FOUND TRUE)
  endif()
endif()
find_package(BDWGC	7.6.4)
find_package(MPFR	4.0.1)
find_package(MPFI	1.5.1)
find_package(NTL       10.5.0)
find_package(Flint	3.0.0)
find_package(Factory	4.4.0)
find_package(MPSolve	3.2.0)
find_package(Nauty	2.7.0)
find_package(Normaliz	3.8.0)
# TODO: add minimum version checks
find_package(EAntic	2.0.0 QUIET) # only needed when libnormaliz.so needs it
find_package(COCOA	QUIET) # only needed when libnormaliz.so needs it
find_package(MSolve	0.7.0)
find_package(Frobby	0.9.0)
find_package(CDDLIB)  # 0.94m?
find_package(GTest	1.16)
find_package(GLPK      4.59.0)

pkg_search_module(FFLAS_FFPACK	IMPORTED_TARGET	fflas-ffpack>=2.4.3)
pkg_search_module(GIVARO	IMPORTED_TARGET	givaro>=4.1.1)
# TODO: add FindModules for these two as well

###############################################################################
## Optional libraries:
#   LibXML2	libxml2-dev	libxml2-devel	N/A
#   MySQL	libmysql	mysql-devel	N/A
#   Python3	libpython3-dev	python3-libs	N/A

if(WITH_XML)
  find_package(LibXml2 2.9 REQUIRED)
  list(APPEND LIBRARIES_LIST LIBXML2)
endif()
if(WITH_SQL)
  find_package(SQLite3 3.0 REQUIRED)
  list(APPEND LIBRARIES_LIST SQLite3)
endif()
if(WITH_PYTHON)
  find_package(Python3 3.7 REQUIRED COMPONENTS Development)
  list(APPEND LIBRARIES_LIST Python3)
endif()

###############################################################################
## TODO: Do we still want these libraries?
#   fplll	Lattice algorithms using floating-point arithmetic	(uses gmp and mpfr)
#   linbox	Exact computational linear algebra	(needs fflas and givaro)
#   arb		arbitrary-precision ball arithmetic
## Requested by Greg Smith for future use:
#   cddplus	Double Description Method
#   lrslib	vertex enumeration/convex hull problems

###############################################################################
## Programs we can download and build:
#   4ti2	combinatorial problems on linear spaces		(needs gmp, glpk)
#   cohomCalg	sheaf cohomology for line bundles on toric varieties
#   msolve	solving multivariate polynomial systems		(needs gmp, mpfr, flint)
#   Gfan	Grobner fans and tropical varieties		(needs gmp, cddlib, factory)
#   lrslib	vertex enumeration/convex hull problems		(needs gmp)
#   CSDP	semidefinite programming problems		(needs LAPACK, OpenMP)
#   Nauty	automorphism groups of graphs and digraphs
#   Normaliz	affine monoids, lattice polytopes, and rational cones		(needs gmp, nauty, OpenMB)
#   TOPCOM	triangulations of point configurations and oriented matroids	(needs cddlib)
#   PALP	lattice polytopes, weight systems, and nef partitions

find_program(4TI2	NAMES	circuits 4ti2-circuits 4ti2_circuits)
find_program(COHOMCALG	NAMES	cohomcalg)
find_program(MSOLVE	NAMES	msolve)
find_program(GFAN	NAMES	gfan)
# gfanInterface checks the minimum gfan version (>= 0.8) at runtime.
# TODO: library or program?
find_program(LRSLIB	NAMES	lrs)
# TODO: check for alternatives as well: sdpa or mosek
find_program(CSDP	NAMES	csdp)
find_program(TOPCOM	NAMES	checkregularity topcom-checkregularity)
find_program(PALP	NAMES	poly.x)
# NOTE: we don't build the following by default, but some packages use them, so
# we provide targets build-polymake, build-bertini, build-phcpack for building them.
find_program(POLYMAKE	NAMES	polymake)
find_program(BERTINI	NAMES	bertini)
find_program(PHCPACK	NAMES	phc)
find_program(HOM4PS2	NAMES	hom4ps2) # TODO: http://www.math.nsysu.edu.tw/~leetsung/works/HOM4PS_soft.htm
# TODO: Maple and package convex

set(PROGRAM_OPTIONS 4ti2 cohomCalg msolve Gfan lrslib CSDP NAUTY_EXECUTABLE NORMALIZ_EXECUTABLE TOPCOM PALP)

###############################################################################
## List installed components and unset those that we wish to build ourselves
set(INSTALLED_LIBRARIES "")
set(INSTALLED_PROGRAMS "")

# Detect which libraries are installed, which we want to build, and which we have yet to build
foreach(_library IN LISTS LIBRARY_OPTIONS)
  string(TOUPPER "${BUILD_LIBRARIES}" BUILD_LIBRARIES)
  string(TOUPPER "${_library}" _name)
  if(${_name}_FOUND)
    if(${_library}_DIR MATCHES ${M2_HOST_PREFIX} OR
        ((${_name}_INCLUDE_DIR MATCHES ${M2_HOST_PREFIX} OR ${_name}_INCLUDE_DIRS MATCHES ${M2_HOST_PREFIX}) AND
	  (${_name}_LIBRARY MATCHES ${M2_HOST_PREFIX}    OR ${_name}_LIBRARIES MATCHES ${M2_HOST_PREFIX} OR
	    ${_name}_LIBDIR MATCHES ${M2_HOST_PREFIX})))
      # we built it
      list(APPEND INSTALLED_LIBRARIES ${_library})
    elseif(BUILD_LIBRARIES MATCHES "(ALL|ON)" OR "${_name}" IN_LIST BUILD_LIBRARIES)
      # exists on the system, but we want to build it
      unset(${_library}_DIR CACHE) # for Eigen3
      unset(${_name}_FOUND CACHE)  # for fflas_ffpack and givaro
      unset(${_name}_FOUND)        # for everything else
      unset(${_name}_LIBDIR CACHE)
      unset(${_name}_LIBRARY CACHE)
      unset(${_name}_LIBRARIES CACHE)
      unset(${_name}_INCLUDEDIR CACHE)
      unset(${_name}_INCLUDE_DIR CACHE)
      unset(${_name}_INCLUDE_DIRS CACHE)
      unset(${_name}_ROOT)
      # for GTest:
      unset(${_name}_MAIN_LIBRARY CACHE)
      unset(${_name}_MAIN_LIBRARY_DEBUG CACHE)
      unset(${_name}_LIBRARY_DEBUG CACHE)
      unset(${_name}_LIBRARY CACHE)
    else()
      # exists on the system
    endif()
  else()
    # was not found
  endif()
endforeach()

# Detect which programs are installed, which we want to build, and which we have yet to build
foreach(_program IN LISTS PROGRAM_OPTIONS)
  string(TOUPPER "${BUILD_PROGRAMS}" BUILD_PROGRAMS)
  string(TOUPPER "${_program}" _name)
  if(EXISTS ${${_name}})
    if(${_name} MATCHES ${M2_INSTALL_PROGRAMSDIR})
      # we built it
      list(APPEND INSTALLED_PROGRAMS ${_program})
    elseif(BUILD_PROGRAMS MATCHES "(ALL|ON)" OR "${_name}" IN_LIST BUILD_PROGRAMS)
      # exists on the system, but we want to build it
      unset(${_name} CACHE) # Unlike libraries, programs are set in cache
    else()
      # exists on the system
    endif()
  else()
    # was not found
    unset(${_name} CACHE)
  endif()
endforeach()

###############################################################################
## Check that found libraries can be linked to catch linking conflicts early.
# When a conflict is detected, default to building all involved libraries.
# TIP: cmake --debug-trycompile keeps the temporary sources and binaries
option(CHECK_LIBRARY_COMPATIBILITY "Check for library incompatibilities" ON)

set(CMAKE_REQUIRED_LIBRARIES "")
set(CMAKE_REQUIRED_INCLUDES "")
set(CHECKED_LIBRARIES "")

if(CHECK_LIBRARY_COMPATIBILITY)
  message(CHECK_START " Checking library compatibility")

  foreach(LIB IN LISTS LIBRARIES_LIST)
    if(${LIB}_FOUND)
      list(APPEND CMAKE_REQUIRED_LIBRARIES ${${LIB}_LIBRARIES})
      list(APPEND CHECKED_LIBRARIES ${LIB})
    endif()
  endforeach()

  foreach(LIB IN LISTS PKGLIB_LIST)
    if(${LIB}_FOUND)
      list(APPEND CMAKE_REQUIRED_LIBRARIES PkgConfig::${LIB})
      list(APPEND CHECKED_LIBRARIES ${LIB})
    endif()
  endforeach()

  check_cxx_source_compiles([[int main(){return 0;}]] LIBRARY_COMPATIBILITY
    FAIL_REGEX "conflict")

  if(NOT LIBRARY_COMPATIBILITY)
    message(CHECK_FAIL " Detected library incompatibilities; rerun the build-libraries target")
    foreach(LIB IN LISTS CHECKED_LIBRARIES)
      unset(${LIB}_FOUND)
    endforeach()
  else()
    message(CHECK_PASS " Libraries are compatible!")
  endif()

  unset(LIBRARY_COMPATIBILITY CACHE)
endif()

unset(CMAKE_REQUIRED_LIBRARIES)
unset(CMAKE_REQUIRED_INCLUDES)

###############################################################################
## Set several library related definitions

if(FACTORY_FOUND)
  set(CMAKE_REQUIRED_INCLUDES "${FACTORY_INCLUDE_DIR}")
  # whether factory was built with --enable-streamio
  check_cxx_source_compiles([[#include <factory/factory.h>
    int main(){Variable x; x = Variable(); std::cout << x;return 0;}]] FACTORY_STREAMIO)
else()
  unset(FACTORY_STREAMIO CACHE)
endif()

if(FLINT_FOUND)
  set(CMAKE_REQUIRED_INCLUDES "${FLINT_INCLUDE_DIR};${GMP_INCLUDE_DIRS}")
  check_include_files(flint/nmod.h HAVE_FLINT_NMOD_H)
  check_include_files(flint/arb.h  HAVE_FLINT_ARB_H)
  set(CMAKE_REQUIRED_LIBRARIES ${FLINT_LIBRARIES})
  check_function_exists(flint_rand_init HAVE_FLINT_RAND_INIT)
else()
  unset(HAVE_FLINT_NMOD_H CACHE)
  unset(HAVE_FLINT_ARB_H  CACHE)
  unset(HAVE_FLINT_RAND_INIT CACHE)
endif()

if(FROBBY_FOUND)
  set(CMAKE_REQUIRED_INCLUDES "${FROBBY_INCLUDE_DIR};${GMP_INCLUDE_DIRS}")
  # whether frobby has constants::version <0.9.4 or frobby_version >=0.9.4
  # TODO: remove when frobby is updated above 0.9.4 everywhere
  check_cxx_source_compiles([[#include <frobby.h>
    int main(){frobby_version;return 0;}]] HAVE_FROBBY_VERSION)
else()
  unset(HAVE_FROBBY_VERSION CACHE)
endif()

if(FFI_FOUND)
  set(CMAKE_REQUIRED_LIBRARIES "${FFI_LIBRARIES}")
  check_function_exists(ffi_get_struct_offsets HAVE_FFI_GET_STRUCT_OFFSETS)
else()
  unset(HAVE_FFI_GET_STRUCT_OFFSETS CACHE)
endif()

if(NORMALIZ_FOUND)
  set(CMAKE_REQUIRED_INCLUDES "${NORMALIZ_INCLUDE_DIR}")
  check_symbol_exists(ENFNORMALIZ "libnormaliz/nmz_config.h" HAVE_ENFNORMALIZ)
  check_symbol_exists(NMZ_NAUTY   "libnormaliz/nmz_config.h" HAVE_NMZ_NAUTY)
  check_symbol_exists(NMZ_COCOA   "libnormaliz/nmz_config.h" HAVE_NMZ_COCOA)
  if(HAVE_ENFNORMALIZ)
    list(TRANSFORM LIBRARIES_LIST REPLACE NORMALIZ "NORMALIZ;EANTIC")
  endif()
  if(HAVE_NMZ_NAUTY)
    list(TRANSFORM LIBRARIES_LIST REPLACE NORMALIZ "NORMALIZ;NAUTY")
  endif()
  if(HAVE_NMZ_COCOA)
    list(TRANSFORM LIBRARIES_LIST REPLACE NORMALIZ "NORMALIZ;COCOA")
  endif()
else()
  unset(HAVE_ENFNORMALIZ CACHE)
  unset(HAVE_NMZ_NAUTY CACHE)
  unset(HAVE_NMZ_COCOA CACHE)
endif()
