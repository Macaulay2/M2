# Macaulay2 macOS DMG builder
#
# Targets:
#   all   -- configure, build, install, bundle deps, create DMG
#   check -- mount and test the DMG
#
# Variables (set via environment or make command line):
#   WORKSPACE         -- repository root (staging/ lives here; default: three levels up)
#   ARCH              -- arm64 or x86_64 (default: current machine architecture)
#   DEPLOYMENT_TARGET -- minimum macOS version (default: 15.0)
#   RUNNER_TEMP       -- scratch directory for DMG staging and testing (default: /tmp)
#   DMG_REVISION      -- revision of the DMG for a given M2 version (default: 1)
#   FACTORY_PREFIX    -- where factory is installed (default: brew --prefix factory)
#   GFTABLES_SRC      -- gftables directory to bundle (default: $(FACTORY_PREFIX)/share/factory/gftables)
#   GFTABLES_REL      -- where they go inside the prefix (default: share/Macaulay2/Core/factory)
#   BUNDLED_LIBS      -- if nonempty, have M2 build its libraries and programs from source
#                        instead of using Homebrew's (default: empty)
#   DEPS_PREFIX       -- where the deps target installs (default: $(RUNNER_TEMP)/deps)

SHELL       := /bin/bash
.SHELLFLAGS := -e -o pipefail -c
# .ONESHELL is required: the bundle target defines bash functions that are
# called later in the same recipe.
#
# GNU make 3.82 or later is required, for both .ONESHELL and .SHELLFLAGS.
# macOS ships 3.81 as /usr/bin/make and it ignores both silently -- recipes
# then run one shell per line with neither -e nor pipefail, which breaks
# multi-line shell constructs in confusing ways.  Every workflow job running
# this makefile installs make from Homebrew for that reason.
.ONESHELL:

SRCDIR      := $(abspath ../..)
BUILDDIR    := $(abspath ../build)

WORKSPACE         ?= $(abspath ../../..)
ARCH              ?= $(shell uname -m)
DEPLOYMENT_TARGET ?= 15.0
# Every recipe needs this, including the library builds that "make build"
# configures.  Without it, libtool 2.4.6 (as shipped with gmp and glpk) links
# with -flat_namespace on darwin2x, and the Xcode 16 linker then sends gmp's
# assembly branches into the middle of mpn_divrem_1 to the wrong addresses.
export MACOSX_DEPLOYMENT_TARGET := $(DEPLOYMENT_TARGET)
RUNNER_TEMP       ?= /tmp
# Bump when rebuilding the DMG for an M2 version that has already been
# released; it appears in the DMG filename only, not in the volume name or the
# installed directory.
DMG_REVISION      ?= 1

M2_VERSION   := $(shell cat $(SRCDIR)/VERSION)
PKG_NAME     := Macaulay2-$(M2_VERSION)
PKG          := $(WORKSPACE)/staging/$(PKG_NAME)
DMG          := $(WORKSPACE)/$(PKG_NAME)-$(DMG_REVISION)-$(ARCH)-macOS.dmg
LIB_DIR      := $(PKG)/lib/Macaulay2/lib
PROGRAMS_DIR := $(PKG)/libexec/Macaulay2/bin
BREW         := $(shell brew --prefix)
NCPU         := $(shell sysctl -n hw.logicalcpu)

# Factory's finite field addition tables.  Homebrew's factory keeps them
# outside our prefix, so we stage a copy inside the DMG and tell configure to
# record a ${prefix}-relative path; otherwise the absolute Homebrew path gets
# compiled into M2-binary and M2 fails to start on machines without Homebrew.
# See https://github.com/Macaulay2/M2/issues/4596.
FACTORY_PREFIX   ?= $(shell brew --prefix factory 2>/dev/null)
GFTABLES_SRC     ?= $(FACTORY_PREFIX)/share/factory/gftables
GFTABLES_REL     ?= share/Macaulay2/Core/factory
GFTABLES_STAGING := $(BUILDDIR)/usr-dist/common/$(GFTABLES_REL)
# What configure records in the layout, e.g. ${datadir}/Macaulay2/Core/factory/.
# It has to stay under $(datadir) and be written with an unexpanded ${datadir}
# so that configure normalizes it to a ${prefix}-relative path.
GFTABLESDIR      := $${datadir}/$(patsubst share/%,%,$(GFTABLES_REL))/

F77          := gfortran-14
FC           := gfortran-14
DMG_STAGING      := $(RUNNER_TEMP)/dmg-root
MOUNT_DIR        := $(RUNNER_TEMP)/M2-dmg
INSTALL_DIR      := $(RUNNER_TEMP)/M2-installed
INSTALLED_STAMP  := $(INSTALL_DIR)/.installed

# ----------------------
#   Building the libraries ourselves
# ----------------------

# Homebrew no longer builds bottles for Intel (it is Tier 3 there), so the
# x86_64 DMG sets BUNDLED_LIBS and has M2's own build system download and
# build the libraries and programs below instead.  Name them all explicitly,
# since otherwise configure uses any it finds on the runner, e.g., the gmp and
# mpfr that come with the preinstalled gcc.
BUNDLED_LIBS ?=
BUILD_LIBRARIES := gc gdbm gmp mpfr mpfi readline ntl flint factory mpsolve \
    frobby glpk cddlib fplll givaro fflas_ffpack tbb memtailor mathic \
    mathicgb eigen normaliz 4ti2 gfan csdp nauty lrslib topcom cohomcalg msolve

# M2 cannot build these four, so the deps target builds them into
# DEPS_PREFIX.  They are static, except libomp, which the bundle target picks
# up like any other dylib.
DEPS_PREFIX     ?= $(RUNNER_TEMP)/deps
DEPS_SRC        := $(RUNNER_TEMP)/deps-src
LLVM_VERSION    := 23.1.6
BOOST_VERSION   := 1.92.0
LIBFFI_VERSION  := 3.8.1
JANSSON_VERSION := 2.15.1

ifneq ($(BUNDLED_LIBS),)
# A factory we build ourselves installs the gftables in the right place and
# configure records a relative path to them on its own.
LIB_OPTIONS := --enable-build-libraries="$(BUILD_LIBRARIES)" --with-boost=$(DEPS_PREFIX)
GFTABLES    :=
DEPS_SEARCH := -s "$(DEPS_PREFIX)/lib"
else
LIB_OPTIONS := --with-system-libs GFTABLESDIR='$(GFTABLESDIR)'
GFTABLES    := gftables
endif

.PHONY: all deps gftables configure build install programs bundle dmg install-dmg run-basic-tests run-core-tests run-package-tests check

all: dmg

# ----------------------
#   Build what M2 cannot (BUNDLED_LIBS only)
# ----------------------

# libomp is built from LLVM's runtimes tree, which needs only a few top-level
# directories of llvm-project; third-party/unittest is among them because
# openmp adds its unit tests unconditionally.  Of boost we need the headers
# and the regex library; configure falls back to header-only stacktrace.
deps:
	mkdir -p $(DEPS_SRC) $(DEPS_PREFIX)
	cd $(DEPS_SRC)

	llvm=llvm-project-$(LLVM_VERSION).src
	curl -fsSL https://github.com/llvm/llvm-project/releases/download/llvmorg-$(LLVM_VERSION)/$$llvm.tar.xz \
	    | tar -xJf - --include="$$llvm/"{cmake,llvm/cmake,llvm/utils,openmp,runtimes,third-party/unittest}"/*"
	cmake -S $$llvm/runtimes -B $$llvm/build -DLLVM_ENABLE_RUNTIMES=openmp \
	    -DCMAKE_BUILD_TYPE=Release -DCMAKE_INSTALL_PREFIX=$(DEPS_PREFIX) \
	    -DCMAKE_INSTALL_NAME_DIR=$(DEPS_PREFIX)/lib -DLIBOMP_INSTALL_ALIASES=OFF
	cmake --build $$llvm/build -j$(NCPU)
	cmake --install $$llvm/build

	curl -fsSL https://github.com/boostorg/boost/releases/download/boost-$(BOOST_VERSION)/boost-$(BOOST_VERSION)-b2-nodocs.tar.xz \
	    | tar -xJf -
	cd boost-$(BOOST_VERSION)
	./bootstrap.sh --prefix=$(DEPS_PREFIX) --with-libraries=regex
	./b2 -j$(NCPU) link=static variant=release install
	cd ..

	curl -fsSL https://github.com/libffi/libffi/releases/download/v$(LIBFFI_VERSION)/libffi-$(LIBFFI_VERSION).tar.gz \
	    | tar -xzf -
	cd libffi-$(LIBFFI_VERSION)
	./configure --prefix=$(DEPS_PREFIX) --disable-shared --disable-docs
	$(MAKE) -j$(NCPU) install
	cd ..

	curl -fsSL https://github.com/akheron/jansson/releases/download/v$(JANSSON_VERSION)/jansson-$(JANSSON_VERSION).tar.gz \
	    | tar -xzf -
	cd jansson-$(JANSSON_VERSION)
	./configure --prefix=$(DEPS_PREFIX) --disable-shared
	$(MAKE) -j$(NCPU) install

# ----------------------
#   Stage Factory's gftables
# ----------------------

# The staging area is where the M2 that runs during the build looks for the
# tables, and "make install" ships only what has been staged.

gftables:
	test -d "$(GFTABLES_SRC)" || \
	    { echo "error: gftables not found at $(GFTABLES_SRC)" >&2; exit 1; }
	mkdir -p $(GFTABLES_STAGING)
	cp -RL $(GFTABLES_SRC) $(GFTABLES_STAGING)/

# ----------------------
#   Configure Macaulay2
# ----------------------

configure:
	mkdir -p $(BUILDDIR)
	cd $(BUILDDIR) && $(SRCDIR)/autogen.sh
	cd $(BUILDDIR) && F77=$(F77) FC=$(FC) \
	    $(SRCDIR)/configure \
	    --prefix=$(PKG) \
	    $(LIB_OPTIONS) \
	    --with-fplll --without-python \
	    --enable-documentation=download

# ----------------------
#   Build Macaulay2
# ----------------------

build: configure $(GFTABLES)
	$(MAKE) -C $(BUILDDIR) -j$(NCPU)

# ----------------------
#   Install Macaulay2
# ----------------------

install: build
	$(MAKE) -C $(BUILDDIR) install

# ----------------------
#   Copy external programs from Homebrew
# ----------------------

programs: install
	mkdir -p $(PROGRAMS_DIR)
	for formula in 4ti2 cohomcalg csdp gfan lrs msolve nauty normaliz palp topcom; do
	    prefix=$$(brew --prefix "$$formula" 2>/dev/null) || continue
	    for bin in "$$prefix/bin/"*; do
	        dst="$(PROGRAMS_DIR)/$$(basename "$$bin")"
	        if [ -f "$$bin" ] && [ ! -f "$$dst" ]; then
	            cp "$$bin" "$$dst"
	        fi
	    done
	done
	# phcpack and bertini are not on Homebrew; they are pre-staged by the
	# workflow into RUNNER_TEMP.  Include each only if it was staged.
	#
	# These two go in bin/ rather than alongside the programs above, because
	# PHCpack.m2 and Bertini.m2 look up their program with the shell rather
	# than findProgram and so need it on the user's PATH.  bin/ is the
	# directory the DMG tells users to add; $(PROGRAMS_DIR) is only ever
	# searched by findProgram.
	for prog in phc bertini; do
	    src="$(RUNNER_TEMP)/$$prog"
	    dst="$(PKG)/bin/$$prog"
	    if [ -f "$$src" ] && [ ! -f "$$dst" ]; then
	        cp "$$src" "$$dst"
	    fi
	done

# ----------------------
#   Bundle non-system dylibs
# ----------------------

bundle: programs
	mkdir -p $(LIB_DIR)

	# Pre-copy non-system Homebrew deps that are referenced via @rpath/,
	# @executable_path/, or absolute paths so dylibbundler can find them.
	prefill_from_homebrew() {
	    otool -L "$$1" 2>/dev/null | tail -n +2 | awk '{print $$1}' | while read -r ref; do
	        depname=$$(basename "$$ref")
	        if [ -f "$(LIB_DIR)/$$depname" ]; then continue; fi
	        case "$$ref" in
	            /usr/lib/*|/System/*) continue ;;
	            "$(PKG)"*) continue ;;
	            @executable_path/*|@loader_path/*|@rpath/*)
	                src=$$(ls "$(BREW)/opt/"*"/lib/$$depname" "$(BREW)/lib/$$depname" 2>/dev/null | head -1 || true)
	                ;;
	            /*)
	                [ -f "$$ref" ] && src="$$ref" || continue
	                ;;
	            *) continue ;;
	        esac
	        [ -n "$$src" ] || continue
	        cp "$$src" "$(LIB_DIR)/$$depname"
	        chmod +w "$(LIB_DIR)/$$depname"
	        echo "Pre-copied: $$depname"
	    done
	}

	# Pass 1: scan executables and installed dylibs.
	for exe in "$(PKG)/bin/"* "$(PKG)/libexec/Macaulay2/bin/"*; do
	    [ -f "$$exe" ] && file "$$exe" | grep -q "Mach-O" || continue
	    prefill_from_homebrew "$$exe"
	done
	find "$(PKG)/lib" -name "*.dylib" -not -type l 2>/dev/null | while read -r dylib; do
	    prefill_from_homebrew "$$dylib"
	done

	# Pass 2: transitive deps of the libs we just copied.
	for dylib in "$(LIB_DIR)/"*; do
	    [ -f "$$dylib" ] && file "$$dylib" | grep -q "Mach-O" || continue
	    prefill_from_homebrew "$$dylib"
	done

	# Run dylibbundler, then strip all LC_RPATH entries and replace with
	# exactly one pointing to lib/Macaulay2/lib/.
	bundle_exe() {
	    local exe="$$1" rpath="$$2"
	    file "$$exe" | grep -q "Mach-O" || return 0
	    dylibbundler -of -b -x "$$exe" -d "$(LIB_DIR)" -p "@rpath/" \
	        -s "$(BREW)/lib" -s "$$(brew --prefix libomp)/lib" \
	        -s "$$(brew --prefix readline)/lib" $(DEPS_SEARCH) -s "$(LIB_DIR)" \
	        --overwrite-files
	    while IFS= read -r rp; do
	        install_name_tool -delete_rpath "$$rp" "$$exe" 2>/dev/null || true
	    done < <(otool -l "$$exe" | awk '/LC_RPATH/{found=1} found && /path /{print $$2; found=0}')
	    install_name_tool -add_rpath "$$rpath" "$$exe"
	}

	echo "=== lib/Macaulay2/lib/ after prefill, before dylibbundler ===" && ls -la "$(LIB_DIR)/" || echo "(empty)"

	# bin/ executables: @executable_path/../lib/Macaulay2/lib/
	for exe in "$(PKG)/bin/"*; do
	    [ -f "$$exe" ] && [ -x "$$exe" ] && [ ! -L "$$exe" ] || continue
	    bundle_exe "$$exe" @executable_path/../lib/Macaulay2/lib/
	done

	# libexec/Macaulay2/bin/ executables: three levels up to lib/Macaulay2/lib/
	for exe in "$(PKG)/libexec/Macaulay2/bin/"*; do
	    [ -f "$$exe" ] && [ -x "$$exe" ] && [ ! -L "$$exe" ] || continue
	    bundle_exe "$$exe" @executable_path/../../../lib/Macaulay2/lib/
	done

	# Rewrite @rpath/libXXX load commands in bin/ executables to direct
	# @executable_path/... paths (they have -headerpad_max_install_names).
	for exe in "$(PKG)/bin/"*; do
	    [ -f "$$exe" ] && [ -x "$$exe" ] && [ ! -L "$$exe" ] || continue
	    file "$$exe" | grep -q "Mach-O" || continue
	    otool -L "$$exe" 2>/dev/null | tail -n +2 | awk '{print $$1}' | while read -r dep; do
	        case "$$dep" in @rpath/*)
	            depname=$$(basename "$$dep")
	            [ -f "$(LIB_DIR)/$$depname" ] || continue
	            want="@executable_path/../lib/Macaulay2/lib/$$depname"
	            install_name_tool -change "$$dep" "$$want" "$$exe" 2>/dev/null || true
	            echo "  fix_rpath: $$(basename "$$exe"): $$dep -> $$want"
	            ;;
	        esac
	    done
	done

	# Fix dylib-to-dylib references, then remove @rpath/ LC_RPATH entries
	# that would cause a circular dyld reference.  dylibbundler rewrites every
	# original LC_RPATH to @rpath/, so there may be several identical ones
	# (which dyld refuses to load), and -delete_rpath only removes one per call.
	#
	# Leave the existing signatures alone: install_name_tool edits signed
	# files with just a warning, and everything is re-signed below.  Running
	# codesign --remove-signature first left some files (e.g., Homebrew's
	# libboost_regex on the macos-15 runner) with a __LINKEDIT segment that
	# install_name_tool then refused to process.
	for dylib in "$(LIB_DIR)/"*; do
	    [ -f "$$dylib" ] && [ ! -L "$$dylib" ] && file "$$dylib" | grep -q "Mach-O" || continue
	    libname=$$(basename "$$dylib")
	    echo "  fix_dylib: $$libname"
	    install_name_tool -id "@loader_path/$$libname" "$$dylib"
	    while IFS= read -r rp; do
	        case "$$rp" in @rpath|@rpath/)
	            install_name_tool -delete_rpath "$$rp" "$$dylib"
	            ;;
	        esac
	    done < <(otool -l "$$dylib" | awk '/LC_RPATH/{found=1} found && /path /{print $$2; found=0}')
	    otool -L "$$dylib" | tail -n +2 | awk '{print $$1}' | while read -r dep; do
	        depname=$$(basename "$$dep")
	        [ -f "$(LIB_DIR)/$$depname" ] || continue
	        if [ "$$dep" = "@loader_path/$$depname" ]; then continue; fi
	        install_name_tool -change "$$dep" "@loader_path/$$depname" "$$dylib"
	    done
	done

	# Re-sign everything with an ad-hoc signature.
	for f in "$(LIB_DIR)/"* "$(PKG)/bin/"* "$(PKG)/libexec/Macaulay2/bin/"*; do
	    [ -f "$$f" ] && file "$$f" | grep -q "Mach-O" || continue
	    codesign --force --sign - "$$f" 2>/dev/null || true
	done

	# Catch any dylib the pass above missed here rather than as a dyld
	# failure when M2 starts.
	bad=0
	for dylib in "$(LIB_DIR)/"*; do
	    [ -f "$$dylib" ] && [ ! -L "$$dylib" ] && file "$$dylib" | grep -q "Mach-O" || continue
	    libname=$$(basename "$$dylib")
	    id=$$(otool -D "$$dylib" | tail -n +2)
	    if [ "$$id" != "@loader_path/$$libname" ]; then
	        echo "error: $$libname has install name $$id" >&2
	        bad=1
	    fi
	    nrpath=$$(otool -l "$$dylib" | awk '/LC_RPATH/{found=1} found && /path /{if ($$2 == "@rpath" || $$2 == "@rpath/") n++; found=0} END{print n+0}')
	    if [ "$$nrpath" -gt 0 ]; then
	        echo "error: $$libname still has $$nrpath @rpath LC_RPATH entries" >&2
	        bad=1
	    fi
	done
	[ "$$bad" = 0 ]

	# Unversioned aliases, e.g., libmpfi.dylib -> libmpfi.0.dylib.  bin/M2
	# puts this directory on DYLD_LIBRARY_PATH, so dlopen finds libraries
	# here by leaf name, but dylibbundler copies only the versioned files.
	# These are the ones packages ask for by name: ForeignFunctions opens
	# mpfi and Padic opens flint.  mpfr is not used by any test, but the
	# ForeignFunctions documentation opens it, so include it as well and
	# let users run the examples.  Done after signing so that the passes
	# above skip the symlinks.
	for name in mpfi flint mpfr; do
	    versioned=$$(ls "$(LIB_DIR)/lib$$name."*.dylib 2>/dev/null | head -1 || true)
	    [ -n "$$versioned" ] || continue
	    ln -sf "$$(basename "$$versioned")" "$(LIB_DIR)/lib$$name.dylib"
	done

	echo "=== lib/Macaulay2/lib/ after bundling ===" && ls -la "$(LIB_DIR)/"
	echo "=== M2-binary rpaths ===" && otool -l "$(PKG)/bin/M2-binary" | grep -A2 LC_RPATH
	echo "=== M2-binary load commands ===" && otool -L "$(PKG)/bin/M2-binary"

# ----------------------
#   Package into a DMG
# ----------------------

dmg: bundle
	mkdir -p $(DMG_STAGING)
	cp -r $(PKG) $(DMG_STAGING)/
	ln -sf /Applications $(DMG_STAGING)/Applications
	hdiutil create \
	    -volname $(PKG_NAME) \
	    -srcfolder $(DMG_STAGING) \
	    -ov -format UDZO \
	    $(DMG)

# ----------------------
#   Install the DMG for testing
# ----------------------

install-dmg: $(INSTALLED_STAMP)

$(INSTALLED_STAMP):
	mkdir -p $(MOUNT_DIR) $(INSTALL_DIR)
	hdiutil attach $(DMG) -nobrowse -readonly -mountpoint $(MOUNT_DIR)
	ditto $(MOUNT_DIR)/$(PKG_NAME) $(INSTALL_DIR)
	hdiutil detach $(MOUNT_DIR)
	echo "=== $(INSTALL_DIR)/lib/Macaulay2/lib/ after ditto ===" && \
	    ls -la $(INSTALL_DIR)/lib/Macaulay2/lib/ || echo "(missing)"
	echo "=== M2-binary rpaths in install ===" && \
	    otool -l $(INSTALL_DIR)/bin/M2-binary | grep -A2 LC_RPATH
	echo "=== gftables in install ===" && \
	    grep -n '"factory gftables"' $(INSTALL_DIR)/share/Macaulay2/Core/startup.m2
	test -f $(INSTALL_DIR)/$(GFTABLES_REL)/gftables/961 || \
	    { echo "error: gftables missing from the DMG" >&2; exit 1; }
	if grep -Eq '"factory gftables" *=> *"/' $(INSTALL_DIR)/share/Macaulay2/Core/startup.m2; then
	    echo "error: an absolute gftables path was baked into the DMG" >&2
	    exit 1
	fi
	touch $(INSTALLED_STAMP)

# ----------------------
#   Test the DMG
# ----------------------

# Run M2 the way the DMG tells users to, with bin/ on the PATH.  Invoking it
# by absolute path instead would leave PHCpack.m2 and Bertini.m2 unable to
# find phc and bertini, since they look with the shell rather than
# findProgram, and both would quietly skip their tests.
M2_INSTALLED := PATH="$(INSTALL_DIR)/bin:$$PATH" $(INSTALL_DIR)/bin/M2 -q

run-basic-tests: $(INSTALLED_STAMP)
	$(M2_INSTALLED) --check 1

run-core-tests: $(INSTALLED_STAMP)
	$(M2_INSTALLED) --check 2

run-package-tests: $(INSTALLED_STAMP)
	$(M2_INSTALLED) --check 3

check: run-basic-tests run-core-tests run-package-tests
