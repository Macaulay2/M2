# ===========================================================================
#   Based on https://www.gnu.org/software/autoconf-archive/ax_blas.html
# ===========================================================================
#
# SYNOPSIS
#
#   M2_BLAS([ACTION-IF-FOUND[, ACTION-IF-NOT-FOUND]])
#
# DESCRIPTION
#
#   This macro looks for a library that implements the BLAS linear-algebra
#   interface (see http://www.netlib.org/blas/). On success, it sets the
#   BLAS_LIBS output variable to hold the requisite library linkages.
#
#   To link with BLAS, you should link with:
#
#     $BLAS_LIBS $LIBS
#
#   in that order.
#
#   This is a modified version of AX_BLAS (serial 21) from the Autoconf
#   Archive that does not need a Fortran compiler. Instead of using one to
#   determine how Fortran symbols are named, it assumes the usual convention
#   of lowercase names with a trailing underscore (e.g., dgemm_), which is
#   what the Macaulay2 engine calls. Libraries for obsolete platforms have
#   been dropped, and pkg-config is consulted for the common
#   implementations.
#
#   Many libraries are searched for, from FlexiBLAS and OpenBLAS to MKL and
#   Accelerate. The user may also use --with-blas=<lib> in order to use some
#   specific BLAS library <lib>, or set the BLAS_LIBS environment variable.
#   A static BLAS library may additionally need its Fortran runtime
#   library, e.g., --with-blas="/path/to/libopenblas.a -lgfortran".
#
#   ACTION-IF-FOUND is a list of shell commands to run if a BLAS library is
#   found, and ACTION-IF-NOT-FOUND is a list of commands to run it if it is
#   not found. If ACTION-IF-FOUND is not specified, the default action will
#   define HAVE_BLAS.
#
# LICENSE
#
#   Copyright (c) 2008 Steven G. Johnson <stevenj@alum.mit.edu>
#   Copyright (c) 2019 Geoffrey M. Oxberry <goxberry@gmail.com>
#   Copyright (c) 2026 The Macaulay2 authors
#
#   This program is free software: you can redistribute it and/or modify it
#   under the terms of the GNU General Public License as published by the
#   Free Software Foundation, either version 3 of the License, or (at your
#   option) any later version.
#
#   This program is distributed in the hope that it will be useful, but
#   WITHOUT ANY WARRANTY; without even the implied warranty of
#   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General
#   Public License for more details.
#
#   You should have received a copy of the GNU General Public License along
#   with this program. If not, see <https://www.gnu.org/licenses/>.
#
#   As a special exception, the respective Autoconf Macro's copyright owner
#   gives unlimited permission to copy, distribute and modify the configure
#   scripts that are the output of Autoconf when processing the Macro. You
#   need not follow the terms of the GNU General Public License when using
#   or distributing such scripts, even though portions of the text of the
#   Macro appear in them. The GNU General Public License (GPL) does govern
#   all other use of the material that constitutes the Autoconf Macro.
#
#   This special exception to the GPL applies to versions of the Autoconf
#   Macro released by the Autoconf Archive. When you make and distribute a
#   modified version of the Autoconf Macro, you may extend this special
#   exception to the GPL to apply to your modified version as well.

# _M2_LINALG_TRY(FUNCTIONS, LIBRARIES, [ACTION-IF-FOUND], [ACTION-IF-NOT-FOUND])
# ------------------------------------------------------------------------------
# Check whether all of the whitespace-separated FUNCTIONS can be linked using
# LIBRARIES (or using just $LIBS when LIBRARIES is empty).  Unlike
# AC_CHECK_LIB, the result is not cached, since the same functions are looked
# for in many combinations of libraries.
AC_DEFUN([_M2_LINALG_TRY], [
	m2_linalg_save_LIBS="$LIBS"; LIBS="$2 $LIBS"
	AC_MSG_CHECKING([for $1 in m4_default([$2], [default libraries])])
	AC_LINK_IFELSE([AC_LANG_PROGRAM(
		[m4_foreach_w([m2_linalg_func], [$1], [char m2_linalg_func ();
])],
		[m4_foreach_w([m2_linalg_func], [$1], [m2_linalg_func ();
])])],
		[m2_linalg_ok=yes], [m2_linalg_ok=no])
	AC_MSG_RESULT([$m2_linalg_ok])
	LIBS="$m2_linalg_save_LIBS"
	AS_IF([test $m2_linalg_ok = yes], [$3], [$4])
])

# _M2_LINALG_PKG_LIBS(MODULE)
# ---------------------------
# Set m2_linalg_libs to the libraries pkg-config gives for MODULE, or to
# -lMODULE if pkg-config does not know about it.
AC_DEFUN([_M2_LINALG_PKG_LIBS], [
	if $PKG_CONFIG --exists $1; then
		m2_linalg_libs=`$PKG_CONFIG --libs $1`
	else
		m2_linalg_libs=-l$1
	fi
])

AC_DEFUN([M2_BLAS], [
AC_PREREQ([2.55])
AC_REQUIRE([AC_CANONICAL_HOST])
AC_LANG_PUSH([C])
m2_blas_ok=no

AC_ARG_WITH(blas,
	[AS_HELP_STRING([--with-blas=<lib>], [use BLAS library <lib> (a static one may also need -lgfortran)])])
case $with_blas in
	yes | "") ;;
	no) m2_blas_ok=disable ;;
	-* | */* | *.a | *.so | *.so.* | *.dylib | *.dylib.* | *.o)
		BLAS_LIBS="$with_blas"
	;;
	*) BLAS_LIBS="-l$with_blas" ;;
esac

# First, check BLAS_LIBS environment variable
if test $m2_blas_ok = no; then
if test "x$BLAS_LIBS" != x; then
	_M2_LINALG_TRY([dgemm_], [$BLAS_LIBS], [m2_blas_ok=yes], [BLAS_LIBS=""])
fi
fi

# BLAS linked to by default?  (happens on some supercomputers)
if test $m2_blas_ok = no; then
	_M2_LINALG_TRY([dgemm_], [], [m2_blas_ok=yes])
fi

# BLAS in FlexiBLAS (default on FC33+ and RHEL9+), OpenBLAS, or BLIS
# (multithreaded AMD AOCL-BLAS first)?
# Ask pkg-config first, in case the library is not in the default search path.
for m2_blas_lib in flexiblas openblas blis-mt blis; do
	if test $m2_blas_ok = no; then
		_M2_LINALG_PKG_LIBS([$m2_blas_lib])
		_M2_LINALG_TRY([dgemm_], [$m2_linalg_libs],
			[m2_blas_ok=yes; BLAS_LIBS="$m2_linalg_libs"])
	fi
done

# BLAS in ATLAS library? (http://math-atlas.sourceforge.net/)
# Older versions provide separate libraries, newer ones libtatlas
# (threaded) and libsatlas (serial).
for m2_blas_libs in "-lcblas -lf77blas -latlas" "-ltatlas" "-lsatlas"; do
	if test $m2_blas_ok = no; then
		_M2_LINALG_TRY([dgemm_], [$m2_blas_libs],
			[m2_blas_ok=yes; BLAS_LIBS="$m2_blas_libs"])
	fi
done

# BLAS in Intel MKL library?  Without a Fortran compiler to tell us which
# interface layer to use, we prefer the gfortran one (the two differ only in
# how complex-valued functions return their values).
case $host_cpu in
	x86_64) m2_blas_mkl="mkl_gf_lp64 mkl_intel_lp64" ;;
	i?86) m2_blas_mkl="mkl_gf mkl_intel" ;;
	*) m2_blas_mkl="" ;;
esac
for m2_blas_lib in $m2_blas_mkl; do
	if test $m2_blas_ok = no; then
		m2_blas_libs="-l$m2_blas_lib -lmkl_sequential -lmkl_core -lpthread -lm -ldl"
		_M2_LINALG_TRY([dgemm_], [$m2_blas_libs],
			[m2_blas_ok=yes; BLAS_LIBS="$m2_blas_libs"])
	fi
done
# MKL single dynamic library
if test $m2_blas_ok = no; then
	_M2_LINALG_TRY([dgemm_], [-lmkl_rt],
		[m2_blas_ok=yes; BLAS_LIBS="-lmkl_rt"])
fi

# BLAS in Arm Performance Libraries?
case $host_cpu in
	aarch64 | arm64) m2_blas_armpl="armpl_lp64 armpl" ;;
	*) m2_blas_armpl="" ;;
esac
for m2_blas_lib in $m2_blas_armpl; do
	if test $m2_blas_ok = no; then
		_M2_LINALG_TRY([dgemm_], [-l$m2_blas_lib],
			[m2_blas_ok=yes; BLAS_LIBS="-l$m2_blas_lib"])
	fi
done

# BLAS in Apple Accelerate framework?
case $host_os in
	darwin*)
		if test $m2_blas_ok = no; then
			_M2_LINALG_TRY([dgemm_], [-framework Accelerate],
				[m2_blas_ok=yes; BLAS_LIBS="-framework Accelerate"])
		fi
	;;
esac

# Generic BLAS library?
if test $m2_blas_ok = no; then
	_M2_LINALG_PKG_LIBS([blas])
	_M2_LINALG_TRY([dgemm_], [$m2_linalg_libs],
		[m2_blas_ok=yes; BLAS_LIBS="$m2_linalg_libs"])
fi

AC_SUBST(BLAS_LIBS)

AC_LANG_POP([C])

# Finally, execute ACTION-IF-FOUND/ACTION-IF-NOT-FOUND:
if test x"$m2_blas_ok" = xyes; then
        ifelse([$1],,AC_DEFINE(HAVE_BLAS,1,[Define if you have a BLAS library.]),[$1])
        :
else
        m2_blas_ok=no
        $2
fi
])dnl M2_BLAS
