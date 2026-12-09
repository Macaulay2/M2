# ===========================================================================
#   Based on https://www.gnu.org/software/autoconf-archive/ax_lapack.html
# ===========================================================================
#
# SYNOPSIS
#
#   M2_LAPACK([ACTION-IF-FOUND[, ACTION-IF-NOT-FOUND]])
#
# DESCRIPTION
#
#   This macro looks for a library that implements the LAPACK linear-algebra
#   interface (see http://www.netlib.org/lapack/). On success, it sets the
#   LAPACK_LIBS output variable to hold the requisite library linkages.
#
#   To link with LAPACK, you should link with:
#
#     $LAPACK_LIBS $BLAS_LIBS $LIBS
#
#   in that order. BLAS_LIBS is the output variable of the M2_BLAS macro,
#   called automatically.
#
#   This is a modified version of AX_LAPACK (serial 10) from the Autoconf
#   Archive that does not need a Fortran compiler; see m2_blas.m4.
#
#   The user may also use --with-lapack=<lib> in order to use some specific
#   LAPACK library <lib>, or set the LAPACK_LIBS environment variable.
#
#   ACTION-IF-FOUND is a list of shell commands to run if a LAPACK library
#   is found, and ACTION-IF-NOT-FOUND is a list of commands to run it if it
#   is not found. If ACTION-IF-FOUND is not specified, the default action
#   will define HAVE_LAPACK.
#
# LICENSE
#
#   Copyright (c) 2009 Steven G. Johnson <stevenj@alum.mit.edu>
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

AC_DEFUN([M2_LAPACK], [
AC_REQUIRE([M2_BLAS])
AC_LANG_PUSH([C])
m2_lapack_ok=no

AC_ARG_WITH(lapack,
        [AS_HELP_STRING([--with-lapack=<lib>], [use LAPACK library <lib>])])
case $with_lapack in
        yes | "") ;;
        no) m2_lapack_ok=disable ;;
        -* | */* | *.a | *.so | *.so.* | *.dylib | *.dylib.* | *.o)
                 LAPACK_LIBS="$with_lapack"
        ;;
        *) LAPACK_LIBS="-l$with_lapack" ;;
esac

# We cannot use LAPACK if BLAS is not found
if test "x$m2_blas_ok" != xyes; then
        m2_lapack_ok=noblas
        LAPACK_LIBS=""
fi

# First, check LAPACK_LIBS environment variable
if test $m2_lapack_ok = no; then
if test "x$LAPACK_LIBS" != x; then
        _M2_LINALG_TRY([dgesv_ zgesv_], [$LAPACK_LIBS $BLAS_LIBS],
                [m2_lapack_ok=yes], [LAPACK_LIBS=""])
fi
fi

# LAPACK linked to by default?  (is sometimes included in BLAS lib)
if test $m2_lapack_ok = no; then
        _M2_LINALG_TRY([dgesv_ zgesv_], [$BLAS_LIBS], [m2_lapack_ok=yes])
fi

# LAPACK in libflame (also AMD AOCL-LAPACK)?
if test $m2_lapack_ok = no; then
        _M2_LINALG_TRY([dgesv_ zgesv_], [-lflame $BLAS_LIBS],
                [m2_lapack_ok=yes; LAPACK_LIBS="-lflame"])
fi

# Generic LAPACK library?
if test $m2_lapack_ok = no; then
        _M2_LINALG_PKG_LIBS([lapack])
        _M2_LINALG_TRY([dgesv_ zgesv_], [$m2_linalg_libs $BLAS_LIBS],
                [m2_lapack_ok=yes; LAPACK_LIBS="$m2_linalg_libs"])
fi

AC_SUBST(LAPACK_LIBS)

AC_LANG_POP([C])

# Finally, execute ACTION-IF-FOUND/ACTION-IF-NOT-FOUND:
if test x"$m2_lapack_ok" = xyes; then
        ifelse([$1],,AC_DEFINE(HAVE_LAPACK,1,[Define if you have LAPACK library.]),[$1])
        :
else
        m2_lapack_ok=no
        $2
fi
])dnl M2_LAPACK
