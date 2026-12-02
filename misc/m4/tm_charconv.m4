
#--------------------------------------------------------------------
#
# MODULE      : tm_charconv.m4
# DESCRIPTION : Check C++17 <charconv> integer and float support
# COPYRIGHT   : (C) 2026  Liza Belos
#
# This software falls under the GNU general public license version 3 or later.
# It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
# in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
#
#--------------------------------------------------------------------

AC_DEFUN([TM_CHARCONV],[
  AX_SAVE_FLAGS
  LC_APPEND_FLAG([$QT_CXXFLAGS],[CXXFLAGS])
  AC_LANG_PUSH([C++])

  AC_MSG_CHECKING([for C++17 integer <charconv> support])
  AC_LINK_IFELSE([AC_LANG_PROGRAM([[
@%:@include <charconv>
  ]],[[
    char buf[64];
    auto res= std::to_chars (buf, buf + sizeof (buf), 42);
    return (res.ec == std::errc ()) ? 0 : 1;
  ]])],[
    AC_MSG_RESULT([yes])
    AC_DEFINE([HAS_INT_CHARCONV],[1],[Define to 1 if C++17 integer <charconv> is available.])
  ],[
    AC_MSG_RESULT([no])
  ])

  AC_MSG_CHECKING([for C++17 floating-point <charconv> support])
  AC_LINK_IFELSE([AC_LANG_PROGRAM([[
@%:@include <charconv>
  ]],[[
    char buf[64];
    const char* s= "3.14";
    double x= 0.0;
    auto r1= std::from_chars (s, s + 4, x);
    auto r2= std::to_chars (buf, buf + sizeof (buf), x, std::chars_format::general, 6);
    return (r1.ec == std::errc () && r2.ec == std::errc ()) ? 0 : 1;
  ]])],[
    AC_MSG_RESULT([yes])
    AC_DEFINE([HAS_FLOAT_CHARCONV],[1],[Define to 1 if C++17 floating-point <charconv> is available.])
  ],[
    AC_MSG_RESULT([no])
  ])

  AC_LANG_POP([C++])
  AX_RESTORE_FLAGS
])
