dnl sxe-iconv.m4 -- mule and other coding system stuff

dnl MULE stuff
dnl ==========

AC_DEFUN([SXE_CHECK_MULE], [dnl
	AC_MSG_CHECKING([for mule-related features])
	AC_MSG_RESULT([])

	AC_DEFINE([MULE], [1], [Description here!])

	AC_DEFINE([ENCAPSULATE_CHDIR], [], [directory calls encapsulation])
	AC_DEFINE([ENCAPSULATE_MKDIR], [], [directory calls encapsulation])
	AC_DEFINE([ENCAPSULATE_OPENDIR], [], [directory calls encapsulation])
	AC_DEFINE([ENCAPSULATE_READDIR], [], [directory calls encapsulation])
	AC_DEFINE([ENCAPSULATE_RMDIR], [], [directory calls encapsulation])

	if test "$ac_cv_func_eaccess" = "yes"; then
		AC_DEFINE([ENCAPSULATE_EACCESS], [], [file information calls])
	fi
	AC_DEFINE([ENCAPSULATE_ACCESS], [], [file information calls])
	AC_DEFINE([ENCAPSULATE_LSTAT], [], [file information calls])
	AC_DEFINE([ENCAPSULATE_READLINK], [], [file information calls])
	AC_DEFINE([ENCAPSULATE_STAT], [], [file information calls])

	AC_DEFINE([ENCAPSULATE_CHMOD], [], [file manipulation calls])
	AC_DEFINE([ENCAPSULATE_CREAT], [], [file manipulation calls])
	AC_DEFINE([ENCAPSULATE_LINK], [], [file manipulation calls])
	AC_DEFINE([ENCAPSULATE_RENAME], [], [file manipulation calls])
	AC_DEFINE([ENCAPSULATE_SYMLINK], [], [file manipulation calls])
	AC_DEFINE([ENCAPSULATE_UNLINK], [], [file manipulation calls])
	AC_DEFINE([ENCAPSULATE_EXECVP], [], [file manipulation calls])

	MULE=yes
	have_mule=yes
	AC_DEFINE([FILE_CODING], [1], [Description here!])
	SXE_ADD_MULE_OBJS([mule.o mule-ccl.o mule-charset.o file-coding.o])

	dnl Use -lintl to get internationalized strerror for Mule
	SXE_CHECK_HEADERS([libintl.h])
	AC_CHECK_LIB([intl], [strerror], [:], [:])
])dnl SXE_CHECK_MULE

AC_DEFUN([SXE_CHECK_WNN], [dnl
	dnl Autodetect WNN
	if test "$with_wnn6" = "yes"; then
		with_wnn=yes # wnn6 implies wnn support
		SXE_CHECK_HEADERS([wnn/jllib.h wnn/commonhd.h])
		if test "$ac_cv_header_wnn_jllib_h" != "yes" -o \
			"$ac_cv_header_wnn_commonhd_h" != "yes"; then
			with_wnn=no
		fi
		dnl gcc 2.97 fixincludes breaks inclusion of wnn/commonhd.h
		dnl Detour to find crypt
		AC_CHECK_FUNCS([crypt])
		if test "$ac_cv_func_crypt" != "yes"; then
			AC_CHECK_LIB([crypt], [crypt])
		fi
		dnl Back to our regularly scheduled wnn hunting
		SXE_CHECK_LIB_FUNCS([wnn wnn4 wnn6 wnn6_fromsrc],
			[jl_dic_list_e jl_fi_dic_list])

		if test "$ac_cv_lib_wnn_jl_dic_list_e" = "yes"; then
			libwnn=wnn
			have_wnn=yes
		elif test "$ac_cv_lib_wnn4_jl_dic_list_e" = "yes"; then
			libwnn=wnn4
			have_wnn=yes
		elif test "$ac_cv_lib_wnn6_jl_dic_list_e" = "yes"; then
			libwnn=wnn6
			have_wnn=yes
		elif test "$ac_cv_lib_wnn6_fromsrc_jl_dic_list_e" = "yes"; then
			libwnn=wnn6_fromsrc
			have_wnn=yes
		else
			have_wnn=no
		fi

		if test "$have_wnn" = "yes"; then
			AC_DEFINE([HAVE_WNN], [1], [Description here!])
			SXE_PREPEND([-l$libwnn], [LIBS])
			SXE_ADD_MULE_OBJS([mule-wnnfns.o])
		fi
		if test "$ac_cv_lib_wnn_jl_dic_list" = "yes" -o \
			"$ac_cv_lib_wnn4_jl_dic_list" = "yes" -o \
			"$ac_cv_lib_wnn6_jl_dic_list" = "yes" -o \
			"$ac_cv_lib_wnn6_fromsrc_jl_dic_list" = "yes"; then
			AC_DEFINE([WNN6], [1], [Description here!])
		fi
	fi
])dnl SXE_CHECK_WNN

AC_DEFUN([SXE_CHECK_CANNA], [dnl
	dnl Autodetect canna
	if test "$with_canna" != "no"; then
		SXE_CHECK_HEADERS([canna/jrkanji.h])
	fi
	if test "$ac_cv_header_canna_jrkanji_h" != "yes"; then
		SXE_DUMP_LIBS
		CPPFLAGS="-I/usr/local/canna/include $CPPFLAGS"
		unset ac_cv_header_canna_jrkanji_h
		SXE_CHECK_HEADERS([canna/jrkanji.h])
		SXE_RESTORE_LIBS
	fi
	if test "$ac_cv_header_canna_jrkanji_h" != "yes"; then
		CPPFLAGS="$CPPFLAGS -I/usr/local/canna/include"
	fi

	have_canna="yes"
	AC_CHECK_HEADER([canna/RK.h], [:], [have_canna=no])
	AC_CHECK_LIB([RKC], [RkBgnBun], [:], [have_canna=no])
	AC_CHECK_LIB([canna], [jrKanjiControl], [:], [have_canna=no])
	if test "$have_canna" = "yes"; then
		AC_DEFINE([HAVE_CANNA], [1], [Description here!])
		SXE_PREPEND([-lcanna -lRKC], [LIBS])
		SXE_ADD_MULE_OBJS([mule-canna.o])

		AC_DEFINE([CANNA2], [], [Description here!])
		AC_DEFINE([CANNA_MULE], [], [Description here!])
		AC_DEFINE([CANNA_PURESIZE], [0], [Description here!])
	else
		AC_DEFINE([CANNA_PURESIZE], [0], [Description here!])
	fi
])dnl SXE_CHECK_CANNA

dnl sxe-iconv.m4 ends here
