/* Various functions for internationalizing SXEmacs
   Copyright (C) 1993, 1994, 1995 Board of Trustees, University of Illinois.

This file is part of SXEmacs

SXEmacs is free software: you can redistribute it and/or modify
it under the terms of the GNU General Public License as published by
the Free Software Foundation, either version 3 of the License, or
(at your option) any later version.

SXEmacs is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with this program.  If not, see <http://www.gnu.org/licenses/>. */


/* Synched up with: Not in FSF. */

/* This stuff is far, far from working. */

#include <config.h>
#include "lisp.h"

#include "bytecode.h"
#include "ui/device.h"

#ifdef HAVE_LOCALE_H
#include <locale.h>
#endif


Lisp_Object Qdefer_gettext;

DEFUN("ignore-defer-gettext", Fignore_defer_gettext, 1, 1, 0,	/*
If OBJECT is of the form (defer-gettext "string"), return the string.
The purpose of the defer-gettext symbol is to identify strings which
are translated when they are referenced instead of when they are defined.
*/
      (object))
{
	if (CONSP(object)) {
		Lisp_Object tmp = Fcar(object);
		if (SYMBOLP(tmp) && EQ(tmp, Qdefer_gettext)) {
			return Fcar(Fcdr(object));
		}
	}
	return object;
}

DEFUN("gettext", Fgettext, 1, 1, 0,	/*
Look up STRING in the default message domain and return its translation.
This function does nothing if I18N3 was not enabled when Emacs was compiled.
*/
      (string))
{
#ifdef I18N3
	/* #### What should happen here is:

	   1) If the string has no `string-translatable' property or its value
	   is nil, no translation takes place.  The `string-translatable' property
	   only gets added when a constant string is read in from a .el or .elc
	   file, to avoid excessive translation.  (The user can also explicitly
	   add this property to a string.)
	   2) If the string's `string-translatable' property is a string,
	   that string should be returned.  `format' add this property.
	   This allows translation to take place at the proper time but
	   avoids excessive translation if the string is not destined for
	   a translating stream.  (See print_internal().)
	   3) If gettext() returns the same string, then Fgettext() should return
	   the same object, minus the 'string-translatable' property. */

	if (STRINGP(string)) {
#ifdef DEBUG_SXEMACS
		stderr_out("\nFgettext (%s) called.\n", XSTRING_DATA(string));
#endif
		return build_string(gettext((char *)XSTRING_DATA(string)));
	} else {
		return string;
	}
#else
	return string;
#endif
}

#ifdef I18N3

/* #### add the function `force-gettext', perhaps in Lisp.  This
   ignores the `string-translatable' property and simply calls gettext()
   on the string.  Add the functions `set-string-translatable' and
   `set-stream-translating'. */

#endif

DEFUN("dgettext", Fdgettext, 2, 2, 0,	/*
Look up STRING in the specified message domain and return its translation.
This function does nothing if I18N3 was not enabled when Emacs was compiled.
*/
      (domain, string))
{
	CHECK_STRING(domain);
	CHECK_STRING(string);
#ifdef I18N3
	return build_string(dgettext((char *)XSTRING_DATA(domain),
				     (char *)XSTRING_DATA(string)));
#else
	return string;
#endif
}

DEFUN("bind-text-domain", Fbind_text_domain, 2, 2, 0,	/*
Associate a pathname with a message domain.
Here's how the path to message files is constructed under SunOS 5.0:
{pathname}/{LANG}/LC_MESSAGES/{domain}.mo
This function does nothing if I18N3 was not enabled when Emacs was compiled.
*/
      (domain, pathname))
{
	CHECK_STRING(domain);
	CHECK_STRING(pathname);
#ifdef I18N3
	return build_string(bindtextdomain((char *)XSTRING_DATA(domain),
					   (char *)XSTRING_DATA(pathname)));
#else
	return Qnil;
#endif
}

extern int load_in_progress;

DEFUN("set-domain", Fset_domain, 1, 1, 0,	/*
Specify the domain used for translating messages in this source file.
The domain declaration may only appear at top-level, and should precede
all function and variable definitions.

The presence of this declaration in a compiled file effectively sets the
domain of all functions and variables which are defined in that file.
Bug: it has no effect on source (.el) files, only compiled (.elc) files.
*/
      (domain_name))
{
	CHECK_STRING(domain_name);
	if (load_in_progress)
		return (domain_name);
	else
		return Qnil;
}

/************************************************************************/
/*                            initialization                            */
/************************************************************************/

void init_intl_very_early(void)
{
#if defined (I18N2) || defined (I18N3)
	setlocale(LC_ALL, "");
	setlocale(LC_NUMERIC, "C");
#endif

#ifdef I18N3
	textdomain("emacs");
#endif
}

void syms_of_intl(void)
{
	/* defer-gettext is defined as a symbol because when it is used in menu
	   specification strings, it is not evaluated as a function by
	   menu_item_descriptor_to_widget_value(). */
	defsymbol(&Qdefer_gettext, "defer-gettext");

	DEFSUBR(Fignore_defer_gettext);
	DEFSUBR(Fgettext);
	DEFSUBR(Fdgettext);
	DEFSUBR(Fbind_text_domain);
	DEFSUBR(Fset_domain);
}

void vars_of_intl(void)
{
#ifdef I18N2
	Fprovide(intern("i18n2"));
#endif
#ifdef I18N3
	Fprovide(intern("i18n3"));
#endif
}
