/* SXEmacs primitives for a single Wayland view. SPDX-License-Identifier: GPL-3.0-or-later */
#include "config.h"
#include "sxemacs.h"
#include "view.h"
EXFUN(Fchar_ucs, 1);

#define EMODNAME sxview
PROVIDE(sxview);

DEFUN("sxview-open", Fsxview_open, 0, 0, 0, /*
Open the graphical view. Return nil if the display is unavailable.
*/
      ())
{
	return view_open() ? Qt : Qnil;
}

DEFUN("sxview-close", Fsxview_close, 0, 0, 0, /*
Release all native view resources.
*/
      ())
{
	view_close();
	return Qnil;
}

extern Lisp_Object Vminibuf_prompt;
DEFUN("sxview-prompt", Fsxview_prompt, 0, 0, 0, /*
Return the current minibuffer prompt.
*/
      ())
{
	return STRINGP(Vminibuf_prompt) ? Vminibuf_prompt : Qnil;
}

DEFUN("sxview-event", Fsxview_event, 0, 0, 0, /*
Read a pending view event without blocking the editor.
*/
      ())
{
	struct view_event e = view_poll();
	if (!e.type) return Qnil;
	return list3(intern(e.type), make_int(e.a), make_int(e.b));
}

DEFUN("sxview-begin", Fsxview_begin, 0, 0, 0, /*
Begin a frame when a drawing buffer is available.
*/
      ())
{
	return view_begin() ? Qt : Qnil;
}

DEFUN("sxview-fill", Fsxview_fill, 5, 5, 0, /*
Fill the rectangle X Y WIDTH HEIGHT with COLOR.
*/
      (x, y, width, height, color))
{
	CHECK_INT(x); CHECK_INT(y); CHECK_INT(width); CHECK_INT(height); CHECK_INT(color);
	view_fill(XINT(x), XINT(y), XINT(width), XINT(height), XINT(color));
	return Qnil;
}

DEFUN("sxview-text", Fsxview_text, 5, 5, 0, /*
Draw STRING at pixel X Y with COLOR and SIZE. Return its advance.
*/
      (x, y, string, color, size))
{
	CHECK_INT(x); CHECK_INT(y); CHECK_STRING(string); CHECK_INT(color); CHECK_INT(size);
	/* Convert MULE characters through the editor's own mapping. */
	int len = XSTRING_CHAR_LENGTH(string);
	if (len > 8192) len = 8192;
	unsigned int chars[8192];
	for (int i = 0; i < len; i++) {
		Lisp_Object c = Faref(string, make_int(i));
		unsigned int n = XCHAR(c);
		if (n >= 128) {
			Lisp_Object ucs = Fchar_ucs(c);
			n = INTP(ucs) ? XINT(ucs) : (n <= 255 ? n : 0xfffd);
		}
		chars[i] = n;
	}
	return make_int(view_text(XINT(x), XINT(y), chars, len, XINT(color), XINT(size)));
}

DEFUN("sxview-end", Fsxview_end, 0, 0, 0, /*
Commit the frame to the compositor.
*/
      ())
{
	view_end();
	return Qnil;
}

void EMOD_PUBINIT(void)
{
	DEFSUBR(Fsxview_open);
	DEFSUBR(Fsxview_close);
	DEFSUBR(Fsxview_event);
	DEFSUBR(Fsxview_prompt);
	DEFSUBR(Fsxview_begin);
	DEFSUBR(Fsxview_fill);
	DEFSUBR(Fsxview_text);
	DEFSUBR(Fsxview_end);
	Fprovide(intern("sxview"));
}
void EMOD_PUBDEINIT(void) { view_close(); Frevoke(intern("sxview")); }
