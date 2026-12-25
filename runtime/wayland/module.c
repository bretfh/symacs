/* SXEmacs primitives for native graphical frames. SPDX-License-Identifier: GPL-3.0-or-later */
#include "config.h"
#include "sxemacs.h"
#include "ui/faces.h"
#include "ui/frame.h"
#include "ui/window.h"
#include "view.h"
#include "clipboard.h"
#include <unistr.h>
EXFUN(Fchar_ucs, 1);
EXFUN(Fucs_char, 1);

#define EMODNAME sxview
PROVIDE(sxview);

DEFUN("sxview-open", Fsxview_open, 0, 0, 0, /*
Open the graphical view. Return nil if the display is unavailable.
*/
      ())
{
	return view_ensure() ? Qt : Qnil;
}

DEFUN("sxview-frame", Fsxview_frame, 1, 1, 0, /*
Select FRAME for drawing and return its stable graphical event identity.
*/
      (frame))
{
	CHECK_LIVE_FRAME(frame);
	int id = view_bind(XFRAME(frame));
	return id ? make_int(id) : Qnil;
}

DEFUN("sxview-watch-fd", Fsxview_watch_fd, 0, 0, 0, /*
Duplicate the graphical descriptor for connect-file-descriptor, or nil.
The process filter must let sxview-event read the input.
*/
      ())
{
	int fd = view_watch_fd();
	return fd < 0 ? Qnil : make_int(fd);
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

DEFUN("sxview-wakeup-ms", Fsxview_wakeup_ms, 0, 0, 0, /*
Return milliseconds until queued input or the next repeat, or nil.
*/
      ())
{
	int delay = view_wakeup_ms();
	return delay ? make_int(delay) : Qnil;
}

static Lisp_Object view_string(const unsigned char *raw, size_t size)
{
	size_t used = 0;
	Bufbyte *text;
	XMALLOC_ATOMIC_OR_ALLOCA(text, (size + 1) * MAX_EMCHAR_LEN, Bufbyte);
	for (size_t i = 0; i < size;) {
		ucs4_t code;
		int n = u8_mbtoucr(&code, raw + i, size - i);
		if (n < 0) error("Invalid UTF-8 from graphical");
		i += n;
		if (code == '\r' && i < size && raw[i] == '\n') continue;
		Emchar c = code;
		if (code >= 256) {
			Lisp_Object ch = Fucs_char(make_int(code));
			CHECK_CHAR(ch);
			c = XCHAR(ch);
		}
		used += set_charptr_emchar(text + used, c);
	}
	return make_string(text, used);
}

DEFUN("sxview-caret", Fsxview_caret, 5, 5, 0, /*
Set the input method's TARGET and caret rectangle in surface coordinates.
A target of zero disables text input until another field gains focus.
*/
      (target, x, y, width, height))
{
	CHECK_INT(target);
	CHECK_INT(x);
	CHECK_INT(y);
	CHECK_INT(width);
	CHECK_INT(height);
	view_caret(XINT(target), XINT(x), XINT(y), XINT(width), XINT(height));
	return Qnil;
}

DEFUN("sxview-event", Fsxview_event, 0, 0, 0, /*
Read a pending (SURFACE-ID KIND ARGS...) event without blocking the editor.
*/
      ())
{
	struct view_event e = view_poll();
	if (!e.type) return Qnil;
	if (!strcmp(e.type, "composition")) {
		int depth = specpdl_depth();
		Lisp_Object commit = Qnil, preedit = Qnil;
		struct gcpro gcpro1, gcpro2;
		if (e.commit) record_unwind_protect(free_malloced_ptr, make_opaque_ptr(e.commit));
		if (e.preedit) record_unwind_protect(free_malloced_ptr, make_opaque_ptr(e.preedit));
		GCPRO2(commit, preedit);
		if (e.commit) commit = view_string((unsigned char *)e.commit, strlen(e.commit));
		if (e.preedit) preedit = view_string((unsigned char *)e.preedit, strlen(e.preedit));
		Lisp_Object edit = list6(intern(e.type), make_int(e.target), commit, preedit,
					 make_int(e.a), make_int(e.b));
		UNGCPRO;
		return unbind_to(depth, Fcons(make_int(e.id), edit));
	}
	return list4(make_int(e.id), intern(e.type), make_int(e.a), make_int(e.b));
}

DEFUN("sxview-clipboard-p", Fsxview_clipboard_p, 0, 0, 0, /*
Return t when another client offers clipboard text. Do not fetch it.
*/
      ())
{
	return clipboard_available() ? Qt : Qnil;
}

DEFUN("sxview-paste", Fsxview_paste, 0, 1, 0, /*
Fetch a new foreign clipboard as text, or nil for the local kill ring.
With PRIMARY non-nil, fetch the current primary selection on every call.
*/
      (primary))
{
	unsigned char *raw = NULL;
	size_t size = 0;
	int status = view_paste(&raw, &size, !NILP(primary));
	if (!status) return Qnil;
	if (status < 0) error("Cannot read graphical clipboard (timeout or size limit)");
	int depth = specpdl_depth();
	record_unwind_protect(free_malloced_ptr, make_opaque_ptr(raw));
	return unbind_to(depth, view_string(raw, size));
}

static Lisp_Object send_text(Lisp_Object string, Lisp_Object primary, int title)
{
	CHECK_STRING(string);
	size_t size = XSTRING_LENGTH(string);
	if (size > CLIPBOARD_LIMIT * MAX_EMCHAR_LEN) return Qnil;
	int depth = specpdl_depth();
	unsigned char *text;
	size_t used = 0, cap = size > CLIPBOARD_LIMIT / 4 ? CLIPBOARD_LIMIT : size * 4;
	XMALLOC_ATOMIC_OR_ALLOCA(text, cap + 1, unsigned char);
	for (size_t i = 0; i < size;) {
		const Bufbyte *p = XSTRING_DATA(string) + i;
		Emchar c = charptr_emchar(p);
		INC_CHARPTR(p);
		i = p - XSTRING_DATA(string);
		ucs4_t code = c;
		if (c >= 256) {
			Lisp_Object u = Fchar_ucs(make_char(c));
			if (!INTP(u)) return unbind_to(depth, Qnil);
			code = XINT(u);
		}
		int n = u8_uctomb(text + used, code, cap - used);
		if (n < 0) return unbind_to(depth, Qnil);
		used += n;
	}
	if (title) {
		/* graphical limits the size of a single protocol message. */
		if (used >= 2048) return unbind_to(depth, Qnil);
		text[used] = 0;
		view_title((const char *)text);
		return unbind_to(depth, Qt);
	}
	return unbind_to(depth, clipboard_copy(text, used, !NILP(primary)) ? Qt : Qnil);
}

DEFUN("sxview-copy", Fsxview_copy, 1, 2, 0, /*
Offer STRING to other graphical clients, keeping a private UTF-8 copy.
With PRIMARY non-nil, offer it as the primary selection.
*/
      (string, primary))
{
	return send_text(string, primary, 0);
}

DEFUN("sxview-title", Fsxview_title, 1, 1, 0, /*
Update the compositor title of the current surface.
*/
      (string))
{
	return send_text(string, Qnil, 1);
}

DEFUN("sxview-pixel-size", Fsxview_pixel_size, 0, 0, 0, /*
Return (WIDTH HEIGHT) in pixels of the last committed graphical buffer.
*/
      ())
{
	int w, h;
	view_pixels(&w, &h);
	return list2(make_int(w), make_int(h));
}

DEFUN("sxview-begin", Fsxview_begin, 0, 0, 0, /*
Begin a frame when a drawing buffer is available.
*/
      ())
{
	return view_begin() ? Qt : Qnil;
}

DEFUN("sxview-clip", Fsxview_clip, 4, 4, 0, /*
Replace the current surface clip with X Y WIDTH HEIGHT in pixels.
*/
      (x, y, width, height))
{
	CHECK_INT(x); CHECK_INT(y); CHECK_INT(width); CHECK_INT(height);
	view_clip(XINT(x), XINT(y), XINT(width), XINT(height));
	return Qnil;
}

static Lisp_Object copy_display(Lisp_Object window, int modeline)
{
	CHECK_LIVE_WINDOW(window);
	struct window *w = XWINDOW(window);
	if (!BUFFERP(w->buffer) || XFRAME(w->frame)->mirror_dirty ||
	    window_display_buffer(w) != XBUFFER(w->buffer) ||
	    !INTP(w->last_modified[CURRENT_DISP]) ||
	    XINT(w->last_modified[CURRENT_DISP]) != BUF_MODIFF(XBUFFER(w->buffer)))
		return Qnil;

	display_line_dynarr *lines = window_display_lines(w, CURRENT_DISP);
	if (!lines) return Qnil;
	Lisp_Object rows = Qnil, row = Qnil, changes = Qnil;
	struct gcpro gcpro1, gcpro2, gcpro3;
	GCPRO3(rows, row, changes);
	/* Bound rows to the same length as sxview-text. No display pointers
	   escape to Lisp or survive a call to the editor command loop. */
	Bufbyte text[8192 * MAX_EMCHAR_LEN];
	for (int i = Dynarr_length(lines) - 1; i >= 0; i--) {
		struct display_line *dl = Dynarr_atp(lines, i);
		if (!!dl->modeline != modeline || !dl->display_blocks) continue;
		Bufpos start = dl->bufpos + dl->offset, next = start;
		int column = 0, bytes = 0;
		changes = Qnil;
		row = make_vector(4, Qnil);
		XVECTOR_DATA(row)[0] = make_int(start);
		for (int j = 0; j < Dynarr_length(dl->display_blocks); j++) {
			struct display_block *db = Dynarr_atp(dl->display_blocks, j);
			if (db->type != TEXT || !db->runes) continue;
			for (int k = 0; k < Dynarr_length(db->runes) && column < 8192; k++) {
				struct rune *r = Dynarr_atp(db->runes, k);
				if (r->cursor_type == CURSOR_ON)
					XVECTOR_DATA(row)[2] = make_int(column);
				Emchar ch = r->type == RUNE_CHAR ? r->object.chr.ch : ' ';
				if (ch == '\n') break;
				Bufpos pos = r->bufpos + dl->offset;
				int n = r->type == RUNE_CHAR ? 1 : r->width;
				while (n-- > 0 && column < 8192) {
					if (!modeline && pos != next)
						changes = Fcons(Fcons(make_int(column), make_int(pos)), changes);
					bytes += set_charptr_emchar(text + bytes, ch);
					column++;
					next = pos + 1;
				}
			}
		}
		XVECTOR_DATA(row)[1] = make_string(text, bytes);
		if (modeline) {
			rows = XVECTOR_DATA(row)[1];
			break;
		}
		XVECTOR_DATA(row)[3] = Fnreverse(changes);
		rows = Fcons(row, rows);
	}
	UNGCPRO;
	return rows;
}

DEFUN("sxview-display-lines", Fsxview_display_lines, 1, 1, 0, /*
Copy the text rows in WINDOW's last completed redisplay.
Each row holds [start text cursor changes]. Cursor is a string index or
nil. Changes maps string indices to buffer positions where they cease
to advance together, e.g. at tabs or invisible text. Return nil if the
display still belongs to a different buffer or an earlier edit.
*/
      (window))
{
	return copy_display(window, 0);
}

DEFUN("sxview-display-modeline", Fsxview_display_modeline, 1, 1, 0, /*
Return WINDOW's last displayed modeline as a string, or nil if stale.
Two windows displaying the same buffer can have different modelines.
*/
      (window))
{
	return copy_display(window, 1);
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

DEFUN("sxview-icon", Fsxview_icon, 3, 3, 0, /*
Draw toolbar icon NAME centered at pixel X Y. Return nil if unavailable.
*/
      (x, y, name))
{
	CHECK_INT(x); CHECK_INT(y); CHECK_STRING(name);
	return view_icon(XINT(x), XINT(y), (const char *)XSTRING_DATA(name),
			 XSTRING_LENGTH(name)) ? Qt : Qnil;
}

static int text_characters(Lisp_Object string, unsigned int *chars)
{
	/* Convert MULE characters through the editor's own mapping. */
	int len = XSTRING_CHAR_LENGTH(string);
	if (len > 8192) len = 8192;
	const Bufbyte *src = XSTRING_DATA(string);
	for (int i = 0; i < len; i++) {
		unsigned int n = charptr_emchar(src);
		INC_CHARPTR(src);
		if (n >= 128) {
			Lisp_Object ucs = Fchar_ucs(make_char(n));
			n = INTP(ucs) ? XINT(ucs) : (n <= 255 ? n : 0xfffd);
		}
		chars[i] = n;
	}
	return len;
}

DEFUN("sxview-text-map", Fsxview_text_map, 2, 2, 0, /*
Return visual cell to logical grapheme-start indices for STRING at SIZE.
Return nil for an identity mapping. Called while painting a frame.
*/
      (string, size))
{
	CHECK_STRING(string); CHECK_INT(size);
	if (XSTRING_LENGTH(string) == XSTRING_CHAR_LENGTH(string) ||
	    XSTRING_CHAR_LENGTH(string) > 8192) return Qnil;
	unsigned int chars[8192];
	int columns[8192];
	int n = text_characters(string, chars);
	if (!view_text_map(chars, n, XINT(size), columns)) return Qnil;
	Lisp_Object map = make_vector(n, Qnil);
	for (int i = 0; i < n; i++) XVECTOR_DATA(map)[i] = make_int(columns[i]);
	return map;
}

static Lisp_Object draw_text(Lisp_Object x, Lisp_Object y, Lisp_Object string,
			     Lisp_Object color, Lisp_Object size, int label)
{
	CHECK_INT(x); CHECK_INT(y); CHECK_STRING(string); CHECK_INT(color); CHECK_INT(size);
	unsigned int chars[8192];
	int len = text_characters(string, chars);
	return make_int(view_text(XINT(x), XINT(y), chars, len, XINT(color), XINT(size), label));
}

DEFUN("sxview-cell-width", Fsxview_cell_width, 1, 1, 0, /*
Return the advance in pixels of one monospace cell at SIZE.
*/
      (size))
{
	CHECK_INT(size);
	int width = view_cell_width(XINT(size));
	if (width < 1) error("Cannot measure the editor font");
	return make_int(width);
}

DEFUN("sxview-text", Fsxview_text, 5, 5, 0, /*
Draw STRING at pixel X Y with COLOR and SIZE. Return its advance.
*/
      (x, y, string, color, size))
{
	return draw_text(x, y, string, color, size, 0);
}

DEFUN("sxview-label", Fsxview_label, 5, 5, 0, /*
Draw STRING in bold sans at X and baseline Y with COLOR and SIZE.
Return the horizontal advance in pixels.
*/
      (x, y, string, color, size))
{
	return draw_text(x, y, string, color, size, 1);
}

DEFUN("sxview-end", Fsxview_end, 0, 0, 0, /*
Commit the frame and return the number of physical pixel rows repainted.
*/
      ())
{
	int rows = view_end();
	if (rows < 0) error("LGE partial repaint failed");
	return make_int(rows);
}

/* The compositor and the graphical fd belong to LGE. The editor owns
   the grid, its window mirrors, and all layout and cursor calculations.
   No terminal modes, terminal descriptors, or byte stream output. */
DECLARE_CONSOLE_TYPE(stream);
DECLARE_CONSOLE_TYPE(tty);
extern Lisp_Object Vinitial_window_system;
static struct console_methods graphical;

static void graphical_init_device(struct device *d, Lisp_Object props)
{
	if (!view_open()) error("Cannot connect to the graphical display");
	DEVICE_INFD(d) = DEVICE_OUTFD(d) = -1;
	DEVICE_CLASS(d) = intern("color");
}

static void graphical_init_frame(struct frame *f, Lisp_Object props)
{
	if (!view_add(f)) error("Cannot create graphical frame");
	/* Initial grid until the first window size event. */
	f->height = 24;
	f->width = 80;
	f->visible = 1;
}

static void graphical_delete_frame(struct frame *f)
{
	view_remove(f);
}

static void graphical_focus_frame(struct frame *f)
{
	view_focus(f);
}

static void register_graphical(void)
{
	int sdl = EQ(Vinitial_window_system, intern("sdl"));
	graphical.name = sdl ? "sdl" : "wayland";
	graphical.symbol = Vinitial_window_system;
	graphical.predicate_symbol = intern(sdl ? "console-sdl-p" : "console-wayland-p");
	graphical.image_conversion_list = Qnil;
	graphical.init_device_method = graphical_init_device;
	graphical.init_frame_1_method = graphical_init_frame;
	graphical.delete_frame_method = graphical_delete_frame;
	graphical.focus_on_frame_method = graphical_focus_frame;
	graphical.raise_frame_method = graphical_focus_frame;

	/* Reuse the editor's fixed cell metrics and charset selection.
	   The stream's damage callbacks intentionally write nothing. LGE
	   paints completed window mirrors at the next compositor update. */
#define SHARE(type, name) graphical.name##_method = type##_console_methods->name##_method
	SHARE(stream, left_margin_width);
	SHARE(stream, right_margin_width);
	SHARE(stream, divider_height);
	SHARE(stream, eol_cursor_width);
	SHARE(stream, output_display_block);
	SHARE(stream, clear_region);
	SHARE(tty, text_width);
	SHARE(tty, initialize_font_instance);
	SHARE(tty, mark_font_instance);
	SHARE(tty, print_font_instance);
	SHARE(tty, finalize_font_instance);
	SHARE(tty, list_fonts);
#ifdef MULE
	SHARE(tty, font_spec_matches_charset);
	SHARE(tty, find_charset_font);
#endif
#undef SHARE
	add_entry_to_console_type_list(graphical.symbol, &graphical);
}

void EMOD_PUBINIT(void)
{
	/* A development view mirrors an existing terminal. Only the standalone
	   session owns a device. The registry retains its method addresses. */
	if (!graphical.name && (EQ(Vinitial_window_system, intern("wayland")) ||
	                       EQ(Vinitial_window_system, intern("sdl"))))
		register_graphical();
	DEFSUBR(Fsxview_open);
	DEFSUBR(Fsxview_frame);
	DEFSUBR(Fsxview_watch_fd);
	DEFSUBR(Fsxview_clipboard_p);
	DEFSUBR(Fsxview_paste);
	DEFSUBR(Fsxview_copy);
	DEFSUBR(Fsxview_title);
	DEFSUBR(Fsxview_close);
	DEFSUBR(Fsxview_event);
	DEFSUBR(Fsxview_caret);
	DEFSUBR(Fsxview_wakeup_ms);
	DEFSUBR(Fsxview_prompt);
	DEFSUBR(Fsxview_begin);
	DEFSUBR(Fsxview_pixel_size);
	DEFSUBR(Fsxview_clip);
	DEFSUBR(Fsxview_display_lines);
	DEFSUBR(Fsxview_display_modeline);
	DEFSUBR(Fsxview_fill);
	DEFSUBR(Fsxview_icon);
	DEFSUBR(Fsxview_cell_width);
	DEFSUBR(Fsxview_text);
	DEFSUBR(Fsxview_text_map);
	DEFSUBR(Fsxview_label);
	DEFSUBR(Fsxview_end);
	Fprovide(intern("sxview"));
}
void EMOD_PUBDEINIT(void)
{
	if (graphical.name) error("Cannot unload the active graphical device");
	view_close();
	Frevoke(intern("sxview"));
}
