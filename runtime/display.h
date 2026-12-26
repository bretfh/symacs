/* Shared editor grid for in-process and external graphical clients.
   SPDX-License-Identifier: GPL-3.0-or-later */
DECLARE_CONSOLE_TYPE(stream);
DECLARE_CONSOLE_TYPE(tty);
extern Lisp_Object Vinitial_window_system;
static struct console_methods graphical;

static void share_grid_methods(void)
{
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
}

extern Lisp_Object Vminibuf_prompt;
DEFUN("sxview-prompt", Fsxview_prompt, 0, 0, 0, /*
Return the current minibuffer prompt.
*/
      ())
{
	return STRINGP(Vminibuf_prompt) ? Vminibuf_prompt : Qnil;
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
