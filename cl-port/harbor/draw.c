/* Drawing operations for the Wayland surface. GPL-3.0-or-later */
#include <cairo.h>
#include "view.h"

static void ink(int color)
{
	cairo_set_source_rgb(view_context(), ((color >> 16) & 255) / 255.0,
			     ((color >> 8) & 255) / 255.0, (color & 255) / 255.0);
}

void view_clip(int x, int y, int width, int height)
{
	cairo_t *cr = view_context();
	if (!cr) return;
	cairo_reset_clip(cr);
	if (width > 0 && height > 0)
		cairo_rectangle(cr, x, y, width, height);
	cairo_clip(cr);
}

void view_fill(int x, int y, int width, int height, int color)
{
	if (!view_context()) return;
	ink(color);
	cairo_rectangle(view_context(), x, y, width, height);
	cairo_fill(view_context());
}

int view_text(int x, int y, const unsigned int *chars, int n, int color, int size)
{
	if (!view_context() || size < 1 || size > 256) return 0;
	char buf[4 * 8192 + 1], *p = buf;
	for (int i = 0; i < n; i++) {
		unsigned int c = chars[i];
		if (c < 32 || c > 0x10ffff || (c >= 0xd800 && c <= 0xdfff)) c = 0xfffd;
		if (c < 128) *p++ = c;
		else {
			if (c >= 65536) {
				*p++ = 0xf0 | (c >> 18);
				*p++ = 0x80 | ((c >> 12) & 63);
			} else if (c >= 2048) *p++ = 0xe0 | (c >> 12);
			if (c >= 2048) *p++ = 0x80 | ((c >> 6) & 63);
			else *p++ = 0xc0 | (c >> 6);
			*p++ = 0x80 | (c & 63);
		}
	}
	*p = 0;
	cairo_select_font_face(view_context(), "monospace", CAIRO_FONT_SLANT_NORMAL, CAIRO_FONT_WEIGHT_NORMAL);
	cairo_set_font_size(view_context(), size);
	ink(color);
	cairo_move_to(view_context(), x, y);
	cairo_show_text(view_context(), buf);
	double end, baseline;
	cairo_get_current_point(view_context(), &end, &baseline);
	return (int)(end - x + 0.5);
}
