/* Drawing operations for the Wayland surface. GPL-3.0-or-later */
#include <cairo.h>
#include <stdint.h>
#include <string.h>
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

static const struct icon {
	const char *name;
	int width, height;
	uint32_t *pixels;
} icons[] = {
#include "icons.h"
};

int view_icon(int x, int y, const char *name, int len)
{
	cairo_t *cr = view_context();
	if (!cr) return 0;
	for (size_t i = 0; i < sizeof icons / sizeof *icons; ++i) {
		const struct icon *icon = &icons[i];
		if (strlen(icon->name) != (size_t)len || memcmp(name, icon->name, len))
			continue;
		cairo_surface_t *surface = cairo_image_surface_create_for_data(
			(unsigned char *)icon->pixels, CAIRO_FORMAT_ARGB32,
			icon->width, icon->height, icon->width * 4);
		cairo_save(cr);
		cairo_set_source_surface(cr, surface, x - icon->width / 2.0,
					 y - icon->height / 2.0);
		cairo_paint(cr);
		cairo_restore(cr);
		cairo_surface_destroy(surface);
		return cairo_status(cr) == CAIRO_STATUS_SUCCESS;
	}
	return 0;
}

static void select_font(cairo_t *cr, int size, int label)
{
	cairo_select_font_face(cr, label ? "sans-serif" : "monospace",
			       CAIRO_FONT_SLANT_NORMAL,
			       label ? CAIRO_FONT_WEIGHT_BOLD : CAIRO_FONT_WEIGHT_NORMAL);
	cairo_set_font_size(cr, size);
}

/* Configure events arrive before we have a compositor buffer to paint. */
int view_cell_width(int size)
{
	static int widths[257];
	if (size < 1 || size > 256) return 0;
	if (widths[size]) return widths[size];
	cairo_surface_t *surface = cairo_image_surface_create(CAIRO_FORMAT_ARGB32, 1, 1);
	cairo_t *cr = cairo_create(surface);
	cairo_text_extents_t extents;
	select_font(cr, size, 0);
	cairo_text_extents(cr, "M", &extents);
	int width = cairo_status(cr) == CAIRO_STATUS_SUCCESS ? (int)(extents.x_advance + 0.5) : 0;
	cairo_destroy(cr);
	cairo_surface_destroy(surface);
	widths[size] = width;
	return width;
}

/* A ten-unit cell at 125 percent needs alternating 12 and 13 pixel
   advances. Never accumulate the rounded advance of an individual glyph. */
static int draw_grid(cairo_t *cr, const char *buf, int length, int x, int y, int cell)
{
	cairo_glyph_t local[160], *glyphs = local;
	int count = sizeof(local) / sizeof(*local);
	cairo_status_t status = cairo_scaled_font_text_to_glyphs(cairo_get_scaled_font(cr),
		x, y, buf, length, &glyphs, &count, NULL, NULL, NULL);
	if (status == CAIRO_STATUS_SUCCESS) {
		for (int i = 0; i < count; ++i)
			glyphs[i].x = x + (double)i * cell;
		cairo_show_glyphs(cr, glyphs, count);
	}
	if (glyphs != local) cairo_glyph_free(glyphs);
	return status == CAIRO_STATUS_SUCCESS ? count * cell : 0;
}

int view_text(int x, int y, const unsigned int *chars, int n, int color, int size, int label)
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
	select_font(view_context(), size, label);
	ink(color);
	if (!label)
		return draw_grid(view_context(), buf, p - buf, x, y, view_cell_width(size));
	cairo_move_to(view_context(), x, y);
	cairo_show_text(view_context(), buf);
	double end, baseline;
	cairo_get_current_point(view_context(), &end, &baseline);
	return (int)(end - x + 0.5);
}
