/* Drawing operations for the Wayland surface. GPL-3.0-or-later */
#include <cairo.h>
#include <stdint.h>
#include <pango/pangocairo.h>
#include <fontconfig/fontconfig.h>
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

/* Each run has a font chosen by Pango. Keep a cluster's offsets and
   relative advances intact, then move the next cluster to the column
   assigned by redisplay. Combining marks must stay with their base. */
static void draw_run(cairo_t *cr, const char *buf, PangoGlyphItem *run,
		     int x, int y, int cell, int size)
{
	PangoGlyphString *glyphs = pango_glyph_string_copy(run->glyphs);
	PangoGlyphItemIter iter;
	int wide = 0;
	for (int more = pango_glyph_item_iter_init_start(&iter, run, buf); more;
	     more = pango_glyph_item_iter_next_cluster(&iter)) {
		int first = iter.start_glyph, end = iter.end_glyph;
		if (first > end) {
			first = iter.end_glyph + 1;
			end = iter.start_glyph + 1;
		}
		if (first >= end) continue;
		int width = 0;
		for (int i = first; i < end; ++i) width += glyphs->glyphs[i].geometry.width;
		int target = (iter.end_char - iter.start_char) * cell * PANGO_SCALE;
		if (width > target + PANGO_SCALE) wide = 1;
		glyphs->glyphs[end-1].geometry.width += target - width;
	}
	cairo_save(cr);
	cairo_move_to(cr, x, y);
	if (wide) {
		/* A fallback font (notably an emoji font) can be wider than
		   its allotted cells. Fit the run uniformly without clipping. */
		int advance = pango_glyph_string_get_width(run->glyphs);
		int target = run->item->num_chars * cell * PANGO_SCALE;
		if (advance > target) {
			double scale = (double)target / advance;
			cairo_translate(cr, x, y - (1.0 - scale) * size * 0.35);
			cairo_scale(cr, scale, scale);
			cairo_move_to(cr, 0, 0);
			pango_cairo_show_glyph_string(cr, run->item->analysis.font, run->glyphs);
			goto done;
		}
	}
	pango_cairo_show_glyph_string(cr, run->item->analysis.font, glyphs);
done:
	cairo_restore(cr);
	pango_glyph_string_free(glyphs);
}

static int draw_shaped(cairo_t *cr, const char *buf, int length, int x, int y,
		       int cell, int size, int label)
{
	/* A private HOME, including the standalone test session, may have
	   no font covering CJK or supplementary text. Add these fallback
	   faces only in this process, leaving the chosen font first. */
	static int initialized;
	if (!initialized) {
		FcConfig *config = FcConfigGetCurrent();
		FcConfigAppFontAddFile(config, (const FcChar8 *)SXCL_UNIFONT);
		FcConfigAppFontAddFile(config, (const FcChar8 *)SXCL_UNIFONT_UPPER);
		initialized = 1;
	}
	PangoLayout *layout = pango_cairo_create_layout(cr);
	PangoFontDescription *font = pango_font_description_new();
	pango_font_description_set_family(font, label ? "sans-serif" : "monospace");
	pango_font_description_set_absolute_size(font, size * PANGO_SCALE);
	if (label) pango_font_description_set_weight(font, PANGO_WEIGHT_BOLD);
	pango_layout_set_font_description(layout, font);
	pango_font_description_free(font);
	pango_layout_set_single_paragraph_mode(layout, TRUE);
	pango_layout_set_text(layout, buf, length);
	PangoLayoutLine *line = pango_layout_get_line_readonly(layout, 0);
	int advance = 0;
	if (line && label) {
		cairo_move_to(cr, x, y);
		pango_cairo_show_layout_line(cr, line);
		pango_layout_get_pixel_size(layout, &advance, NULL);
	} else if (line) {
		for (GSList *item = line->runs; item; item = item->next) {
			PangoGlyphItem *run = item->data;
			draw_run(cr, buf, run, x + advance, y, cell, size);
			advance += run->item->num_chars * cell;
		}
	}
	g_object_unref(layout);
	return advance;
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
	ink(color);
	if (p - buf != n)
		return draw_shaped(view_context(), buf, p - buf, x, y, view_cell_width(size), size, label);
	select_font(view_context(), size, label);
	if (!label)
		return draw_grid(view_context(), buf, p - buf, x, y, view_cell_width(size));
	cairo_move_to(view_context(), x, y);
	cairo_show_text(view_context(), buf);
	double end, baseline;
	cairo_get_current_point(view_context(), &end, &baseline);
	return (int)(end - x + 0.5);
}
