/* Drawing operations for the Wayland surface. GPL-3.0-or-later */
#include <cairo.h>
#include <stdint.h>
#include <stddef.h>
#include <stdio.h>
#include <pango/pangocairo.h>
#include <fontconfig/fontconfig.h>
#include <string.h>
#include "view.h"

static void ink(cairo_t *cr, int color)
{
	cairo_set_source_rgb(cr, ((color >> 16) & 255) / 255.0,
			     ((color >> 8) & 255) / 255.0, (color & 255) / 255.0);
}

/* Retain values, never Lisp or buffer pointers. Reconstruct the pixels in
   each changed band from the background up, including translucent glyphs,
   the old cursor and any menu that just closed. Coordinates are logical. */
enum paint_kind { FILL, ICON, GRID, LABEL, SHAPED, SHAPED_LABEL };
struct command {
	int kind, x, y, width, height, color, size;
	cairo_rectangle_int_t clip;
	int first, last;          /* half-open range of horizontal bands */
	unsigned length, offset;  /* bytes in the frame's string pool */
};

struct frame {
	GArray *commands;
	GString *text;
	int width, height, pixels_w, pixels_h;
};

/* The recorder is single-threaded. Only the last committed commands
   and the two dirty maps belong to a particular surface. */
struct draw_history { struct frame last; };
static struct frame current;
static struct draw_history *history;
#define previous (history->last)
static cairo_rectangle_int_t clip;

void draw_begin(struct draw_history **slot, int width, int height, int pixels_w, int pixels_h)
{
	if (!*slot) *slot = g_new0(struct draw_history, 1);
	history = *slot;
	if (!current.commands) {
		current.commands = g_array_new(FALSE, FALSE, sizeof(struct command));
		current.text = g_string_new(NULL);
	}
	g_array_set_size(current.commands, 0);
	g_string_truncate(current.text, 0);
	current.width = width;
	current.height = height;
	current.pixels_w = pixels_w;
	current.pixels_h = pixels_h;
	clip = (cairo_rectangle_int_t){0, 0, width, height};
}

static void release_frame(struct frame *f)
{
	if (f->commands) g_array_free(f->commands, TRUE);
	if (f->text) g_string_free(f->text, TRUE);
	*f = (struct frame){0};
}

void draw_close(void)
{
	release_frame(&current);
}

void draw_release(struct draw_history *item)
{
	if (!item) return;
	if (item == history) history = NULL;
	release_frame(&item->last);
	g_free(item);
}

static void record(struct command cmd, int64_t top, int64_t bottom,
		   const char *text, unsigned length)
{
	if (clip.width <= 0 || clip.height <= 0) return;
	top = MAX(top, clip.y);
	bottom = MIN(bottom, (int64_t)clip.y + clip.height);
	if (top >= bottom || bottom <= 0 || top >= current.height) return;
	/* Include the edge pixels of antialiased clips at fractional scale. */
	cmd.first = MAX(0, top - 2) / BAND_HEIGHT;
	cmd.last = (MIN(current.height, bottom + 2) + BAND_HEIGHT - 1) / BAND_HEIGHT;
	cmd.clip = clip;
	cmd.length = length;
	if (length) {
		cmd.offset = current.text->len;
		g_string_append_len(current.text, text, length + 1);
	}
	g_array_append_val(current.commands, cmd);
}

void view_clip(int x, int y, int width, int height)
{
	clip = (cairo_rectangle_int_t){x, y, width, height};
}

void view_fill(int x, int y, int width, int height, int color)
{
	if (!view_context() || width <= 0 || height <= 0) return;
	record((struct command){.kind=FILL, .x=x, .y=y, .width=width,
				.height=height, .color=color}, y, (int64_t)y + height, NULL, 0);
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
		record((struct command){.kind=ICON, .x=x, .y=y, .size=i},
		       (int64_t)y - icon->height, (int64_t)y + icon->height, NULL, 0);
		return 1;
	}
	return 0;
}

static void paint_icon(cairo_t *cr, const struct command *cmd)
{
	const struct icon *icon = &icons[cmd->size];
	cairo_surface_t *surface = cairo_image_surface_create_for_data(
		(unsigned char *)icon->pixels, CAIRO_FORMAT_ARGB32,
		icon->width, icon->height, icon->width * 4);
	cairo_save(cr);
	cairo_set_source_surface(cr, surface, cmd->x - icon->width / 2.0,
				 cmd->y - icon->height / 2.0);
	cairo_paint(cr);
	cairo_restore(cr);
	cairo_surface_destroy(surface);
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

static PangoLayout *text_layout(cairo_t *cr, const char *buf, int length, int size, int label)
{
	/* A private HOME, including the standalone test session, may have
	   no font covering CJK or supplementary text. Add these fallback
	   faces only in this process, leaving the chosen font first. */
	static int initialized;
	if (!initialized) {
		FcConfig *config = FcConfigGetCurrent();
		if (*SXCL_UNIFONT) FcConfigAppFontAddFile(config, (const FcChar8 *)SXCL_UNIFONT);
		if (*SXCL_UNIFONT_UPPER) FcConfigAppFontAddFile(config, (const FcChar8 *)SXCL_UNIFONT_UPPER);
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
	return layout;
}

static int draw_shaped(cairo_t *cr, const char *buf, int length, int x, int y,
		       int cell, int size, int label, int measure)
{
	PangoLayout *layout = text_layout(cr, buf, length, size, label);
	PangoLayoutLine *line = pango_layout_get_line_readonly(layout, 0);
	int advance = 0;
	if (line && label) {
		if (!measure) {
			cairo_move_to(cr, x, y);
			pango_cairo_show_layout_line(cr, line);
		}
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

static int encode_text(char *buf, const unsigned int *chars, int n)
{
	char *p = buf;
	for (int i = 0; i < n; i++) {
		unsigned int c = chars[i];
		if (c < 32 || !g_unichar_validate(c)) c = 0xfffd;
		p += g_unichar_to_utf8(c, p);
	}
	*p = 0;
	return p - buf;
}

/* The grid assigns one cell per code point, even when several form a
   single grapheme. Paint and hit testing must see the same Pango runs.
   Cursor boundaries (unlike glyph boundaries) keep ligatures editable. */
int view_text_map(const unsigned int *chars, int n, int size, int *columns)
{
	if (!view_context() || !n || size < 1 || size > 256) return 0;
	char buf[4 * 8192 + 1];
	int length = encode_text(buf, chars, n);
	if (length == n) return 0;
	PangoLayout *layout = text_layout(view_context(), buf, length, size, 0);
	PangoLayoutLine *line = pango_layout_get_line_readonly(layout, 0);
	int count, used = 0, changed = 0;
	const PangoLogAttr *attrs = pango_layout_get_log_attrs_readonly(layout, &count);
	int starts[8192];
	if (line && count == n + 1) {
		for (int i = 0; i < n; i++)
			starts[i] = !i || attrs[i].is_cursor_position ? i : starts[i-1];
		for (GSList *item = line->runs; item; item = item->next) {
			PangoItem *run = ((PangoGlyphItem *)item->data)->item;
			int first = g_utf8_pointer_to_offset(buf, buf + run->offset);
			int len = run->num_chars;
			if (first < 0 || len > n - first || len > n - used) break;
			for (int i = 0; i < len; i++) {
				int logical = first + ((run->analysis.level & 1) ? len - 1 - i : i);
				columns[used] = starts[logical];
				changed |= columns[used] != used;
				used++;
			}
		}
	}
	g_object_unref(layout);
	return used == n && changed;
}

int view_text(int x, int y, const unsigned int *chars, int n, int color, int size, int label)
{
	if (!view_context() || size < 1 || size > 256) return 0;
	char buf[4 * 8192 + 1];
	int length = encode_text(buf, chars, n);
	cairo_t *cr = view_context();
	int shaped = length != n;
	int kind = label ? (shaped ? SHAPED_LABEL : LABEL) : (shaped ? SHAPED : GRID);
	if (n)
		record((struct command){.kind=kind, .x=x, .y=y, .color=color, .size=size},
		       (int64_t)y - 2 * size, (int64_t)y + size, buf, length);
	if (!label) return n * view_cell_width(size);
	/* Menu accelerators use the label advance during layout. */
	if (shaped) return draw_shaped(cr, buf, length, x, y, 0, size, 1, 1);
	cairo_text_extents_t extents;
	select_font(cr, size, 1);
	cairo_text_extents(cr, buf, &extents);
	return (int)(extents.x_advance + 0.5);
}

static int same_command(const struct command *x, const struct command *y)
{
	/* Pool offsets can change when a preceding string grows. */
	return !memcmp(x, y, offsetof(struct command, offset)) &&
	       (!x->length || !memcmp(current.text->str + x->offset,
				       previous.text->str + y->offset, x->length));
}

static const struct command *next_in_band(const struct frame *f, int band, unsigned *at)
{
	while (*at < f->commands->len) {
		const struct command *cmd = &g_array_index(f->commands, struct command, (*at)++);
		if (band >= cmd->first && band < cmd->last) return cmd;
	}
	return NULL;
}

/* Compare the ordered operations that can touch this band. Inserting an
   extra face run in the first line needn't invalidate all following lines. */
static int changed(int band)
{
	unsigned a = 0, b = 0;
	for (;;) {
		const struct command *x = next_in_band(&current, band, &a);
		const struct command *y = next_in_band(&previous, band, &b);
		if (!x || !y) return x != y;
		if (!same_command(x, y)) return 1;
	}
}

static void replay(cairo_t *cr, int start, int end)
{
	cairo_rectangle_int_t last = {0};
	cairo_save(cr);
	cairo_set_operator(cr, CAIRO_OPERATOR_CLEAR);
	cairo_paint(cr);
	cairo_restore(cr);
	cairo_save(cr);
	for (unsigned i = 0; i < current.commands->len; ++i) {
		const struct command *cmd = &g_array_index(current.commands, struct command, i);
		if (cmd->last <= start || cmd->first >= end) continue;
		if (memcmp(&cmd->clip, &last, sizeof last)) {
			/* Retain the outer damage clip across changes of pane. */
			cairo_restore(cr);
			cairo_save(cr);
			last = cmd->clip;
			cairo_rectangle(cr, last.x, last.y, last.width, last.height);
			cairo_clip(cr);
		}
		if (cmd->kind == ICON) {
			paint_icon(cr, cmd);
			continue;
		}
		ink(cr, cmd->color);
		if (cmd->kind == FILL) {
			cairo_rectangle(cr, cmd->x, cmd->y, cmd->width, cmd->height);
			cairo_fill(cr);
			continue;
		}
		const char *text = current.text->str + cmd->offset;
		if (cmd->kind == SHAPED || cmd->kind == SHAPED_LABEL) {
			draw_shaped(cr, text, cmd->length, cmd->x, cmd->y,
				    view_cell_width(cmd->size), cmd->size, cmd->kind == SHAPED_LABEL, 0);
		} else {
			select_font(cr, cmd->size, cmd->kind == LABEL);
			if (cmd->kind == GRID)
				draw_grid(cr, text, cmd->length, cmd->x, cmd->y, view_cell_width(cmd->size));
			else {
				cairo_move_to(cr, cmd->x, cmd->y);
				cairo_show_text(cr, text);
			}
		}
	}
	cairo_restore(cr);
}

static int paint_bands(cairo_t *cr, const unsigned char *dirty, int count)
{
	int fractional = current.pixels_w % current.width || current.pixels_h % current.height;
	int rows = 0;
	for (int b = 0; b < count; ) {
		int first = b;
		if (fractional) {
			/* At fractional scales Pixman rounds a filtered sample
			   differently when the top of a clip moves. Use stable
			   strip boundaries for both full and partial paints. */
			b = MIN(count, b + 4);
			if (dirty && !memchr(dirty + first, 1, b - first)) continue;
		} else {
			if (dirty && !dirty[b]) { ++b; continue; }
			while (b < count && (!dirty || dirty[b])) ++b;
		}
		/* Place the outer clip on exact physical pixel boundaries. */
		int top = first * BAND_HEIGHT * current.pixels_h / current.height;
		int end = MIN(b * BAND_HEIGHT, current.height) * current.pixels_h / current.height;
		double scale = (double)current.height / current.pixels_h;
		cairo_save(cr);
		cairo_rectangle(cr, 0, top * scale, current.width, (end - top) * scale);
		cairo_clip(cr);
		replay(cr, dirty ? first : 0, dirty ? b : count);
		cairo_restore(cr);
		rows += end - top;
	}
	return rows;
}

/* Every image accumulates the changes since it was last submitted.
   Never read or write the pixels of an image owned by the compositor. */
int draw_finish(cairo_t *cr, unsigned char *dirty, unsigned char *other,
		unsigned char *damage, int verify)
{
	int reset = current.width != previous.width || current.height != previous.height ||
		current.pixels_w != previous.pixels_w || current.pixels_h != previous.pixels_h;
	int count = (current.height + BAND_HEIGHT - 1) / BAND_HEIGHT;
	if (reset) memset(damage, 1, count);
	else if (current.commands->len == previous.commands->len) {
		/* Most keys change a run and the cursor without changing the
		   number of operations. Compare this common case in one pass. */
		memset(damage, 0, count);
		for (unsigned i = 0; i < current.commands->len; ++i) {
			const struct command *x = &g_array_index(current.commands, struct command, i);
			const struct command *y = &g_array_index(previous.commands, struct command, i);
			if (!same_command(x, y)) {
				memset(damage + x->first, 1, x->last - x->first);
				memset(damage + y->first, 1, y->last - y->first);
			}
		}
	} else {
		for (int b = 0; b < count; ++b) damage[b] = changed(b);
	}
	for (int b = 0; b < count; ++b)
		if (damage[b]) dirty[b] = other[b] = 1;
	int rows = paint_bands(cr, dirty, count);
	memset(dirty, 0, count);
	if (verify) {
		cairo_surface_t *image = cairo_get_target(cr);
		cairo_surface_t *full = cairo_image_surface_create(CAIRO_FORMAT_ARGB32,
							current.pixels_w, current.pixels_h);
		double x, y;
		cairo_surface_get_device_scale(image, &x, &y);
		cairo_surface_set_device_scale(full, x, y);
		cairo_t *reference = cairo_create(full);
		paint_bands(reference, NULL, count);
		cairo_surface_flush(image);
		cairo_surface_flush(full);
		if (cairo_status(reference) != CAIRO_STATUS_SUCCESS) rows = -1;
		else {
			uint32_t *a = (uint32_t *)cairo_image_surface_get_data(image);
			uint32_t *b = (uint32_t *)cairo_image_surface_get_data(full);
			int pixels = current.pixels_w * current.pixels_h;
			if (memcmp(a, b, (size_t)pixels * 4)) {
				int first = 0, last = pixels - 1, different = 0;
				while (a[first] == b[first]) ++first;
				while (a[last] == b[last]) --last;
				for (int j = first; j <= last; j++) different += a[j] != b[j];
				fprintf(stderr, "Harbor %dx%d: %d pixels differ (%d,%d through %d,%d), %08x expected %08x, painted %d rows\n",
					current.pixels_w, current.pixels_h, different,
					first % current.pixels_w, first / current.pixels_w,
					last % current.pixels_w, last / current.pixels_w,
					a[first], b[first], rows);
				rows = -1;
			}
		}
		cairo_destroy(reference);
		cairo_surface_destroy(full);
	}
	struct frame swap = previous;
	previous = current;
	current = swap;
	return cairo_status(cr) == CAIRO_STATUS_SUCCESS ? rows : -1;
}
