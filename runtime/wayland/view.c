/* One Wayland connection with a toplevel for each editor frame. SPDX-License-Identifier: GPL-3.0-or-later */
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <limits.h>
#include <string.h>
#include <stdlib.h>
#include <unistr.h>
#include <xkbcommon/xkbcommon-compose.h>
#include <sys/mman.h>
#include <sys/select.h>
#include <unistd.h>
#include <time.h>
#include <cairo.h>
#include <linux/input-event-codes.h>
#include <wayland-client.h>
#include <wayland-cursor.h>
#include <xkbcommon/xkbcommon.h>
#include "xdg.h"
#include "activation.h"
#include "decoration.h"
#include "viewporter.h"
#include "fractional.h"
#include "text-input.h"
#include "view.h"
#include "clipboard.h"

struct image {
	struct wl_buffer *buffer;
	void *data;
	size_t size;
	int w, h, busy;
	unsigned char dirty[MAX_BANDS];
};

struct pane {
	struct pane *next;
	void *owner; /* identity only, never dereferenced */
	int id;
	struct draw_history *history;
	struct wl_surface *surface;
	struct wp_viewport *viewport;
	struct wp_fractional_scale_v1 *fractional;
	int scale, last_width, last_height;
	struct xdg_surface *xdg;
	struct xdg_toplevel *top;
	struct zxdg_toplevel_decoration_v1 *decoration;
	uint32_t pending_mode, decoration_mode;
	int width, height, configured, activated, pending_active;
	struct image images[2], *drawing;
	cairo_t *cr;
	int target, cx, cy, cw, ch;
};

static struct {
	struct pane *panes, *paint, *keys, *mouse, *ime;
	int next_id;
	struct wl_display *display;
	struct wl_registry *registry;
	struct wl_compositor *compositor;
	struct wp_viewporter *viewporter;
	struct wp_fractional_scale_manager_v1 *scale_manager;
	struct wl_shm *shm;
	struct wl_seat *seat;
	struct wl_keyboard *keyboard;
	struct wl_pointer *pointer;
	struct wl_cursor_theme *cursors;
	struct wl_surface *cursor_surface;
	int pointer_x, pointer_y;
	struct xkb_context *context;
	struct xkb_state *state;
	struct xkb_compose_state *compose;
	struct xdg_wm_base *wm;
	struct xdg_activation_v1 *activation;
	struct xdg_activation_token_v1 *token;
	struct pane *requested;
	uint32_t serial;
	struct zxdg_decoration_manager_v1 *decorations;
	int closed;
	struct zwp_text_input_manager_v3 *inputs;
	struct zwp_text_input_v3 *input;
	int composing;
	struct view_event edit;
	struct wl_array events;
	size_t head;
	uint32_t repeating;
	int rate, delay;
	int64_t due; /* monotonic microseconds */
} v;

/* Wayland callbacks only queue data. Lisp runs in the editor command loop. */
static void emit(struct pane *pane, const char *type, int a, int b)
{
	if (!pane) return;
	/* Do not let a fast pointer queue hundreds of stale drag positions.
	   Never coalesce across a key or button transition. */
	if (v.events.size && !strcmp(type, "motion")) {
		struct view_event *last = (struct view_event *)v.events.data
			+ v.events.size / sizeof(*last) - 1;
		if (last->id == pane->id && !strcmp(last->type, type)) {
			last->a = a;
			last->b = b;
			return;
		}
	}
	struct view_event *event = wl_array_add(&v.events, sizeof(*event));
	if (!event) { v.closed = 1; return; }
	*event = (struct view_event){.id = pane->id, .type = type, .a = a, .b = b};
}

/* The editor owns the process locale. Choose the user's Compose table
   without changing it or the editor's numeric and reader conventions. */
static void open_compose(void)
{
	const char *locale = getenv("LC_ALL");
	if (!locale || !*locale) locale = getenv("LC_CTYPE");
	if (!locale || !*locale) locale = getenv("LANG");
	struct xkb_compose_table *table = xkb_compose_table_new_from_locale(
		v.context, locale && *locale ? locale : "C", XKB_COMPOSE_COMPILE_NO_FLAGS);
	if (table) {
		v.compose = xkb_compose_state_new(table, XKB_COMPOSE_STATE_NO_FLAGS);
		xkb_compose_table_unref(table);
	}
}

static void reset_input(void)
{
	v.due = 0;
	if (v.compose) xkb_compose_state_reset(v.compose);
}

#define UNUSED __attribute__((unused))
/* Optional text-input-v3. Never send surrounding buffer contents.
   The only client state is which field has focus and its logical caret
   rectangle. Only done publishes the input method's double-buffered edit. */
static void discard_input(void)
{
	free(v.edit.commit);
	free(v.edit.preedit);
	v.edit = (struct view_event){.type = "composition", .a = -1, .b = -1};
}

static void queue_input(void)
{
	/* Empty acknowledgements and focus changes should not interrupt
	   the editor's current prefix or enter its command history. */
	if (!v.composing && !v.edit.commit && !v.edit.preedit) return;
	v.composing = v.edit.preedit != NULL;
	struct view_event *event = wl_array_add(&v.events, sizeof(*event));
	if (!event) { discard_input(); v.closed = 1; return; }
	v.edit.id = v.ime->id;
	v.edit.target = v.ime->target;
	*event = v.edit;
	v.edit.commit = v.edit.preedit = NULL;
	discard_input();
}

static void input_enable(void)
{
	if (!v.ime || !v.ime->target) return;
	zwp_text_input_v3_enable(v.input);
	zwp_text_input_v3_set_content_type(v.input, ZWP_TEXT_INPUT_V3_CONTENT_HINT_NONE,
					  ZWP_TEXT_INPUT_V3_CONTENT_PURPOSE_NORMAL);
	zwp_text_input_v3_set_cursor_rectangle(v.input, v.ime->cx, v.ime->cy, v.ime->cw, v.ime->ch);
	zwp_text_input_v3_commit(v.input);
}

void view_caret(int target, int x, int y, int w, int h)
{
	struct pane *pane = v.paint;
	if (!v.input || !pane) return;
	int old = pane->target;
	if (target == old && pane->cx == x && pane->cy == y && pane->cw == w && pane->ch == h) return;
	pane->cx = x; pane->cy = y; pane->cw = w; pane->ch = h;
	pane->target = target;
	if (v.ime != pane) return;
	if (target != old) {
		discard_input();
		if (old) {
			zwp_text_input_v3_disable(v.input);
			zwp_text_input_v3_commit(v.input);
		}
		v.composing = 0;
		input_enable();
	} else if (target) {
		zwp_text_input_v3_set_cursor_rectangle(v.input, x, y, w, h);
		zwp_text_input_v3_commit(v.input);
	}
}

static struct pane *find_surface(struct wl_surface *surface)
{
	for (struct pane *pane = v.panes; pane; pane = pane->next)
		if (pane->surface == surface) return pane;
	return NULL;
}

static void input_enter(void *data UNUSED, struct zwp_text_input_v3 *input UNUSED,
			struct wl_surface *surface)
{
	v.ime = find_surface(surface);
	discard_input();
	v.composing = 0;
	input_enable();
}

static void input_leave(void *data UNUSED, struct zwp_text_input_v3 *input UNUSED,
			struct wl_surface *surface UNUSED)
{
	discard_input();
	if (v.ime && v.ime->target) queue_input();
	v.ime = NULL;
}

static void replace_input(char **dst, const char *text)
{
	free(*dst);
	*dst = text && *text ? strdup(text) : NULL;
	if (text && *text && !*dst) v.closed = 1;
}

static int input_offset(const char *text, int offset)
{
	if (!text || offset < 0 || (size_t)offset > strlen(text) ||
	    u8_check((const uint8_t *)text, offset)) return -1;
	return u8_mbsnlen((const uint8_t *)text, offset);
}

static void input_preedit(void *data UNUSED, struct zwp_text_input_v3 *input UNUSED,
			  const char *text, int32_t begin, int32_t end)
{
	replace_input(&v.edit.preedit, text);
	v.edit.a = input_offset(text, begin);
	v.edit.b = input_offset(text, end);
}

static void input_commit(void *data UNUSED, struct zwp_text_input_v3 *input UNUSED,
			 const char *text)
{
	replace_input(&v.edit.commit, text);
}

static void input_delete(void *data UNUSED, struct zwp_text_input_v3 *input UNUSED,
			 uint32_t before UNUSED, uint32_t after UNUSED)
{
	/* No set_surrounding_text, so there is no advertised range to delete. */
}

static void input_done(void *data UNUSED, struct zwp_text_input_v3 *input UNUSED,
		       uint32_t serial UNUSED)
{
	/* A stale serial still delivers text. No surrounding state is echoed. */
	if (v.ime && v.ime->target) queue_input();
	else discard_input();
}

static const struct zwp_text_input_v3_listener input_events = {
	.enter = input_enter, .leave = input_leave, .preedit_string = input_preedit,
	.commit_string = input_commit, .delete_surrounding_text = input_delete, .done = input_done
};

static void keymap(void *p UNUSED, struct wl_keyboard *kb UNUSED,
		   uint32_t format, int fd, uint32_t size)
{
	reset_input();
	if (format == WL_KEYBOARD_KEYMAP_FORMAT_XKB_V1 && size > 0) {
		char *text = mmap(NULL, size, PROT_READ, MAP_PRIVATE, fd, 0);
		if (text != MAP_FAILED) {
			struct xkb_keymap *map = xkb_keymap_new_from_buffer(
				v.context, text, size - 1, XKB_KEYMAP_FORMAT_TEXT_V1, 0);
			if (map) {
				xkb_state_unref(v.state);
				v.state = xkb_state_new(map);
				xkb_keymap_unref(map);
			}
			munmap(text, size);
		}
	}
	close(fd);
}

static void enter(void *p UNUSED, struct wl_keyboard *k UNUSED, uint32_t s,
		  struct wl_surface *surf UNUSED, struct wl_array *keys UNUSED)
{
	v.keys = find_surface(surf);
	clipboard_serial(s);
	if (v.panes && v.panes->next) emit(v.keys, "focus", 0, 0);
}
static void leave(void *p UNUSED, struct wl_keyboard *k UNUSED, uint32_t s UNUSED,
		  struct wl_surface *surf UNUSED) { v.keys = NULL; reset_input(); clipboard_serial(0); }

static void repeat_info(void *p UNUSED, struct wl_keyboard *kb UNUSED,
			int32_t rate, int32_t delay)
{
	v.rate = rate;
	v.delay = delay;
	v.due = 0;
}

static int64_t now_us(void)
{
	struct timespec t;
	clock_gettime(CLOCK_MONOTONIC, &t);
	return (int64_t)t.tv_sec * 1000000 + t.tv_nsec / 1000;
}
static void modifiers(void *p UNUSED, struct wl_keyboard *k UNUSED, uint32_t s UNUSED,
		      uint32_t depressed, uint32_t latched, uint32_t locked, uint32_t group)
{
	if (v.state) xkb_state_update_mask(v.state, depressed, latched, locked, 0, 0, group);
}

static int active(const char *mod)
{
	return xkb_state_mod_name_is_active(v.state, mod, XKB_STATE_MODS_EFFECTIVE) > 0;
}

/* Consume only modifiers used by this key's translation. A layout
   using AltGr for text must not accidentally turn it into an M- command. */
static int shortcut_mod(xkb_keycode_t key, const char *name)
{
	if (!active(name)) return 0;
	xkb_mod_index_t index = xkb_keymap_mod_get_index(xkb_state_get_keymap(v.state), name);
	return xkb_state_mod_index_is_consumed2(v.state, key, index, XKB_CONSUMED_MODE_GTK) <= 0;
}

static int compose_key(xkb_keysym_t sym, int mods)
{
	if (!v.compose) return 0;
	if (mods || sym == XKB_KEY_Escape || sym == XKB_KEY_BackSpace) {
		xkb_compose_state_reset(v.compose);
		return 0;
	}
	if (xkb_compose_state_feed(v.compose, sym) == XKB_COMPOSE_FEED_IGNORED)
		return 0;
	switch (xkb_compose_state_get_status(v.compose)) {
	case XKB_COMPOSE_NOTHING: return 0;
	case XKB_COMPOSE_COMPOSING: v.due = 0; return 1;
	case XKB_COMPOSE_CANCELLED: reset_input(); return 1;
	case XKB_COMPOSE_COMPOSED: {
		/* XCompose entries can produce several Unicode scalars. */
		int size = xkb_compose_state_get_utf8(v.compose, NULL, 0);
		char *text = size > 0 ? malloc((size_t)size + 1) : NULL;
		if (text && xkb_compose_state_get_utf8(v.compose, text, (size_t)size + 1) == size) {
			for (int i = 0; i < size;) {
				ucs4_t u;
				int n = u8_mbtoucr(&u, (const uint8_t *)text + i, size - i);
				if (n <= 0) break;
				if (u >= 32) emit(v.keys, "key", u, 0);
				i += n;
			}
		}
		free(text);
		reset_input();
		return 1;
	}
	}
	return 0;
}

/* Only repeat ordinary key presses, never a partial or completed sequence. */
static int send_key(uint32_t code)
{
	xkb_keycode_t key = code + 8;
	xkb_keysym_t sym = xkb_state_key_get_one_sym(v.state, key);
	int mods = shortcut_mod(key, XKB_MOD_NAME_CTRL) | (shortcut_mod(key, XKB_MOD_NAME_ALT) << 1)
		| (shortcut_mod(key, XKB_MOD_NAME_LOGO) << 2);
	if (compose_key(sym, mods)) return 0;
	int c;
	switch (sym) {
	case XKB_KEY_Return: case XKB_KEY_KP_Enter: c = -1; break;
	case XKB_KEY_BackSpace: c = -2; break;
	case XKB_KEY_Tab: case XKB_KEY_ISO_Left_Tab: c = -3; break;
	case XKB_KEY_Escape: c = -4; break;
	case XKB_KEY_Left: c = -5; break;
	case XKB_KEY_Right: c = -6; break;
	case XKB_KEY_Up: c = -7; break;
	case XKB_KEY_Down: c = -8; break;
	case XKB_KEY_Home: c = -9; break;
	case XKB_KEY_End: c = -10; break;
	case XKB_KEY_Delete: c = -11; break;
	case XKB_KEY_Page_Up: c = -12; break;
	case XKB_KEY_Page_Down: c = -13; break;
	case XKB_KEY_F10: c = -14; break;
	case XKB_KEY_Insert: c = -15; break;
	default:
		/* Keep the existing dedicated menu event for F10. */
		if (sym >= XKB_KEY_F1 && sym <= XKB_KEY_F35) {
			c = -16 - (int)(sym - XKB_KEY_F1);
			break;
		}
		c = xkb_keysym_to_utf32(sym);
		if (c < 32) return 0;
	}
	if ((c < 0 || (mods == 1 && (c == 'v' || c == 'V'))) &&
	    active(XKB_MOD_NAME_SHIFT)) mods |= 8;
	emit(v.keys, "key", c, mods);
	return 1;
}

static void key(void *p UNUSED, struct wl_keyboard *kb UNUSED, uint32_t serial,
		uint32_t time UNUSED, uint32_t code, uint32_t state)
{
	if (!v.state) return;
	if (state != WL_KEYBOARD_KEY_STATE_PRESSED) {
		if (code == v.repeating) v.due = 0;
		return;
	}
	v.serial = serial;
	clipboard_serial(serial);
	if (send_key(code) && v.rate > 0 && xkb_keymap_key_repeats(xkb_state_get_keymap(v.state), code + 8)) {
		v.repeating = code;
		v.due = now_us() + (int64_t)v.delay * 1000;
	}
}

static const struct wl_keyboard_listener keys = {
	.keymap = keymap, .enter = enter, .leave = leave, .key = key, .modifiers = modifiers,
	.repeat_info = repeat_info
};

static void seat_name(void *p UNUSED, struct wl_seat *s UNUSED, const char *n UNUSED) {}

static void pointer_motion(void *p UNUSED, struct wl_pointer *ptr UNUSED,
			   uint32_t time UNUSED, wl_fixed_t x, wl_fixed_t y)
{
	v.pointer_x = wl_fixed_to_int(x);
	v.pointer_y = wl_fixed_to_int(y);
	if (v.mouse) emit(v.mouse, "motion", v.pointer_x, v.pointer_y);
}

static void pointer_enter(void *p, struct wl_pointer *ptr, uint32_t serial,
			  struct wl_surface *surface, wl_fixed_t x, wl_fixed_t y)
{
	v.mouse = find_surface(surface);
	if (!v.mouse) return;
	pointer_motion(p, ptr, 0, x, y);
	if (!v.cursors) v.cursors = wl_cursor_theme_load(NULL, 24, v.shm);
	if (!v.cursors) return;
	struct wl_cursor *cursor = wl_cursor_theme_get_cursor(v.cursors, "left_ptr");
	if (!cursor) cursor = wl_cursor_theme_get_cursor(v.cursors, "xterm");
	if (!cursor || !cursor->image_count) return;
	struct wl_cursor_image *image = cursor->images[0];
	struct wl_buffer *buffer = wl_cursor_image_get_buffer(image);
	if (!buffer) return;
	if (!v.cursor_surface)
		v.cursor_surface = wl_compositor_create_surface(v.compositor);
	if (!v.cursor_surface) return;
	wl_pointer_set_cursor(ptr, serial, v.cursor_surface, image->hotspot_x, image->hotspot_y);
	wl_surface_attach(v.cursor_surface, buffer, 0, 0);
	wl_surface_damage(v.cursor_surface, 0, 0, image->width, image->height);
	wl_surface_commit(v.cursor_surface);
}

static void pointer_leave(void *p UNUSED, struct wl_pointer *ptr UNUSED,
			  uint32_t serial UNUSED, struct wl_surface *surface UNUSED)
{
	emit(v.mouse, "motion", -1, -1);
	v.mouse = NULL;
}

static void pointer_button(void *p UNUSED, struct wl_pointer *ptr UNUSED,
			   uint32_t serial, uint32_t time UNUSED,
			   uint32_t button, uint32_t state)
{
	if (v.mouse && state == WL_POINTER_BUTTON_STATE_PRESSED) {
		v.serial = serial;
		clipboard_serial(serial);
	}
	if (v.mouse && button == BTN_MIDDLE && state == WL_POINTER_BUTTON_STATE_PRESSED)
		emit(v.mouse, "middle", v.pointer_x, v.pointer_y);
	if (v.mouse && button == BTN_LEFT)
		emit(v.mouse, state == WL_POINTER_BUTTON_STATE_PRESSED ? "press" : "release",
		     v.pointer_x, v.pointer_y);
}

static void pointer_axis(void *p UNUSED, struct wl_pointer *ptr UNUSED,
			 uint32_t time UNUSED, uint32_t axis, wl_fixed_t value)
{
	if (!v.mouse || !value) return;
	if (axis == WL_POINTER_AXIS_HORIZONTAL_SCROLL ||
	    (v.state && active(XKB_MOD_NAME_SHIFT)))
		emit(v.mouse, value > 0 ? "wheel-right" : "wheel-left", v.pointer_x, v.pointer_y);
	else if (axis == WL_POINTER_AXIS_VERTICAL_SCROLL)
		emit(v.mouse, value > 0 ? "wheel-down" : "wheel-up", v.pointer_x, v.pointer_y);
}

/* The seat is bound at version 4, before pointer frames were introduced. */
static const struct wl_pointer_listener pointer_events = {
	.enter = pointer_enter, .leave = pointer_leave, .motion = pointer_motion,
	.button = pointer_button, .axis = pointer_axis
};

static void capabilities(void *p UNUSED, struct wl_seat *seat, uint32_t caps)
{
	if ((caps & WL_SEAT_CAPABILITY_POINTER) && !v.pointer) {
		v.pointer = wl_seat_get_pointer(seat);
		wl_pointer_add_listener(v.pointer, &pointer_events, NULL);
	} else if (!(caps & WL_SEAT_CAPABILITY_POINTER) && v.pointer) {
		wl_pointer_destroy(v.pointer);
		v.pointer = NULL;
		v.mouse = NULL;
	}
	if ((caps & WL_SEAT_CAPABILITY_KEYBOARD) && !v.keyboard) {
		v.keyboard = wl_seat_get_keyboard(seat);
		wl_keyboard_add_listener(v.keyboard, &keys, NULL);
	} else if (!(caps & WL_SEAT_CAPABILITY_KEYBOARD) && v.keyboard) {
		wl_keyboard_destroy(v.keyboard);
		v.keyboard = NULL;
		v.keys = NULL;
		reset_input();
	}
}
static const struct wl_seat_listener seat_listener = { .capabilities = capabilities, .name = seat_name };

static void ping(void *p UNUSED, struct xdg_wm_base *wm, uint32_t serial)
{
	xdg_wm_base_pong(wm, serial);
}
static const struct xdg_wm_base_listener wm_listener = { .ping = ping };

static void global(void *p UNUSED, struct wl_registry *r, uint32_t id,
		   const char *interface, uint32_t version)
{
	if (!strcmp(interface, "zwp_text_input_manager_v3"))
		v.inputs = wl_registry_bind(r, id, &zwp_text_input_manager_v3_interface, 1);
	if (!strcmp(interface, "xdg_activation_v1") && !v.activation)
		v.activation = wl_registry_bind(r, id, &xdg_activation_v1_interface, 1);
	if (!strcmp(interface, "wl_data_device_manager")) clipboard_bind(r, id);
	if (!strcmp(interface, "zwp_primary_selection_device_manager_v1")) primary_bind(r, id);
	if (!strcmp(interface, "wl_compositor") && !v.compositor)
		v.compositor = wl_registry_bind(r, id, &wl_compositor_interface, version < 6 ? version : 6);
	if (!strcmp(interface, "wp_viewporter") && !v.viewporter)
		v.viewporter = wl_registry_bind(r, id, &wp_viewporter_interface, 1);
	if (!strcmp(interface, "wp_fractional_scale_manager_v1") && !v.scale_manager)
		v.scale_manager = wl_registry_bind(r, id, &wp_fractional_scale_manager_v1_interface, 1);
	if (!strcmp(interface, "wl_shm") && !v.shm)
		v.shm = wl_registry_bind(r, id, &wl_shm_interface, 1);
	if (!strcmp(interface, "wl_seat") && !v.seat) {
		v.seat = wl_registry_bind(r, id, &wl_seat_interface, version < 4 ? version : 4);
		wl_seat_add_listener(v.seat, &seat_listener, NULL);
	}
	if (!strcmp(interface, "zxdg_decoration_manager_v1") && !v.decorations)
		v.decorations = wl_registry_bind(r, id,
			&zxdg_decoration_manager_v1_interface, 1);
	if (!strcmp(interface, "xdg_wm_base") && !v.wm) {
		v.wm = wl_registry_bind(r, id, &xdg_wm_base_interface, 1);
		xdg_wm_base_add_listener(v.wm, &wm_listener, NULL);
	}
}
static void removed(void *p UNUSED, struct wl_registry *r UNUSED, uint32_t id UNUSED) {}
static const struct wl_registry_listener registry_listener = {global, removed};

/* Keep editor geometry, hits and pointer events in surface coordinates.
   Only the two shm images and Cairo need to know the raster scale. */
static void scale_to(struct pane *pane, uint32_t scale)
{
	if (!scale || scale > 8 * 120 || scale == (uint32_t)pane->scale) return;
	pane->scale = scale;
	if (pane->configured) emit(pane, "size", pane->width, pane->height);
}
static void preferred_scale(void *p UNUSED, struct wp_fractional_scale_v1 *s UNUSED,
			    uint32_t scale)
{
	scale_to(p, scale);
}
static const struct wp_fractional_scale_v1_listener scale_events = {
	.preferred_scale = preferred_scale
};
static void buffer_scale(void *p UNUSED, struct wl_surface *s UNUSED, int32_t scale)
{
	if (!((struct pane *)p)->fractional && scale > 0 && scale <= 8) scale_to(p, 120 * scale);
}
static void output_change(void *p UNUSED, struct wl_surface *s UNUSED, struct wl_output *o UNUSED) {}
static void transform(void *p UNUSED, struct wl_surface *s UNUSED, uint32_t t UNUSED) {}
static const struct wl_surface_listener buffer_events = {
	.enter = output_change, .leave = output_change, .preferred_buffer_scale = buffer_scale,
	.preferred_buffer_transform = transform
};

static void decoration_configure(void *p UNUSED,
				 struct zxdg_toplevel_decoration_v1 *it UNUSED,
				 uint32_t mode)
{
	struct pane *pane = p;
	/* A decoration change belongs to the next xdg_surface.configure. */
	pane->pending_mode = mode;
}
static const struct zxdg_toplevel_decoration_v1_listener decoration_listener = {
	.configure = decoration_configure
};

static void configure(void *p UNUSED, struct xdg_surface *xdg, uint32_t serial)
{
	struct pane *pane = p;
	xdg_surface_ack_configure(xdg, serial);
	if (pane->pending_mode != pane->decoration_mode) {
		pane->decoration_mode = pane->pending_mode;
		emit(pane, "decoration", pane->decoration_mode ==
		     ZXDG_TOPLEVEL_DECORATION_V1_MODE_SERVER_SIDE, 0);
	}
	/* A compositor can activate a toplevel with no keyboard attached.
	   When there is a keyboard, wl_keyboard.enter owns input focus. */
	if (!v.keyboard && !pane->activated && pane->pending_active && v.panes->next)
		emit(pane, "focus", 0, 0);
	pane->activated = pane->pending_active;
	pane->configured = 1;
	emit(pane, "size", pane->width, pane->height);
}
static const struct xdg_surface_listener surface_listener = {configure};

static void resize(void *p UNUSED, struct xdg_toplevel *top UNUSED,
		   int32_t w, int32_t h, struct wl_array *states UNUSED)
{
	struct pane *pane = p;
	uint32_t *state;
	pane->pending_active = 0;
	wl_array_for_each(state, states)
		if (*state == XDG_TOPLEVEL_STATE_ACTIVATED) pane->pending_active = 1;
	if (w > 0) pane->width = w;
	if (h > 0) pane->height = h;
}
static void closed(void *p UNUSED, struct xdg_toplevel *top UNUSED)
{
	struct pane *pane = p;
	/* Keep the connection usable for the editor's save/cancel prompts.
	   Only an actual disconnect forces the view to shut down. */
	if (v.keys == pane) v.due = 0;
	emit(pane, "request-close", 0, 0);
}
static const struct xdg_toplevel_listener top_listener = {.configure = resize, .close = closed};

int view_open(void)
{
	if (v.display) return !v.closed;
	wl_array_init(&v.events);
	v.display = wl_display_connect(NULL);
	if (!v.display) return 0;
	v.context = xkb_context_new(0);
	v.registry = wl_display_get_registry(v.display);
	wl_registry_add_listener(v.registry, &registry_listener, NULL);
	if (wl_display_roundtrip(v.display) < 0 || !v.context || !v.compositor ||
	    !v.shm || !v.wm) {
		view_close();
		return 0;
	}
	open_compose();
	clipboard_open(v.seat);
	if (v.inputs && v.seat) {
		v.input = zwp_text_input_manager_v3_get_text_input(v.inputs, v.seat);
		zwp_text_input_v3_add_listener(v.input, &input_events, NULL);
	}
	return 1;
}

/* Queue stable integer identities, never editor objects. Late events from
   a destroyed surface cannot select a newly allocated editor frame. */
int view_add(void *owner)
{
	if (!v.display || v.closed || v.next_id == INT_MAX) return 0;
	struct pane *pane = calloc(1, sizeof(*pane));
	if (!pane) return 0;
	pane->owner = owner;
	pane->id = ++v.next_id;
	pane->next = v.panes;
	v.panes = pane;
	if (!v.paint) v.paint = pane;
	pane->width = 960;
	pane->height = 600;
	pane->scale = 120;
	pane->surface = wl_compositor_create_surface(v.compositor);
	wl_surface_add_listener(pane->surface, &buffer_events, pane);
	if (v.viewporter && v.scale_manager) {
		pane->viewport = wp_viewporter_get_viewport(v.viewporter, pane->surface);
		pane->fractional = wp_fractional_scale_manager_v1_get_fractional_scale(v.scale_manager, pane->surface);
		wp_fractional_scale_v1_add_listener(pane->fractional, &scale_events, pane);
	}
	pane->xdg = xdg_wm_base_get_xdg_surface(v.wm, pane->surface);
	xdg_surface_add_listener(pane->xdg, &surface_listener, pane);
	pane->top = xdg_surface_get_toplevel(pane->xdg);
	xdg_toplevel_add_listener(pane->top, &top_listener, pane);
	xdg_toplevel_set_title(pane->top, "SXCL");
	xdg_toplevel_set_app_id(pane->top, "sxemacs-cl");
	xdg_toplevel_set_min_size(pane->top, 420, 230);
	/* Match Harbor's %open-window. Without negotiation River treats
	   this surface as a client that supplies its own title bar. */
	if (v.decorations) {
		pane->decoration = zxdg_decoration_manager_v1_get_toplevel_decoration(
			v.decorations, pane->top);
		zxdg_toplevel_decoration_v1_add_listener(pane->decoration,
			&decoration_listener, pane);
		zxdg_toplevel_decoration_v1_set_mode(pane->decoration,
			ZXDG_TOPLEVEL_DECORATION_V1_MODE_SERVER_SIDE);
	}
	wl_surface_commit(pane->surface);
	wl_display_flush(v.display);
	return pane->id;
}

int view_bind(void *owner)
{
	for (struct pane *pane = v.panes; pane; pane = pane->next)
		if (pane->owner == owner || !pane->owner) {
			v.paint = pane;
			return pane->id;
		}
	return 0;
}

static void cancel_focus(void)
{
	if (v.token) xdg_activation_token_v1_destroy(v.token);
	v.token = NULL;
	v.requested = NULL;
}

static void token_done(void *data UNUSED, struct xdg_activation_token_v1 *token,
		       const char *value)
{
	if (token != v.token) return;
	xdg_activation_v1_activate(v.activation, value, v.requested->surface);
	cancel_focus();
}

static const struct xdg_activation_token_v1_listener activation_listener = {token_done};

void view_focus(void *owner)
{
	/* Activation is a compositor decision. Do not assume a grant until
	   the corresponding keyboard enter or toplevel configure arrives. */
	if (!v.activation || !v.seat || !v.serial) return;
	for (struct pane *pane = v.panes; pane; pane = pane->next) {
		if (pane->owner != owner) continue;
		if (v.requested == pane) return;
		cancel_focus();
		if (pane == v.keys) return;
		v.requested = pane;
		v.token = xdg_activation_v1_get_activation_token(v.activation);
		xdg_activation_token_v1_add_listener(v.token, &activation_listener, NULL);
		xdg_activation_token_v1_set_serial(v.token, v.serial, v.seat);
		if (v.keys) xdg_activation_token_v1_set_surface(v.token, v.keys->surface);
		xdg_activation_token_v1_set_app_id(v.token, "sxemacs-cl");
		xdg_activation_token_v1_commit(v.token);
		wl_display_flush(v.display);
		return;
	}
}

void view_title(const char *text)
{
	if (v.paint) xdg_toplevel_set_title(v.paint->top, text);
}

int view_ensure(void)
{
	return view_open() && (v.panes || view_add(NULL));
}

/* The editor owns this handle. Only libwayland may read the socket. */
int view_watch_fd(void)
{
	if (!v.display || v.closed) return -1;
	int fd = fcntl(wl_display_get_fd(v.display), F_DUPFD_CLOEXEC, 3);
	if (fd >= FD_SETSIZE) {
		close(fd);
		return -1;
	}
	return fd;
}

int view_paste(unsigned char **text, size_t *len, int primary)
{
	return clipboard_read(v.display, text, len, primary);
}

/* An event already decoded by libwayland may no longer have a readable
   descriptor. Wake the command loop again after it dispatches a menu key. */
int view_wakeup_ms(void)
{
	if (v.events.size) return 1;
	if (!v.due) return 0;
	int64_t left = v.due - now_us();
	return left <= 0 ? 1 : (int)((left + 999) / 1000);
}

struct view_event view_poll(void)
{
	if (!v.display) return (struct view_event){0};
	if (!v.closed && !v.events.size) {
		struct pollfd fd = {wl_display_get_fd(v.display), POLLIN, 0};
		if (wl_display_dispatch_pending(v.display) < 0 ||
		    (wl_display_flush(v.display) < 0 && errno != EAGAIN) ||
		    (poll(&fd, 1, 0) > 0 && wl_display_dispatch(v.display) < 0))
			v.closed = 1;
	}
	clipboard_pump();
	/* Process queued releases before synthesizing an additional press.
	   Don't replay a backlog after Lisp has been busy. */
	if (v.due && !v.events.size && now_us() >= v.due) {
		int64_t interval = v.rate > 1000 ? 1000 : 1000000 / v.rate;
		if (!send_key(v.repeating)) v.due = 0;
		/* Preserve phase across late wakeups, skipping missed ticks. */
		if (v.due) v.due += (1 + (now_us() - v.due) / interval) * interval;
	}
	if (v.closed) return (struct view_event){.type = "close"};
	if (v.events.size) {
		struct view_event e = ((struct view_event *)v.events.data)[v.head++];
		if (v.head * sizeof(e) == v.events.size) v.head = v.events.size = 0;
		return e;
	}
	return (struct view_event){0};
}

static void release(void *data, struct wl_buffer *buffer UNUSED)
{
	((struct image *)data)->busy = 0;
}
static const struct wl_buffer_listener image_listener = {release};

static void discard(struct image *i)
{
	if (i->buffer) wl_buffer_destroy(i->buffer);
	if (i->data) munmap(i->data, i->size);
	*i = (struct image){0};
}

static int prepare(struct image *i)
{
	struct pane *pane = v.paint;
	/* The fractional scale protocol specifies nearest-integer rounding. */
	if (pane->width > 16384 || pane->height > 16384) return 0;
	int w = (pane->width * pane->scale + 60) / 120, h = (pane->height * pane->scale + 60) / 120;
	if (i->w == w && i->h == h && i->buffer) return 1;
	if (!w || !h || w > 16384 || h > 16384 || (size_t)w * h > 32u * 1024 * 1024) return 0;
	discard(i);
	size_t size = (size_t)w * h * 4;
	int fd = memfd_create("sxcl-view", MFD_CLOEXEC);
	if (fd < 0) return 0;
	if (ftruncate(fd, size) < 0) { close(fd); return 0; }
	void *data = mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
	if (data == MAP_FAILED) { close(fd); return 0; }
	struct wl_shm_pool *pool = wl_shm_create_pool(v.shm, fd, size);
	close(fd);
	memset(i->dirty, 1, sizeof i->dirty);
	i->data = data;
	i->w = w;
	i->h = h;
	i->size = size;
	i->buffer = wl_shm_pool_create_buffer(pool, 0, i->w, i->h, 4 * i->w,
					     WL_SHM_FORMAT_ARGB8888);
	wl_shm_pool_destroy(pool);
	wl_buffer_add_listener(i->buffer, &image_listener, i);
	return 1;
}

int view_begin(void)
{
	struct pane *pane = v.paint;
	if (!pane || !pane->configured || v.closed || pane->cr) return 0;
	struct image *i = pane->images[0].busy ? &pane->images[1] : &pane->images[0];
	if (i->busy) return 0;
	if (!prepare(i)) { v.closed = 1; return 0; }
	cairo_surface_t *s = cairo_image_surface_create_for_data(i->data,
		CAIRO_FORMAT_ARGB32, i->w, i->h, 4 * i->w);
	cairo_surface_set_device_scale(s, (double)i->w / pane->width, (double)i->h / pane->height);
	pane->cr = cairo_create(s);
	cairo_surface_destroy(s);
	pane->drawing = i;
	draw_begin(&pane->history, pane->width, pane->height, i->w, i->h);
	return 1;
}

cairo_t *view_context(void) { return v.paint ? v.paint->cr : NULL; }
int view_end(void)
{
	struct pane *pane = v.paint;
	if (!pane || !pane->cr) return 0;
	struct image *i = pane->drawing;
	struct image *other = i == pane->images ? &pane->images[1] : &pane->images[0];
	unsigned char damage[MAX_BANDS];
	int rows = draw_finish(pane->cr, i->dirty, other->dirty, damage,
			       getenv("SXCL_VERIFY_DAMAGE") != NULL);
	cairo_destroy(pane->cr);
	pane->cr = NULL;
	pane->drawing = NULL;
	i->busy = 1;
	if (pane->viewport) wp_viewport_set_destination(pane->viewport, pane->width, pane->height);
	else if (wl_surface_get_version(pane->surface) >= WL_SURFACE_SET_BUFFER_SCALE_SINCE_VERSION)
		wl_surface_set_buffer_scale(pane->surface, pane->scale / 120);
	wl_surface_attach(pane->surface, i->buffer, 0, 0);
	/* Advertise only differences from the previous commit. The image
	   we just brought up to date may have needed more work than that. */
	int count = (pane->height + BAND_HEIGHT - 1) / BAND_HEIGHT;
	for (int b = 0; b < count; ) {
		if (!damage[b]) { ++b; continue; }
		int y = b * BAND_HEIGHT;
		while (b < count && damage[b]) ++b;
		int bottom = b == count ? pane->height : b * BAND_HEIGHT;
		if (wl_surface_get_version(pane->surface) >= WL_SURFACE_DAMAGE_BUFFER_SINCE_VERSION) {
			int top_px = y * i->h / pane->height;
			wl_surface_damage_buffer(pane->surface, 0, top_px, i->w,
						 bottom * i->h / pane->height - top_px);
		} else {
			wl_surface_damage(pane->surface, 0, y, pane->width, bottom - y);
		}
	}
	pane->last_width = i->w;
	pane->last_height = i->h;
	wl_surface_commit(pane->surface);
	wl_display_flush(v.display);
	return rows;
}

void view_pixels(int *w, int *h)
{
	struct pane *pane = v.paint;
	*w = pane ? pane->last_width : 0;
	*h = pane ? pane->last_height : 0;
}

void view_remove(void *owner)
{
	struct pane **link = &v.panes;
	while (*link && (*link)->owner != owner) link = &(*link)->next;
	struct pane *pane = *link;
	if (!pane) return;
	*link = pane->next;
	if (v.requested == pane) cancel_focus();
	if (v.paint == pane) v.paint = v.panes;
	if (v.keys == pane) { v.keys = NULL; reset_input(); }
	if (v.mouse == pane) v.mouse = NULL;
	if (v.ime == pane) { v.ime = NULL; discard_input(); v.composing = 0; }
	if (pane->cr) cairo_destroy(pane->cr);
	draw_release(pane->history);
	discard(&pane->images[0]);
	discard(&pane->images[1]);
	if (pane->decoration) zxdg_toplevel_decoration_v1_destroy(pane->decoration);
	if (pane->top) xdg_toplevel_destroy(pane->top);
	if (pane->xdg) xdg_surface_destroy(pane->xdg);
	if (pane->fractional) wp_fractional_scale_v1_destroy(pane->fractional);
	if (pane->viewport) wp_viewport_destroy(pane->viewport);
	if (pane->surface) wl_surface_destroy(pane->surface);
	free(pane);
	wl_display_flush(v.display);
}

void view_close(void)
{
	if (!v.display) return;
	while (v.panes) view_remove(v.panes->owner);
	draw_close();
	if (v.pointer) wl_pointer_destroy(v.pointer);
	if (v.cursor_surface) wl_surface_destroy(v.cursor_surface);
	if (v.cursors) wl_cursor_theme_destroy(v.cursors);
	if (v.keyboard) wl_keyboard_destroy(v.keyboard);
	clipboard_close();
	discard_input();
	while (v.head < v.events.size / sizeof(struct view_event)) {
		struct view_event *event = (struct view_event *)v.events.data + v.head++;
		free(event->commit);
		free(event->preedit);
	}
	if (v.input) zwp_text_input_v3_destroy(v.input);
	if (v.inputs) zwp_text_input_manager_v3_destroy(v.inputs);
	if (v.seat) wl_seat_destroy(v.seat);
	xkb_state_unref(v.state);
	xkb_compose_state_unref(v.compose);
	xkb_context_unref(v.context);
	if (v.decorations) zxdg_decoration_manager_v1_destroy(v.decorations);
	if (v.scale_manager) wp_fractional_scale_manager_v1_destroy(v.scale_manager);
	if (v.viewporter) wp_viewporter_destroy(v.viewporter);
	if (v.activation) xdg_activation_v1_destroy(v.activation);
	if (v.wm) xdg_wm_base_destroy(v.wm);
	if (v.shm) wl_shm_destroy(v.shm);
	if (v.compositor) wl_compositor_destroy(v.compositor);
	wl_registry_destroy(v.registry);
	wl_display_flush(v.display);
	wl_display_disconnect(v.display);
	wl_array_release(&v.events);
	memset(&v, 0, sizeof(v));
}
