/* Deterministic shortcuts on the private headless Sway seat used by test.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#define _GNU_SOURCE
#include <assert.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>
#include <wayland-client.h>
#include <xkbcommon/xkbcommon.h>
#include "keyboard.h"

static struct wl_seat *seat;
static struct zwp_virtual_keyboard_manager_v1 *manager;
static struct zwp_virtual_keyboard_v1 *keyboard;
static struct xkb_state *state;

static void global(void *data, struct wl_registry *registry, uint32_t id,
		   const char *interface, uint32_t version)
{
	(void)data;
	(void)version;
	if (!strcmp(interface, "wl_seat"))
		seat = wl_registry_bind(registry, id, &wl_seat_interface, 1);
	if (!strcmp(interface, "zwp_virtual_keyboard_manager_v1"))
		manager = wl_registry_bind(registry, id, &zwp_virtual_keyboard_manager_v1_interface, 1);
}

static void send_key(int code, int down)
{
	static unsigned tick;
	zwp_virtual_keyboard_v1_key(keyboard, ++tick, code, down);
	xkb_state_update_key(state, code + 8, down ? XKB_KEY_DOWN : XKB_KEY_UP);
	zwp_virtual_keyboard_v1_modifiers(keyboard,
		xkb_state_serialize_mods(state, XKB_STATE_MODS_DEPRESSED), 0, 0, 0);
}

int main(int argc, char **argv)
{
	/* The test harness passes a connected descriptor, never the desktop. */
	if (argc != 3) return 1;
	int swap = !strcmp(argv[2], "Caps-x Caps-e");
	struct wl_display *display = wl_display_connect_to_fd(atoi(argv[1]));
	assert(display);
	struct wl_registry *registry = wl_display_get_registry(display);
	const struct wl_registry_listener listener = {.global = global};
	wl_registry_add_listener(registry, &listener, NULL);
	wl_display_roundtrip(display);
	assert(seat && manager);
	keyboard = zwp_virtual_keyboard_manager_v1_create_virtual_keyboard(manager, seat);
	struct xkb_context *ctx = xkb_context_new(0);
	struct xkb_rule_names layout = {.rules="evdev", .model="pc105", .layout="us", .variant="", .options=swap ? "ctrl:swapcaps" : ""};
	struct xkb_keymap *map = xkb_keymap_new_from_names(ctx, &layout, 0);
	assert(map);
	state = xkb_state_new(map);
	char *text = xkb_keymap_get_as_string(map, XKB_KEYMAP_FORMAT_TEXT_V1);
	int fd = memfd_create("test-us-keymap", MFD_CLOEXEC);
	size_t len = strlen(text) + 1;
	assert(fd >= 0 && write(fd, text, len) == (ssize_t)len);
	zwp_virtual_keyboard_v1_keymap(keyboard, WL_KEYBOARD_KEYMAP_FORMAT_XKB_V1, fd, len);
	close(fd);
	free(text);
	wl_display_roundtrip(display);
	usleep(350000);
	/* evdev codes for Left Ctrl, Left Alt, Left Shift, X, E and semicolon */
	if (swap || !strcmp(argv[2], "C-x C-e")) {
		int control = swap ? 58 : 29;
		send_key(control, 1); send_key(45, 1); send_key(45, 0);
		send_key(18, 1); send_key(18, 0); send_key(control, 0);
	} else if (!strcmp(argv[2], "C-c C-m") || !strcmp(argv[2], "C-c C-d")) {
		int key = !strcmp(argv[2], "C-c C-d") ? 32 : 50;
		send_key(29, 1); send_key(46, 1); send_key(46, 0);
		send_key(key, 1); send_key(key, 0); send_key(29, 0);
	} else if (!strcmp(argv[2], "M-:")) {
		send_key(56, 1); send_key(42, 1); send_key(39, 1);
		send_key(39, 0); send_key(42, 0); send_key(56, 0);
	} else if (!strcmp(argv[2], "M-x")) {
		send_key(56, 1); send_key(45, 1); send_key(45, 0); send_key(56, 0);
	} else if (!strcmp(argv[2], "C-M-x")) {
		send_key(29, 1); send_key(56, 1); send_key(45, 1);
		send_key(45, 0); send_key(56, 0); send_key(29, 0);
	} else if (!strcmp(argv[2], "hold-left")) {
		send_key(105, 1);
		wl_display_roundtrip(display);
		usleep(850000);
		send_key(105, 0);
	} else return 2;
	wl_display_roundtrip(display);
	usleep(150000);
	zwp_virtual_keyboard_v1_destroy(keyboard);
	zwp_virtual_keyboard_manager_v1_destroy(manager);
	wl_seat_destroy(seat);
	wl_registry_destroy(registry);
	wl_display_flush(display);
	wl_display_disconnect(display);
	xkb_state_unref(state);
	xkb_keymap_unref(map);
	xkb_context_unref(ctx);
	return 0;
}
