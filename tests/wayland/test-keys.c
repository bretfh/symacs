/* Deterministic shortcuts on the private headless Sway seat used by test.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#define _GNU_SOURCE
#include <assert.h>
#include <linux/input-event-codes.h>
#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>
#include <wayland-client.h>
#include <xkbcommon/xkbcommon.h>
#include "keyboard.h"
#include "pointer.h"

static struct wl_seat *seat;
static struct zwp_virtual_keyboard_manager_v1 *manager;
static struct zwp_virtual_keyboard_v1 *keyboard;
static struct zwlr_virtual_pointer_manager_v1 *pointers;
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
	if (!strcmp(interface, "zwlr_virtual_pointer_manager_v1"))
		pointers = wl_registry_bind(registry, id, &zwlr_virtual_pointer_manager_v1_interface, 1);
}

static void send_key(int code, int down)
{
	static unsigned tick;
	zwp_virtual_keyboard_v1_key(keyboard, ++tick, code, down);
	xkb_state_update_key(state, code + 8, down ? XKB_KEY_DOWN : XKB_KEY_UP);
	zwp_virtual_keyboard_v1_modifiers(keyboard,
		xkb_state_serialize_mods(state, XKB_STATE_MODS_DEPRESSED), 0, 0, 0);
}

static void tap(int code)
{
	send_key(code, 1);
	send_key(code, 0);
}

static int shortcut(const char *name)
{
	if (!strcmp(name, "M->")) {
		send_key(KEY_LEFTALT, 1); send_key(KEY_LEFTSHIFT, 1); tap(KEY_DOT);
		send_key(KEY_LEFTSHIFT, 0); send_key(KEY_LEFTALT, 0);
		return 1;
	}
	if (!strcmp(name, "M-w") || !strcmp(name, "M-y") || !strcmp(name, "M-x")) {
		send_key(KEY_LEFTALT, 1);
		tap(name[2] == 'w' ? KEY_W : name[2] == 'y' ? KEY_Y : KEY_X);
		send_key(KEY_LEFTALT, 0);
		return 1;
	}
	static const struct { const char *name; int prefix, key; } commands[] = {
		{"C-x C-e", KEY_X, KEY_E}, {"Caps-x Caps-e", KEY_X, KEY_E},
		{"C-x C-j", KEY_X, KEY_J},
		{"C-x C-f", KEY_X, KEY_F}, {"C-x C-s", KEY_X, KEY_S},
		{"C-x u", KEY_X, KEY_U}, {"C-x k", KEY_X, KEY_K},
		{"C-s", 0, KEY_S},
		{"C-c C-m", KEY_C, KEY_M}, {"C-c C-d", KEY_C, KEY_D},
		{"C-c C-e", KEY_C, KEY_E}, {"C-x o", KEY_X, KEY_O},
		{"C-x 1", KEY_X, KEY_1}, {"C-x 2", KEY_X, KEY_2},
		{"C-x 3", KEY_X, KEY_3}
	};
	for (size_t i = 0; i < sizeof(commands) / sizeof(*commands); ++i) {
		if (strcmp(commands[i].name, name)) continue;
		int swap = !strcmp(name, "Caps-x Caps-e");
		int control = swap ? KEY_CAPSLOCK : KEY_LEFTCTRL;
		int held = !commands[i].prefix || swap || strstr(name, " C-") != NULL;
		send_key(control, 1);
		if (commands[i].prefix) tap(commands[i].prefix);
		if (!held) send_key(control, 0);
		tap(commands[i].key);
		if (held) send_key(control, 0);
		return 1;
	}
	return 0;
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
	assert(seat);
	if (!strcmp(argv[2], "pointer")) {
		assert(pointers);
		struct zwlr_virtual_pointer_v1 *pointer =
			zwlr_virtual_pointer_manager_v1_create_virtual_pointer(pointers, seat);
		if (wl_display_roundtrip(display) < 0) return 1;
		/* Send real motion between button transitions, including during
		   a compositor pointer grab. EOF from the harness removes it. */
		char c;
		unsigned x, y, time = 0;
		while (scanf(" %c", &c) == 1) {
			if (c == 'm') {
				if (scanf("%u %u", &x, &y) != 2) return 1;
				zwlr_virtual_pointer_v1_motion_absolute(pointer, ++time, x, y, 1120, 720);
			} else if (c == 'p') {
				zwlr_virtual_pointer_v1_button(pointer, ++time, BTN_MIDDLE,
					WL_POINTER_BUTTON_STATE_PRESSED);
				zwlr_virtual_pointer_v1_button(pointer, ++time, BTN_MIDDLE,
					WL_POINTER_BUTTON_STATE_RELEASED);
			} else if (c == '+' || c == '-') {
				zwlr_virtual_pointer_v1_button(pointer, ++time, BTN_LEFT,
					c == '+' ? WL_POINTER_BUTTON_STATE_PRESSED
					         : WL_POINTER_BUTTON_STATE_RELEASED);
			} else {
				zwlr_virtual_pointer_v1_axis(pointer, ++time,
					c == 'l' || c == 'r' ? WL_POINTER_AXIS_HORIZONTAL_SCROLL
					                     : WL_POINTER_AXIS_VERTICAL_SCROLL,
					wl_fixed_from_int(c == 'd' || c == 'r' ? 10 : -10));
			}
			zwlr_virtual_pointer_v1_frame(pointer);
			if (wl_display_roundtrip(display) < 0) return 1;
		}
		zwlr_virtual_pointer_v1_destroy(pointer);
		zwlr_virtual_pointer_manager_v1_destroy(pointers);
		wl_display_flush(display);
		wl_display_disconnect(display);
		return 0;
	}
	assert(manager);
	keyboard = zwp_virtual_keyboard_manager_v1_create_virtual_keyboard(manager, seat);
	struct xkb_context *ctx = xkb_context_new(0);
	int compose = !strcmp(argv[2], "compose");
	struct xkb_rule_names layout = {.rules="evdev", .model="pc105",
		.layout=compose ? "de" : "us", .variant="",
		.options=compose ? "compose:menu" : swap ? "ctrl:swapcaps" : ""};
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
	if (compose) {
		tap(KEY_EQUAL); tap(KEY_E); /* dead acute, e */
		tap(KEY_COMPOSE); tap(KEY_O); tap(KEY_E);
		send_key(KEY_RIGHTALT, 1); tap(KEY_Q); send_key(KEY_RIGHTALT, 0);
		tap(KEY_SPACE);
	} else if (!strcmp(argv[2], "minibuffer")) {
		/* Keep one keymap and seat for the whole latency test. */
		int key;
		while ((key = getchar()) != EOF) {
			switch (key) {
			case 'm':
				send_key(KEY_LEFTALT, 1); tap(KEY_X); send_key(KEY_LEFTALT, 0);
				break;
			case 'o':
				send_key(KEY_LEFTCTRL, 1); tap(KEY_X); send_key(KEY_LEFTCTRL, 0);
				tap(KEY_5); tap(KEY_O);
				break;
			case 'f':
				send_key(KEY_LEFTCTRL, 1); tap(KEY_X); tap(KEY_F); send_key(KEY_LEFTCTRL, 0);
				break;
			case 'g':
				send_key(KEY_LEFTCTRL, 1); tap(KEY_G); send_key(KEY_LEFTCTRL, 0);
				break;
			case 'e': tap(KEY_ESC); break;
			case 'b': tap(KEY_LEFT); break;
			case 'd': tap(KEY_BACKSPACE); break;
			case 'z': tap(KEY_Z); break;
			case '+': send_key(KEY_Z, 1); break;
			case '-': send_key(KEY_Z, 0); break;
			case 't': tap(KEY_F10); break;
			case '>': tap(KEY_RIGHT); break;
			case 'v': tap(KEY_V); break;
			case 'i': tap(KEY_I); break;
			case 'l': tap(KEY_L); break;
			case 'r': tap(KEY_ENTER); break;
			default: return 2;
			}
			wl_display_flush(display);
		}
	} else if (!strcmp(argv[2], "M-:")) {
		send_key(KEY_LEFTALT, 1); send_key(KEY_LEFTSHIFT, 1); tap(KEY_SEMICOLON);
		send_key(KEY_LEFTSHIFT, 0); send_key(KEY_LEFTALT, 0);
	} else if (!strcmp(argv[2], "M-x")) {
		send_key(KEY_LEFTALT, 1); tap(KEY_X); send_key(KEY_LEFTALT, 0);
	} else if (!strcmp(argv[2], "C-M-x")) {
		send_key(KEY_LEFTCTRL, 1); send_key(KEY_LEFTALT, 1); tap(KEY_X);
		send_key(KEY_LEFTALT, 0); send_key(KEY_LEFTCTRL, 0);
	} else if (!strcmp(argv[2], "C-End") || !strcmp(argv[2], "C-Home") || !strcmp(argv[2], "C-g")) {
		send_key(KEY_LEFTCTRL, 1);
		tap(!strcmp(argv[2], "C-g") ? KEY_G : !strcmp(argv[2], "C-Home") ? KEY_HOME : KEY_END);
		send_key(KEY_LEFTCTRL, 0);
	} else if (!strcmp(argv[2], "hold-left")) {
		send_key(KEY_LEFT, 1);
		wl_display_roundtrip(display);
		usleep(850000);
		send_key(KEY_LEFT, 0);
	} else if (!shortcut(argv[2])) return 2;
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
