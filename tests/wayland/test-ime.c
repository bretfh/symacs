/* Exercise text-input-v3 through an independent input method. The harness
 * passes an already connected descriptor to its private headless seat.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <wayland-client.h>
#include "input-method.h"

#define UNUSED __attribute__((unused))
#define IM struct zwp_input_method_v2
static struct wl_seat *seat;
static struct zwp_input_method_manager_v2 *manager;
static uint32_t serial;
static int active;

static void global(void *data UNUSED, struct wl_registry *registry, uint32_t id,
		   const char *name, uint32_t version UNUSED)
{
	if (!strcmp(name, "wl_seat"))
		seat = wl_registry_bind(registry, id, &wl_seat_interface, 1);
	if (!strcmp(name, "zwp_input_method_manager_v2"))
		manager = wl_registry_bind(registry, id, &zwp_input_method_manager_v2_interface, 1);
}

static void activate(void *p UNUSED, IM *im UNUSED) { active = 1; }
static void deactivate(void *p UNUSED, IM *im UNUSED) { active = 0; }
static void done(void *p UNUSED, IM *im UNUSED) { serial++; }
static void unavailable(void *p UNUSED, IM *im UNUSED) { exit(2); }
static void content(void *p UNUSED, IM *im UNUSED, uint32_t h UNUSED, uint32_t t UNUSED) {}
static void cause(void *p UNUSED, IM *im UNUSED, uint32_t c UNUSED) {}
static void surrounding(void *p UNUSED, IM *im UNUSED, const char *text,
			uint32_t cursor, uint32_t anchor)
{
	assert(!*text && !cursor && !anchor);
}

int main(int argc, char **argv)
{
	assert(argc == 2);
	struct wl_display *display = wl_display_connect_to_fd(atoi(argv[1]));
	assert(display);
	struct wl_registry *registry = wl_display_get_registry(display);
	const struct wl_registry_listener listener = {.global = global};
	wl_registry_add_listener(registry, &listener, NULL);
	assert(wl_display_roundtrip(display) >= 0 && seat && manager);
	IM *im = zwp_input_method_manager_v2_get_input_method(manager, seat);
	const struct zwp_input_method_v2_listener events = {
		.activate = activate, .deactivate = deactivate, .done = done,
		.content_type = content, .text_change_cause = cause,
		.surrounding_text = surrounding, .unavailable = unavailable
	};
	zwp_input_method_v2_add_listener(im, &events, NULL);
	assert(wl_display_roundtrip(display) >= 0);
	char line[128];
	while (fgets(line, sizeof(line), stdin)) {
		if (wl_display_roundtrip(display) < 0 || !active) return 3;
		line[strcspn(line, "\n")] = 0;
		if (line[0] == 'p')
			zwp_input_method_v2_set_preedit_string(im, line + 1, 3, 6);
		else if (line[0] == 'c')
			zwp_input_method_v2_commit_string(im, line + 1);
		else if (line[0] == 'b') {
			zwp_input_method_v2_commit_string(im, line + 1);
			zwp_input_method_v2_set_preedit_string(im, "にゅう", 6, 6);
		} else
			zwp_input_method_v2_set_preedit_string(im, "", -1, -1);
		zwp_input_method_v2_commit(im, serial);
		assert(wl_display_roundtrip(display) >= 0);
	}
	zwp_input_method_v2_destroy(im);
	zwp_input_method_manager_v2_destroy(manager);
	wl_seat_destroy(seat);
	wl_registry_destroy(registry);
	wl_display_flush(display);
	wl_display_disconnect(display);
	return 0;
}
