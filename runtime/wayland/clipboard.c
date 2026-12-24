/* Clipboard and primary selection for the Harbor view's Wayland seat. GPL-3.0-or-later */
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <signal.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>
#include <wayland-client.h>
#include "clipboard.h"
#include "primary.h"

#define UNUSED __attribute__((unused))
static struct wl_data_device_manager *manager;
static struct wl_data_device *device;
static struct wl_data_offer *selection, *drag;
static struct wl_data_source *source;
static struct zwp_primary_selection_device_manager_v1 *primary_manager;
static struct zwp_primary_selection_device_v1 *primary_device;
static struct zwp_primary_selection_offer_v1 *primary_offer;
static struct zwp_primary_selection_source_v1 *primary_source;
static uint32_t serial;
static int consumed;
static const char *const types[] = {
	"text/plain;charset=utf-8", "text/plain;charset=UTF-8",
	"text/plain; charset=utf-8", "UTF8_STRING", "text/plain", NULL
};

static void *preferred(void *best, const char *type)
{
	for (int i = 0; types[i] && types[i] != best; ++i)
		if (!strcmp(type, types[i])) return (void *)types[i];
	return best;
}

static void mime(void *p UNUSED, struct wl_data_offer *offer, const char *type)
{
	wl_data_offer_set_user_data(offer, preferred(wl_data_offer_get_user_data(offer), type));
}
static const struct wl_data_offer_listener offer_events = { .offer = mime };

static void offered(void *p UNUSED, struct wl_data_device *d UNUSED,
		    struct wl_data_offer *offer)
{
	wl_data_offer_add_listener(offer, &offer_events, NULL);
}

static void selected(void *p UNUSED, struct wl_data_device *d UNUSED,
		     struct wl_data_offer *offer)
{
	if (selection) wl_data_offer_destroy(selection);
	selection = offer;
	consumed = 0;
}

/* Drag offers share the device but never replace the clipboard. */
static void leave(void *p UNUSED, struct wl_data_device *d UNUSED)
{
	if (drag) wl_data_offer_destroy(drag);
	drag = NULL;
}
static void enter(void *p, struct wl_data_device *d, uint32_t s UNUSED,
		  struct wl_surface *surface UNUSED, wl_fixed_t x UNUSED,
		  wl_fixed_t y UNUSED, struct wl_data_offer *offer)
{
	leave(p, d);
	drag = offer;
}
static void motion(void *p UNUSED, struct wl_data_device *d UNUSED,
		   uint32_t time UNUSED, wl_fixed_t x UNUSED, wl_fixed_t y UNUSED) {}
static const struct wl_data_device_listener device_events = {
	.data_offer = offered, .selection = selected, .enter = enter,
	.motion = motion, .leave = leave, .drop = leave
};

void clipboard_bind(struct wl_registry *registry, uint32_t id)
{
	if (!manager)
		manager = wl_registry_bind(registry, id, &wl_data_device_manager_interface, 1);
}

/* The optional primary protocol has independent ownership and offers.
   It shares UTF-8 conversion and bounded transfers with the clipboard. */
void primary_bind(struct wl_registry *registry, uint32_t id)
{
	if (!primary_manager)
		primary_manager = wl_registry_bind(registry, id,
			&zwp_primary_selection_device_manager_v1_interface, 1);
}

static void primary_mime(void *p UNUSED, struct zwp_primary_selection_offer_v1 *offer,
			 const char *type)
{
	void *best = zwp_primary_selection_offer_v1_get_user_data(offer);
	zwp_primary_selection_offer_v1_set_user_data(offer, preferred(best, type));
}
static const struct zwp_primary_selection_offer_v1_listener primary_types = {
	.offer = primary_mime
};

static void primary_offered(void *p UNUSED, struct zwp_primary_selection_device_v1 *d UNUSED,
			    struct zwp_primary_selection_offer_v1 *offer)
{
	zwp_primary_selection_offer_v1_add_listener(offer, &primary_types, NULL);
}

static void primary_selected(void *p UNUSED, struct zwp_primary_selection_device_v1 *d UNUSED,
			     struct zwp_primary_selection_offer_v1 *offer)
{
	if (primary_offer) zwp_primary_selection_offer_v1_destroy(primary_offer);
	primary_offer = offer;
}
static const struct zwp_primary_selection_device_v1_listener primary_events = {
	.data_offer = primary_offered, .selection = primary_selected
};

void clipboard_open(struct wl_seat *seat)
{
	if (primary_manager && seat && !primary_device) {
		primary_device = zwp_primary_selection_device_manager_v1_get_device(primary_manager, seat);
		if (primary_device)
			zwp_primary_selection_device_v1_add_listener(primary_device, &primary_events, NULL);
	}
	if (manager && seat && !device) {
		device = wl_data_device_manager_get_data_device(manager, seat);
		wl_data_device_add_listener(device, &device_events, NULL);
	}
}

void clipboard_serial(uint32_t s) { serial = s; }

int clipboard_available(void)
{
	return !source && selection && wl_data_offer_get_user_data(selection);
}

struct payload {
	size_t size;
	unsigned refs;
	unsigned char data[];
};
static struct payload *owned, *primary_owned;

/* current-kill requests a string synchronously. Only fetch on demand,
   before returning to the command loop. A wedged owner can't stall a
   command indefinitely. Never insert a truncated selection. */
int clipboard_read(struct wl_display *display, unsigned char **text, size_t *size, int primary)
{
	const char *type = NULL;
	if (primary) {
		/* Waiting on our own Wayland source would block its send callback. */
		if (primary_owned) {
			*size = primary_owned->size;
			*text = malloc(*size + 1);
			if (!*text) return -1;
			memcpy(*text, primary_owned->data, *size);
			return 1;
		}
		if (primary_offer) type = zwp_primary_selection_offer_v1_get_user_data(primary_offer);
		if (!type) return 0;
	} else if (!clipboard_available() || consumed) return 0;
	int fds[2];
	if (pipe2(fds, O_CLOEXEC) < 0) return -1;
	int fd = fds[0], result = -1;
	size_t cap = 8192, used = 0;
	unsigned char *buf = malloc(cap);
	if (primary) zwp_primary_selection_offer_v1_receive(primary_offer, type, fds[1]);
	else wl_data_offer_receive(selection, wl_data_offer_get_user_data(selection), fds[1]);
	close(fds[1]);
	if (!buf || wl_display_flush(display) < 0) goto done;
	struct pollfd pollfd = {fd, POLLIN, 0};
	struct timespec start, now;
	clock_gettime(CLOCK_MONOTONIC, &start);
	for (;;) {
		clock_gettime(CLOCK_MONOTONIC, &now);
		int ms = 2000 - (now.tv_sec - start.tv_sec) * 1000
			- (now.tv_nsec - start.tv_nsec) / 1000000;
		if (ms <= 0) break;
		int ready = poll(&pollfd, 1, ms);
		if (ready < 0 && errno == EINTR) continue;
		if (ready <= 0) break;
		if (used == cap) {
			if (cap > CLIPBOARD_LIMIT) break;
			cap = cap == CLIPBOARD_LIMIT ? cap + 1 : cap * 2;
			unsigned char *next = realloc(buf, cap);
			if (!next) break;
			buf = next;
		}
		ssize_t n = read(fd, buf + used, cap - used);
		if (n < 0 && errno == EINTR) continue;
		if (n < 0) break;
		if (!n) {
			if (!primary) consumed = 1;
			*text = buf;
			*size = used;
			buf = NULL;
			result = 1;
			break;
		}
		used += n;
	}
done:
	close(fd);
	free(buf);
	return result;
}

/* Keep the bytes alive across owner changes. A slow reader must never
   block keyboard events, or receive part of a subsequent kill. */
static struct transfer {
	struct payload *text;
	size_t offset;
	int fd;
} transfers[8];

static void unref(struct payload *text)
{
	if (text && !--text->refs) free(text);
}

static void finish(struct transfer *t)
{
	close(t->fd);
	unref(t->text);
	t->text = NULL;
}

void clipboard_pump(void)
{
	for (struct transfer *t = transfers; t < transfers + 8; ++t) {
		if (!t->text) continue;
		struct payload *text = t->text;
		/* A paste client may disappear at any time. */
		struct sigaction ignore = {.sa_handler = SIG_IGN}, previous;
		sigemptyset(&ignore.sa_mask);
		sigaction(SIGPIPE, &ignore, &previous);
		ssize_t n = write(t->fd, text->data + t->offset, text->size - t->offset);
		int err = errno;
		sigaction(SIGPIPE, &previous, NULL);
		if (n < 0 && (err == EAGAIN || err == EINTR)) continue;
		if (n > 0) t->offset += n;
		if (n <= 0 || t->offset == text->size) finish(t);
	}
}

static void transfer(struct payload *owned, int fd)
{
	if (fcntl(fd, F_SETFL, O_NONBLOCK) == 0) {
		for (struct transfer *t = transfers; t < transfers + 8; ++t)
			if (!t->text) {
				owned->refs++;
				*t = (struct transfer){owned, 0, fd};
				return;
			}
	}
	close(fd);
}
static void send_text(void *p, struct wl_data_source *s UNUSED, const char *type UNUSED, int fd)
{
	transfer(p, fd);
}
static void primary_send(void *p, struct zwp_primary_selection_source_v1 *s UNUSED,
			 const char *type UNUSED, int fd)
{
	transfer(p, fd);
}
static void primary_cancelled(void *p UNUSED, struct zwp_primary_selection_source_v1 *s)
{
	zwp_primary_selection_source_v1_destroy(s);
	primary_source = NULL;
	unref(primary_owned);
	primary_owned = NULL;
}
static const struct zwp_primary_selection_source_v1_listener primary_source_events = {
	.send = primary_send, .cancelled = primary_cancelled
};

static void target(void *p UNUSED, struct wl_data_source *s UNUSED, const char *type UNUSED) {}
static void cancelled(void *p UNUSED, struct wl_data_source *s)
{
	wl_data_source_destroy(s);
	source = NULL;
	unref(owned);
	owned = NULL;
}
static const struct wl_data_source_listener source_events = {
	.target = target, .send = send_text, .cancelled = cancelled
};

int clipboard_copy(const unsigned char *data, size_t size, int primary)
{
	if (!serial || (primary ? !primary_device : !device) || size > CLIPBOARD_LIMIT) return 0;
	struct payload *text = malloc(sizeof(*text) + size);
	if (!text) return 0;
	text->refs = 1;
	text->size = size;
	memcpy(text->data, data, size);
	if (primary) {
		struct zwp_primary_selection_source_v1 *next =
			zwp_primary_selection_device_manager_v1_create_source(primary_manager);
		if (!next) { free(text); return 0; }
		if (primary_source) primary_cancelled(NULL, primary_source);
		primary_source = next;
		primary_owned = text;
		zwp_primary_selection_source_v1_add_listener(next, &primary_source_events, text);
		for (int i = 0; types[i]; ++i)
			zwp_primary_selection_source_v1_offer(next, types[i]);
		zwp_primary_selection_device_v1_set_selection(primary_device, next, serial);
		return 1;
	}
	struct wl_data_source *next = wl_data_device_manager_create_data_source(manager);
	if (!next) { free(text); return 0; }
	if (source) cancelled(NULL, source);
	source = next;
	owned = text;
	wl_data_source_add_listener(source, &source_events, text);
	for (int i = 0; types[i]; ++i) wl_data_source_offer(source, types[i]);
	wl_data_device_set_selection(device, source, serial);
	return 1;
}

void clipboard_close(void)
{
	for (struct transfer *t = transfers; t < transfers + 8; ++t)
		if (t->text) finish(t);
	if (source) cancelled(NULL, source);
	if (primary_source) primary_cancelled(NULL, primary_source);
	primary_selected(NULL, primary_device, NULL);
	if (primary_device) zwp_primary_selection_device_v1_destroy(primary_device);
	if (primary_manager) zwp_primary_selection_device_manager_v1_destroy(primary_manager);
	primary_device = NULL;
	primary_manager = NULL;
	leave(NULL, device);
	selected(NULL, device, NULL);
	if (device) wl_data_device_destroy(device);
	if (manager) wl_data_device_manager_destroy(manager);
	device = NULL;
	manager = NULL;
	serial = 0;
}
