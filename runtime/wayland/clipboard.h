/* SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdint.h>
#include <stddef.h>
#define CLIPBOARD_LIMIT (16u * 1024 * 1024)
struct wl_display;
struct wl_registry;
struct wl_seat;
void clipboard_bind(struct wl_registry *, uint32_t);
void primary_bind(struct wl_registry *, uint32_t);
void clipboard_open(struct wl_seat *);
void clipboard_serial(uint32_t);
void clipboard_pump(void);
void clipboard_close(void);
int clipboard_available(void);
int clipboard_read(struct wl_display *, unsigned char **, size_t *, int primary);
int clipboard_copy(const unsigned char *, size_t, int primary);
int view_paste(unsigned char **, size_t *, int primary);
