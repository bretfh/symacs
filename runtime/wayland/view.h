/* SPDX-License-Identifier: GPL-3.0-or-later */
struct view_event {
	const char *type;
	int a, b, target, id;
	char *commit, *preedit; /* owned by the queue until view_poll */
};
void view_caret(int target, int x, int y, int width, int height);
int view_open(void);
int view_ensure(void);
int view_add(void *owner);
int view_bind(void *owner);
void view_remove(void *owner);
void view_focus(void *owner);
void view_title(const char *text);
int view_watch_fd(void);
void view_close(void);
struct view_event view_poll(void);
int view_wakeup_ms(void);
int view_begin(void);
int view_cell_width(int size);
void view_clip(int x, int y, int width, int height);
void view_fill(int x, int y, int width, int height, int color);
int view_icon(int x, int y, const char *name, int len);
int view_text_map(const unsigned int *chars, int n, int size, int *columns);
int view_text(int x, int y, const unsigned int *chars, int n, int color, int size, int label);
int view_end(void);
#define BAND_HEIGHT 20
#define MAX_BANDS ((16384 + BAND_HEIGHT - 1) / BAND_HEIGHT)
struct _cairo;
struct draw_history;
void draw_release(struct draw_history *);
void draw_begin(struct draw_history **, int width, int height, int pixels_w, int pixels_h);
int draw_finish(struct _cairo *, unsigned char *, unsigned char *, unsigned char *, int);
void draw_close(void);
void view_pixels(int *, int *);
struct _cairo *view_context(void);
