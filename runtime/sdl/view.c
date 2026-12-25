/* Symacs adapter for LGE's SDL3 raster host. SPDX-License-Identifier: GPL-3.0-or-later */
#include <lge-sdl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "view.h"
#include "clipboard.h"

struct pane {
	struct pane *next;
	void *owner;
	lge_window *host;
	SDL_Window *window;
	SDL_WindowID id;
	struct draw_history *history;
	cairo_t *cr;
	unsigned char dirty[MAX_BANDS];
	int width, height, pw, ph, target, resizing, shortcut, composing;
	float scroll_x, scroll_y;
};
static struct pane *panes, *paint;
static int copied, next_id;
static const char *pending;
static SDL_WindowID pending_id;

int view_open(void)
{
	SDL_SetHint(SDL_HINT_APP_ID, "symacs");
	return 1;
}

int view_add(void *owner)
{
	struct pane *p = calloc(1, sizeof *p);
	if (!p) return 0;
	p->host = lge_open("Symacs", 960, 600);
	if (!p->host) {
		fprintf(stderr, "LGE: %s\n", SDL_GetError());
		free(p);
		return 0;
	}
	p->window = lge_native(p->host);
	p->id = ++next_id;
	SDL_SetWindowMinimumSize(p->window, 240, 140);
	p->owner = owner;
	p->resizing = 1;
	p->next = panes;
	paint = panes = p;
	return p->id;
}

int view_ensure(void) { return panes || view_add(NULL); }
int view_bind(void *owner)
{
	for (struct pane *p = panes; p; p = p->next)
		if (owner == p->owner || !p->owner) {
			paint = p;
			return p->id;
		}
	return 0;
}

void view_focus(void *owner)
{
	for (struct pane *p = panes; p; p = p->next)
		if (p->owner == owner && p->window != SDL_GetKeyboardFocus()) SDL_RaiseWindow(p->window);
}

void view_title(const char *text)
{
	if (paint) SDL_SetWindowTitle(paint->window, text);
}

void view_remove(void *owner)
{
	for (struct pane **slot = &panes; *slot; slot = &(*slot)->next) {
		struct pane *p = *slot;
		if (p->owner != owner) continue;
		*slot = p->next;
		if (p == paint) paint = panes;
		if (pending_id == p->id) pending = NULL;
		draw_release(p->history);
		lge_close(p->host);
		free(p);
		break;
	}
}

void view_close(void)
{
	while (panes) view_remove(panes->owner);
	draw_close();
	copied = 0;
}

int view_begin(void)
{
	struct pane *p = paint;
	if (!p || p->cr) return 0;
	p->cr = lge_begin(p->host, &p->width, &p->height, &p->pw, &p->ph);
	if (!p->cr) return 0;
	if (p->height > MAX_BANDS * BAND_HEIGHT) {
		p->cr = NULL;
		lge_present(p->host);
		return 0;
	}
	draw_begin(&p->history, p->width, p->height, p->pw, p->ph);
	return 1;
}

cairo_t *view_context(void) { return paint ? paint->cr : NULL; }
int view_end(void)
{
	struct pane *p = paint;
	if (!p || !p->cr) return 0;
	unsigned char damage[MAX_BANDS], unused[MAX_BANDS];
	int rows = draw_finish(p->cr, p->dirty, unused, damage, getenv("SXCL_VERIFY_DAMAGE") != NULL);
	p->cr = NULL;
	if (!lge_present(p->host)) p->resizing = 1;
	return rows;
}

void view_pixels(int *w, int *h)
{
	*w = paint ? paint->pw : 0;
	*h = paint ? paint->ph : 0;
}

void view_caret(int target, int x, int y, int width, int height)
{
	if (!paint) return;
	paint->target = target;
	if (target) {
		SDL_Rect rect = {x, y, width, height};
		SDL_SetTextInputArea(paint->window, &rect, 0);
	}
}

int clipboard_available(void) { return !copied && SDL_HasClipboardText(); }
int clipboard_copy(const unsigned char *text, size_t size, int primary)
{
	if (size > CLIPBOARD_LIMIT || memchr(text, 0, size)) return 0;
	char *s = malloc(size + 1);
	if (!s) return 0;
	memcpy(s, text, size);
	s[size] = 0;
	int ok = primary ? SDL_SetPrimarySelectionText(s) : SDL_SetClipboardText(s);
	free(s);
	if (ok && !primary) copied = 1;
	return ok;
}

int view_paste(unsigned char **text, size_t *len, int primary)
{
	if (!primary && !clipboard_available()) return 0;
	char *s = primary ? SDL_GetPrimarySelectionText() : SDL_GetClipboardText();
	if (!s) return -1;
	*len = strlen(s);
	*text = *len <= CLIPBOARD_LIMIT ? (unsigned char *)strdup(s) : NULL;
	SDL_free(s);
	if (!*text) return -1;
	if (!primary) copied = 1;
	return 1;
}

static int special(SDL_Keycode k)
{
	switch (k) {
	case SDLK_RETURN: case SDLK_KP_ENTER: return -1;
	case SDLK_BACKSPACE: return -2;
	case SDLK_TAB: return -3;
	case SDLK_ESCAPE: return -4;
	case SDLK_LEFT: return -5;
	case SDLK_RIGHT: return -6;
	case SDLK_UP: return -7;
	case SDLK_DOWN: return -8;
	case SDLK_HOME: return -9;
	case SDLK_END: return -10;
	case SDLK_DELETE: return -11;
	case SDLK_PAGEUP: return -12;
	case SDLK_PAGEDOWN: return -13;
	case SDLK_F10: return -14;
	case SDLK_INSERT: return -15;
	default:
		if (k >= SDLK_F1 && k <= SDLK_F12) return -16 - (int)(k - SDLK_F1);
		if (k >= SDLK_F13 && k <= SDLK_F24) return -28 - (int)(k - SDLK_F13);
		return 0;
	}
}

/* SDL owns its event queue. The editor timer pumps it on the main thread. */
int view_watch_fd(void) { return -1; }
int view_wakeup_ms(void) { return pending || SDL_HasEvents(SDL_EVENT_FIRST, SDL_EVENT_LAST) ? 1 : 0; }

#define EVENT(kind, x, y) ((struct view_event){.type = kind, .id = p->id, .a = (x), .b = (y)})
struct view_event view_poll(void)
{
	SDL_Event e;
	for (struct pane *p = panes; p; p = p->next) {
		if (p->resizing) {
			int w, h;
			p->resizing = 0;
			if (SDL_GetWindowSize(p->window, &w, &h) && w > 0 && h > 0)
				return EVENT("size", w, h);
		}
	}
	while (panes) {
		/* Consume committed UTF-8 before SDL can recycle the event. */
		if (pending && *pending) {
			int c = SDL_StepUTF8(&pending, NULL);
			if (c >= 32) return (struct view_event){.type="key", .id=pending_id, .a=c};
			continue;
		}
		pending = NULL;
		if (!SDL_PollEvent(&e)) break;
		if (e.type == SDL_EVENT_CLIPBOARD_UPDATE) { copied = e.clipboard.owner; continue; }
		if (e.type == SDL_EVENT_QUIT) return (struct view_event){.type="request-close", .id=panes->id};
		SDL_Window *window = SDL_GetWindowFromEvent(&e);
		struct pane *p = panes;
		while (p && p->window != window) p = p->next;
		if (!p) continue;
		switch (e.type) {
		case SDL_EVENT_WINDOW_CLOSE_REQUESTED: return EVENT("request-close", 0, 0);
		case SDL_EVENT_WINDOW_EXPOSED:
			if (lge_redraw(p->host)) break;
			/* fall through */
		case SDL_EVENT_WINDOW_RESIZED:
		case SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED: {
			int w, h;
			if (SDL_GetWindowSize(window, &w, &h) && w > 0 && h > 0)
				return EVENT("size", w, h);
			break;
		}
		case SDL_EVENT_WINDOW_FOCUS_GAINED: return EVENT("focus", 0, 0);
		case SDL_EVENT_WINDOW_FOCUS_LOST: p->shortcut = p->composing = 0; break;
		case SDL_EVENT_KEY_UP: p->shortcut = 0; break;
		case SDL_EVENT_KEY_DOWN: {
			SDL_Keymod m = e.key.mod;
			int mods = (!!(m & SDL_KMOD_CTRL)) | (!!(m & SDL_KMOD_ALT) << 1)
				| (!!(m & SDL_KMOD_GUI) << 2);
			if (m & SDL_KMOD_MODE) mods &= ~3;
			int c = special(e.key.key);
			p->shortcut = mods || c;
			if (!c) {
				if (!mods) break;
				c = SDL_GetKeyFromScancode(e.key.scancode, m & (SDL_KMOD_SHIFT | SDL_KMOD_CAPS), false);
				if (c < 32 || c > 0x10ffff) break;
			}
			if ((c < 0 || (mods == 1 && (c == 'v' || c == 'V'))) && (m & SDL_KMOD_SHIFT)) mods |= 8;
			return EVENT("key", c, mods);
		}
		case SDL_EVENT_TEXT_EDITING: {
			const char *s = e.edit.text;
			p->composing = s && *s;
			int start = e.edit.start, end = start + e.edit.length;
			int n = s ? (int)SDL_utf8strlen(s) : 0;
			return (struct view_event){.type="composition", .id=p->id, .target=p->target,
				.preedit=p->composing ? strdup(s) : NULL,
				.a=start <= n ? start : n, .b=end <= n ? end : n};
		}
		case SDL_EVENT_TEXT_INPUT:
			if (p->composing) {
				p->composing = 0;
				return (struct view_event){.type="composition", .id=p->id,
					.target=p->target, .commit=strdup(e.text.text)};
			}
			if (!p->shortcut) { pending = e.text.text; pending_id = p->id; }
			break;
		case SDL_EVENT_MOUSE_MOTION: return EVENT("motion", e.motion.x, e.motion.y);
		case SDL_EVENT_WINDOW_MOUSE_LEAVE: return EVENT("motion", -1, -1);
		case SDL_EVENT_MOUSE_BUTTON_DOWN:
		case SDL_EVENT_MOUSE_BUTTON_UP:
			if (e.button.button == SDL_BUTTON_LEFT)
				return EVENT(e.button.down ? "press" : "release", e.button.x, e.button.y);
			if (e.button.button == SDL_BUTTON_MIDDLE && e.button.down)
				return EVENT("middle", e.button.x, e.button.y);
			break;
		case SDL_EVENT_MOUSE_WHEEL: {
			int dir = e.wheel.direction == SDL_MOUSEWHEEL_FLIPPED ? -1 : 1;
			p->scroll_y += e.wheel.y * dir;
			p->scroll_x += e.wheel.x * dir;
			if (p->scroll_y >= 1 || p->scroll_y <= -1) {
				int up = p->scroll_y > 0;
				p->scroll_y += up ? -1 : 1;
				return EVENT(up ? "wheel-up" : "wheel-down", e.wheel.mouse_x, e.wheel.mouse_y);
			}
			if (p->scroll_x >= 1 || p->scroll_x <= -1) {
				int right = p->scroll_x > 0;
				p->scroll_x += right ? -1 : 1;
				return EVENT(right ? "wheel-right" : "wheel-left", e.wheel.mouse_x, e.wheel.mouse_y);
			}
			break;
		}
		}
	}
	return (struct view_event){0};
}
