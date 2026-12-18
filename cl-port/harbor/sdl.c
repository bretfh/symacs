/* SDL3 backend for the same Harbor widget tree. GPL-3.0-or-later */
#include <SDL3/SDL.h>
#include <cairo.h>
#include "view.h"

static SDL_Window *window;
static cairo_surface_t *image;
static cairo_t *context;
static const char *pending;
static int resized, shortcut;

int view_open(void)
{
	if (window) return 1;
	SDL_SetHint(SDL_HINT_APP_ID, "sxemacs-cl");
	SDL_SetHint(SDL_HINT_VIDEO_WAYLAND_PREFER_LIBDECOR, "0");
	if (!SDL_InitSubSystem(SDL_INIT_VIDEO)) return 0;
	window = SDL_CreateWindow("SXEmacs CL", 960, 600, SDL_WINDOW_RESIZABLE);
	if (!window || !SDL_StartTextInput(window)) {
		view_close();
		return 0;
	}
	SDL_SetWindowMinimumSize(window, 420, 230);
	resized = 1;
	return 1;
}

static int special(SDL_Keycode key)
{
	switch (key) {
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
	default: return 0;
	}
}

struct view_event view_poll(void)
{
	SDL_Event e;
	if (!window) return (struct view_event){0};
	for (;;) {
		/* Consume an entire text event before SDL pumps its next batch. */
		if (pending && *pending) {
			unsigned int c = SDL_StepUTF8(&pending, NULL);
			if (c >= 32) return (struct view_event){"key", c, 0};
			continue;
		}
		pending = NULL;
		if (resized) {
			int w, h;
			SDL_GetWindowSizeInPixels(window, &w, &h);
			resized = 0;
			if (w > 0 && h > 0) return (struct view_event){"size", w, h};
		}
		if (!SDL_PollEvent(&e)) return (struct view_event){0};
		switch (e.type) {
		case SDL_EVENT_QUIT:
		case SDL_EVENT_WINDOW_CLOSE_REQUESTED:
			return (struct view_event){"close", 0, 0};
		case SDL_EVENT_WINDOW_EXPOSED:
		case SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED:
			resized = 1;
			break;
		case SDL_EVENT_WINDOW_FOCUS_LOST:
		case SDL_EVENT_KEY_UP:
			shortcut = 0;
			break;
		case SDL_EVENT_KEY_DOWN: {
			SDL_Keymod m = e.key.mod;
			int mods = (!!(m & SDL_KMOD_CTRL)) | (!!(m & SDL_KMOD_ALT) << 1)
				| (!!(m & SDL_KMOD_GUI) << 2);
			if (m & SDL_KMOD_MODE) mods &= ~3;
			int c = special(e.key.key);
			shortcut = mods || c;
			if (c) {
				if (m & SDL_KMOD_SHIFT) mods |= 8;
			} else {
				if (!mods) break;
				c = SDL_GetKeyFromScancode(e.key.scancode, m & (SDL_KMOD_SHIFT | SDL_KMOD_CAPS), false);
				if (c < 32 || c > 0x10ffff) break;
			}
			return (struct view_event){"key", c, mods};
		}
		case SDL_EVENT_TEXT_INPUT:
			if (!shortcut) pending = e.text.text;
			break;
		}
	}
}

int view_begin(void)
{
	if (!window || context) return 0;
	SDL_Surface *surface = SDL_GetWindowSurface(window);
	if (!surface) return 0;
	if (image && (surface->w != cairo_image_surface_get_width(image) ||
		      surface->h != cairo_image_surface_get_height(image))) {
		cairo_surface_destroy(image);
		image = NULL;
	}
	if (!image) image = cairo_image_surface_create(CAIRO_FORMAT_ARGB32, surface->w, surface->h);
	if (cairo_surface_status(image) != CAIRO_STATUS_SUCCESS) return 0;
	context = cairo_create(image);
	return 1;
}

cairo_t *view_context(void) { return context; }

void view_end(void)
{
	if (!context) return;
	cairo_destroy(context);
	context = NULL;
	cairo_surface_flush(image);
	SDL_Surface *surface = SDL_GetWindowSurface(window);
	if (surface && surface->w == cairo_image_surface_get_width(image) &&
	    surface->h == cairo_image_surface_get_height(image) && SDL_LockSurface(surface)) {
		SDL_ConvertPixels(surface->w, surface->h, SDL_PIXELFORMAT_ARGB8888,
			cairo_image_surface_get_data(image), cairo_image_surface_get_stride(image),
			surface->format, surface->pixels, surface->pitch);
		SDL_UnlockSurface(surface);
		SDL_UpdateWindowSurface(window);
	}
}

void view_close(void)
{
	if (context) cairo_destroy(context);
	if (image) cairo_surface_destroy(image);
	if (window) SDL_DestroyWindow(window);
	context = NULL;
	image = NULL;
	window = NULL;
	pending = NULL;
	shortcut = 0;
	SDL_QuitSubSystem(SDL_INIT_VIDEO);
}
