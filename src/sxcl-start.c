/* Native entry point for an SXCL editor with a portable dump.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#define _GNU_SOURCE 1
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <fcntl.h>
#include "sxcl-start.h"

int sxcl_host_bootstrap;
char *sxcl_image;
size_t sxcl_image_size;

#if defined(__linux__) && defined(__ELF__)
#include <link.h>
#include <sys/mman.h>
#include <sys/stat.h>
#endif

/* tools/make-image adds non-loadable sections after dumping.
   Keep the same addresses in the editor's loadable segments. Only the
   private mapping below is modified when pdump relocates Lisp objects. */
static char *port, *build, *lge, *tools, *version, *world;
static size_t world_size;

static void fail(const char *message)
{
	fprintf(stderr, "sxcl: %s\n", message);
	exit(2);
}

#if defined(__linux__) && defined(__ELF__)
static char *field(char **pos, size_t *size)
{
	char *p = *pos, *end = memchr(p, 0, *size);
	if (!end)
		fail("truncated image settings");
	*pos = end + 1;
	*size -= *pos - p;
	return p;
}

static int image(void)
{
	struct stat st;
	ElfW(Ehdr) *header;
	ElfW(Shdr) *sections, *strings;
	char *base, *settings = NULL;
	size_t i, length, size = 0;
	int fd = open("/proc/self/exe", O_RDONLY);
	if (fd < 0)
		return 0;
	if (fstat(fd, &st) || st.st_size < (off_t)sizeof(*header)) {
		close(fd);
		return 0;
	}
	length = st.st_size;
	base = mmap(NULL, length, PROT_READ | PROT_WRITE, MAP_PRIVATE, fd, 0);
	close(fd);
	if (base == MAP_FAILED)
		fail("cannot map executable");
	header = (void *)base;
	if (header->e_shentsize != sizeof(*sections) ||
	    header->e_shstrndx >= header->e_shnum ||
	    header->e_shoff > length ||
	    header->e_shnum > (length - header->e_shoff) / sizeof(*sections))
		goto plain;
	sections = (void *)(base + header->e_shoff);
	strings = &sections[header->e_shstrndx];
	if (strings->sh_offset > length || strings->sh_size > length - strings->sh_offset)
		goto plain;
	for (i = 0; i < header->e_shnum; i++) {
		const ElfW(Shdr) *s = sections + i;
		const char *name;
		if (s->sh_name >= strings->sh_size)
			continue;
		name = base + strings->sh_offset + s->sh_name;
		if (!memchr(name, 0, strings->sh_size - s->sh_name) ||
		    (strcmp(name, ".sxcl.heap") && strcmp(name, ".sxcl.world")
		     && strcmp(name, ".sxcl.paths")))
			continue;
		if (s->sh_type != SHT_PROGBITS || s->sh_offset > length ||
		    !s->sh_size || s->sh_size > length - s->sh_offset)
			fail("invalid image section");
		if (strcmp(name, ".sxcl.paths") && s->sh_offset % 16)
			fail("misaligned heap");
		if (!strcmp(name, ".sxcl.world")) {
			world = base + s->sh_offset;
			world_size = s->sh_size;
		} else if (!strcmp(name, ".sxcl.heap")) {
			sxcl_image = base + s->sh_offset;
			sxcl_image_size = s->sh_size;
		} else {
			settings = base + s->sh_offset;
			size = s->sh_size;
		}
	}
	if (settings || sxcl_image) {
		if (header->e_type != ET_EXEC)
			fail("the portable dump requires a fixed-address editor");
		if (!settings || !sxcl_image)
			fail("incomplete image");
		port = field(&settings, &size);
		build = field(&settings, &size);
		lge = field(&settings, &size);
		tools = field(&settings, &size);
		version = field(&settings, &size);
		if (size || *port != '/' || *build != '/')
			fail("invalid image settings");
		return 1;
	}
plain:
	munmap(base, length);
	return 0;
}

#else
static int image(void) { return 0; }
#endif

static char *join(const char *a, const char *b)
{
	char *s;
	if (asprintf(&s, "%s%s", a, b) < 0)
		fail("out of memory");
	return s;
}

static void env(const char *name, const char *value)
{
	if (value ? setenv(name, value, 1) : unsetenv(name))
		fail("cannot set startup environment");
}

static void help(void)
{
	puts("Usage: symacs [OPTIONS] [[+LINE] FILE]...\n"
	     "       symacs --eval FORM\n"
	     "       symacs --script FILE [ARG...]\n"
	     "       symacs --batch [-L DIR] [-l FILE] [-eval ELISP]\n\n"
	     "  --gui           Open the Symacs desktop client\n"
	     "  --sdl3          Open an LGE SDL3 window\n"
	     "  --wayland       Open the native Wayland view\n"
	     "  --tty, -nw      Edit in a terminal\n"
	     "  --compiled      Require the compiled SXCL library\n"
	     "  --source        Use library sources instead of automatic selection\n"
	     "  -Q, --no-init   Skip sxcl/init.lisp\n"
	     "  --version       Show the revision and editor build\n"
	     "  --help, -h      Show this help\n\n"
	     "Use -- before filenames that look like options.");
}

/* Translate the public arguments once, before the editor sorts options.
   The argument vector and constructed paths live for the process lifetime. */
int sxcl_start(int *argc, char ***argv)
{
	int i, n = 0, count = 0, batch = 0, init = 1, script = 0, show_version = 0;
	const char *display = getenv("WAYLAND_DISPLAY"), *library = "auto";
	enum { TTY_VIEW, WAYLAND_VIEW, SDL_VIEW, CLIENT_VIEW, DESKTOP_VIEW } view = display && *display ? WAYLAND_VIEW : TTY_VIEW;
	char **args, **out, **original = *argv, *form = NULL;
	/* Hosts without fixed executable addresses bootstrap the editor
	   in-process. Keep all public option handling shared with the image. */
	int bootstrap = *argc >= 4 && !strcmp(original[1], "--symacs-host");
	if (bootstrap) {
		sxcl_host_bootstrap = 1;
		port = original[2];
		build = original[3];
		tools = lge = "";
		version = "development (source bootstrap)";
		if (*port != '/' || *build != '/') fail("invalid checkout paths");
		original += 3;
		*argc -= 3;
		view = SDL_VIEW;
		env("SXCL_BUILD_ROOT", build);
		env("SOURCE_TREE_ROOT", join(build, "/source"));
		env("BUILD_TREE_ROOT", join(build, "/tty"));
		env("EMACSPACKAGEPATH", "");
	} else if (!image())
		return 0;
	/* Prefer the native module on Wayland. An SDL-only build also
	   handles Wayland, and SDL can open a window on X11. */
	if (!bootstrap && (view == WAYLAND_VIEW || (getenv("DISPLAY") && *getenv("DISPLAY")))
	    && (view != WAYLAND_VIEW || access(join(build, "/wayland/sxview.so"), R_OK))
	    && !access(join(build, "/sdl/sxview.so"), R_OK))
		view = SDL_VIEW;
	if (!bootstrap && ((display && *display) || (getenv("DISPLAY") && *getenv("DISPLAY")))
	    && !access(join(build, "/client/symacs-client"), X_OK))
		view = DESKTOP_VIEW;
	args = calloc((size_t)*argc * 4 + 4, sizeof(*args));
	out = calloc((size_t)*argc * 4 + 24, sizeof(*out));
	if (!args || !out)
		fail("out of memory");
	for (i = 1; i < *argc; i++) {
		char *arg = original[i];
#define IS(opt) (!strcmp(arg, opt))
		if (IS("-h") || IS("--help")) {
			help();
			exit(0);
		} else if (IS("--version")) {
			show_version = 1;
			break;
		} else if (IS("--tty") || IS("-nw"))
			view = TTY_VIEW;
		else if (IS("--gui"))
			view = DESKTOP_VIEW;
		else if (IS("--wayland"))
			view = WAYLAND_VIEW;
		else if (IS("--sdl3") || IS("--sdl"))
			view = SDL_VIEW;
		else if (IS("--client-device"))
			view = CLIENT_VIEW;
		else if (IS("--compiled"))
			library = "1";
		else if (IS("--source"))
			library = NULL;
		else if (IS("-Q") || IS("--no-init"))
			init = 0;
		else if (IS("--batch") || IS("-batch"))
			batch = 1;
		else if (IS("--script")) {
			if (count || i + 1 == *argc)
				fail("usage: symacs --script FILE [ARG...]");
			script = batch = 1;
			while (++i < *argc)
				args[count++] = original[i];
		} else if (batch && IS("--eval") && (count || i + 2 < *argc)) {
			/* A sequence of batch actions is GNU Elisp. A single
			   --eval retains the public SXCL expression interface. */
			if (++i == *argc)
				fail("--eval needs an argument");
			args[count++] = "-eval";
			args[count++] = original[i];
		} else if (IS("--eval") || IS("--sxcl-eval")) {
			if (count || i + 2 != *argc)
				fail("usage: symacs --eval FORM");
			form = original[++i];
			batch = 1;
		} else if (IS("--")) {
			while (++i < *argc)
				args[count++] = original[i][0] == '/' ? original[i] :
					join("./", original[i]);
		} else if (IS("-L") || IS("--directory") || IS("-l") || IS("-f") || IS("-eval") ||
			   IS("--load") || IS("--funcall")) {
			if (++i == *argc)
				fail(join(arg, " needs an argument"));
			args[count++] = arg;
			args[count++] = original[i];
		} else
			args[count++] = arg;
#undef IS
	}
	/* Hand the selected editor image and parsed editor arguments to the
	   desktop application. The child returns through --client-device. */
	if (!batch && !show_version && view == DESKTOP_VIEW) {
		char *client = join(build, "/client/symacs-client");
		if (bootstrap || access(client, X_OK))
			fail("Desktop client unavailable, build with tools/build --client");
		env("SYMACS_EDITOR", join(build, "/tty/src/sxcl"));
		env("SYMACS_CWD", NULL);
		out[n++] = client;
		if (!init) out[n++] = "-Q";
		if (!library) out[n++] = "--source";
		else if (!strcmp(library, "1")) out[n++] = "--compiled";
		for (i = 0; i < count; ++i) out[n++] = args[i];
		out[n] = NULL;
		execv(client, out);
		perror(client);
		exit(2);
	}
	env("EMACSLOADPATH", NULL);
	env("EMACSNATIVELOADPATH", NULL);
	env("SXCL_COMPILED_LIBRARY", library);
	/* Only development images use an alternate library cache. */
	if (*tools) {
		const char *path = getenv("PATH");
		env("PATH", path && *path ? join(join(tools, ":"), path) : tools);
		env("SXCL_LGE", lge);
		env("SXCL_BUILD_ROOT", build);
	} else if (!getenv("SXCL_BUILD_ROOT") || !*getenv("SXCL_BUILD_ROOT"))
		env("SXCL_BUILD_ROOT", build);

	out[n++] = join(build, bootstrap ? "/tty/src/sxemacs" : "/tty/src/sxcl");
	if (bootstrap) {
		out[n++] = "-nd";
		out[n++] = "-batch";
		out[n++] = "-l";
		out[n++] = join(build, "/source/lisp/loadup.el");
		out[n++] = "run-temacs";
	}
	out[n++] = "-vanilla";
	if (show_version) {
		printf("Symacs %s\n", version);
		out[n++] = "-batch";
		out[n++] = "-version";
		goto done;
	}
	if (batch)
		out[n++] = "-batch";
	else if (view == CLIENT_VIEW) {
		/* Keep protocol traffic separate from messages, inferior processes
		   and user code writing to the standard streams. */
		int in = dup(STDIN_FILENO), outfd = dup(STDOUT_FILENO);
		int nullfd = open("/dev/null", O_RDONLY);
		if (in < 0 || outfd < 0 || nullfd < 0 ||
		    fcntl(in, F_SETFD, FD_CLOEXEC) < 0 ||
		    fcntl(outfd, F_SETFD, FD_CLOEXEC) < 0 ||
		    fcntl(in, F_SETFL, fcntl(in, F_GETFL) | O_NONBLOCK) < 0 ||
		    dup2(nullfd, STDIN_FILENO) < 0 || dup2(STDERR_FILENO, STDOUT_FILENO) < 0)
			fail("cannot open client pipes");
		close(nullfd);
		char fd[32];
		snprintf(fd, sizeof fd, "%d", in);
		env("SYMACS_CLIENT_IN", fd);
		snprintf(fd, sizeof fd, "%d", outfd);
		env("SYMACS_CLIENT_OUT", fd);
		out[n++] = "--sxcl-client";
		out[n++] = join(build, "/client/sxview.so");
		if (access(out[n-1], R_OK)) fail("Build the client device with tools/build --client");
	} else if (view != TTY_VIEW) {
		out[n++] = view == SDL_VIEW ? "--sxcl-sdl" : "--sxcl-wayland";
		out[n++] = join(build, view == SDL_VIEW ? "/sdl/sxview.so" : "/wayland/sxview.so");
		if (access(out[n-1], R_OK))
			fail(view == SDL_VIEW ? "SDL3 module unavailable, build with --sdl3 or use --tty"
			                      : "Wayland module unavailable, build with --wayland or use --tty");
	}
#define LOAD(file) do { out[n++] = "-l"; out[n++] = join(port, file); } while (0)
#define CALL(fn) do { out[n++] = "-f"; out[n++] = fn; } while (0)
	/* --source always starts at the editor bootstrap. A populated
	   image already has its compiler, classes and lexical closures. */
	if (world && library) {
		sxcl_image = world;
		sxcl_image_size = world_size;
		CALL("sxcl--resume");
	} else
		LOAD("/sxcl.el");
	if (!batch) {
		LOAD("/native.el");
		if (view == CLIENT_VIEW)
			LOAD("/client/device.el");
		else if (view != TTY_VIEW)
			LOAD("/wayland/view.el");
	}
	if ((!batch && init) || script || form)
		LOAD("/entry.el");
	if (!batch && init)
		CALL("sxcl-load-init");
	if (!batch && !count)
		CALL("sxcl-scratch");
	if (script) {
		CALL("sxcl-run-script");
		out[n++] = "--";
	} else if (form) {
		env("SXCL_INPUT", form);
		CALL("sxcl-run-expression");
	}
	for (i = 0; i < count; i++)
		out[n++] = args[i];
	if (!batch && view == CLIENT_VIEW)
		CALL("symacs-client-open");
	else if (!batch && view != TTY_VIEW)
		CALL("sxcl-lge-open");
#undef LOAD
#undef CALL
done:
	free(args);
	*argv = out;
	*argc = n;
	return 1;
}
