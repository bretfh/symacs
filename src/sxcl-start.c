/* Native entry point for an SXCL editor with a portable dump.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#define _GNU_SOURCE 1
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include "sxcl-start.h"

char *sxcl_image;
size_t sxcl_image_size;

#if defined(__linux__) && defined(__ELF__)
#include <fcntl.h>
#include <link.h>
#include <sys/mman.h>
#include <sys/stat.h>

/* cl-port/make-image adds non-loadable sections after dumping.
   Keep the same addresses in the editor's loadable segments. Only the
   private mapping below is modified when pdump relocates Lisp objects. */
static char *port, *build, *harbor, *tools, *version, *world;
static size_t world_size;

static void fail(const char *message)
{
	fprintf(stderr, "sxcl: %s\n", message);
	exit(2);
}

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
		harbor = field(&settings, &size);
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
	puts("Usage: sxcl [OPTIONS] [[+LINE] FILE]...\n"
	     "       sxcl --eval FORM\n"
	     "       sxcl --script FILE [ARG...]\n"
	     "       sxcl --batch [-L DIR] [-l FILE] [-eval ELISP]\n\n"
	     "  --wayland       Open Harbor (default on Wayland)\n"
	     "  --tty, -nw      Edit in a terminal\n"
	     "  --project FILE  Build and open a trusted SXCL project\n"
	     "  --tower         Explore the running compiler\n"
	     "  --compiled      Require the compiled SXCL library\n"
	     "  --source        Use library sources instead of automatic selection\n"
	     "  -Q, --no-init   Skip sxcl/init.sxcl\n"
	     "  --version       Show the revision and editor build\n"
	     "  --help, -h      Show this help\n\n"
	     "Use -- before filenames that look like options.");
}

/* Translate the public arguments once, before the editor sorts options.
   The argument vector and constructed paths live for the process lifetime. */
int sxcl_start(int *argc, char ***argv)
{
	int i, n = 0, count = 0, batch = 0, init = 1, script = 0, show_version = 0;
	const char *wayland = getenv("WAYLAND_DISPLAY"), *library = "auto", *project = NULL;
	char **args, **out, **original = *argv, *form = NULL;
	if (!image())
		return 0;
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
			wayland = NULL;
		else if (IS("--wayland"))
			wayland = "1";
		else if (IS("--compiled"))
			library = "1";
		else if (IS("--source"))
			library = NULL;
		else if (IS("-Q") || IS("--no-init"))
			init = 0;
		else if (IS("--batch") || IS("-batch"))
			batch = 1;
		else if (IS("--project")) {
			if (project || ++i == *argc)
				fail("expected one --project FILE");
			project = original[i];
		} else if (IS("--tower")) {
			args[count++] = "-l";
			args[count++] = join(port, "/tower.el");
			args[count++] = "-f";
			args[count++] = "sxcl-tower";
		} else if (IS("--script")) {
			if (count || i + 1 == *argc)
				fail("usage: sxcl --script FILE [ARG...]");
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
				fail("usage: sxcl --eval FORM");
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
	env("EMACSLOADPATH", NULL);
	env("EMACSNATIVELOADPATH", NULL);
	env("SXCL_COMPILED_LIBRARY", library);
	/* Only development images use an alternate library cache. */
	if (*tools) {
		const char *path = getenv("PATH");
		env("PATH", path && *path ? join(join(tools, ":"), path) : tools);
		env("SXCL_HARBOR", harbor);
		env("SXCL_BUILD_ROOT", build);
	} else if (!getenv("SXCL_BUILD_ROOT") || !*getenv("SXCL_BUILD_ROOT"))
		env("SXCL_BUILD_ROOT", build);

	out[n++] = join(build, "/tty/src/sxcl");
	out[n++] = "-vanilla";
	if (show_version) {
		printf("SXCL %s\n", version);
		out[n++] = "-batch";
		out[n++] = "-version";
		goto done;
	}
	if (batch)
		out[n++] = "-batch";
	else if (wayland && *wayland) {
		out[n++] = "--sxcl-wayland";
		out[n++] = join(build, "/harbor/wayland/sxview.so");
		if (access(out[n-1], R_OK))
			fail("Wayland module unavailable, build with --wayland or use --tty");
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
		if (wayland && *wayland)
			LOAD("/harbor/view.el");
	}
	if ((!batch && init) || project || script || form)
		LOAD("/entry.el");
	if (!batch && init)
		CALL("sxcl-load-init");
	if (project) {
		env("SXCL_PROJECT_FILE", project);
		CALL("sxcl-run-project");
	} else if (!batch && !count)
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
	if (!batch && wayland && *wayland)
		CALL("sxcl-harbor-open");
#undef LOAD
#undef CALL
done:
	free(args);
	*argv = out;
	*argc = n;
	return 1;
}
#else
int sxcl_start(int *argc, char ***argv) { return 0; }
#endif
