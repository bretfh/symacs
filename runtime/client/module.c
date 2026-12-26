/* A graphical display whose client owns the surface and native events.
   SPDX-License-Identifier: GPL-3.0-or-later */
#include "config.h"
#include "sxemacs.h"
#include "ui/faces.h"
#include "ui/frame.h"
#include "ui/window.h"

#define EMODNAME sxview
PROVIDE(sxview);
#include "../display.h"

static void client_device(struct device *d, Lisp_Object props)
{
	DEVICE_INFD(d) = DEVICE_OUTFD(d) = -1;
	DEVICE_CLASS(d) = intern("color");
}

static void client_frame(struct frame *f, Lisp_Object props)
{
	/* The first size request replaces this provisional grid. */
	f->height = 24;
	f->width = 80;
	f->visible = 1;
}

void EMOD_PUBINIT(void)
{
	if (!EQ(Vinitial_window_system, intern("client")))
		error("The client device requires --client-device");
	graphical.name = "client";
	graphical.symbol = Vinitial_window_system;
	graphical.predicate_symbol = intern("console-client-p");
	graphical.image_conversion_list = Qnil;
	graphical.init_device_method = client_device;
	graphical.init_frame_1_method = client_frame;
	share_grid_methods();
	add_entry_to_console_type_list(graphical.symbol, &graphical);
	DEFSUBR(Fsxview_display_lines);
	DEFSUBR(Fsxview_display_modeline);
	DEFSUBR(Fsxview_prompt);
	Fprovide(intern("sxview"));
}

void EMOD_PUBDEINIT(void)
{
	error("Cannot unload the active client device");
}
