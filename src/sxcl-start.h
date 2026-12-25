/* SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef SXCL_START_H
#define SXCL_START_H
/* Present only in an editor with a packaged Lisp image. */
extern int sxcl_host_bootstrap;
extern char *sxcl_image;
extern size_t sxcl_image_size;
int sxcl_start(int *argc, char ***argv);
#endif
