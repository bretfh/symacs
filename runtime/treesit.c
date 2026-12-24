/* Native Tree-sitter support. SPDX-License-Identifier: GPL-3.0-or-later */
#include "config.h"
#include "sxemacs.h"
#include <tree_sitter/api.h>
#include <dlfcn.h>
#include <unistr.h>
EXFUN(Fchar_ucs, 1);

#define EMODNAME sxtreesit
PROVIDE(sxtreesit);

/* Publish a snapshot with character positions, independent of the lifetime
   of the grammar and TSTree. Walk with a cursor even for deeply nested input. */
enum { TYPE, START, END, NAMED, FIELD, FIRST, NEXT, PARENT, LAST, SIZE };
static Lisp_Object snapshot(TSTree *tree, const int *positions)
{
	TSTreeCursor cursor = ts_tree_cursor_new(ts_tree_root_node(tree));
	Lisp_Object root = Qnil, parent = Qnil, node = Qnil;
	struct gcpro gcpro1, gcpro2;
	GCPRO2(root, node);
	for (;;) {
		TSNode n = ts_tree_cursor_current_node(&cursor);
		const char *field = ts_tree_cursor_current_field_name(&cursor);
		node = make_vector(SIZE, Qnil);
		Lisp_Object *v = XVECTOR_DATA(node);
		v[TYPE] = build_string(ts_node_type(n));
		v[START] = make_int(positions[ts_node_start_byte(n)]);
		v[END] = make_int(positions[ts_node_end_byte(n)]);
		v[NAMED] = ts_node_is_named(n) ? Qt : Qnil;
		if (field) v[FIELD] = build_string(field);
		v[PARENT] = parent;
		if (NILP(parent)) root = node;
		else {
			Lisp_Object *p = XVECTOR_DATA(parent);
			if (NILP(p[LAST])) p[FIRST] = node;
			else XVECTOR_DATA(p[LAST])[NEXT] = node;
			p[LAST] = node;
		}
		if (ts_tree_cursor_goto_first_child(&cursor)) {
			parent = node;
			continue;
		}
		while (!ts_tree_cursor_goto_next_sibling(&cursor)) {
			if (!ts_tree_cursor_goto_parent(&cursor)) goto done;
			parent = XVECTOR_DATA(parent)[PARENT];
		}
	}
done:
	ts_tree_cursor_delete(&cursor);
	UNGCPRO;
	return root;
}

DEFUN("sx-treesit-parse", Fsx_treesit_parse, 3, 3, 0, /*
Parse STRING with grammar ENTRY in shared LIBRARY. Nil STRING tests the ABI.
*/
      (library, entry, string))
{
	CHECK_STRING(library);
	CHECK_STRING(entry);
	if (!NILP(string)) CHECK_STRING(string);
	void *handle = dlopen((const char *)XSTRING_DATA(library), RTLD_NOW | RTLD_LOCAL);
	if (!handle) error("Cannot open grammar: %s", dlerror());
	const TSLanguage *(*language)(void) =
		dlsym(handle, (const char *)XSTRING_DATA(entry));
	TSParser *parser = ts_parser_new();
	if (!language || !ts_parser_set_language(parser, language())) {
		ts_parser_delete(parser);
		dlclose(handle);
		error("Missing entry point or incompatible Tree-sitter language ABI");
	}
	Lisp_Object result = Qt;
	if (!NILP(string)) {
		size_t count = XSTRING_CHAR_LENGTH(string);
		const Bufbyte *src = XSTRING_DATA(string);
		uint8_t *text = xmalloc(4 * count + 4);
		int *positions = xnew_array(int, 4 * count + 1);
		size_t bytes = 0;
		for (size_t i = 0; i < count; i++) {
			unsigned int c = charptr_emchar(src);
			INC_CHARPTR(src);
			if (c >= 128) {
				Lisp_Object u = Fchar_ucs(make_char(c));
				c = INTP(u) ? XINT(u) : 0xfffd;
			}
			int len = u8_uctomb(text + bytes, c, 4);
			if (len < 0) len = u8_uctomb(text + bytes, 0xfffd, 4);
			while (len-- > 0) positions[bytes++] = i + 1;
		}
		positions[bytes] = count + 1;
		TSTree *tree = ts_parser_parse_string(parser, NULL, (char *)text, bytes);
		xfree(text);
		result = tree ? snapshot(tree, positions) : Qnil;
		ts_tree_delete(tree);
		xfree(positions);
	}
	ts_parser_delete(parser);
	dlclose(handle);
	if (NILP(result)) error("Tree-sitter parse failed");
	return result;
}

void EMOD_PUBINIT(void)
{
	DEFSUBR(Fsx_treesit_parse);
	Fprovide(intern("sxtreesit"));
}
void EMOD_PUBDEINIT(void) { Frevoke(intern("sxtreesit")); }
