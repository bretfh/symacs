/* Execution of byte code produced by bytecomp.el.
   Implementation of compiled-function objects.
   Copyright (C) 1992, 1993 Free Software Foundation, Inc.

This file is part of SXEmacs

SXEmacs is free software: you can redistribute it and/or modify
it under the terms of the GNU General Public License as published by
the Free Software Foundation, either version 3 of the License, or
(at your option) any later version.

SXEmacs is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with this program.  If not, see <http://www.gnu.org/licenses/>. */


/* Synched up with: Mule 2.0, FSF 19.30. */

/* This file has been Mule-ized. */

/* Authorship:

   FSF: long ago.

hacked on by jwz@jwz.org 1991-06
  o  added a compile-time switch to turn on simple sanity checking;
  o  put back the obsolete byte-codes for error-detection;
  o  added a new instruction, unbind_all, which I will use for
     tail-recursion elimination;
  o  made temp_output_buffer_show be called with the right number
     of args;
  o  made the new bytecodes be called with args in the right order;
  o  added metering support.

by Hallvard:
  o  added relative jump instructions;
  o  all conditionals now only do QUIT if they jump.

   Ben Wing: some changes for Mule, 1995-06.

   Martin Buchholz: performance hacking, 1998-09.
   See Internals Manual, Evaluation.
 */

#include <config.h>
#include "lisp.h"
#include "backtrace.h"
#include "buffer.h"
#include "bytecode.h"
#include "elhash.h"
#include "opaque.h"
#include "syntax.h"
#include "ent/ent.h"
#include <math.h>

EXFUN(Ffetch_bytecode, 1);
EXFUN(Flexical_aref, 2);
EXFUN(Flogand, MANY);
EXFUN(Flogior, MANY);
EXFUN(Flogxor, MANY);

Lisp_Object Qbyte_code, Qcompiled_functionp, Qinvalid_byte_code;

enum Opcode {			/* Byte codes */
	Bcl_iinit = 1,
	Bcl_iget = 2,
	Bcl_iset = 3,
	Bcl_iadd = 4,
	Bcl_isub = 5,
	Bcl_ilt = 6,
	Bcl_ige = 7,

	Bvarref = 010,
	Bvarset = 020,
	Bvarbind = 030,
	Bcall = 040,
	Bunbind = 050,

	Bcl_finit = 060,
	Bcl_fbox = 061,
	Bcl_fset = 062,
	Bcl_fadd = 063,
	Bcl_fsub = 064,
	Bcl_fmul = 065,
	Bcl_fdiv = 066,
	Bcl_fcopy = 067,

	Bnth = 070,
	Bsymbolp = 071,
	Bconsp = 072,
	Bstringp = 073,
	Blistp = 074,
	Bold_eq = 075,
	Bold_memq = 076,
	Bnot = 077,
	Bcar = 0100,
	Bcdr = 0101,
	Bcons = 0102,
	Blist1 = 0103,
	Blist2 = 0104,
	Blist3 = 0105,
	Blist4 = 0106,
	Blength = 0107,
	Baref = 0110,
	Baset = 0111,
	Bsymbol_value = 0112,
	Bsymbol_function = 0113,
	Bset = 0114,
	Bfset = 0115,
	Bget = 0116,
	Bsubstring = 0117,
	Bconcat2 = 0120,
	Bconcat3 = 0121,
	Bconcat4 = 0122,
	Bsub1 = 0123,
	Badd1 = 0124,
	Beqlsign = 0125,
	Bgtr = 0126,
	Blss = 0127,
	Bleq = 0130,
	Bgeq = 0131,
	Bdiff = 0132,
	Bnegate = 0133,
	Bplus = 0134,
	Bmax = 0135,
	Bmin = 0136,
	Bmult = 0137,

	Bpoint = 0140,
	Beq = 0141,		/* was Bmark,
				   but no longer generated as of v18 */
	Bgoto_char = 0142,
	Binsert = 0143,
	Bpoint_max = 0144,
	Bpoint_min = 0145,
	Bchar_after = 0146,
	Bfollowing_char = 0147,
	Bpreceding_char = 0150,
	Bcurrent_column = 0151,
	Bindent_to = 0152,
	Bequal = 0153,		/* was Bscan_buffer,
				   but no longer generated as of v18 */
	Beolp = 0154,
	Beobp = 0155,
	Bbolp = 0156,
	Bbobp = 0157,
	Bcurrent_buffer = 0160,
	Bset_buffer = 0161,
	Bsave_current_buffer = 0162,	/* was Bread_char,
					   but no longer generated as of v19 */
	Bmemq = 0163,		/* was Bset_mark,
				   but no longer generated as of v18 */
	Binteractive_p = 0164,	/* Needed since interactive-p takes
				   unevalled args */
	Bforward_char = 0165,
	Bforward_word = 0166,
	Bskip_chars_forward = 0167,
	Bskip_chars_backward = 0170,
	Bforward_line = 0171,
	Bchar_syntax = 0172,
	Bbuffer_substring = 0173,
	Bdelete_region = 0174,
	Bnarrow_to_region = 0175,
	Bwiden = 0176,
	Bend_of_line = 0177,

	Bcl_istep = 0200,
	Bconstant2 = 0201,
	Bgoto = 0202,
	Bgotoifnil = 0203,
	Bgotoifnonnil = 0204,
	Bgotoifnilelsepop = 0205,
	Bgotoifnonnilelsepop = 0206,
	Breturn = 0207,
	Bdiscard = 0210,
	Bdup = 0211,

	Bsave_excursion = 0212,
	Bsave_window_excursion = 0213,
	Bsave_restriction = 0214,
	Bcatch = 0215,

	Bunwind_protect = 0216,
	Bcondition_case = 0217,
	Btemp_output_buffer_setup = 0220,
	Btemp_output_buffer_show = 0221,

	Bunbind_all = 0222,

	Bset_marker = 0223,
	Bmatch_beginning = 0224,
	Bmatch_end = 0225,
	Bupcase = 0226,
	Bdowncase = 0227,

	Bstring_equal = 0230,
	Bstring_lessp = 0231,
	Bold_equal = 0232,
	Bnthcdr = 0233,
	Belt = 0234,
	Bold_member = 0235,
	Bold_assq = 0236,
	Bnreverse = 0237,
	Bsetcar = 0240,
	Bsetcdr = 0241,
	Bcar_safe = 0242,
	Bcdr_safe = 0243,
	Bnconc = 0244,
	Bquo = 0245,
	Brem = 0246,
	Bnumberp = 0247,
	Bintegerp = 0250,
	Bcl_arg = 0251,

	BRgoto = 0252,
	BRgotoifnil = 0253,
	BRgotoifnonnil = 0254,
	BRgotoifnilelsepop = 0255,
	BRgotoifnonnilelsepop = 0256,

	BlistN = 0257,
	BconcatN = 0260,
	BinsertN = 0261,
	Bcl_inc = 0262,
	Bcl_dec = 0263,
	Bcl_evenp = 0264,
	Bcl_oddp = 0265,
	Bmember = 0266,		/* new in v20 */
	Bassq = 0267,		/* new in v20 */

	Bcl_macro = 0270,		/* only if modules/cl is there */

	/* Common Lisp binary operations. Keep these in sync with bytecomp.el. */
	Bcl_add = 0271,
	Bcl_sub = 0272,
	Bcl_mul = 0273,
	Bcl_div = 0274,
	Bcl_num_eq = 0275,
	Bcl_aref = 0276,
	Bcl_aset = 0277,

	BLAST_BEFORE_THREE_O_O = Bcl_aset,

	Bconstant = 0300
};
typedef enum Opcode Opcode;
static Lisp_Object Qcl_add, Qcl_sub, Qcl_mul, Qcl_div, Qcl_num_eq;
static Lisp_Object Qcl_aref, Qcl_aset, Qlexical_divide;

/* Slot zero denotes a normal Lisp operand on the evaluation stack.
   Other slots live in this activation, even on recursive calls. The
   parallel rooted vector contains either an ordinary Lisp value or
   Qunbound for an unboxed result. No native address escapes to Lisp. */
struct cl_float_slot {
#ifdef HAVE_FPFLOAT
	fpfloat value;
#else
	double value;
#endif
	int single;
};

#define CL_FMASK 63
#ifdef HAVE_FPFLOAT
static inline Lisp_Object
cl_box(struct cl_float_slot *slots, Lisp_Object *cache, int i)
{
	if (UNBOUNDP(cache[i]))
		cache[i] = slots[i].single ? make_single_float((float)slots[i].value)
			: make_float(slots[i].value);
	return cache[i];
}

/* Use the same rounding and exception checks for both back ends.
   A fixnum converted through double can double-round in a single sum. */
static inline int
cl_float_compute(Opcode op, struct cl_float_slot *out,
		 struct cl_float_slot a, struct cl_float_slot b,
		 Lisp_Object left, Lisp_Object right)
{
	int single = a.single && b.single;
	double x = a.value, y = b.value, z;
	if (INTP(left)) {
		EMACS_INT integer = XINT(left);
		x = single ? (double)(float)integer : (double)integer;
	}
	if (INTP(right)) {
		EMACS_INT integer = XINT(right);
		y = single ? (double)(float)integer : (double)integer;
	}
	if (op == Bcl_div && y == 0.0)
		return 0;
	z = op == Bcl_add ? x + y : op == Bcl_sub ? x - y :
		op == Bcl_mul ? x * y : x / y;
	if (single)
		z = (float)z;
	if (!isfinite(z) || (z == 0.0 && x != 0.0 && y != 0.0 &&
			    (op == Bcl_mul || op == Bcl_div)))
		return 0;
	out->value = z;
	out->single = single;
	return 1;
}

static inline struct cl_float_slot
cl_float_input(Lisp_Object value)
{
	if (FLOATP(value))
		return (struct cl_float_slot){ XFLOAT_DATA(value), SINGLE_FLOATP(value) };
	return (struct cl_float_slot){ 0, 1 }; /* Convert the integer after promotion. */
}
#endif

/* Both operands are still rooted on the VM stack when we take the
   generic path. It handles ratios, complex numbers, non-native integers
   and CL conditions with the original operands and operation. */
static inline Lisp_Object
cl_arithmetic(Opcode op, Lisp_Object a, Lisp_Object b)
{
	if (INTP(a) && INTP(b)) {
		EMACS_INT x = XINT(a), y = XINT(b), result;
		/* A fixnum has one fewer bit than EMACS_INT. */
		if (op == Bcl_add)
			return make_integer(x + y);
		if (op == Bcl_sub)
			return make_integer(x - y);
		if (op == Bcl_mul) {
			if (!__builtin_mul_overflow(x, y, &result))
				return make_integer(result);
			return ent_binop(ASE_BINARY_OP_PROD, a, b);
		}
		/* CL integer division is exact. */
		if (y && x % y == 0)
			return make_integer(x / y);
	}
#ifdef HAVE_FPFLOAT
	else if ((FLOATP(a) || INTP(a)) && (FLOATP(b) || INTP(b))) {
		struct cl_float_slot out;
		if (cl_float_compute(op, &out, cl_float_input(a), cl_float_input(b), a, b))
			return out.single ? make_single_float((float)out.value) : make_float(out.value);
	}
#endif
	return call2(op == Bcl_add ? Qcl_add : op == Bcl_sub ? Qcl_sub :
		     op == Bcl_mul ? Qcl_mul : Qcl_div, a, b);
}

#ifdef HAVE_FPFLOAT
static inline void
cl_float_binary(int elisp, Opcode op, struct cl_float_slot *slots, Lisp_Object *cache,
		int dest, int left, int right, Lisp_Object x, Lisp_Object y)
{
	Lisp_Object a = left ? cache[left] : x;
	Lisp_Object b = right ? cache[right] : y;
	/* Elisp uses the editor float precision even when a CL single
	   crossed the dialect boundary. Box before any generic operation.
	   In particular, lexical integer division has its own zero check. */
	if (elisp) {
		if (((left && UNBOUNDP(a)) || FLOATP(a) || INTP(a)) &&
		    ((right && UNBOUNDP(b)) || FLOATP(b) || INTP(b)) &&
		    !(INTP(a) && INTP(b))) {
			fpfloat u = UNBOUNDP(a) ? slots[left].value :
				INTP(a) ? XINT(a) : XFLOAT_DATA(a);
			fpfloat v = UNBOUNDP(b) ? slots[right].value :
				INTP(b) ? XINT(b) : XFLOAT_DATA(b);
			if (op != Bcl_div || v != 0) {
				fpfloat result = op == Bcl_add ? u + v : op == Bcl_sub ? u - v :
					op == Bcl_mul ? u * v : u / v;
				if (isfinite(result)) {
					slots[dest] = (struct cl_float_slot){ result, 0 };
					cache[dest] = Qunbound;
					return;
				}
			}
		}
		if (left) a = cl_box(slots, cache, left);
		if (right) b = cl_box(slots, cache, right);
		cache[dest] = op == Bcl_div ? call2(Qlexical_divide, a, b) :
			ent_binop(op == Bcl_add ? ASE_BINARY_OP_SUM :
				  op == Bcl_sub ? ASE_BINARY_OP_DIFF : ASE_BINARY_OP_PROD, a, b);
		return;
	}
	/* Read both operands before overwriting an accumulator. On a
	   condition, the previous contents must still be available. */
	if (((left && UNBOUNDP(a)) || FLOATP(a) || INTP(a)) &&
	    ((right && UNBOUNDP(b)) || FLOATP(b) || INTP(b)) && !(INTP(a) && INTP(b)) &&
	    cl_float_compute(op, &slots[dest],
			     UNBOUNDP(a) ? slots[left] : cl_float_input(a),
			     UNBOUNDP(b) ? slots[right] : cl_float_input(b), a, b)) {
		cache[dest] = Qunbound;
	} else {
		if (left)
			a = cl_box(slots, cache, left);
		if (right)
			b = cl_box(slots, cache, right);
		cache[dest] = cl_arithmetic(op, a, b);
	}
}
#endif

/* Each activation keeps raw fixnums in native storage. The reserved
   value is outside the fixnum range. Only an actual representation
   change needs a GC-visible spill vector. Slot zero always holds one. */
#define CL_SPILL (EMACS_INT_MIN - 1)
static inline Lisp_Object
cl_integer_read(EMACS_INT value, Lisp_Object spill, int index)
{
	return value == CL_SPILL ? XVECTOR_DATA(spill)[index] : make_int(value);
}

static inline void
cl_integer_write(EMACS_INT *slots, Lisp_Object *spill, int count,
		 int index, Lisp_Object value)
{
	if (INTP(value)) {
		if (slots[index] == CL_SPILL)
			XVECTOR_DATA(*spill)[index] = Qnil;
		slots[index] = XINT(value);
	} else {
		if (NILP(*spill)) {
			struct gcpro gcpro1;
			GCPRO1(value);
			*spill = make_vector(count + 1, Qnil);
			UNGCPRO;
		}
		XVECTOR_DATA(*spill)[index] = value;
		slots[index] = CL_SPILL;
	}
}

/* These storage layouts are shared by both dialects. Only bypass the
   public operations for an in-range access with no coercion or error.
   CL array descriptors and Elisp character indices keep their own paths. */
static inline Lisp_Object
vm_aref(Lisp_Object array, Lisp_Object index, int cl)
{
	if (INTP(index) && XINT(index) >= 0) {
		size_t i = XINT(index);
		if (VECTORP(array) && i < (size_t)XVECTOR_LENGTH(array))
			return XVECTOR_DATA(array)[i];
		if (BIT_VECTORP(array) && i < bit_vector_length(XBIT_VECTOR(array)))
			return make_int(bit_vector_bit(XBIT_VECTOR(array), i));
	}
	return cl ? call2(Qcl_aref, array, index) : Faref(array, index);
}

static inline Lisp_Object
vm_aset(Lisp_Object array, Lisp_Object index, Lisp_Object value, int cl)
{
	if (INTP(index) && XINT(index) >= 0) {
		size_t i = XINT(index);
		if (VECTORP(array) && i < (size_t)XVECTOR_LENGTH(array))
			return XVECTOR_DATA(array)[i] = value;
		if (BIT_VECTORP(array) && i < bit_vector_length(XBIT_VECTOR(array))) {
			if (!BITP(value))
				return Faset(array, index, value);
			set_bit_vector_bit(XBIT_VECTOR(array), i, XINT(value));
			return value;
		}
	}
	return cl ? call3(Qcl_aset, array, index, value) : Faset(array, index, value);
}

typedef unsigned char Opbyte;

static void check_opcode(Opcode opcode);
static void invalid_byte_code_error(char *error_message, ...);

static Lisp_Object*
execute_rare_opcode(Lisp_Object *stk, const Opbyte *prg, Opcode opcode)
	__attribute__((noinline));

static Lisp_Object execute_optimized_program(const Opbyte * program,
					     int stack_depth,
					     Lisp_Object *constants_data,
					     Lisp_Object *frame_args, Lisp_Object self);

extern Lisp_Object Qand_rest, Qand_optional;

/* Define BYTE_CODE_METER to enable generation of a byte-op usage histogram.
   This isn't defined in FSF Emacs and isn't defined in XEmacs v19. */
/* #define BYTE_CODE_METER */

#ifdef BYTE_CODE_METER

Lisp_Object Vbyte_code_meter, Qbyte_code_meter;
int byte_metering_on;

static void meter_code(Opcode prev_opcode, Opcode this_opcode)
{
	if (byte_metering_on) {
		Lisp_Object *p =
		    XVECTOR_DATA(XVECTOR_DATA(Vbyte_code_meter)[this_opcode]);
		p[0] = INT_PLUS1(p[0]);
		if (prev_opcode)
			p[prev_opcode] = INT_PLUS1(p[prev_opcode]);
	}
}

#endif				/* BYTE_CODE_METER */

/* Apply compiled-function object FUN to the NARGS evaluated arguments
   in ARGS, and return the result of evaluation. */
Lisp_Object
funcall_compiled_function(Lisp_Object fun, int nargs, Lisp_Object args[])
{
	/* This function can GC */
	int speccount = specpdl_depth();
	REGISTER int i = 0;
	Lisp_Compiled_Function *f = XCOMPILED_FUNCTION(fun);
	int optional = 0;

	if (!OPAQUEP(f->instructions))
		/* Lazily munge the instructions into a more efficient form */
		optimize_compiled_function(fun);

	/* optimize_compiled_function() guaranteed that f->specpdl_depth is
	   the required space on the specbinding stack for binding the args
	   and local variables of fun.   So just reserve it once. */
	SPECPDL_RESERVE(f->specpdl_depth);
	if (f->flags.frame_arity) {
		if (nargs != f->flags.frame_arity)
			goto wrong_number_of_arguments;
		goto run_code;
	}
	if (f->flags.simple_arity == 2 && nargs == 1) {
		SPECBIND_FAST_UNSAFE(XCAR(f->arglist), args[0]);
		goto run_code;
	}

	{
		/* Fmake_byte_code() guaranteed that f->arglist is a valid list
		   containing only non-constant symbols. */
		LIST_LOOP_3(symbol, f->arglist, tail) {
			if (EQ(symbol, Qand_rest)) {
				tail = XCDR(tail);
				symbol = XCAR(tail);
				SPECBIND_FAST_UNSAFE(symbol,
						     Flist(nargs - i,
							   &args[i]));
				goto run_code;
			} else if (EQ(symbol, Qand_optional))
				optional = 1;
			else if (i == nargs && !optional)
				goto wrong_number_of_arguments;
			else
				SPECBIND_FAST_UNSAFE(symbol,
						     i <
						     nargs ? args[i++] : Qnil);
		}
	}

	if (i < nargs)
		goto wrong_number_of_arguments;

      run_code:

	{
		Lisp_Object value =
		    execute_optimized_program((Opbyte *)
					      XOPAQUE_DATA(f->instructions),
					      f->stack_depth,
					      XVECTOR_DATA(f->constants), args, fun);

		/* The attempt to optimize this by only unbinding variables failed
		   because using buffer-local variables as function parameters
		   leads to specpdl_ptr->func != 0 */
		/* UNBIND_TO_GCPRO_VARIABLES_ONLY (speccount, value); */
		if (specpdl_depth() != speccount)
			UNBIND_TO_GCPRO(speccount, value);
		return value;
	}

      wrong_number_of_arguments:
	/* The actual printed compiled_function object is incomprehensible.
	   Check the backtrace to see if we can get a more meaningful symbol. */
	if (EQ(fun, indirect_function(*backtrace_list->function, 0)))
		fun = *backtrace_list->function;
	return Fsignal(Qwrong_number_of_arguments, list2(fun, make_int(nargs)));
}

/* Read next uint8 from the instruction stream. */
#define READ_UINT_1 ((unsigned int) (unsigned char) *program_ptr++)

/* Read next uint16 from the instruction stream. */
#define READ_UINT_2						\
  (program_ptr += 2,						\
   (((unsigned int) (unsigned char) program_ptr[-1]) * 256 +	\
    ((unsigned int) (unsigned char) program_ptr[-2])))

/* Read next int8 from the instruction stream. */
#define READ_INT_1 ((int) (signed char) *program_ptr++)

/* Read next int16 from the instruction stream. */
#define READ_INT_2					\
  (program_ptr += 2,					\
   (((int) (  signed char) program_ptr[-1]) * 256 +	\
    ((int) (unsigned char) program_ptr[-2])))

/* Read next int8 from instruction stream; don't advance program_pointer */
#define PEEK_INT_1 ((int) (signed char) program_ptr[0])

/* Read next int16 from instruction stream; don't advance program_pointer */
#define PEEK_INT_2					\
  ((((int) (  signed char) program_ptr[1]) * 256) |	\
    ((int) (unsigned char) program_ptr[0]))

/* A loop made entirely of bytecodes can allocate without ever reaching
   Ffuncall's GC check. At a back edge the current frame and its operands
   are protected, including a condition that has just been popped. */
static inline void
bytecode_back_edge(void)
{
	QUIT;
#if !defined HAVE_BDWGC || !defined EF_USE_BDWGC
	if (consing_since_gc > gc_cons_threshold)
		garbage_collect_1();
#endif
}

#define JUMP_RELATIVE(jump) do {		\
  int JR_jump = (jump);				\
  if (JR_jump < 0) bytecode_back_edge();	\
  program_ptr += JR_jump;			\
} while (0)

#define JUMP  JUMP_RELATIVE (PEEK_INT_2)
#define JUMPR JUMP_RELATIVE (PEEK_INT_1)

#define JUMP_NEXT  ((void) (program_ptr += 2))
#define JUMPR_NEXT ((void) (program_ptr += 1))

/* Push x onto the execution stack. */
#define PUSH(x) (*++stack_ptr = (x))

/* Pop a value off the execution stack. */
#define POP (*stack_ptr--)

/* Discard n values from the execution stack.  */
#define DISCARD(n) (stack_ptr -= (n))

/* Get the value which is at the top of the execution stack,
   but don't pop it. */
#define TOP (*stack_ptr)

/* See comment before the big switch in execute_optimized_program(). */
#if defined HAVE_BDWGC && defined EF_USE_BDWGC
#define GCPRO_STACK
#else  /* !BDWGC */
#define GCPRO_STACK  (gcpro1.nvars = stack_ptr - stack_beg + 3)
#endif	/* BDWGC */

#if defined(HAVE_FPFLOAT) && !defined(BYTE_CODE_METER)
/* Lower a short numeric loop with no Lisp callbacks at its back edge. Dynamic
   bindings remain on specpdl. While no Lisp code can observe them, keep
   the values in native registers. Publish only complete iterations before
   returning to the ordinary VM, including on overflow, division by zero
   or an interrupt. No pointer into this plan survives a call or GC. */
enum loop_op {
	LI_ADD, LI_SUB, LI_MUL, LI_AND, LI_OR, LI_XOR, LI_EQ_SELECT,
	LF_COPY, LF_FROM_INT, LF_ADD, LF_SUB, LF_MUL, LF_DIV, LF_DIV_INT,
	LS_ADD, LS_SUB, LS_MUL, LS_DIV
};
enum loop_type { LOOP_INTEGER, LOOP_DOUBLE, LOOP_SINGLE };
union loop_number { EMACS_INT i; fpfloat f; };
struct loop_insn {
	unsigned char op, a, b, yes, no;
};
enum {
	LOOP_VARS = 6, LOOP_ONE = LOOP_VARS, LOOP_INPUTS = 40,
	LOOP_OPS = 24, LOOP_REGS = LOOP_INPUTS + LOOP_OPS,
	LOOP_FLOAT = 16, LOOP_NIL = -2
};

/* Frame pointers are borrowed only until the next poll. Both front
   ends use the same slot instructions and reserve integer zero for 1. */
struct loop_frame {
	EMACS_INT *integer;
	struct cl_float_slot *floating;
	Lisp_Object *cache, *args;
	int ni, nf, elisp, arity;
};
struct numeric_loop {
	union loop_number value[LOOP_REGS];
	unsigned char type[LOOP_REGS], current[LOOP_INPUTS], literal[LOOP_INPUTS];
	/* Allocate input registers only for the slots the loop touches.
	   current maps each input to the latest write in this iteration. */
	unsigned char reg[LOOP_FLOAT + CL_FMASK + 1], slot[LOOP_INPUTS];
	struct loop_frame *frame;
	Lisp_Symbol *var[LOOP_VARS];
	struct loop_insn code[LOOP_OPS];
	int count, next;
	/* A discarded ASET is committed with the scalar writes. */
	Lisp_Object array;
	int index, element;
};

static int
loop_number_input(struct numeric_loop *loop, int r, Lisp_Object v)
{
	if (INTP(v))
		loop->value[r].i = XINT(v);
	else if (FLOATP(v) && isfinite(XFLOAT_DATA(v))) {
		loop->value[r].f = XFLOAT_DATA(v);
		loop->type[r] = loop->frame && !loop->frame->elisp && SINGLE_FLOATP(v)
			? LOOP_SINGLE : LOOP_DOUBLE;
	} else
		return -1; /* Includes forwarded, buffer-local and unbound symbols. */
	return r;
}

static int
loop_input(struct numeric_loop *loop, int op, Lisp_Object *constants)
{
	int r;
	Lisp_Object v;
	if (op >= Bvarref && op < Bvarref + LOOP_VARS) {
		r = op - Bvarref;
		if (loop->var[r])
			return loop->current[r];
		if (!SYMBOLP(constants[r]))
			return -1;
		Lisp_Symbol *sym = XSYMBOL(constants[r]);
		/* Distinct constant indices need not mean distinct bindings. */
		for (int i = 0; i < LOOP_VARS; i++)
			if (loop->var[i] == sym)
				return -1;
		loop->var[r] = sym;
		loop->current[r] = r;
		v = sym->value;
	} else if (op >= Bconstant && loop->next < LOOP_INPUTS) {
		r = loop->next++;
		v = constants[op - Bconstant];
		loop->literal[r] = 1;
	} else
		return -1;
	return loop_number_input(loop, r, v);
}

static int
loop_slot(struct numeric_loop *loop, int slot)
{
	struct loop_frame *f = loop->frame;
	if (!f || slot <= 0 || slot > LOOP_FLOAT + CL_FMASK)
		return -1;
	if (loop->reg[slot])
		return loop->reg[slot];
	if (loop->next == LOOP_INPUTS)
		return -1;
	int r = loop->next++;
	if (slot < LOOP_FLOAT) {
		if (slot > f->ni || f->integer[slot] == CL_SPILL)
			return -1;
		loop->value[r].i = f->integer[slot];
	} else {
		int i = slot - LOOP_FLOAT;
		if (!i || i > f->nf)
			return -1;
		Lisp_Object box = f->cache[i];
		if (UNBOUNDP(box)) {
			loop->value[r].f = f->floating[i].value;
			loop->type[r] = f->floating[i].single ? LOOP_SINGLE : LOOP_DOUBLE;
		} else if (!FLOATP(box) || loop_number_input(loop, r, box) < 0)
			return -1;
	}
	loop->reg[slot] = r;
	loop->slot[r] = slot;
	loop->current[r] = r;
	return r;
}

static int
loop_read_slot(struct numeric_loop *loop, int slot)
{
	int r = loop_slot(loop, slot);
	return r < 0 ? -1 : loop->current[r];
}

static int
loop_operand(struct numeric_loop *loop, const Opbyte **pc, const Opbyte *stop,
	     Lisp_Object *constants)
{
	if (*pc >= stop)
		return -1;
	int op = *(*pc)++;
	if (op == Bcl_arg) {
		if (!loop->frame || *pc == stop || **pc >= loop->frame->arity ||
		    loop->next == LOOP_INPUTS)
			return -1;
		return loop_number_input(loop, loop->next++, loop->frame->args[*(*pc)++]);
	}
	if (op != Bcl_iget)
		return loop_input(loop, op, constants);
	if (*pc >= stop || **pc >= LOOP_FLOAT)
		return -1;
	return loop_read_slot(loop, *(*pc)++);
}

static inline int
loop_compare(int op, EMACS_INT a, EMACS_INT b)
{
	return op == Blss ? a < b : op == Bgeq ? a >= b : op == Bleq ? a <= b : a > b;
}

/* Instructions write consecutive temporaries in the upper register bank.
   Keep the original inputs intact until all guards for this trip pass. */
static int
loop_emit(struct numeric_loop *loop, int op, int a, int b, int type)
{
	if (loop->count >= LOOP_OPS)
		return -1;
	int r = LOOP_INPUTS + loop->count;
	loop->code[loop->count++] = (struct loop_insn){op, a, b, 0, 0};
	loop->type[r] = type;
	return r;
}

static int
loop_binary(struct numeric_loop *loop, int op, int a, int b)
{
	if (!loop->type[a] && !loop->type[b]) {
		if (op == Bquo)
			return -1; /* Integer division depends on the slash mode. */
		return loop_emit(loop, op == Bplus ? LI_ADD : op == Bdiff ? LI_SUB : LI_MUL,
				 a, b, 0);
	}
	if (!loop->type[a])
		a = loop_emit(loop, LF_FROM_INT, a, 0, 1);
	if (op == Bquo && !loop->type[b])
		return loop_emit(loop, LF_DIV_INT, a, b, LOOP_DOUBLE);
	if (!loop->type[b])
		b = loop_emit(loop, LF_FROM_INT, b, 0, LOOP_DOUBLE);
	if (a < 0 || b < 0)
		return -1;
	return loop_emit(loop, op == Bplus ? LF_ADD : op == Bdiff ? LF_SUB :
			 op == Bmult ? LF_MUL : LF_DIV, a, b, 1);
}

static int
loop_bitop(Lisp_Object fn)
{
	if (!SYMBOLP(fn))
		return -1;
	Lisp_Object target = XSYMBOL(fn)->function;
	if (!SUBRP(target) || XSUBR(target)->max_args != MANY)
		return -1;
	Lisp_Subr *s = XSUBR(target);
	return SUBR_FUNCTION(s, MANY) == Flogand ? LI_AND :
		SUBR_FUNCTION(s, MANY) == Flogior ? LI_OR :
		SUBR_FUNCTION(s, MANY) == Flogxor ? LI_XOR : -1;
}

/* Only a literal can describe an encoded instruction. In particular
   a value computed on the stack must not turn into a constant operand. */
static int
loop_encoding(struct numeric_loop *loop, int r, int bits)
{
	if (r < 0 || r >= loop->next || !loop->literal[r] || loop->type[r])
		return -1;
	EMACS_INT x = loop->value[r].i;
	return x > 0 && x < (1 << bits) ? (int)x : -1;
}

static int
loop_float_op(struct numeric_loop *loop, int op, int *stack, int *depth)
{
	int copy = op == Bcl_fcopy;
	if (*depth < (copy ? 1 : 3))
		return 0;
	int y = copy ? LOOP_NIL : stack[--*depth];
	int x = copy ? LOOP_NIL : stack[--*depth];
	int n = loop_encoding(loop, stack[--*depth], copy ? 12 : 18);
	if (n < 0)
		return 0;
	int dst = loop_slot(loop, LOOP_FLOAT + (n & CL_FMASK));
	int left = (n >> 6) & CL_FMASK, right = n >> 12;
	if (dst < 0 || (left && x != LOOP_NIL) || (right && y != LOOP_NIL))
		return 0;
	if (left)
		x = loop_read_slot(loop, LOOP_FLOAT + left);
	if (right)
		y = loop_read_slot(loop, LOOP_FLOAT + right);
	if (x < 0 || (!copy && y < 0))
		return 0;
	int r;
	if (copy) {
		/* A copy of an already boxed input must retain its identity. */
		if (x < LOOP_INPUTS && !UNBOUNDP(loop->frame->cache[left]))
			return 0;
		r = loop_emit(loop, LF_COPY, x, 0, loop->type[x]);
	} else if ((loop->type[x] == LOOP_SINGLE || loop->type[y] == LOOP_SINGLE) &&
		   loop->type[x] != LOOP_DOUBLE && loop->type[y] != LOOP_DOUBLE) {
		/* Preserve binary32 operand conversion and rounding at every
		   operation, including a fixnum that is not exact in double. */
		r = loop_emit(loop, LS_ADD + (op - Bcl_fadd), x, y, LOOP_SINGLE);
	} else {
		int kind = op == Bcl_fadd ? Bplus : op == Bcl_fsub ? Bdiff :
			op == Bcl_fmul ? Bmult : Bquo;
		r = loop_binary(loop, kind, x, y);
	}
	if (r < 0 || loop->type[r] != loop->type[dst])
		return 0;
	loop->current[dst] = r;
	stack[(*depth)++] = LOOP_NIL;
	return 1;
}

/* The byte optimizer carries the last counter assignment on the stack
   into the comparison. Accept straight-line arithmetic and conditional
   selection between constants. A write must consume a fresh arithmetic
   result so boxing never changes the identity of an existing float. */
static int
loop_body(struct numeric_loop *loop, const Opbyte *p, const Opbyte *stop,
	  Lisp_Object *constants, int counter)
{
	int stack[LOOP_OPS], depth = 0, arithmetic = 0;
	while (p < stop) {
		int op = *p++, r;
		if (depth >= LOOP_OPS)
			return 0;
		int previous = arithmetic;
		arithmetic = 0;
		if ((op == Bcl_iadd || op == Bcl_isub) && p < stop) {
			int pair = *p++;
			int dst = loop_slot(loop, pair & 15);
			int src = pair >> 4 ? loop_read_slot(loop, pair >> 4) : LOOP_ONE;
			if (dst < 0 || src < 0)
				return 0;
			r = loop_binary(loop, op == Bcl_iadd ? Bplus : Bdiff,
					loop->current[dst], src);
			if (r < 0)
				return 0;
			loop->current[dst] = r;
			continue;
		} else if (op == Bcl_iset && p < stop && depth && *p < LOOP_FLOAT) {
			int dst = loop_slot(loop, *p++);
			r = stack[--depth];
			if (dst < 0 || r < LOOP_INPUTS || loop->type[r])
				return 0;
			loop->current[dst] = r;
			continue;
		} else if (op >= Bcl_fadd && op <= Bcl_fcopy) {
			if (!loop_float_op(loop, op, stack, &depth))
				return 0;
			continue;
		} else if (op == Bdiscard && depth && stack[depth - 1] == LOOP_NIL) {
			depth--;
			continue;
		} else if (op >= Bvarref && op < Bvarref + LOOP_VARS && !depth &&
			   SYMBOLP(constants[op - Bvarref]) &&
			   (VECTORP(XSYMBOL(constants[op - Bvarref])->value) ||
			    BIT_VECTORP(XSYMBOL(constants[op - Bvarref])->value))) {
			/* There are no array reads or callbacks. Defer the write
			   until every arithmetic and range guard has succeeded. */
			Lisp_Object array = XSYMBOL(constants[op - Bvarref])->value;
			if (loop->index >= 0 || (VECTORP(array) && XVECTOR_DATA(array) == constants))
				return 0;
			int index = loop_operand(loop, &p, stop, constants);
			int element = loop_operand(loop, &p, stop, constants);
			if (index < 0 || element < 0 || loop->type[index] || loop->type[element] ||
			    stop - p < 2 || (p[0] != Baset && p[0] != Bcl_aset) || p[1] != Bdiscard)
				return 0;
			loop->array = array;
			loop->index = index;
			loop->element = element;
			p += 2;
			continue;
		} else if (op >= Bconstant && NILP(constants[op - Bconstant])) {
			stack[depth++] = LOOP_NIL;
			continue;
		} else if (op >= Bconstant && SYMBOLP(constants[op - Bconstant])) {
			int bit = loop_bitop(constants[op - Bconstant]);
			int a = loop_operand(loop, &p, stop, constants);
			int b = loop_operand(loop, &p, stop, constants);
			if (bit < 0 || a < 0 || b < 0 || loop->type[a] || loop->type[b] ||
			    p == stop || *p++ != Bcall + 2)
				return 0;
			r = loop_emit(loop, bit, a, b, 0);
		} else if (op == Bcl_iget || op == Bcl_arg || op >= Bconstant ||
			   (op >= Bvarref && op < Bvarref + LOOP_VARS)) {
			p--;
			r = loop_operand(loop, &p, stop, constants);
		} else if (op == Bdup && depth) {
			stack[depth] = stack[depth - 1];
			depth++;
			continue;
		} else if ((op == Badd1 || op == Bsub1 || op == Bcl_inc || op == Bcl_dec) &&
			   depth && stack[depth - 1] >= 0) {
			arithmetic = 1;
			r = loop_binary(loop, op == Badd1 || op == Bcl_inc ? Bplus : Bdiff,
					stack[--depth], LOOP_ONE);
		} else if ((op == Bplus || op == Bdiff || op == Bmult || op == Bquo ||
			    op == Bcl_add || op == Bcl_sub || op == Bcl_mul) && depth >= 2) {
			arithmetic = 1;
			int b = stack[--depth], a = stack[--depth];
			if (a < 0 || b < 0 || (op >= Bcl_add && (loop->type[a] || loop->type[b])))
				return 0;
			r = loop_binary(loop, op == Bcl_add ? Bplus : op == Bcl_sub ? Bdiff :
					op == Bcl_mul ? Bmult : op, a, b);
		} else if ((op == Beqlsign || op == Bcl_evenp || op == Bcl_oddp) &&
			   depth >= (op == Beqlsign ? 2 : 1) && stop - p >= 6 &&
			   p[0] == BRgotoifnil && p[1] == 4 && p[2] >= Bconstant &&
			   p[3] == BRgoto && p[4] == 2 && p[5] >= Bconstant) {
			int b = op == Beqlsign ? stack[--depth] : LOOP_ONE;
			int a = stack[--depth];
			int yes = loop_input(loop, p[2], constants);
			int no = loop_input(loop, p[5], constants);
			if (a < 0 || b < 0 || yes < 0 || no < 0 || loop->type[a] || loop->type[b] ||
			    loop->type[yes] != loop->type[no])
				return 0;
			if (op != Beqlsign) {
				a = loop_emit(loop, LI_AND, a, LOOP_ONE, 0);
				if (a < 0)
					return 0;
				if (op == Bcl_evenp) {
					int tmp = yes;
					yes = no;
					no = tmp;
				}
			}
			r = loop_emit(loop, LI_EQ_SELECT, a, b, loop->type[yes]);
			if (r < 0)
				return 0;
			loop->code[loop->count - 1].yes = yes;
			loop->code[loop->count - 1].no = no;
			p += 6;
		} else if (op >= Bvarset && op < Bvarset + LOOP_VARS && depth == 1) {
			int i = op - Bvarset;
			r = stack[--depth];
			if (!previous || i == counter || !loop->var[i] ||
			    loop->current[i] != i || loop->type[i] != loop->type[r])
				return 0;
			loop->current[i] = r;
			continue;
		} else
			return 0;
		if (r < 0)
			return 0;
		stack[depth++] = r;
	}
	if (counter < 0)
		return depth == 0;
	if (depth != 1 || stack[0] < LOOP_INPUTS || loop->type[stack[0]])
		return 0;
	loop->current[counter] = stack[0];
	return 1;
}

static inline int
loop_iteration(struct numeric_loop *loop)
{
	union loop_number *v = loop->value;
	for (int k = 0; k < loop->count; k++) {
		const struct loop_insn *ins = &loop->code[k];
		int a = ins->a, b = ins->b, dst = LOOP_INPUTS + k;
		EMACS_INT x;
		switch (ins->op) {
		case LI_ADD: x = v[a].i + v[b].i; break;
		case LI_SUB: x = v[a].i - v[b].i; break;
		case LI_MUL:
			if (__builtin_mul_overflow(v[a].i, v[b].i, &x)) return 0;
			break;
		case LI_AND: v[dst].i = v[a].i & v[b].i; continue;
		case LI_OR: v[dst].i = v[a].i | v[b].i; continue;
		case LI_XOR: v[dst].i = v[a].i ^ v[b].i; continue;
		case LI_EQ_SELECT: v[dst] = v[v[a].i == v[b].i ? ins->yes : ins->no]; continue;
		case LS_ADD: case LS_SUB: case LS_MUL: case LS_DIV: {
			struct cl_float_slot result;
			struct cl_float_slot x1 = {loop->type[a] ? v[a].f : 0, 1};
			struct cl_float_slot x2 = {loop->type[b] ? v[b].f : 0, 1};
			if (!cl_float_compute(Bcl_add + (ins->op - LS_ADD), &result, x1, x2,
					      loop->type[a] ? Qnil : make_int(v[a].i),
					      loop->type[b] ? Qnil : make_int(v[b].i)))
				return 0;
			v[dst].f = result.value;
			continue;
		}
		case LF_COPY: v[dst].f = v[a].f; continue;
		case LF_FROM_INT: v[dst].f = v[a].i; continue;
		case LF_ADD: v[dst].f = v[a].f + v[b].f; goto check_float;
		case LF_SUB: v[dst].f = v[a].f - v[b].f; goto check_float;
		case LF_MUL: v[dst].f = v[a].f * v[b].f; goto check_float;
		case LF_DIV_INT:
			if (!v[b].i) return 0;
			v[dst].f = v[a].f / (fpfloat)v[b].i;
			goto check_float;
		case LF_DIV:
			if (v[b].f == 0) return 0;
			v[dst].f = v[a].f / v[b].f;
		check_float:
			if (!isfinite(v[dst].f)) return 0;
			if (loop->frame && !loop->frame->elisp && v[dst].f == 0 && v[a].f != 0 &&
			    (ins->op == LF_DIV || ins->op == LF_DIV_INT ||
			     (ins->op == LF_MUL && v[b].f != 0)))
				return 0;
			continue;
		default: return 0;
		}
		if (!NUMBER_FITS_IN_AN_EMACS_INT(x)) return 0;
		v[dst].i = x;
	}
	if (loop->index >= 0) {
		Lisp_Object a = loop->array;
		size_t i = v[loop->index].i;
		EMACS_INT x = v[loop->element].i;
		if (VECTORP(a)) {
			if (i >= (size_t)XVECTOR_LENGTH(a))
				return 0;
			XVECTOR_DATA(a)[i] = make_int(x);
		} else {
			if (i >= bit_vector_length(XBIT_VECTOR(a)) || (x != 0 && x != 1))
				return 0;
			set_bit_vector_bit(XBIT_VECTOR(a), i, x);
		}
	}
	return 1;
}

/* A fixed-stride fill needs no instruction dispatch. Hoist the array
   representation and element conversion, but keep every bounds and
   interrupt check. On a failed guard the VM executes the next store. */
static EMACS_INT
loop_fill(Lisp_Object array, EMACS_INT element, EMACS_INT index,
	  EMACS_INT stride, int test, EMACS_INT bound, int counted)
{
	Lisp_Bit_Vector *bits = BIT_VECTORP(array) ? XBIT_VECTOR(array) : NULL;
	Lisp_Object *data = bits ? NULL : XVECTOR_DATA(array);
	size_t length = bits ? bit_vector_length(bits) : (size_t)XVECTOR_LENGTH(array);
	if (bits && element != 0 && element != 1)
		return index;
	Lisp_Object value = make_int(element);
	while (!something_happened && NILP(Vquit_flag) && (size_t)index < length) {
		EMACS_INT next = index + stride;
		if (!NUMBER_FITS_IN_AN_EMACS_INT(next) ||
		    !loop_compare(test, counted ? next : index, bound))
			break;
		if (bits)
			set_bit_vector_bit(bits, index, element);
		else
			data[index] = value;
		index = next;
	}
	return index;
}

/* Enter after the existing VM has executed the first trip. A normal
   back edge targets the test. The fused CL step targets the body and
   has already tested its first counter. Resume at the same PC either
   way so the VM can retry a failed iteration without replaying stores. */
static int __attribute__((noinline))
run_numeric_loop(const Opbyte *p, const Opbyte *back, Lisp_Object *constants,
		 Lisp_Object *top, int nconstants, struct loop_frame *frame, int counted)
{
	if (!bytecode_call_ready() || back - p < 2)
		return 0;
	struct numeric_loop loop = { .next = LOOP_ONE + 1, .index = -1, .frame = frame };
	loop.value[LOOP_ONE].i = 1;
	int i, limit = -1, test = 0, carried = -1;
	const Opbyte *stop = back;
	int step = 0;
	if (counted) {
		if (back - p < 5 || back[-3] != Bcl_istep)
			return 0;
		step = back[-2] | (back[-1] << 8);
		stop -= 3;
		i = loop_slot(&loop, step & 15);
	} else {
		if (back - p < 6)
			return 0;
		if (p[0] == Bcl_ilt || p[0] == Bcl_ige) {
			i = loop_slot(&loop, p[1] & 15);
			limit = loop_slot(&loop, p[1] >> 4);
			test = p[0] == Bcl_ilt ? Blss : Bgeq;
			p += 2;
		} else {
			if (*p == Bcl_iget)
				i = loop_operand(&loop, &p, stop, constants);
			else {
				/* Dynamic bytecode carries the assigned counter
				   through DUP, VARSET and the backward jump. */
				if (!top || !INTP(*top) || back[-2] != Bdup || back[-1] < Bvarset ||
				    back[-1] >= Bvarset + LOOP_VARS || back[-1] - Bvarset >= nconstants)
					return 0;
				i = loop_input(&loop, Bvarref + back[-1] - Bvarset, constants);
				if (i < 0 || loop.type[i] || loop.value[i].i != XINT(*top))
					return 0;
				carried = i;
				stop -= 2;
			}
			limit = loop_operand(&loop, &p, stop, constants);
			if (p == stop)
				return 0;
			test = *p++;
		}
		if (limit < 0 || loop.type[limit] || stop - p < 2 ||
		    (test != Blss && test != Bgeq && test != Bleq && test != Bgtr) ||
		    (p[0] != BRgotoifnil && p[0] != BRgotoifnonnil) || p[1] != back + 2 - (p + 1))
			return 0;
		if (*p == BRgotoifnonnil)
			test = test == Blss ? Bgeq : test == Bgeq ? Blss : test == Bleq ? Bgtr : Bleq;
		p += 2;
	}
	if (i < 0 || !loop_body(&loop, p, stop, constants, carried))
		return 0;
	/* Peel an invariant stride out of the register program. Checking
	   the next counter before the body is safe because failed guards
	   resume at the start of this iteration. Nonlinear updates remain
	   in the program and replace the zero-stride result at commit. */
	EMACS_INT stride = 0;
	if (counted) {
		int d = (step >> 4) & 15;
		int delta = d ? loop_slot(&loop, d) : LOOP_ONE;
		limit = loop_slot(&loop, (step >> 8) & 15);
		int down = step & 0x1000, inclusive = step & 0x2000;
		if (delta < 0 || limit < 0 || i == delta || i == limit ||
		    loop.current[i] != i || loop.current[limit] != limit ||
		    (d && loop.current[delta] != delta))
			return 0;
		stride = down ? -loop.value[delta].i : loop.value[delta].i;
		test = down ? (inclusive ? Bgeq : Bgtr) : (inclusive ? Bleq : Blss);
	} else if (loop.count && loop.current[i] == LOOP_INPUTS + loop.count - 1) {
		const struct loop_insn *last = &loop.code[loop.count - 1];
		int d = last->b;
		/* IGET after ISET can forward the new counter to another
		   slot without emitting a second arithmetic instruction. */
		int shared = loop.index == loop.current[i] || loop.element == loop.current[i];
		for (int j = 0; j < loop.next && !shared; j++)
			shared = j != i && loop.current[j] == loop.current[i];
		if (!shared && (last->op == LI_ADD || last->op == LI_SUB) && last->a == i &&
		    d < LOOP_INPUTS && d != i && (d == LOOP_ONE || loop.literal[d] ||
					      loop.current[d] == d)) {
			stride = last->op == LI_ADD ? loop.value[d].i : -loop.value[d].i;
			loop.count--;
			loop.current[i] = i;
		}
	}

	unsigned char updates[LOOP_INPUTS];
	int count = 0, changed = 0;
	for (int j = 0; j < loop.next; j++)
		if ((loop.slot[j] || (j < LOOP_VARS && loop.var[j])) && loop.current[j] != j)
			updates[count++] = j;

	union loop_number *v = loop.value;
	if (!loop.count && !count && stride && loop.index == i &&
	    loop.element != i && limit != i) {
		EMACS_INT start = v[i].i;
		v[i].i = loop_fill(loop.array, v[loop.element].i, start, stride,
				   test, v[limit].i, counted);
		changed = start != v[i].i;
	} else while (!something_happened && NILP(Vquit_flag)) {
		EMACS_INT next = v[i].i + stride;
		/* CL tests the candidate and leaves the last trip to the VM
		   so an out-of-range step cannot change the final index. */
		if (!NUMBER_FITS_IN_AN_EMACS_INT(next) ||
		    !loop_compare(test, counted ? next : v[i].i, v[limit].i) ||
		    !loop_iteration(&loop))
			break;
		v[i].i = next;
		for (int k = 0; k < count; k++) {
			int j = updates[k];
			v[j] = v[loop.current[j]];
		}
		changed = 1;
	}
	if (changed) {
		if (loop.current[i] == i)
			updates[count++] = i;
		for (int k = 0; k < count; k++) {
			int j = updates[k], slot = loop.slot[j];
			if (slot >= LOOP_FLOAT) {
				int dest = slot - LOOP_FLOAT;
				frame->floating[dest] = (struct cl_float_slot){v[j].f, loop.type[j] == LOOP_SINGLE};
				frame->cache[dest] = Qunbound;
			} else if (slot)
				frame->integer[slot] = v[j].i;
			else
				loop.var[j]->value = loop.type[j] ? make_float(v[j].f) : make_int(v[j].i);
		}
		if (carried >= 0)
			*top = make_int(v[i].i);
	}
	return 1;
}
#endif

/* The actual interpreter for byte code.
   This function has been seriously optimized for performance.
   Don't change the constructs unless you are willing to do
   real benchmarking and profiling work -- martin */

static Lisp_Object
execute_optimized_program(const Opbyte *program,
			  int stack_depth, Lisp_Object *constants_data,
			  Lisp_Object *frame_args, Lisp_Object self)
{
	/* This function can GC */
	REGISTER const Opbyte *program_ptr = program;
	/* C99 here we come */
	/* Reserve a bounded contiguous operand stack. Recursive children
	   share its GC registration, but each has a public backtrace and
	   its own operands. The next segment uses ordinary funcall. */
	enum { VM_NEST = 16 };
	struct vm_return {
		struct backtrace bt;
		Lisp_Object caller;
		const Opbyte *pc;
		Lisp_Object *args;
		int count;
#ifdef ERROR_CHECK_BYTE_CODE
		Lisp_Object *end;
#endif
	} *returns = NULL;
	Lisp_Compiled_Function *body = NILP(self) ? NULL : XCOMPILED_FUNCTION(self);
	const Opbyte *end = program + (body ? XOPAQUE_SIZE(body->instructions) : 0);
	int arity = body ? body->flags.frame_arity : 0;
	int nested_limit = body && body->flags.small_calls ? VM_NEST : 0;
	int capacity = stack_depth < 8 ? 8 : (stack_depth < 32 ? stack_depth : 32);
	int level = 0;
#if defined(HAVE_FPFLOAT) && !defined(BYTE_CODE_METER)
	const Opbyte *last_loop = NULL;
#endif
	Lisp_Object roots[3 + stack_depth + nested_limit * (capacity + 2)];
	Lisp_Object *const frame = roots + 1;
	Lisp_Object *const stack_beg = frame + 1;
	EMACS_INT *integers = NULL;
	int integer_count = 0, elisp_integers = 0;
	REGISTER Lisp_Object *stack_ptr = stack_beg;
#ifdef HAVE_FPFLOAT
	struct cl_float_slot *float_slots = NULL;
	int float_count = 0, elisp_floats = 0;
#endif
	int speccount = specpdl_depth();
	struct gcpro gcpro1;

#ifdef BYTE_CODE_METER
	Opcode this_opcode = 0;
	Opcode prev_opcode;
#endif

#ifdef ERROR_CHECK_BYTE_CODE
	Lisp_Object *stack_end = stack_beg + stack_depth;
#endif

	/* We used to GCPRO the whole interpreter stack before entering this while
	   loop (21.5.14 and before), but that interferes with collection of weakly
	   referenced objects.  Although strictly speaking there's no promise that
	   weak references will disappear by any given point in time, they should
	   be collected at the first opportunity.  Waiting until exit from the
	   function caused test failures because "stale" objects "above" the top of
	   the stack were still GCPROed, and they were not getting collected until
	   after exit from the (byte-compiled) test!

	   Now the idea is to dynamically adjust the array of GCPROed objects to
	   include only the "active" region of the stack.

	   We use the "GCPRO1 the array base and set the nvars member" method.  It
	   would be slightly inefficient but correct to use GCPRO1_ARRAY here.  It
	   would just redundantly set nvars.
	   #### Maybe it would be clearer to use GCPRO1_ARRAY and do GCPRO_STACK
	   after the switch?

	   GCPRO_STACK is something of a misnomer, because it suggests that a
	   struct gcpro is initialized each time.  This is false; only the nvars
	   member of a single struct gcpro is being adjusted.  This works because
	   each time a new object is assigned to a stack location, the old object
	   loses its reference and is effectively UNGCPROed, and the new object is
	   automatically GCPROed as long as nvars is correct.  Only when we
	   return from the interpreter do we need to finalize the struct gcpro
	   itself, and that's done at case Breturn.
	*/
	/* Root integer spills and boxed floats before the operand stack. */
	frame[0] = frame[1] = Qnil;
	roots[0] = self;
	GCPRO1 (roots[0]);

	while (1) {
		REGISTER Opcode opcode = READ_UINT_1;

		/* Get nvars right before maybe signaling. */
		GCPRO_STACK;
#ifdef ERROR_CHECK_BYTE_CODE
		if (stack_ptr > stack_end)
			invalid_byte_code_error("byte code stack overflow");
		if (stack_ptr < stack_beg)
			invalid_byte_code_error("byte code stack underflow");
		check_opcode(opcode);
#endif

#ifdef BYTE_CODE_METER
		prev_opcode = this_opcode;
		this_opcode = opcode;
		meter_code(prev_opcode, this_opcode);
#endif

		switch ((unsigned int)opcode) {
			REGISTER int n;
			int predicate;

		default:
			if (opcode >= Bconstant)
				PUSH(constants_data[opcode - Bconstant]);
			else
				stack_ptr = execute_rare_opcode(
					stack_ptr, program_ptr, opcode);
			break;

		case Bvarref:
		case Bvarref + 1:
		case Bvarref + 2:
		case Bvarref + 3:
		case Bvarref + 4:
		case Bvarref + 5:
			n = opcode - Bvarref;
			goto do_varref;
		case Bvarref + 7:
			n = READ_UINT_2;
			goto do_varref;
		case Bvarref + 6:
			n = READ_UINT_1;	/* most common */
		do_varref:
			{
				Lisp_Object symbol = constants_data[n];
				Lisp_Object value = XSYMBOL(symbol)->value;
				if (SYMBOL_VALUE_MAGIC_P(value))
					value = Fsymbol_value(symbol);
				else if (!NILP(Vsxcl_build_watch))
					sxcl_note_build_use(symbol);
#ifndef BYTE_CODE_METER
				else if (INTP(value) && n < 6 && end - program_ptr >= 3) {
					/* Recognize short, adjacent read/modify/write
					   sequences. No skipped instruction can call Lisp.
					   Keep the actual binding up to date and retain the
					   result on the stack exactly when DUP does. */
					const Opbyte *p = program_ptr;
					int op = p[0];
					if ((op == Badd1 || op == Bsub1) && p[1] == Bdup &&
					    p[2] == Bvarset + n) {
						value = make_integer(XINT(value) + (op == Badd1 ? 1 : -1));
						XSYMBOL(symbol)->value = value;
						program_ptr += 3;
					} else if (op >= Bvarref && op < Bvarref + 6 &&
						   (p[1] == Bplus || p[1] == Bdiff)) {
						int keep = p[2] == Bdup;
						if (end - p >= 3 + keep && p[2 + keep] == Bvarset + n) {
							Lisp_Object other = XSYMBOL(constants_data[op - Bvarref])->value;
							if (INTP(other)) {
								EMACS_INT delta = XINT(other);
								value = make_integer(XINT(value) + (p[1] == Bplus ? delta : -delta));
								XSYMBOL(symbol)->value = value;
								program_ptr += 3 + keep;
								if (!keep)
									break;
							}
						}
					}
				}
#endif
				PUSH(value);
				goto after_load;
			}

		case Bvarset:
		case Bvarset + 1:
		case Bvarset + 2:
		case Bvarset + 3:
		case Bvarset + 4:
		case Bvarset + 5:
			n = opcode - Bvarset;
			goto do_varset;
		case Bvarset + 7:
			n = READ_UINT_2;
			goto do_varset;
		case Bvarset + 6:
			n = READ_UINT_1;	/* most common */
		do_varset:
			{
				Lisp_Object symbol = constants_data[n];
				Lisp_Symbol *symbol_ptr = XSYMBOL(symbol);
				Lisp_Object old_value = symbol_ptr->value;
				Lisp_Object new_value = POP;
				if (!SYMBOL_VALUE_MAGIC_P(old_value)
				    || UNBOUNDP(old_value))
					symbol_ptr->value = new_value;
				else
					Fset(symbol, new_value);
				break;
			}

		case Bvarbind:
		case Bvarbind + 1:
		case Bvarbind + 2:
		case Bvarbind + 3:
		case Bvarbind + 4:
		case Bvarbind + 5:
			n = opcode - Bvarbind;
			goto do_varbind;
		case Bvarbind + 7:
			n = READ_UINT_2;
			goto do_varbind;
		case Bvarbind + 6:
			n = READ_UINT_1;	/* most common */
		do_varbind:
			{
				Lisp_Object symbol = constants_data[n];
				Lisp_Symbol *symbol_ptr = XSYMBOL(symbol);
				Lisp_Object old_value = symbol_ptr->value;
				Lisp_Object new_value = POP;
				if (!SYMBOL_VALUE_MAGIC_P(old_value)
				    || UNBOUNDP(old_value)) {
					specpdl_ptr->symbol = symbol;
					specpdl_ptr->old_value = old_value;
					specpdl_ptr->func = 0;
					specpdl_ptr++;
					specpdl_depth_counter++;

					symbol_ptr->value = new_value;

#ifdef ERROR_CHECK_CATCH
					check_specbind_stack_sanity ();
#endif
				} else
					specbind_magic(symbol, new_value);
				break;
			}


		case Bcall:
		case Bcall + 1:
		case Bcall + 2:
		case Bcall + 3:
		case Bcall + 4:
		case Bcall + 5:
		case Bcall + 6:
		case Bcall + 7:
			n = (opcode < Bcall + 6 ? opcode - Bcall :
			     opcode == Bcall + 6 ? READ_UINT_1 : READ_UINT_2);
			DISCARD(n);
#ifdef BYTE_CODE_METER
			if (byte_metering_on && SYMBOLP(TOP)) {
				Lisp_Object val =
					Fget(TOP, Qbyte_code_meter, Qnil);
				if (INTP(val))
					Fput(TOP, Qbyte_code_meter,
					     make_int(XINT(val) + 1));
			}
#endif
			if (level < nested_limit && n <= 5 && SYMBOLP(TOP)) {
				Lisp_Object target = XSYMBOL(TOP)->function;
				struct sxcl_closure *closure = NULL;
				/* Inline only the actual native function. Advice and
				   redefinition change the cell on the very next call.
				   No error, allocation or user code is possible here. */
				if (n == 2 && SUBRP(target) && INTP(stack_ptr[2]) && bytecode_call_ready()) {
					Lisp_Subr *subr = XSUBR(target);
					Lisp_Object a = stack_ptr[1], b = stack_ptr[2];
					if (subr->max_args == MANY && INTP(a)) {
						if (SUBR_FUNCTION(subr, MANY) == Flogand)
							TOP = make_int(XINT(a) & XINT(b));
						else if (SUBR_FUNCTION(subr, MANY) == Flogior)
							TOP = make_int(XINT(a) | XINT(b));
						else if (SUBR_FUNCTION(subr, MANY) == Flogxor)
							TOP = make_int(XINT(a) ^ XINT(b));
						else
							goto normal_call;
						break;
					}
					if (subr->max_args == 2 && SUBR_FUNCTION(subr, 2) == Flexical_aref &&
					    XINT(b) >= 0) {
						size_t i = XINT(b);
						if (VECTORP(a) && i < (size_t)XVECTOR_LENGTH(a))
							TOP = XVECTOR_DATA(a)[i];
						else if (BIT_VECTORP(a) && i < bit_vector_length(XBIT_VECTOR(a)))
							TOP = make_int(bit_vector_bit(XBIT_VECTOR(a), i));
						else
							goto normal_call;
						break;
					}
					goto normal_call;
				}
				if (SXCL_CLOSUREP(target)) {
					closure = XSXCL_CLOSURE(target);
					if (!EQ(closure->min_args, make_int(n)) ||
					    !EQ(closure->max_args, make_int(n)))
						goto normal_call;
					target = closure->code;
				}
				if (!COMPILED_FUNCTIONP(target))
					goto normal_call;
				Lisp_Compiled_Function *callee = XCOMPILED_FUNCTION(target);
				if (callee->flags.simple_arity != n + 1 ||
				    callee->stack_depth > capacity ||
				    !!closure != !!callee->flags.frame_arity)
					goto normal_call;
				if (!closure && specpdl_depth() + n >= specpdl_size)
					goto normal_call;
				if (!returns)
					returns = alloca_array(struct vm_return, VM_NEST);
				struct vm_return *r = &returns[level];
				if (!bytecode_enter_call(&r->bt, &TOP, n))
					goto normal_call;
				r->caller = self;
				r->args = frame_args;
				r->pc = program_ptr;
				r->count = speccount;
				stack_ptr += n;
				if (closure) {
					/* Reuse the caller's arguments. Bias the base by
					   the two private positions, which Bcl_arg handles
					   separately. Both are inside roots. Keep the
					   environment live across GC and redefinition. */
					frame_args = r->bt.args - 2;
					PUSH(closure->env);
				}
				if (!EQ(target, self)) {
					/* The symbol may be redefined before a GC. */
					PUSH(target);
					self = target;
					body = callee;
					program = XOPAQUE_DATA(body->instructions);
					end = program + XOPAQUE_SIZE(body->instructions);
					constants_data = XVECTOR_DATA(body->constants);
					arity = body->flags.frame_arity;
				}
				/* Protect the callee before binding a forwarded
				   variable or executing the first instruction. */
				GCPRO_STACK;
				if (!closure && n) {
					Lisp_Object tail = callee->arglist;
					SPECBIND_FAST_UNSAFE(XCAR(tail), r->bt.args[0]);
					for (int j = 1; j < n; j++) {
						tail = XCDR(tail);
						SPECBIND_FAST_UNSAFE(XCAR(tail), r->bt.args[j]);
					}
				}
				speccount = specpdl_depth();
				program_ptr = program;
				level++;
#if !defined(BYTE_CODE_METER) && !defined(ERROR_CHECK_BYTE_CODE)
				goto after_transfer;
#endif
#ifdef ERROR_CHECK_BYTE_CODE
				r->end = stack_end;
				stack_end = stack_ptr + body->stack_depth;
#endif
				break;
			}
		      normal_call:
			TOP = Ffuncall(n + 1, &TOP);
			break;

		case Bunbind:
		case Bunbind + 1:
		case Bunbind + 2:
		case Bunbind + 3:
		case Bunbind + 4:
		case Bunbind + 5:
		case Bunbind + 6:
		case Bunbind + 7:
			UNBIND_TO(specpdl_depth() -
				  (opcode < Bunbind + 6 ? opcode - Bunbind :
				   opcode ==
				   Bunbind + 6 ? READ_UINT_1 : READ_UINT_2));
			break;

		case Bgoto:
			JUMP;
			break;

		case Bgotoifnil:
			if (NILP(POP))
				JUMP;
			else
				JUMP_NEXT;
			break;

		case Bgotoifnonnil:
			if (!NILP(POP))
				JUMP;
			else
				JUMP_NEXT;
			break;

		case Bgotoifnilelsepop:
			if (NILP(TOP))
				JUMP;
			else {
				DISCARD(1);
				JUMP_NEXT;
			}
			break;

		case Bgotoifnonnilelsepop:
			if (!NILP(TOP))
				JUMP;
			else {
				DISCARD(1);
				JUMP_NEXT;
			}
			break;

		case BRgoto:
#if defined(HAVE_FPFLOAT) && !defined(BYTE_CODE_METER)
		      short_jump:
			if (PEEK_INT_1 < 0 && last_loop != program_ptr && body &&
			    program_ptr - program >= -PEEK_INT_1) {
				struct loop_frame slots = {
					integers, float_slots,
					float_count ? XVECTOR_DATA(stack_beg[0]) : NULL, frame_args,
					integer_count, float_count, elisp_integers || elisp_floats, arity
				};
				int supported = run_numeric_loop(program_ptr + PEEK_INT_1, program_ptr - 1,
					constants_data, stack_ptr > stack_beg ? stack_ptr : NULL,
					XVECTOR_LENGTH(body->constants), !level && integer_count ? &slots : NULL,
					opcode == Bcl_istep);
				/* Successful inner loops can be entered again with
				   new inputs. Cache only an unsupported back edge. */
				if (!supported)
					last_loop = bytecode_call_ready() ? program_ptr : NULL;
			}
#endif
			JUMPR;
			break;

		case BRgotoifnil:
			if (NILP(POP))
				JUMPR;
			else
				JUMPR_NEXT;
			break;

		case BRgotoifnonnil:
			if (!NILP(POP))
				JUMPR;
			else
				JUMPR_NEXT;
			break;

		case BRgotoifnilelsepop:
			if (NILP(TOP))
				JUMPR;
			else {
				DISCARD(1);
				JUMPR_NEXT;
			}
			break;

		case BRgotoifnonnilelsepop:
			if (!NILP(TOP))
				JUMPR;
			else {
				DISCARD(1);
				JUMPR_NEXT;
			}
			break;

		case Breturn:
#if !defined(BYTE_CODE_METER) && !defined(ERROR_CHECK_BYTE_CODE)
		      return_value:
#endif
			if (level) {
				struct vm_return *r = &returns[--level];
				Lisp_Object result = TOP;
				if (specpdl_depth() != r->bt.pdlcount)
					UNBIND_TO(r->bt.pdlcount);
				if (!EQ(self, r->caller)) {
					self = r->caller;
					body = XCOMPILED_FUNCTION(self);
					program = XOPAQUE_DATA(body->instructions);
					end = program + XOPAQUE_SIZE(body->instructions);
					constants_data = XVECTOR_DATA(body->constants);
					arity = body->flags.frame_arity;
				}
				program_ptr = r->pc;
				frame_args = r->args;
				speccount = r->count;
				stack_ptr = r->bt.function;
				TOP = bytecode_leave_call(&r->bt, result);
#ifdef ERROR_CHECK_BYTE_CODE
				stack_end = r->end;
#endif
				break;
			}
			UNGCPRO;
#ifdef ERROR_CHECK_BYTE_CODE
			/* Binds and unbinds are supposed to be compiled balanced.  */
			if (specpdl_depth() != speccount)
				invalid_byte_code_error
					("unbalanced specbinding stack");
#endif
			return TOP;

		case Bdiscard:
			DISCARD(1);
			break;

		case Bdup:
		{
			Lisp_Object arg = TOP;
			PUSH(arg);
			break;
		}

		case Bconstant2:
			PUSH(constants_data[READ_UINT_2]);
			break;

		case Bcar:
			TOP = CONSP(TOP) ? XCAR(TOP) : Fcar(TOP);
			break;

		case Bcdr:
			TOP = CONSP(TOP) ? XCDR(TOP) : Fcdr(TOP);
			break;

		case Bunbind_all:
			/* To unbind back to the beginning of this frame.  Not
			   used yet, but will be needed for tail-recursion
			   elimination. */
			unbind_to(speccount, Qnil);
			break;

		case Bnth: {
			Lisp_Object arg = POP;
			TOP = Fcar(Fnthcdr(TOP, arg));
			break;
		}

		case Bsymbolp:
			TOP = SYMBOLP(TOP) ? Qt : Qnil;
			break;

		case Bconsp:
			TOP = CONSP(TOP) ? Qt : Qnil;
			break;

		case Bstringp:
			TOP = STRINGP(TOP) ? Qt : Qnil;
			break;

		case Blistp:
			TOP = LISTP(TOP) ? Qt : Qnil;
			break;

		case Bnumberp:
			TOP = NUMBERP(TOP) ? Qt : Qnil;
			break;

		case Bintegerp:
#if defined HAVE_MPZ && (defined WITH_GMP || defined WITH_MP)
			TOP = INTEGERP(TOP) ? Qt : Qnil;
#else
			TOP = INTP(TOP) ? Qt : Qnil;
#endif
			break;

		case Beq: {
			Lisp_Object arg = POP;
			TOP = EQ_WITH_EBOLA_NOTICE(TOP, arg) ? Qt : Qnil;
			break;
		}

		case Bnot:
			TOP = NILP(TOP) ? Qt : Qnil;
			break;

		case Bcons: {
			Lisp_Object arg = POP;
			TOP = Fcons(TOP, arg);
			break;
		}

		case Blist1:
			TOP = Fcons(TOP, Qnil);
			break;

		case BlistN:
			n = READ_UINT_1;
			goto do_list;

		case Blist2:
		case Blist3:
		case Blist4:
			/* common case */
			n = opcode - (Blist1 - 1);
		do_list:
			{
				Lisp_Object list = Qnil;
			list_loop:
				list = Fcons(TOP, list);
				if (--n) {
					DISCARD(1);
					goto list_loop;
				}
				TOP = list;
				break;
			}

		case Bconcat2:
		case Bconcat3:
		case Bconcat4:
			n = opcode - (Bconcat2 - 2);
			goto do_concat;

		case BconcatN:
			/* common case */
			n = READ_UINT_1;
		do_concat:
			DISCARD(n - 1);
			TOP = Fconcat(n, &TOP);
			break;

		case Blength:
			TOP = Flength(TOP);
			break;

		case Baset: {
			Lisp_Object arg2 = POP;
			Lisp_Object arg1 = POP;
			TOP = vm_aset(TOP, arg1, arg2, 0);
			break;
		}

		case Bsymbol_value:
			TOP = Fsymbol_value(TOP);
			break;

		case Bsymbol_function:
			TOP = Fsymbol_function(TOP);
			break;

		case Bget: {
			Lisp_Object arg = POP;
			TOP = Fget(TOP, arg, Qnil);
			break;
		}

		case Bsub1:
			TOP = INTP(TOP) ? make_integer(XINT(TOP) - 1) : Fsub1(TOP);
			break;

		case Badd1:
			TOP = INTP(TOP) ? make_integer(XINT(TOP) + 1) : Fadd1(TOP);
			break;

		case Beqlsign:
		case Bgtr:
		case Blss:
		case Bleq:
		case Bgeq: {
			Lisp_Object b = POP, a = POP;
			if (INTP(a) && INTP(b)) {
				EMACS_INT x = XINT(a), y = XINT(b);
				predicate = opcode == Blss ? x < y : opcode == Beqlsign ? x == y :
					opcode == Bgtr ? x > y : opcode == Bleq ? x <= y : x >= y;
			} else if (opcode == Bgeq || opcode == Bleq) {
				predicate = ent_binrel2(opcode == Bgeq ? ASE_BINARY_REL_GREATERP :
							ASE_BINARY_REL_LESSP, ASE_BINARY_REL_EQUALP, a, b);
			} else {
				predicate = ent_binrel(opcode == Beqlsign ? ASE_BINARY_REL_EQUALP :
						       opcode == Blss ? ASE_BINARY_REL_LESSP :
						       ASE_BINARY_REL_GREATERP, a, b);
			}
			goto branch_result;
		}

		/* Fuse a predicate with a consuming short branch. The original
		   code remains addressable at both PCs. Back edges still poll
		   for quit and GC, and ELSE-POP branches keep their values. */
	      branch_result:
#ifndef BYTE_CODE_METER
			if (end - program_ptr >= 2 &&
			    (*program_ptr == BRgotoifnil || *program_ptr == BRgotoifnonnil)) {
				int positive = READ_UINT_1 == BRgotoifnonnil;
				if (!!predicate == positive) {
#ifdef HAVE_FPFLOAT
					if (opcode == Bcl_istep && positive && predicate)
						goto short_jump;
#endif
					JUMPR;
					break;
				}
				JUMPR_NEXT;
#ifndef ERROR_CHECK_BYTE_CODE
				GCPRO_STACK;
				goto after_transfer;
#else
				break;
#endif
			}
#endif
			PUSH(predicate ? Qt : Qnil);
			break;

		case Bnegate:
			TOP = ent_unop_neg(TOP);
			break;

		case Bnconc:
			DISCARD(1);
			TOP = bytecode_nconc2(&TOP);
			break;

#if !defined(BYTE_CODE_METER) && !defined(ERROR_CHECK_BYTE_CODE)
		/* Short branches and fixed-arity calls often lead directly
		   to a load. Keep normal argument and variable checks. */
		      after_transfer:
			if (program_ptr >= end)
				break;
			opcode = *program_ptr;
			if (opcode >= Bvarref && opcode < Bvarref + 6) {
				program_ptr++;
				n = opcode - Bvarref;
				goto do_varref;
			}
			if (opcode != Bcl_arg)
				break;
			program_ptr++;
			/* fall through */
#endif
		case Bcl_arg:
			n = READ_UINT_1;
			if (n >= arity)
				invalid_byte_code_error("invalid argument index");
			/* Only the outer funcall has a contiguous (env, slot,
			   args...) frame. Direct calls use (args..., env) and
			   always pass nil for the multiple-value slot. */
			if (n >= 2 || !level)
				PUSH(frame_args[n]);
			else
				PUSH(n ? Qnil : frame_args[arity]);
		      after_load:
#if !defined(BYTE_CODE_METER) && !defined(ERROR_CHECK_BYTE_CODE)
			if (program_ptr < end && *program_ptr == Breturn) {
				GCPRO_STACK;
				goto return_value;
			}
#endif
#ifndef BYTE_CODE_METER
			/* Consume a literal at its use without another dispatch.
			   All entry points are still valid branch destinations. */
			if (end - program_ptr >= 2 && program_ptr[0] >= Bconstant && INTP(TOP)) {
				int next = program_ptr[1];
				Lisp_Object k = constants_data[program_ptr[0] - Bconstant];
				if (next == Bcl_aset || next == Baset) {
					Lisp_Object index = POP;
					program_ptr += 2;
					TOP = vm_aset(TOP, index, k, next == Bcl_aset);
				} else if (INTP(k)) {
					if (next == Blss || next == Bgeq) {
						Lisp_Object x = POP;
						program_ptr += 2;
						predicate = next == Blss ? XINT(x) < XINT(k) : XINT(x) >= XINT(k);
						goto branch_result;
					} else if (next == Bdiff || next == Bcl_sub ||
						   next == Bplus || next == Bcl_add) {
						EMACS_INT d = XINT(k);
						program_ptr += 2;
						TOP = make_integer(XINT(TOP) + ((next == Bdiff || next == Bcl_sub) ? -d : d));
					}
				}
			}
#endif
			break;
		case Bcl_istep: {
			/* Low to high: counter, delta, bound, descending,
			   inclusive. Only commit an in-range candidate. */
			n = READ_UINT_2;
			int i = n & 15, d = (n >> 4) & 15, limit = (n >> 8) & 15;
			if (!i || !limit || i > integer_count || d > integer_count ||
			    limit > integer_count || (n & 0xc000))
				invalid_byte_code_error("invalid integer loop step");
			EMACS_INT x = integers[i], y = integers[d], z = integers[limit];
			int down = n & 0x1000, inclusive = n & 0x2000;
			if (x != CL_SPILL && y != CL_SPILL && z != CL_SPILL) {
				EMACS_INT next = down ? x - y : x + y;
				if (NUMBER_FITS_IN_AN_EMACS_INT(next)) {
					int advance = down ? (inclusive ? next >= z : next > z)
						: (inclusive ? next <= z : next < z);
					if (advance)
						integers[i] = next;
					predicate = advance;
					goto branch_result;
				}
			}
			/* The addition may have promoted the counter, or a
			   previous assignment may have changed its type. */
			Lisp_Object next = cl_arithmetic(down ? Bcl_sub : Bcl_add,
				cl_integer_read(x, frame[0], i), cl_integer_read(y, frame[0], d));
			PUSH(next);
			GCPRO_STACK;
			Lisp_Object bound = cl_integer_read(z, frame[0], limit);
			int rel = down ? ASE_BINARY_REL_LESSP : ASE_BINARY_REL_GREATERP;
			int stop = inclusive ? ent_binrel(rel, next, bound)
				: ent_binrel2(rel, ASE_BINARY_REL_EQUALP, next, bound);
			if (!stop)
				cl_integer_write(integers, frame, integer_count, i, next);
			TOP = stop ? Qnil : Qt;
			break;
		}
		case Bcl_iinit:
			n = READ_UINT_1;
			elisp_integers = n & 128;
			n &= 127;
			if (integers || n < 1 || n > 15)
				invalid_byte_code_error("invalid integer frame");
			integer_count = n;
			integers = alloca_array(EMACS_INT, n + 1);
			memset(integers, 0, (n + 1) * sizeof(*integers));
			integers[0] = 1;
			break;
		case Bcl_iget:
		case Bcl_iset:
			n = READ_UINT_1;
			if (!n || n > integer_count)
				invalid_byte_code_error("invalid integer slot");
			if (opcode == Bcl_iget) {
				EMACS_INT x = integers[n];
#ifndef BYTE_CODE_METER
				/* Consume a native operand directly when possible.
				   Leave the original PC intact on spill or overflow. */
				if (x != CL_SPILL && program_ptr < end) {
					int op = *program_ptr;
					if (op == Bcl_evenp || op == Bcl_oddp) {
						program_ptr++;
						predicate = (x & 1) == (op == Bcl_oddp);
						goto branch_result;
					}
					if (op == Bcl_mul && stack_ptr > stack_beg && INTP(TOP)) {
						EMACS_INT product;
						if (!__builtin_mul_overflow(XINT(TOP), x, &product) &&
						    NUMBER_FITS_IN_AN_EMACS_INT(product)) {
							program_ptr++;
							/* Fold the final unit adjustment of an
							   affine index only after the product fits. */
							if (program_ptr < end && (*program_ptr == Bcl_inc ||
										  *program_ptr == Bcl_dec))
								product += READ_UINT_1 == Bcl_inc ? 1 : -1;
							TOP = make_integer(product);
							break;
						}
					}
				}
#endif
				PUSH(cl_integer_read(x, frame[0], n));
				goto after_load;
			} else {
				cl_integer_write(integers, frame, integer_count, n, TOP);
				DISCARD(1);
			}
			break;
		case Bcl_iadd:
		case Bcl_isub:
		case Bcl_ilt:
		case Bcl_ige: {
			n = READ_UINT_1;
			int left = n & 15, right = n >> 4;
			if (!left || left > integer_count || right > integer_count)
				invalid_byte_code_error("invalid integer operands");
			EMACS_INT x = integers[left], y = integers[right];
			if (x != CL_SPILL && y != CL_SPILL) {
				if (opcode == Bcl_ilt || opcode == Bcl_ige) {
					predicate = opcode == Bcl_ilt ? x < y : x >= y;
					goto branch_result;
				}
				/* Two fixnums fit in the full signed machine word. */
				EMACS_INT z = opcode == Bcl_iadd ? x + y : x - y;
				if (NUMBER_FITS_IN_AN_EMACS_INT(z)) {
					integers[left] = z;
#ifndef BYTE_CODE_METER
					/* A counter update at the loop latch has no
					   stack result. Poll and branch in this dispatch. */
					if (end - program_ptr >= 2 && *program_ptr == BRgoto) {
						program_ptr++;
#ifdef HAVE_FPFLOAT
						goto short_jump;
#else
						JUMPR;
#endif
					}
#endif
					break;
				}
			}
			Lisp_Object a = cl_integer_read(x, frame[0], left);
			Lisp_Object b = cl_integer_read(y, frame[0], right);
			if (opcode == Bcl_ilt || opcode == Bcl_ige) {
				int yes = opcode == Bcl_ilt ? ent_binrel(ASE_BINARY_REL_LESSP, a, b)
					: ent_binrel2(ASE_BINARY_REL_GREATERP, ASE_BINARY_REL_EQUALP, a, b);
				PUSH(yes ? Qt : Qnil);
			} else {
				Lisp_Object z = elisp_integers
					? ent_binop(opcode == Bcl_iadd ? ASE_BINARY_OP_SUM : ASE_BINARY_OP_DIFF, a, b)
					: cl_arithmetic(opcode == Bcl_iadd ? Bcl_add : Bcl_sub, a, b);
				cl_integer_write(integers, frame, integer_count, left, z);
			}
			break;
		}

#ifdef HAVE_FPFLOAT
		case Bcl_finit:
			if (float_slots || !INTP(TOP) || XINT(TOP) < 1 || XINT(TOP) > 2 * CL_FMASK + 1 || !(XINT(TOP) & CL_FMASK))
				invalid_byte_code_error("invalid float frame");
			elisp_floats = XINT(TOP) > CL_FMASK;
			float_count = XINT(TOP) & CL_FMASK;
			float_slots = alloca_array(struct cl_float_slot, float_count + 1);
			stack_beg[0] = make_vector(float_count + 1, Qnil);
			TOP = Qnil;
			break;
		case Bcl_fcopy: {
			/* Snapshot an arithmetic operand before evaluating a
			   form that may overwrite its location. */
			if (!INTP(TOP) || XINT(TOP) < 1 || XINT(TOP) >= (1 << 12))
				invalid_byte_code_error("invalid float copy");
			n = XINT(TOP);
			int dest = n & CL_FMASK, src = n >> 6;
			if (!dest || dest > float_count || !src || src > float_count)
				invalid_byte_code_error("invalid float copy operand");
			Lisp_Object *cache = XVECTOR_DATA(stack_beg[0]);
			cache[dest] = cache[src];
			if (UNBOUNDP(cache[src]))
				float_slots[dest] = float_slots[src];
			TOP = Qnil;
			break;
		}
		case Bcl_fset:
		case Bcl_fbox: {
			Lisp_Object value = opcode == Bcl_fset ? POP : Qnil;
			if (!INTP(TOP) || XINT(TOP) < 1 || XINT(TOP) > float_count)
				invalid_byte_code_error("invalid float slot");
			n = XINT(TOP);
			if (opcode == Bcl_fset)
				TOP = XVECTOR_DATA(stack_beg[0])[n] = value;
			else
				TOP = cl_box(float_slots, XVECTOR_DATA(stack_beg[0]), n);
			break;
		}
		case Bcl_fadd:
		case Bcl_fsub:
		case Bcl_fmul:
		case Bcl_fdiv: {
			Lisp_Object y = POP;
			Lisp_Object x = POP;
			/* Three six-bit fields, low to high: destination, left, right. */
			if (!INTP(TOP) || XINT(TOP) < 1 || XINT(TOP) >= (1 << 18))
				invalid_byte_code_error("invalid float instruction");
			n = XINT(TOP);
		      float_operands:;
			int dest = n & CL_FMASK, left = (n >> 6) & CL_FMASK, right = n >> 12;
			if (!dest || dest > float_count || left > float_count || right > float_count)
				invalid_byte_code_error("invalid float operand");
			cl_float_binary(elisp_floats, Bcl_add + (opcode - Bcl_fadd), float_slots,
					XVECTOR_DATA(stack_beg[0]), dest, left, right, x, y);
#ifndef BYTE_CODE_METER
			/* A register-only consumer has two nil placeholders in
			   portable bytecode. Skip their dispatch and stack traffic.
			   The previous operands stay rooted across the slow path. */
			if (program_ptr < end && *program_ptr == Bdiscard) {
				program_ptr++;
				if (end - program_ptr >= 4 && program_ptr[0] >= Bconstant &&
				    program_ptr[1] >= Bconstant && program_ptr[2] == Bdup &&
				    program_ptr[3] >= Bcl_fadd && program_ptr[3] <= Bcl_fdiv) {
					Lisp_Object bits = constants_data[program_ptr[0] - Bconstant];
					if (INTP(bits) && XINT(bits) > 0 && XINT(bits) < (1 << 18) &&
					    (XINT(bits) & (CL_FMASK << 6)) && (XINT(bits) >> 12)) {
						n = XINT(bits);
						x = y = Qnil;
						opcode = program_ptr[3];
						program_ptr += 4;
						goto float_operands;
					}
				}
				DISCARD(1);
				break;
			}
#endif
			TOP = Qnil;
			break;
		}
#endif
		case Bcl_inc:
		case Bcl_dec:
			if (INTP(TOP))
				TOP = make_integer(XINT(TOP) + (opcode == Bcl_inc ? 1 : -1));
			else
				TOP = cl_arithmetic(opcode == Bcl_inc ? Bcl_add : Bcl_sub,
						    TOP, make_int(1));
			break;
		case Bcl_evenp:
		case Bcl_oddp:
			if (INTP(TOP))
				TOP = ((XINT(TOP) & 1) == (opcode == Bcl_oddp)) ? Qt : Qnil;
			else
				TOP = opcode == Bcl_evenp ? Fevenp(TOP) : Foddp(TOP);
			break;

		case Bcl_add:
		case Bcl_sub:
		case Bcl_mul:
		case Bcl_div: {
			Lisp_Object b = POP;
			TOP = cl_arithmetic(opcode, TOP, b);
			break;
		}
		case Bcl_num_eq: {
			Lisp_Object b = POP;
			if (INTP(TOP) && INTP(b)) {
				Lisp_Object a = POP;
				predicate = EQ(a, b);
				goto branch_result;
			}
			TOP = call2(Qcl_num_eq, TOP, b);
			break;
		}
		case Bcl_aref: {
			Lisp_Object i = POP;
			TOP = vm_aref(TOP, i, 1);
			break;
		}
		case Bcl_aset: {
			Lisp_Object value = POP;
			Lisp_Object i = POP;
			TOP = vm_aset(TOP, i, value, 1);
			break;
		}

		case Bplus: {
			Lisp_Object arg = POP;
			TOP = INTP(TOP) && INTP(arg) ? make_integer(XINT(TOP) + XINT(arg))
				: ent_binop(ASE_BINARY_OP_SUM, TOP, arg);
			break;
		}
		case Bdiff: {
			Lisp_Object arg = POP;
			TOP = INTP(TOP) && INTP(arg) ? make_integer(XINT(TOP) - XINT(arg))
				: ent_binop(ASE_BINARY_OP_DIFF, TOP, arg);
			break;
		}
		case Bmult: {
			Lisp_Object arg = POP;
			EMACS_INT product;
			if (INTP(TOP) && INTP(arg) &&
			    !__builtin_mul_overflow(XINT(TOP), XINT(arg), &product))
				TOP = make_integer(product);
			else
				TOP = ent_binop(ASE_BINARY_OP_PROD, TOP, arg);
			break;
		}
		case Bquo: {
			Lisp_Object arg = POP;
#ifdef HAVE_FPFLOAT
			/* Both Elisp slash modes divide a float by a fixnum the
			   same way. Only the adjacent arithmetic consumer needs
			   the rounded quotient, so avoid its temporary box. */
			if (FLOATP(TOP) && INTP(arg) && XINT(arg) != 0) {
				fpfloat quotient = XFLOAT_DATA(TOP) / XINT(arg);
#ifndef BYTE_CODE_METER
				if (program_ptr < end && (*program_ptr == Bplus || *program_ptr == Bdiff) &&
				    stack_ptr > stack_beg + 1 && FLOATP(stack_ptr[-1]) && isfinite(quotient)) {
					DISCARD(1);
					fpfloat x = XFLOAT_DATA(TOP);
					TOP = make_float(READ_UINT_1 == Bplus ? x + quotient : x - quotient);
					break;
				}
#endif
				TOP = make_float(quotient);
				break;
			}
#endif
			/* Like Fent_binop_divquo, consult the dynamic binding. */
			TOP = ent_binop(common_lisp_slash ? ASE_BINARY_OP_QUO
					: ASE_BINARY_OP_DIV, TOP, arg);
			break;
		}
		case Bmax: {
			Lisp_Object arg = POP;
			if (!ent_binrel(ASE_BINARY_REL_GREATERP, TOP, arg))
				TOP = arg;
			break;
		}
		case Bmin: {
			Lisp_Object arg = POP;
			if (!ent_binrel(ASE_BINARY_REL_LESSP, TOP, arg))
				TOP = arg;
			break;
		}

		case Bpoint:
			PUSH(make_int(BUF_PT(current_buffer)));
			break;

		case Binsert:
			TOP = Finsert(1, &TOP);
			break;

		case BinsertN:
			n = READ_UINT_1;
			DISCARD(n - 1);
			TOP = Finsert(n, &TOP);
			break;

		case Baref: {
			Lisp_Object arg = POP;
			TOP = vm_aref(TOP, arg, 0);
			break;
		}

		case Bmemq: {
			Lisp_Object arg = POP;
			TOP = Fmemq(TOP, arg);
			break;
		}

		case Bset: {
			Lisp_Object arg = POP;
			TOP = Fset(TOP, arg);
			break;
		}

		case Bequal: {
			Lisp_Object arg = POP;
			TOP = Fequal(TOP, arg);
			break;
		}

		case Bnthcdr: {
			Lisp_Object arg = POP;
			TOP = Fnthcdr(TOP, arg);
			break;
		}

		case Belt: {
			Lisp_Object arg = POP;
			TOP = Felt(TOP, arg);
			break;
		}

		case Bmember: {
			Lisp_Object arg = POP;
			TOP = Fmember(TOP, arg);
			break;
		}

		case Bgoto_char:
			TOP = Fgoto_char(TOP, Qnil);
			break;

		case Bcurrent_buffer: {
			Lisp_Object buffer;
			XSETBUFFER(buffer, current_buffer);
			PUSH(buffer);
			break;
		}

		case Bset_buffer:
			TOP = Fset_buffer(TOP);
			break;

		case Bpoint_max:
			PUSH(make_int(BUF_ZV(current_buffer)));
			break;

		case Bpoint_min:
			PUSH(make_int(BUF_BEGV(current_buffer)));
			break;

		case Bskip_chars_forward: {
			Lisp_Object arg = POP;
			TOP = Fskip_chars_forward(TOP, arg, Qnil);
			break;
		}

		case Bassq: {
			Lisp_Object arg = POP;
			TOP = Fassq(TOP, arg);
			break;
		}

		case Bsetcar: {
			Lisp_Object arg = POP;
			TOP = Fsetcar(TOP, arg);
			break;
		}

		case Bsetcdr: {
			Lisp_Object arg = POP;
			TOP = Fsetcdr(TOP, arg);
			break;
		}

		case Bnreverse:
			TOP = Fnreverse(TOP);
			break;

		case Bcar_safe:
			TOP = CONSP(TOP) ? XCAR(TOP) : Qnil;
			break;

		case Bcdr_safe:
			TOP = CONSP(TOP) ? XCDR(TOP) : Qnil;
			break;

		case Bcl_macro:	{
			Lisp_Object op = TOP;
			Lisp_Object orig_fun, fun;
			Lisp_Object args;

			orig_fun = fun = XCAR(op);
			SXE_SET_UNUSED(orig_fun);

			args = XCDR(op);
			if (SYMBOLP (fun) && !EQ(fun, Qunbound) &&
			    (fun = XSYMBOL(fun)->function, SYMBOLP(fun)))
				fun = indirect_function(fun, 1);
			if (SUBRP(fun) && XSUBR(fun)->max_args == UNEVALLED) {
				Lisp_Object(*subr)(Lisp_Object) =
					(Lisp_Object(*)(Lisp_Object))
					subr_function(XSUBR(fun));
				TOP = subr(args);
			} else {
				fprintf(stderr, "Uh-oh!\nSuicide?\n");
				if (random() & 1) {
					fprintf(stderr, "YESSSSSS!\n");
					abort();
				}
				fprintf(stderr, "tomorrow maybe\n");
			}
			break;
		}
		}
	}
}

/* It makes a worthwhile performance difference (5%) to shunt
   lesser-used opcodes off to a subroutine, to keep the switch in
   execute_optimized_program small.  If you REALLY care about
   performance, you want to keep your heavily executed code away from
   rarely executed code, to minimize cache misses.

   Don't make this function static, since then the compiler might inline it.

   How about __attribute__((noinline)) then? -hrop */
static Lisp_Object*
execute_rare_opcode(Lisp_Object *stack_ptr,
		    const Opbyte *program_ptr, Opcode opcode)
{
	switch ((unsigned int)opcode) {

	case Bsave_excursion:
		record_unwind_protect(save_excursion_restore,
				      save_excursion_save());
		break;

	case Bsave_window_excursion: {
		int count = specpdl_depth();
		record_unwind_protect(save_window_excursion_unwind,
				      Fcurrent_window_configuration
				      (Qnil));
		TOP = Fprogn(TOP);
		unbind_to(count, Qnil);
		break;
	}

	case Bsave_restriction:
		record_unwind_protect(save_restriction_restore,
				      save_restriction_save());
		break;

	case Bcatch: {
		Lisp_Object arg = POP;
		TOP = internal_catch(TOP, Feval, arg, 0);
		break;
	}

	case Bskip_chars_backward: {
		Lisp_Object arg = POP;
		TOP = Fskip_chars_backward(TOP, arg, Qnil);
		break;
	}

	case Bunwind_protect:
		record_unwind_protect(Fprogn, POP);
		break;

	case Bcondition_case: {
		Lisp_Object arg2 = POP;	/* handlers */
		Lisp_Object arg1 = POP;	/* bodyform */
		TOP = condition_case_3(arg1, TOP, arg2);
		break;
	}

	case Bset_marker: {
		Lisp_Object arg2 = POP;
		Lisp_Object arg1 = POP;
		TOP = Fset_marker(TOP, arg1, arg2);
		break;
	}

	case Brem: {
		Lisp_Object arg = POP;
		TOP = ent_binop(ASE_BINARY_OP_REM, TOP, arg);
		break;
	}

	case Bmatch_beginning:
		TOP = Fmatch_beginning(TOP);
		break;

	case Bmatch_end:
		TOP = Fmatch_end(TOP);
		break;

	case Bupcase:
		TOP = Fupcase(TOP, Qnil);
		break;

	case Bdowncase:
		TOP = Fdowncase(TOP, Qnil);
		break;

	case Bfset: {
		Lisp_Object arg = POP;
		TOP = Ffset(TOP, arg);
		break;
	}

	case Bstring_equal: {
		Lisp_Object arg = POP;
		TOP = Fstring_equal(TOP, arg);
		break;
	}

	case Bstring_lessp: {
		Lisp_Object arg = POP;
		TOP = Fstring_lessp(TOP, arg);
		break;
	}

	case Bsubstring: {
		Lisp_Object arg2 = POP;
		Lisp_Object arg1 = POP;
		TOP = Fsubstring(TOP, arg1, arg2);
		break;
	}

	case Bcurrent_column:
		PUSH(make_int(current_column(current_buffer)));
		break;

	case Bchar_after:
		TOP = Fchar_after(TOP, Qnil);
		break;

	case Bindent_to:
		TOP = Findent_to(TOP, Qnil, Qnil);
		break;

	case Bwiden:
		PUSH(Fwiden(Qnil));
		break;

	case Bfollowing_char:
		PUSH(Ffollowing_char(Qnil));
		break;

	case Bpreceding_char:
		PUSH(Fpreceding_char(Qnil));
		break;

	case Beolp:
		PUSH(Feolp(Qnil));
		break;

	case Beobp:
		PUSH(Feobp(Qnil));
		break;

	case Bbolp:
		PUSH(Fbolp(Qnil));
		break;

	case Bbobp:
		PUSH(Fbobp(Qnil));
		break;

	case Bsave_current_buffer:
		record_unwind_protect(save_current_buffer_restore,
				      Fcurrent_buffer());
		break;

	case Binteractive_p:
		PUSH(Finteractive_p());
		break;

	case Bforward_char:
		TOP = Fforward_char(TOP, Qnil);
		break;

	case Bforward_word:
		TOP = Fforward_word(TOP, Qnil);
		break;

	case Bforward_line:
		TOP = Fforward_line(TOP, Qnil);
		break;

	case Bchar_syntax:
		TOP = Fchar_syntax(TOP, Qnil);
		break;

	case Bbuffer_substring: {
		Lisp_Object arg = POP;
		TOP = Fbuffer_substring(TOP, arg, Qnil);
		break;
	}

	case Bdelete_region: {
		Lisp_Object arg = POP;
		TOP = Fdelete_region(TOP, arg, Qnil);
		break;
	}

	case Bnarrow_to_region: {
		Lisp_Object arg = POP;
		TOP = Fnarrow_to_region(TOP, arg, Qnil);
		break;
	}

	case Bend_of_line:
		TOP = Fend_of_line(TOP, Qnil);
		break;

	case Btemp_output_buffer_setup:
		temp_output_buffer_setup(TOP);
		TOP = Vstandard_output;
		break;

	case Btemp_output_buffer_show: {
		Lisp_Object arg = POP;
		temp_output_buffer_show(TOP, Qnil);
		TOP = arg;
		/* GAG ME!! */
		/* pop binding of standard-output */
		unbind_to(specpdl_depth() - 1, Qnil);
		break;
	}


	case Bold_eq: {
		Lisp_Object arg = POP;
		TOP = HACKEQ_UNSAFE(TOP, arg) ? Qt : Qnil;
		break;
	}

	case Bold_memq: {
		Lisp_Object arg = POP;
		TOP = Fold_memq(TOP, arg);
		break;
	}

	case Bold_equal: {
		Lisp_Object arg = POP;
		TOP = Fold_equal(TOP, arg);
		break;
	}

	case Bold_member: {
		Lisp_Object arg = POP;
		TOP = Fold_member(TOP, arg);
		break;
	}

	case Bold_assq: {
		Lisp_Object arg = POP;
		TOP = Fold_assq(TOP, arg);
		break;
	}

	default:
		abort();
		break;
	}
	return stack_ptr;
}


static void invalid_byte_code_error(char *error_message, ...)
{
	Lisp_Object obj;
	va_list args;
	int maxsz = strlen(error_message) + 128;
	char *buf = alloca_array(char, maxsz);

	int sz=snprintf(buf, maxsz, "%s", error_message);
	assert(sz>=0 && sz<maxsz);
	va_start(args, error_message);
	obj = emacs_doprnt_string_va((const Bufbyte *)GETTEXT(buf), Qnil, -1,
				     args);
	va_end(args);

	signal_error(Qinvalid_byte_code, list1(obj));
}

/* Check for valid opcodes.  Change this when adding new opcodes.  */
static void check_opcode(Opcode opcode)
{
	if ((opcode < Bcl_iinit) ||
#ifndef HAVE_FPFLOAT
	    (opcode >= Bcl_finit && opcode <= Bcl_fcopy) ||
#endif
	    (opcode > BLAST_BEFORE_THREE_O_O && opcode < Bconstant))
		invalid_byte_code_error
		    ("invalid opcode %d in instruction stream", opcode);
}

/* Check that IDX is a valid offset into the `constants' vector */
static void check_constants_index(int idx, Lisp_Object constants)
{
	if (idx < 0 || idx >= XVECTOR_LENGTH(constants))
		invalid_byte_code_error
		    ("reference %d to constants array out of range 0, %d",
		     idx, XVECTOR_LENGTH(constants) - 1);
}

/* Get next character from Lisp instructions string. */
#define READ_INSTRUCTION_CHAR(lvalue) do {		\
  (lvalue) = charptr_emchar (ptr);			\
  INC_CHARPTR (ptr);					\
  *icounts_ptr++ = program_ptr - program;		\
  if (lvalue > UCHAR_MAX)				\
    invalid_byte_code_error				\
      ("Invalid character %c in byte code string");	\
} while (0)

/* Get opcode from Lisp instructions string. */
#define READ_OPCODE do {		\
  unsigned int c;			\
  READ_INSTRUCTION_CHAR (c);		\
  opcode = (Opcode) c;			\
} while (0)

/* Get next operand, a uint8, from Lisp instructions string. */
#define READ_OPERAND_1 do {		\
  READ_INSTRUCTION_CHAR (arg);		\
  argsize = 1;				\
} while (0)

/* Get next operand, a uint16, from Lisp instructions string. */
#define READ_OPERAND_2 do {		\
  unsigned int arg1, arg2;		\
  READ_INSTRUCTION_CHAR (arg1);		\
  READ_INSTRUCTION_CHAR (arg2);		\
  arg = arg1 + (arg2 << 8);		\
  argsize = 2;				\
} while (0)

/* Write 1 byte to PTR, incrementing PTR */
#define WRITE_INT8(value, ptr) do {	\
  *((ptr)++) = (value);			\
} while (0)

/* Write 2 bytes to PTR, incrementing PTR */
#define WRITE_INT16(value, ptr) do {			\
  WRITE_INT8 (((unsigned) (value)) & 0x00ff, (ptr));	\
  WRITE_INT8 (((unsigned) (value)) >> 8    , (ptr));	\
} while (0)

/* We've changed our minds about the opcode we've already written. */
#define REWRITE_OPCODE(new_opcode) ((void) (program_ptr[-1] = new_opcode))

/* Encode an op arg within the opcode, or as a 1 or 2-byte operand. */
#define WRITE_NARGS(base_opcode) do {		\
  if (arg <= 5)					\
    {						\
      REWRITE_OPCODE (base_opcode + arg);	\
    }						\
  else if (arg <= UCHAR_MAX)			\
    {						\
      REWRITE_OPCODE (base_opcode + 6);		\
      WRITE_INT8 (arg, program_ptr);		\
    }						\
  else						\
    {						\
      REWRITE_OPCODE (base_opcode + 7);		\
      WRITE_INT16 (arg, program_ptr);		\
    }						\
} while (0)

/* Encode a constants reference within the opcode, or as a 2-byte operand. */
#define WRITE_CONSTANT do {			\
  check_constants_index(arg, constants);	\
  if (arg <= UCHAR_MAX - Bconstant)		\
    {						\
      REWRITE_OPCODE (Bconstant + arg);		\
    }						\
  else						\
    {						\
      REWRITE_OPCODE (Bconstant2);		\
      WRITE_INT16 (arg, program_ptr);		\
    }						\
} while (0)

#define WRITE_OPCODE WRITE_INT8 (opcode, program_ptr)

/* Compile byte code instructions into free space provided by caller, with
   size >= (2 * string_char_length (instructions) + 1) * sizeof (Opbyte).
   Returns length of compiled code. */
static void optimize_byte_code(
	/* in */
	Lisp_Object instructions,
	Lisp_Object constants,
	/* out */
	Opbyte * const program,
	int *const program_length,
	int *const varbind_count, int *const required_args, int *can_reenter)
{
	size_t instructions_length = XSTRING_LENGTH(instructions);
	size_t comfy_size = 2 * instructions_length;

	int *const icounts = alloca_array(int, comfy_size);
	int *icounts_ptr = icounts;

	/* We maintain a table of jumps in the source code. */
	struct jump {
		int from;
		int to;
	};
	struct jump *const jumps = alloca_array(struct jump, comfy_size);
	struct jump *jumps_ptr = jumps;

	Opbyte *program_ptr = program;

	/* const means constant! */
	Bufbyte *ptr = XSTRING_DATA(instructions);
	const Bufbyte *const end = ptr + instructions_length;

	*varbind_count = 0;
	*required_args = 0;
	*can_reenter = 0;

	while (ptr < end) {
		Opcode opcode;
		int arg;
		int argsize = 0;
		READ_OPCODE;
		WRITE_OPCODE;
		/* Call sites and target eligibility are independent. An outer
		   frame may own slots. A nested frame cannot overwrite them. */
		if (opcode == Bcl_iinit || opcode == Bcl_finit || opcode == Bunbind_all)
			*can_reenter |= 2;
		if (opcode >= Bcall && opcode <= Bcall + 5)
			*can_reenter |= 1;

		switch ((unsigned int)opcode) {
			Lisp_Object val;

		case Bvarref + 7:
			READ_OPERAND_2;
			goto do_varref;
		case Bvarref + 6:
			READ_OPERAND_1;
			goto do_varref;
		case Bvarref:
		case Bvarref + 1:
		case Bvarref + 2:
		case Bvarref + 3:
		case Bvarref + 4:
		case Bvarref + 5:
			arg = opcode - Bvarref;
		      do_varref:
			check_constants_index(arg, constants);
			val = XVECTOR_DATA(constants)[arg];
			if (!SYMBOLP(val))
				invalid_byte_code_error
				    ("variable reference to non-symbol %S",
				     val);
			if (EQ(val, Qnil) || EQ(val, Qt)
			    || (SYMBOL_IS_KEYWORD(val)))
				invalid_byte_code_error
				    ("variable reference to constant symbol %s",
				     string_data(XSYMBOL(val)->name));
			WRITE_NARGS(Bvarref);
			break;

		case Bvarset + 7:
			READ_OPERAND_2;
			goto do_varset;
		case Bvarset + 6:
			READ_OPERAND_1;
			goto do_varset;
		case Bvarset:
		case Bvarset + 1:
		case Bvarset + 2:
		case Bvarset + 3:
		case Bvarset + 4:
		case Bvarset + 5:
			arg = opcode - Bvarset;
		      do_varset:
			check_constants_index(arg, constants);
			val = XVECTOR_DATA(constants)[arg];
			if (!SYMBOLP(val))
				invalid_byte_code_error
				    ("attempt to set non-symbol %S", val);
			if (EQ(val, Qnil) || EQ(val, Qt))
				invalid_byte_code_error
				    ("attempt to set constant symbol %s",
				     string_data(XSYMBOL(val)->name));
			/* Ignore assignments to keywords by converting to Bdiscard.
			   For backward compatibility only - we'd like to make this an error.  */
			if (SYMBOL_IS_KEYWORD(val))
				REWRITE_OPCODE(Bdiscard);
			else
				WRITE_NARGS(Bvarset);
			break;

		case Bvarbind + 7:
			READ_OPERAND_2;
			goto do_varbind;
		case Bvarbind + 6:
			READ_OPERAND_1;
			goto do_varbind;
		case Bvarbind:
		case Bvarbind + 1:
		case Bvarbind + 2:
		case Bvarbind + 3:
		case Bvarbind + 4:
		case Bvarbind + 5:
			arg = opcode - Bvarbind;
		      do_varbind:
			(*varbind_count)++;
			check_constants_index(arg, constants);
			val = XVECTOR_DATA(constants)[arg];
			if (!SYMBOLP(val))
				invalid_byte_code_error
				    ("attempt to let-bind non-symbol %S", val);
			if (EQ(val, Qnil) || EQ(val, Qt)
			    || (SYMBOL_IS_KEYWORD(val)))
				invalid_byte_code_error
				    ("attempt to let-bind constant symbol %s",
				     string_data(XSYMBOL(val)->name));
			WRITE_NARGS(Bvarbind);
			break;

		case Bcall + 7:
			READ_OPERAND_2;
			goto do_call;
		case Bcall + 6:
			READ_OPERAND_1;
			goto do_call;
		case Bcall:
		case Bcall + 1:
		case Bcall + 2:
		case Bcall + 3:
		case Bcall + 4:
		case Bcall + 5:
			arg = opcode - Bcall;
		      do_call:
			WRITE_NARGS(Bcall);
			break;

		case Bunbind + 7:
			READ_OPERAND_2;
			goto do_unbind;
		case Bunbind + 6:
			READ_OPERAND_1;
			goto do_unbind;
		case Bunbind:
		case Bunbind + 1:
		case Bunbind + 2:
		case Bunbind + 3:
		case Bunbind + 4:
		case Bunbind + 5:
			arg = opcode - Bunbind;
		      do_unbind:
			WRITE_NARGS(Bunbind);
			break;

		case Bgoto:
		case Bgotoifnil:
		case Bgotoifnonnil:
		case Bgotoifnilelsepop:
		case Bgotoifnonnilelsepop:
			READ_OPERAND_2;
			/* Make program_ptr-relative */
			arg += icounts - (icounts_ptr - argsize);
			goto do_jump;

		case BRgoto:
		case BRgotoifnil:
		case BRgotoifnonnil:
		case BRgotoifnilelsepop:
		case BRgotoifnonnilelsepop:
			READ_OPERAND_1;
			/* Make program_ptr-relative */
			arg -= 127;
		      do_jump:
			/* Record program-relative goto addresses in `jumps' table */
			jumps_ptr->from = icounts_ptr - icounts - argsize;
			jumps_ptr->to = jumps_ptr->from + arg;
			jumps_ptr++;
			if (arg >= -1 && arg <= argsize)
				invalid_byte_code_error
				    ("goto instruction is its own target");
			if (arg <= SCHAR_MIN || arg > SCHAR_MAX) {
				if (argsize == 1)
					REWRITE_OPCODE(opcode + Bgoto - BRgoto);
				WRITE_INT16(arg, program_ptr);
			} else {
				if (argsize == 2)
					REWRITE_OPCODE(opcode + BRgoto - Bgoto);
				WRITE_INT8(arg, program_ptr);
			}
			break;

		case Bconstant2:
			READ_OPERAND_2;
			WRITE_CONSTANT;
			break;

		case Bcl_arg:
			READ_OPERAND_1;
			if (*required_args <= arg)
				*required_args = arg + 1;
			WRITE_INT8(arg, program_ptr);
			break;
		case Bcl_istep:
			READ_OPERAND_2;
			WRITE_INT16(arg, program_ptr);
			break;
		case Bcl_iinit:
		case Bcl_iget:
		case Bcl_iset:
		case Bcl_iadd:
		case Bcl_isub:
		case Bcl_ilt:
		case Bcl_ige:
		case BlistN:
		case BconcatN:
		case BinsertN:
			READ_OPERAND_1;
			WRITE_INT8(arg, program_ptr);
			break;

		default:
			if (opcode < Bconstant)
				check_opcode(opcode);
			else {
				arg = opcode - Bconstant;
				WRITE_CONSTANT;
			}
			break;
		}
	}

	/* Fix up jumps table to refer to NEW offsets. */
	for (struct jump *j = jumps; j < jumps_ptr; j++) {
#ifdef ERROR_CHECK_BYTE_CODE
		assert(j->from < icounts_ptr - icounts);
		assert(j->to < icounts_ptr - icounts);
#endif
		j->from = icounts[j->from];
		j->to = icounts[j->to];
#ifdef ERROR_CHECK_BYTE_CODE
		assert(j->from < program_ptr - program);
		assert(j->to < program_ptr - program);
		check_opcode((Opcode) (program[j->from - 1]));
#endif
		check_opcode((Opcode) (program[j->to]));
	}

	/* Fixup jumps in byte-code until no more fixups needed */
	for (bool more_fixups_needed = true; more_fixups_needed; ) {
		struct jump *j;

		/* assume we don't need more hiccups */
		more_fixups_needed = false;
		for (j = jumps; j < jumps_ptr; j++) {
			int from = j->from;
			int to = j->to;
			int jump = to - from;
			Opbyte *p = program + from;
			Opcode opcode = (Opcode)p[-1];

			if (!more_fixups_needed) {
				check_opcode((Opcode) p[jump]);
			}
			assert(to >= 0 && program + to < program_ptr);

			switch ((unsigned int)opcode) {
			case Bgoto:
			case Bgotoifnil:
			case Bgotoifnonnil:
			case Bgotoifnilelsepop:
			case Bgotoifnonnilelsepop:
				WRITE_INT16(jump, p);
				break;

			case BRgoto:
			case BRgotoifnil:
			case BRgotoifnonnil:
			case BRgotoifnilelsepop:
			case BRgotoifnonnilelsepop:
				if (jump > SCHAR_MIN && jump <= SCHAR_MAX) {
					WRITE_INT8(jump, p);
				} else {
					/* barf */
					struct jump *jj;

					for (jj = jumps; jj < jumps_ptr; jj++) {
						assert(jj->from <
						       program_ptr - program);
						assert(jj->to <
						       program_ptr - program);
						if (jj->from > from) {
							jj->from++;
						}
						if (jj->to > from) {
							jj->to++;
						}
					}
					p[-1] += Bgoto - BRgoto;
					more_fixups_needed = true;
					memmove(p + 1, p, program_ptr++ - p);
					WRITE_INT16(jump, p);
				}
				break;

			default:
				abort();
				break;
			}
		}
	}

	/* *program_ptr++ = 0; */
	*program_length = program_ptr - program;
}

/* Optimize the byte code and store the optimized program, only
   understood by bytecode.c, in an opaque object in the
   instructions slot of the Compiled_Function object. */
void optimize_compiled_function(Lisp_Object compiled_function)
{
	Lisp_Compiled_Function *f = XCOMPILED_FUNCTION(compiled_function);
	int program_length;
	int varbind_count;
	Opbyte *program;

	/* If we have not actually read the bytecode string
	   and constants vector yet, fetch them from the file.  */
	if (CONSP(f->instructions))
		Ffetch_bytecode(compiled_function);

	if (STRINGP(f->instructions)) {
		/* XSTRING_LENGTH() is more efficient than XSTRING_CHAR_LENGTH(),
		   which would be slightly more `proper' */
		program =
		    alloca_array(Opbyte,
				 1 + 2 * XSTRING_LENGTH(f->instructions));
		int reentry, required, arity = XINT(Flength(f->arglist));
		optimize_byte_code(f->instructions, f->constants, program,
				   &program_length, &varbind_count, &required, &reentry);
		/* A direct read marks a fixed-arity body whose private
		   parameters have no dynamic bindings. Validate once here. */
		if (required && (required > arity || arity > UCHAR_MAX ||
				 !NILP(Fmemq(Qand_rest, f->arglist)) ||
				 !NILP(Fmemq(Qand_optional, f->arglist))))
			invalid_byte_code_error("invalid argument frame");
		f->flags.frame_arity = required ? arity : 0;
		f->specpdl_depth = (required ? 0 : arity) + varbind_count;
		f->flags.small_calls = (reentry & 1) != 0;
		int public_args = required ? arity - 2 : arity;
		if (!(reentry & 2) && !varbind_count && f->stack_depth <= 32 &&
		    public_args >= 0 && public_args <= 5 &&
		    NILP(Fmemq(Qand_optional, f->arglist)) &&
		    NILP(Fmemq(Qand_rest, f->arglist)))
			f->flags.simple_arity = public_args + 1;
		else
			f->flags.simple_arity = 0;
		f->instructions =
		    make_opaque(program, program_length * sizeof(Opbyte));
	}

	assert(OPAQUEP(f->instructions));
}

/************************************************************************/
/*		The compiled-function object type			*/
/************************************************************************/
static void
print_compiled_function(Lisp_Object obj, Lisp_Object printcharfun,
			int escapeflag)
{
	/* This function can GC */
	Lisp_Compiled_Function *f = XCOMPILED_FUNCTION(obj);	/* GC doesn't relocate */
	int docp = f->flags.documentationp;
	int intp = f->flags.interactivep;
	struct gcpro gcpro1, gcpro2;
	GCPRO2(obj, printcharfun);

	write_c_string(print_readably ? "#[" : "#<compiled-function ",
		       printcharfun);
#ifdef COMPILED_FUNCTION_ANNOTATION_HACK
	if (!print_readably) {
		Lisp_Object ann = compiled_function_annotation(f);
		if (!NILP(ann)) {
			write_c_string("(from ", printcharfun);
			print_internal(ann, printcharfun, 1);
			write_c_string(") ", printcharfun);
		}
	}
#endif				/* COMPILED_FUNCTION_ANNOTATION_HACK */
	/* COMPILED_ARGLIST = 0 */
	print_internal(compiled_function_arglist(f), printcharfun, escapeflag);

	/* COMPILED_INSTRUCTIONS = 1 */
	write_c_string(" ", printcharfun);
	{
		struct gcpro ngcpro1;
		Lisp_Object instructions = compiled_function_instructions(f);
		NGCPRO1(instructions);
		if (STRINGP(instructions) && !print_readably) {
			/* We don't usually want to see that junk in the bytecode. */
			write_fmt_str(printcharfun, "\"...(%ld)\"",
				      (long)XSTRING_CHAR_LENGTH(instructions));
		} else
			print_internal(instructions, printcharfun, escapeflag);
		NUNGCPRO;
	}

	/* COMPILED_CONSTANTS = 2 */
	write_c_string(" ", printcharfun);
	print_internal(compiled_function_constants(f), printcharfun,
		       escapeflag);

	/* COMPILED_STACK_DEPTH = 3 */
	write_fmt_str(printcharfun, " %d", compiled_function_stack_depth(f));

	/* COMPILED_DOC_STRING = 4 */
	if (docp || intp) {
		write_c_string(" ", printcharfun);
		print_internal(compiled_function_documentation(f), printcharfun,
			       escapeflag);
	}

	/* COMPILED_INTERACTIVE = 5 */
	if (intp) {
		write_c_string(" ", printcharfun);
		print_internal(compiled_function_interactive(f), printcharfun,
			       escapeflag);
	}

	UNGCPRO;
	write_c_string(print_readably ? "]" : ">", printcharfun);
}

static Lisp_Object mark_compiled_function(Lisp_Object obj)
{
	Lisp_Compiled_Function *f = XCOMPILED_FUNCTION(obj);

	mark_object(f->instructions);
	mark_object(f->arglist);
	mark_object(f->doc_and_interactive);
#ifdef COMPILED_FUNCTION_ANNOTATION_HACK
	mark_object(f->annotated);
#endif
	/* tail-recurse on constants */
	return f->constants;
}

static int
compiled_function_equal(Lisp_Object obj1, Lisp_Object obj2, int depth)
{
	Lisp_Compiled_Function *f1 = XCOMPILED_FUNCTION(obj1);
	Lisp_Compiled_Function *f2 = XCOMPILED_FUNCTION(obj2);
	return (f1->flags.documentationp == f2->flags.documentationp && f1->flags.interactivep == f2->flags.interactivep && f1->flags.domainp == f2->flags.domainp &&	/* I18N3 */
		internal_equal(compiled_function_instructions(f1),
			       compiled_function_instructions(f2), depth + 1) &&
		internal_equal(f1->constants, f2->constants, depth + 1) &&
		internal_equal(f1->arglist, f2->arglist, depth + 1) &&
		internal_equal(f1->doc_and_interactive,
			       f2->doc_and_interactive, depth + 1));
}

static unsigned long compiled_function_hash(Lisp_Object obj, int depth)
{
	Lisp_Compiled_Function *f = XCOMPILED_FUNCTION(obj);
	return HASH3((f->flags.documentationp << 2) +
		     (f->flags.interactivep << 1) +
		     f->flags.domainp,
		     internal_hash(f->instructions, depth + 1),
		     internal_hash(f->constants, depth + 1));
}

static const struct lrecord_description compiled_function_description[] = {
	{XD_LISP_OBJECT, offsetof(Lisp_Compiled_Function, instructions)},
	{XD_LISP_OBJECT, offsetof(Lisp_Compiled_Function, constants)},
	{XD_LISP_OBJECT, offsetof(Lisp_Compiled_Function, arglist)},
	{XD_LISP_OBJECT, offsetof(Lisp_Compiled_Function, doc_and_interactive)},
#ifdef COMPILED_FUNCTION_ANNOTATION_HACK
	{XD_LISP_OBJECT, offsetof(Lisp_Compiled_Function, annotated)},
#endif
	{XD_END}
};

DEFINE_BASIC_LRECORD_IMPLEMENTATION("compiled-function", compiled_function,
				    mark_compiled_function,
				    print_compiled_function, 0,
				    compiled_function_equal,
				    compiled_function_hash,
				    compiled_function_description,
				    Lisp_Compiled_Function);

DEFUN("compiled-function-p", Fcompiled_function_p, 1, 1, 0,	/*
Return t if OBJECT is a byte-compiled function object.
*/
      (object))
{
	return COMPILED_FUNCTIONP(object) ? Qt : Qnil;
}

/************************************************************************/
/*		compiled-function object accessor functions		*/
/************************************************************************/

Lisp_Object compiled_function_arglist(Lisp_Compiled_Function * f)
{
	return f->arglist;
}

Lisp_Object compiled_function_instructions(Lisp_Compiled_Function * f)
{
	if (!OPAQUEP(f->instructions))
		return f->instructions;

	{
		/* Invert action performed by optimize_byte_code() */
		Lisp_Opaque *opaque = XOPAQUE(f->instructions);

		Bufbyte *const buffer =
		    alloca_array(Bufbyte, OPAQUE_SIZE(opaque) * MAX_EMCHAR_LEN);
		Bufbyte *bp = buffer;

		const Opbyte *const program =
		    (const Opbyte *)OPAQUE_DATA(opaque);
		const Opbyte *program_ptr = program;
		const Opbyte *const program_end =
		    program_ptr + OPAQUE_SIZE(opaque);

		while (program_ptr < program_end) {
			Opcode opcode = (Opcode) READ_UINT_1;
			bp += set_charptr_emchar(bp, opcode);

			switch ((unsigned int)opcode) {
			case Bvarref + 7:
			case Bvarset + 7:
			case Bvarbind + 7:
			case Bcall + 7:
			case Bunbind + 7:
			case Bcl_istep:
			case Bconstant2:
				bp += set_charptr_emchar(bp, READ_UINT_1);
				bp += set_charptr_emchar(bp, READ_UINT_1);
				break;

			case Bvarref + 6:
			case Bvarset + 6:
			case Bvarbind + 6:
			case Bcall + 6:
			case Bunbind + 6:
			case Bcl_arg:
			case Bcl_iinit:
			case Bcl_iget:
			case Bcl_iset:
			case Bcl_iadd:
			case Bcl_isub:
			case Bcl_ilt:
			case Bcl_ige:
			case BlistN:
			case BconcatN:
			case BinsertN:
				bp += set_charptr_emchar(bp, READ_UINT_1);
				break;

			case Bgoto:
			case Bgotoifnil:
			case Bgotoifnonnil:
			case Bgotoifnilelsepop:
			case Bgotoifnonnilelsepop:
				{
					int jump = READ_INT_2;
					Opbyte buf2[2];
					Opbyte *buf2p = buf2;
					/* Convert back to program-relative address */
					WRITE_INT16(jump +
						    (program_ptr - 2 - program),
						    buf2p);
					bp += set_charptr_emchar(bp, buf2[0]);
					bp += set_charptr_emchar(bp, buf2[1]);
					break;
				}

			case BRgoto:
			case BRgotoifnil:
			case BRgotoifnonnil:
			case BRgotoifnilelsepop:
			case BRgotoifnonnilelsepop:
				bp += set_charptr_emchar(bp, READ_INT_1 + 127);
				break;

			default:
				break;
			}
		}
		return make_string(buffer, bp - buffer);
	}
}

Lisp_Object compiled_function_constants(Lisp_Compiled_Function * f)
{
	return f->constants;
}

int compiled_function_stack_depth(Lisp_Compiled_Function * f)
{
	return f->stack_depth;
}

/* The compiled_function->doc_and_interactive slot uses the minimal
   number of conses, based on compiled_function->flags; it may take
   any of the following forms:

	doc
	interactive
	domain
	(doc . interactive)
	(doc . domain)
	(interactive . domain)
	(doc . (interactive . domain))
 */

/* Caller must check flags.interactivep first */
Lisp_Object compiled_function_interactive(Lisp_Compiled_Function * f)
{
	assert(f->flags.interactivep);
	if (f->flags.documentationp && f->flags.domainp)
		return XCAR(XCDR(f->doc_and_interactive));
	else if (f->flags.documentationp)
		return XCDR(f->doc_and_interactive);
	else if (f->flags.domainp)
		return XCAR(f->doc_and_interactive);
	else
		return f->doc_and_interactive;
}

/* Caller need not check flags.documentationp first */
Lisp_Object compiled_function_documentation(Lisp_Compiled_Function * f)
{
	if (!f->flags.documentationp)
		return Qnil;
	else if (f->flags.interactivep && f->flags.domainp)
		return XCAR(f->doc_and_interactive);
	else if (f->flags.interactivep)
		return XCAR(f->doc_and_interactive);
	else if (f->flags.domainp)
		return XCAR(f->doc_and_interactive);
	else
		return f->doc_and_interactive;
}

/* Caller need not check flags.domainp first */
Lisp_Object compiled_function_domain(Lisp_Compiled_Function * f)
{
	if (!f->flags.domainp)
		return Qnil;
	else if (f->flags.documentationp && f->flags.interactivep)
		return XCDR(XCDR(f->doc_and_interactive));
	else if (f->flags.documentationp)
		return XCDR(f->doc_and_interactive);
	else if (f->flags.interactivep)
		return XCDR(f->doc_and_interactive);
	else
		return f->doc_and_interactive;
}

#ifdef COMPILED_FUNCTION_ANNOTATION_HACK

Lisp_Object compiled_function_annotation(Lisp_Compiled_Function * f)
{
	return f->annotated;
}

#endif

/* used only by Snarf-documentation; there must be doc already. */
void
set_compiled_function_documentation(Lisp_Compiled_Function * f,
				    Lisp_Object new_doc)
{
	assert(f->flags.documentationp);
	assert(INTP(new_doc) || STRINGP(new_doc));

	if (f->flags.interactivep && f->flags.domainp)
		XCAR(f->doc_and_interactive) = new_doc;
	else if (f->flags.interactivep)
		XCAR(f->doc_and_interactive) = new_doc;
	else if (f->flags.domainp)
		XCAR(f->doc_and_interactive) = new_doc;
	else
		f->doc_and_interactive = new_doc;
}

DEFUN("compiled-function-arglist", Fcompiled_function_arglist, 1, 1, 0,	/*
Return the argument list of the compiled-function object FUNCTION.
*/
      (function))
{
	CHECK_COMPILED_FUNCTION(function);
	return compiled_function_arglist(XCOMPILED_FUNCTION(function));
}

DEFUN("compiled-function-instructions", Fcompiled_function_instructions, 1, 1, 0,	/*
Return the byte-opcode string of the compiled-function object FUNCTION.
*/
      (function))
{
	CHECK_COMPILED_FUNCTION(function);
	return compiled_function_instructions(XCOMPILED_FUNCTION(function));
}

DEFUN("compiled-function-constants", Fcompiled_function_constants, 1, 1, 0,	/*
Return the constants vector of the compiled-function object FUNCTION.
*/
      (function))
{
	CHECK_COMPILED_FUNCTION(function);
	return compiled_function_constants(XCOMPILED_FUNCTION(function));
}

DEFUN("compiled-function-stack-depth", Fcompiled_function_stack_depth, 1, 1, 0,	/*
Return the maximum stack depth of the compiled-function object FUNCTION.
*/
      (function))
{
	CHECK_COMPILED_FUNCTION(function);
	return
	    make_int(compiled_function_stack_depth
		     (XCOMPILED_FUNCTION(function)));
}

DEFUN("compiled-function-doc-string", Fcompiled_function_doc_string, 1, 1, 0,	/*
Return the doc string of the compiled-function object FUNCTION, if available.
Functions that had their doc strings snarfed into the DOC file will have
an integer returned instead of a string.
*/
      (function))
{
	CHECK_COMPILED_FUNCTION(function);
	return compiled_function_documentation(XCOMPILED_FUNCTION(function));
}

DEFUN("compiled-function-interactive", Fcompiled_function_interactive, 1, 1, 0,	/*
Return the interactive spec of the compiled-function object FUNCTION, or nil.
If non-nil, the return value will be a list whose first element is
`interactive' and whose second element is the interactive spec.
*/
      (function))
{
	CHECK_COMPILED_FUNCTION(function);
	return XCOMPILED_FUNCTION(function)->flags.interactivep
	    ? list2(Qinteractive,
		    compiled_function_interactive(XCOMPILED_FUNCTION(function)))
	    : Qnil;
}

#ifdef COMPILED_FUNCTION_ANNOTATION_HACK

/* Remove the `xx' if you wish to restore this feature */
xxDEFUN("compiled-function-annotation", Fcompiled_function_annotation, 1, 1, 0,	/*
Return the annotation of the compiled-function object FUNCTION, or nil.
The annotation is a piece of information indicating where this
compiled-function object came from.  Generally this will be
a symbol naming a function; or a string naming a file, if the
compiled-function object was not defined in a function; or nil,
if the compiled-function object was not created as a result of
a `load'.
										 */
	(function)) {
	CHECK_COMPILED_FUNCTION(function);
	return compiled_function_annotation(XCOMPILED_FUNCTION(function));
}

#endif				/* COMPILED_FUNCTION_ANNOTATION_HACK */

DEFUN("compiled-function-domain", Fcompiled_function_domain, 1, 1, 0,	/*
Return the domain of the compiled-function object FUNCTION, or nil.
This is only meaningful if I18N3 was enabled when emacs was compiled.
*/
      (function))
{
	CHECK_COMPILED_FUNCTION(function);
	return XCOMPILED_FUNCTION(function)->flags.domainp
	    ? compiled_function_domain(XCOMPILED_FUNCTION(function))
	    : Qnil;
}

/* Link a freshly read unit after Lisp has resolved package names, SETF
   names and literal labels. Do not walk the replacements: a label may
   already denote a live instance with a circular object graph. */
static Lisp_Object
link_constant(Lisp_Object value, Lisp_Object links, Lisp_Object seen,
	      Lisp_Object *pending)
{
	Lisp_Object result;
	if (SYMBOLP(value))
		return NILP(value) ? value : Fgethash(value, links, value);
	if (!CONSP(value) && !VECTORP(value) && !COMPILED_FUNCTIONP(value))
		return value;
	result = Fgethash(value, seen, Qnil);
	if (!NILP(result))
		return result;

	if (COMPILED_FUNCTIONP(value)) {
		Lisp_Compiled_Function *fn = XCOMPILED_FUNCTION(value);
		Lisp_Object args[6] = {Qnil, Qnil, Qnil, Qnil, Qnil, Qnil}, tail;
		struct gcpro gcpro1;
		/* Keep the ordinary bytecode constructor's argument validation.
		   A NIL interactive spec differs from an omitted spec. */
		args[0] = Fcopy_sequence(fn->arglist);
		GCPROn(args, 6);
		for (tail = args[0]; CONSP(tail); tail = XCDR(tail))
			XCAR(tail) = Fgethash(XCAR(tail), links, XCAR(tail));
		args[1] = compiled_function_instructions(fn);
		args[2] = link_constant(fn->constants, links, seen, pending);
		args[3] = make_int(fn->stack_depth);
		args[4] = compiled_function_documentation(fn);
		if (fn->flags.interactivep) args[5] = compiled_function_interactive(fn);
		result = Fmake_byte_code(fn->flags.interactivep ? 6 : 5, args);
		UNGCPRO;
	} else {
		/* Allocate the shell before following either edge. Both
		   sharing and cycles then use the same identity table. */
		*pending = Fcons(value, *pending);
		result = CONSP(value) ? Fcons(Qnil, Qnil)
			: make_vector(XVECTOR_LENGTH(value), Qnil);
	}
	Fputhash(value, result, seen);
	return result;
}

DEFUN("sxcl--relocate-code", Fsxcl_relocate_code, 2, 2, 0, /*
Copy a compiled UNIT, replacing its named constants from LINKS.
Use an explicit work list for arbitrarily long lists and nested vectors.
*/
      (unit, links))
{
	Lisp_Object seen, pending = Qnil, result;
	struct gcpro gcpro1, gcpro2;
	CHECK_HASH_TABLE(links);
	seen = make_lisp_hash_table(32, HASH_TABLE_NON_WEAK, HASH_TABLE_EQ);
	GCPRO2(seen, pending);
	result = link_constant(unit, links, seen, &pending);
	while (CONSP(pending)) {
		Lisp_Object src = XCAR(pending);
		Lisp_Object dst = Fgethash(src, seen, Qnil);
		pending = XCDR(pending);
		if (CONSP(src)) {
			XCAR(dst) = link_constant(XCAR(src), links, seen, &pending);
			XCDR(dst) = link_constant(XCDR(src), links, seen, &pending);
		} else {
			for (EMACS_INT i = 0; i < XVECTOR_LENGTH(src); ++i)
				XVECTOR_DATA(dst)[i] = link_constant(XVECTOR_DATA(src)[i],
								    links, seen, &pending);
		}
	}
	RETURN_UNGCPRO(result);
}

DEFUN("fetch-bytecode", Ffetch_bytecode, 1, 1, 0,	/*
If the byte code for compiled function FUNCTION is lazy-loaded, fetch it now.
*/
      (function))
{
	Lisp_Compiled_Function *f;
	CHECK_COMPILED_FUNCTION(function);
	f = XCOMPILED_FUNCTION(function);

	if (OPAQUEP(f->instructions) || STRINGP(f->instructions))
		return function;

	if (CONSP(f->instructions)) {
		Lisp_Object tem = read_doc_string(f->instructions);
		if (!CONSP(tem))
			signal_simple_error("Invalid lazy-loaded byte code",
					    tem);
		/* v18 or v19 bytecode file.  Need to Ebolify. */
		if (f->flags.ebolified && VECTORP(XCDR(tem)))
			ebolify_bytecode_constants(XCDR(tem));
		f->instructions = XCAR(tem);
		f->constants = XCDR(tem);
		return function;
	}
	abort();
	return Qnil;		/* not reached */
}

DEFUN("optimize-compiled-function", Foptimize_compiled_function, 1, 1, 0,	/*
Convert compiled function FUNCTION into an optimized internal form.
*/
      (function))
{
	Lisp_Compiled_Function *f;
	CHECK_COMPILED_FUNCTION(function);
	f = XCOMPILED_FUNCTION(function);

	if (OPAQUEP(f->instructions))	/* Already optimized? */
		return Qnil;

	optimize_compiled_function(function);
	return Qnil;
}

DEFUN("byte-code", Fbyte_code, 3, 3, 0,	/*
Function used internally in byte-compiled code.
First argument INSTRUCTIONS is a string of byte code.
Second argument CONSTANTS is a vector of constants.
Third argument STACK-DEPTH is the maximum stack depth used in this function.
If STACK-DEPTH is incorrect, Emacs may crash.
*/
      (instructions, constants, stack_depth))
{
	/* This function can GC */
	int varbind_count;
	int program_length;
	Opbyte *program;

	CHECK_STRING(instructions);
	CHECK_VECTOR(constants);
	CHECK_NATNUM(stack_depth);

	/* Optimize the `instructions' string, just like when executing a
	   regular compiled function, but don't save it for later since this is
	   likely to only be executed once. */
	program = alloca_array(Opbyte, 1 + 2 * XSTRING_LENGTH(instructions));
	int required, reentry;
	optimize_byte_code(instructions, constants, program,
			   &program_length, &varbind_count, &required, &reentry);
	if (required)
		invalid_byte_code_error("direct argument outside a function");
	SPECPDL_RESERVE(varbind_count);
	return execute_optimized_program(program,
					 XINT(stack_depth),
					 XVECTOR_DATA(constants), NULL, Qnil);
}

void syms_of_bytecode(void)
{
	INIT_LRECORD_IMPLEMENTATION(compiled_function);

	DEFERROR_STANDARD(Qinvalid_byte_code, Qinvalid_state);
	defsymbol(&Qbyte_code, "byte-code");
	defsymbol(&Qcl_add, "sxcl--cl-add");
	defsymbol(&Qcl_sub, "sxcl--cl-subtract");
	defsymbol(&Qcl_mul, "sxcl--cl-multiply");
	defsymbol(&Qcl_div, "sxcl--divide");
	defsymbol(&Qlexical_divide, "lexical--divide");
	defsymbol(&Qcl_num_eq, "sxcl--cl-numeric-equal");
	defsymbol(&Qcl_aref, "sxcl--cl-aref");
	defsymbol(&Qcl_aset, "sxcl--store-aref");
	defsymbol(&Qcompiled_functionp, "compiled-function-p");

	DEFSUBR(Fbyte_code);
	DEFSUBR(Ffetch_bytecode);
	DEFSUBR(Fsxcl_relocate_code);
	DEFSUBR(Foptimize_compiled_function);

	DEFSUBR(Fcompiled_function_p);
	DEFSUBR(Fcompiled_function_instructions);
	DEFSUBR(Fcompiled_function_constants);
	DEFSUBR(Fcompiled_function_stack_depth);
	DEFSUBR(Fcompiled_function_arglist);
	DEFSUBR(Fcompiled_function_interactive);
	DEFSUBR(Fcompiled_function_doc_string);
	DEFSUBR(Fcompiled_function_domain);
#ifdef COMPILED_FUNCTION_ANNOTATION_HACK
	DEFSUBR(Fcompiled_function_annotation);
#endif

#ifdef BYTE_CODE_METER
	defsymbol(&Qbyte_code_meter, "byte-code-meter");
#endif
}

void vars_of_bytecode(void)
{
#ifdef BYTE_CODE_METER

	DEFVAR_LISP("byte-code-meter", &Vbyte_code_meter	/*
A vector of vectors which holds a histogram of byte code usage.
\(aref (aref byte-code-meter 0) CODE) indicates how many times the byte
opcode CODE has been executed.
\(aref (aref byte-code-meter CODE1) CODE2), where CODE1 is not 0,
indicates how many times the byte opcodes CODE1 and CODE2 have been
executed in succession.
								 */ );
	DEFVAR_BOOL("byte-metering-on", &byte_metering_on	/*
If non-nil, keep profiling information on byte code usage.
The variable `byte-code-meter' indicates how often each byte opcode is used.
If a symbol has a property named `byte-code-meter' whose value is an
integer, it is incremented each time that symbol's function is called.
								 */ );

	byte_metering_on = 0;
	Vbyte_code_meter = make_vector(256, Qzero);
	{
		int i = 256;
		while (i--)
			XVECTOR_DATA(Vbyte_code_meter)[i] =
			    make_vector(256, Qzero);
	}
#endif				/* BYTE_CODE_METER */
}
