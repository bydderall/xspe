/* passes.c - the passes of ctil the lowering calls (tools/btil/src/pass.h): which form each takes
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>


L getprop(L sym, const char *ind)
{
	return getprop_sym(sym, intern(ind));
}


char *c_ident_case(const char *s, int upper)
{
	sbuf b = {0, 0, 0};
	for (; *s; s++) {
		unsigned char c = (unsigned char)*s;
		if (isalnum(c) || c == '_')
			sb_printf(&b, "%c", upper ? toupper(c) : tolower(c));
		else
			sb_add(&b, "_");
	}
	return sb_take(&b);
}

/* decimal unsigned literal for uint64_t table fields and arguments */
char *u_dec_lit(uint64_t v)
{
	if (v <= UINT32_MAX)
		return fmt("%uu", (unsigned)v);
	return fmt("UINT64_C(%llu)", (unsigned long long)v);
}

void lowered_as(L form, L r)
{
	if (memo_get(form, MEMO_LOWERED_AS) != r)
		memo_put(form, MEMO_LOWERED_AS, r);
}

/* the conses of X */
int vf_size(L x)
{
	int n = 0;
	for (; CONSP(x); x = CDR(x))
		n += 1 + vf_size(CAR(x));
	return n;
}

int vf_memq(L x, L l)
{
	for (; CONSP(l); l = CDR(l))
		if (CAR(l) == x)
			return 1;
	return 0;
}

/* the variables of lambda list LL onto BOUND */
L vf_bind_ll(L ll, L bound)
{
	for (; CONSP(ll); ll = CDR(ll))
		if (SYMBOLP(CAR(ll)))
			bound = cons(CAR(ll), bound);
		else if (CONSP(CAR(ll)) && SYMBOLP(CAR(CAR(ll))))
			bound = cons(CAR(CAR(ll)), bound);
	if (SYMBOLP(ll) && ll != NIL)
		bound = cons(ll, bound);
	return bound;
}

/* S is in the tree X */
int tree_has(L x, L s)
{
	for (; CONSP(x); x = CDR(x))
		if (tree_has(CAR(x), s))
			return 1;
	return x == s;
}

L copy_tree_loc(L x)
{
	if (!CONSP(x))
		return x;
	return copy_loc(cons(copy_tree_loc(CAR(x)), copy_tree_loc(CDR(x))), x);
}

/* a loop body with a raw tag, a TAGBODY or a GO */
int lu_has_tagbody(L forms)
{
	for (; CONSP(forms); forms = CDR(forms)) {
		L f = CAR(forms);
		if (!CONSP(f))
			return 1; /* raw tagbody label */
		if (SYMBOLP(CAR(f)) && (sym_is(CAR(f), NV(TAGBODY)) || sym_is(CAR(f), NV(GO))))
			return 1;
	}
	return 0;
}

/* ---- the IEEE primitives (src/core/float.lisp, docs/float.md) --------------------------
 *
 * CORE's FADD, FSUB, FMUL, FDIV, FSQRT, FFMA, FCVT, INT-TO-F and the quiet
 * comparisons are macros that expand to an exact integer reference. On f32
 * and f64 in round to nearest even (a constant :RNE) they mean what the C
 * operators mean on the host's IEEE floats in the default rounding mode, so
 * they lower to the inline functions of ctilrt.h ("IEEE primitives") on the
 * bits, which return the kit's default NaN for a NaN result. The C is
 * compiled without contraction (ctilrt.h's FP_CONTRACT pragma, and
 * -ffp-contract=off). FADD, FSUB, FMUL, FFMA, FDIV and FSQRT in the other modes,
 * FCVT from f64 to f32 in them, and their FFLAGS, take the fdir helpers below.
 * Anything else expands to the reference. */

int core_sym(L s, nview name)
{
	return SYMBOLP(s) && NV_EQ(SYM_NV(s), name) && SYM_HOME(s) && NV_EQ(SYM_HOME(s)->nv, NV(CORE));
}

L cl_sym(const char *name) { return pkg_intern(pkg_cl, name, strlen(name)); }

/* ---- byte copies, loop fission, loop widening and loop unswitching -----------------------------------
 *
 * Four general DOTIMES rewrites over the static subset:
 *   1. byte_copy_rewrite: single-sink contiguous byte copy between a byte array (plain or power-of-two
 *      wrapping) and guest memory -> %mem-get / %mem-put (one bulk copy where in bounds / unwrapped).
 *   2. loop_fission_rewrite: multi-sink contiguous guest-memory byte read into provably disjoint byte
 *      arrays -> guest-memory copy loop (triggers byte_copy_rewrite) followed by array-to-array copy loops.
 *   3. loop_widen_rewrite: read-only contiguous byte-array vs guest-memory compare with early exit ->
 *      64-bit word loop (%be-word64 vs host-mem-read64) + byte tail loop, falling back if short/unaligned.
 *   4. loop_unswitch_rewrite: hoist a provably loop-invariant, pure, trap-free branch (IF/WHEN/UNLESS)
 *      out of a bounded-size DOTIMES into two specialised loops. */

L copy_loc(L dst, L src)
{
	if (CONSP(dst) && CONSP(src)) {
		OBJ_FILE(dst) = OBJ_FILE(src);
		OBJ_LINE(dst) = OBJ_LINE(src);
	}
	return dst;
}

/* ---- a form ---------------------------------------------------------------------------- */

/* a special operator's form: the rewritings of LET, IF; the operators btil has not */
static cv pass_special(fctx *c, L form, int want, int *handled)
{
	L op = CAR(form), a = CDR(form);
	nview nv = SYM_NV(op);
	if (NV_EQ(nv, NV(IF))) {
		L tf = car(a), f, nf;
		if ((f = pass_seq_find_pos_bool(c, tf)) != ABSENT) {
			nf = copy_loc(cons(op, cons(f, cdr(a))), form);
			lowered_as(form, nf);
			return lw_if(c, nf, want);
		}
	}
	if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
		L f = NV_EQ(nv, NV(LET_star)) ? pass_let(c, form) : ABSENT; /* tools/ctil/src/passvmap.lisp */
		if (f == ABSENT)
			f = pass_seq_let(c, form); /* tools/ctil/src/passseq.lisp */
		if (f != ABSENT) {
			lowered_as(form, f);
			return lw_tail(c, f, want);
		}
	}
	if (NV_EQ(nv, NV(MULTIPLE_VALUE_BIND)))
		return lw_mvb(c, form, want);
	if (NV_EQ(nv, NV(MULTIPLE_VALUE_PROG1)))
		return lw_mv_prog1(c, form, want);
	if (NV_EQ(nv, NV(FLET)) || NV_EQ(nv, NV(LABELS)))
		return lw_tail(c, flet_lift(c, form, NV_EQ(nv, NV(LABELS))), want);
	*handled = 0;
	return CV(NULL, NULL);
}

/* a macro's form: the loops (DOTIMES), the views' OR, the IEEE primitives, WEAK-SECTION */
static cv pass_macro(fctx *c, L form, int want, int *handled)
{
	L op = CAR(form);
	nview nv = SYM_NV(op);
	L r = ABSENT;
	if (NV_EQ(nv, NV(DOTIMES)) && SYM_HOME(op) == pkg_cl) {
		if (indep_decl(CDR(CDR(form)))) {
			if (ctil_opt.indep_debug && memo_get(form, RG_MEMO + 1) == ABSENT) {
				/* a declared loop: what the recognition finds, a missed proof or a wrong mark */
				memo_put(form, RG_MEMO + 1, T);
				pass_recog_check(c, form); /* tools/ctil/src/passrecog.lisp */
			}
			return lw_independent(c, form, want);
		}
		r = pass_loop(c, form); /* tools/ctil/src/passloop.lisp */
		if (r == ABSENT)
			r = paged_scope_rewrite(c, form);
		if (r == ABSENT)
			r = pass_promo(c, form); /* tools/ctil/src/passpromo.lisp */
		if (r == ABSENT && ctil_opt.recognise)
			r = pass_recog_rewrite(c, form, plan_entry("PLNG-BEGIN") != NULL); /* tools/ctil/src/passrecog.lisp */
	} else if (NV_EQ(nv, NV(OR)) && SYM_HOME(op) == pkg_cl)
		r = pass_seq_or(c, form); /* (OR (POSITION-IF/FIND-IF ...) fallback): tools/ctil/src/passseq.lisp */
	if (r != ABSENT) {
		lowered_as(form, r);
		return lw_tail(c, r, want);
	}
	/* CORE's IEEE primitives on the host's floats where they can be */
	if (SYM_HOME(op) && NV_EQ(SYM_HOME(op)->nv, NV(CORE))) {
		int ieee = 0;
		cv v = lw_ieee(c, form, &ieee);
		if (ieee)
			return v;
	}
	if (core_sym(op, NV(WEAK_SECTION)))
		return lw_weak_section(c, form, want);
	*handled = 0;
	return CV(NULL, NULL);
}

/* a function's form: the primitives btil has not */
static cv pass_function(fctx *c, L form, int want, int *handled)
{
	L op = CAR(form), a = CDR(form);
	nview nv = SYM_NV(op);
	cv r;
	if (NV_EQ(nv, NV(NOT)) || NV_EQ(nv, NV(NULL))) {
		L f = pass_seq_find_pos_bool(c, car(a));
		if (f != ABSENT) {
			cv x = lw(c, f, 1);
			return CV(fmt("(!(%s))", x.e), lt_k(LT_BOOL));
		}
	}
	if (NV_EQ(nv, NV(VALUES)) && CONSP(a) && CDR(a) != NIL)
		return lw_values(c, form);
	/* each says in HANDLED whether FORM is one of its own */
	r = lw_loop_prim(c, form, handled);
	if (!*handled)
		*handled = 1, r = lw_paged_prim(c, form, handled);
	if (!*handled)
		*handled = 1, r = lw_layout_prim(c, form, handled);
	if (!*handled)
		*handled = 1, r = lw_env_prim(c, form, handled);
	if (!*handled)
		*handled = 1, r = lw_seq_prim(c, form, want, handled);
	return r;
}

/* FORM lowered by one of ctil's passes, its value in *OUT: 1; or 0, and the core lowers it (lw_one) */
int pass_form(fctx *c, L form, int want, cv *out)
{
	L op;
	int handled = 1;
	if (KIND(form) == K_STR) {
		*out = CV(c_string(form), lt_k(LT_STR));
		return 1;
	}
	if (!CONSP(form))
		return 0;
	if (text_form_p(form)) {
		L m = memo_get(form, 21);
		if (c->sp)
			c->sp->has_text_host = 1;
		if (m == ABSENT) {
			m = text_rewrite(list1(form));
			memo_put(form, 21, m);
		}
		*out = lw(c, m, want);
		return 1;
	}
	op = CAR(form);
	if (!SYMBOLP(op))
		return 0;
	*out = lw_host_prim(c, form, &handled);
	if (handled)
		return 1;
	handled = 1;
	if (SYM_FLAGS(op) & SF_SPECOP)
		*out = pass_special(c, form, want, &handled);
	else if (SYM_FLAGS(op) & SF_MACRO)
		*out = pass_macro(c, form, want, &handled);
	else
		*out = pass_function(c, form, want, &handled);
	return handled;
}

/* A body's forms, lowered as the ones returned: the start of its first weak wait at its head
 * (pass_wait_hoist, passwait.lisp), and each run of output forms as one form (docs/ctil.md, "Text"), the same object on
 * each pass. The memo's value is (OUTPUT-P . BODY) */
L pass_body(fctx *c, L body)
{
	L m, p, q, out = NIL;
	int text = 0;
	if (!CONSP(body))
		return body;
	if ((m = memo_get(body, 20)) == ABSENT) {
		L b = pass_wait_hoist(c, body);
		for (p = b; CONSP(p) && !text; p = CDR(p))
			text = text_form_p(CAR(p));
		if (text) {
			for (p = b; CONSP(p);) {
				if (text_form_p(CAR(p))) {
					L run = NIL;
					for (; CONSP(p) && text_form_p(CAR(p)); p = CDR(p))
						run = cons(CAR(p), run);
					q = text_rewrite(nreverse(run));
				} else {
					q = CAR(p);
					p = CDR(p);
				}
				out = cons(q, out);
			}
			b = nreverse(out);
		}
		m = cons(text ? T : NIL, b);
		memo_put(body, 20, m);
	}
	if (CAR(m) != NIL && c->sp)
		c->sp->has_text_host = 1;
	return CDR(m);
}
