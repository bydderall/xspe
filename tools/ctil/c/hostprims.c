/* hostprims.c - the primitives of Lisp host layers, and the predicates folded when a kit is made
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>

L addr_entries = NIL;

int addr_entry_has(L sym)
{
	L e;
	for (e = addr_entries; CONSP(e); e = CDR(e))
		if (CAR(e) == sym)
			return 1;
	return 0;
}

static void addr_entry_add(L sym)
{
	if (!addr_entry_has(sym))
		addr_entries = cons(sym, addr_entries);
}

char *c_string(L s)
{
	char buf[512];
	size_t i, n = 0, sn = STR_N(s);
	const char *sp = STR_P(s);
	if (sn <= (sizeof buf - 3u) / 4u) {
		buf[n++] = '"';
		for (i = 0; i < sn; i++) {
			unsigned char ch = (unsigned char)sp[i];
			if (ch == '"' || ch == '\\') {
				buf[n++] = '\\';
				buf[n++] = (char)ch;
			} else if (ch == '\n') {
				buf[n++] = '\\';
				buf[n++] = 'n';
			} else if (ch == '\t') {
				buf[n++] = '\\';
				buf[n++] = 't';
			} else if (ch == '\r') {
				buf[n++] = '\\';
				buf[n++] = 'r';
			} else if (ch == '\b') {
				buf[n++] = '\\';
				buf[n++] = 'b';
			} else if (ch == '\f') {
				buf[n++] = '\\';
				buf[n++] = 'f';
			} else if (ch == '\v') {
				buf[n++] = '\\';
				buf[n++] = 'v';
			} else if (ch == '\a') {
				buf[n++] = '\\';
				buf[n++] = 'a';
			} else if (ch < 32 || ch > 126) {
				buf[n++] = '\\';
				buf[n++] = (char)('0' + ((ch >> 6) & 7));
				buf[n++] = (char)('0' + ((ch >> 3) & 7));
				buf[n++] = (char)('0' + (ch & 7));
			} else {
				buf[n++] = (char)ch;
			}
		}
		buf[n++] = '"';
		return ctil_text(buf, n);
	}
	{
		sbuf b = {0, 0, 0};
		sb_addn(&b, "\"", 1);
		for (i = 0; i < sn; i++) {
			unsigned char ch = (unsigned char)sp[i];
			if (ch == '"' || ch == '\\') {
				char e[2];
				e[0] = '\\', e[1] = (char)ch;
				sb_addn(&b, e, 2);
			} else if (ch == '\n')
				sb_addn(&b, "\\n", 2);
			else if (ch == '\t')
				sb_addn(&b, "\\t", 2);
			else if (ch == '\r')
				sb_addn(&b, "\\r", 2);
			else if (ch == '\b')
				sb_addn(&b, "\\b", 2);
			else if (ch == '\f')
				sb_addn(&b, "\\f", 2);
			else if (ch == '\v')
				sb_addn(&b, "\\v", 2);
			else if (ch == '\a')
				sb_addn(&b, "\\a", 2);
			else if (ch < 32 || ch > 126) {
				char e[4];
				e[0] = '\\';
				e[1] = (char)('0' + ((ch >> 6) & 7));
				e[2] = (char)('0' + ((ch >> 3) & 7));
				e[3] = (char)('0' + (ch & 7));
				sb_addn(&b, e, 4);
			} else {
				char c1 = (char)ch;
				sb_addn(&b, &c1, 1);
			}
		}
		sb_addn(&b, "\"", 1);
		return sb_take(&b);
	}
}

/* build-time folded TYPEP (expands DEFTYPE, lowers (SATISFIES pred) directly to (pred x)) */
static cv lw_typep_eval(fctx *c, cv xv, L ty, L form)
{
	ty = expand_deftype(ty, form);
	if (ty == T)
		return CV("1", lt_k(LT_BOOL));
	if (ty == NIL)
		return CV("0", lt_k(LT_BOOL));
	if (SYMBOLP(ty)) {
		nview tnv = SYM_NV(ty);
		if (NV_EQ(tnv, NV(INTEGER)))
			return CV(xv.t->k == LT_INT ? "1" : "0", lt_k(LT_BOOL));
		if (NV_EQ(tnv, NV(FIXNUM)))
			return lw_typep_eval(c, xv, list2(cl_sym("SIGNED-BYTE"), mk_int64(63)), form);
		if (NV_EQ(tnv, NV(SINGLE_FLOAT)) || NV_EQ(tnv, NV(SHORT_FLOAT)))
			return CV(xv.t->k == LT_F32 ? "1" : "0", lt_k(LT_BOOL));
		if (NV_EQ(tnv, NV(DOUBLE_FLOAT)) || NV_EQ(tnv, NV(LONG_FLOAT)))
			return CV(xv.t->k == LT_F64 ? "1" : "0", lt_k(LT_BOOL));
		if (NV_EQ(tnv, NV(FLOAT)))
			return CV((xv.t->k == LT_F32 || xv.t->k == LT_F64) ? "1" : "0", lt_k(LT_BOOL));
		if (NV_EQ(tnv, NV(REAL)) || NV_EQ(tnv, NV(NUMBER)))
			return CV((xv.t->k == LT_INT || xv.t->k == LT_F32 || xv.t->k == LT_F64) ? "1" : "0", lt_k(LT_BOOL));
		if (NV_EQ(tnv, NV(BOOLEAN)))
			return CV((xv.t->k == LT_BOOL || xv.t->k == LT_NIL) ? "1" : "0", lt_k(LT_BOOL));
		if (NV_EQ(tnv, NV(NULL)))
			return CV(xv.t->k == LT_NIL ? "1" : (xv.t->k == LT_BOOL ? fmt("(!(%s))", xv.e) : "0"),
				  lt_k(LT_BOOL));
		if (NV_EQ(tnv, NV(BIT)))
			return lw_typep_eval(c, xv, list2(cl_sym("UNSIGNED-BYTE"), mk_int64(1)), form);
		if (NV_EQ(tnv, NV(KEYWORD)))
			return CV(xv.t->k == LT_KW ? "1" : "0", lt_k(LT_BOOL));
		if (is_struct_name(ty))
			return CV(xv.t->k == LT_STRUCT && struct_isa(xv.t->sname, ty) ? "1" : "0", lt_k(LT_BOOL));
		ctil_error(form, "TYPEP: unsupported type %s at run time", SYM_NAME(ty));
	}
	if (CONSP(ty) && SYMBOLP(CAR(ty))) {
		L head = CAR(ty), rest = CDR(ty);
		nview hnv = SYM_NV(head);
		if (NV_EQ(hnv, NV(SATISFIES))) {
			L pred, g;
			var v = {0};
			cv r;
			int tk;
			if (list_length(rest) != 1 || !SYMBOLP(CAR(rest)))
				ctil_error(form, "TYPEP SATISFIES requires one predicate function symbol");
			pred = CAR(rest);
			g = make_symbol("TP");
			v.sym = g;
			v.c = xv.e;
			v.t = xv.t;
			v.next = c->vars;
			c->vars = &v;
			r = lw(c, list2(pred, g), 1);
			c->vars = v.next;
			if (r.t->k == LT_BOOL)
				return r;
			tk = test_kind(r);
			if (r.e && r.t->k != LT_NONE && r.t->k != LT_BOT && !is_simple_lit(r.e))
				emit(c, "(void)(%s);", r.e);
			return CV(tk ? "1" : "0", lt_k(LT_BOOL));
		}
		if (NV_EQ(hnv, NV(UNSIGNED_BYTE))) {
			int w;
			if (xv.t->k != LT_INT)
				return CV("0", lt_k(LT_BOOL));
			if (!CONSP(rest) || (SYMBOLP(CAR(rest)) && NV_EQ(SYM_NV(CAR(rest)), NV(star)))) {
				if (!xv.t->sgn)
					return CV("1", lt_k(LT_BOOL));
				if (xv.t->bits > 64)
					ctil_error(form, "TYPEP UNSIGNED-BYTE runtime check on >64-bit integer is not supported");
				return CV(fmt("((int64_t)(%s) >= 0)", xv.e), lt_k(LT_BOOL));
			}
			w = int_of(CAR(rest), form);
			if (w <= 0)
				ctil_error(form, "TYPEP UNSIGNED-BYTE width must be positive");
			if (!xv.t->sgn && xv.t->bits <= w)
				return CV("1", lt_k(LT_BOOL));
			if (xv.t->bits > 64)
				ctil_error(form, "TYPEP UNSIGNED-BYTE runtime check on >64-bit integer is not supported");
			if (w >= 64)
				return !xv.t->sgn ? CV("1", lt_k(LT_BOOL))
						  : CV(fmt("((int64_t)(%s) >= 0)", xv.e), lt_k(LT_BOOL));
			{
				uint64_t hi = (UINT64_C(1) << w) - 1;
				if (!xv.t->sgn)
					return CV(fmt("((uint64_t)(%s) <= %s)", xv.e, u64_lit(hi)), lt_k(LT_BOOL));
				return CV(fmt("((int64_t)(%s) >= 0 && (uint64_t)(%s) <= %s)", xv.e, xv.e, u64_lit(hi)),
					  lt_k(LT_BOOL));
			}
		}
		if (NV_EQ(hnv, NV(SIGNED_BYTE))) {
			int w;
			if (xv.t->k != LT_INT)
				return CV("0", lt_k(LT_BOOL));
			if (!CONSP(rest) || (SYMBOLP(CAR(rest)) && NV_EQ(SYM_NV(CAR(rest)), NV(star))))
				return CV("1", lt_k(LT_BOOL));
			w = int_of(CAR(rest), form);
			if (w <= 0)
				ctil_error(form, "TYPEP SIGNED-BYTE width must be positive");
			if ((xv.t->sgn && xv.t->bits <= w) || (!xv.t->sgn && xv.t->bits < w))
				return CV("1", lt_k(LT_BOOL));
			if (xv.t->bits > 64)
				ctil_error(form, "TYPEP SIGNED-BYTE runtime check on >64-bit integer is not supported");
			if (w >= 64)
				return xv.t->sgn ? CV("1", lt_k(LT_BOOL))
						 : CV(fmt("((uint64_t)(%s) <= UINT64_C(0x7FFFFFFFFFFFFFFF))", xv.e),
						      lt_k(LT_BOOL));
			{
				int64_t lo = -(int64_t)(UINT64_C(1) << (w - 1));
				int64_t hi = (int64_t)((UINT64_C(1) << (w - 1)) - 1);
				if (!xv.t->sgn)
					return CV(fmt("((uint64_t)(%s) <= %s)", xv.e, u64_lit((uint64_t)hi)),
						  lt_k(LT_BOOL));
				return CV(fmt("((int64_t)(%s) >= %s && (int64_t)(%s) <= %s)", xv.e, s_lit(lo), xv.e,
					      s_lit(hi)),
					  lt_k(LT_BOOL));
			}
		}
		if (NV_EQ(hnv, NV(INTEGER))) {
			L lo_f = CONSP(rest) ? CAR(rest) : NIL;
			L hi_f = CONSP(rest) && CONSP(CDR(rest)) ? CAR(CDR(rest)) : NIL;
			int has_lo = CONSP(rest) && !(SYMBOLP(lo_f) && NV_EQ(SYM_NV(lo_f), NV(star)));
			int has_hi = CONSP(rest) && CONSP(CDR(rest)) && !(SYMBOLP(hi_f) && NV_EQ(SYM_NV(hi_f), NV(star)));
			if (xv.t->k != LT_INT)
				return CV("0", lt_k(LT_BOOL));
			if (!has_lo && !has_hi)
				return CV("1", lt_k(LT_BOOL));
			if (xv.t->bits > 64)
				ctil_error(form, "TYPEP INTEGER runtime check on >64-bit integer is not supported");
			{
				sbuf b = {0, 0, 0};
				sb_add(&b, "(");
				if (has_lo) {
					int64_t lo = seq_i64_of(lo_f, form);
					if (!xv.t->sgn && lo <= 0)
						sb_add(&b, "1");
					else if (!xv.t->sgn)
						sb_printf(&b, "(uint64_t)(%s) >= %s", xv.e, u64_lit((uint64_t)lo));
					else
						sb_printf(&b, "(int64_t)(%s) >= %s", xv.e, s_lit(lo));
				}
				if (has_lo && has_hi)
					sb_add(&b, " && ");
				if (has_hi) {
					int64_t hi = seq_i64_of(hi_f, form);
					if (!xv.t->sgn && hi < 0)
						sb_add(&b, "0");
					else if (!xv.t->sgn)
						sb_printf(&b, "(uint64_t)(%s) <= %s", xv.e, u64_lit((uint64_t)hi));
					else
						sb_printf(&b, "(int64_t)(%s) <= %s", xv.e, s_lit(hi));
				}
				sb_add(&b, ")");
				return CV(sb_take(&b), lt_k(LT_BOOL));
			}
		}
		if (NV_EQ(hnv, NV(NOT))) {
			cv sub = lw_typep_eval(c, xv, car(rest), form);
			if (!strcmp(sub.e, "1"))
				return CV("0", lt_k(LT_BOOL));
			if (!strcmp(sub.e, "0"))
				return CV("1", lt_k(LT_BOOL));
			return CV(fmt("(!(%s))", sub.e), lt_k(LT_BOOL));
		}
		if (NV_EQ(hnv, NV(AND))) {
			sbuf b = {0, 0, 0};
			int any = 0;
			L p;
			for (p = rest; CONSP(p); p = CDR(p)) {
				cv sub = lw_typep_eval(c, xv, CAR(p), form);
				if (!strcmp(sub.e, "0")) {
					free(b.p);
					return CV("0", lt_k(LT_BOOL));
				}
				if (!strcmp(sub.e, "1"))
					continue;
				if (any)
					sb_add(&b, " && ");
				sb_printf(&b, "(%s)", sub.e);
				any = 1;
			}
			if (!any) {
				free(b.p);
				return CV("1", lt_k(LT_BOOL));
			}
			return CV(fmt("(%s)", sb_take(&b)), lt_k(LT_BOOL));
		}
		if (NV_EQ(hnv, NV(OR))) {
			sbuf b = {0, 0, 0};
			int any = 0;
			L p;
			for (p = rest; CONSP(p); p = CDR(p)) {
				cv sub = lw_typep_eval(c, xv, CAR(p), form);
				if (!strcmp(sub.e, "1")) {
					free(b.p);
					return CV("1", lt_k(LT_BOOL));
				}
				if (!strcmp(sub.e, "0"))
					continue;
				if (any)
					sb_add(&b, " || ");
				sb_printf(&b, "(%s)", sub.e);
				any = 1;
			}
			if (!any) {
				free(b.p);
				return CV("0", lt_k(LT_BOOL));
			}
			return CV(fmt("(%s)", sb_take(&b)), lt_k(LT_BOOL));
		}
		if (NV_EQ(hnv, NV(MEMBER)) || NV_EQ(hnv, NV(EQL))) {
			sbuf b = {0, 0, 0};
			int any = 0;
			L p;
			if (NV_EQ(hnv, NV(EQL)) && list_length(rest) != 1)
				ctil_error(form, "TYPEP EQL requires 1 member");
			for (p = rest; CONSP(p); p = CDR(p)) {
				L m = CAR(p);
				if (INTP(m)) {
					int64_t val = seq_i64_of(m, form);
					if (xv.t->k != LT_INT)
						continue;
					if (xv.t->bits > 64) {
						free(b.p);
						ctil_error(form, "TYPEP MEMBER/EQL on >64-bit integer is not supported");
					}
					if (!xv.t->sgn && val < 0)
						continue;
					if (any)
						sb_add(&b, " || ");
					if (!xv.t->sgn)
						sb_printf(&b, "((uint64_t)(%s) == %s)", xv.e, u64_lit((uint64_t)val));
					else
						sb_printf(&b, "((int64_t)(%s) == %s)", xv.e, s_lit(val));
					any = 1;
				} else if (m == T) {
					if (xv.t->k != LT_BOOL)
						continue;
					if (any)
						sb_add(&b, " || ");
					sb_printf(&b, "((%s) != 0)", xv.e);
					any = 1;
				} else if (m == NIL) {
					if (xv.t->k == LT_NIL) {
						free(b.p);
						return CV("1", lt_k(LT_BOOL));
					}
					if (xv.t->k != LT_BOOL)
						continue;
					if (any)
						sb_add(&b, " || ");
					sb_printf(&b, "(!(%s))", xv.e);
					any = 1;
				} else if (KIND(m) == K_FLT) {
					int dbl = FLT_DBL(m);
					if ((dbl && xv.t->k != LT_F64) || (!dbl && xv.t->k != LT_F32))
						continue;
					if (any)
						sb_add(&b, " || ");
					sb_printf(&b, "((%s) == %s)", xv.e, flt_lit(FLT_V(m), dbl));
					any = 1;
				} else if (SYMBOLP(m) && SYM_HOME(m) == pkg_kw) {
					if (xv.t->k != LT_KW)
						continue;
					if (any)
						sb_add(&b, " || ");
					sb_printf(&b, "((%s) == %uu)", xv.e, (unsigned)kw_id(m));
					any = 1;
				} else {
					free(b.p);
					ctil_error(form, "TYPEP MEMBER/EQL: unsupported member value");
				}
			}
			if (!any) {
				free(b.p);
				return CV("0", lt_k(LT_BOOL));
			}
			return CV(fmt("(%s)", sb_take(&b)), lt_k(LT_BOOL));
		}
	}
	ctil_error(form, "TYPEP: unsupported type specifier at run time");
	return CV("0", lt_k(LT_BOOL));
}

/* the primitives of Lisp host layers (src/core/host.lisp), atomic arrays, arrays of a block, text segments and
 * multiple values: taken before an operator's own definition */
cv lw_host_prim(fctx *c, L form, int *handled)
{
	L op = CAR(form), a = CDR(form);
	const char *n = SYM_NAME(op);
	nview nv = SYM_NV(op);
	if (op == s_ieee_dir && s_ieee_dir != ABSENT)
		return lw_ieee_dir(c, form);
	if (sym_is(op, NV(pct_MV_REF)))
		return lw_mv_ref(c, form);
	if (sym_is(op, NV(NTH_VALUE)) && CONSP(a) && CONSP(CDR(a))) {
		int k;
		cv v;
		if (!const_small(c, car(a), &k) || k < 0)
			ctil_error(form, "NTH-VALUE at run time needs a constant index");
		c->mv_ok = 1;
		v = lw(c, car(CDR(a)), 1);
		if (v.t->k != LT_MV)
			return k == 0 ? v : CV("0", lt_k(LT_NIL));
		if (k >= v.t->nv)
			return CV("0", lt_k(LT_NIL));
		return v.e ? CV(fmt("(%s).v%d", v.e, k), v.t->vs[k]) : CV(NULL, v.t->vs[k]);
	}
	/* the number of the worker that runs an independent loop's iteration (lw_independent); 0 outside */
	if (core_sym(op, NV(PAR_WORKER)) && a == NIL)
		return CV("CTIL_PAR_WORKER()", lt_int(0, 5));
	/* raw host memory, pointer, errno and charset primitives for Lisp host layers (src/core/host.lisp) */
	if (!strncmp(n, "HOST-", 5) && SYM_HOME(op) && NV_EQ(SYM_HOME(op)->nv, NV(CORE))) {
		int wb = host_word_bits_now();
		if (!strcmp(n, "HOST-BUF-ADDR")) {
			cv arr = lw(c, car(a), 1);
			cv off = CONSP(CDR(a)) ? lw(c, car(CDR(a)), 1) : CV("UINT32_C(0)", lt_int(0, 32));
			lt *urt = lt_int(0, wb);
			if (arr.t->k != LT_ARRAY)
				ctil_error(form, "HOST-BUF-ADDR needs a typed array");
			return CV(fmt("((%s)(uintptr_t)&((%s)[%s]))", lt_ctype(urt), arr.e, conv(c, off, lt_int(0, 32), form)),
				  urt);
		}
		if (!strcmp(n, "HOST-PEEK8")) {
			cv p = lw(c, car(a), 1);
			return CV(fmt("ctil_peek8(%s)", conv(c, p, lt_int(0, wb), form)), lt_int(0, 8));
		}
		if (!strcmp(n, "HOST-PEEK16")) {
			cv p = lw(c, car(a), 1);
			return CV(fmt("ctil_peek16(%s)", conv(c, p, lt_int(0, wb), form)), lt_int(0, 16));
		}
		if (!strcmp(n, "HOST-PEEK32")) {
			cv p = lw(c, car(a), 1);
			return CV(fmt("ctil_peek32(%s)", conv(c, p, lt_int(0, wb), form)), lt_int(0, 32));
		}
		if (!strcmp(n, "HOST-PEEK64")) {
			cv p = lw(c, car(a), 1);
			return CV(fmt("ctil_peek64(%s)", conv(c, p, lt_int(0, wb), form)), lt_int(0, 64));
		}
		if (!strcmp(n, "HOST-POKE8") || !strcmp(n, "HOST-POKE16") || !strcmp(n, "HOST-POKE32") || !strcmp(n, "HOST-POKE64")) {
			int w = atoi(n + 9);
			int nargs;
			cv *v = lw_args(c, a, &nargs);
			if (nargs != 2)
				ctil_error(form, "%s takes 2 arguments", n);
			emit(c, "ctil_poke%d(%s, %s);", w, conv(c, v[0], lt_int(0, wb), form),
			     conv(c, v[1], lt_int(0, w), form));
			return CV("0", lt_k(LT_NIL));
		}
		if (!strcmp(n, "HOST-ATOMIC-LOAD32")) {
			cv p = lw(c, car(a), 1);
			return CV(fmt("ctil_atomic_load32(%s)", conv(c, p, lt_int(0, wb), form)), lt_int(0, 32));
		}
		if (!strcmp(n, "HOST-ATOMIC-STORE32")) {
			int nargs;
			cv *v = lw_args(c, a, &nargs);
			if (nargs != 2)
				ctil_error(form, "HOST-ATOMIC-STORE32 takes 2 arguments");
			emit(c, "ctil_atomic_store32(%s, %s);", conv(c, v[0], lt_int(0, wb), form),
			     conv(c, v[1], lt_int(0, 32), form));
			return CV("0", lt_k(LT_NIL));
		}
		if (!strcmp(n, "HOST-OS-ERRNO")) {
			used_os_errno = 1;
			return CV("((int32_t)errno)", lt_int(1, 32));
		}
		if (!strcmp(n, "HOST-GUEST-TO-HOST-BYTE")) {
			cv b = lw(c, car(a), 1);
			return CV(fmt("ctil_guest_to_host_byte(%s)", conv(c, b, lt_int(0, 8), form)), lt_int(0, 8));
		}
		if (!strcmp(n, "HOST-HOST-TO-GUEST-BYTE")) {
			cv b = lw(c, car(a), 1);
			return CV(fmt("ctil_host_to_guest_byte(%s)", conv(c, b, lt_int(0, 8), form)), lt_int(0, 8));
		}
	}
	if (SYM_HOME(op) && NV_EQ(SYM_HOME(op)->nv, NV(CORE))) {
		if (!strcmp(n, "ATOMIC-AREF"))
			return lw_atomic_aref(c, form, 0);
		if (!strcmp(n, "ATOMIC-SET-AREF"))
			return lw_atomic_aref(c, form, 1);
	}
	if (sym_is(op, NV(MAKE_ARRAY)) && SYM_HOME(op) == pkg_cl)
		return lw_local_array(c, form);
	if (!strncmp(n, "%TEXT-", 6)) {
		cv r = lw_text_prim(c, form, n, nv, handled);
		if (*handled)
			return r;
		*handled = 1;
	}
	*handled = 0;
	return CV(NULL, NULL);
}

/* the place of a slot and of an entry's function */
cv lw_layout_prim(fctx *c, L form, int *handled)
{
	L a = CDR(form);
	nview nv = SYM_NV(CAR(form));
	if (NV_EQ(nv, NV(pct_SLOT_OFFSET))) {
		/* (%slot-offset 'type 'slot): the slot's byte offset in the C struct */
		L ts = car(a), sl = car(CDR(a)), s;
		int idx = 0;
		if (CONSP(ts) && CAR(ts) == S_QUOTE)
			ts = car(CDR(ts));
		if (CONSP(sl) && CAR(sl) == S_QUOTE)
			sl = car(CDR(sl));
		if (!is_struct_name(ts) || !SYMBOLP(sl))
			ctil_error(form, "%%SLOT-OFFSET needs a struct name and a slot name");
		for (s = struct_slots(ts); CONSP(s); s = CDR(s), idx++)
			if (NV_EQ(SYM_NV(car(CAR(s))), SYM_NV(sl)))
				break;
		if (!CONSP(s))
			ctil_error(form, "%s has no slot %s", SYM_NAME(ts), SYM_NAME(sl));
		need_struct(ts);
		return CV(fmt("((uint32_t)offsetof(struct %s, %s))", struct_cname(ts), slot_path(ts, idx)), lt_int(0, 32));
	}
	if (NV_EQ(nv, NV(pct_ENTRY_ADDRESS))) {
		/* (%entry-address 'name): the host address of an entry's C function */
		L name = car(a), entries = sym_in("CORE", "*CTIL-ENTRIES*"), e;
		if (CONSP(name) && CAR(name) == S_QUOTE)
			name = car(CDR(name));
		if (entries == ABSENT)
			entries = sym_in("COMMON-LISP-USER", "*CTIL-ENTRIES*");
		if (entries != ABSENT && (SYM_FLAGS(entries) & SF_BOUND))
			for (e = SYM_VALUE(entries); CONSP(e); e = CDR(e))
				if (car(CAR(e)) == name) {
					addr_entry_add(name);
					return CV(fmt("((uint64_t)(uintptr_t)&" PFX "%s)", STR_P(cdr(CAR(e)))), lt_int(0, 64));
				}
		ctil_error(form, "%%ENTRY-ADDRESS: %s is not an entry (define-entry)", SYMBOLP(name) ? SYM_NAME(name) : "?");
	}
	(void)c;
	*handled = 0;
	return CV(NULL, NULL);
}

/* the predicates on constants, folded; the machine, the time, the home directory */
cv lw_env_prim(fctx *c, L form, int *handled)
{
	L op = CAR(form), a = CDR(form);
	nview nv = SYM_NV(op);
	/* build-time folded CL predicates: BOUNDP, FBOUNDP, TYPEP (with DEFTYPE + SATISFIES) */
	if (seq_cl_op(op, NV(BOUNDP)) || seq_cl_op(op, NV(FBOUNDP))) {
		L s;
		if (list_length(a) != 1)
			ctil_error(form, "%s expects 1 argument", SYM_NAME(op));
		s = CAR(a);
		if (!CONSP(s) || CAR(s) != S_QUOTE || !CONSP(CDR(s)) || CDR(CDR(s)) != NIL || !SYMBOLP(CAR(CDR(s))))
			ctil_error(form, "%s at run time requires a quoted symbol", SYM_NAME(op));
		s = CAR(CDR(s));
		if (NV_EQ(nv, NV(BOUNDP)))
			return CV(((SYM_FLAGS(s) & SF_BOUND) || s == T || s == NIL || SYM_HOME(s) == pkg_kw) ? "1" : "0",
				  lt_k(LT_BOOL));
		return CV((SYM_FLAGS(s) & (SF_FBOUND | SF_SPECOP)) ? "1" : "0", lt_k(LT_BOOL));
	}
	if (seq_cl_op(op, NV(TYPEP))) {
		L xf, tyf;
		cv xv;
		if (list_length(a) != 2)
			ctil_error(form, "TYPEP expects 2 arguments");
		xf = CAR(a);
		tyf = CAR(CDR(a));
		if (tyf == T || tyf == NIL) {
			/* T and NIL are self-evaluating type specifiers */
		} else if (CONSP(tyf) && CAR(tyf) == S_QUOTE && CONSP(CDR(tyf)) && CDR(CDR(tyf)) == NIL) {
			tyf = CAR(CDR(tyf));
		} else {
			ctil_error(form, "TYPEP at run time requires a quoted constant type specifier");
		}
		xv = materialise(c, lw(c, xf, 1));
		return lw_typep_eval(c, xv, tyf, form);
	}
	/* standard CL environment and time primitives (#5940) */
	if (seq_cl_op(op, NV(MACHINE_TYPE))) {
		if (a != NIL)
			ctil_error(form, "MACHINE-TYPE takes no arguments");
		return CV("CTIL_MACHINE_TYPE", lt_k(LT_STR));
	}
	if (seq_cl_op(op, NV(MACHINE_VERSION))) {
		if (a != NIL)
			ctil_error(form, "MACHINE-VERSION takes no arguments");
		return CV("CTIL_MACHINE_VERSION", lt_k(LT_STR));
	}
	if (seq_cl_op(op, NV(SOFTWARE_TYPE))) {
		if (a != NIL)
			ctil_error(form, "SOFTWARE-TYPE takes no arguments");
		return CV("CTIL_SOFTWARE_TYPE", lt_k(LT_STR));
	}
	if (seq_cl_op(op, NV(SOFTWARE_VERSION))) {
		if (a != NIL)
			ctil_error(form, "SOFTWARE-VERSION takes no arguments");
		return CV("CTIL_SOFTWARE_VERSION", lt_k(LT_STR));
	}
	if (seq_cl_op(op, NV(LISP_IMPLEMENTATION_TYPE))) {
		if (a != NIL)
			ctil_error(form, "LISP-IMPLEMENTATION-TYPE takes no arguments");
		return CV("CTIL_LISP_IMPL_TYPE", lt_k(LT_STR));
	}
	if (seq_cl_op(op, NV(LISP_IMPLEMENTATION_VERSION))) {
		if (a != NIL)
			ctil_error(form, "LISP-IMPLEMENTATION-VERSION takes no arguments");
		return CV("CTIL_LISP_IMPL_VERSION", lt_k(LT_STR));
	}
	if (seq_cl_op(op, NV(GET_UNIVERSAL_TIME))) {
		if (a != NIL)
			ctil_error(form, "GET-UNIVERSAL-TIME takes no arguments");
		return CV(PFX "host_universal_time()", lt_int(0, 64));
	}
	if (seq_cl_op(op, NV(USER_HOMEDIR_PATHNAME))) {
		if (a != NIL)
			ctil_error(form, "USER-HOMEDIR-PATHNAME takes no arguments");
		return CV(PFX "host_homedir()", lt_k(LT_STR));
	}
	if (seq_cl_op(op, NV(NAMESTRING))) {
		cv x;
		if (list_length(a) != 1)
			ctil_error(form, "NAMESTRING expects 1 argument");
		x = lw(c, CAR(a), 1);
		if (x.t->k != LT_STR)
			ctil_error(form, "NAMESTRING at run time needs a string or pathname");
		return x;
	}
	*handled = 0;
	return CV(NULL, NULL);
}
