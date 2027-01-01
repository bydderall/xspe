/* seqviews.c - C lowering hooks for %SEQ-TRAP, %SEQ-NO-ALIAS, %SEQ-BOUNDS (views & fusion are in passseq.lisp)
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

int64_t seq_i64_of(L x, L form)
{
	if (IMMP(x))
		return ctil_imm_decode(x);
	if (!INTP(x) || !iv_fits_i64(INT_IV(x)))
		ctil_error(form, "integer expected in type specifier");
	return iv_to_i64(INT_IV(x));
}

int seq_cl_op(L x, nview nv)
{
	return SYMBOLP(x) && SYM_HOME(x) == pkg_cl && NV_EQ(SYM_NV(x), nv);
}

/* the sequence views' own primitives (%SEQ-TRAP, %SEQ-NO-ALIAS, %SEQ-BOUNDS), and fused consumers (passseq.lisp) */
cv lw_seq_prim(fctx *c, L form, int want, int *handled)
{
	L op = CAR(form), a = CDR(form);
	nview nv = SYM_NV(op);
	if (NV_EQ(nv, NV(pct_SEQ_TRAP))) {
		L msg = car(a);
		emit(c, PFX "trap(%s, %s);",
		     STRP(msg) ? c_string(msg) : "\"REDUCE of empty sequence without :INITIAL-VALUE\"", where(form));
		return CV("0", lt_k(LT_BOT));
	}
	if (NV_EQ(nv, NV(pct_SEQ_NO_ALIAS))) {
		cv x = lw(c, car(a), 1), y = lw(c, car(CDR(a)), 1);
		if (x.t->k != LT_ARRAY || y.t->k != LT_ARRAY)
			ctil_error(form, "%%SEQ-NO-ALIAS expects array operands");
		emit(c, "if ((const void *)(%s) == (const void *)(%s)) " PFX
			"trap(\"sequence destination aliases input\", %s);",
		     x.e, y.e, where(form));
		return CV("0u", lt_int(0, 1));
	}
	if (NV_EQ(nv, NV(pct_SEQ_BOUNDS))) {
		L sf = car(a), ef = car(CDR(a)), lf = car(CDR(CDR(a)));
		iv ks, ke, kl;
		cv s = materialise(c, lw(c, sf, 1));
		cv e = materialise(c, lw(c, ef, 1));
		cv l = materialise(c, lw(c, lf, 1));
		if (s.t->k != LT_INT || e.t->k != LT_INT || l.t->k != LT_INT || s.t->bits > 64 || e.t->bits > 64 ||
		    l.t->bits > 64)
			ctil_error(form, "sequence bounds must be 64-bit integers");
		if (const_int(c, sf, &ks) && const_int(c, ef, &ke) && const_int(c, lf, &kl) && iv_fits_i64(ks) &&
		    iv_fits_i64(ke) && iv_fits_i64(kl)) {
			int64_t sv = iv_to_i64(ks), ev = iv_to_i64(ke), lv = iv_to_i64(kl);
			if (sv < 0 || ev < sv || ev > lv)
				emit(c, PFX "trap(\"sequence bounds out of range\", %s);", where(form));
			return CV("0u", lt_int(0, 1));
		}
		{
			sbuf cond = {0, 0, 0};
			int any = 0;
			if (s.t->sgn) {
				sb_printf(&cond, "((int64_t)(%s) < 0)", s.e);
				any = 1;
			}
			if (e.t->sgn) {
				if (any)
					sb_add(&cond, " || ");
				sb_printf(&cond, "((int64_t)(%s) < 0)", e.e);
				any = 1;
			}
			if (any)
				sb_add(&cond, " || ");
			sb_printf(&cond, "((uint64_t)(%s) > (uint64_t)(%s)) || ((uint64_t)(%s) > (uint64_t)(%s))", s.e,
				  e.e, e.e, l.e);
			emit(c, "if (%s) " PFX "trap(\"sequence bounds out of range\", %s);", sb_take(&cond),
			     where(form));
		}
		return CV("0u", lt_int(0, 1));
	}
	{
		L r = pass_seq_op(c, form);
		if (r != ABSENT) {
			lowered_as(form, r);
			return lw_tail(c, r, want);
		}
	}
	*handled = 0;
	return CV(NULL, NULL);
}
