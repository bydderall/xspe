/* text.c - C lowering of the console text primitives (docs/ctil.md, "Text")
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Output run rewriting (FORMAT, WRITE-STRING, text hosts) is in tools/ctil/src/passtext.lisp.
 */
#include "passes.h"

#include <stdlib.h>
#include <string.h>

static char *text_host_c(const char *name) { return mangle(PFX "host_", make_symbol(name)); }

/* the primitives of a run's form (passtext.lisp) */
cv lw_text_prim(fctx *c, L form, const char *n, nview nv, int *handled)
{
	L a = CDR(form);
	*handled = 1;
	if (NV_EQ(nv, NV(pct_TEXT_BUFFER))) {
		int k;
		lt *t;
		char *name;
		if (!const_small(c, car(a), &k) || k < 1)
			ctil_error(form, "%%TEXT-BUFFER needs a constant size");
		t = lt_new(LT_ARRAY);
		t->elem = lt_int(0, 8);
		t->n = k;
		t->local = 1;
		name = newtmp(c, "tb");
		emit(c, "uint8_t %s[%d];", name, k);
		return CV(name, t);
	}
	if (NV_EQ(nv, NV(pct_TEXT_LIT))) {
		L s = car(a);
		emit(c, "%s(%s, %zu);", text_host_c("WRITE-BUF"), c_string(s), (size_t)STR_N(s));
		return CV(NULL, lt_k(LT_NONE));
	}
	if (NV_EQ(nv, NV(pct_TEXT_WRITE))) {
		/* an empty buffer is not written: a run whose pieces were all strings written from their own storage */
		cv b = lw(c, car(a), 1), at = lw(c, car(CDR(a)), 1);
		emit(c, "if (%s) %s((const char *)(%s), (uint32_t)(%s));", at.e, text_host_c("WRITE-BUF"), b.e, at.e);
		return CV(NULL, lt_k(LT_NONE));
	}
	if (NV_EQ(nv, NV(pct_TEXT_CONST))) {
		cv b = lw(c, car(a), 1), at = lw(c, car(CDR(a)), 1);
		L s = car(CDR(CDR(a)));
		emit(c, "memcpy((%s) + (%s), %s, %zu);", b.e, at.e, c_string(s), (size_t)STR_N(s));
		return CV(fmt("((uint32_t)(%s + %zu))", at.e, (size_t)STR_N(s)), lt_int(0, 32));
	}
	if (NV_EQ(nv, NV(pct_TEXT_BYTE))) {
		cv b = lw(c, car(a), 1), at = lw(c, car(CDR(a)), 1), x = lw(c, car(CDR(CDR(a))), 1);
		need_int(x, form);
		emit(c, "(%s)[%s] = CTIL_EXEC_BYTE(%s);", b.e, at.e, to_dom(x, 0, form));
		return CV(fmt("((uint32_t)(%s + 1))", at.e), lt_int(0, 32));
	}
	if (NV_EQ(nv, NV(pct_TEXT_CODE))) {
		/* an ASCII byte as the kit's own text has it: a value, which an ordinary store writes at an index it checks */
		cv x = lw(c, car(a), 1);
		need_int(x, form);
		if (x.t->k != LT_INT || x.t->sgn || x.t->bits > 8)
			ctil_error(form, "%%TEXT-CODE needs an unsigned byte");
		return CV(fmt("CTIL_EXEC_BYTE(%s)", x.e), lt_int(0, 8));
	}
	if (NV_EQ(nv, NV(pct_TEXT_FRESH))) {
		cv b = lw(c, car(a), 1), at = lw(c, car(CDR(a)), 1);
		char *r = newtmp(c, "ta");
		emit(c, "uint32_t %s = %s;", r, at.e);
		emit(c, "if (%s == 0) %s(); else if ((%s)[%s - 1] != (uint8_t)'\\n') (%s)[%s++] = (uint8_t)'\\n';", r,
		     text_host_c("FRESH-LINE"), b.e, r, b.e, r);
		return CV(r, lt_int(0, 32));
	}
	if (NV_EQ(nv, NV(pct_TEXT_WIDTH))) {
		cv v = materialise(c, lw(c, car(a), 1));
		int mx;
		need_int(v, form);
		if (!const_small(c, car(CDR(a)), &mx))
			ctil_error(form, "%%TEXT-WIDTH needs a constant bound");
		/* a width whose type cannot pass the bound needs no check */
		if (v.t->k != LT_INT || v.t->sgn || v.t->bits > 63 || ((uint64_t)1 << v.t->bits) - 1 > (uint64_t)mx)
			emit(c, "if ((uint64_t)(%s) > %d) " PFX "trap(\"format: a ~V width above %d\", %s);", to_dom(v, 0, form),
			     mx, mx, where(form));
		return CV(fmt("((uint32_t)(%s))", to_dom(v, 0, form)), lt_int(0, 32));
	}
	if (NV_EQ(nv, NV(pct_TEXT_A))) {
		cv b = lw(c, car(a), 1), at = lw(c, car(CDR(a)), 1), x = lw(c, car(CDR(CDR(a))), 1);
		if (x.t->k == LT_STR) {
			emit(c, "if (%s) %s((const char *)(%s), (uint32_t)(%s));", at.e, text_host_c("WRITE-BUF"), b.e, at.e);
			emit(c, "%s(%s);", text_host_c("WRITE-STRING"), x.e);
			return CV("0", lt_int(0, 32));
		}
		if (x.t->k == LT_INT || x.t->k == LT_BOOL) {
			/* the hook's form, the same object on each pass (the fixpoint keys types by form identity) */
			L hs = sym_in("CORE", "%TEXT-DIRECTIVE"), m = memo_get(form, 22), tmp, f;
			var *saved = c->vars, *v;
			cv r;
			if (m == ABSENT) {
				tmp = make_symbol("TEXT-X");
				f = apply_fn(SYM_FN(hs), cons(intern(":D"), cons(tmp, cons(mk_int64(10), cons(mk_int64(0),
				                                                       cons(mk_int64(' '), list2(car(a), car(CDR(a)))))))));
				m = cons(tmp, f);
				memo_put(form, 22, m);
			}
			tmp = CAR(m);
			f = CDR(m);
			x = materialise(c, x);
			v = bind_local(c, tmp, x.t, 1, ABSENT);
			emit(c, "%s %s = %s;", lt_ctype(x.t), v->c, x.e);
			r = lw(c, f, 1);
			c->vars = saved;
			return r;
		}
		ctil_error(form, "~A or PRINC at run time of %s: a string or an integer is lowered", lt_str(x.t));
	}
	*handled = 0;
	return CV(NULL, NULL);
}
