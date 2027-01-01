/* locks.c - WEAK-SECTION lowering hook and CORE global reader (src/core/lock.lisp)
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Weak-wait hoisting is in tools/ctil/src/passwait.lisp; weak_walk and DEFLOCK :never checks
 * are in tools/ctil/src/passlock.lisp.
 */
#include "passes.h"

L core_value(const char *name)
{
	L s = sym_in("CORE", name);
	return s != ABSENT && (SYM_FLAGS(s) & SF_BOUND) ? SYM_VALUE(s) : NIL;
}

/* (weak-section (LOCK) form else): the macro gives FORM where the build
 * weakens LOCK and ELSE elsewhere; here FORM is checked (passlock.lisp) before it is lowered */
cv lw_weak_section(fctx *c, L form, int want)
{
	L lock = car(car(CDR(form))), body = car(CDR(CDR(form)));
	L weakened = sym_in("CORE", "LOCK-WEAKENED-P");
	if (weakened == ABSENT ||
	    eval(list3(weakened, list2(S_QUOTE, lock), list2(S_QUOTE, form)), NIL, NIL) == NIL)
		return lw_tail(c, car(CDR(CDR(CDR(form)))), want);
	if (memo_get(form, 7) == ABSENT) {
		pass_weak_check(c, lock, body, c->sp->sym);
		memo_put(form, 7, T);
	}
	return lw_tail(c, body, want);
}
