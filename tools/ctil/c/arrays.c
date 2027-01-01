/* arrays.c - arrays other threads read: an independent loop's memo arrays, the GPU's epochs, atomic elements
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>


/* ---- arrays ------------------------------------------------------------------- */

L indep_memos = NIL;  /* classified pure-function memo arrays ((base . slot) ...) for the current loop */
L all_memo_arrs = NIL; /* all memo arrays classified in this lowering (so helpers emit atomic access too) */
int indep_in_worker;  /* 1 while lowering the outlined worker body (indep_outline) */

/* Epoch counters for read-only global & global-store GPU buffers (Phase 1.5 resident VRAM pools). */
typedef struct gpu_epoch_ent {
	L sym;
	int slot;
	char *cname;
	struct gpu_epoch_ent *next;
} gpu_epoch_ent;

static gpu_epoch_ent *gpu_epochs;

int gpu_epoch_enabled(void)
{
	return ctil_opt.multi_target || ctil_opt.gpu_plan;
}

const char *gpu_epoch_for(L sym, int slot, L form)
{
	gpu_epoch_ent *e;
	gvar *g;
	char *cn;
	if (!gpu_epoch_enabled() || !SYMBOLP(sym))
		return NULL;
	for (e = gpu_epochs; e; e = e->next)
		if (e->sym == sym && e->slot == slot)
			return e->cname;
	g = get_gvar(sym, form);
	cn = slot < 0 ? fmt("ctil_ep_%s", g->cname) : fmt("ctil_ep_%s_%d", g->cname, slot);
	e = ctil_alloc(sizeof *e);
	e->sym = sym;
	e->slot = slot;
	e->cname = ctil_strdup(cn, strlen(cn));
	e->next = gpu_epochs;
	gpu_epochs = e;
	if (ctil_opt.emit_parts > 1 && !lowering_engine) {
		sb_printf(&structs_out, "extern CTIL_PART_VIS uint64_t %s;\n", cn);
		sb_printf(&part0_defs, "CTIL_PART_VIS uint64_t %s = 1;\n", cn);
	} else {
		sb_printf(&structs_out, "static uint64_t %s = 1;\n", cn);
	}
	return cn;
}

/* Match a defstruct slot reader ((%struct-ref obj 'T idx)) or writer ((%struct-set obj 'T idx val)). */
static int fn_is_struct_accessor(L fsym, L *tsym_out, int *slot_out, int *is_set_out)
{
	L fn, body, e, tsym, idxf;
	int is_set = 0;
	if (!SYMBOLP(fsym) || !(SYM_FLAGS(fsym) & SF_FBOUND) || KIND(SYM_FN(fsym)) != K_FN)
		return 0;
	fn = SYM_FN(fsym);
	body = parse_body(FN_BODY(fn), NULL, NULL);
	if (!CONSP(body) || CDR(body) != NIL)
		return 0;
	e = CAR(body);
	for (;;) {
		if (CONSP(e) && SYMBOLP(CAR(e)) && NV_EQ(SYM_NV(CAR(e)), NV(BLOCK)) &&
		    CONSP(CDR(e)) && CONSP(CDR(CDR(e))) && CDR(CDR(CDR(e))) == NIL) {
			e = car(CDR(CDR(e)));
			continue;
		}
		if (CONSP(e) && SYMBOLP(CAR(e)) && NV_EQ(SYM_NV(CAR(e)), NV(THE)) &&
		    CONSP(CDR(e)) && CONSP(CDR(CDR(e)))) {
			e = car(CDR(CDR(e)));
			continue;
		}
		break;
	}
	if (!CONSP(e) || !SYMBOLP(CAR(e)))
		return 0;
	if (NV_EQ(SYM_NV(CAR(e)), NV(pct_STRUCT_REF)))
		is_set = 0;
	else if (NV_EQ(SYM_NV(CAR(e)), NV(pct_STRUCT_SET)))
		is_set = 1;
	else
		return 0;
	tsym = car(CDR(CDR(e)));
	idxf = car(CDR(CDR(CDR(e))));
	if (CONSP(tsym) && CAR(tsym) == S_QUOTE)
		tsym = car(CDR(tsym));
	if (!SYMBOLP(tsym) || !INTP(idxf) || !iv_fits_i64(INT_IV(idxf)))
		return 0;
	if (tsym_out)
		*tsym_out = tsym;
	if (slot_out)
		*slot_out = (int)iv_to_i64(INT_IV(idxf));
	if (is_set_out)
		*is_set_out = is_set;
	return 1;
}

const char *gpu_epoch_of_form(fctx *c, L af, L fenv)
{
	L e = af;
	var *lv;
	if (!gpu_epoch_enabled())
		return NULL;
	while (CONSP(e) && SYMBOLP(CAR(e)) && NV_EQ(SYM_NV(CAR(e)), NV(THE)) && CONSP(CDR(e)) && CONSP(CDR(CDR(e))))
		e = car(CDR(CDR(e)));
	e = mexpand(e, fenv);
	while (CONSP(e) && SYMBOLP(CAR(e)) && NV_EQ(SYM_NV(CAR(e)), NV(THE)) && CONSP(CDR(e)) && CONSP(CDR(CDR(e))))
		e = car(CDR(CDR(e)));
	if (c && SYMBOLP(e) && (lv = find_var(c, e)))
		return lv->ep_name;
	if (SYMBOLP(e) && (SYM_FLAGS(e) & SF_SPECIAL)) {
		gvar *g = get_gvar(e, af);
		if (g->t->k == LT_ARRAY)
			return gpu_epoch_for(e, -1, af);
	}
	if (CONSP(e) && SYMBOLP(CAR(e)) && NV_EQ(SYM_NV(CAR(e)), NV(pct_STRUCT_REF))) {
		L base = car(CDR(e)), tsym = car(CDR(CDR(e))), idxf = car(CDR(CDR(CDR(e))));
		int idx = -1;
		if (CONSP(tsym) && CAR(tsym) == S_QUOTE)
			tsym = car(CDR(tsym));
		if (SYMBOLP(base) && (SYM_FLAGS(base) & SF_SPECIAL) && !(c && find_var(c, base)) &&
		    SYMBOLP(tsym) && const_small(c, idxf, &idx) && idx >= 0) {
			gvar *g = get_gvar(base, af);
			if (g->t->k == LT_STRUCT) {
				lt *st = slot_type(tsym, idx, af);
				if (st && st->k == LT_ARRAY)
					return gpu_epoch_for(base, idx, af);
			}
		}
	}
	if (CONSP(e) && SYMBOLP(CAR(e)) && CONSP(CDR(e)) && CDR(CDR(e)) == NIL) {
		L tsym = NIL;
		int idx = -1, is_set = 0;
		if (fn_is_struct_accessor(CAR(e), &tsym, &idx, &is_set) && !is_set && idx >= 0) {
			L base = car(CDR(e));
			if (SYMBOLP(base) && (SYM_FLAGS(base) & SF_SPECIAL) && !(c && find_var(c, base))) {
				gvar *g = get_gvar(base, af);
				if (g->t->k == LT_STRUCT) {
					lt *st = slot_type(tsym, idx, af);
					if (st && st->k == LT_ARRAY)
						return gpu_epoch_for(base, idx, af);
				}
			}
		}
	}
	return NULL;
}

static void gpu_epoch_bump_arg(fctx *c, L arg)
{
	const char *ep;
	L e;
	if (!gpu_epoch_enabled() || indep_in_worker)
		return;
	ep = gpu_epoch_of_form(c, arg, c->fenv);
	if (ep) {
		emit(c, "++%s;", ep);
		return;
	}
	e = mexpand(arg, c->fenv);
	if (SYMBOLP(e) && (SYM_FLAGS(e) & SF_SPECIAL) && !find_var(c, e)) {
		gvar *g = get_gvar(e, arg);
		if (g->t->k == LT_STRUCT) {
			L sl = struct_slots(g->t->sname);
			int idx = 0;
			for (; CONSP(sl); sl = CDR(sl), idx++) {
				lt *st = slot_type(g->t->sname, idx, arg);
				if (st && st->k == LT_ARRAY) {
					const char *sep = gpu_epoch_for(e, idx, arg);
					if (sep)
						emit(c, "++%s;", sep);
				}
			}
		}
	}
}

void indep_record_memos(L memos)
{
	for (; CONSP(memos); memos = CDR(memos)) {
		L m = CAR(memos), p;
		int seen = 0;
		for (p = all_memo_arrs; CONSP(p); p = CDR(p))
			if (CAR(CAR(p)) == CAR(m) && iv_cmp(INT_IV(CDR(CAR(p))), INT_IV(CDR(m))) == 0)
				seen = 1;
		if (!seen)
			all_memo_arrs = cons(m, all_memo_arrs);
	}
}

int indep_is_memo_arr(fctx *c, L af, L fenv)
{
	L e, p;
	var *lv;
	if (!indep_in_worker && all_memo_arrs == NIL)
		return 0;
	e = mexpand(af, fenv);
	if (c && SYMBOLP(e) && (lv = find_var(c, e)) && lv->memo_arr)
		return 1;
	for (int pass = 0; pass < 2; pass++) {
		L list = pass == 0 ? (indep_in_worker ? indep_memos : NIL) : all_memo_arrs;
		for (p = list; CONSP(p); p = CDR(p)) {
			L base = CAR(CAR(p));
			int slot = (int)iv_to_i64(INT_IV(CDR(CAR(p))));
			if (slot < 0 && e == base)
				return 1;
			if (slot >= 0 && CONSP(e) && SYMBOLP(CAR(e)) && NV_EQ(SYM_NV(CAR(e)), NV(pct_STRUCT_REF)) &&
			    car(CDR(e)) == base && INTP(car(CDR(CDR(CDR(e))))) &&
			    (int)iv_to_i64(INT_IV(car(CDR(CDR(CDR(e)))))) == slot)
				return 1;
		}
	}
	return 0;
}

cv lw_atomic_aref(fctx *c, L form, int set)
{
	L a = CDR(form);
	L af, idxf, vf = ABSENT;
	cv arr, idx;
	char *lv;
	int bits;
	if (!CONSP(a) || !CONSP(CDR(a)) || (set ? (!CONSP(CDR(CDR(a))) || CDR(CDR(CDR(a))) != NIL) : CDR(CDR(a)) != NIL))
		ctil_error(form, "%s takes %d arguments", set ? "ATOMIC-SET-AREF" : "ATOMIC-AREF", set ? 3 : 2);
	af = car(a);
	idxf = car(CDR(a));
	if (set)
		vf = car(CDR(CDR(a)));
	arr = lw(c, af, 1);
	if (arr.t->k != LT_ARRAY)
		ctil_error(form, "%s of %s", set ? "ATOMIC-SET-AREF" : "ATOMIC-AREF", lt_str(arr.t));
	if (arr.t->elem->k != LT_INT || arr.t->elem->bits > 64)
		ctil_error(form, "%s requires an integer array of at most 64 bits",
			   set ? "ATOMIC-SET-AREF" : "ATOMIC-AREF");
	if (!pure_form(c, idxf, 0) || (set && !pure_form(c, vf, 0)))
		arr = materialise(c, arr);
	idx = lw(c, idxf, 1);
	idx = need_int(idx, form);
	if (set && (!pure_form(c, vf, 0) || !pure_form(c, idxf, 0)) && !aref_const_idx_p(c, arr, idxf, NULL))
		idx = materialise(c, idx);
	lv = fmt("(%s)[%s]", arr.e, aref_index_expr(c, arr, idx, idxf, form, set != 0));
	pf_mem(arr.t->elem, set != 0);
	bits = arr.t->elem->bits <= 8 ? 8 : arr.t->elem->bits <= 16 ? 16 : arr.t->elem->bits <= 32 ? 32 : 64;
	if (!set) {
		char *t = newtmp(c, "a");
		if (arr.t->elem->sgn)
			emit(c, "%s %s = (%s)ctil_atomic_load%d_relaxed((const uint%d_t *)&(%s));",
			     lt_ctype(arr.t->elem), t, lt_ctype(arr.t->elem), bits, bits, lv);
		else
			emit(c, "%s %s = ctil_atomic_load%d_relaxed(&(%s));",
			     lt_ctype(arr.t->elem), t, bits, lv);
		return CV(t, arr.t->elem);
	}
	{
		cv v = lw(c, vf, 1);
		char *t = newtmp(c, "t");
		emit(c, "%s %s = %s;", lt_ctype(arr.t->elem), t, conv(c, v, arr.t->elem, form));
		if (arr.t->elem->sgn)
			emit(c, "ctil_atomic_store%d_relaxed((uint%d_t *)&(%s), (uint%d_t)%s);",
			     bits, bits, lv, bits, t);
		else
			emit(c, "ctil_atomic_store%d_relaxed(&(%s), %s);", bits, lv, t);
		{
			const char *ep = gpu_epoch_of_form(c, af, c->fenv);
			if (ep && !indep_in_worker)
				emit(c, "++%s;", ep);
		}
		return CV("0", lt_k(LT_NIL));
	}
}

/* a load of the array element LV of the array form AF: its value's variable, when other threads write it (a memo
 * array of an independent loop), else NULL */
char *pass_load(fctx *c, L af, const char *lv, lt *elem)
{
	char *t;
	if (!indep_is_memo_arr(c, af, c->fenv))
		return NULL;
	t = newtmp(c, "m");
	emit(c, "%s %s = CTIL_MEMO_LOAD(&(%s));", lt_ctype(elem), t, lv);
	return t;
}

/* the store of E there: 1 when it is made here; ELEM is E's cast, or NULL */
int pass_store(fctx *c, L af, const char *lv, const char *e, lt *elem)
{
	if (!indep_is_memo_arr(c, af, c->fenv))
		return 0;
	if (elem)
		emit(c, "CTIL_MEMO_STORE(&(%s), (%s)(%s));", lv, lt_ctype(elem), e);
	else
		emit(c, "CTIL_MEMO_STORE(&(%s), %s);", lv, e);
	return 1;
}

/* the array of the form AF is written: the GPU's copy of it is old */
void pass_stored(fctx *c, L af)
{
	const char *ep = gpu_epoch_of_form(c, af, c->fenv);
	if (ep && !indep_in_worker)
		emit(c, "++%s;", ep);
}

/* the variable V is bound to the value of the form INIT */
void pass_bind(fctx *c, var *v, L init)
{
	if (indep_is_memo_arr(c, init, c->fenv))
		v->memo_arr = 1;
	v->ep_name = gpu_epoch_of_form(c, init, c->fenv);
}

/* the function FSYM (ABSENT: a host's) is called with the forms ARGS, whose arrays it may write */
void pass_args(fctx *c, L fsym, L args)
{
	if (fsym != ABSENT && fn_is_struct_accessor(fsym, NULL, NULL, NULL))
		return;
	for (; CONSP(args); args = CDR(args))
		gpu_epoch_bump_arg(c, CAR(args));
}
