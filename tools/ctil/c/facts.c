/* facts.c - the facts of a body, counted as it is lowered, for the plan of a loop and a function's section
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>
#define PF_MAX 0xFFFFFu /* a count saturates there (the engine's +PLNK-FACT-MAX+) */

pfacts *pf_cur;          /* the facts being counted, or NULL */
int pf_depth;            /* inner loops of no constant count around the form, in them */
uint32_t pf_mult = 1;    /* the constant counts of the inner loops around it, multiplied */
static uint32_t pf_const_next;  /* a DOTIMES of a constant count: the count, for its TAGBODY */
static L pf_counted = ABSENT;   /* a form a modular lowering counted (lw_mod): not again in lw_one */

uint32_t pf_sat(uint64_t x) { return x > PF_MAX ? PF_MAX : (uint32_t)x; }

static void pf_add_at(int cls, int depth, uint64_t n)
{
	uint32_t *at;
	if (!pf_cur || !n)
		return;
	at = &pf_cur->n[cls][depth > PF_DEPTHS - 1 ? PF_DEPTHS - 1 : depth];
	*at = pf_sat((uint64_t)*at + (uint64_t)pf_sat(n) * pf_mult);
}

void pf_add(int cls, uint64_t n) { pf_add_at(cls, pf_depth, n); }

static void pf_width(int bits)
{
	if (pf_cur && bits > 0 && (uint32_t)bits > pf_cur->wmax)
		pf_cur->wmax = bits > 64 ? 64 : (uint32_t)bits;
}

/* a load (STORE 0) or a store (1) of a value of type T */
void pf_mem(lt *t, int store)
{
	int bits = 64;
	if (!pf_cur || !t)
		return;
	if (t->k == LT_INT)
		bits = t->bits;
	else if (t->k == LT_F32 || t->k == LT_KW)
		bits = 32;
	else if (t->k == LT_BOOL)
		bits = 8;
	pf_width(t->k == LT_STRUCT || t->k == LT_ARRAY ? 0 : bits);
	pf_add((store ? PF_STORE8 : PF_LOAD8) + (bits <= 8 ? 0 : bits <= 16 ? 1 : bits <= 32 ? 2 : 3), 1);
}

/* the facts of FROM, as met DEPTH loops deeper, into the facts being counted */
void pf_merge(const pfacts *from, int depth)
{
	int k, d;
	if (!pf_cur || !from)
		return;
	for (k = 0; k < PF_CLASSES; k++)
		for (d = 0; d < PF_DEPTHS; d++)
			pf_add_at(k, pf_depth + depth + d, from->n[k][d]);
	pf_width((int)from->wmax);
}

/* a primitive form OP lowered in place, of result type T */
static void pf_prim(const char *op, lt *t)
{
	static const char *const alu[] = {"+", "-", "1+", "1-", "LOGAND", "LOGIOR", "LOGXOR", "LOGNOT", "LOGANDC1",
					  "LOGANDC2", "LOGORC1", "LOGORC2", "LOGNAND", "LOGNOR", "LOGEQV", "MIN",
					  "MAX", "ABS", "LOGCOUNT", "INTEGER-LENGTH", "FLOAT", 0};
	static const char *const cmp[] = {"IF", "=", "/=", "<", ">", "<=", ">=", "EQ", "EQL", "ZEROP", "PLUSP",
					  "MINUSP", "ODDP", "EVENP", "NOT", "NULL", "LOGBITP", "LOGTEST", "CASE", 0};
	static const char *const div[] = {"/", "FLOOR", "TRUNCATE", "CEILING", "ROUND", "MOD", "REM", 0};
	static const char *const sh[] = {"ASH", "LDB", "DPB", 0};
	int fl = t && (t->k == LT_F32 || t->k == LT_F64), i, cls = -1;
	if (!pf_cur)
		return;
	for (i = 0; cmp[i] && cls < 0; i++)
		if (!strcmp(op, cmp[i]))
			cls = PF_BRANCH;
	for (i = 0; alu[i] && cls < 0; i++)
		if (!strcmp(op, alu[i]))
			cls = fl ? PF_FADD : PF_ALU;
	if (cls < 0 && !strcmp(op, "*"))
		cls = fl ? PF_FMUL : PF_MUL;
	for (i = 0; div[i] && cls < 0; i++)
		if (!strcmp(op, div[i]))
			cls = fl ? PF_FDIV : PF_DIV;
	for (i = 0; sh[i] && cls < 0; i++)
		if (!strcmp(op, sh[i]))
			cls = PF_SHIFT;
	if (cls < 0)
		return;
	if (t && t->k == LT_INT && t->bits > 64 && cls != PF_BRANCH)
		cls = PF_WIDE;
	if (t && t->k == LT_INT && cls != PF_BRANCH)
		pf_width(t->bits);
	else if (fl)
		pf_width(t->k == LT_F32 ? 32 : 64);
	pf_add(cls, 1);
}

static uint32_t model_l1i_bytes(void)
{
	L cpu = sym_in("CORE", "*COST-CPU*");
	L mods = sym_in("CORE", "*MODELS*");
	if (cpu == ABSENT || mods == ABSENT)
		return 32768u;
	if (!(SYM_FLAGS(cpu) & SF_BOUND) || !(SYM_FLAGS(mods) & SF_BOUND))
		return 32768u;
	L name = SYM_VALUE(cpu), l;
	if (!SYMBOLP(name))
		return 32768u;
	for (l = SYM_VALUE(mods); CONSP(l); l = CDR(l)) {
		L e = CAR(l);
		if (CONSP(e) && SYMBOLP(CAR(e)) && !strcmp(SYM_NAME(CAR(e)), SYM_NAME(name))) {
			L p = CDR(e);
			while (CONSP(p) && CONSP(CDR(p))) {
				if (SYMBOLP(CAR(p)) && !strcmp(SYM_NAME(CAR(p)), "ICACHE-BYTES")) {
					L val = CAR(CDR(p));
					if (INTP(val) && iv_fits_i64(INT_IV(val))) {
						int64_t v = iv_to_i64(INT_IV(val));
						if (v >= 4096 && v <= 1048576)
							return (uint32_t)v;
					}
					break;
				}
				p = CDR(CDR(p));
			}
			break;
		}
	}
	return 32768u;
}

typedef struct hot_cand {
	spec *s;
	uint64_t score;
	uint32_t est_bytes;
} hot_cand;

static int hot_cand_cmp(const void *a, const void *b)
{
	const hot_cand *x = a, *y = b;
	if (x->score != y->score)
		return x->score > y->score ? -1 : 1;
	if (x->s->id != y->s->id)
		return x->s->id < y->s->id ? -1 : 1;
	return 0;
}

void assign_spec_sections(spec **esps, L *ecnames, int nent)
{
	uint32_t icache = model_l1i_bytes();
	uint32_t total_budget = (icache * 3u) / 4u; /* 75% of L1i (24 KiB on 32 KiB L1i) */
	uint32_t per_fn_budget = icache / 4u;       /* 25% of L1i (core:hot-section-placement) */
	uint32_t uop_budget = 2048u;                /* uop-cache budget (core:hot-section-placement) */
	size_t ncand = 0, cap = 0;
	hot_cand *cands = NULL;
	spec *s;
	for (s = specs; s; s = s->next) {
		int is_main = 0, k, d;
		int is_cold = core_list_has("*CTIL-COLD-FNS*", s->sym);
		int is_hot = core_alist_u32("*CTIL-HOT-FNS*", s->sym, NULL);
		uint64_t loops = 0, total_ops = 0, loop_ops = 0;
		size_t clen = s->code ? strlen(s->code) : 0;
		uint32_t est_bytes = (uint32_t)(clen / 12u) + 32u;
		uint32_t est_uops;
		if (clen > 5u * 1024u * 1024u)
			fprintf(stderr, "ctil: warning: %s has %zu bytes of C in one function\n", s->cname, clen);
		for (k = 0; k < nent; k++) {
			if (esps[k] == s && !strcmp(STR_P(ecnames[k]), "main")) {
				is_main = 1;
				break;
			}
		}
		if (s->facts) {
			for (d = 0; d < PF_DEPTHS; d++)
				loops += s->facts->n[PF_LOOP][d];
			for (k = 0; k < PF_CLASSES; k++) {
				if (k == PF_CALL || k == PF_HOST || k == PF_LOOP)
					continue;
				uint64_t d0 = s->facts->n[k][0];
				uint64_t d1 = s->facts->n[k][1];
				uint64_t d2 = s->facts->n[k][2];
				total_ops += d0 + d1 + d2;
				loop_ops += d0 + 4u * d1 + 16u * d2;
			}
		}
		est_uops = (uint32_t)(total_ops + loops * 4u + 8u);
		s->sec_cls = 0;
		if (is_cold || (s->has_text_host && loops == 0 && !is_hot)) {
			s->sec_cls = -1;
			continue;
		}
		if ((is_hot || (!is_main && !s->has_text_host && loops > 0)) &&
		    est_bytes <= per_fn_budget && est_uops <= uop_budget) {
			uint64_t score = (is_hot ? (UINT64_C(1) << 48) : UINT64_C(0)) +
					 ((loop_ops + 1u) * 256u) / (est_bytes ? est_bytes : 1u);
			if (ncand == cap) {
				cap = cap ? cap * 2 : 32;
				cands = realloc(cands, cap * sizeof *cands);
				if (!cands) {
					fputs("ctil: out of memory\n", stderr);
					exit(2);
				}
			}
			cands[ncand].s = s;
			cands[ncand].score = score;
			cands[ncand].est_bytes = est_bytes;
			ncand++;
		}
	}
	if (ncand > 1)
		qsort(cands, ncand, sizeof *cands, hot_cand_cmp);
	{
		uint32_t used = 0;
		size_t i;
		for (i = 0; i < ncand; i++) {
			if (used + cands[i].est_bytes <= total_budget) {
				cands[i].s->sec_cls = 1;
				used += cands[i].est_bytes;
			}
		}
	}
	free(cands);
}

const char *pass_spec_attr(const spec *s)
{
	if (s->sec_cls < 0)
		return "CTIL_COLD_FN ";
	if (s->sec_cls > 0)
		return "CTIL_HOT_SECTION ";
	return "";
}

/* ---- where the core counts (pass.h) ------------------------------------------------------ */

void pf_mod(L form, int n)
{
	if (pf_cur) {
		pf_prim(SYM_NAME(CAR(form)), lt_int(0, n));
		pf_counted = form;
	}
}

void pf_form(L form, int handled, lt *t)
{
	if (handled && pf_cur && SYMBOLP(CAR(form)) && form != pf_counted)
		pf_prim(SYM_NAME(CAR(form)), t);
	if (form == pf_counted)
		pf_counted = ABSENT;
}

void pf_host(void) { pf_add(PF_HOST, 1); }

/* a call of S, and what S does (none known yet while it is being lowered) */
void pf_call(const spec *s)
{
	pf_add(PF_CALL, 1);
	if (s->state != 1)
		pf_merge(s->facts, 0);
}

static void cg_add_edge(spec *caller, spec *callee, uint8_t flags)
{
	uint32_t i, id;
	if (!caller || !callee)
		return;
	if (caller == callee)
		callee->is_recursive = 1;
	id = callee->id;
	for (i = 0; i < caller->cg_n; i++) {
		if (caller->cg_callees[i] == id) {
			caller->cg_flags[i] |= flags;
			return;
		}
	}
	if (caller->cg_n == caller->cg_cap) {
		uint32_t ncap = caller->cg_cap ? caller->cg_cap * 2u : 8u;
		uint32_t *nc = realloc(caller->cg_callees, (size_t)ncap * sizeof *nc);
		uint8_t *nf = realloc(caller->cg_flags, (size_t)ncap * sizeof *nf);
		if (!nc || !nf) {
			fputs("ctil: out of memory\n", stderr);
			exit(2);
		}
		caller->cg_callees = nc;
		caller->cg_flags = nf;
		caller->cg_cap = ncap;
	}
	caller->cg_callees[caller->cg_n] = id;
	caller->cg_flags[caller->cg_n] = flags;
	caller->cg_n++;
}

void pass_cg_call(spec *caller, spec *callee, int has_const_arg)
{
	int in_loop = (pf_depth > 0 || pf_mult > 1 || indep_depth > 0);
	cg_add_edge(caller, callee,
		    (uint8_t)((in_loop ? CG_IN_LOOP : 0u) |
			      (has_const_arg ? CG_CONST_ARG : 0u) |
			      ((in_loop && has_const_arg) ? CG_LOOP_CONST : 0u)));
}

/* a loop of COUNT passes (0: not known) starts; pf_leave ends it */
pf_at pf_loop(uint64_t count)
{
	pf_at at = {pf_depth, pf_mult};
	if (pf_cur) {
		pf_add(PF_LOOP, 1);
		if (count)
			pf_mult = pf_sat((uint64_t)pf_mult * pf_sat(count));
		else
			pf_depth++;
	}
	return at;
}

void pf_leave(pf_at at)
{
	pf_depth = at.depth;
	pf_mult = at.mult;
}

/* the next TAGBODY is a loop of COUNT passes */
void pf_next_loop(uint64_t count)
{
	if (pf_cur && count)
		pf_const_next = pf_sat(count);
}

/* a TAGBODY with tags is a loop (a GO back to one), of DOTIMES's constant count or of none */
pf_at pf_tagbody(int ntags)
{
	pf_at at = {pf_depth, pf_mult};
	uint32_t count = pf_const_next;
	pf_const_next = 0;
	return ntags ? pf_loop(count) : at;
}

/* the facts as they are, for a lowering that may be given up */
struct pfacts *pf_save(void)
{
	pfacts *f;
	if (!pf_cur)
		return NULL;
	f = ctil_step_alloc(sizeof *f);
	*f = *pf_cur;
	return f;
}

void pf_restore(struct pfacts *f)
{
	if (pf_cur)
		*pf_cur = *f;
}

/* what the lowering of a function's body sets, saved while a function it calls is lowered */
typedef struct pass_fn {
	sbuf par, *save_par;
	int count, indep;
	pfacts *facts;
	int depth;
	uint32_t mult, next_count;
	struct pass_fn *up;
} pass_fn;
static pass_fn *pass_fn_top;
static pass_fn *pass_fn_free;

void pass_fn_begin(spec *s)
{
	pass_fn *f;
	if (pass_fn_free) {
		f = pass_fn_free;
		pass_fn_free = f->up;
	} else {
		f = ctil_alloc(sizeof *f);
	}
	memset(f, 0, sizeof *f);
	f->save_par = par_out;
	f->count = par_count;
	f->indep = indep_depth;
	f->facts = pf_cur;
	f->depth = pf_depth;
	f->mult = pf_mult;
	f->next_count = pf_const_next;
	f->up = pass_fn_top;
	pass_fn_top = f;
	if (!s->facts)
		s->facts = ctil_alloc(sizeof *s->facts);
}

/* a pass over the body starts: the facts of the last one stay */
void pass_fn_pass(spec *s)
{
	pass_fn_top->par.n = 0;
	if (pass_fn_top->par.p)
		pass_fn_top->par.p[0] = 0;
	par_out = &pass_fn_top->par;
	par_count = 0;
	indep_depth = 0;
	memset(s->facts, 0, sizeof *s->facts);
	s->has_text_host = 0;
	s->cg_n = 0;
	pf_cur = s->facts;
	pf_depth = 0;
	pf_mult = 1;
	pf_const_next = 0;
}

/* the last pass is over */
void pass_fn_done(spec *s)
{
	free(s->par);
	s->par = pass_fn_top->par.n ? sb_hold(&pass_fn_top->par) : NULL;
}

void pass_fn_end(void)
{
	pass_fn *f = pass_fn_top;
	free(f->par.p);
	par_out = f->save_par;
	par_count = f->count;
	indep_depth = f->indep;
	pf_cur = f->facts;
	pf_depth = f->depth;
	pf_mult = f->mult;
	pf_const_next = f->next_count;
	pass_fn_top = f->up;
	f->up = pass_fn_free;
	pass_fn_free = f;
}
