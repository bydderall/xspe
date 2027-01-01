/* kit.c - a kit as C files: parts, thread-local and host globals, large zeroed globals
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>

static int in_state(L sym, L parts)
{
	for (; CONSP(parts); parts = CDR(parts)) {
		L p = CAR(parts);
		if (p == sym)
			return 1;
		if (STRP(p) && SYM_HOME(sym) && !strcmp(SYM_HOME(sym)->name, STR_P(p)))
			return 1;
	}
	return 0;
}

/* the storage class of the host's variable G */
static const char *host_var_storage(const gvar *g)
{
	return g->is_tls ? (g->is_volatile ? "CTIL_TLS volatile " : "CTIL_TLS ") : g->is_volatile ? "volatile " : "";
}


sbuf part0_defs; /* definitions for split-TU mode (--emit-parts > 1): ctil_ep_*, pgo_*, pgg_*, pgtab */

void ctil_part_path(const char *out, int part, char *buf, size_t cap)
{
	size_t len = strlen(out), stem = len;
	if (part == 0) {
		snprintf(buf, cap, "%s", out);
		return;
	}
	if (len >= 5 && !strcmp(out + len - 5, "_p0.c"))
		stem = len - 5;
	else if (len >= 2 && !strcmp(out + len - 2, ".c"))
		stem = len - 2;
	if (part < 0)
		snprintf(buf, cap, "%.*s_shared.h", (int)stem, out);
	else
		snprintf(buf, cap, "%.*s_p%d.c", (int)stem, out, part);
}

/* elements I and J of vector V (of either kind) are the same leaf of type T (leaf_same) */
static int elt_same(L v, size_t i, size_t j, lt *t)
{
	if (KIND(v) == K_PVEC && pv_raw(v, t)) {
		size_t w;
		if (!PVEC_DIRTY(v) || !PVEC_P(v))
			return 1;
		w = pv_size(PVEC_TYPE(v));
		return !memcmp((const char *)PVEC_P(v) + i * w, (const char *)PVEC_P(v) + j * w, w);
	}
	return leaf_same(arr_ref(v, i), arr_ref(v, j), t);
}

/* A large global that is mostly zeros (a framebuffer, a table in a struct) is not written out
 * as an initialiser: C would put all its bytes in .data, in the binary and in memory at load.
 * It is zero (.bss), and a constructor stores its nonzero leaves. A run of GZERO_RUN or more
 * equal nonzero leaves of an array is one loop there, one store against GZERO_MAX: a table
 * filled with one value (a cache's empty tags, an erased memory card) would otherwise be one
 * initialiser per element, and the C file hundreds of megabytes. A shorter run, as in a
 * state's arrays of a few slots, stays single stores. */
#define GZERO_MIN 65536 /* leaves */
#define GZERO_MAX 4096	/* nonzero leaves */
#define GZERO_RUN 64	/* equal leaves */

/* the leaves of type T, at most LIMIT (then LIMIT) */
static long leaves_of(lt *t, long limit)
{
	long n = 0;
	if (t->k == LT_ARRAY) {
		long e = leaves_of(t->elem, limit);
		return e != 0 && t->n > limit / e ? limit : e * t->n;
	}
	if (t->k == LT_STRUCT) {
		L sl;
		for (sl = struct_slots(t->sname); CONSP(sl) && n < limit; sl = CDR(sl)) {
			lt *st = lt_parse(car(CDR(CDR(CAR(sl)))), CAR(sl));
			n += leaves_of(st, limit - n);
		}
		return n < limit ? n : limit;
	}
	return 1;
}

/* whether leaves A and B of scalar type T write the same C: two integers of one value, two
 * booleans both true or both false, two floats of one bit pattern. A value of another kind
 * equals nothing, so gzero_stores meets it alone and refuses it. */
int leaf_same(L a, L b, lt *t)
{
	switch (t->k) {
	case LT_INT:
		return !is_wide_t(t) && INTP(a) && INTP(b) && (a == b || iv_eq(INT_IV(a), INT_IV(b)));
	case LT_BOOL:
		return (a == NIL) == (b == NIL);
	case LT_F32:
	case LT_F64: {
		double x, y;
		if ((KIND(a) != K_FLT && !INTP(a)) || (KIND(b) != K_FLT && !INTP(b)))
			return 0;
		x = KIND(a) == K_FLT ? FLT_V(a) : iv_to_double(INT_IV(a));
		y = KIND(b) == K_FLT ? FLT_V(b) : iv_to_double(INT_IV(b));
		return memcmp(&x, &y, sizeof x) == 0;
	}
	default:
		return 0;
	}
}

/* the stores of the nonzero leaves of value V of type T at LHS into B; -> their count, or -1
 * for a value this does not take (wide integers, a vector of another length than T's, more
 * than GZERO_MAX) */
static long gzero_stores(sbuf *b, const char *lhs, L v, lt *t, L sname, long count, L form)
{
	switch (t->k) {
	case LT_INT:
		if (!INTP(v) || is_wide_t(t))
			return -1;
		if (v == CTIL_IMM_BIT || (!IMMP(v) && iv_sign(INT_IV(v)) == 0))
			return count;
		if (count >= GZERO_MAX)
			return -1;
		sb_printf(b, "\t%s = ", lhs);
		emit_init(b, v, t, form);
		sb_add(b, ";\n");
		return count + 1;
	case LT_BOOL:
		if (v == NIL)
			return count;
		if (count >= GZERO_MAX)
			return -1;
		sb_printf(b, "\t%s = 1;\n", lhs);
		return count + 1;
	case LT_F32:
	case LT_F64: {
		double d = KIND(v) == K_FLT ? FLT_V(v) : iv_to_double(INT_IV(v));
		if (d == 0.0 && !signbit(d))
			return count;
		if (count >= GZERO_MAX)
			return -1;
		sb_printf(b, "\t%s = ", lhs);
		emit_init(b, v, t, form);
		sb_add(b, ";\n");
		return count + 1;
	}
	case LT_STRUCT: {
		slayout *ly;
		int i;
		if (sname == ABSENT)
			sname = t->sname;
		if (KIND(v) != K_STRUCT)
			return -1;
		ly = get_slayout(sname);
		if (ly->parent != NIL) {
			/* the parent's part, from the first slots: SNAME, not V's type, says the layout */
			count = gzero_stores(b, fmt("%s.base", lhs), v, t, ly->parent, count, form);
			if (count < 0)
				return -1;
		}
		for (i = ly->np; i < ly->nslots; i++) {
			lt *st = ly->slots[i].t;
			L sv = STRUCT_SLOTS(v)[i];
			/* fast-skip zero scalar slots without fmt() allocation */
			if (st->k == LT_INT && sv == CTIL_IMM_BIT && !is_wide_t(st))
				continue;
			if (st->k == LT_BOOL && sv == NIL)
				continue;
			count = gzero_stores(b, fmt("%s.%s", lhs, ly->slots[i].fname), sv, st,
					     st->k == LT_STRUCT ? st->sname : ABSENT, count, form);
			if (count < 0)
				return -1;
		}
		return count;
	}
	case LT_ARRAY: {
		long i, j, n;
		if (KIND(v) == K_STR) {
			/* another length is emit_init's to refuse */
			if ((long)STR_N(v) != t->n)
				return -1;
			for (i = 0; i < t->n; i = j) {
				unsigned char c = (unsigned char)STR_P(v)[i];
				for (j = i + 1; j < t->n && (unsigned char)STR_P(v)[j] == c; j++)
					;
				if (c == 0)
					continue;
				if (j - i >= GZERO_RUN) {
					if (count >= GZERO_MAX)
						return -1;
					sb_printf(b, "\tfor (size_t i = %ld; i < %ld; i++)\n\t\t%s[i] = %u;\n", i, j, lhs, c);
					count++;
					continue;
				}
				for (; i < j; i++) {
					if (count >= GZERO_MAX)
						return -1;
					sb_printf(b, "\t%s[%ld] = %u;\n", lhs, i, c);
					count++;
				}
			}
			return count;
		}
		if (!arrp(v) || (long)arr_n(v) != t->n)
			return -1;
		n = t->n;
		if (KIND(v) == K_PVEC && (t->elem->k == LT_INT || t->elem->k == LT_F32 || t->elem->k == LT_F64) &&
		    !is_wide_t(t->elem)) {
			size_t w = pv_size(PVEC_TYPE(v));
			const unsigned char *base = (const unsigned char *)PVEC_P(v);
			if (!PVEC_DIRTY(v) || !base)
				return count;
			for (i = 0; i < n; i = j) {
				const unsigned char *pi = base + (size_t)i * w;
				/* fast-skip contiguous all-zero bytes (common for large zeroed packed arrays) */
				if (pv_zero_at(v, (size_t)i)) {
					size_t off = (size_t)(i + 1) * w, end = (size_t)n * w;
					while (off + 8 <= end) {
						uint64_t u;
						memcpy(&u, base + off, 8);
						if (u != 0)
							break;
						off += 8;
					}
					j = (long)(off / w);
					while (j < n && pv_zero_at(v, (size_t)j))
						j++;
					continue;
				}
				for (j = i + 1; j < n && memcmp(pi, base + (size_t)j * w, w) == 0; j++)
					;
				if (j - i >= GZERO_RUN) {
					if (count >= GZERO_MAX)
						return -1;
					sb_printf(b, "\tfor (size_t i = %ld; i < %ld; i++)\n\t\t%s[i] = ", i, j, lhs);
					emit_init(b, arr_ref(v, (size_t)i), t->elem, form);
					sb_add(b, ";\n");
					count++;
					continue;
				}
				for (; i < j; i++) {
					count = gzero_stores(b, fmt("%s[%ld]", lhs, i), arr_ref(v, (size_t)i), t->elem,
							     ABSENT, count, form);
					if (count < 0)
						return -1;
				}
			}
			return count;
		}
		if (KIND(v) == K_VEC && t->elem->k == LT_INT && !is_wide_t(t->elem)) {
			const L *vp = VEC_P(v);
			for (i = 0; i < n; i = j) {
				if (vp[i] == CTIL_IMM_BIT) {
					for (j = i + 1; j < n && vp[j] == CTIL_IMM_BIT; j++)
						;
					continue;
				}
				for (j = i + 1; j < n && leaf_same(vp[i], vp[j], t->elem); j++)
					;
				if (j - i > 1 && elt_zero(v, (size_t)i, t->elem))
					continue;
				if (j - i >= GZERO_RUN) {
					if (count >= GZERO_MAX)
						return -1;
					sb_printf(b, "\tfor (size_t i = %ld; i < %ld; i++)\n\t\t%s[i] = ", i, j, lhs);
					emit_init(b, vp[i], t->elem, form);
					sb_add(b, ";\n");
					count++;
					continue;
				}
				for (; i < j; i++) {
					count = gzero_stores(b, fmt("%s[%ld]", lhs, i), vp[i], t->elem, ABSENT, count,
							     form);
					if (count < 0)
						return -1;
				}
			}
			return count;
		}
		for (i = 0; i < n; i = j) {
			for (j = i + 1; j < n && elt_same(v, (size_t)i, (size_t)j, t->elem); j++)
				;
			/* a run of two or more is of scalar leaves (leaf_same joins no other kind),
			   and a run of zeros has nothing to store; nor has one zero element: a struct
			   is never a run of more, so an array of zero structs was each struct's
			   stores looked for, a name made for each (millions in a large pool) */
			if (elt_zero(v, (size_t)i, t->elem))
				continue;
			if (j - i >= GZERO_RUN) {
				if (count >= GZERO_MAX)
					return -1;
				sb_printf(b, "\tfor (size_t i = %ld; i < %ld; i++)\n\t\t%s[i] = ", i, j, lhs);
				emit_init(b, arr_ref(v, (size_t)i), t->elem, form);
				sb_add(b, ";\n");
				count++;
				continue;
			}
			for (; i < j; i++) {
				count = gzero_stores(b, fmt("%s[%ld]", lhs, i), arr_ref(v, (size_t)i), t->elem,
						     t->elem->k == LT_STRUCT ? t->elem->sname : ABSENT, count, form);
				if (count < 0)
					return -1;
			}
		}
		return count;
	}
	default:
		return -1;
	}
}

/* ---- Solver-driven hot-section (.stext) & cold-helper placement (core:hot-section-placement) ---- */

int core_list_has(const char *varname, L sym)
{
	L vs = sym_in("CORE", varname), l;
	if (vs == ABSENT || !(SYM_FLAGS(vs) & SF_BOUND))
		return 0;
	for (l = SYM_VALUE(vs); CONSP(l); l = CDR(l))
		if (CAR(l) == sym)
			return 1;
	return 0;
}

int core_alist_u32(const char *varname, L sym, uint32_t *out)
{
	L vs = sym_in("CORE", varname), l;
	if (vs == ABSENT || !(SYM_FLAGS(vs) & SF_BOUND))
		return 0;
	for (l = SYM_VALUE(vs); CONSP(l); l = CDR(l)) {
		L e = CAR(l);
		if (CONSP(e) && CAR(e) == sym) {
			L v = CDR(e);
			if (out) {
				int64_t iv_v = 0;
				if (INTP(v) && iv_fits_i64(INT_IV(v)))
					iv_v = iv_to_i64(INT_IV(v));
				*out = iv_v > 0 && iv_v <= 4096 ? (uint32_t)iv_v : 0u;
			}
			return 1;
		}
	}
	return 0;
}

/* G's alignment (DEFINE-ALIGNED-GLOBAL...), as the text before its declaration */
const char *pass_gvar_align(const gvar *g, char *buf, size_t n)
{
	uint32_t a = 0;
	if (!core_alist_u32("*CTIL-ALIGNED-GLOBALS*", g->sym, &a) || a < 8u || (a & (a - 1u)) != 0u)
		return "";
	snprintf(buf, n, "CTIL_ALIGN(%u) ", a);
	return buf;
}

/* Cross-partition and single-TU inline-promotion budgets (C source bytes).
 * ThinLTO's default cross-module import limit (~100 LLVM IR instructions) leaves hot
 * leaf numeric helpers (e.g., core:ieee-to-int) out-of-line across --emit-parts TUs.
 * Promoting non-recursive, loop-free helpers into <stem>_shared.h under bounded size
 * and expansion caps makes inner-loop inlining independent of partition placement:
 *   - TINY: trivial leaf/accessor helpers unconditionally shared across all parts.
 *   - CROSS: small cross-part helpers above ThinLTO's import limit without TU bloat.
 *   - CONST: helpers called with constant arguments (and CTIL_FORCE_INLINE per-callee
 *     cap) where constant folding / dead-branch elimination collapses most of the body.
 *   - LOOP: loop-free helpers called inside loops so hot loops inline reliably.
 *   - FORCE_INLINE_EXPANSION: total in_degree * body_bytes cap for CTIL_FORCE_INLINE
 *     to prevent code-size and compile-time blowup on high-fan-in helpers. */
#define CTIL_INLINE_TINY_MAX_BYTES            256u
#define CTIL_INLINE_CROSS_MAX_BYTES           2048u
#define CTIL_INLINE_CONST_MAX_BYTES           8192u
#define CTIL_INLINE_LOOP_MAX_BYTES            12288u
#define CTIL_FORCE_INLINE_EXPANSION_MAX_BYTES 262144u
#define CTIL_INLINE_PROMOTE_ROUNDS            16
#define CTIL_INLINE_SINGLE_TU_ROUNDS          8

static int spec_can_inline_part(const spec *s)
{
	if (ctil_opt.no_inline_shared)
		return 0;
	return !s->par && s->code && !s->is_recursive && !s->has_text_host &&
	       s->sec_cls >= 0 && pass_spec_attr(s)[0] == '\0' &&
	       strstr(s->code, "static ") == NULL &&
	       strstr(s->code, "__attribute__") == NULL;
}

static int spec_is_tiny_inline(const spec *s)
{
	return spec_can_inline_part(s) && strlen(s->code) <= CTIL_INLINE_TINY_MAX_BYTES;
}

static uint64_t spec_loop_count(const spec *s)
{
	uint64_t loops = 0;
	if (s->facts) {
		int d;
		for (d = 0; d < PF_DEPTHS; d++)
			loops += s->facts->n[PF_LOOP][d];
	}
	return loops;
}

static uint64_t spec_host_count(const spec *s)
{
	uint64_t hosts = 0;
	if (s->facts) {
		int d;
		for (d = 0; d < PF_DEPTHS; d++)
			hosts += s->facts->n[PF_HOST][d];
	}
	return hosts;
}

static const char *spec_inline_attr(const spec *s)
{
	return s->force_inline ? "CTIL_FORCE_INLINE " : "";
}

/* Promote non-recursive, loop-free cross-partition helpers into <stem>_shared.h as static inline
 * via a Data-Oriented call-graph fixed point so inlining in loops and at constant-argument sites
 * does not depend on partition placement or ThinLTO's cross-module import limit. In non-stable
 * mode, also mark partition-local specs (never referenced outside their owning partition or from
 * <stem>_shared.h) as static / static inline inside their owning part, matching single-TU linkage. */
static void promote_cross_part_inlines(spec **sarr, const size_t *pstart, const size_t *pend, int nparts,
				       spec **esps, int nent)
{
	uint32_t max_id = 0, id;
	spec *s;
	spec **by_id;
	uint8_t *part_of, *loop_hot, *const_hot, *lc_hot, *cross_any, *cross_loop, *cross_const;
	uint8_t *needs_extern, *local_loop;
	uint32_t *in_deg;
	uint64_t *reach_parts;
	size_t *clen;
	uint64_t *loops, *hosts;
	int p, k, round;
	size_t i;
	if (ctil_opt.no_inline_shared || nparts <= 1)
		return;
	for (s = specs; s; s = s->next)
		if (s->id > max_id)
			max_id = s->id;
	if (!max_id)
		return;
	by_id = calloc((size_t)max_id + 1u, sizeof *by_id);
	part_of = calloc((size_t)max_id + 1u, sizeof *part_of);
	reach_parts = calloc((size_t)max_id + 1u, sizeof *reach_parts);
	loop_hot = calloc((size_t)max_id + 1u, sizeof *loop_hot);
	const_hot = calloc((size_t)max_id + 1u, sizeof *const_hot);
	lc_hot = calloc((size_t)max_id + 1u, sizeof *lc_hot);
	cross_any = calloc((size_t)max_id + 1u, sizeof *cross_any);
	cross_loop = calloc((size_t)max_id + 1u, sizeof *cross_loop);
	cross_const = calloc((size_t)max_id + 1u, sizeof *cross_const);
	needs_extern = calloc((size_t)max_id + 1u, sizeof *needs_extern);
	local_loop = calloc((size_t)max_id + 1u, sizeof *local_loop);
	in_deg = calloc((size_t)max_id + 1u, sizeof *in_deg);
	clen = calloc((size_t)max_id + 1u, sizeof *clen);
	loops = calloc((size_t)max_id + 1u, sizeof *loops);
	hosts = calloc((size_t)max_id + 1u, sizeof *hosts);
	if (!by_id || !part_of || !reach_parts || !loop_hot || !const_hot || !lc_hot ||
	    !cross_any || !cross_loop || !cross_const || !needs_extern || !local_loop ||
	    !in_deg || !clen || !loops || !hosts) {
		fputs("ctil: out of memory\n", stderr);
		exit(2);
	}
	for (s = specs; s; s = s->next) {
		by_id[s->id] = s;
		s->local_part = 0;
		s->local_inline = 0;
		s->force_inline = 0;
		clen[s->id] = s->code ? strlen(s->code) : 0;
		loops[s->id] = spec_loop_count(s);
		hosts[s->id] = spec_host_count(s);
	}
	for (p = 0; p < nparts; p++) {
		for (i = pstart[p]; i < pend[p]; i++) {
			spec *sp = sarr[i];
			part_of[sp->id] = (uint8_t)p;
			reach_parts[sp->id] = UINT64_C(1) << p;
		}
	}
	for (k = 0; k < nent; k++) {
		if (esps[k] && esps[k]->id <= max_id) {
			reach_parts[esps[k]->id] |= UINT64_C(1) << 0;
			if (!esps[k]->inline_part && part_of[esps[k]->id] != 0)
				needs_extern[esps[k]->id] = 1;
		}
	}
	for (round = 0; round < CTIL_INLINE_PROMOTE_ROUNDS; round++) {
		int changed = 0;
		memset(cross_any, 0, (size_t)max_id + 1u);
		memset(cross_loop, 0, (size_t)max_id + 1u);
		memset(cross_const, 0, (size_t)max_id + 1u);
		for (s = specs; s; s = s->next) {
			uint64_t u_rp = reach_parts[s->id];
			uint8_t u_inl = s->inline_part;
			uint8_t u_lh = u_inl ? loop_hot[s->id] : 0u;
			uint8_t u_ch = u_inl ? const_hot[s->id] : 0u;
			uint8_t u_lch = u_inl ? lc_hot[s->id] : 0u;
			uint32_t e;
			if (!u_rp)
				continue;
			for (e = 0; e < s->cg_n; e++) {
				uint32_t vid = s->cg_callees[e];
				uint8_t fl = s->cg_flags[e];
				spec *v;
				if (!vid || vid > max_id || !(v = by_id[vid]))
					continue;
				if (v->inline_part) {
					uint64_t nrp = reach_parts[vid] | u_rp;
					if (nrp != reach_parts[vid]) {
						reach_parts[vid] = nrp;
						changed = 1;
					}
					if (!loop_hot[vid] && ((fl & CG_IN_LOOP) || u_lh)) {
						loop_hot[vid] = 1;
						changed = 1;
					}
					if (!const_hot[vid] && ((fl & CG_CONST_ARG) || u_ch)) {
						const_hot[vid] = 1;
						changed = 1;
					}
					if (!lc_hot[vid] && ((fl & CG_LOOP_CONST) || u_lch || (u_lh && (fl & CG_CONST_ARG)))) {
						lc_hot[vid] = 1;
						changed = 1;
					}
				} else {
					uint64_t own = UINT64_C(1) << part_of[vid];
					if (u_rp & ~own) {
						cross_any[vid] = 1;
						if ((fl & CG_IN_LOOP) || u_lh)
							cross_loop[vid] = 1;
						if ((fl & CG_CONST_ARG) || u_ch)
							cross_const[vid] = 1;
					}
					if ((fl & CG_LOOP_CONST) || u_lch || (u_lh && (fl & CG_CONST_ARG)))
						lc_hot[vid] = 1;
				}
			}
		}
		for (id = 1; id <= max_id; id++) {
			spec *v = by_id[id];
			if (!v || v->inline_part || !cross_any[id] || !spec_can_inline_part(v))
				continue;
			if (loops[id] != 0)
				continue;
			if ((cross_loop[id] && clen[id] <= CTIL_INLINE_LOOP_MAX_BYTES) ||
			    (cross_const[id] && clen[id] <= CTIL_INLINE_CONST_MAX_BYTES) ||
			    clen[id] <= CTIL_INLINE_CROSS_MAX_BYTES) {
				v->inline_part = 1;
				loop_hot[id] |= cross_loop[id];
				const_hot[id] |= cross_const[id];
				changed = 1;
			}
		}
		if (!changed)
			break;
	}
	for (s = specs; s; s = s->next) {
		uint32_t e;
		for (e = 0; e < s->cg_n; e++) {
			uint32_t vid = s->cg_callees[e];
			uint8_t fl = s->cg_flags[e];
			if (!vid || vid > max_id || !by_id[vid])
				continue;
			in_deg[vid]++;
			if (fl & CG_LOOP_CONST)
				lc_hot[vid] = 1;
		}
	}
	if (!ctil_opt.emit_parts_stable) {
		for (s = specs; s; s = s->next) {
			uint64_t u_rp = reach_parts[s->id];
			uint8_t u_inl = s->inline_part;
			uint32_t e;
			for (e = 0; e < s->cg_n; e++) {
				uint32_t vid = s->cg_callees[e];
				uint8_t fl = s->cg_flags[e];
				spec *v;
				if (!vid || vid > max_id || !(v = by_id[vid]) || v->inline_part)
					continue;
				if (u_inl || (u_rp & ~(UINT64_C(1) << part_of[vid])))
					needs_extern[vid] = 1;
				if (fl & CG_IN_LOOP)
					local_loop[vid] = 1;
			}
		}
		for (id = 1; id <= max_id; id++) {
			spec *v = by_id[id];
			if (!v || v->inline_part || needs_extern[id])
				continue;
			v->local_part = 1;
			if (local_loop[id] && loops[id] == 0 && clen[id] <= CTIL_INLINE_LOOP_MAX_BYTES &&
			    spec_can_inline_part(v))
				v->local_inline = 1;
		}
	}
	for (id = 1; id <= max_id; id++) {
		spec *v = by_id[id];
		if (!v || (!v->inline_part && !v->local_inline))
			continue;
		if (lc_hot[id] && loops[id] == 0 && hosts[id] == 0 &&
		    clen[id] <= CTIL_INLINE_CONST_MAX_BYTES &&
		    (uint64_t)in_deg[id] * (uint64_t)clen[id] <= CTIL_FORCE_INLINE_EXPANSION_MAX_BYTES)
			v->force_inline = 1;
	}
	free(by_id);
	free(part_of);
	free(reach_parts);
	free(loop_hot);
	free(const_hot);
	free(lc_hot);
	free(cross_any);
	free(cross_loop);
	free(cross_const);
	free(needs_extern);
	free(local_loop);
	free(in_deg);
	free(clen);
	free(loops);
	free(hosts);
}

/* Single-TU counterpart to promote_cross_part_inlines: mark pure, loop-free, non-recursive
 * helpers called inside loops with constant arguments as static inline CTIL_FORCE_INLINE so
 * single-TU (-DXSPE_KIT_PARTS=1) builds match multi-part inlining at -O2. */
static void mark_single_tu_inlines(void)
{
	uint32_t max_id = 0, id;
	spec *s;
	spec **by_id;
	uint8_t *lc_hot, *loop_hot;
	uint32_t *in_deg;
	size_t *clen;
	uint64_t *loops, *hosts;
	int round;
	if (ctil_opt.no_inline_shared)
		return;
	for (s = specs; s; s = s->next)
		if (s->id > max_id)
			max_id = s->id;
	if (!max_id)
		return;
	by_id = calloc((size_t)max_id + 1u, sizeof *by_id);
	lc_hot = calloc((size_t)max_id + 1u, sizeof *lc_hot);
	loop_hot = calloc((size_t)max_id + 1u, sizeof *loop_hot);
	in_deg = calloc((size_t)max_id + 1u, sizeof *in_deg);
	clen = calloc((size_t)max_id + 1u, sizeof *clen);
	loops = calloc((size_t)max_id + 1u, sizeof *loops);
	hosts = calloc((size_t)max_id + 1u, sizeof *hosts);
	if (!by_id || !lc_hot || !loop_hot || !in_deg || !clen || !loops || !hosts) {
		fputs("ctil: out of memory\n", stderr);
		exit(2);
	}
	for (s = specs; s; s = s->next) {
		by_id[s->id] = s;
		s->local_inline = 0;
		s->force_inline = 0;
		clen[s->id] = s->code ? strlen(s->code) : 0;
		loops[s->id] = spec_loop_count(s);
		hosts[s->id] = spec_host_count(s);
	}
	for (s = specs; s; s = s->next) {
		uint32_t e;
		for (e = 0; e < s->cg_n; e++) {
			uint32_t vid = s->cg_callees[e];
			uint8_t fl = s->cg_flags[e];
			if (!vid || vid > max_id || !by_id[vid])
				continue;
			in_deg[vid]++;
			if (fl & CG_IN_LOOP)
				loop_hot[vid] = 1;
			if (fl & CG_LOOP_CONST)
				lc_hot[vid] = 1;
		}
	}
	for (round = 0; round < CTIL_INLINE_SINGLE_TU_ROUNDS; round++) {
		int changed = 0;
		for (s = specs; s; s = s->next) {
			uint8_t u_lh = loop_hot[s->id];
			uint8_t u_lch = lc_hot[s->id];
			uint32_t e;
			if ((!u_lh && !u_lch) || loops[s->id] != 0 || !spec_can_inline_part(s) ||
			    clen[s->id] > CTIL_INLINE_LOOP_MAX_BYTES)
				continue;
			for (e = 0; e < s->cg_n; e++) {
				uint32_t vid = s->cg_callees[e];
				uint8_t fl = s->cg_flags[e];
				if (!vid || vid > max_id || !by_id[vid])
					continue;
				if (!loop_hot[vid] && u_lh) {
					loop_hot[vid] = 1;
					changed = 1;
				}
				if (!lc_hot[vid] && (u_lch || (u_lh && (fl & CG_CONST_ARG)))) {
					lc_hot[vid] = 1;
					changed = 1;
				}
			}
		}
		if (!changed)
			break;
	}
	for (id = 1; id <= max_id; id++) {
		spec *v = by_id[id];
		if (!v || loops[id] != 0 || !spec_can_inline_part(v))
			continue;
		if (loop_hot[id] && clen[id] <= CTIL_INLINE_LOOP_MAX_BYTES)
			v->local_inline = 1;
		if (v->local_inline && lc_hot[id] && hosts[id] == 0 &&
		    clen[id] <= CTIL_INLINE_CONST_MAX_BYTES &&
		    (uint64_t)in_deg[id] * (uint64_t)clen[id] <= CTIL_FORCE_INLINE_EXPANSION_MAX_BYTES)
			v->force_inline = 1;
	}
	free(by_id);
	free(lc_hot);
	free(loop_hot);
	free(in_deg);
	free(clen);
	free(loops);
	free(hosts);
}

static uint64_t fnv1a_str(const char *s)
{
	uint64_t h = 14695981039346656037ULL;
	for (; *s; s++) {
		h ^= (unsigned char)*s;
		h *= 1099511628211ULL;
	}
	return h;
}

static int spec_cname_cmp(const void *a, const void *b)
{
	const spec *sa = *(const spec *const *)a;
	const spec *sb = *(const spec *const *)b;
	return strcmp(sa->cname, sb->cname);
}

static void emit_pfx_buf_write_if_changed(const char *src, size_t len, sbuf *pfx_buf, const char *path)
{
	const unsigned char *p = (const unsigned char *)src;
	const unsigned char *end = p + len;
	const unsigned char *hit;
	size_t plen = strlen(ctil_prefix);
	pfx_buf->n = 0;
	while ((hit = memchr(p, (unsigned char)PFX[0], (size_t)(end - p))) != NULL) {
		if (hit > p)
			sb_addn(pfx_buf, (const char *)p, (size_t)(hit - p));
		sb_addn(pfx_buf, ctil_prefix, plen);
		sb_addn(pfx_buf, "_", 1);
		p = hit + 1;
	}
	if (end > p)
		sb_addn(pfx_buf, (const char *)p, (size_t)(end - p));
	if (ctil_write_if_changed(path, pfx_buf->p ? pfx_buf->p : "", pfx_buf->n) != 0)
		ctil_error(ABSENT, "cannot write %s", path);
}

static void emit_pfx_write_if_changed(FILE *src, const char *path)
{
	long sz;
	size_t n;
	char *buf;
	sbuf pfx_buf = {0, 0, 0};
	if (fflush(src) != 0 || ferror(src) || fseek(src, 0, SEEK_END) != 0 || (sz = ftell(src)) < 0) {
		fclose(src);
		ctil_error(ABSENT, "cannot write a temporary file (full disk or quota; TMPDIR chooses its place)");
	}
	rewind(src);
	n = (size_t)sz;
	buf = malloc(n ? n : 1);
	if (!buf || (n && fread(buf, 1, n, src) != n)) {
		free(buf);
		fclose(src);
		ctil_error(ABSENT, "cannot read temporary file for %s", path);
	}
	fclose(src);
	emit_pfx_buf_write_if_changed(buf, n, &pfx_buf, path);
	free(buf);
	free(pfx_buf.p);
}

static int gvar_has_tls(void)
{
	gvar *g;
	for (g = gvars; g; g = g->next)
		if (g->is_tls && !g->is_host_var)
			return 1;
	return 0;
}

static void emit_tls_struct_def(FILE *out)
{
	gvar *g;
	fprintf(out, "typedef struct ctil_tls_state {\n");
	for (g = gvars; g; g = g->next) {
		char abuf[32];
		const char *apfx = pass_gvar_align(g, abuf, sizeof abuf);
		if (!g->is_tls || g->is_host_var)
			continue;
		if (g->t->k == LT_STRUCT)
			fprintf(out, "\t%sstruct %s %s;\n", apfx, struct_cname(g->t->sname), g->cname);
		else if (g->t->k == LT_ARRAY)
			fprintf(out, "\t%s%s %s[%ld];\n", apfx,
				g->t->elem->k == LT_STRUCT ? fmt("struct %s", struct_cname(g->t->elem->sname))
							   : lt_ctype(g->t->elem),
				g->cname, g->t->n);
		else
			fprintf(out, "\t%s%s %s;\n", apfx, lt_ctype(g->t), g->cname);
	}
	fprintf(out, "} ctil_tls_state_t;\n");
}

static void emit_tls_var_def(FILE *out, const char *storage)
{
	gvar *g;
	int has_nonzero = 0;
	char sbuf_st[64];
	if (!strcmp(storage, "static "))
		snprintf(sbuf_st, sizeof sbuf_st, "static CTIL_TLS ");
	else
		snprintf(sbuf_st, sizeof sbuf_st, "CTIL_TLS %s", storage);
	for (g = gvars; g; g = g->next) {
		if (g->is_tls && !g->is_host_var && !value_zero(SYM_VALUE(g->sym), g->t)) {
			has_nonzero = 1;
			break;
		}
	}
	if (!has_nonzero) {
		/* Zero-initialised file-scope TLS stays in .tbss (NOBITS, 0 bytes on disk). */
		fprintf(out, "%sctil_tls_state_t ctil_tls;\n", sbuf_st);
	} else {
		fprintf(out, "%sctil_tls_state_t ctil_tls = {\n", sbuf_st);
		for (g = gvars; g; g = g->next) {
			sbuf b = {0, 0, 0};
			if (!g->is_tls || g->is_host_var || value_zero(SYM_VALUE(g->sym), g->t))
				continue;
			emit_init(&b, SYM_VALUE(g->sym), g->t, g->sym);
			fprintf(out, "\t.%s = %s,\n", g->cname, b.p);
			free(b.p);
		}
		fprintf(out, "};\n");
	}
	/* When CTIL_TLS_BY_CALL is defined (e.g. by cmake/tlsprobe.cmake on MinGW GCC builds
	 * that miscompile cross-TU extern __thread array-member addresses into non-TLS .refptr
	 * loads), route cross-part access through a helper in the defining unit. */
	if (strcmp(storage, "static ") != 0) {
		fprintf(out,
			"#if defined(CTIL_TLS_BY_CALL) && !defined(CTIL_ONE_THREAD)\n"
			"CTIL_PART_VIS ctil_tls_state_t *ctil_tls_addr(void) { return &ctil_tls; }\n"
			"#endif\n");
	}
}

/* G's type around the declarator NAME: "struct s NAME", "uint8_t NAME", "uint32_t NAME[8]" */
static void emit_host_var_as(FILE *out, const gvar *g, const char *name)
{
	const char *volp = g->is_volatile ? "volatile " : "";
	if (g->t->k == LT_STRUCT)
		fprintf(out, "%sstruct %s %s", volp, struct_cname(g->t->sname), name);
	else if (g->t->k == LT_ARRAY)
		fprintf(out, "%s%s %s[%ld]", volp,
			g->t->elem->k == LT_STRUCT ? fmt("struct %s", struct_cname(g->t->elem->sname))
						   : lt_ctype(g->t->elem),
			name, g->t->n);
	else
		fprintf(out, "%s%s %s", volp, lt_ctype(g->t), name);
}

static void emit_host_var_decl(FILE *out, const gvar *g)
{
	fprintf(out, "extern %s", g->is_tls ? "CTIL_TLS " : "");
	emit_host_var_as(out, g, g->cname);
	fprintf(out, ";\n");
}

static void emit_host_header(const char *path)
{
	FILE *tmp = ctil_tmpfile();
	gvar *g;
	if (!tmp)
		ctil_error(ABSENT, "cannot make a temporary file");
	fprintf(tmp, "/* Generated by ctil from Lisp DEFINE-HOST-VAR declarations. Do not edit. */\n"
		     "#ifndef CTIL_HOST_STATE_H\n"
		     "#define CTIL_HOST_STATE_H\n"
		     "#include <stdint.h>\n"
		     "#ifndef CTIL_TLS\n"
		     "#if defined(CTIL_ONE_THREAD) || defined(__DJGPP__) || defined(__MSDOS__)\n"
		     "#define CTIL_TLS\n"
		     "#else\n"
		     "#define CTIL_TLS __thread\n"
		     "#endif\n"
		     "#endif\n\n");
	if (host_structs_out.p)
		fputs(host_structs_out.p, tmp);
	for (g = gvars; g; g = g->next) {
		char *up;
		if (!g->is_host_var || !g->host_cname)
			continue;
		up = c_ident_case(g->host_cname, 1);
		fprintf(tmp, "#define CTIL_HAVE_HOST_VAR_%s 1\n", up);
		emit_host_var_decl(tmp, g);
		if (g->is_tls) {
			fprintf(tmp, "#ifdef CTIL_HOST_TLS_HERE\n");
			emit_gvar_def(tmp, NULL, g, host_var_storage(g));
			emit_host_var_as(tmp, g, fmt("(*%s_here(void))", g->cname));
			fprintf(tmp, " { return &%s; }\n#endif\n", g->cname);
		}
	}
	fprintf(tmp, "#define CTIL_HOST_WORD_BITS %d\n", host_word_bits_now());
	{
		L hb = sym_in("CORE", "*CTIL-HOST-BODIES*"), l;
		if (hb != ABSENT && (SYM_FLAGS(hb) & SF_BOUND)) {
			for (l = SYM_VALUE(hb); CONSP(l); l = CDR(l)) {
				if (SYMBOLP(CAR(l))) {
					char *up = c_ident_case(SYM_NAME(CAR(l)), 1);
					fprintf(tmp, "#define CTIL_HOST_BODY_%s 1\n", up);
				}
			}
		}
	}
	fprintf(tmp, "\n#endif\n");
	emit_pfx_write_if_changed(tmp, path);
}

/* A thread-local variable that the runtime shares (DEFINE-HOST-VAR :TLS). xcc's thread-local objects are its image's own, and
 * the runtime beside a kit.c of xcc's is another compiler's (__xspe_cc_native__). There the runtime has the object
 * (emit_host_header, resolute/common/hosttls.c), and kit.c asks for its address once a thread, as for the
 * recompiler's counters (unix.h) */
static void emit_host_tls_def(FILE *out, const gvar *g)
{
	fprintf(out, "#ifdef __xspe_cc_native__\n");
	emit_host_var_as(out, g, fmt("(*%s_here(void))", g->cname));
	fprintf(out, ";\nstatic CTIL_TLS ");
	emit_host_var_as(out, g, fmt("(*%s_at)", g->cname));
	fprintf(out, ";\n#define %s (*(%s_at ? %s_at : (%s_at = %s_here())))\n#else\n", g->cname, g->cname, g->cname, g->cname,
		g->cname);
	emit_gvar_def(out, NULL, g, host_var_storage(g));
	fprintf(out, "#endif\n");
}

/* Every structure and array that the globals' values hold, each with the place that holds it. A global is storage of
 * its own in C, and so is a slot and an array's element, so one object in two places would be two there, where eval
 * has one: a write by one name would not be seen by the other. arrays_disjoint, the recognised loops and the GPU's
 * kernels take two globals, and a global and a slot, for two storages, so the second name cannot be made another
 * name of the first one's place either. */
typedef struct {
	L obj;
	L name;	   /* the global's or the slot's; NIL for an array's element */
	size_t up; /* the place that holds this one + 1; 0: the global's own value */
	size_t at; /* this place's number, or the element's index in the array that holds it */
	int is_struct;
} gplace;

static gplace *gplaces;
static size_t gplaces_n, gplaces_cap;

static void gplace_note(L v, lt *t, L name, size_t up, size_t at)
{
	size_t i, me, n;
	if (t->k == LT_STRUCT ? KIND(v) != K_STRUCT : t->k != LT_ARRAY || (!arrp(v) && KIND(v) != K_STR))
		return;
	n = t->k == LT_STRUCT ? 0 : arrp(v) ? arr_n(v) : STR_N(v);
	if (t->k == LT_ARRAY && n == 0)
		return; /* nothing in it to write */
	if (gplaces_n == gplaces_cap) {
		gplaces_cap = gplaces_cap ? gplaces_cap * 2 : 1024;
		gplaces = realloc(gplaces, gplaces_cap * sizeof *gplaces);
		if (!gplaces) {
			fputs("ctil: out of memory\n", stderr);
			exit(2);
		}
	}
	me = gplaces_n++;
	gplaces[me] = (gplace){v, name, up, at, t->k == LT_STRUCT};
	if (t->k == LT_STRUCT) {
		slayout *ly = get_slayout(t->sname);
		L s = struct_slots(t->sname);
		for (i = 0; i < (size_t)ly->nslots; i++, s = CDR(s))
			gplace_note(STRUCT_SLOTS(v)[i], ly->slots[i].t, car(CAR(s)), me + 1, 0);
	} else if (KIND(v) == K_VEC && (t->elem->k == LT_STRUCT || t->elem->k == LT_ARRAY))
		for (i = 0; i < n; i++)
			gplace_note(VEC_P(v)[i], t->elem, NIL, me + 1, i);
}

/* *O*.I, *V*[3].X */
static void gplace_path(sbuf *b, const gplace *p)
{
	if (p->up)
		gplace_path(b, &gplaces[p->up - 1]);
	if (p->name == NIL)
		sb_printf(b, "[%zu]", p->at);
	else
		sb_printf(b, "%s%s", p->up ? "." : "", SYM_NAME(p->name));
}

static int gplace_cmp(const void *x, const void *y)
{
	const gplace *a = &gplaces[*(const size_t *)x], *b = &gplaces[*(const size_t *)y];
	return a->obj != b->obj ? ((uintptr_t)a->obj < (uintptr_t)b->obj ? -1 : 1) : a < b ? -1 : a > b;
}

/* refuse one structure or array in two places of the globals: the first such pair, in the globals' order */
static void refuse_shared_places(void)
{
	gvar *g;
	size_t *by, i, first = 0, second = 0;
	gplaces_n = 0;
	for (g = gvars; g; g = g->next)
		if (!g->is_host_var)
			gplace_note(SYM_VALUE(g->sym), g->t, g->sym, 0, 0);
	if (gplaces_n < 2)
		return;
	by = ctil_alloc(gplaces_n * sizeof *by);
	for (i = 0; i < gplaces_n; i++)
		by[i] = i;
	qsort(by, gplaces_n, sizeof *by, gplace_cmp);
	for (i = 1; i < gplaces_n; i++)
		if (gplaces[by[i]].obj == gplaces[by[i - 1]].obj && (!second || by[i] < second))
			first = by[i - 1], second = by[i];
	if (second) {
		sbuf a = {0, 0, 0}, b = {0, 0, 0};
		const char *what = gplaces[first].is_struct ? "structure" : "array";
		L form;
		/* a global that is the whole of it comes first: it is the one to name otherwise */
		if (gplaces[first].up && !gplaces[second].up)
			i = first, first = second, second = i;
		gplace_path(&a, &gplaces[first]);
		gplace_path(&b, &gplaces[second]);
		for (i = first; gplaces[i].up;)
			i = gplaces[i].up - 1;
		form = gplaces[i].name;
		ctil_error(form, "%s and %s are one %s, and would be two in the C, where a write to one is not seen in the "
				 "other: name the place by a macro, or give each %s of its own",
			   a.p, b.p, what, gplaces[first].is_struct ? "a structure" : "an array");
	}
}

/* what the entries of a kit are (CORE::*CTIL-ENTRIES*, define-entry) */
L pass_entries(void)
{
	L var = sym_in("CORE", "*CTIL-ENTRIES*");
	if (var == ABSENT)
		var = sym_in("COMMON-LISP-USER", "*CTIL-ENTRIES*");
	if (var == ABSENT || !(SYM_FLAGS(var) & SF_BOUND) || SYM_VALUE(var) == NIL)
		ctil_error(ABSENT, "no entry points (define-entry)");
	return SYM_VALUE(var);
}

void pass_program_begin(void)
{
	host_vars_sym = sym_in("CORE", "*CTIL-HOST-VARS*");
	host_vars_known = 1;
	os_externs_reset();
	host_abi_sym = ABSENT;
	host_abi_head = ABSENT;
	text_host_sym = ABSENT;
	text_host_head = ABSENT;
	addr_entries = NIL;
	all_memo_arrs = NIL;
	if (ctil_opt.gpu_plan)
		plan_calibrate_gpu();
}

/* the Lisp objects the passes hold outside the collector's sight (lower_roots) */
void pass_mark(void)
{
	gc_mark(addr_entries);
	gc_mark(all_memo_arrs);
	gc_mark(indep_memos);
	gc_mark(indep_reds);
	gc_mark(indep_greds);
}

/* an entry whose address is taken (%ENTRY-ADDRESS) is called by the recompilers' code too */
const char *pass_entry_abi(const lowered *p, int k)
{
	return !p->engine && addr_entry_has(p->syms[k]) ? "CTIL_SYSV_ABI " : "";
}

/* whether G is in the description's state: CORE::*CTIL-STATE* (define-state: package names and symbols), less
 * CORE::*CTIL-STATE-EXCEPT*'s */
int pass_in_state(const gvar *g)
{
	L st = sym_in("CORE", "*CTIL-STATE*"), ex = sym_in("CORE", "*CTIL-STATE-EXCEPT*");
	L parts = st != ABSENT && (SYM_FLAGS(st) & SF_BOUND) ? SYM_VALUE(st) : NIL;
	L except = ex != ABSENT && (SYM_FLAGS(ex) & SF_BOUND) ? SYM_VALUE(ex) : NIL;
	if (parts == NIL || !in_state(g->sym, parts) || in_state(g->sym, except))
		return 0;
	if (g->is_tls)
		ctil_error(g->sym, "thread-local global %s cannot be in define-state", SYM_NAME(g->sym));
	return 1;
}

/* the thread's own globals, after the others */
static void emit_tls(FILE *out, const char *storage, int typedef_too)
{
	if (!gvar_has_tls())
		return;
	if (typedef_too) {
		fprintf(out, "\n");
		emit_tls_struct_def(out);
	}
	emit_tls_var_def(out, storage);
}

void pass_tls(FILE *out) { emit_tls(out, "static ", 1); }

/* the definition of G when it is the host's or the thread's: 1 */
int pass_gvar(FILE *out, sbuf *ginit, const gvar *g, const char *storage)
{
	(void)storage;
	if (g->is_host_var && g->is_tls)
		emit_host_tls_def(out, g);
	else if (g->is_host_var)
		emit_gvar_def(out, ginit, g, host_var_storage(g));
	else
		return g->is_tls;
	return 1;
}

static void emit_gvars_block(FILE *out, sbuf *ginit)
{
	gvar *g;
	for (g = gvars; g; g = g->next)
		if (!g->in_valloc && !pass_gvar(out, ginit, g, "CTIL_PART_VIS "))
			emit_gvar_def(out, ginit, g, "CTIL_PART_VIS ");
	emit_tls(out, "CTIL_PART_VIS ", 0);
}

/* the large global G as zeros, its nonzero leaves set by the stores added to GINIT: 1 */
int pass_zeroed(sbuf *ginit, const gvar *g)
{
	sbuf z = {0, 0, 0};
	int some = leaves_of(g->t, GZERO_MIN) >= GZERO_MIN &&
		   gzero_stores(&z, g->t->k == LT_ARRAY ? fmt("(%s)", g->cname) : g->cname, SYM_VALUE(g->sym), g->t,
				ABSENT, 0, g->sym) >= 0;
	if (some)
		sb_add(ginit, z.p ? z.p : "");
	free(z.p);
	return some;
}

/* the nonzero leaves of the large globals (before main: ELF .init_array). The empty asm keeps LLVM's
 * GlobalOpt from running the constructor at compile time, which would put the stores back into an
 * initialiser in .data */
void pass_constructor(FILE *out, sbuf *ginit)
{
	if (!ginit->p || ginit->n == 0)
		return;
	fprintf(out, "\n__attribute__((constructor)) static void ctil_globals_init(void)\n{\n"
		     "\t__asm__ __volatile__(\"\");\n%s}\n", ginit->p);
}

void pass_preamble(FILE *out)
{
	if (os_externs_out.p)
		fputs(os_externs_out.p, out);
	fprintf(out, "\n");
	/* independent loops' workers and GPU dispatch (lw_independent): a resolute with workers/GPU defines them;
	 * else CPU fallback / plain C loop */
	fprintf(out, "#ifndef CTIL_PAR_FOR\n#define CTIL_PAR_FOR(fn, ctx, n) do { uint32_t ctil_i_; "
		     "for (ctil_i_ = 0; ctil_i_ < (n); ctil_i_++) (fn)((ctx), ctil_i_); } while (0)\n#endif\n"
		     "#ifndef CTIL_GPU_FOR\n#define CTIL_GPU_FOR(fn, ctx, n, gl, gp, cp) do { (void)(gl); "
		     "(void)(gp); (void)(cp); CTIL_PAR_FOR((fn), (ctx), (n)); } while (0)\n#endif\n"
		     "#ifndef CTIL_GPU_FOR_KERNEL\n"
		     "#ifndef CTIL_GPUDISP_H\n"
		     "struct ctil_gpu_buf_desc { void *host_ptr; uint32_t len; uint8_t elem_bytes; uint8_t signed_elem; uint8_t flags; uint8_t is_float; const uint64_t *epoch_ptr; };\n"
		     "struct ctil_gpu_scalar_desc { uint32_t ctx_off; uint8_t size_bytes; uint8_t signed_val; uint8_t is_bool; uint8_t is_float; const void *addr; };\n"
		     "struct ctil_gpu_kernel_blob { const char *backend; const void *code; uint32_t code_bytes; uint8_t needs_int64; uint8_t ban_opsrem_ok; uint8_t max_u0_params; };\n"
		     "struct ctil_gpu_kernel_desc { const struct ctil_gpu_buf_desc *bufs; uint32_t nbufs; const struct ctil_gpu_scalar_desc *scalars; uint32_t nscalars; uint64_t ops_per_item; uint8_t has_exec_counter; uint8_t needs_int64; uint8_t ban_opsrem_ok; const struct ctil_gpu_kernel_blob *blobs; uint32_t nblobs; uint64_t cal_lat_fs; };\n"
		     "#endif\n"
		     "#define CTIL_GPU_FOR_KERNEL(fn, ctx, n, kdesc, gl, gp, cp) do { (void)(kdesc); (void)(gl); "
		     "(void)(gp); (void)(cp); CTIL_PAR_FOR((fn), (ctx), (n)); } while (0)\n#endif\n"
		     "#ifndef CTIL_PASSPLAN_PICK\n"
		     "static inline int ctil_passplan_pick_cpu_(uint32_t n, const void *kd, uint64_t cs, uint64_t ws, uint64_t wp, uint32_t wa) {\n"
		     "\t(void)kd; if (!wa || n <= 1u) return 0;\n"
		     "\treturn ((uint64_t)n * wp + ws < (uint64_t)n * cs) ? 1 : 0;\n}\n"
		     "#define CTIL_PASSPLAN_PICK(n, kdesc, cs, ws, wp, wa) ctil_passplan_pick_cpu_((n), (kdesc), (cs), (ws), (wp), (wa))\n"
		     "#endif\n"
		     "#ifndef CTIL_PAR_WORKER\n#define CTIL_PAR_WORKER() 0u\n#endif\n"
		     "#ifndef CTIL_MEMO_LOAD\n"
		     "#if defined(__GNUC__) || defined(__clang__) || defined(__xspe_cc__)\n"
		     "#define CTIL_MEMO_LOAD(p) __atomic_load_n((p), __ATOMIC_RELAXED)\n"
		     "#define CTIL_MEMO_STORE(p, v) __atomic_store_n((p), (v), __ATOMIC_RELAXED)\n"
		     "#else\n"
		     "#define CTIL_MEMO_LOAD(p) (*(p))\n"
		     "#define CTIL_MEMO_STORE(p, v) (*(p) = (v))\n"
		     "#endif\n#endif\n\n");
}

/* the program as --emit-parts N files: <stem>_shared.h, part 0 (OUT), and <stem>_p1.c ... */
void emit_parts(FILE *out, lowered *p)
{
	int nparts = (int)ctil_opt.emit_parts;
	char sh_path[4096], part_path[4096];
	const char *sh_base;
	FILE *tmp;
	size_t nall = 0, nspecs = 0, total_bytes = 0, i;
	spec **all_sarr = NULL, **sarr;
	size_t *sbytes;
	size_t pstart[64], pend[64];
	int part;
	spec *s;
	gvar *g;
	ctil_part_path(ctil_opt.emit_out_path, -1, sh_path, sizeof sh_path);
	sh_base = sh_path;
	for (i = 0; sh_path[i]; i++)
		if (sh_path[i] == '/' || sh_path[i] == '\\')
			sh_base = sh_path + i + 1;
	if (ctil_opt.emit_parts_stable) {
		for (s = specs; s; s = s->next)
			nall++;
		all_sarr = malloc((nall ? nall : 1) * sizeof(spec *));
		if (!all_sarr)
			ctil_error(ABSENT, "no memory for the parts' functions");
		for (i = 0, s = specs; s; s = s->next)
			all_sarr[i++] = s;
		if (nall > 1)
			qsort(all_sarr, nall, sizeof(spec *), spec_cname_cmp);
	}
	/* 1. Classify tiny inline specs and partition remaining specs across parts 0..N-1,
	 *    then promote loop-free cross-partition helpers into <stem>_shared.h via call-graph analysis. */
	for (s = specs; s; s = s->next) {
		s->inline_part = (uint8_t)spec_is_tiny_inline(s);
		if (!s->inline_part)
			nspecs++;
	}
	sarr = malloc((nspecs ? nspecs : 1) * sizeof(spec *));
	sbytes = malloc((nspecs ? nspecs : 1) * sizeof(size_t));
	if (ctil_opt.emit_parts_stable) {
		size_t pcnt[64], ppos[64];
		int fn_parts = nparts - 1;
		memset(pcnt, 0, sizeof pcnt);
		for (i = 0; i < nall; i++) {
			s = all_sarr[i];
			if (s->inline_part)
				continue;
			part = 1 + (int)(fnv1a_str(s->cname) % (uint64_t)fn_parts);
			pcnt[part]++;
		}
		pstart[0] = 0;
		pend[0] = 0;
		ppos[0] = 0;
		for (part = 1; part < nparts; part++) {
			pstart[part] = pend[part - 1];
			pend[part] = pstart[part] + pcnt[part];
			ppos[part] = pstart[part];
		}
		for (i = 0; i < nall; i++) {
			s = all_sarr[i];
			if (s->inline_part)
				continue;
			part = 1 + (int)(fnv1a_str(s->cname) % (uint64_t)fn_parts);
			sarr[ppos[part]++] = s;
		}
	} else {
		spec **orig_sarr = malloc((nspecs ? nspecs : 1) * sizeof(spec *));
		int *assigned = calloc(nspecs ? nspecs : 1, sizeof(int));
		size_t pcnt[64], ppos[64];
		size_t part0_bytes = (part0_defs.p ? part0_defs.n : 0) +
				     (p->valloc_ginit.p ? p->valloc_ginit.n : 0) +
				     (p->ginit.p ? p->ginit.n : 0) +
				     (p->wrappers.p ? p->wrappers.n : 0);
		L slist = NIL, lres;
		if (!orig_sarr || !assigned)
			ctil_error(ABSENT, "no memory for the parts' functions");
		for (g = gvars; g; g = g->next)
			if (!g->in_valloc)
				part0_bytes += 96;
		for (i = 0, s = specs; s; s = s->next) {
			if (s->inline_part)
				continue;
			orig_sarr[i] = s;
			sbytes[i] = strlen(s->code) + (s->par ? strlen(s->par) : 0) + 128;
			total_bytes += sbytes[i];
			i++;
		}
		for (i = nspecs; i > 0; i--) {
			size_t idx = i - 1;
			uint32_t nm = np_intern(orig_sarr[idx]->cname, strlen(orig_sarr[idx]->cname)).pos;
			L entry = cons(mk_int64((int64_t)idx),
				       cons(mk_int64((int64_t)sbytes[idx]), mk_int64((int64_t)nm)));
			slist = cons(entry, slist);
		}
		lres = pass_assign_parts(nparts, (uint64_t)part0_bytes, slist);
		if (lres != ABSENT) {
			L cur_n;
			memset(pcnt, 0, sizeof pcnt);
			for (cur_n = lres; CONSP(cur_n); cur_n = CDR(cur_n)) {
				L pair = CAR(cur_n);
				if (CONSP(pair) && INTP(CAR(pair)) && INTP(CDR(pair))) {
					size_t idx = (size_t)iv_lo(INT_IV(CAR(pair)));
					int pt = (int)iv_lo(INT_IV(CDR(pair)));
					if (idx < nspecs) {
						if (pt < 0)
							pt = 0;
						else if (pt >= nparts)
							pt = nparts - 1;
						assigned[idx] = pt;
					}
				}
			}
			for (i = 0; i < nspecs; i++)
				pcnt[assigned[i]]++;
			pstart[0] = 0;
			pend[0] = pcnt[0];
			ppos[0] = 0;
			for (part = 1; part < nparts; part++) {
				pstart[part] = pend[part - 1];
				pend[part] = pstart[part] + pcnt[part];
				ppos[part] = pstart[part];
			}
			for (i = 0; i < nspecs; i++) {
				part = assigned[i];
				sarr[ppos[part]++] = orig_sarr[i];
			}
		} else {
			size_t cur = 0, rem_bytes = total_bytes;
			for (i = 0; i < nspecs; i++)
				sarr[i] = orig_sarr[i];
			for (part = 0; part < nparts; part++) {
				pstart[part] = cur;
				if (part == nparts - 1) {
					cur = nspecs;
				} else if (cur < nspecs) {
					size_t target = rem_bytes / (size_t)(nparts - part);
					size_t acc = 0;
					while (cur < nspecs) {
						size_t sz = sbytes[cur];
						if (acc > 0 && acc + sz > target &&
						    (acc + sz - target) > (target - acc))
							break;
						acc += sz;
						cur++;
						if (acc >= target)
							break;
					}
					rem_bytes = acc < rem_bytes ? rem_bytes - acc : 0;
				}
				pend[part] = cur;
			}
		}
		free(orig_sarr);
		free(assigned);
	}
	promote_cross_part_inlines(sarr, pstart, pend, nparts, p->sps, p->n);
	/* 2. Shared header: preamble, CTIL_PART_VIS, structs, wprotos, spec protos, extern gvars, inline defs */
	tmp = ctil_tmpfile();
	if (!tmp)
		ctil_error(ABSENT, "cannot make a temporary file");
	emit_preamble(tmp, p->resolutes, NULL);
	fprintf(tmp, "#if (defined(__GNUC__) || defined(__clang__)) && !defined(_WIN32) && !defined(__CYGWIN__)\n"
		     "#define CTIL_PART_VIS __attribute__((visibility(\"hidden\")))\n"
		     "#else\n#define CTIL_PART_VIS\n#endif\n\n");
	fputs(structs_out.p ? structs_out.p : "", tmp);
	fputs(p->protos.p ? p->protos.p : "", tmp);
	if (all_sarr) {
		for (i = 0; i < nall; i++) {
			s = all_sarr[i];
			if (s->inline_part)
				fprintf(tmp, "static inline %s%s;\n", spec_inline_attr(s), spec_proto_nostatic(s));
			else
				fprintf(tmp, "extern CTIL_PART_VIS %s%s;\n", pass_spec_attr(s), spec_proto_nostatic(s));
		}
	} else {
		for (s = specs; s; s = s->next) {
			if (s->inline_part)
				fprintf(tmp, "static inline %s%s;\n", spec_inline_attr(s), spec_proto_nostatic(s));
			else if (!s->local_part)
				fprintf(tmp, "extern CTIL_PART_VIS %s%s;\n", pass_spec_attr(s), spec_proto_nostatic(s));
		}
	}
	fprintf(tmp, "\n");
	emit_valloc_arena_decls(tmp, p->n_valloc_arenas, 1);
	for (g = gvars; g; g = g->next) {
		char abuf[32];
		const char *apfx = pass_gvar_align(g, abuf, sizeof abuf);
		if (g->in_valloc)
			continue;
		if (g->is_host_var) {
			emit_host_var_decl(tmp, g);
			continue;
		}
		if (g->is_tls)
			continue;
		if (g->t->k == LT_STRUCT)
			fprintf(tmp, "%sextern CTIL_PART_VIS struct %s %s;\n", apfx, struct_cname(g->t->sname), g->cname);
		else if (g->t->k == LT_ARRAY)
			fprintf(tmp, "%sextern CTIL_PART_VIS %s %s[%ld];\n", apfx,
				g->t->elem->k == LT_STRUCT ? fmt("struct %s", struct_cname(g->t->elem->sname))
							   : lt_ctype(g->t->elem),
				g->cname, g->t->n);
		else
			fprintf(tmp, "%sextern CTIL_PART_VIS %s %s;\n", apfx, lt_ctype(g->t), g->cname);
	}
	if (gvar_has_tls()) {
		fprintf(tmp, "\n");
		emit_tls_struct_def(tmp);
		fprintf(tmp,
			"#if defined(CTIL_TLS_BY_CALL) && !defined(CTIL_ONE_THREAD)\n"
			"#ifdef CTIL_PART0\n"
			"extern CTIL_TLS CTIL_PART_VIS ctil_tls_state_t ctil_tls;\n"
			"#else\n"
			"extern CTIL_PART_VIS ctil_tls_state_t *ctil_tls_addr(void);\n"
			"#define ctil_tls (*ctil_tls_addr())\n"
			"#endif\n"
			"#else\n"
			"extern CTIL_TLS CTIL_PART_VIS ctil_tls_state_t ctil_tls;\n"
			"#endif\n");
	}
	fprintf(tmp, "\n");
	if (all_sarr) {
		for (i = 0; i < nall; i++) {
			s = all_sarr[i];
			if (s->inline_part)
				fprintf(tmp, "static inline %s%s\n{\n%s}\n\n", spec_inline_attr(s), spec_proto_nostatic(s), s->code);
		}
	} else {
		for (s = specs; s; s = s->next) {
			if (s->inline_part)
				fprintf(tmp, "static inline %s%s\n{\n%s}\n\n", spec_inline_attr(s), spec_proto_nostatic(s), s->code);
		}
	}
	emit_pfx_write_if_changed(tmp, sh_path);
	free(all_sarr);
	/* 3. Part 0 (out): gvars, part0_defs, ctil_globals_init, emit_state, slice 0 of specs, wrappers */
	tmp = ctil_tmpfile();
	if (!tmp)
		ctil_error(ABSENT, "cannot make a temporary file");
	fprintf(tmp, "/* Generated by ctil from the description (part 0 of %d). Do not edit. */\n", nparts);
	fprintf(tmp, "#define CTIL_PART0 1\n#include \"%s\"\n\n", sh_base);
	if (part0_defs.p)
		fputs(part0_defs.p, tmp);
	emit_valloc_arena_defs(tmp, p->n_valloc_arenas, 1, &p->valloc_ginit);
	emit_gvars_block(tmp, &p->ginit);
	pass_constructor(tmp, &p->ginit);
	fprintf(tmp, "\n");
	emit_state(tmp);
	for (i = pstart[0]; i < pend[0]; i++) {
		spec *sp = sarr[i];
		if (sp->inline_part || !sp->local_part)
			continue;
		if (sp->local_inline)
			fprintf(tmp, "static inline %s%s;\n", spec_inline_attr(sp), spec_proto_nostatic(sp));
		else
			fprintf(tmp, "%s%s;\n", pass_spec_attr(sp), sp->proto);
	}
	fprintf(tmp, "\n");
	for (i = pstart[0]; i < pend[0]; i++) {
		spec *sp = sarr[i];
		if (sp->inline_part)
			continue;
		if (sp->par)
			fputs(sp->par, tmp);
		if (sp->local_inline)
			fprintf(tmp, "static inline %s%s\n{\n%s}\n\n", spec_inline_attr(sp), spec_proto_nostatic(sp), sp->code);
		else if (sp->local_part)
			fprintf(tmp, "%s%s\n{\n%s}\n\n", pass_spec_attr(sp), sp->proto, sp->code);
		else
			fprintf(tmp, "CTIL_PART_VIS %s%s\n{\n%s}\n\n", pass_spec_attr(sp), spec_proto_nostatic(sp), sp->code);
	}
	fputs(p->wrappers.p ? p->wrappers.p : "", tmp);
	emit_pfx_copy(tmp, out);
	fclose(tmp);
	/* 4. Parts 1..N-1: <stem>_p<p>.c (assembled in-memory, no temp files) */
	{
		sbuf part_buf = {0, 0, 0}, pfx_buf = {0, 0, 0};
		for (part = 1; part < nparts; part++) {
			int emitted = 0;
			ctil_part_path(ctil_opt.emit_out_path, part, part_path, sizeof part_path);
			part_buf.n = 0;
			sb_printf(&part_buf,
				  "/* Generated by ctil from the description (part %d of %d). Do not edit. */\n",
				  part, nparts);
			sb_printf(&part_buf, "#include \"%s\"\n\n", sh_base);
			for (i = pstart[part]; i < pend[part]; i++) {
				spec *sp = sarr[i];
				if (sp->inline_part || !sp->local_part)
					continue;
				if (sp->local_inline) {
					sb_add(&part_buf, "static inline ");
					sb_add(&part_buf, spec_inline_attr(sp));
					sb_add(&part_buf, spec_proto_nostatic(sp));
				} else {
					sb_add(&part_buf, pass_spec_attr(sp));
					sb_add(&part_buf, sp->proto);
				}
				sb_add(&part_buf, ";\n");
			}
			sb_add(&part_buf, "\n");
			for (i = pstart[part]; i < pend[part]; i++) {
				spec *sp = sarr[i];
				if (sp->inline_part)
					continue;
				emitted = 1;
				if (sp->par)
					sb_add(&part_buf, sp->par);
				if (sp->local_inline) {
					sb_add(&part_buf, "static inline ");
					sb_add(&part_buf, spec_inline_attr(sp));
					sb_add(&part_buf, spec_proto_nostatic(sp));
				} else if (sp->local_part) {
					sb_add(&part_buf, pass_spec_attr(sp));
					sb_add(&part_buf, sp->proto);
				} else {
					sb_add(&part_buf, "CTIL_PART_VIS ");
					sb_add(&part_buf, pass_spec_attr(sp));
					sb_add(&part_buf, spec_proto_nostatic(sp));
				}
				sb_add(&part_buf, "\n{\n");
				sb_add(&part_buf, sp->code);
				sb_add(&part_buf, "}\n\n");
			}
			if (!emitted)
				sb_printf(&part_buf, "typedef int ctil_empty_part_%d_;\n", part);
			emit_pfx_buf_write_if_changed(part_buf.p, part_buf.n, &pfx_buf, part_path);
		}
		free(part_buf.p);
		free(pfx_buf.p);
	}
	free(sarr);
	free(sbytes);
}

/* what is refused of a whole program, and what is made of it beside one C file: 1 when nothing is left to write */
int pass_program(FILE *out, lowered *p)
{
	/* every DEFINE-HOST-VAR global is typed and emitted, so that the resolutes can link against it */
	if (!p->engine) {
		L l = host_vars_list();
		for (; CONSP(l); l = CDR(l))
			if (CONSP(CAR(l)) && SYMBOLP(CAR(CAR(l))))
				get_gvar(CAR(CAR(l)), CAR(l));
	}
	refuse_shared_places();
	if (!p->engine)
		refuse_lock_nevers(p->syms, p->n);
	check_globals();
	if (!out) {
		addr_entries = NIL;
		return 1;
	}
	if (ctil_opt.emit_host_h && !p->engine)
		emit_host_header(ctil_opt.emit_host_h);
	assign_spec_sections(p->sps, p->cnames, p->n);
	if (ctil_opt.emit_parts <= 1 || p->engine || !ctil_opt.emit_out_path) {
		if (!p->engine)
			mark_single_tu_inlines();
		return 0;
	}
	p->n_valloc_arenas = classify_valloc_globals(&p->valloc_ginit);
	entry_functions(p, 0);
	emit_parts(out, p);
	free(p->valloc_ginit.p);
	return 1;
}
