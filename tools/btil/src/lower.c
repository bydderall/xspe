/* Lowering of the static runtime subset to C99.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Every function reachable from *CTIL-ENTRIES* is specialised for the types
 * of its arguments and emitted as a C function. The rules (docs/ctil.md):
 *
 *  - Integer expressions have exact types (unsigned-byte N) / (signed-byte N).
 *    Inside (ldb (byte N P) e), (logand MASK e) and (the (unsigned-byte N) e)
 *    the operands of + - * logand logior logxor lognot ash are computed
 *    modulo 2^64 (uint64_t), which is exact for the bits kept.
 *  - Elsewhere arithmetic is exact: plain C when the result fits 64 bits,
 *    else a checked helper (ctilrt.h) that traps. Values held by variables,
 *    slots, parameters and returns are at most 64 bits wide.
 *  - Types of let variables and block results that are assigned wider
 *    values are found by iterating the function to a fixpoint.
 *  - Global variables become C data initialised from their compile-time
 *    values; struct and array values are pointers to that storage.
 */
#ifndef _WIN32
#define _DEFAULT_SOURCE /* mkdtemp under -std=c99 */
#endif
#include "pass.h"
#include "engine.h"
#include "value.h"

#include <ctype.h>
#include <math.h>
#include <stdarg.h>
#include <stdlib.h>
#include <string.h>
#ifndef _WIN32
#include <unistd.h>
#endif
const char *ctil_prefix = "kit";

/* ---- strings ----------------------------------------------------------------- */

void sb_addn(sbuf *b, const char *s, size_t n)
{
	if (b->n + n + 1 > b->cap) {
		size_t need = b->n + n + 1;
		size_t ncap = b->cap ? b->cap * 2 : 256;
		while (ncap < need)
			ncap = ncap * 2;
		b->cap = ncap;
		b->p = realloc(b->p, b->cap);
	}
	memcpy(b->p + b->n, s, n);
	b->n += n;
	b->p[b->n] = 0;
}

void sb_add(sbuf *b, const char *s) { sb_addn(b, s, strlen(s)); }

static int ctil_vfmt(char *buf, size_t cap, const char *f, va_list ap);

void sb_printf(sbuf *b, const char *f, ...)
{
	char tmp[4096];
	va_list ap, ap2;
	int n;
	va_start(ap, f);
	va_copy(ap2, ap);
	n = ctil_vfmt(tmp, sizeof tmp, f, ap2);
	va_end(ap2);
	if (n >= 0) {
		va_end(ap);
		sb_addn(b, tmp, (size_t)n);
		return;
	}
	n = vsnprintf(tmp, sizeof tmp, f, ap);
	va_end(ap);
	if (n < (int)sizeof tmp) {
		sb_addn(b, tmp, (size_t)n);
		return;
	}
	{
		char *big = malloc((size_t)n + 1);
		va_start(ap, f);
		vsnprintf(big, (size_t)n + 1, f, ap);
		va_end(ap);
		sb_addn(b, big, (size_t)n);
		free(big);
	}
}

char *sb_take(sbuf *b)
{
	char *r = ctil_text(b->p ? b->p : "", b->n);
	free(b->p);
	b->p = NULL;
	b->n = b->cap = 0;
	return r;
}

char *sb_hold(sbuf *b)
{
	char *r;
	if (!b->p)
		sb_add(b, "");
	r = realloc(b->p, b->n + 1);
	if (!r)
		r = b->p; /* as large as it was */
	b->p = NULL;
	b->n = b->cap = 0;
	return r;
}

static int ctil_vfmt(char *buf, size_t cap, const char *f, va_list ap)
{
	size_t len = 0;
	const char *p = f;
	if (cap == 0)
		return -1;
	while (*p) {
		if (*p != '%') {
			const char *q = p + 1;
			size_t run;
			while (*q && *q != '%')
				q++;
			run = (size_t)(q - p);
			if (len + run >= cap)
				return -1;
			memcpy(buf + len, p, run);
			len += run;
			p = q;
			continue;
		}
		p++;
		if (*p == '%') {
			if (len + 1 >= cap)
				return -1;
			buf[len++] = '%';
			p++;
			continue;
		}
		{
			int is_long = 0, is_ll = 0;
			char conv;
			if (*p == 'l') {
				p++;
				if (*p == 'l') {
					is_ll = 1;
					p++;
				} else {
					is_long = 1;
				}
			}
			conv = *p;
			if (!conv || (conv != 'c' && conv != 's' && conv != 'd' && conv != 'u' && conv != 'x' && conv != 'X'))
				return -1;
			if ((is_long || is_ll) && (conv == 'c' || conv == 's'))
				return -1;
			p++;
			if (conv == 'c') {
				int v = va_arg(ap, int);
				if (len + 1 >= cap)
					return -1;
				buf[len++] = (char)v;
			} else if (conv == 's') {
				const char *s = va_arg(ap, char *);
				size_t sl;
				if (!s)
					s = "(null)";
				sl = strlen(s);
				if (len + sl >= cap)
					return -1;
				memcpy(buf + len, s, sl);
				len += sl;
			} else {
				uint64_t u;
				char rev[32];
				int rl = 0;
				int negative = 0;
				if (conv == 'd') {
					if (is_ll) {
						long long v = va_arg(ap, long long);
						if (v < 0) {
							negative = 1;
							u = (uint64_t)(-(v + 1)) + 1u;
						} else
							u = (uint64_t)v;
					} else if (is_long) {
						long v = va_arg(ap, long);
						if (v < 0) {
							negative = 1;
							u = (uint64_t)(-(v + 1)) + 1u;
						} else
							u = (uint64_t)v;
					} else {
						int v = va_arg(ap, int);
						if (v < 0) {
							negative = 1;
							u = (uint64_t)(-(v + 1)) + 1u;
						} else
							u = (uint64_t)v;
					}
				} else {
					if (is_ll)
						u = va_arg(ap, unsigned long long);
					else if (is_long)
						u = va_arg(ap, unsigned long);
					else
						u = va_arg(ap, unsigned int);
				}
				if (negative) {
					if (len + 1 >= cap)
						return -1;
					buf[len++] = '-';
				}
				if (u == 0) {
					rev[rl++] = '0';
				} else if (conv == 'x' || conv == 'X') {
					const char *digits = conv == 'x' ? "0123456789abcdef" : "0123456789ABCDEF";
					while (u) {
						rev[rl++] = digits[u & 15u];
						u >>= 4;
					}
				} else {
					while (u) {
						rev[rl++] = (char)('0' + (u % 10u));
						u /= 10u;
					}
				}
				if (len + (size_t)rl >= cap)
					return -1;
				while (rl > 0)
					buf[len++] = rev[--rl];
			}
		}
	}
	buf[len] = 0;
	return (int)len;
}

char *fmt(const char *f, ...)
{
	char tmp[8192];
	va_list ap, ap2;
	int n;
	va_start(ap, f);
	va_copy(ap2, ap);
	n = ctil_vfmt(tmp, sizeof tmp, f, ap2);
	va_end(ap2);
	if (n >= 0) {
		va_end(ap);
		return ctil_text(tmp, (size_t)n);
	}
	n = vsnprintf(tmp, sizeof tmp, f, ap);
	va_end(ap);
	if (n >= (int)sizeof tmp) {
		char *big = malloc((size_t)n + 1);
		char *r;
		va_start(ap, f);
		vsnprintf(big, (size_t)n + 1, f, ap);
		va_end(ap);
		r = ctil_text(big, (size_t)n);
		free(big);
		return r;
	}
	return ctil_text(tmp, (size_t)n);
}

/* ---- symbols used here --------------------------------------------------------- */

L S_P_TYPE = ABSENT, S_P_STRUCT_SLOTS = ABSENT, S_P_STRUCT_INCLUDE = ABSENT;
static L S_P_STRUCT_OWN_SLOTS = ABSENT, S_P_DEFTYPE = ABSENT, S_P_POSITIONAL_TWIN = ABSENT;
static L S_P_COMPILER_MACRO = ABSENT;
static L S_LW_IF = ABSENT, S_LW_ADD = ABSENT, S_LW_SUB = ABSENT;
static L S_LW_NUMEQ = ABSENT, S_LW_GT = ABSENT, S_LW_LT = ABSENT;
static L S_LW_LOGBITP = ABSENT, S_LW_NOT = ABSENT;

static void lower_syms_init(void)
{
	if (S_P_TYPE != ABSENT)
		return;
	S_P_TYPE = intern("%TYPE");
	S_P_STRUCT_SLOTS = intern("%STRUCT-SLOTS");
	S_P_STRUCT_INCLUDE = intern("%STRUCT-INCLUDE");
	S_P_STRUCT_OWN_SLOTS = intern("%STRUCT-OWN-SLOTS");
	S_P_DEFTYPE = intern("%DEFTYPE");
	S_P_POSITIONAL_TWIN = intern("%POSITIONAL-TWIN");
	S_P_COMPILER_MACRO = intern("%COMPILER-MACRO");
	S_LW_IF = intern("IF");
	S_LW_ADD = intern("+");
	S_LW_SUB = intern("-");
	S_LW_NUMEQ = intern("=");
	S_LW_GT = intern(">");
	S_LW_LT = intern("<");
	S_LW_LOGBITP = intern("LOGBITP");
	S_LW_NOT = intern("NOT");
}

L getprop_sym(L sym, L k)
{
	L pl;
	if (!SYMBOLP(sym))
		return NIL;
	for (pl = SYM_PLIST(sym); CONSP(pl) && CONSP(CDR(pl)); pl = CDR(CDR(pl)))
		if (CAR(pl) == k)
			return CAR(CDR(pl));
	return NIL;
}

int sym_is(L x, nview name) { return SYMBOLP(x) && NV_EQ(SYM_NV(x), name); }

/* ---- types --------------------------------------------------------------------- */

lt *lt_new(int k)
{
	lt *t = ctil_alloc(sizeof *t); /* zeroed, and never used before: a memset would only touch it */
	t->k = k;
	return t;
}

static lt lt_k_cache[16];
static lt lt_int_cache[2][513];
static int lt_cache_ready;

static void lt_cache_init(void)
{
	int s, b, k;
	for (k = 0; k <= LT_NONE; k++)
		lt_k_cache[k].k = k;
	for (s = 0; s < 2; s++)
		for (b = 1; b <= 512; b++) {
			lt_int_cache[s][b].k = LT_INT;
			lt_int_cache[s][b].sgn = s;
			lt_int_cache[s][b].bits = b;
		}
	lt_cache_ready = 1;
}

lt *lt_k(int k)
{
	if (!lt_cache_ready)
		lt_cache_init();
	if (k == LT_BOT || k == LT_BOOL || k == LT_NIL || k == LT_F32 || k == LT_F64 || k == LT_STR ||
	    k == LT_KW || k == LT_NONE)
		return &lt_k_cache[k];
	return lt_new(k);
}

const iv *iv_keep(iv v)
{
	iv *p = ctil_alloc(sizeof *p);
	*p = v;
	return p;
}

lt *lt_int(int sgn, int bits)
{
	if (!lt_cache_ready)
		lt_cache_init();
	if (bits < 1)
		bits = 1;
	if (bits <= 512)
		return &lt_int_cache[sgn ? 1 : 0][bits];
	{
		lt *t = lt_new(LT_INT);
		t->sgn = sgn ? 1 : 0;
		t->bits = bits;
		return t;
	}
}

static lt **lt_const_tab;
static size_t lt_const_cap, lt_const_n;

static uint64_t lt_const_hash(int sgn, int bits, uint64_t w0, uint64_t ext)
{
	uint64_t h = ((uint64_t)(unsigned)sgn << 62) ^ ((uint64_t)(unsigned)bits << 48) ^ w0 ^ (ext & 0x9E3779B97F4A7C15ull);
	h ^= h >> 33;
	h *= 0xff51afd7ed558ccdull;
	h ^= h >> 33;
	return h;
}

static lt *lt_int_const(int sgn, int bits, iv k)
{
	int i, fits = 1;
	uint64_t ext = k.w[0] & (UINT64_C(1) << 63) ? ~(uint64_t)0 : 0;
	sgn = sgn ? 1 : 0;
	if (bits < 1)
		bits = 1;
	if (!sgn)
		ext = 0;
	for (i = 1; i < IV_WORDS; i++)
		if (k.w[i] != ext) {
			fits = 0;
			break;
		}
	if (fits) {
		size_t mask, s;
		if ((lt_const_n + 1u) * 2u > lt_const_cap) {
			size_t ncap = lt_const_cap ? lt_const_cap * 2u : 4096u, j;
			lt **nt = calloc(ncap, sizeof *nt);
			if (!nt) {
				fputs("ctil: out of memory\n", stderr);
				exit(2);
			}
			mask = ncap - 1u;
			for (j = 0; j < lt_const_cap; j++)
				if (lt_const_tab[j]) {
					lt *e = lt_const_tab[j];
					uint64_t eext = e->sgn && (e->cval->w[0] & (UINT64_C(1) << 63)) ? ~(uint64_t)0 : 0;
					s = (size_t)lt_const_hash(e->sgn, e->bits, e->cval->w[0], eext) & mask;
					while (nt[s])
						s = (s + 1u) & mask;
					nt[s] = e;
				}
			free(lt_const_tab);
			lt_const_tab = nt;
			lt_const_cap = ncap;
		}
		mask = lt_const_cap - 1u;
		s = (size_t)lt_const_hash(sgn, bits, k.w[0], ext) & mask;
		while (lt_const_tab[s]) {
			lt *e = lt_const_tab[s];
			if (e->sgn == sgn && e->bits == bits && iv_eq(*e->cval, k))
				return e;
			s = (s + 1u) & mask;
		}
		{
			lt *t = lt_new(LT_INT);
			t->sgn = sgn;
			t->bits = bits;
			t->isconst = 1;
			t->cval = iv_keep(k);
			lt_const_tab[s] = t;
			lt_const_n++;
			return t;
		}
	}
	{
		lt *t = lt_new(LT_INT);
		t->sgn = sgn;
		t->bits = bits;
		t->isconst = 1;
		t->cval = iv_keep(k);
		return t;
	}
}

int lt_same(const lt *a, const lt *b)
{
	if (a == b)
		return 1;
	if (!a || !b || a->k != b->k)
		return 0;
	switch (a->k) {
	case LT_INT:
		return a->sgn == b->sgn && a->bits == b->bits && a->isconst == b->isconst &&
		       (!a->isconst || iv_eq(*a->cval, *b->cval));
	case LT_STRUCT:
		return a->sname == b->sname;
	case LT_ARRAY:
		return a->n == b->n && lt_same(a->elem, b->elem) && (a->ne == b->ne || (a->ne && b->ne && !strcmp(a->ne, b->ne)));
	case LT_KW:
		return a->isconst == b->isconst && (!a->isconst || iv_eq(*a->cval, *b->cval));
	case LT_MV: {
		int i;
		if (a->nv != b->nv)
			return 0;
		for (i = 0; i < a->nv; i++)
			if (!lt_same(a->vs[i], b->vs[i]))
				return 0;
		return 1;
	}
	default:
		return 1;
	}
}

static int sbits(const lt *t) { return t->sgn ? t->bits : t->bits + 1; }

L struct_parent(L s)
{
	if (S_P_STRUCT_INCLUDE == ABSENT)
		lower_syms_init();
	return getprop_sym(s, S_P_STRUCT_INCLUDE);
}

int struct_isa(L child, L parent)
{
	while (child != NIL) {
		if (child == parent)
			return 1;
		child = struct_parent(child);
	}
	return 0;
}

lt *lt_join(lt *a, lt *b)
{
	if (!a || a->k == LT_BOT)
		return b;
	if (!b || b->k == LT_BOT)
		return a;
	if (a->k == LT_INT && b->k == LT_INT && (a->isconst || b->isconst)) {
		lt *x = lt_int(a->sgn, a->bits), *y = lt_int(b->sgn, b->bits);
		return lt_join(x, y);
	}
	if (lt_same(a, b))
		return a;
	if (a->k == LT_INT && b->k == LT_INT) {
		int s = sbits(a) > sbits(b) ? sbits(a) : sbits(b);
		if (!a->sgn && !b->sgn)
			return lt_int(0, a->bits > b->bits ? a->bits : b->bits);
		/* values of at most 128 bits stay in that class (a 128-bit unsigned
		 * and a signed one: the signed 128 bits, checked where narrowed) */
		return lt_int(1, a->bits <= 128 && b->bits <= 128 && s > 128 ? 128 : s);
	}
	if ((a->k == LT_BOOL || a->k == LT_NIL) && (b->k == LT_BOOL || b->k == LT_NIL))
		return lt_k(LT_BOOL);
	if (a->k == LT_KW && b->k == LT_KW)
		return lt_k(LT_KW); /* two keywords, not both the one constant */
	if (a->k == LT_MV || b->k == LT_MV)
		return pass_mv_join(a, b);
	if (a->k == LT_STRUCT && b->k == LT_STRUCT) {
		if (struct_isa(a->sname, b->sname))
			return b;
		if (struct_isa(b->sname, a->sname))
			return a;
	}
	return lt_k(LT_NONE);
}

/* clamp an exact integer type to what storage holds: 256 bits, checked, as
 * an exact result's type grows (a loop's variable converges there); a type
 * of exactly 512 bits, a zmm value's (a declaration, WRAP 512, a field of
 * a 512-bit value), keeps its <prefix>_u512 */
lt *lt_clamp(lt *t)
{
	if (t && t->k == LT_INT && t->bits > 256 && t->bits != 512)
		return lt_int(t->sgn, 256);
	return t;
}

/* widen an integer type to its C storage class (fewer specialisations) */
lt *lt_storage(lt *t)
{
	if (t && t->k == LT_INT) {
		int b = t->bits <= 8 ? 8 : t->bits <= 16 ? 16 : t->bits <= 32 ? 32 : t->bits <= 64 ? 64
			: t->bits <= 128 ? 128 : t->bits <= 256 ? 256 : 512;
		return lt_int(t->sgn, b);
	}
	if (t && t->k == LT_KW && t->isconst)
		return lt_k(LT_KW);
	return t;
}

/* ---- keywords at run time: each its number, from 1 in the order the lowering meets them (nil is
 * never a keyword's value: a keyword or nil has no type) ---------------------------------------- */

static L kw_table = NIL; /* the keywords met, the last first */
static int kw_count = 0;

int kw_id(L sym)
{
	L p;
	int i = kw_count;
	for (p = kw_table; CONSP(p); p = CDR(p), i--)
		if (CAR(p) == sym)
			return i;
	kw_table = cons(sym, kw_table);
	return ++kw_count;
}

static lt **kw_const_cache;
static int kw_const_cap;

static lt *lt_kw_const(int id)
{
	lt *t;
	if (id >= 0 && id < kw_const_cap && kw_const_cache[id])
		return kw_const_cache[id];
	if (id >= 0 && id < 65536) {
		if (id >= kw_const_cap) {
			int ncap = kw_const_cap ? kw_const_cap * 2 : 256;
			lt **nt;
			while (ncap <= id)
				ncap *= 2;
			nt = calloc((size_t)ncap, sizeof *nt);
			if (nt) {
				if (kw_const_cache)
					memcpy(nt, kw_const_cache, (size_t)kw_const_cap * sizeof *nt);
				free(kw_const_cache);
				kw_const_cache = nt;
				kw_const_cap = ncap;
			}
		}
	}
	t = lt_new(LT_KW);
	t->isconst = 1;
	t->cval = iv_keep(iv_from_i64(id));
	if (id >= 0 && id < kw_const_cap)
		kw_const_cache[id] = t;
	return t;
}

int is_struct_name(L s)
{
	if (S_P_STRUCT_SLOTS == ABSENT)
		lower_syms_init();
	return SYMBOLP(s) && getprop_sym(s, S_P_STRUCT_SLOTS) != NIL;
}

L expand_deftype(L spec, L form)
{
	int guard = 0;
	if (S_P_DEFTYPE == ABSENT)
		lower_syms_init();
	if (CONSP(spec) && CAR(spec) == S_QUOTE && CONSP(CDR(spec)))
		spec = CAR(CDR(spec));
	for (;;) {
		L name = CONSP(spec) ? CAR(spec) : spec;
		L fn;
		if (!SYMBOLP(name))
			return spec;
		fn = getprop_sym(name, S_P_DEFTYPE);
		if (fn == NIL)
			return spec;
		if (++guard > 32)
			ctil_error(form != NIL ? form : spec, "deftype expansion limit exceeded (32 rounds)");
		spec = apply_fn(fn, CONSP(spec) ? CDR(spec) : NIL);
	}
}

int int_of(L x, L form)
{
	if (IMMP(x))
		return (int)ctil_imm_decode(x);
	if (!INTP(x) || !iv_fits_i64(INT_IV(x)))
		ctil_error(form, "integer expected in type specifier");
	return (int)iv_to_i64(INT_IV(x));
}

int len_of_iv(iv v) { return iv_length(v); }

lt *lt_parse(L spec, L form)
{
	{
		lt *t = pass_type(spec);
		if (t)
			return t;
	}
	spec = expand_deftype(spec, form);
	if (spec == T)
		return NULL;
	if (SYMBOLP(spec)) {
		const char *n = SYM_NAME(spec);
		nview nv = SYM_NV(spec);
		if (NV_EQ(nv, NV(BIT)))
			return lt_int(0, 1);
		if (NV_EQ(nv, NV(FIXNUM)))
			return lt_int(1, 64);
		if (NV_EQ(nv, NV(BOOLEAN)))
			return lt_k(LT_BOOL);
		if (NV_EQ(nv, NV(NULL)))
			return lt_k(LT_NIL);
		if (NV_EQ(nv, NV(SINGLE_FLOAT)) || NV_EQ(nv, NV(SHORT_FLOAT)))
			return lt_k(LT_F32);
		if (NV_EQ(nv, NV(DOUBLE_FLOAT)) || NV_EQ(nv, NV(LONG_FLOAT)))
			return lt_k(LT_F64);
		if (NV_EQ(nv, NV(STRING)) || NV_EQ(nv, NV(SIMPLE_STRING)))
			return lt_k(LT_STR);
		if (NV_EQ(nv, NV(KEYWORD)))
			return lt_k(LT_KW);
		if (is_struct_name(spec)) {
			lt *t = lt_new(LT_STRUCT);
			t->sname = spec;
			need_struct(spec);
			return t;
		}
		ctil_error(form, "type %s has no fixed-width runtime representation", n);
	}
	if (CONSP(spec)) {
		L h = CAR(spec), a = CDR(spec);
		if (sym_is(h, NV(UNSIGNED_BYTE)))
			return lt_int(0, int_of(car(a), form));
		if (sym_is(h, NV(SIGNED_BYTE)))
			return lt_int(1, int_of(car(a), form));
		if (sym_is(h, NV(MOD))) {
			int o = 0;
			return lt_int(0, len_of_iv(iv_sub(INT_IV(car(a)), iv_from_i64(1), &o)));
		}
		if (sym_is(h, NV(INTEGER))) {
			L lo = car(a), hi = car(cdr(a));
			if (!INTP(lo) || !INTP(hi))
				ctil_error(form, "unbounded INTEGER type has no runtime representation");
			if (iv_sign(INT_IV(lo)) >= 0)
				return lt_int(0, len_of_iv(INT_IV(hi)));
			{
				int l1 = len_of_iv(INT_IV(lo)), l2 = len_of_iv(INT_IV(hi));
				return lt_int(1, (l1 > l2 ? l1 : l2) + 1);
			}
		}
		if (sym_is(h, NV(SIMPLE_ARRAY)) || sym_is(h, NV(ARRAY)) || sym_is(h, NV(VECTOR))) {
			lt *t = lt_new(LT_ARRAY);
			L dims = car(cdr(a));
			t->elem = lt_parse(car(a), form);
			if (!t->elem)
				ctil_error(form, "array element type T has no runtime representation");
			if (sym_is(h, NV(VECTOR)))
				t->n = int_of(dims, form);
			else if (CONSP(dims) && CDR(dims) == NIL)
				t->n = int_of(CAR(dims), form);
			else
				ctil_error(form, "only one-dimensional arrays of constant size are supported");
			return t;
		}
		if (sym_is(h, NV(MEMBER)) && list_length(a) == 2 &&
		    ((car(a) == T && car(cdr(a)) == NIL) || (car(a) == NIL && car(cdr(a)) == T)))
			return lt_k(LT_BOOL);
		if (sym_is(h, NV(EQL)) && INTP(car(a))) {
			iv v = INT_IV(car(a));
			return iv_negp(v) ? lt_int(1, len_of_iv(v) + 1) : lt_int(0, len_of_iv(v));
		}
	}
	ctil_error(form, "unsupported runtime type %s", print_to_string(spec, 1));
}

char *lt_str(const lt *t)
{
	if (!t)
		return "T";
	switch (t->k) {
	case LT_BOT:
		return "<unknown>";
	case LT_INT:
		return fmt("(%s %d)", t->sgn ? "signed-byte" : "unsigned-byte", t->bits);
	case LT_BOOL:
		return "boolean";
	case LT_NIL:
		return "null";
	case LT_F32:
		return "single-float";
	case LT_F64:
		return "double-float";
	case LT_STRUCT:
		return fmt("%s", SYM_NAME(t->sname));
	case LT_ARRAY:
		return fmt("(simple-array %s (%ld))", lt_str(t->elem), t->n);
	case LT_KW:
		return "keyword";
	case LT_MV: {
		sbuf b = {0, 0, 0};
		int i;
		sb_add(&b, "(values");
		for (i = 0; i < t->nv; i++)
			sb_printf(&b, " %s", lt_str(t->vs[i]));
		sb_add(&b, ")");
		return sb_take(&b);
	}
	case LT_STR:
		return "string";
	default:
		return "<no value>";
	}
}

char *mangle(const char *prefix, L sym)
{
	static const char hex[] = "0123456789abcdef";
	char buf[512];
	size_t n = 0, plen = strlen(prefix);
	const char *p = SYM_NAME(sym);
	int with_pkg = strcmp(prefix, PFX "host_") && SYM_HOME(sym) && SYM_HOME(sym) != pkg_cl &&
		       SYM_HOME(sym) != pkg_user && SYM_HOME(sym) != pkg_kw;
	/* fast path into stack buffer for all normal identifiers */
	if (plen + 32 < sizeof buf) {
		memcpy(buf, prefix, plen);
		n = plen;
		if (with_pkg) {
			const char *pn = SYM_HOME(sym)->name, *dot = strrchr(pn, '.');
			for (pn = dot ? dot + 1 : pn; *pn; pn++) {
				if (n + 4 >= sizeof buf)
					goto slow;
				buf[n++] = (char)(isalnum((unsigned char)*pn) ? tolower((unsigned char)*pn) : '_');
			}
			if (n + 4 >= sizeof buf)
				goto slow;
			buf[n++] = '_';
			buf[n++] = '_';
		}
		for (; *p; p++) {
			unsigned char c = (unsigned char)*p;
			if (n + 4 >= sizeof buf)
				goto slow;
			if (isalnum(c))
				buf[n++] = (char)tolower(c);
			else if (c == '-')
				buf[n++] = '_';
			else if (c == '*')
				buf[n++] = 'S';
			else if (c == '+')
				buf[n++] = 'P';
			else if (c == '%')
				buf[n++] = 'Q';
			else if (c == '/') {
				buf[n++] = '_';
				buf[n++] = '_';
			} else {
				buf[n++] = 'X';
				buf[n++] = hex[c >> 4];
				buf[n++] = hex[c & 15u];
			}
		}
		return ctil_text(buf, n);
	}
slow:
	{
		sbuf b = {0, 0, 0};
		p = SYM_NAME(sym);
		sb_addn(&b, prefix, plen);
		if (with_pkg) {
			const char *pn = SYM_HOME(sym)->name, *dot = strrchr(pn, '.');
			for (pn = dot ? dot + 1 : pn; *pn; pn++) {
				char ch = (char)(isalnum((unsigned char)*pn) ? tolower((unsigned char)*pn) : '_');
				sb_addn(&b, &ch, 1);
			}
			sb_addn(&b, "__", 2);
		}
		for (; *p; p++) {
			unsigned char c = (unsigned char)*p;
			if (isalnum(c)) {
				char ch = (char)tolower(c);
				sb_addn(&b, &ch, 1);
			} else if (c == '-')
				sb_addn(&b, "_", 1);
			else if (c == '*')
				sb_addn(&b, "S", 1);
			else if (c == '+')
				sb_addn(&b, "P", 1);
			else if (c == '%')
				sb_addn(&b, "Q", 1);
			else if (c == '/')
				sb_addn(&b, "__", 2);
			else {
				char e[3];
				e[0] = 'X', e[1] = hex[c >> 4], e[2] = hex[c & 15u];
				sb_addn(&b, e, 3);
			}
		}
		return sb_take(&b);
	}
}

/* MANGLE for a variable: an uninterned symbol's name without its last digits. GENSYM ends a name with its counter,
 * which the evaluator draws from too, and again after each collection (it expands a form once more when a
 * collection has cleared its expansions), so that number follows the collections and would rename the variable
 * with them. A local carries its number in the function instead (bind_local), a parameter its position. */
char *mangle_var(const char *prefix, L sym)
{
	char *m = mangle(prefix, sym);
	size_t k = strlen(m), lo = strlen(prefix);
	if (!SYM_HOME(sym))
		while (k > lo && isdigit((unsigned char)m[k - 1]))
			m[--k] = 0;
	return m;
}

/* parameter I's C name */
static char *param_name(L sym, int i)
{
	return SYM_HOME(sym) ? mangle("p_", sym) : fmt("%s_%d", mangle_var("p_", sym), i);
}

static const char *int_ctype(int sgn, int bits)
{
	if (bits > 64)
		return sgn ? "int64_t" : "uint64_t";
	if (sgn)
		return bits <= 8 ? "int8_t" : bits <= 16 ? "int16_t" : bits <= 32 ? "int32_t" : "int64_t";
	return bits <= 8 ? "uint8_t" : bits <= 16 ? "uint16_t" : bits <= 32 ? "uint32_t" : "uint64_t";
}

char *struct_cname(L sname)
{
	const char *hc = pass_struct_cname(sname);
	if (hc)
		return fmt(PFX "%s_s", hc);
	return mangle("s_", sname);
}

static char *field_cname(L sname, L slot_sym)
{
	char *hc = pass_field_cname(sname, slot_sym);
	return hc ? hc : mangle("f_", slot_sym);
}

const char *lt_ctype(const lt *t)
{
	switch (t->k) {
	case LT_INT:
		if (t->bits > 512)
			ctil_error(ABSENT, "%s has no runtime storage", lt_str(t));
		if (t->bits > 256)
			return PFX "u512";
		if (t->bits > 128)
			return PFX "u256";
		if (t->bits > 64)
			return PFX "u128";
		return int_ctype(t->sgn, t->bits);
	case LT_BOOL:
	case LT_NIL:
		return "int";
	case LT_F32:
		return "float";
	case LT_F64:
		return "double";
	case LT_STRUCT:
		return fmt("struct %s *", struct_cname(t->sname));
	case LT_ARRAY:
		return fmt("%s *", t->elem->k == LT_STRUCT ? fmt("struct %s", struct_cname(t->elem->sname))
							  : lt_ctype(t->elem));
	case LT_STR:
		return "const char *";
	case LT_KW:
		return "uint32_t";
	case LT_MV:
		return pass_mv_struct(t);
	default:
		return "void";
	}
}

/* ---- program state --------------------------------------------------------------- */

/* the type store: the type of each variable at each binding form, for each specialisation. One arena of
 * all the specialisations' entries, a structure of arrays indexed by a u32 (0: none), with an
 * open-addressing index on (specialisation, form, variable). Entries are never removed: a specialisation
 * keeps its store across its passes, and the collector sees each entry's form and variable (lower_roots) */
#define TS_SLOTS (2u * CTIL_MAX_TYPE_ENTRIES)
struct ts_store *ts_st;
#define ts_spec (ts_st->spec)
#define ts_key (ts_st->key)
#define ts_var (ts_st->var)
#define ts_lastit (ts_st->lastit)
#define ts_nchg (ts_st->nchg)
#define ts_frozen (ts_st->frozen)
#define ts_assigned (ts_st->assigned)
static uint32_t ts_n;                              /* entries made; entry 0 is none */
uint32_t *ts_slot;                           /* dynamic open-addressing index, 0 empty */
uint32_t ts_cap;                             /* power of two, grows on demand up to TS_SLOTS */

typedef struct sdef {
	L name;
	int emitted;
	struct sdef *next;
} sdef;

spec *specs;
static sym_specs *sym_spec_tab;
static size_t sym_spec_cap, sym_spec_used;

static size_t sym_spec_slot(sym_specs *tab, size_t cap, L sym)
{
	size_t i = (size_t)(((uintptr_t)sym >> 4) * 2654435761u) & (cap - 1);
	while (tab[i].sym && tab[i].sym != sym)
		i = (i + 1) & (cap - 1);
	return i;
}

/* SYM's specs; NULL when it has none and MAKE is 0 */
sym_specs *specs_of(L sym, int make)
{
	size_t i;
	if (!sym_spec_cap) {
		if (!make)
			return NULL;
		sym_spec_cap = 1024;
		sym_spec_tab = calloc(sym_spec_cap, sizeof *sym_spec_tab);
		if (!sym_spec_tab)
			ctil_error(ABSENT, "lowering: no memory for the table of %zu functions' specs", sym_spec_cap);
	}
	i = sym_spec_slot(sym_spec_tab, sym_spec_cap, sym);
	if (sym_spec_tab[i].sym || !make)
		return sym_spec_tab[i].sym ? &sym_spec_tab[i] : NULL;
	if (2 * (sym_spec_used + 1) > sym_spec_cap) {
		size_t cap = 2 * sym_spec_cap, k;
		sym_specs *tab = calloc(cap, sizeof *tab);
		if (!tab)
			ctil_error(ABSENT, "lowering: no memory for the table of %zu functions' specs", cap);
		for (k = 0; k < sym_spec_cap; k++)
			if (sym_spec_tab[k].sym)
				tab[sym_spec_slot(tab, cap, sym_spec_tab[k].sym)] = sym_spec_tab[k];
		free(sym_spec_tab);
		sym_spec_tab = tab;
		sym_spec_cap = cap;
		i = sym_spec_slot(sym_spec_tab, sym_spec_cap, sym);
	}
	sym_spec_tab[i].sym = sym;
	sym_spec_used++;
	return &sym_spec_tab[i];
}
gvar *gvars;
static sdef *sdefs;
sbuf structs_out;
const char *lowering_engine;
static int spec_counter;

void emit(fctx *c, const char *f, ...)
#if defined(__GNUC__)
    __attribute__((format(printf, 2, 3)))
#endif
    ;

void emit(fctx *c, const char *f, ...)
{
	/* Deeply nested generated decisions need no more leading space. */
	static const char tabs[] = "\t\t\t\t\t\t\t\t";
	char buf[4096];
	va_list ap, ap2;
	int n;
	if (c->ind > 0)
		sb_addn(c->out, tabs, (size_t)c->ind < sizeof tabs ? (size_t)c->ind : sizeof tabs - 1);
	va_start(ap, f);
	va_copy(ap2, ap);
	n = ctil_vfmt(buf, sizeof buf - 1, f, ap2);
	va_end(ap2);
	if (n >= 0) {
		va_end(ap);
		buf[n] = '\n';
		sb_addn(c->out, buf, (size_t)n + 1);
		return;
	}
	n = vsnprintf(buf, sizeof buf - 1, f, ap);
	va_end(ap);
	if (n < (int)(sizeof buf - 1)) {
		buf[n] = '\n';
		sb_addn(c->out, buf, (size_t)n + 1);
		return;
	}
	{
		char *tmp = malloc((size_t)n + 2);
		va_start(ap, f);
		vsnprintf(tmp, (size_t)n + 1, f, ap);
		va_end(ap);
		tmp[n] = '\n';
		sb_addn(c->out, tmp, (size_t)n + 1);
		free(tmp);
	}
}

/* the condition of an if: redundant outer parentheses removed, so that
   "if ((a == b))" (clang -Wparentheses-equality) is never written */
static char *cond_text(const char *e)
{
	size_t n = strlen(e);
	while (n >= 2 && e[0] == '(' && e[n - 1] == ')') {
		size_t i;
		int d = 0;
		for (i = 0; i < n; i++) {
			if (e[i] == '(')
				d++;
			else if (e[i] == ')' && --d == 0)
				break;
		}
		if (i != n - 1)
			break;
		e++;
		n -= 2;
	}
	return ctil_text(e, n);
}

char *newtmp(fctx *c, const char *base) { return fmt("%s%d", base, ++c->tmp); }

char *where(L form)
{
	L w = form != ABSENT && OBJ_LINE(form) ? form : ctil_cur_form;
	if (w != ABSENT && OBJ_LINE(w)) {
		const char *f = ctil_file_name(OBJ_FILE(w)), *s = strrchr(f, '/');
		return fmt("\"%s:%u\"", s ? s + 1 : f, OBJ_LINE(w));
	}
	return "\"?\"";
}

/* the index's first slot for (spec, key, var): SplitMix64's mixing function [SPLITMIX] on the two
 * handles, the spec's id added as its increment */
static inline uint32_t ts_hash_raw(uint32_t sp, L key, L v)
{
	uint64_t z = ((uint64_t)key << 32 | v) + (uint64_t)sp * 0x9E3779B97F4A7C15ull;
	z = (z ^ (z >> 30)) * 0xBF58476D1CE4E5B9ull;
	z = (z ^ (z >> 27)) * 0x94D049BB133111EBull;
	return (uint32_t)(z ^ (z >> 31));
}

static void ts_grow(void)
{
	uint32_t ncap = ts_cap ? ts_cap * 2u : 4096u;
	uint32_t *nt, mask, e;
	if (!ts_st)
		ts_st = (struct ts_store *)ctil_valloc(sizeof *ts_st);
	if (ncap > TS_SLOTS)
		ncap = TS_SLOTS;
	nt = calloc(ncap, sizeof *nt);
	if (!nt) {
		fputs("ctil: out of memory\n", stderr);
		exit(2);
	}
	mask = ncap - 1u;
	for (e = 1; e <= ts_n; e++) {
		uint32_t i = ts_hash_raw(ts_spec[e], ts_key[e], ts_var[e]) & mask;
		while (nt[i] != 0)
			i = (i + 1u) & mask;
		nt[i] = e;
	}
	free(ts_slot);
	ts_slot = nt;
	ts_cap = ncap;
}

static void ts_release(void)
{
	if (ts_st) {
		ctil_vfree(ts_st, sizeof *ts_st);
		ts_st = NULL;
	}
	free(ts_slot);
	ts_slot = NULL;
	ts_n = 0;
	ts_cap = 0;
	free(lt_const_tab);
	lt_const_tab = NULL;
	lt_const_cap = lt_const_n = 0;
	free(kw_const_cache);
	kw_const_cache = NULL;
	kw_const_cap = 0;
}

/* the slot that holds (spec, key, var)'s entry, or the empty slot where it goes */
uint32_t ts_find(uint32_t sp, L key, L v)
{
	uint32_t mask = ts_cap - 1u;
	uint32_t i = ts_hash_raw(sp, key, v) & mask, e;
	while ((e = ts_slot[i]) != 0) {
		if (ts_key[e] == key && ts_var[e] == v && ts_spec[e] == sp)
			break;
		i = (i + 1u) & mask;
	}
	return i;
}

/* the entry of (key, var) in this spec's store, 0 if none */
static uint32_t store_entry(fctx *c, L key, L v)
{
	if (!ts_cap)
		return 0;
	return ts_slot[ts_find(c->sp->id, key, v)];
}

static lt *store_get(fctx *c, L key, L v)
{
	uint32_t e = store_entry(c, key, v);
	return e ? ts_t[e] : NULL;
}

static void store_join(fctx *c, L key, L v, lt *t)
{
	uint32_t i, e;
	if (!ts_cap || (ts_cap < TS_SLOTS && (ts_n + 1u) * 2u >= ts_cap))
		ts_grow();
	i = ts_find(c->sp->id, key, v);
	e = ts_slot[i];
	if (e) {
		lt *j = lt_join(ts_t[e], t);
		if (ts_frozen[e] && j->k == LT_INT && ts_t[e]->k == LT_INT && j->sgn == ts_t[e]->sgn)
			return;
		if (!lt_same(j, ts_t[e])) {
			/* a loop counter grows once a pass, unbounded; straight-line code (fields
			 * deposited one after another higher up) grows many times in one pass, to a
			 * bound: one pass's growths count once, so that code gets its full width */
			if (ts_lastit[e] != c->sp->iters) {
				ts_lastit[e] = c->sp->iters;
				if (ts_nchg[e] < 255)
					ts_nchg[e]++;
			}
			if (ts_nchg[e] > 2 && j->k == LT_INT) {
				j = lt_int(j->sgn, j->sgn || j->bits <= 64 ? 64 : j->bits <= 128 ? 128 : j->bits <= 256 ? 256 : 512);
				ts_frozen[e] = 1;
			}
			ts_t[e] = j;
			c->changed = 1;
		}
		return;
	}
	if (ts_n + 1 >= CTIL_MAX_TYPE_ENTRIES)
		ctil_error(key, "lowering's type store is full: CTIL_MAX_TYPE_ENTRIES is %u, all in use",
			   (unsigned)CTIL_MAX_TYPE_ENTRIES);
	e = ++ts_n;
	ts_spec[e] = c->sp->id;
	ts_key[e] = key;
	ts_var[e] = v;
	ts_t[e] = t;
	ts_lastit[e] = c->sp->iters;
	ts_slot[i] = e;
	c->changed = 1;
}

static void store_seed(fctx *c, L key, L v, lt *t)
{
	uint32_t i, e;
	if (!ts_cap || (ts_cap < TS_SLOTS && (ts_n + 1u) * 2u >= ts_cap))
		ts_grow();
	i = ts_find(c->sp->id, key, v);
	e = ts_slot[i];
	if (e) {
		store_join(c, key, v, t);
		return;
	}
	if (ts_n + 1 >= CTIL_MAX_TYPE_ENTRIES)
		ctil_error(key, "lowering's type store is full: CTIL_MAX_TYPE_ENTRIES is %u, all in use",
			   (unsigned)CTIL_MAX_TYPE_ENTRIES);
	e = ++ts_n;
	ts_spec[e] = c->sp->id;
	ts_key[e] = key;
	ts_var[e] = v;
	ts_t[e] = t;
	ts_lastit[e] = c->sp->iters;
	ts_slot[i] = e;
}

/* ---- literals ---------------------------------------------------------------------- */

/* unsigned literal of type uint64_t (for shifts, bitwise complement, and modular expressions
 * that rely on 64-bit C type) */
char *u64_lit(uint64_t v) { return fmt("UINT64_C(0x%llX)", (unsigned long long)v); }

/* unsigned literal whose C type may be unsigned int when v fits 32 bits (used where C
 * promotion, an explicit cast, or a uint64_t parameter/initializer widens it) */
char *u_lit(uint64_t v)
{
	if (v <= 9u)
		return fmt("%uu", (unsigned)v);
	if (v <= UINT32_MAX)
		return fmt("0x%Xu", (unsigned)v);
	return u64_lit(v);
}

/* signed literal whose C type may be int when v fits [-INT32_MAX, INT32_MAX] (avoiding
 * INT32_MIN = -2147483648 whose magnitude exceeds signed 32-bit int in C99) */
char *s_lit(int64_t v)
{
	if (v == INT64_MIN)
		return "INT64_MIN";
	if (v >= -INT32_MAX && v <= INT32_MAX)
		return fmt("%d", (int)v);
	return fmt("INT64_C(%lld)", (long long)v);
}

/* true when E is a simple integer literal (no side effects to preserve) */
int is_simple_lit(const char *e)
{
	const char *p;
	if (!e || !*e)
		return 0;
	if (!strncmp(e, "UINT64_C(", 9) || !strncmp(e, "INT64_C(", 8) ||
	    !strcmp(e, "UINT64_MAX") || !strcmp(e, "INT64_MIN"))
		return 1;
	p = *e == '-' ? e + 1 : e;
	if (!isdigit((unsigned char)*p))
		return 0;
	if (p[0] == '0' && (p[1] == 'x' || p[1] == 'X')) {
		p += 2;
		if (!isxdigit((unsigned char)*p))
			return 0;
		while (isxdigit((unsigned char)*p))
			p++;
	} else {
		while (isdigit((unsigned char)*p))
			p++;
	}
	if (*p == 'u' || *p == 'U')
		p++;
	return *p == '\0';
}

/* a <prefix>_u256 constant: the value modulo 2^256 (two's complement) */
static char *mk256_lit(iv v)
{
	return fmt(PFX "mk256(%s, %s, %s, %s)", u_lit(v.w[3]), u_lit(v.w[2]), u_lit(v.w[1]), u_lit(v.w[0]));
}

/* a <prefix>_u512 constant: the value modulo 2^512 (two's complement) */
static char *mk512_lit(iv v)
{
	return fmt(PFX "mk512(%s, %s, %s, %s, %s, %s, %s, %s)",
		   u_lit(v.w[7]), u_lit(v.w[6]), u_lit(v.w[5]), u_lit(v.w[4]),
		   u_lit(v.w[3]), u_lit(v.w[2]), u_lit(v.w[1]), u_lit(v.w[0]));
}

static cv int_lit(iv v)
{
	if (!iv_negp(v)) {
		if (!iv_fits_u64(v)) {
			if (iv_length(v) <= 128)
				return CV(fmt(PFX "mk128(%s, %s)", u_lit(v.w[1]), u_lit(v.w[0])),
					  lt_int(0, iv_length(v)));
			if (iv_length(v) <= 256)
				return CV(mk256_lit(v), lt_int(0, iv_length(v)));
			if (iv_length(v) <= 512)
				return CV(mk512_lit(v), lt_int(0, iv_length(v)));
			return CV(NULL, lt_int(0, iv_length(v)));
		}
		return CV(u_lit(iv_lo(v)), lt_int(0, iv_length(v)));
	}
	if (!iv_fits_i64(v)) {
		if (iv_length(v) + 1 <= 128)
			return CV(fmt(PFX "mk128(%s, %s)", u_lit(v.w[1]), u_lit(v.w[0])),
				  lt_int(1, iv_length(v) + 1));
		if (iv_length(v) + 1 <= 256)
			return CV(mk256_lit(v), lt_int(1, iv_length(v) + 1));
		if (iv_length(v) + 1 <= 512)
			return CV(mk512_lit(v), lt_int(1, iv_length(v) + 1));
		return CV(NULL, lt_int(1, iv_length(v) + 1));
	}
	return CV(s_lit(iv_to_i64(v)), lt_int(1, iv_length(v) + 1));
}

char *mask_lit(int n)
{
	return n >= 64 ? "UINT64_MAX" : u_lit(((uint64_t)1 << n) - 1);
}

/* 64-bit mask literal (type uint64_t) for sites that shift or bitwise-negate the mask */
static char *mask64_lit(int n)
{
	return n >= 64 ? "UINT64_MAX" : u64_lit(((uint64_t)1 << n) - 1);
}

char *flt_lit(double v, int dbl)
{
	char b[64];
	snprintf(b, sizeof b, dbl ? "%.17g" : "%.9g", v);
	if (!strchr(b, '.') && !strchr(b, 'e') && !strchr(b, 'n') && !strchr(b, 'i'))
		strcat(b, ".0");
	return dbl ? fmt("%s", b) : fmt("%sf", b);
}

/* ---- memoised expansions: the fixpoint keys types by form identity, so a
 * form must expand to the same forms (and gensyms) on every pass ---------- */

typedef struct {
	L form; /* ABSENT = empty */
	L val;
	uint8_t tag;
} memo_ent;

static memo_ent *memo_ents;
static size_t memo_cap, memo_n;
static int memo_rooted;

static void memo_mark(void)
{
	size_t i;
	for (i = 0; i < memo_cap; i++)
		if (memo_ents[i].form != ABSENT) {
			gc_mark(memo_ents[i].form);
			gc_mark(memo_ents[i].val);
		}
}

static inline size_t memo_hash(L form, uint8_t tag)
{
	uint64_t h = ((uint64_t)tag << 32) | (uint64_t)form;
	h ^= h >> 33;
	h *= 0xff51afd7ed558ccdULL;
	h ^= h >> 33;
	return (size_t)h;
}

static void memo_grow(void)
{
	size_t ncap = memo_cap ? memo_cap * 2 : 8192;
	memo_ent *nt = malloc(ncap * sizeof *nt);
	size_t i, mask = ncap - 1;
	if (!nt) {
		fputs("ctil: out of memory\n", stderr);
		exit(2);
	}
	for (i = 0; i < ncap; i++) {
		nt[i].form = ABSENT;
		nt[i].val = ABSENT;
		nt[i].tag = 0;
	}
	for (i = 0; i < memo_cap; i++)
		if (memo_ents[i].form != ABSENT) {
			size_t s = memo_hash(memo_ents[i].form, memo_ents[i].tag) & mask;
			while (nt[s].form != ABSENT)
				s = (s + 1) & mask;
			nt[s] = memo_ents[i];
		}
	free(memo_ents);
	memo_ents = nt;
	memo_cap = ncap;
	if (!memo_rooted) {
		memo_rooted = 1;
		gc_root_fn(memo_mark);
	}
}

L memo_get(L form, int tag)
{
	size_t mask, s;
	uint8_t t = (uint8_t)tag;
	if (!memo_cap)
		return ABSENT;
	mask = memo_cap - 1;
	s = memo_hash(form, t) & mask;
	for (;;) {
		L f = memo_ents[s].form;
		if (f == ABSENT)
			return ABSENT;
		if (f == form && memo_ents[s].tag == t)
			return memo_ents[s].val;
		s = (s + 1) & mask;
	}
}

void memo_put(L form, int tag, L val)
{
	size_t mask, s;
	uint8_t t = (uint8_t)tag;
	if ((memo_n + 1) * 2 > memo_cap)
		memo_grow();
	mask = memo_cap - 1;
	s = memo_hash(form, t) & mask;
	for (;;) {
		L f = memo_ents[s].form;
		if (f == ABSENT) {
			memo_ents[s].form = form;
			memo_ents[s].val = val;
			memo_ents[s].tag = t;
			memo_n++;
			return;
		}
		if (f == form && memo_ents[s].tag == t) {
			memo_ents[s].val = val;
			return;
		}
		s = (s + 1) & mask;
	}
}

void lower_release_memos(void)
{
	free(memo_ents);
	memo_ents = NULL;
	memo_cap = 0;
	memo_n = 0;
	free(lt_const_tab);
	lt_const_tab = NULL;
	lt_const_cap = lt_const_n = 0;
	free(kw_const_cache);
	kw_const_cache = NULL;
	kw_const_cap = 0;
}

L mexpand(L form, L fenv)
{
	L r, v, op;
	if (!CONSP(form))
		return form;
	op = CAR(form);
	if (!SYMBOLP(op))
		return form;
	/* memoised once for each set of local macros it was expanded under
	 * (MACRO_KEY, eval.c): a form shared by two WITH-ISA bodies, or by two
	 * operands one of which sits inside the other's MACROLET, would
	 * otherwise expand again each time, with new gensyms, and the types of
	 * the function lowering it would never settle */
	if (fenv == NIL || macro_key_eq(NIL, fenv)) {
		if (!(SYM_FLAGS(op) & SF_MACRO))
			return form;
		r = memo_get(form, 0);
		if (r != ABSENT)
			return r;
		r = macroexpand(form, fenv);
		memo_put(form, 0, r);
		return r;
	}
	v = memo_get(form, 100);
	for (r = v; r != ABSENT && CONSP(r); r = CDR(r))
		if (macro_key_eq(CAR(CAR(r)), fenv))
			return CDR(CAR(r));
	r = macroexpand(form, fenv);
	memo_put(form, 100, cons(cons(macro_key(fenv), r), v != ABSENT ? v : NIL));
	return r;
}

/* FORM expanded once (memoised as MEXPAND is, under tag 4): lowering expands a macro a step at a
 * time, so that a primitive a macro expands to (CORE's FMUL from a description's own macro) is
 * lowered as that primitive and not as its expansion */
L mexpand1(L form, L fenv)
{
	L r, v, op;
	int e;
	if (!CONSP(form))
		return form;
	op = CAR(form);
	if (!SYMBOLP(op))
		return form;
	if (fenv == NIL || macro_key_eq(NIL, fenv)) {
		if (!(SYM_FLAGS(op) & SF_MACRO))
			return form;
		r = memo_get(form, 4);
		if (r != ABSENT)
			return r;
		r = macroexpand_1(form, fenv, &e);
		memo_put(form, 4, r);
		return r;
	}
	v = memo_get(form, 104);
	for (r = v; r != ABSENT && CONSP(r); r = CDR(r))
		if (macro_key_eq(CAR(CAR(r)), fenv))
			return CDR(CAR(r));
	r = macroexpand_1(form, fenv, &e);
	memo_put(form, 104, cons(cons(macro_key(fenv), r), v != ABSENT ? v : NIL));
	return r;
}

/* FORM expanded once by a DEFINE-COMPILER-MACRO expander on CAR(FORM), memoised under tag 5
 * (or tag 105 when FENV has local macros), skipped when FENV binds CAR(FORM) locally */
static L cmexpand1(L form, L fenv)
{
	L r, v, op, fn, p;
	if (!CONSP(form))
		return form;
	op = CAR(form);
	if (!SYMBOLP(op))
		return form;
	for (p = fenv; CONSP(p); p = CDR(p))
		if (CONSP(CAR(p)) && CAR(CAR(p)) == op)
			return form;
	if (S_P_COMPILER_MACRO == ABSENT)
		lower_syms_init();
	fn = getprop_sym(op, S_P_COMPILER_MACRO);
	if (fn == NIL)
		return form;
	if (fenv == NIL || macro_key_eq(NIL, fenv)) {
		r = memo_get(form, 5);
		if (r != ABSENT)
			return r;
		r = apply_fn(fn, list2(form, fenv));
		if (r != form && CONSP(r)) {
			OBJ_FILE(r) = OBJ_FILE(form);
			OBJ_LINE(r) = OBJ_LINE(form);
		}
		memo_put(form, 5, r);
		return r;
	}
	v = memo_get(form, 105);
	for (r = v; r != ABSENT && CONSP(r); r = CDR(r))
		if (macro_key_eq(CAR(CAR(r)), fenv))
			return CDR(CAR(r));
	r = apply_fn(fn, list2(form, fenv));
	if (r != form && CONSP(r)) {
		OBJ_FILE(r) = OBJ_FILE(form);
		OBJ_LINE(r) = OBJ_LINE(form);
	}
	memo_put(form, 105, cons(cons(macro_key(fenv), r), v != ABSENT ? v : NIL));
	return r;
}

static int body_assigns_form(L x, L sym, L fenv, int depth);

int body_assigns_list(L forms, L sym, L fenv, int depth)
{
	for (; CONSP(forms); forms = CDR(forms))
		if (body_assigns_form(CAR(forms), sym, fenv, depth))
			return 1;
	return 0;
}

int fenv_local_fn(L fenv, L op)
{
	for (; CONSP(fenv); fenv = CDR(fenv)) {
		L e = CAR(fenv);
		if (CONSP(e) && CAR(e) == op)
			return CDR(e) == T;
	}
	return 0;
}

int body_assigns_ll(L params, L body, L sym, L fenv, int depth)
{
	L p;
	for (p = params; CONSP(p); p = CDR(p)) {
		L x = CAR(p);
		if (x == S_OPTIONAL || x == S_KEY || x == S_REST || x == S_BODY ||
		    x == S_AUX || x == S_ALLOW_OTHER_KEYS)
			continue;
		if (CONSP(x)) {
			L v = CAR(x);
			if (CONSP(CDR(x)) && body_assigns_form(CAR(CDR(x)), sym, fenv, depth + 1))
				return 1;
			if (CONSP(v))
				v = car(CDR(v));
			if (v == sym || (CONSP(CDR(x)) && CONSP(CDR(CDR(x))) && CAR(CDR(CDR(x))) == sym))
				return 0;
		} else if (x == sym) {
			return 0;
		}
	}
	return body_assigns_list(body, sym, fenv, depth + 1);
}

/* X (a form) assigns SYM under FENV: expands macros (honouring MACROLET and FLET/LABELS
 * shadowing) and tracks lexical shadowing (LET/LET*, MULTIPLE-VALUE-BIND, LAMBDA, FLET/LABELS) */
static int body_assigns_form(L x, L sym, L fenv, int depth)
{
	L op, a, p;
	if (!CONSP(x))
		return 0;
	if (depth > 2000)
		return 1;
	op = CAR(x);
	a = CDR(x);
	if (!SYMBOLP(op)) {
		if (CONSP(op) && CAR(op) == S_LAMBDA)
			return body_assigns_ll(car(CDR(op)), CDR(CDR(op)), sym, fenv, depth + 1) ||
			       body_assigns_list(a, sym, fenv, depth + 1);
		return body_assigns_list(x, sym, fenv, depth + 1);
	}
	if (op == S_QUOTE || op == S_DECLARE || ((SYM_FLAGS(op) & SF_SPECOP) && sym_is(op, NV(GO))))
		return 0;
	if (op == S_FUNCTION) {
		L f = car(a);
		return CONSP(f) && CAR(f) == S_LAMBDA ? body_assigns_ll(car(CDR(f)), CDR(CDR(f)), sym, fenv, depth + 1) : 0;
	}
	if (op == S_LAMBDA)
		return body_assigns_ll(car(a), cdr(a), sym, fenv, depth + 1);
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (sym_is(op, NV(SETQ))) {
			for (p = a; CONSP(p); p = CONSP(CDR(p)) ? CDR(CDR(p)) : NIL) {
				if (CAR(p) == sym)
					return 1;
				if (CONSP(CDR(p)) && body_assigns_form(CAR(CDR(p)), sym, fenv, depth + 1))
					return 1;
			}
			return 0;
		}
		if (sym_is(op, NV(LET)) || sym_is(op, NV(LET_star))) {
			int seq = sym_is(op, NV(LET_star)), shadowed = 0;
			for (p = car(a); CONSP(p); p = CDR(p)) {
				L b = CAR(p);
				L bvar = CONSP(b) ? CAR(b) : b;
				L binit = (CONSP(b) && CONSP(CDR(b))) ? CAR(CDR(b)) : NIL;
				if ((!seq || !shadowed) && body_assigns_form(binit, sym, fenv, depth + 1))
					return 1;
				if (bvar == sym)
					shadowed = 1;
			}
			return shadowed ? 0 : body_assigns_list(cdr(a), sym, fenv, depth + 1);
		}
		if (sym_is(op, NV(MULTIPLE_VALUE_BIND))) {
			if (body_assigns_form(car(cdr(a)), sym, fenv, depth + 1))
				return 1;
			for (p = car(a); CONSP(p); p = CDR(p))
				if (CAR(p) == sym)
					return 0;
			return body_assigns_list(cdr(cdr(a)), sym, fenv, depth + 1);
		}
		if (sym_is(op, NV(MACROLET)))
			return body_assigns_list(cdr(a), sym, fenv_add_macrolet(car(a), fenv), depth + 1);
		if (sym_is(op, NV(FLET)) || sym_is(op, NV(LABELS))) {
			int labels = sym_is(op, NV(LABELS));
			L inner = fenv;
			for (p = car(a); CONSP(p); p = CDR(p))
				if (CONSP(CAR(p)))
					inner = cons(cons(fn_name_sym(CAR(CAR(p))), T), inner);
			for (p = car(a); CONSP(p); p = CDR(p))
				if (CONSP(CAR(p)) && CONSP(CDR(CAR(p))) &&
				    body_assigns_ll(CAR(CDR(CAR(p))), CDR(CDR(CAR(p))), sym, labels ? inner : fenv, depth + 1))
					return 1;
			return body_assigns_list(cdr(a), sym, inner, depth + 1);
		}
		if (sym_is(op, NV(BLOCK)) || sym_is(op, NV(RETURN_FROM)) || sym_is(op, NV(THE)) || sym_is(op, NV(EVAL_WHEN)))
			return body_assigns_list(cdr(a), sym, fenv, depth + 1);
		return body_assigns_list(a, sym, fenv, depth + 1);
	}
	if (SYM_HOME(op) == pkg_cl) {
		if (sym_is(op, NV(PSETQ)) || sym_is(op, NV(SETF))) {
			for (p = a; CONSP(p); p = CONSP(CDR(p)) ? CDR(CDR(p)) : NIL)
				if (CAR(p) == sym)
					return 1;
		} else if (sym_is(op, NV(INCF)) || sym_is(op, NV(DECF))) {
			if (CONSP(a) && CAR(a) == sym)
				return 1;
		} else if (sym_is(op, NV(MULTIPLE_VALUE_SETQ)) && CONSP(a)) {
			for (p = CAR(a); CONSP(p); p = CDR(p))
				if (CAR(p) == sym)
					return 1;
		}
	}
	if (!fenv_local_fn(fenv, op)) {
		L m = mexpand1(x, fenv);
		if (m != x)
			return body_assigns_form(m, sym, fenv, depth + 1);
	}
	return body_assigns_list(a, sym, fenv, depth + 1);
}

/* BODY (a list of forms) assigns SYM under FENV */
int body_assigns(L body, L sym, L fenv)
{
	return body_assigns_list(body, sym, fenv, 0);
}
static char *lw_mod(fctx *c, L form, int n);
static spec *get_spec(L sym, L fn, lt **plt, int n, L form);
static void lower_spec(spec *s);
int is_wide_t(const lt *t) { return t && t->k == LT_INT && t->bits > 64; }
int is_wide(cv v) { return is_wide_t(v.t); }

/* The width class of an integer: 64 (a C integer), 128 (65 to 128 bits, a
 * <prefix>_u128), 256 (129 to 256 bits, a <prefix>_u256) or 512 (257 to 512
 * bits, a <prefix>_u512: a zmm register's value). The helpers of the wide
 * classes are named for 128 bits (add128, shr128_chk, s128to64); WN gives
 * the one of a class, its "128" read "256" or "512". */
static int ncls(int n) { return n > 256 ? 512 : n > 128 ? 256 : 128; }
static int wcls_t(const lt *t) { return !is_wide_t(t) ? 64 : ncls(t->bits); }
static int wcls(cv v) { return wcls_t(v.t); }

/* the wide class two operands are computed in: the wider one's, at least 128 */
int wmax(cv a, cv b)
{
	int x = wcls(a), y = wcls(b), m = x > y ? x : y;
	return m < 128 ? 128 : m;
}

static const char *WN(int w, const char *h)
{
	const char *p = strstr(h, "128");
	if (w == 128 || !p)
		return h;
	return fmt("%.*s%d%s", (int)(p - h), h, w, p + 3);
}

/* the C type, the zero and the low 64 bits of wide class w */
static const char *wtype(int w) { return w == 512 ? PFX "u512" : w == 256 ? PFX "u256" : PFX "u128"; }
static const char *wzero(int w)
{
	return w == 512 ? PFX "mk512(0, 0, 0, 0, 0, 0, 0, 0)" : w == 256 ? PFX "mk256(0, 0, 0, 0)" : PFX "mk128(0, 0)";
}
static const char *LO64(int w) { return w == 512 ? PFX "lo64_512" : w == 256 ? PFX "lo64_256" : PFX "lo64"; }

/* expression E of class FROM (64: uint64_t) as class TO, modulo 2^TO:
 * zero-extended to a wider class, truncated to a narrower one (modular
 * contexts, where only the low bits count) */
static char *mcvt(char *e, int from, int to)
{
	if (from == to)
		return e;
	if (from == 64)
		return to == 128 ? fmt(PFX "from64(%s)", e) : fmt(PFX "from64_%d(%s)", to, e);
	if (from > to)
		return fmt(PFX "lo%d_%d(%s)", to, from, e);
	return fmt(PFX "from%d_%d(%s)", from, to, e);
}

/* an integer value in wide class w (128, 256 or 512); a signed value is
 * taken modulo 2^w (sign-extended); a wider value read in a narrower class
 * is truncated, which only modular contexts ask for */
static char *tow(cv v, int w)
{
	int k = wcls(v);
	if (k == w)
		return v.e; /* signed wide values are two's complement already */
	if (k > w)
		return fmt(PFX "lo%d_%d(%s)", w, k, v.e);
	if (k > 64)
		return fmt(PFX "%s%d_%d(%s)", v.t->sgn ? "from_s" : "from", k, w, v.e);
	if (w > 128)
		return v.t->sgn ? fmt(PFX "from_s64_%d((int64_t)(%s))", w, v.e) : fmt(PFX "from64_%d((uint64_t)(%s))", w, v.e);
	if (v.t->sgn)
		return fmt(PFX "from_s64((int64_t)(%s))", v.e);
	return fmt(PFX "from64((uint64_t)(%s))", v.e);
}

/* an integer value as <prefix>_u128 (its class at most 128) */
static char *to128(cv v) { return tow(v, 128); }

/* an integer used as a count or position (shift, bit index): a wide value
 * is narrowed to 64 bits, checked */
static char *cnt64(cv v, L form);

/* the low 64 bits of an integer value, as uint64_t */
static char *lo64(cv v)
{
	if (is_wide(v))
		return fmt("%s(%s)", LO64(wcls(v)), v.e);
	return fmt("((uint64_t)(%s))", v.e);
}

const char *lowering_fn = "?";
cv need_int(cv v, L form)
{
	/* an unknown (recursive) value during the fixpoint: a placeholder; the
	 * function is lowered again once the type is known */
	if (v.t && v.t->k == LT_BOT)
		return CV("0", lt_int(1, 64));
	if (!is_int(v))
		ctil_error(form, "integer expected, got a value of type %s (in %s)", lt_str(v.t), lowering_fn);
	return v;
}

/* the C domain (int64_t/uint64_t) an integer of type t is computed in */
static const char *dom(int sgn) { return sgn ? "int64_t" : "uint64_t"; }

static char *cnt64(cv v, L form)
{
	if (is_wide(v))
		return to_dom(v, v.t->sgn, form);
	return v.e;
}

char *to_dom(cv v, int sgn, L form)
{
	if (is_wide(v)) {
		int w = wcls(v);
		if (v.t->sgn)
			return sgn ? fmt("%s(%s, 64, %s)", WN(w, PFX "s128to64"), v.e, where(form))
				   : fmt("%s(%s, 64, %s)", WN(w, PFX "s128tou64"), v.e, where(form));
		return sgn ? fmt("((int64_t)%s(%s, 63, %s))", WN(w, PFX "128to64"), v.e, where(form))
			   : fmt("%s(%s, 64, %s)", WN(w, PFX "128to64"), v.e, where(form));
	}
	if (v.t->sgn == sgn)
		return fmt("((%s)(%s))", dom(sgn), v.e);
	if (sgn) /* unsigned -> signed: fits unless 64 bits wide */
		return v.t->bits < 64 ? fmt("((int64_t)(%s))", v.e) : fmt(PFX "u2s((%s), 64, %s)", v.e, where(form));
	return fmt(PFX "s2u((%s), 64, %s)", v.e, where(form));
}

/* convert v to the storage of type t (assignment, parameter, return) */
char *conv(fctx *c, cv v, lt *t, L form)
{
	(void)c;
	if (!t)
		ctil_error(form, "no runtime type");
	if (t->k == LT_BOT)
		return "0"; /* into a variable of unknown type (declare_bound) */
	if (v.t && v.t->k == LT_BOT)
		return fmt("((%s)0)", lt_ctype(t));
	switch (t->k) {
	case LT_INT:
		need_int(v, form);
		if (is_wide_t(t)) {
			int fits = t->sgn == v.t->sgn ? v.t->bits <= t->bits : (!v.t->sgn && v.t->bits < t->bits);
			int tw = wcls_t(t);
			if (fits)
				return tow(v, tw);
			if (wcls(v) > tw)
				return fmt(PFX "fit%d_%d(%s, %d, %d, %d, %s)", wcls(v), tw, v.e, v.t->sgn, t->sgn, t->bits,
					   where(form));
			return fmt("%s(%s, %d, %d, %d, %s)", WN(tw, PFX "fit128"), tow(v, tw), v.t->sgn, t->sgn, t->bits,
				   where(form));
		}
		if (is_wide(v)) {
			int w = wcls(v);
			if (v.t->sgn)
				return t->sgn ? fmt("((%s)%s(%s, %d, %s))", lt_ctype(t), WN(w, PFX "s128to64"), v.e, t->bits, where(form))
					      : fmt("((%s)%s(%s, %d, %s))", lt_ctype(t), WN(w, PFX "s128tou64"), v.e, t->bits, where(form));
			if (t->sgn)
				return fmt("((%s)(int64_t)%s(%s, %d, %s))", lt_ctype(t), WN(w, PFX "128to64"), v.e, t->bits - 1,
					   where(form));
			return fmt("((%s)%s(%s, %d, %s))", lt_ctype(t), WN(w, PFX "128to64"), v.e, t->bits, where(form));
		}
		if (t->sgn == v.t->sgn ? v.t->bits <= t->bits : (!v.t->sgn && v.t->bits < t->bits))
			return fmt("((%s)(%s))", lt_ctype(t), v.e);
		if (t->sgn)
			return fmt("((%s)%s((%s)(%s), %d, %s))", lt_ctype(t), v.t->sgn ? PFX "s2s" : PFX "u2s",
				   dom(v.t->sgn), v.e, t->bits, where(form));
		return fmt("((%s)%s((%s)(%s), %d, %s))", lt_ctype(t), v.t->sgn ? PFX "s2u" : PFX "u2u",
			   dom(v.t->sgn), v.e, t->bits, where(form));
	case LT_BOOL:
		if (v.t->k == LT_BOOL || v.t->k == LT_NIL)
			return v.e;
		ctil_error(form, "boolean expected, got %s", lt_str(v.t));
	case LT_NIL:
		if (v.t->k == LT_NIL)
			return v.e;
		ctil_error(form, "NIL expected, got %s", lt_str(v.t));
	case LT_F32:
	case LT_F64:
		if (v.t->k == t->k)
			return v.e;
		ctil_error(form, "%s expected, got %s", lt_str(t), lt_str(v.t));
	case LT_STRUCT:
		if (v.t->k == LT_STRUCT && struct_isa(v.t->sname, t->sname)) {
			char *e = v.e;
			L s = v.t->sname;
			while (s != t->sname) {
				e = fmt("(&(%s)->base)", e);
				s = struct_parent(s);
			}
			return e;
		}
		ctil_error(form, "%s expected, got %s", lt_str(t), lt_str(v.t));
	case LT_ARRAY:
		if (lt_same(v.t, t))
			return v.e;
		ctil_error(form, "%s expected, got %s", lt_str(t), lt_str(v.t));
	case LT_STR:
		if (v.t->k == LT_STR)
			return v.e;
		ctil_error(form, "string literal expected");
	case LT_KW:
		if (v.t->k == LT_KW)
			return v.e;
		ctil_error(form, "keyword expected, got %s", lt_str(v.t));
	case LT_MV:
		return pass_mv_conv(c, v, t, form);
	default:
		ctil_error(form, "value of type %s cannot be stored", lt_str(t));
	}
}

/* declare a variable NAME of type T bound to V. T unknown (a recursive call's return that no pass has
 * found yet): the variable stays of unknown type, so that no type made up for it reaches another; the C
 * of this pass is not kept */
static void declare_bound(fctx *c, const char *name, lt *t, cv v, L form)
{
	lt *st = t->k == LT_BOT ? lt_int(0, 1) : t;
	emit(c, "%s %s = %s;", lt_ctype(st), name, conv(c, v, st, form));
}

/* materialise v into a temporary (when a later operand has side effects) */
cv materialise(fctx *c, cv v)
{
	char *t;
	if (!v.e || v.t->k == LT_NONE || v.t->k == LT_BOT || v.t->k == LT_STR)
		return v;
	t = newtmp(c, "t");
	emit(c, "%s %s = %s;", lt_ctype(lt_clamp(v.t)), t, v.e);
	return CV(t, lt_clamp(v.t));
}

/* ---- purity (does lowering this form have side effects?) ------------------------- */

/* what a call of a function with a constant body gives (const_call) */
enum { CC_NONE, CC_INT, CC_T, CC_NIL };
static int const_call(fctx *c, L form, iv *out, int depth);

int pure_form(fctx *c, L form, int depth)
{
	L op;
	iv k;
	if (depth > 40)
		return 0;
	if (!CONSP(form))
		return 1;
	op = CAR(form);
	if (op == S_QUOTE)
		return 1;
	if (SYMBOLP(op)) {
		static const char *pure[] = {
		    "+", "-", "*", "LOGAND", "LOGIOR", "LOGXOR", "LOGNOT", "ASH", "LDB", "BYTE", "DPB",
		    "LOGBITP", "=", "/=", "<", ">", "<=", ">=", "NOT", "NULL", "THE", "IF", "1+", "1-",
		    "MIN", "MAX", "ABS", "INTEGER-LENGTH", "LOGCOUNT", "ZEROP", "PLUSP", "MINUSP", "EQ",
		    "EQL", "%STRUCT-REF", "AREF", "SVREF", "PROGN", "LET", "LET*", "FLOAT", NULL};
		static nview pure_nv[sizeof pure / sizeof *pure];
		if (nv_member(SYM_NV(op), pure, pure_nv)) {
			L a;
			for (a = CDR(form); CONSP(a); a = CDR(a))
				if (!pure_form(c, CAR(a), depth + 1))
					return 0;
			return 1;
		}
		if (SYM_FLAGS(op) & SF_MACRO) {
			L e = mexpand(form, c->fenv);
			return pure_form(c, e, depth + 1);
		}
		return const_call(c, form, &k, depth + 1) != CC_NONE;
	}
	return 0;
}

/* lower a list of argument forms in order, keeping CL's left-to-right order
 * when a later argument has side effects */
cv *lw_args(fctx *c, L args, int *n)
{
	int cnt = list_length(args), i, j;
	cv *v = ctil_step_alloc(sizeof(cv) * (size_t)(cnt ? cnt : 1));
	L a = args;
	for (i = 0; i < cnt; i++, a = CDR(a)) {
		if (i > 0 && !pure_form(c, CAR(a), 0))
			for (j = 0; j < i; j++)
				if (v[j].e && !is_simple_lit(v[j].e) && strncmp(v[j].e, "t", 1))
					v[j] = materialise(c, v[j]);
		v[i] = lw(c, CAR(a), 1);
	}
	*n = cnt;
	return v;
}

/* ---- integer arithmetic ---------------------------------------------------- */

enum { AR_ADD, AR_SUB, AR_MUL };

static cv arith2(fctx *c, int op, cv a, cv b, L form)
{
	int sgn, bits;
	need_int(a, form);
	need_int(b, form);
	(void)c;
	if (op == AR_ADD) {
		sgn = a.t->sgn || b.t->sgn;
		bits = (sgn ? (sbits(a.t) > sbits(b.t) ? sbits(a.t) : sbits(b.t))
			    : (a.t->bits > b.t->bits ? a.t->bits : b.t->bits)) + 1;
	} else if (op == AR_SUB) {
		sgn = 1;
		bits = (sbits(a.t) > sbits(b.t) ? sbits(a.t) : sbits(b.t)) + 1;
	} else {
		sgn = a.t->sgn || b.t->sgn;
		if (a.t->sgn != b.t->sgn && a.t->bits >= 1 && b.t->bits >= 1 && a.t->bits + b.t->bits <= 64)
			/* signed(A) * unsigned(B) has range [-2^(A-1)*(2^B-1), (2^(A-1)-1)*(2^B-1)],
			 * strictly inside signed(A+B) (<= int64_t) with both operands fitting in int64_t */
			bits = a.t->bits + b.t->bits;
		else
			bits = sgn ? sbits(a.t) + sbits(b.t) : a.t->bits + b.t->bits;
	}
	/* results up to 128 bits are exact in <prefix>_u128 (two's complement),
	 * and up to 256 (512) bits in <prefix>_u256 (<prefix>_u512) when an
	 * operand is of that class; an exact result of narrower operands that
	 * may exceed 128 bits stays checked 128-bit arithmetic (a 256-bit
	 * context, such as (wrap 256 ...), computes it in 256 bits) */
	if ((bits > 64 || is_wide(a) || is_wide(b)) && (bits <= 128 || bits <= wmax(a, b))) {
		int w = ncls(bits);
		if (op == AR_ADD)
			return CV(fmt("%s(%s, %s)", WN(w, PFX "add128"), tow(a, w), tow(b, w)), lt_int(sgn, bits));
		if (op == AR_SUB)
			return CV(fmt("%s(%s, %s)", WN(w, PFX "sub128"), tow(a, w), tow(b, w)), lt_int(1, bits));
		if (!sgn && !is_wide(a) && !is_wide(b))
			return CV(fmt(PFX "mul64x64((uint64_t)(%s), (uint64_t)(%s))", a.e, b.e), lt_int(0, bits));
		/* two operands that fit a signed word (an unsigned one of 63 bits at most): one signed widening multiply,
		   the product exact in 128 bits as MUL128 of the sign-extended operands gives it */
		if (w == 128 && !is_wide(a) && !is_wide(b) && sbits(a.t) <= 64 && sbits(b.t) <= 64)
			return CV(fmt(PFX "mul_s64x64((int64_t)(%s), (int64_t)(%s))", a.e, b.e), lt_int(sgn, bits));
		return CV(fmt("%s(%s, %s)", WN(w, PFX "mul128"), tow(a, w), tow(b, w)), lt_int(sgn, bits));
	}
	if (is_wide(a) || is_wide(b) || bits > 128) {
		/* the exact result may exceed 128 (256, 512) bits: checked arithmetic */
		int w = wmax(a, b);
		char *x, *y;
		if (op == AR_SUB)
			sgn = 1;
		x = tow(a, w);
		y = tow(b, w);
		if (sgn) {
			if (!a.t->sgn && a.t->bits >= w)
				x = fmt("%s(%s, %s)", WN(w, PFX "u2s128"), x, where(form));
			if (!b.t->sgn && b.t->bits >= w)
				y = fmt("%s(%s, %s)", WN(w, PFX "u2s128"), y, where(form));
		}
		return CV(fmt("%s(%s, %s, %s)",
			      WN(w, op == AR_ADD ? (sgn ? PFX "adds128" : PFX "addu128")
				    : op == AR_SUB ? PFX "subs128"
						   : (sgn ? PFX "muls128" : PFX "mulu128")),
			      x, y, where(form)),
			  lt_int(sgn, w));
	}
	if (bits <= 64) {
		const char *o = op == AR_ADD ? "+" : op == AR_SUB ? "-" : "*";
		if (op == AR_MUL && sgn) /* avoid signed overflow UB in the product's C type */
			return CV(fmt("((int64_t)((uint64_t)%s * (uint64_t)%s))", to_dom(a, 1, form), to_dom(b, 1, form)),
				  lt_int(1, bits));
		return CV(fmt("(%s %s %s)", to_dom(a, sgn, form), o, to_dom(b, sgn, form)), lt_int(sgn, bits));
	}
	/* beyond 128 bits: checked 64-bit arithmetic that traps on overflow */
	{
		const char *h = op == AR_ADD ? (sgn ? PFX "adds" : PFX "addu")
				: op == AR_SUB ? PFX "subs"
					       : (sgn ? PFX "muls" : PFX "mulu");
		if (op == AR_SUB)
			sgn = 1;
		return CV(fmt("%s(%s, %s, %s)", h, to_dom(a, sgn, form), to_dom(b, sgn, form), where(form)), lt_int(sgn, 64));
	}
}

static cv logop(int op, cv a, cv b, L form)
{
	/* op: '&', '|', '^' */
	int sgn, bits;
	need_int(a, form);
	need_int(b, form);
	if (op == '&') {
		if (!a.t->sgn && !b.t->sgn) {
			sgn = 0;
			bits = a.t->bits < b.t->bits ? a.t->bits : b.t->bits;
		} else if (!a.t->sgn) {
			sgn = 0;
			bits = a.t->bits;
		} else if (!b.t->sgn) {
			sgn = 0;
			bits = b.t->bits;
		} else {
			sgn = 1;
			bits = a.t->bits > b.t->bits ? a.t->bits : b.t->bits;
		}
	} else if (!a.t->sgn && !b.t->sgn) {
		sgn = 0;
		bits = a.t->bits > b.t->bits ? a.t->bits : b.t->bits;
	} else {
		sgn = 1;
		bits = sbits(a.t) > sbits(b.t) ? sbits(a.t) : sbits(b.t);
	}
	if (bits > 64 || (sgn && (is_wide(a) || is_wide(b)))) {
		/* in the result's class: an operand of a wider class is truncated,
		 * which is exact (the result's other bits are the narrower one's);
		 * operands of at most 128 bits stay in 128 */
		int w = bits > 128 ? (ncls(bits) < wmax(a, b) ? ncls(bits) : wmax(a, b)) : 128;
		const char *h = op == '&' ? PFX "and128" : op == '|' ? PFX "or128" : PFX "xor128";
		return CV(fmt("%s(%s, %s)", WN(w, h), tow(a, w), tow(b, w)), lt_int(sgn, bits > w ? w : bits));
	}
	/* both in uint64_t: bitwise ops are exact on two's complement */
	{
		char *e = fmt("(%s %c %s)", lo64(a), op, lo64(b));
		if (sgn)
			e = fmt("((int64_t)%s)", e);
		return CV(e, lt_int(sgn, bits));
	}
}

/* constant integer value of a form, if it is one */
static int const_bool_d(fctx *c, L form, int depth);

static int const_int_d(fctx *c, L form, iv *out, int depth)
{
	if (INTP(form)) {
		*out = INT_IV(form);
		return 1;
	}
	if (SYMBOLP(form)) {
		var *v;
		for (v = c->vars; v; v = v->next)
			if (v->sym == form) {
				if (v->has_const) {
					*out = *v->cval;
					return 1;
				}
				return 0;
			}
		if ((SYM_FLAGS(form) & SF_CONST) && (SYM_FLAGS(form) & SF_BOUND) && INTP(SYM_VALUE(form))) {
			*out = INT_IV(SYM_VALUE(form));
			return 1;
		}
		return 0;
	}
	if (!CONSP(form) || depth > 30)
		return 0;
	if (CAR(form) == S_QUOTE && INTP(car(CDR(form)))) {
		*out = INT_IV(car(CDR(form)));
		return 1;
	}
	if (CAR(form) == S_LW_IF) {
		int t;
		ctil_check_if(form);
		t = const_bool_d(c, car(CDR(form)), depth + 1);
		if (t < 0)
			return 0;
		return const_int_d(c, t ? car(CDR(CDR(form))) : car(CDR(CDR(CDR(form)))), out, depth + 1);
	}
	if (SYMBOLP(CAR(form))) {
		static const char *foldable[] = {"+", "-", "*", "ASH", "LOGAND", "LOGIOR", "LOGXOR", "LOGNOT",
						 "1+", "1-", "MIN", "MAX", "ABS", "INTEGER-LENGTH", "LOGCOUNT", "MOD",
						 "REM", "FLOOR", "TRUNCATE", "CEILING", NULL};
		L op = CAR(form), a, vals = NIL;
		if (SYM_FLAGS(op) & SF_MACRO) {
			L e = mexpand(form, c->fenv);
			return e != form && const_int_d(c, e, out, depth + 1);
		}
		static nview foldable_nv[sizeof foldable / sizeof *foldable];
		if (!nv_member(SYM_NV(op), foldable, foldable_nv) || !(SYM_FLAGS(op) & SF_FBOUND))
			return const_call(c, form, out, depth + 1) == CC_INT;
		for (a = CDR(form); CONSP(a); a = CDR(a)) {
			iv v;
			if (!const_int_d(c, CAR(a), &v, depth + 1))
				return 0;
			vals = cons(mk_int(v), vals);
		}
		{
			L r = apply_fn(SYM_FN(op), nreverse(vals));
			if (!INTP(r))
				return 0;
			*out = INT_IV(r);
			return 1;
		}
	}
	return 0;
}

int const_int(fctx *c, L form, iv *out) { return const_int_d(c, form, out, 0); }

/* a keyword known at compile time (a literal, quoted or not, or a variable bound to one): its number */
int const_kw(fctx *c, L form, iv *out)
{
	if (CONSP(form) && CAR(form) == S_QUOTE)
		form = car(CDR(form));
	if (SYMBOLP(form) && is_keyword(form)) {
		*out = iv_from_i64(kw_id(form));
		return 1;
	}
	if (SYMBOLP(form)) {
		var *v;
		for (v = c->vars; v; v = v->next)
			if (v->sym == form) {
				if (v->has_const && v->t && v->t->k == LT_KW) {
					*out = *v->cval;
					return 1;
				}
				return 0;
			}
	}
	return 0;
}

/* a test whose truth is known at compile time: 1 true, 0 false, -1 unknown */
static int const_bool_d(fctx *c, L form, int depth)
{
	static const int cmps[] = {NM_eq, NM_slash_eq, NM_lt, NM_gt, NM_lt_eq, NM_gt_eq, -1};
	int i;
	if (depth > 30)
		return -1;
	if (form == T)
		return 1;
	if (form == NIL)
		return 0;
	if (INTP(form))
		return 1;
	if (!CONSP(form) || !SYMBOLP(CAR(form)))
		return -1;
	if (sym_is(CAR(form), NV(NOT)) || sym_is(CAR(form), NV(NULL))) {
		int r = const_bool_d(c, car(CDR(form)), depth + 1);
		return r < 0 ? -1 : !r;
	}
	if (CAR(form) == S_LW_IF) {
		int t;
		ctil_check_if(form);
		t = const_bool_d(c, car(CDR(form)), depth + 1);
		if (t < 0)
			return -1;
		return const_bool_d(c, t ? car(CDR(CDR(form))) : car(CDR(CDR(CDR(form)))), depth + 1);
	}
	if ((sym_is(CAR(form), NV(EQ)) || sym_is(CAR(form), NV(EQL))) && list_length(CDR(form)) == 2) {
		iv x, y;
		if (const_kw(c, car(CDR(form)), &x) && const_kw(c, car(CDR(CDR(form))), &y))
			return iv_eq(x, y);
	}
	for (i = 0; cmps[i] >= 0; i++)
		if (sym_is(CAR(form), nm_tab[cmps[i]])) {
			L a, vals = NIL;
			for (a = CDR(form); CONSP(a); a = CDR(a)) {
				iv v;
				if (!const_int_d(c, CAR(a), &v, depth + 1))
					return -1;
				vals = cons(mk_int(v), vals);
			}
			return apply_fn(SYM_FN(CAR(form)), nreverse(vals)) != NIL;
		}
	if (SYM_FLAGS(CAR(form)) & SF_MACRO) {
		L e = mexpand(form, c->fenv);
		return e != form ? const_bool_d(c, e, depth + 1) : -1;
	}
	{
		iv k;
		int r = const_call(c, form, &k, depth + 1);
		return r == CC_NONE ? -1 : r != CC_NIL;
	}
}

static int const_bool(fctx *c, L form) { return const_bool_d(c, form, 0); }

/* A call of a function of the description whose body is one constant (an integer, T, NIL, or a form that folds to
 * one with no variable of the function): that constant, when the arguments have no effect to keep. What such a
 * function gives does not depend on the call, so it is asked once: const_fns maps its name to (function . answer),
 * the answer an integer, T, NIL, or :NONE. It is asked under the function's own macros and with none of the caller's
 * variables, whose names may be its parameters'. A name that ctil's C tests for (names.def: PAR-WORKER) is lowered as
 * its own place says, whatever its body is for the evaluator. */
static L const_fns = ABSENT;

static L const_fn_answer(fctx *c, L op, L fn)
{
	L body = parse_body(FN_BODY(fn), NULL, NULL), e, p;
	fctx own = *c;
	iv k;
	int i;
	for (i = 0; i < NM_COUNT_; i++)
		if (NV_EQ(SYM_NV(op), nm_tab[i]))
			return intern(":NONE");
	if (FN_ENV(fn) != NIL)
		return intern(":NONE");
	for (p = FN_PARAMS(fn); CONSP(p); p = CDR(p))
		if (!SYMBOLP(CAR(p)) || CAR(p) == S_OPTIONAL || CAR(p) == S_KEY || CAR(p) == S_REST || CAR(p) == S_AUX)
			return intern(":NONE"); /* lw_call makes its call anew with every argument */
	for (;;) { /* through (block name x), (progn x) and (the type x) to the one form x; no form is NIL */
		if (CONSP(body) && CDR(body) != NIL)
			return intern(":NONE");
		e = car(body);
		if (CONSP(e) && (sym_is(CAR(e), NV(BLOCK)) || sym_is(CAR(e), NV(THE))))
			body = cdr(CDR(e));
		else if (CONSP(e) && sym_is(CAR(e), NV(PROGN)))
			body = CDR(e);
		else
			break;
	}
	own.vars = NULL;
	own.fenv = FN_FENV(fn);
	if (const_int_d(&own, e, &k, 0))
		return mk_int(k);
	i = const_bool_d(&own, e, 0);
	return i < 0 ? intern(":NONE") : i ? T : NIL;
}

static int const_call(fctx *c, L form, iv *out, int depth)
{
	L op = CAR(form), fn, a, p, v;
	int found;
	if (depth > 30 || !SYMBOLP(op) || (SYM_FLAGS(op) & (SF_SPECOP | SF_MACRO)) || !(SYM_FLAGS(op) & SF_FBOUND) ||
	    KIND(SYM_FN(op)) != K_FN || SYM_HOME(op) == pkg_cl || host_entry(op) != ABSENT)
		return CC_NONE;
	fn = SYM_FN(op);
	if (const_fns == ABSENT) {
		const_fns = mk_hash(0);
		gc_root(&const_fns);
	}
	v = hash_get(const_fns, op, &found);
	if (!found || CAR(v) != fn) { /* or a second definition of the name (NOTINLINE) */
		hash_put(const_fns, op, cons(fn, intern(":NONE"))); /* one that calls itself has no constant */
		v = cons(fn, const_fn_answer(c, op, fn));
		hash_put(const_fns, op, v);
	}
	v = CDR(v);
	if (v != NIL && v != T && !INTP(v))
		return CC_NONE;
	for (a = CDR(form), p = FN_PARAMS(fn); CONSP(a) && CONSP(p); a = CDR(a), p = CDR(p))
		if (!pure_form(c, CAR(a), depth + 1))
			return CC_NONE;
	if (CONSP(a) || CONSP(p))
		return CC_NONE; /* a wrong count: lw_call names it */
	if (INTP(v)) {
		*out = INT_IV(v);
		return CC_INT;
	}
	return v == T ? CC_T : CC_NIL;
}

int const_small(fctx *c, L form, int *out)
{
	iv v;
	if (!const_int(c, form, &v) || !iv_fits_i64(v) || iv_to_i64(v) > 100000 || iv_to_i64(v) < -100000)
		return 0;
	*out = (int)iv_to_i64(v);
	return 1;
}

/* (byte s p) with constant s and p */
static int const_bytespec(fctx *c, L bs, int *s, int *p)
{
	bs = mexpand(bs, c->fenv);
	if (CONSP(bs) && sym_is(CAR(bs), NV(BYTE)) && const_small(c, car(CDR(bs)), s) &&
	    const_small(c, car(CDR(CDR(bs))), p))
		return 1;
	return 0;
}

/* ---- modular lowering: an expression of type uint64_t equal to the exact
 * value modulo 2^n (n <= 64) ------------------------------------------------- */

static char *mod_fallback(fctx *c, L form, int n)
{
	cv v = lw(c, form, 1);
	need_int(v, form);
	(void)n;
	return lo64(v);
}

static char *lw_modw(fctx *c, L form, int n);

/* (logior (ash V S) (ash V (- S K))), either order, wanted modulo 2^n for n <= K: V rotated left by S within K
 * bits when V is an unsigned variable of at most K bits and S an unsigned variable no greater than K (rotl's
 * expansion, core/bits.lisp). Lowered as one rotate, where the two shifts would each test their count's sign:
 * uint64_t for n <= 64, kit_u128 above. NULL when FORM is not that, or K is not a width the rotates take
 * (up to 64, or 128) */
static char *lw_rot(fctx *c, L form, int n)
{
	int pass;
	if (!CONSP(form) || !sym_is(CAR(form), NV(LOGIOR)) || list_length(CDR(form)) != 2)
		return NULL;
	for (pass = 0; pass < 2; pass++) {
		L a = mexpand(car(CDR(form)), c->fenv), b = mexpand(car(CDR(CDR(form))), c->fenv);
		L v, s, v2, d, s2, kf;
		iv k;
		int kk;
		cv xv, sv;
		if (pass) {
			L t = a;
			a = b;
			b = t;
		}
		if (!binop(a, NV(ASH), &v, &s) || !binop(b, NV(ASH), &v2, &d) || !binop(mexpand(d, c->fenv), NV(minus), &s2, &kf))
			continue;
		if (!SYMBOLP(v) || v != v2 || !SYMBOLP(s) || s != s2 || mexpand(v, c->fenv) != v ||
		    mexpand(s, c->fenv) != s || const_int(c, v, &k) || const_int(c, s, &k) || !const_small(c, kf, &kk))
			continue;
		if (!(kk >= 1 && kk <= 64) && kk != 128)
			continue;
		if (n > kk)
			continue;
		xv = lw(c, v, 1);
		sv = lw(c, s, 1);
		/* V below 2^K, and 0 <= S <= K: S has fewer bits than K + 1 needs */
		if (xv.t->k != LT_INT || xv.t->sgn || xv.t->bits > kk || sv.t->k != LT_INT || sv.t->sgn ||
		    sv.t->bits > 63 || ((uint64_t)1 << sv.t->bits) - 1 > (uint64_t)kk)
			continue;
		if (kk == 128)
			return fmt(n > 64 ? PFX "rotl128(%s, (uint64_t)(%s))" : PFX "lo64(" PFX "rotl128(%s, (uint64_t)(%s)))",
				   tow(xv, 128), sv.e);
		return fmt(PFX "rotl((uint64_t)(%s), (uint64_t)(%s), %d)", xv.e, sv.e, kk);
	}
	return NULL;
}

/* In the body of an independent loop what is wanted modulo 2^32 is computed in 32 bits, not as the low half of 64, so that
   the C compiler has lanes of 32 bits; a host may have no others (VMX), and carries wider ones out one by one */
int indep_depth;

/* E, a uint64_t, as an operand of arithmetic modulo 2^N, and what comes of it as a uint64_t */
static char *mod_arg(char *e, int n) { return indep_depth && n <= 32 ? fmt("(uint32_t)%s", e) : e; }
static char *mod_res(char *e, int n) { return indep_depth && n <= 32 ? fmt("((uint64_t)%s)", e) : e; }

/* true when FORM is (logand ... K ...) with a constant K of 0 to 31 */
static int below_32(fctx *c, L form)
{
	L a;
	iv k;
	if (!CONSP(form) || !sym_is(CAR(form), NV(LOGAND)))
		return 0;
	for (a = CDR(form); CONSP(a); a = CDR(a))
		if (const_int(c, CAR(a), &k) && !iv_negp(k) && iv_fits_u64(k) && iv_lo(k) <= 31)
			return 1;
	return 0;
}

/* modular operand of a left-associative binary chain: narrow unsigned literal when
 * another operand already promotes the chain to uint64_t (or mod_arg casts to uint32_t) */
static char *lw_mod_operand(fctx *c, L form, int n, int narrow_ok, int *has_u64)
{
	iv k;
	if (const_int(c, form, &k)) {
		uint64_t m = iv_lo(k);
		if (n < 64)
			m &= ((uint64_t)1 << n) - 1;
		if (narrow_ok || (indep_depth && n <= 32))
			return u_lit(m);
		*has_u64 = 1;
		return u64_lit(m);
	}
	*has_u64 = 1;
	return lw_mod(c, form, n);
}

static char *lw_mod(fctx *c, L form, int n)
{
	iv k;
	L op;
	form = mexpand(form, c->fenv);
	if (const_int(c, form, &k)) {
		uint64_t m = iv_lo(k);
		if (n < 64)
			m &= ((uint64_t)1 << n) - 1;
		return u64_lit(m);
	}
	if (!CONSP(form) || !SYMBOLP(CAR(form)))
		return mod_fallback(c, form, n);
	op = CAR(form);
	pf_mod(form, n);
	{
		char *r = lw_rot(c, form, n);
		if (r)
			return r;
	}
	if (sym_is(op, NV(plus)) || sym_is(op, NV(star)) || sym_is(op, NV(LOGAND)) || sym_is(op, NV(LOGIOR)) ||
	    sym_is(op, NV(LOGXOR))) {
		const char *o = sym_is(op, NV(plus)) ? " + " : sym_is(op, NV(star)) ? " * " : sym_is(op, NV(LOGAND)) ? " & "
						     : sym_is(op, NV(LOGIOR))                       ? " | "
												  : " ^ ";
		L a = CDR(form);
		sbuf b = {0, 0, 0};
		int first = 1, has_u64 = 0;
		if (a == NIL)
			return sym_is(op, NV(star)) ? "UINT64_C(1)" : sym_is(op, NV(LOGAND)) ? "UINT64_MAX" : "UINT64_C(0)";
		/* operands with side effects keep their order: materialise first */
		for (; CONSP(a); a = CDR(a)) {
			iv k2;
			int narrow_ok = has_u64 || (first && CONSP(CDR(a)) && !const_int(c, CAR(CDR(a)), &k2));
			char *e = lw_mod_operand(c, CAR(a), n, narrow_ok, &has_u64);
			if (CONSP(CDR(a)) && !pure_form(c, CAR(CDR(a)), 0)) {
				char *t = newtmp(c, "m");
				emit(c, "uint64_t %s = %s;", t, e);
				e = t;
				has_u64 = 1;
			}
			sb_add(&b, first ? "(" : o);
			sb_add(&b, mod_arg(e, n));
			first = 0;
		}
		sb_add(&b, ")");
		return mod_res(sb_take(&b), n);
	}
	if (sym_is(op, NV(minus))) {
		L a = CDR(form);
		if (CDR(a) == NIL)
			return mod_res(fmt(indep_depth && n <= 32 ? "((uint32_t)0 - %s)" : "((uint64_t)0 - %s)",
					   mod_arg(lw_mod(c, CAR(a), n), n)),
				       n);
		{
			sbuf b = {0, 0, 0};
			int first = 1, has_u64 = 0;
			for (; CONSP(a); a = CDR(a)) {
				iv k2;
				int narrow_ok = has_u64 || (first && CONSP(CDR(a)) && !const_int(c, CAR(CDR(a)), &k2));
				char *e = lw_mod_operand(c, CAR(a), n, narrow_ok, &has_u64);
				if (CONSP(CDR(a)) && !pure_form(c, CAR(CDR(a)), 0)) {
					char *t = newtmp(c, "m");
					emit(c, "uint64_t %s = %s;", t, e);
					e = t;
					has_u64 = 1;
				}
				sb_add(&b, first ? "(" : " - ");
				sb_add(&b, mod_arg(e, n));
				first = 0;
			}
			sb_add(&b, ")");
			return mod_res(sb_take(&b), n);
		}
	}
	if (sym_is(op, NV(LOGNOT)))
		return fmt("(~%s)", lw_mod(c, car(CDR(form)), n));
	if (sym_is(op, NV(1_plus)))
		return fmt("(%s + 1u)", lw_mod(c, car(CDR(form)), n));
	if (sym_is(op, NV(1_minus)))
		return fmt("(%s - 1u)", lw_mod(c, car(CDR(form)), n));
	if (sym_is(op, NV(ASH))) {
		L x = car(CDR(form)), kf = car(CDR(CDR(form)));
		int sh;
		if (const_small(c, kf, &sh)) {
			if (sh >= 0) {
				if (sh >= n) {
					if (!pure_form(c, x, 0))
						lw(c, x, 0);
					return "UINT64_C(0)";
				}
				return fmt("(%s << %d)", lw_mod(c, x, n - sh), sh);
			}
			/* of a signed value of 32 bits likewise in 32 bits */
			if (indep_depth && sh > -32 && CONSP(x) && SYMBOLP(CAR(x)) && !strcmp(SYM_NAME(CAR(x)), "SEXT") && CONSP(CDR(x)) &&
			    INTP(CAR(CDR(x))) && iv_lo(INT_IV(CAR(CDR(x)))) <= 32) {
				cv xv = need_int(lw(c, x, 1), form);
				if (!is_wide(xv) && xv.t->sgn && xv.t->bits <= 32)
					return fmt("((uint64_t)(int64_t)((int32_t)(%s) >> %d))", xv.e, -sh);
			}
			if (n - sh <= 64)
				return fmt("(%s >> %d)", lw_mod(c, x, n - sh), -sh);
			{
				cv xv = need_int(lw(c, x, 1), form);
				if (is_wide(xv))
					return fmt("%s(%s(%s, %d))", LO64(wcls(xv)), WN(wcls(xv), xv.t->sgn ? PFX "sar128" : PFX "shr128"),
						   xv.e, -sh);
				if (xv.t->sgn)
					return fmt("((uint64_t)" PFX "sar((int64_t)(%s), %d))", xv.e, -sh);
				return fmt("((uint64_t)" PFX "shr((uint64_t)(%s), %d))", xv.e, -sh);
			}
		}
		/* to the right by at most 31: of a value of 32 bits a shift of 32 bits, whose loop is vectors on a host that has
		   no lanes of 64 */
		if (indep_depth && CONSP(kf) && sym_is(CAR(kf), NV(minus)) && CONSP(CDR(kf)) && CDR(CDR(kf)) == NIL &&
		    (pure_form(c, kf, 0) || below_32(c, CAR(CDR(kf))))) {
			cv rv = need_int(lw(c, CAR(CDR(kf)), 1), form);
			if (!is_wide(rv) && !rv.t->sgn && rv.t->bits <= 5) {
				cv xv = need_int(lw(c, x, 1), form);
				if (is_wide(xv))
					return fmt("%s(%s(%s, (uint64_t)(%s)))", LO64(wcls(xv)),
						   WN(wcls(xv), xv.t->sgn ? PFX "sar128" : PFX "shr128"), xv.e, rv.e);
				if (xv.t->bits > 32)
					return xv.t->sgn ? fmt("((uint64_t)" PFX "sar((int64_t)(%s), (uint64_t)(%s)))", xv.e, rv.e)
							 : fmt("((uint64_t)(%s) >> (%s))", xv.e, rv.e);
				return xv.t->sgn ? fmt("((uint64_t)(int64_t)((int32_t)(%s) >> (%s)))", xv.e, rv.e)
						 : fmt("((uint64_t)((uint32_t)(%s) >> (%s)))", xv.e, rv.e);
			}
		}
		{
			cv kv = need_int(lw(c, kf, 1), form);
			if (indep_depth && !kv.t->sgn && kv.t->bits <= 5 && n <= 32)
				return fmt("((uint64_t)((uint32_t)(%s) << (%s)))", lw_mod(c, x, n), kv.e);
			kv.e = cnt64(kv, form);
			if (!kv.t->sgn)
				return fmt(PFX "shl(%s, (uint64_t)(%s))", lw_mod(c, x, n), kv.e);
			{
				cv xv = need_int(lw(c, x, 1), form);
				if (is_wide(xv) && !xv.t->sgn)
					/* a value wider than 64 bits shifted by a count of either sign, modulo 2^n
					   (n <= 64): its low half to the left, the whole value to the right */
					return fmt("((int64_t)(%s) >= 0 ? " PFX "shl(%s(%s), (uint64_t)(%s)) : "
						   "%s(%s(%s, (uint64_t)-(int64_t)(%s))))",
						   kv.e, LO64(wcls(xv)), xv.e, kv.e, LO64(wcls(xv)), WN(wcls(xv), PFX "shr128"), xv.e,
						   kv.e);
				if (is_wide(xv))
					/* a signed value wider than 64 bits likewise, shifted arithmetically
					   to the right */
					return fmt("((int64_t)(%s) >= 0 ? " PFX "shl(%s(%s), (uint64_t)(%s)) : "
						   "%s(%s(%s, (uint64_t)-(int64_t)(%s))))",
						   kv.e, LO64(wcls(xv)), xv.e, kv.e, LO64(wcls(xv)), WN(wcls(xv), PFX "sar128"), xv.e,
						   kv.e);
				if (xv.t->sgn)
					return fmt(PFX "ash_mod((uint64_t)(%s), (int64_t)(%s))", xv.e, kv.e);
				return fmt("((int64_t)(%s) >= 0 ? " PFX "shl((uint64_t)(%s), (uint64_t)(%s)) : "
					   PFX "shr((uint64_t)(%s), (uint64_t)-(int64_t)(%s)))",
					   kv.e, xv.e, kv.e, xv.e, kv.e);
			}
		}
	}
	if (sym_is(op, NV(LDB))) {
		int s, p;
		L x = car(CDR(CDR(form)));
		if (const_bytespec(c, car(CDR(form)), &s, &p) && (p < 0 || s < 0))
			return fmt("(" PFX "trap(\"negative byte specifier\", %s), UINT64_C(0))", where(form));
		if (const_bytespec(c, car(CDR(form)), &s, &p)) {
			int keep = s < n ? s : n, m = p + keep;
			char *e;
			if (m <= 64)
				e = lw_mod(c, x, m);
			else if (m <= 512) {
				int w = ncls(m);
				/* a field of the high half is read from it: through shr128, the vector code clang 22's
				 * SLP vectorizer made of both halves' fields was lowered wrong by x86's AVX-512 code
				 * generator (tests/lower/spucmp.lisp) */
				if (w == 128 && p >= 64)
					e = fmt("(" PFX "hi64(%s) >> %d)", lw_modw(c, x, m), p - 64);
				else
					e = fmt("%s(%s(%s, %d))", LO64(w), WN(w, PFX "shr128"), lw_modw(c, x, m), p);
				return s < n ? fmt("(%s & %s)", e, mask_lit(s)) : e;
			} else {
				cv xv = need_int(lw(c, x, 1), form);
				if (is_wide(xv)) {
					int w = wcls(xv);
					e = p >= w && !xv.t->sgn ? "UINT64_C(0)"
								 : fmt("%s(%s(%s, %d))", LO64(w), WN(w, xv.t->sgn ? PFX "sar128" : PFX "shr128"), xv.e, p);
					return s < n ? fmt("(%s & %s)", e, mask_lit(s)) : e;
				}
				e = fmt("((uint64_t)(%s))", xv.e);
				if (xv.t->sgn && p >= 64)
					return fmt("((uint64_t)(-(int64_t)((int64_t)(%s) < 0)) & %s)", xv.e, mask_lit(keep));
				if (p >= 64)
					return "UINT64_C(0)";
			}
			if (p)
				e = fmt("(%s >> %d)", e, p);
			if (s < n)
				e = fmt("(%s & %s)", e, mask_lit(s));
			return e;
		}
		return mod_fallback(c, form, n);
	}
	if (sym_is(op, NV(DPB))) {
		int s, p;
		if (const_bytespec(c, car(CDR(CDR(form))), &s, &p) && (p < 0 || s < 0))
			return fmt("(" PFX "trap(\"negative byte specifier\", %s), UINT64_C(0))", where(form));
		if (const_bytespec(c, car(CDR(CDR(form))), &s, &p) && p < 64) {
			char *nw = lw_mod(c, car(CDR(form)), n);
			char *x = lw_mod(c, car(CDR(CDR(CDR(form)))), n);
			char *m = fmt("(%s << %d)", mask64_lit(s), p);
			return fmt("((%s & ~%s) | ((%s << %d) & %s))", x, m, nw, p, m);
		}
		return mod_fallback(c, form, n);
	}
	if (sym_is(op, NV(IF))) {
		/* ternary when both branches lower without statements */
		sbuf *save = c->out, ba = {0, 0, 0}, bb = {0, 0, 0};
		int kb = const_bool(c, car(CDR(form)));
		cv test;
		if (kb >= 0) /* a test known at compile time: only the live branch, as LW does */
			return lw_mod(c, kb ? car(CDR(CDR(form))) : car(CDR(CDR(CDR(form)))), n);
		test = lw(c, car(CDR(form)), 1);
		char *ea, *eb;
		if (test.t->k != LT_BOOL && test.t->k != LT_NIL) {
			c->out = save;
			return mod_fallback(c, form, n);
		}
		c->out = &ba;
		ea = lw_mod(c, car(CDR(CDR(form))), n);
		c->out = &bb;
		eb = lw_mod(c, car(CDR(CDR(CDR(form)))), n);
		c->out = save;
		if (ba.n == 0 && bb.n == 0)
			return fmt("(%s ? %s : %s)", test.e, ea, eb);
		{
			char *t = newtmp(c, "m");
			emit(c, "uint64_t %s;", t);
			emit(c, "if (%s) {", cond_text(test.e));
			if (ba.n)
				sb_add(c->out, ba.p);
			emit(c, "\t%s = %s;", t, ea);
			emit(c, "} else {");
			if (bb.n)
				sb_add(c->out, bb.p);
			emit(c, "\t%s = %s;", t, eb);
			emit(c, "}");
			free(ba.p);
			free(bb.p);
			return t;
		}
	}
	return mod_fallback(c, form, n);
}

/* modular lowering for 64 < n <= 512: an expression of n's wide class (a
 * <prefix>_u128 up to 128 bits, a <prefix>_u256 up to 256, a <prefix>_u512
 * above; NCLS) equal to the exact value modulo 2^n */

/* the same, in wide class w (at least n's) */
static char *lw_modc(fctx *c, L form, int n, int w)
{
	return mcvt(lw_modw(c, form, n), ncls(n), w);
}

static char *lw_modw(fctx *c, L form, int n)
{
	iv k;
	L op;
	int w = ncls(n);
	form = mexpand(form, c->fenv);
	if (const_int(c, form, &k)) {
		iv m;
		int i;
		for (i = 0; i < IV_WORDS; i++)
			m.w[i] = i * 64 >= n ? 0 : (i + 1) * 64 <= n ? k.w[i] : k.w[i] & (((uint64_t)1 << (n - i * 64)) - 1);
		if (w == 128)
			return fmt(PFX "mk128(%s, %s)", u_lit(m.w[1]), u_lit(m.w[0]));
		return w == 256 ? mk256_lit(m) : mk512_lit(m);
	}
	if (!CONSP(form) || !SYMBOLP(CAR(form)))
		goto fallback;
	op = CAR(form);
	pf_mod(form, n);
	if (w == 128) {
		char *r = lw_rot(c, form, n);
		if (r)
			return r;
	}
	if (sym_is(op, NV(plus)) || sym_is(op, NV(star)) || sym_is(op, NV(LOGAND)) || sym_is(op, NV(LOGIOR)) ||
	    sym_is(op, NV(LOGXOR)) || sym_is(op, NV(minus))) {
		const char *h = WN(w, sym_is(op, NV(plus)) ? PFX "add128" : sym_is(op, NV(star)) ? PFX "mul128"
				      : sym_is(op, NV(LOGAND))                            ? PFX "and128"
				      : sym_is(op, NV(LOGIOR))                            ? PFX "or128"
				      : sym_is(op, NV(LOGXOR))                            ? PFX "xor128"
											: PFX "sub128");
		L a = CDR(form);
		char *acc;
		if (a == NIL)
			goto fallback;
		if (sym_is(op, NV(minus)) && CDR(a) == NIL)
			return fmt("%s(%s, %s)", WN(w, PFX "sub128"), wzero(w), lw_modw(c, CAR(a), n));
		acc = lw_modw(c, CAR(a), n);
		for (a = CDR(a); CONSP(a); a = CDR(a)) {
			if (!pure_form(c, CAR(a), 0)) {
				char *t = newtmp(c, "m");
				emit(c, "%s %s = %s;", wtype(w), t, acc);
				acc = t;
			}
			acc = fmt("%s(%s, %s)", h, acc, lw_modw(c, CAR(a), n));
		}
		return acc;
	}
	if (sym_is(op, NV(LOGNOT)))
		return fmt("%s(%s)", WN(w, PFX "not128"), lw_modw(c, car(CDR(form)), n));
	if (sym_is(op, NV(ASH))) {
		L x = car(CDR(form));
		int sh;
		if (const_small(c, car(CDR(CDR(form))), &sh)) {
			if (sh >= 0)
				return sh >= n ? (char *)wzero(w) : fmt("%s(%s, %d)", WN(w, PFX "shl128"), lw_modc(c, x, n - sh, w), sh);
			if (n - sh <= w) /* x modulo 2^(n - sh), shifted right */
				return fmt("%s(%s, %d)", WN(w, PFX "shr128"), lw_modc(c, x, n - sh, w), -sh);
			goto fallback;
		}
		{
			/* variable count: left shifts are modular, right shifts need x exact */
			cv kv = need_int(lw(c, car(CDR(CDR(form))), 1), form);
			cv xv = need_int(lw(c, x, 1), form);
			int wx = wcls(xv) > w ? wcls(xv) : w;
			kv.e = cnt64(kv, form);
			char *t = newtmp(c, "k");
			if (xv.t->sgn)
				goto fallback;
			emit(c, "int64_t %s = (int64_t)(%s);", t, kv.t->sgn ? kv.e : fmt(PFX "u2s(%s, 64, %s)", kv.e, where(form)));
			return mcvt(fmt("(%s >= 0 ? %s(%s, (uint64_t)%s) : %s(%s, (uint64_t)-%s))", t, WN(wx, PFX "shl128"),
					tow(xv, wx), t, WN(wx, PFX "shr128"), tow(xv, wx), t),
				    wx, w);
		}
	}
	if (sym_is(op, NV(LDB))) {
		int sz, p;
		if (const_bytespec(c, car(CDR(form)), &sz, &p) && (p < 0 || sz < 0))
			return fmt("(" PFX "trap(\"negative byte specifier\", %s), %s)", where(form), wzero(w));
		if (const_bytespec(c, car(CDR(form)), &sz, &p)) {
			int keep = sz < n ? sz : n, m = p + keep, wm;
			char *e;
			if (m > 512) {
				/* no class holds x modulo 2^m: x exact (512 bits at most), its bits from 512 up its sign's,
				   as lw_mod reads a field past 512 bits; the fallback would lower this LDB again, which
				   lw_prim hands back here */
				cv xv = need_int(lw(c, car(CDR(CDR(form))), 1), form);
				e = fmt("%s(%s, %d)", WN(512, xv.t->sgn ? PFX "sar128" : PFX "shr128"), tow(xv, 512), p);
				if (sz < n)
					e = fmt("%s(%s, %d)", WN(512, PFX "low128"), e, sz);
				return mcvt(e, 512, w);
			}
			if (m < 65)
				m = 65;
			wm = ncls(m) > w ? ncls(m) : w;
			e = fmt("%s(%s, %d)", WN(wm, PFX "shr128"), lw_modc(c, car(CDR(CDR(form))), m, wm), p);
			if (sz < n)
				e = fmt("%s(%s, %d)", WN(wm, PFX "low128"), e, sz);
			return mcvt(e, wm, w);
		}
		goto fallback;
	}
	if (sym_is(op, NV(DPB))) {
		int sz, p;
		if (const_bytespec(c, car(CDR(CDR(form))), &sz, &p) && p >= 0 && sz >= 0 && p + sz <= w) {
			char *x = lw_modw(c, car(CDR(CDR(CDR(form)))), n);
			char *nw = sz > 64 ? lw_modc(c, car(CDR(form)), sz, w) : mcvt(lw_mod(c, car(CDR(form)), sz), 64, w);
			return fmt("%s(%s, %s, %d, %d)", WN(w, PFX "dpb128"), x, nw, sz, p);
		}
		goto fallback;
	}
	if (sym_is(op, NV(IF))) {
		/* each branch modulo 2^n (SEXT's (if (logbitp ...) (- v (ash 1 n)) v),
		 * whose exact value may need more than 512 bits) */
		int kb = const_bool(c, car(CDR(form)));
		cv test;
		sbuf *save = c->out, ba = {0, 0, 0}, bb = {0, 0, 0};
		char *ea, *eb, *t;
		if (kb >= 0)
			return lw_modw(c, kb ? car(CDR(CDR(form))) : car(CDR(CDR(CDR(form)))), n);
		test = lw(c, car(CDR(form)), 1);
		if (test.t->k != LT_BOOL && test.t->k != LT_NIL)
			goto fallback;
		c->out = &ba;
		ea = lw_modw(c, car(CDR(CDR(form))), n);
		c->out = &bb;
		eb = lw_modw(c, car(CDR(CDR(CDR(form)))), n);
		c->out = save;
		/* the test as it is: cond_text takes its outer parentheses off, which a ?: of its own (an AND)
		   needs inside this one */
		if (ba.n == 0 && bb.n == 0)
			return fmt("(%s ? %s : %s)", test.e, ea, eb);
		t = newtmp(c, "m");
		emit(c, "%s %s;", wtype(w), t);
		emit(c, "if (%s) {", cond_text(test.e));
		if (ba.n)
			sb_add(c->out, ba.p);
		emit(c, "\t%s = %s;", t, ea);
		emit(c, "} else {");
		if (bb.n)
			sb_add(c->out, bb.p);
		emit(c, "\t%s = %s;", t, eb);
		emit(c, "}");
		free(ba.p);
		free(bb.p);
		return t;
	}
fallback: {
	cv v = need_int(lw(c, form, 1), form);
	return tow(v, w);
}
}

/* (the (unsigned-byte n) x) / (signed-byte n): the value is asserted to fit,
 * so it is computed modulo 2^n (like SBCL at safety 0) */
static cv lw_the_int(fctx *c, lt *t, L x)
{
	int n = t->bits > 64 ? 64 : t->bits;
	iv k;
	if (t->bits > 64) {
		int w = t->bits > 512 ? 512 : t->bits, k = ncls(w);
		char *e = lw_modw(c, x, w);
		if (t->sgn)
			return CV(w < k ? fmt("%s(%s, %d)", WN(k, PFX "sext128"), e, w) : e, lt_int(1, w > 256 ? 512 : w));
		return CV(w < k ? fmt("%s(%s, %d)", WN(k, PFX "low128"), e, w) : e, lt_int(0, w > 256 ? 512 : w));
	}
	if (const_int(c, x, &k)) {
		uint64_t m = iv_lo(k);
		if (n < 64)
			m &= ((uint64_t)1 << n) - 1;
		if (!t->sgn)
			return CV(u_lit(m), lt_int(0, t->bits));
		if (n == 64)
			return CV(s_lit((int64_t)m), lt_int(1, 64));
		{
			uint64_t sbit = (uint64_t)1 << (n - 1);
			return CV(s_lit((int64_t)(m ^ sbit) - (int64_t)sbit), lt_int(1, n));
		}
	}
	char *e = lw_mod(c, x, n);
	if (!t->sgn)
		return CV(n < 64 ? fmt("(%s & %s)", e, mask_lit(n)) : e, lt_int(0, t->bits));
	if (n == 64)
		return CV(fmt("((int64_t)%s)", e), lt_int(1, 64));
	return CV(fmt("((int64_t)((%s ^ %s) & %s) - (int64_t)%s)", e, u_lit((uint64_t)1 << (n - 1)), mask_lit(n),
		      u_lit((uint64_t)1 << (n - 1))),
		  lt_int(1, n));
}

/* ---- comparisons ------------------------------------------------------------------ */

static char *cmp2(cv a, cv b, const char *op, L form)
{
	if (a.t->k == LT_F32 || a.t->k == LT_F64 || b.t->k == LT_F32 || b.t->k == LT_F64)
		return fmt("(%s %s %s)", a.e, op, b.e);
	need_int(a, form);
	need_int(b, form);
	if (is_wide(a) || is_wide(b)) {
		char *x, *y;
		int sg = a.t->sgn || b.t->sgn, w = wmax(a, b);
		const char *lt = WN(w, sg ? PFX "lts128" : PFX "lt128");
		const char *ng = WN(w, PFX "neg128p"), *eq = WN(w, PFX "eq128"), *ult = WN(w, PFX "lt128");
		x = tow(a, w);
		y = tow(b, w);
		if (sg && ((!a.t->sgn && a.t->bits >= w) || (!b.t->sgn && b.t->bits >= w))) {
			/* a signed value against an unsigned one that may have its top
			 * bit set: a negative value is below it, else compare unsigned */
			int a_signed = a.t->sgn;
			const char *s = a_signed ? x : y, *u = a_signed ? y : x;
			const char *rel = op;
			if (!a_signed) /* rewrite u OP s as s OP' u */
				rel = !strcmp(op, "<") ? ">" : !strcmp(op, ">") ? "<" : !strcmp(op, "<=") ? ">=" : !strcmp(op, ">=") ? "<=" : op;
			if (!strcmp(rel, "=="))
				return fmt("(!%s(%s) && %s(%s, %s))", ng, s, eq, s, u);
			if (!strcmp(rel, "!="))
				return fmt("(%s(%s) || !%s(%s, %s))", ng, s, eq, s, u);
			if (!strcmp(rel, "<"))
				return fmt("(%s(%s) || %s(%s, %s))", ng, s, ult, s, u);
			if (!strcmp(rel, "<="))
				return fmt("(%s(%s) || !%s(%s, %s))", ng, s, ult, u, s);
			if (!strcmp(rel, ">"))
				return fmt("(!%s(%s) && %s(%s, %s))", ng, s, ult, u, s);
			return fmt("(!%s(%s) && !%s(%s, %s))", ng, s, ult, s, u);
		}
		if (!strcmp(op, "=="))
			return fmt("%s(%s, %s)", eq, x, y);
		if (!strcmp(op, "!="))
			return fmt("(!%s(%s, %s))", eq, x, y);
		if (!strcmp(op, "<"))
			return fmt("%s(%s, %s)", lt, x, y);
		if (!strcmp(op, ">"))
			return fmt("%s(%s, %s)", lt, y, x);
		if (!strcmp(op, "<="))
			return fmt("(!%s(%s, %s))", lt, y, x);
		return fmt("(!%s(%s, %s))", lt, x, y);
	}
	if (a.t->sgn == b.t->sgn)
		return fmt("((%s)(%s) %s (%s)(%s))", dom(a.t->sgn), a.e, op, dom(a.t->sgn), b.e);
	/* mixed: if the unsigned one fits int64, compare signed */
	if ((!a.t->sgn && a.t->bits < 64) || (!b.t->sgn && b.t->bits < 64))
		return fmt("((int64_t)(%s) %s (int64_t)(%s))", a.e, op, b.e);
	{
		const char *sa = a.e, *sb = b.e;
		int a_signed = a.t->sgn;
		if (!strcmp(op, "=="))
			return a_signed ? fmt(PFX "eq_su(%s, %s)", sa, sb) : fmt(PFX "eq_su(%s, %s)", sb, sa);
		if (!strcmp(op, "!="))
			return a_signed ? fmt("(!" PFX "eq_su(%s, %s))", sa, sb) : fmt("(!" PFX "eq_su(%s, %s))", sb, sa);
		if (!strcmp(op, "<"))
			return a_signed ? fmt(PFX "lt_su(%s, %s)", sa, sb) : fmt(PFX "lt_us(%s, %s)", sa, sb);
		if (!strcmp(op, ">"))
			return a_signed ? fmt(PFX "lt_us(%s, %s)", sb, sa) : fmt(PFX "lt_su(%s, %s)", sb, sa);
		if (!strcmp(op, "<="))
			return a_signed ? fmt("(!" PFX "lt_us(%s, %s))", sb, sa) : fmt("(!" PFX "lt_su(%s, %s))", sb, sa);
		return a_signed ? fmt("(!" PFX "lt_su(%s, %s))", sa, sb) : fmt("(!" PFX "lt_us(%s, %s))", sa, sb);
	}
}

/* Compare a constant with the other operand's range in source order. At a range
   boundary an ordered comparison may reduce to equality even if neither answer
   is certain. lw_compare materialises the operands before folding their values. */
static int cmp_folds(fctx *c, cv a, cv b, const char **pair_op, L fa, L fb)
{
	const char *op = *pair_op;
	iv ka, kb;
	int ha = const_int(c, fa, &ka), hb = const_int(c, fb, &kb);
	if (a.t->k != LT_INT || b.t->k != LT_INT || is_wide(a) || is_wide(b))
		return -1;
	if (!ha && !hb)
		return -1;
	lt *t = ha ? b.t : a.t;
	if (t->bits < 1 || t->bits > 64)
		return -1;
	iv k = ha ? ka : kb, lo, hi;
	if (ha && hb) {
		lo = hi = kb;
	} else if (t->sgn) {
		if (t->bits >= 64) {
			lo = iv_from_i64(INT64_MIN);
			hi = iv_from_i64(INT64_MAX);
		} else {
			int64_t m = (int64_t)1 << (t->bits - 1);
			lo = iv_from_i64(-m);
			hi = iv_from_i64(m - 1);
		}
	} else {
		lo = iv_from_u64(0);
		hi = t->bits >= 64 ? iv_from_u64(UINT64_MAX)
					 : iv_from_u64((UINT64_C(1) << t->bits) - 1);
	}
	int xlo = ha ? iv_cmp(k, hi) : iv_cmp(lo, k);
	int xhi = ha ? iv_cmp(k, lo) : iv_cmp(hi, k);
	if ((xlo == 0 && !strcmp(op, "<=")) || (xhi == 0 && !strcmp(op, ">=")))
		*pair_op = "==";
	else if ((xlo == 0 && !strcmp(op, ">")) || (xhi == 0 && !strcmp(op, "<")))
		*pair_op = "!=";
	if (!strcmp(op, "<"))
		return xlo >= 0 ? 0 : xhi < 0 ? 1 : -1;
	if (!strcmp(op, "<="))
		return xlo > 0 ? 0 : xhi <= 0 ? 1 : -1;
	if (!strcmp(op, ">"))
		return xhi <= 0 ? 0 : xlo > 0 ? 1 : -1;
	if (!strcmp(op, ">="))
		return xhi < 0 ? 0 : xlo >= 0 ? 1 : -1;
	if (!strcmp(op, "=="))
		return xlo > 0 || xhi < 0 ? 0 : xlo == 0 && xhi == 0 ? 1 : -1;
	if (!strcmp(op, "!="))
		return xlo > 0 || xhi < 0 ? 1 : xlo == 0 && xhi == 0 ? 0 : -1;
	return -1;
}

static int fold_pending(const char *e)
{
	/* an expression already a temporary or a literal: no side effect to keep */
	return e && !is_simple_lit(e) && strncmp(e, "t", 1);
}

static cv lw_compare(fctx *c, L form, const char *op)
{
	int n, i;
	cv *v = lw_args(c, CDR(form), &n);
	sbuf b = {0, 0, 0};
	L fa;
	if (n < 1)
		ctil_error(form, "comparison needs arguments");
	if (n == 1)
		return CV("1", lt_k(LT_BOOL));
	if (n > 2)
		for (i = 1; i < n - 1; i++)
			v[i] = materialise(c, v[i]);
	int first = 1;
	for (i = 0, fa = CDR(form); i + 1 < n; i++, fa = CDR(fa)) {
		/* the folded answer replaces the pair, so an operand's side effect runs first */
		if (fold_pending(v[i].e))
			v[i] = materialise(c, v[i]);
		if (fold_pending(v[i + 1].e))
			v[i + 1] = materialise(c, v[i + 1]);
		const char *pair_op = op;
		int f = cmp_folds(c, v[i], v[i + 1], &pair_op, CAR(fa), CAR(CDR(fa)));
		if (f == 0) {
			for (int j = i + 2; j < n; j++)
				if (fold_pending(v[j].e))
					v[j] = materialise(c, v[j]);
			free(b.p);
			return CV("(0)", lt_k(LT_BOOL)); /* one settled false: the conjunction is false */
		}
		if (f == 1)
			continue; /* settled true: it adds nothing to the conjunction */
		if (!first)
			sb_add(&b, " && ");
		sb_add(&b, cmp2(v[i], v[i + 1], pair_op, form));
		first = 0;
	}
	return CV(first ? "(1)" : fmt("(%s)", sb_take(&b)), lt_k(LT_BOOL));
}

/* ---- struct access ------------------------------------------------------------ */

L struct_slots(L s)
{
	if (S_P_STRUCT_SLOTS == ABSENT)
		lower_syms_init();
	return getprop_sym(s, S_P_STRUCT_SLOTS);
}

char *slot_path(L s, int idx)
{
	L parent = struct_parent(s);
	int np = parent != NIL ? list_length(struct_slots(parent)) : 0;
	if (idx < np)
		return fmt("base.%s", slot_path(parent, idx));
	return field_cname(s, car(nth(idx, struct_slots(s))));
}

lt *slot_type(L s, int idx, L form)
{
	L slot = nth(idx, struct_slots(s));
	lt *t = lt_parse(car(CDR(CDR(slot))), form);
	if (!t)
		ctil_error(form, "slot %s of %s needs a :type for run time", SYM_NAME(car(slot)), SYM_NAME(s));
	return t;
}

/* value of a storage location of type t named by the C lvalue lv */
static cv place_value(char *lv, lt *t)
{
	if (t->k == LT_STRUCT)
		return CV(fmt("(&%s)", lv), t);
	return CV(lv, t); /* arrays decay to pointers */
}

static cv lw_struct_ref(fctx *c, L form, int set)
{
	L a = CDR(form);
	cv obj = lw(c, car(a), 1);
	L tsym = car(CDR(a));
	int idx;
	lt *st;
	if (CONSP(tsym) && CAR(tsym) == S_QUOTE)
		tsym = car(CDR(tsym));
	if (!const_small(c, car(CDR(CDR(a))), &idx))
		ctil_error(form, "%%STRUCT-REF needs a constant index");
	if (obj.t->k != LT_STRUCT)
		ctil_error(form, "struct accessor on %s", lt_str(obj.t));
	need_struct(obj.t->sname);
	{
		cv base = CV(obj.e, obj.t);
		lt want;
		memset(&want, 0, sizeof want);
		want.k = LT_STRUCT;
		want.sname = tsym;
		obj = CV(conv(c, base, &want, form), &want);
	}
	st = slot_type(tsym, idx, form);
	if (st->k != LT_STRUCT && st->k != LT_ARRAY)
		pf_mem(st, set);
	{
		char *lv = fmt("(%s)->%s", obj.e, slot_path(tsym, idx));
		if (!set)
			return place_value(lv, st);
		if (st->k == LT_STRUCT || st->k == LT_ARRAY)
			ctil_error(form, "a struct or array slot cannot be replaced at run time");
		{
			cv v = lw(c, car(CDR(CDR(CDR(a)))), 1);
			char *t = newtmp(c, "t");
			emit(c, "%s %s = %s;", lt_ctype(st), t, conv(c, v, st, form));
			emit(c, "%s = %s;", lv, t);
			return CV(t, st);
		}
	}
}

/* True when IDXF is a pure in-bounds constant integer for fixed-length ARR. */
int aref_const_idx_p(fctx *c, cv arr, L idxf, uint64_t *out)
{
	iv k;
	if (!arr.t->ne && arr.t->n > 0 && pure_form(c, idxf, 0) &&
	    const_int(c, idxf, &k) && !iv_negp(k) && iv_fits_u64(k) && iv_lo(k) < (uint64_t)arr.t->n) {
		if (out)
			*out = iv_lo(k);
		return 1;
	}
	return 0;
}

/* Index expression for (aref a i) / (setf (aref a i) v): elide ctil_index when
 * 0 <= idx < arr.t->n is statically proven (pure constant, narrow unsigned type,
 * or unmutated constant-count DOTIMES induction variable). */
char *aref_index_expr(fctx *c, cv arr, cv idx, L idxf, L form, int cast_i64)
{
	if (!arr.t->ne && arr.t->n > 0) {
		uint64_t n = (uint64_t)arr.t->n, ck;
		if (aref_const_idx_p(c, arr, idxf, &ck))
			return fmt("%llu", (unsigned long long)ck);
		if (idx.t->k == LT_INT && idx.e) {
			if (!idx.t->sgn && idx.t->bits < 64 && ((uint64_t)1 << idx.t->bits) <= n)
				return fmt("((uint64_t)(%s))", idx.e);
			if (SYMBOLP(idxf)) {
				var *v = find_var(c, idxf);
				if (v && v->has_hi && v->hi_val <= n)
					return fmt("((uint64_t)(%s))", idx.e);
			}
		}
	}
	return cast_i64 ? fmt(PFX "index((int64_t)%s, %s, %s)", to_dom(idx, 1, form), arr_bound(arr.t), where(form))
			: fmt(PFX "index(%s, %s, %s)", to_dom(idx, 1, form), arr_bound(arr.t), where(form));
}

static cv lw_aref(fctx *c, L form, int set)
{
	/* (aref a i) / (svref a i) / set: (%set-svref a i v) or (funcall #'(setf aref) v a i) */
	L a = CDR(form);
	L af, idxf, vf = ABSENT;
	cv arr, idx;
	char *lv;
	if (set == 1) { /* %set-svref a i v */
		af = car(a);
		idxf = car(CDR(a));
		vf = car(CDR(CDR(a)));
	} else if (set == 2) { /* (setf aref) v a i */
		vf = car(a);
		af = car(CDR(a));
		idxf = car(CDR(CDR(a)));
	} else {
		af = car(a);
		idxf = car(CDR(a));
	}
	if (set == 2) {
		cv v;
		a = CDR(a); /* skip the function designator of the FUNCALL */
		vf = car(a);
		af = car(CDR(a));
		idxf = car(CDR(CDR(a)));
		v = lw(c, vf, 1);
		v = materialise(c, v);
		arr = lw(c, af, 1);
		idx = lw(c, idxf, 1);
		if (arr.t->k != LT_ARRAY)
			ctil_error(form, "AREF of %s", lt_str(arr.t));
		idx = need_int(idx, form);
		lv = fmt("(%s)[%s]", arr.e, aref_index_expr(c, arr, idx, idxf, form, 1));
		if (arr.t->elem->k == LT_STRUCT || arr.t->elem->k == LT_ARRAY)
			ctil_error(form, "struct or array elements cannot be replaced at run time");
		pf_mem(arr.t->elem, 1);
		if (!pass_store(c, af, lv, conv(c, v, arr.t->elem, form), arr.t->elem))
			emit(c, "%s = %s;", lv, conv(c, v, arr.t->elem, form));
		pass_stored(c, af);
		return v;
	}
	arr = lw(c, af, 1);
	idx = lw(c, idxf, 1);
	if (arr.t->k != LT_ARRAY)
		ctil_error(form, "AREF of %s", lt_str(arr.t));
	idx = need_int(idx, form);
	lv = fmt("(%s)[%s]", arr.e, aref_index_expr(c, arr, idx, idxf, form, 0));
	pf_mem(arr.t->elem, set != 0);
	if (!set) {
		char *t = pass_load(c, af, lv, arr.t->elem);
		return t ? CV(t, arr.t->elem) : place_value(lv, arr.t->elem);
	}
	{
		cv v = lw(c, vf, 1);
		char *t = newtmp(c, "t");
		if (arr.t->elem->k == LT_STRUCT || arr.t->elem->k == LT_ARRAY)
			ctil_error(form, "struct or array elements cannot be replaced at run time");
		emit(c, "%s %s = %s;", lt_ctype(arr.t->elem), t, conv(c, v, arr.t->elem, form));
		if (!pass_store(c, af, lv, t, NULL))
			emit(c, "%s = %s;", lv, t);
		pass_stored(c, af);
		return CV(t, arr.t->elem);
	}
}

/* ---- variables ------------------------------------------------------------------- */

var *find_var(fctx *c, L sym)
{
	var *v;
	for (v = c->vars; v; v = v->next)
		if (v->sym == sym)
			return v;
	return NULL;
}

static cv lw_symbol(fctx *c, L sym, L form)
{
	var *v;
	if (sym == T)
		return CV("1", lt_k(LT_BOOL));
	if (sym == NIL)
		return CV("0", lt_k(LT_NIL));
	if (is_keyword(sym)) {
		int id = kw_id(sym);
		return CV(fmt("((uint32_t)%d)", id), lt_kw_const(id));
	}
	v = find_var(c, sym);
	if (v) {
		if (v->has_const && v->cval && v->t) {
			if (v->t->k == LT_INT && v->t->bits <= 64) {
				if (v->t->sgn && iv_fits_i64(*v->cval))
					return CV(s_lit(iv_to_i64(*v->cval)), v->t);
				if (!v->t->sgn && !iv_negp(*v->cval) && iv_fits_u64(*v->cval))
					return CV(u_lit(iv_lo(*v->cval)), v->t);
			} else if (v->t->k == LT_KW) {
				int id = (int)iv_to_i64(*v->cval);
				return CV(fmt("((uint32_t)%d)", id), v->t);
			}
		}
		return CV(v->c, v->t);
	}
	if ((SYM_FLAGS(sym) & SF_CONST) && (SYM_FLAGS(sym) & SF_BOUND)) {
		L val = SYM_VALUE(sym);
		if (INTP(val)) {
			cv r = int_lit(INT_IV(val));
			if (!r.e)
				ctil_error(form, "constant %s exceeds 64 bits", SYM_NAME(sym));
			return r;
		}
		if (KIND(val) == K_FLT)
			return CV(flt_lit(FLT_V(val), FLT_DBL(val)), lt_k(FLT_DBL(val) ? LT_F64 : LT_F32));
		if (val == T)
			return CV("1", lt_k(LT_BOOL));
		if (val == NIL)
			return CV("0", lt_k(LT_NIL));
		ctil_error(sym, "constant has no runtime representation");
	}
	if (SYM_FLAGS(sym) & SF_SPECIAL) {
		gvar *g = get_gvar(sym, form);
		return place_value(g->expr, g->t);
	}
	ctil_error(sym, "unbound variable at run time");
}

void decl_types(L decls, L *types)
{
	/* collect (var . typespec) from (declare (type T v...)) and (declare (T v...)) */
	L d, s;
	for (d = decls; CONSP(d); d = CDR(d))
		for (s = CDR(CAR(d)); CONSP(s); s = CDR(s)) {
			L spec = CAR(s), vs, ty;
			if (!CONSP(spec))
				continue;
			if (sym_is(CAR(spec), NV(TYPE))) {
				ty = car(CDR(spec));
				vs = CDR(CDR(spec));
			} else if (sym_is(CAR(spec), NV(IGNORE)) || sym_is(CAR(spec), NV(IGNORABLE)) ||
				   sym_is(CAR(spec), NV(OPTIMIZE)) || sym_is(CAR(spec), NV(INLINE)) ||
				   sym_is(CAR(spec), NV(NOTINLINE)) || sym_is(CAR(spec), NV(DYNAMIC_EXTENT)) ||
				   sym_is(CAR(spec), NV(FTYPE)) || sym_is(CAR(spec), NV(SPECIAL)) ||
				   sym_is(CAR(spec), NV(INDEPENDENT))) {
				continue;
			} else {
				ty = CAR(spec);
				vs = CDR(spec);
			}
			for (; CONSP(vs); vs = CDR(vs))
				*types = cons(cons(CAR(vs), ty), *types);
		}
}

L decl_type_of(L types, L sym)
{
	for (; CONSP(types); types = CDR(types))
		if (CAR(CAR(types)) == sym)
			return CDR(CAR(types));
	return ABSENT;
}

var *bind_local(fctx *c, L sym, lt *t, int declared, L key)
{
	var *v = ctil_step_alloc(sizeof *v);
	if (SYM_FLAGS(sym) & SF_SPECIAL)
		ctil_error(sym, "binding the special variable %s at run time is not supported", SYM_NAME(sym));
	v->sym = sym;
	v->c = fmt("%s_%d", mangle_var("v_", sym), ++c->tmp);
	v->t = t;
	v->declared = declared;
	v->key = key;
	v->next = c->vars;
	c->vars = v;
	return v;
}

/* lower body forms; the last one's value if want */
cv lw_progn(fctx *c, L body, int want)
{
	cv r = CV("0", lt_k(LT_NIL));
	body = pass_body(c, body);
	if (body == NIL)
		return want ? r : CV(NULL, lt_k(LT_NONE));
	for (; CONSP(body); body = CDR(body)) {
		int last;
		last = CDR(body) == NIL;
		r = last ? lw_tail(c, CAR(body), want) : lw(c, CAR(body), 0);
	}
	return r;
}

/* a declared type, or (%below n) (a counter that never exceeds the integer
 * variable n, see dotimes in the prelude): n's width, unsigned */
static lt *below_type(fctx *c, L dt, L form)
{
	if (CONSP(dt) && sym_is(CAR(dt), NV(pct_BELOW))) {
		var *v = find_var(c, car(CDR(dt)));
		iv k;
		if (v && v->has_const && !iv_negp(*v->cval))
			return lt_int(0, iv_length(*v->cval) ? iv_length(*v->cval) : 1);
		if (v && v->t->k == LT_INT)
			return lt_int(0, v->t->sgn ? (v->t->bits > 1 ? v->t->bits - 1 : 1) : v->t->bits);
		if (const_int(c, car(CDR(dt)), &k) && !iv_negp(k))
			return lt_int(0, iv_length(k) ? iv_length(k) : 1);
		/* unknown: as wide as a counter can usefully be (inferring it from its
		   initial 0 would make it one bit) */
		return lt_int(0, 64);
	}
	return lt_parse(dt, form);
}

/* a variable bound to a constant, never assigned (optimistic: an assignment
 * found later marks it and the function is lowered again) */
static void note_const(fctx *c, var *v, L init, L key)
{
	iv k;
	uint32_t e;
	if (v->t && v->t->k == LT_KW) {
		if (!const_kw(c, init, &k))
			return;
	} else if (!is_int(CV(NULL, v->t)) || !const_int(c, init, &k))
		return;
	e = store_entry(c, key, v->sym);
	if (!e) {
		store_seed(c, key, v->sym, v->t);
		e = store_entry(c, key, v->sym);
	}
	if (e && !ts_assigned[e]) {
		iv *p = ctil_step_alloc(sizeof *p);
		*p = k;
		v->has_const = 1;
		v->cval = p;
	}
}

/* emit "<type> res;" + captured statements + "res = value;" for a value that
 * must escape a C scope */
static cv lw_let(fctx *c, L form, int seq)
{
	L bindings = car(CDR(form)), decls = NIL, types = NIL, body, b;
	var *saved = c->vars;
	sbuf inner = {0, 0, 0}, *save_out = c->out;
	cv r;
	int want = 1;
	body = parse_body(CDR(CDR(form)), &decls, NULL);
	decl_types(decls, &types);
	c->out = &inner;
	c->ind++;
	{
		/* parallel let: evaluate all inits before binding */
		int n = list_length(bindings), i;
		cv *vals = ctil_step_alloc(sizeof(cv) * (size_t)(n ? n : 1));
		L *syms = ctil_step_alloc(sizeof(L) * (size_t)(n ? n : 1));
		L *inits = ctil_step_alloc(sizeof(L) * (size_t)(n ? n : 1));
		for (i = 0, b = bindings; CONSP(b); b = CDR(b), i++) {
			L x = CAR(b);
			L init = CONSP(x) ? car(CDR(x)) : NIL;
			syms[i] = CONSP(x) ? CAR(x) : x;
			inits[i] = init;
			vals[i] = lw(c, init, 1);
			if (!seq && n > 1)
				vals[i] = materialise(c, vals[i]);
			if (seq) {
				L dt = decl_type_of(types, syms[i]);
				lt *t = dt != ABSENT ? below_type(c, dt, form) : NULL;
				var *v;
				if (!t) {
					lt *st = store_get(c, form, syms[i]);
					t = lt_clamp(vals[i].t);
					if (st)
						t = lt_join(st, t);
					if (!st)
						store_seed(c, form, syms[i], t);
					else if (!lt_same(st, t))
						store_join(c, form, syms[i], t);
					t = lt_clamp(t);
				}
				if (t->k == LT_NONE || (t->k == LT_BOT && !c->changed && !(c->sp && c->sp->unknown)))
					ctil_error(form, "cannot infer a runtime type for %s", SYM_NAME(syms[i]));
				v = bind_local(c, syms[i], t, dt != ABSENT, form);
				if (t->k == LT_NIL)
					t = lt_k(LT_BOOL), v->t = t;
				if (CONSP(CAR(b)))
					pass_bind(c, v, car(CDR(CAR(b))));
				note_const(c, v, CONSP(CAR(b)) ? car(CDR(CAR(b))) : NIL, form);
				declare_bound(c, v->c, t, vals[i], form);
			}
		}
		if (!seq)
			for (i = 0; i < n; i++) {
				L dt = decl_type_of(types, syms[i]);
				lt *t = dt != ABSENT ? below_type(c, dt, form) : NULL;
				var *v;
				if (!t) {
					lt *st = store_get(c, form, syms[i]);
					t = lt_clamp(vals[i].t);
					if (st)
						t = lt_join(st, t);
					if (!st)
						store_seed(c, form, syms[i], t);
					else if (!lt_same(st, t))
						store_join(c, form, syms[i], t);
					t = lt_clamp(t);
				}
				if (t->k == LT_NIL)
					t = lt_k(LT_BOOL);
				if (t->k == LT_NONE || (t->k == LT_BOT && !c->changed && !(c->sp && c->sp->unknown)))
					ctil_error(form, "cannot infer a runtime type for %s", SYM_NAME(syms[i]));
				v = bind_local(c, syms[i], t, dt != ABSENT, form);
				pass_bind(c, v, inits[i]);
				note_const(c, v, inits[i], form);
				declare_bound(c, v->c, t, vals[i], form);
			}
	}
	r = lw_progn(c, body, want);
	c->ind--;
	c->out = save_out;
	c->vars = saved;
	if (r.e && r.t->k != LT_NONE && r.t->k != LT_BOT) {
		lt *rt = lt_clamp(r.t);
		char *res = newtmp(c, "r");
		emit(c, "%s %s;", lt_ctype(rt), res);
		emit(c, "{");
		sb_add(c->out, inner.p ? inner.p : "");
		emit(c, "\t%s = %s;", res, conv(c, r, rt, form));
		emit(c, "}");
		free(inner.p);
		return CV(res, rt);
	}
	emit(c, "{");
	sb_add(c->out, inner.p ? inner.p : "");
	emit(c, "}");
	free(inner.p);
	return CV(NULL, r.t ? r.t : lt_k(LT_NONE));
}

static cv lw_setq(fctx *c, L form)
{
	L p;
	cv r = CV("0", lt_k(LT_NIL));
	for (p = CDR(form); CONSP(p); p = CDR(CDR(p))) {
		L sym = CAR(p);
		cv v = lw(c, car(CDR(p)), 1);
		var *lv = find_var(c, sym);
		if (lv) {
			if (lv->key != ABSENT) {
				uint32_t e = store_entry(c, lv->key, sym);
				if (e && !ts_assigned[e]) {
					ts_assigned[e] = 1;
					if (lv->has_const || (lv->t && lv->t->isconst))
						c->changed = 1;
				}
				lv->has_const = 0;
				if (lv->t && lv->t->isconst)
					lv->t = lv->t->k == LT_INT ? lt_int(lv->t->sgn, lv->t->bits) : lt_k(LT_KW);
			}
			if (!lv->declared && lv->key != ABSENT) {
				lt *j = lt_clamp(lt_join(lv->t, lt_clamp(v.t)));
				if (!lt_same(j, lv->t))
					store_join(c, lv->key, sym, j);
			}
			{
				const char *rhs = conv(c, v, lv->t, form);
				if (strcmp(lv->c, rhs) != 0)
					emit(c, "%s = %s;", lv->c, rhs);
			}
			r = CV(lv->c, lv->t);
		} else if (SYMBOLP(sym) && (SYM_FLAGS(sym) & SF_SPECIAL) && !(SYM_FLAGS(sym) & SF_CONST)) {
			gvar *g = get_gvar(sym, form);
			if (g->t->k == LT_STRUCT || g->t->k == LT_ARRAY)
				ctil_error(form, "a struct or array global cannot be replaced at run time");
			{
				const char *rhs = conv(c, v, g->t, form);
				if (strcmp(g->expr, rhs) != 0)
					emit(c, "%s = %s;", g->expr, rhs);
			}
			r = CV(g->expr, g->t);
		} else
			ctil_error(form, "SETQ of %s at run time", SYMBOLP(sym) ? SYM_NAME(sym) : "?");
	}
	return r;
}

int test_kind(cv t)
{
	/* 1 always true, 0 always false, -1 depends */
	if (t.t->k == LT_NIL)
		return 0;
	if (t.t->k == LT_BOOL)
		return t.e && !strcmp(t.e, "1") ? 1 : t.e && !strcmp(t.e, "0") ? 0 : -1;
	return 1; /* any non-nil value is true */
}

/* the deepest nesting of brackets in the C expression E */
static int paren_depth(const char *e)
{
	int d = 0, most = 0;
	for (; e && *e; e++) {
		if (*e == '(' || *e == '[') {
			if (++d > most)
				most = d;
		} else if (*e == ')' || *e == ']')
			d--;
	}
	return most;
}

/* A chain of IFs as values (a decoder's tree) nests one ?: per IF; past
 * CTIL_IF_DEPTH brackets a C compiler refuses it (clang: 256), and so with
 * blocks: an IF whose statements are nested past CTIL_IF_DEPTH / 2 blocks.
 * Such an IF, and each IF around it, is lowered as statements without
 * nesting: the then-branch jumps past the else-branch (labels ctil_flat_N). */
#define CTIL_IF_DEPTH 200
#define CTIL_FLAT_MARK "ctil_flat_"

cv lw_if(fctx *c, L form, int want)
{
	L thenf = car(CDR(CDR(form))), elsef = car(CDR(CDR(CDR(form))));
	int kb;
	ctil_check_if(form);
	kb = const_bool(c, car(CDR(form)));
	cv test;
	if (kb >= 0) /* a test known at compile time: only the live branch */
		return lw_tail(c, kb ? thenf : elsef, want);
	test = lw(c, car(CDR(form)), 1);
	sbuf ba = {0, 0, 0}, bb = {0, 0, 0}, *save = c->out;
	cv a, b;
	int k = test_kind(test);
	if (k >= 0) {
		/* the test is constant; it was evaluated for its effects */
		return lw_tail(c, k ? thenf : elsef, want);
	}
	c->out = &ba;
	c->ind++;
	a = lw_tail(c, thenf, want);
	c->ind--;
	c->out = &bb;
	c->ind++;
	b = lw_tail(c, elsef, want);
	c->ind--;
	c->out = save;
	if (!want) {
		if ((bb.n && strstr(bb.p, CTIL_FLAT_MARK)) || c->ind > CTIL_IF_DEPTH / 2) {
			/* statements nested past CTIL_IF_DEPTH / 2 blocks (a decoder's
			   tree of statements): flat, as below */
			char *done = newtmp(c, CTIL_FLAT_MARK);
			emit(c, "if (%s) {", cond_text(test.e));
			if (ba.n)
				sb_add(c->out, ba.p);
			emit(c, "\tgoto %s;", done);
			emit(c, "}");
			if (bb.n)
				sb_add(c->out, bb.p);
			emit(c, "%s:;", done);
			free(ba.p);
			free(bb.p);
			return CV(NULL, lt_k(LT_NONE));
		}
		emit(c, "if (%s) {", cond_text(test.e));
		if (ba.n)
			sb_add(c->out, ba.p);
		if (bb.n) {
			emit(c, "} else {");
			sb_add(c->out, bb.p);
		}
		emit(c, "}");
		free(ba.p);
		free(bb.p);
		return CV(NULL, lt_k(LT_NONE));
	}
	{
		lt *rt;
		/* a branch that never ends (bottom) and gives no C expression, as a LET around a LOOP left only by a
		   RETURN-FROM of the function: "0", as GO's and RETURN-FROM's, so that the IF keeps the other
		   branch's value (tests/lower/loopbot.lisp) */
		if (a.t && a.t->k == LT_BOT && !a.e)
			a.e = "0";
		if (b.t && b.t->k == LT_BOT && !b.e)
			b.e = "0";
		rt = lt_clamp(lt_join(a.t, b.t));
		if (a.t->k == LT_BOT && b.t->k == LT_BOT) {
			/* neither branch ends (a RETURN in one, a RETURN-FROM the function in the other): the IF gives
			   no value either, and no variable of C type void holds one (tests/lower/ifbot.lisp) */
			emit(c, "if (%s) {", cond_text(test.e));
			if (ba.n)
				sb_add(c->out, ba.p);
			emit(c, "} else {");
			if (bb.n)
				sb_add(c->out, bb.p);
			emit(c, "}");
			free(ba.p);
			free(bb.p);
			return CV("0", lt_k(LT_BOT));
		}
		if (rt->k == LT_NONE || !a.e || !b.e || a.t->k == LT_NONE || b.t->k == LT_NONE) {
			/* no usable value: still lower both branches, and a branch's
			   value that is dropped is still evaluated if it may have effects
			   (a host call's result, say, beside NIL) */
			emit(c, "if (%s) {", cond_text(test.e));
			if (ba.n)
				sb_add(c->out, ba.p);
			if (a.e && a.t->k != LT_NONE && a.t->k != LT_BOT && !pure_form(c, thenf, 0)) {
				c->ind++;
				emit(c, "(void)(%s);", a.e);
				c->ind--;
			}
			emit(c, "} else {");
			if (bb.n)
				sb_add(c->out, bb.p);
			if (b.e && b.t->k != LT_NONE && b.t->k != LT_BOT && !pure_form(c, elsef, 0)) {
				c->ind++;
				emit(c, "(void)(%s);", b.e);
				c->ind--;
			}
			emit(c, "}");
			free(ba.p);
			free(bb.p);
			return CV(NULL, lt_k(LT_NONE));
		}
		if (rt->k == LT_NIL)
			rt = lt_k(LT_BOOL);
		if (ba.n == 0 && bb.n == 0 && a.t->k != LT_BOT && b.t->k != LT_BOT && rt->k != LT_MV) {
			/* A bit test can have unsigned C type even though a Lisp boolean is stored as int. */
			const char *pattern = rt->k == LT_BOOL ? "(%s ? (int)(%s) : (int)(%s))" : "(%s ? %s : %s)";
			char *t = fmt(pattern, test.e, conv(c, a, rt, form), conv(c, b, rt, form));
			if (paren_depth(t) <= CTIL_IF_DEPTH)
				return CV(t, rt);
		}
		if ((bb.n && strstr(bb.p, CTIL_FLAT_MARK)) || paren_depth(a.e) > CTIL_IF_DEPTH / 2 ||
		    paren_depth(b.e) > CTIL_IF_DEPTH / 2 || c->ind > CTIL_IF_DEPTH / 2) {
			char *res = newtmp(c, "r"), *done = newtmp(c, CTIL_FLAT_MARK);
			emit(c, "%s %s;", lt_ctype(rt), res);
			emit(c, "if (%s) {", cond_text(test.e));
			if (ba.n)
				sb_add(c->out, ba.p);
			if (a.t->k != LT_BOT)
				emit(c, "\t%s = %s;", res, conv(c, a, rt, form));
			emit(c, "\tgoto %s;", done);
			emit(c, "}");
			if (bb.n) {
				/* the else-branch's statements one level up: no nesting */
				sb_add(c->out, bb.p);
			}
			if (b.t->k != LT_BOT)
				emit(c, "%s = %s;", res, conv(c, b, rt, form));
			emit(c, "%s:;", done);
			free(ba.p);
			free(bb.p);
			return CV(res, rt);
		}
		{
			char *res = newtmp(c, "r");
			emit(c, "%s %s;", lt_ctype(rt), res);
			emit(c, "if (%s) {", cond_text(test.e));
			if (ba.n)
				sb_add(c->out, ba.p);
			if (a.t->k != LT_BOT)
				emit(c, "\t%s = %s;", res, conv(c, a, rt, form));
			emit(c, "} else {");
			if (bb.n)
				sb_add(c->out, bb.p);
			if (b.t->k != LT_BOT)
				emit(c, "\t%s = %s;", res, conv(c, b, rt, form));
			emit(c, "}");
			free(ba.p);
			free(bb.p);
			return CV(res, rt);
		}
	}
}

/* (case key (keys body...) ... [(otherwise body...)]) with integer keys as a
 * C switch: CL's first matching clause wins, so a key seen before is
 * dropped; keys the key's type cannot hold are unreachable */
static int case_lowerable(L form)
{
	L cl;
	for (cl = CDR(CDR(form)); CONSP(cl); cl = CDR(cl)) {
		L keys = car(CAR(cl));
		if (sym_is(keys, NV(OTHERWISE)) || keys == T) {
			if (CDR(cl) != NIL)
				return 0;
			continue;
		}
		if (INTP(keys))
			continue;
		if (!LISTP(keys))
			return 0;
		for (; CONSP(keys); keys = CDR(keys))
			if (!INTP(CAR(keys)))
				return 0;
	}
	return 1;
}

static int key_fits(cv k, iv v)
{
	if (!k.t->sgn)
		return !iv_negp(v) && iv_fits_u64(v) && iv_length(v) <= k.t->bits;
	return iv_fits_i64(v) && iv_length(v) + 1 <= k.t->bits;
}

static cv lw_case(fctx *c, L form, int want)
{
	{
		iv ck;
		if (const_int(c, car(CDR(form)), &ck)) {
			L cl_k;
			for (cl_k = CDR(CDR(form)); CONSP(cl_k); cl_k = CDR(cl_k)) {
				L keys = car(CAR(cl_k)), kp;
				if (sym_is(keys, NV(OTHERWISE)) || keys == T)
					return lw_progn(c, CDR(CAR(cl_k)), want);
				if (INTP(keys))
					keys = list1(keys);
				for (kp = keys; CONSP(kp); kp = CDR(kp))
					if (INTP(CAR(kp)) && iv_eq(INT_IV(CAR(kp)), ck))
						return lw_progn(c, CDR(CAR(cl_k)), want);
			}
			return want ? CV("0", lt_k(LT_NIL)) : CV(NULL, lt_k(LT_NONE));
		}
	}
	cv key = need_int(lw(c, car(CDR(form)), 1), form);
	L cl, seen = NIL;
	if (is_wide(key))
		ctil_error(form, "CASE on a 128-bit key");
	int n = 0, i, has_default = 0;
	sbuf *save = c->out;
	sbuf *bufs;
	cv *vals;
	char **labels;
	lt *rt = NULL;
	char *res = NULL;
	for (cl = CDR(CDR(form)); CONSP(cl); cl = CDR(cl))
		n++;
	bufs = ctil_step_alloc(sizeof(sbuf) * (size_t)(n + 1));
	vals = ctil_step_alloc(sizeof(cv) * (size_t)(n + 1));
	labels = ctil_step_alloc(sizeof(char *) * (size_t)(n + 1));
	memset(bufs, 0, sizeof(sbuf) * (size_t)(n + 1));
	key = materialise(c, key);
	for (i = 0, cl = CDR(CDR(form)); CONSP(cl); cl = CDR(cl), i++) {
		L keys = car(CAR(cl)), k;
		sbuf lb = {0, 0, 0};
		int any = 0;
		if (sym_is(keys, NV(OTHERWISE)) || keys == T) {
			sb_add(&lb, "default:");
			has_default = 1;
			any = 1;
		} else {
			if (INTP(keys))
				keys = list1(keys);
			for (k = keys; CONSP(k); k = CDR(k)) {
				L s2;
				int dup = 0;
				for (s2 = seen; CONSP(s2); s2 = CDR(s2))
					if (iv_eq(INT_IV(CAR(s2)), INT_IV(CAR(k))))
						dup = 1;
				if (dup || !key_fits(key, INT_IV(CAR(k))))
					continue;
				seen = cons(CAR(k), seen);
				sb_printf(&lb, "%scase %s:", any ? " " : "", int_lit(INT_IV(CAR(k))).e);
				any = 1;
			}
		}
		labels[i] = any ? sb_take(&lb) : NULL;
		c->out = &bufs[i];
		c->ind += 2;
		vals[i] = lw_progn(c, CDR(CAR(cl)), want);
		c->ind -= 2;
		c->out = save;
		if (labels[i] && want && vals[i].t && vals[i].t->k != LT_BOT)
			rt = rt ? lt_join(rt, vals[i].t) : vals[i].t;
	}
	if (want && !has_default)
		rt = rt ? lt_join(rt, lt_k(LT_NIL)) : lt_k(LT_NIL);
	if (want && rt)
		rt = lt_clamp(rt);
	if (want && rt && (rt->k == LT_NONE || rt->k == LT_BOT))
		rt = NULL;
	if (want && rt && rt->k == LT_NIL)
		rt = lt_k(LT_BOOL);
	for (i = 0; want && rt && i < n; i++)
		if (labels[i] && vals[i].t && vals[i].t->k != LT_BOT && (!vals[i].e || vals[i].t->k == LT_NONE))
			rt = NULL; /* a clause without a usable value */
	if (want && rt) {
		res = newtmp(c, "r");
		emit(c, "%s %s;", lt_ctype(rt), res);
	}
	emit(c, "switch ((%s)(%s)) {", dom(key.t->sgn), key.e);
	for (i = 0; i < n; i++) {
		if (!labels[i])
			continue;
		emit(c, "%s {", labels[i]);
		sb_add(c->out, bufs[i].p ? bufs[i].p : "");
		if (res && vals[i].t && vals[i].t->k != LT_BOT)
			emit(c, "\t\t%s = %s;", res, conv(c, vals[i], rt, form));
		emit(c, "\t\tbreak;");
		emit(c, "\t}");
	}
	if (!has_default) {
		emit(c, "default:");
		if (res)
			emit(c, "\t%s = %s;", res, rt->k == LT_MV ? conv(c, CV("0", lt_k(LT_NIL)), rt, form) : "0");
		emit(c, "\tbreak;");
	}
	emit(c, "}");
	for (i = 0; i < n; i++)
		free(bufs[i].p);
	if (res)
		return CV(res, rt);
	return CV(NULL, lt_k(LT_NONE));
}

static cv lw_block(fctx *c, L form, int want)
{
	blk bl;
	cv r;
	lt *st;
	sbuf inner = {0, 0, 0}, *save = c->out;
	bl.name = car(CDR(form));
	bl.label = newtmp(c, "B");
	bl.res = newtmp(c, "b");
	bl.key = form;
	bl.want = want;
	bl.mv = c->mv_here;
	bl.defer = 0;
	bl.defer_t = NULL;
	bl.next = c->blks;
	c->blks = &bl;
	c->out = &inner;
	r = lw_progn(c, CDR(CDR(form)), want);
	c->out = save;
	c->blks = bl.next;
	if (!want) {
		sb_add(c->out, inner.p ? inner.p : "");
		emit(c, "%s:;", bl.label);
		free(inner.p);
		return CV(NULL, lt_k(LT_NONE));
	}
	if (r.e && r.t->k != LT_NONE)
		store_join(c, form, NIL, lt_clamp(r.t->k == LT_NIL ? lt_k(LT_NIL) : r.t));
	else if (r.t && r.t->k != LT_BOT)
		store_join(c, form, NIL, lt_k(LT_NONE));
	st = store_get(c, form, NIL);
	if (!st || st->k == LT_NONE || st->k == LT_BOT || st->k == LT_NIL) {
		sb_add(c->out, inner.p ? inner.p : "");
		emit(c, "%s:;", bl.label);
		free(inner.p);
		if (st && st->k == LT_NIL)
			return CV("0", st);
		return CV(NULL, st ? st : lt_k(LT_BOT));
	}
	emit(c, "%s %s;", lt_ctype(st), bl.res);
	sb_add(c->out, inner.p ? inner.p : "");
	if (r.e && r.t->k != LT_BOT)
		emit(c, "%s = %s;", bl.res, conv(c, r, st, form));
	emit(c, "%s:;", bl.label);
	free(inner.p);
	return CV(bl.res, st);
}

static cv lw_return_from(fctx *c, L form)
{
	L name = car(CDR(form));
	blk *b;
	for (b = c->blks; b; b = b->next)
		if (b->name == name)
			break;
	if (!b)
		ctil_error(form, "RETURN-FROM %s outside its block (at run time, blocks are lexical in one function)",
			  SYMBOLP(name) ? SYM_NAME(name) : "?");
	{
		cv v;
		c->mv_ok = b->mv;
		v = lw(c, car(CDR(CDR(form))), b->want);
		if (b->want) {
			lt *st;
			if (b->defer) {
				lt *rt = (v.e && v.t->k != LT_NONE) ? lt_clamp(v.t)
					 : (!v.t || v.t->k != LT_BOT) ? lt_k(LT_NONE) : NULL;
				if (rt)
					b->defer_t = b->defer_t ? lt_join(b->defer_t, rt) : rt;
			} else if (v.e && v.t->k != LT_NONE) {
				store_join(c, b->key, NIL, lt_clamp(v.t));
			} else if (!v.t || v.t->k != LT_BOT) { /* a value not found yet says nothing of the block's type */
				store_join(c, b->key, NIL, lt_k(LT_NONE));
			}
			st = store_get(c, b->key, NIL);
			if (st && st->k != LT_NONE && st->k != LT_BOT && st->k != LT_NIL && v.e && v.t->k != LT_BOT)
				emit(c, "%s = %s;", b->res, conv(c, v, st, form));
		}
		emit(c, "goto %s;", b->label);
	}
	return CV("0", lt_k(LT_BOT));
}

static cv lw_tagbody_body(fctx *c, L forms)
{
	tag *saved = c->tags;
	L p;
	int last_bot = 0; /* the last form never returns (go, return-from) */
	int ntags = 0;
	pf_at at;
	for (p = forms; CONSP(p); p = CDR(p))
		if (!CONSP(CAR(p)))
			ntags++;
	at = pf_tagbody(ntags);
	for (p = forms; CONSP(p); p = CDR(p))
		if (!CONSP(CAR(p))) {
			tag *t = ctil_step_alloc(sizeof *t);
			t->name = CAR(p);
			t->label = newtmp(c, "T");
			t->next = c->tags;
			c->tags = t;
		}
	emit(c, "{");
	c->ind++;
	for (p = forms; CONSP(p); p = CDR(p)) {
		if (CONSP(CAR(p))) {
			cv r = lw(c, CAR(p), 0);
			last_bot = r.t && r.t->k == LT_BOT;
		} else {
			last_bot = 0;
			tag *t;
			for (t = c->tags; t; t = t->next)
				if (eql(t->name, CAR(p)))
					break;
			c->ind--;
			emit(c, "%s:;", t->label);
			c->ind++;
		}
	}
	c->ind--;
	emit(c, "}");
	c->tags = saved;
	pf_leave(at);
	if (last_bot)
		return CV("0", lt_k(LT_BOT)); /* control never leaves through the end */
	return CV("0", lt_k(LT_NIL));
}

static cv lw_tagbody(fctx *c, L form)
{
	return lw_tagbody_body(c, CDR(form));
}

static cv lw_go(fctx *c, L form)
{
	tag *t;
	for (t = c->tags; t; t = t->next)
		if (eql(t->name, car(CDR(form))))
			break;
	if (!t)
		ctil_error(form, "GO to an unknown tag");
	emit(c, "goto %s;", t->label);
	return CV("0", lt_k(LT_BOT));
}

/* Direct trap-free lowering for (dotimes (var count [result]) decl* body*) when
 * VAR is not mutated in BODY and COUNT is a non-wide integer strictly below
 * UINT64_MAX (so var + 1 never overflows or wraps). Falls back to macroexpansion
 * (returns 0) on any unsupported case. */
static int lw_dotimes_direct(fctx *c, L form, int want, cv *out_cv)
{
	L spec = car(CDR(form)), lvar, countf, resf, decls = NIL, types = NIL, body;
	sbuf c_buf = {0, 0, 0}, inner = {0, 0, 0}, *save_out = c->out;
	cv cnt, r;
	iv k;
	int has_k = 0, k_nonneg = 0;
	lt *vt, *st;
	blk bl;
	var *saved_vars, *lv;
	char *nv;
	pf_at at;
	struct pfacts *saved_pf;

	if (!CONSP(spec) || !CONSP(CDR(spec)))
		return 0;
	if (CDR(CDR(spec)) != NIL && (!CONSP(CDR(CDR(spec))) || CDR(CDR(CDR(spec))) != NIL))
		return 0;
	lvar = CAR(spec);
	countf = CAR(CDR(spec));
	resf = CONSP(CDR(CDR(spec))) ? CAR(CDR(CDR(spec))) : NIL;
	if (!SYMBOLP(lvar) || lvar == NIL || (SYM_FLAGS(lvar) & SF_SPECIAL))
		return 0;
	body = parse_body(CDR(CDR(form)), &decls, NULL);
	decl_types(decls, &types);
	if (decl_type_of(types, lvar) != ABSENT)
		return 0;
	/* Conservative mutation/shadowing check capped at recursion depth 128 (2000 - 128 = 1872). */
	if (body_assigns_list(body, lvar, c->fenv, 1872))
		return 0;

	has_k = const_int(c, countf, &k);
	k_nonneg = has_k && !iv_negp(k) && iv_fits_u64(k);

	/* Per CLHS DOTIMES, implicit (block nil ...) surrounds countf as well as body/result.
	 * Defer store_join on bl while countf is lowered speculatively so bailout never leaks. */
	bl.name = NIL;
	bl.label = newtmp(c, "B");
	bl.res = newtmp(c, "b");
	bl.key = form;
	bl.want = want;
	bl.mv = c->mv_here;
	bl.defer = 1;
	bl.defer_t = NULL;
	bl.next = c->blks;
	c->blks = &bl;
	saved_pf = pf_save();

	/* Lower count into a staging buffer so we can bail cleanly if count's type is ineligible. */
	c->out = &c_buf;
	c->ind++;
	cnt = lw(c, countf, 1);
	c->ind--;
	c->out = save_out;
	if (!cnt.t || cnt.t->k != LT_INT || is_wide(cnt) ||
	    (!cnt.t->sgn && cnt.t->bits >= 64 && !(k_nonneg && iv_lo(k) < UINT64_MAX))) {
		pf_restore(saved_pf);
		c->blks = bl.next;
		free(c_buf.p);
		return 0;
	}
	bl.defer = 0;
	if (bl.defer_t)
		store_join(c, form, NIL, bl.defer_t);

	if (k_nonneg)
		vt = lt_int(0, iv_length(k) ? iv_length(k) : 1);
	else if (has_k && iv_negp(k))
		vt = lt_int(0, 1);
	else if (cnt.t->sgn)
		vt = lt_int(0, cnt.t->bits > 1 ? cnt.t->bits - 1 : 1);
	else
		vt = lt_int(0, cnt.t->bits);

	c->out = &inner;

	emit(c, "{");
	c->ind++;
	if (c_buf.p)
		sb_add(c->out, c_buf.p);
	free(c_buf.p);
	nv = newtmp(c, "dn");
	emit(c, "%s %s = (%s)(%s);", lt_ctype(cnt.t), nv, lt_ctype(cnt.t), cnt.e);
	saved_vars = c->vars;
	lv = bind_local(c, lvar, vt, 1, form);
	emit(c, "%s %s = (%s)0u;", lt_ctype(vt), lv->c, lt_ctype(vt));
	if (k_nonneg) {
		lv->has_hi = 1;
		lv->hi_val = iv_lo(k);
	}
	at = pf_loop(k_nonneg ? iv_lo(k) : 0);
	if (cnt.t->sgn) {
		emit(c, "if ((int64_t)%s > 0) {", nv);
		c->ind++;
	}
	emit(c, "for (; (uint64_t)%s < (uint64_t)%s; %s = (%s)(%s + 1u)) {",
	     lv->c, nv, lv->c, lt_ctype(vt), lv->c);
	c->ind++;
	(void)lw_tagbody_body(c, body);
	c->ind--;
	emit(c, "}");
	if (cnt.t->sgn) {
		c->ind--;
		emit(c, "}");
	}
	pf_leave(at);
	/* CL evaluates result with var == max(count, 0), NOT < count: clear has_hi first. */
	lv->has_hi = 0;
	lv->hi_val = 0;
	c->mv_ok = bl.mv;
	r = lw(c, resf, want);
	c->vars = saved_vars;

	c->out = save_out;
	c->blks = bl.next;
	if (!want) {
		sb_add(c->out, inner.p ? inner.p : "");
		c->ind--;
		emit(c, "}");
		emit(c, "%s:;", bl.label);
		free(inner.p);
		*out_cv = CV(NULL, lt_k(LT_NONE));
		return 1;
	}
	if (r.e && r.t->k != LT_NONE)
		store_join(c, form, NIL, lt_clamp(r.t->k == LT_NIL ? lt_k(LT_NIL) : r.t));
	else if (r.t && r.t->k != LT_BOT)
		store_join(c, form, NIL, lt_k(LT_NONE));
	st = store_get(c, form, NIL);
	if (!st || st->k == LT_NONE || st->k == LT_BOT || st->k == LT_NIL) {
		sb_add(c->out, inner.p ? inner.p : "");
		c->ind--;
		emit(c, "}");
		emit(c, "%s:;", bl.label);
		free(inner.p);
		if (st && st->k == LT_NIL)
			*out_cv = CV("0", st);
		else
			*out_cv = CV(NULL, st ? st : lt_k(LT_BOT));
		return 1;
	}
	c->ind--;
	emit(c, "%s %s;", lt_ctype(st), bl.res);
	sb_add(c->out, inner.p ? inner.p : "");
	if (r.e && r.t->k != LT_BOT) {
		c->ind++;
		emit(c, "%s = %s;", bl.res, conv(c, r, st, form));
		c->ind--;
	}
	emit(c, "}");
	emit(c, "%s:;", bl.label);
	free(inner.p);
	*out_cv = CV(bl.res, st);
	return 1;
}

static host_ent *host_tab;
static size_t host_tab_cap;
static L host_tab_sym = ABSENT, host_tab_head = ABSENT;
static int host_tab_rooted;

static void host_tab_mark(void)
{
	size_t i;
	gc_mark(host_tab_sym);
	gc_mark(host_tab_head);
	for (i = 0; i < host_tab_cap; i++)
		if (host_tab[i].sym != ABSENT) {
			gc_mark(host_tab[i].sym);
			gc_mark(host_tab[i].entry);
		}
}

L host_entry(L sym)
{
	L head, h;
	size_t mask, s;
	if (!SYMBOLP(sym))
		return ABSENT;
	if (host_tab_sym == ABSENT) {
		host_tab_sym = sym_in("CORE", "*CTIL-HOSTS*");
		if (host_tab_sym == ABSENT)
			host_tab_sym = sym_in("COMMON-LISP-USER", "*CTIL-HOSTS*");
		if (host_tab_sym == ABSENT)
			return ABSENT;
	}
	if (!(SYM_FLAGS(host_tab_sym) & SF_BOUND))
		return ABSENT;
	head = SYM_VALUE(host_tab_sym);
	if (!CONSP(head))
		return ABSENT;
	if (head != host_tab_head) {
		size_t n = 0, cap = 64, i;
		for (h = head; CONSP(h); h = CDR(h))
			n++;
		while (cap < n * 2 + 16)
			cap *= 2;
		if (cap > host_tab_cap) {
			free(host_tab);
			host_tab = malloc(cap * sizeof *host_tab);
			if (!host_tab) {
				fputs("ctil: out of memory\n", stderr);
				exit(2);
			}
			host_tab_cap = cap;
		}
		for (i = 0; i < host_tab_cap; i++) {
			host_tab[i].sym = ABSENT;
			host_tab[i].entry = ABSENT;
		}
		mask = host_tab_cap - 1;
		for (h = head; CONSP(h); h = CDR(h)) {
			L k = car(CAR(h));
			s = sym_hash_l(k) & mask;
			while (host_tab[s].sym != ABSENT && host_tab[s].sym != k)
				s = (s + 1) & mask;
			if (host_tab[s].sym == ABSENT) {
				host_tab[s].sym = k;
				host_tab[s].entry = CAR(h);
			}
		}
		host_tab_head = head;
		if (!host_tab_rooted) {
			host_tab_rooted = 1;
			gc_root_fn(host_tab_mark);
		}
	}
	mask = host_tab_cap - 1;
	s = sym_hash_l(sym) & mask;
	for (;;) {
		L k = host_tab[s].sym;
		if (k == ABSENT)
			return ABSENT;
		if (k == sym)
			return host_tab[s].entry;
		s = (s + 1) & mask;
	}
}

/* the host functions an engine calls, declared in its C: it runs inside ctil, whose resolutes' headers it has not */
static sbuf engine_hosts;
static void engine_host_decl(const char *cname, L params, L rt, L form)
{
	sbuf b = {0, 0, 0};
	L p;
	sb_printf(&b, "%s %s(", rt == NIL ? "void" : lt_ctype(lt_parse(rt, form)), cname);
	for (p = params; CONSP(p); p = CDR(p))
		sb_printf(&b, "%s%s", p == params ? "" : ", ", lt_ctype(lt_parse(car(CDR(CAR(p))), form)));
	sb_add(&b, params == NIL ? "void);\n" : ");\n");
	if (!engine_hosts.p || !strstr(engine_hosts.p, b.p))
		sb_add(&engine_hosts, b.p);
	free(b.p);
}

/* a host's function (DEFHOST): its C name is <prefix>_host_<name>, its types the declared ones */
static cv lw_host_call(fctx *c, L h, L form)
{
	L params = car(CDR(h)), rt = car(CDR(CDR(h))), p;
	int n, i;
	cv *v = lw_args(c, CDR(form), &n), r;
	const char *name = SYM_NAME(CAR(h)), *cname;
	sbuf b = {0, 0, 0};
	pass_args(c, ABSENT, CDR(form));
	if (n != list_length(params))
		ctil_error(form, "host function %s takes %d arguments", name, list_length(params));
	pf_host();
	cname = mangle(PFX "host_", !strncmp(name, "HOST-", 5) ? make_symbol(name + 5) : CAR(h));
	if (lowering_engine && CDR(CDR(CDR(h))) == NIL)
		engine_host_decl(cname, params, rt, form);
	if (pass_host_call(c, h, form, v, n, &r))
		return r;
	sb_printf(&b, "%s(", cname);
	for (i = 0, p = params; i < n; i++, p = CDR(p)) {
		lt *t = lt_parse(car(CDR(CAR(p))), form);
		if (!t)
			ctil_error(form, "host parameter without a type");
		sb_printf(&b, "%s%s", i ? ", " : "", conv(c, v[i], t, form));
	}
	sb_add(&b, ")");
	if (rt == NIL) {
		emit(c, "%s;", sb_take(&b));
		return CV(NULL, lt_k(LT_NONE));
	}
	return CV(sb_take(&b), lt_parse(rt, form));
}

static cv lw_call(fctx *c, L fsym, L argforms, L form)
{
	L fn;
	L params, p;
	int n, i, np = 0;
	cv *v;
	lt **plt;
	spec *s;
	L decls = NIL, types = NIL;
	if (!(SYM_FLAGS(fsym) & SF_FBOUND) || KIND(SYM_FN(fsym)) != K_FN)
		ctil_error(form, "%s has no runtime definition", SYM_NAME(fsym));
	fn = SYM_FN(fsym);
	if (FN_ENV(fn) != NIL)
		ctil_error(form, "%s is a closure; closures have no runtime representation", SYM_NAME(fsym));
	params = FN_PARAMS(fn);
	/* &optional / &key are resolved here: rebuild the call with all arguments */
	{
		int has_opt = 0;
		for (p = params; CONSP(p); p = CDR(p))
			if (CAR(p) == S_OPTIONAL || CAR(p) == S_KEY || CAR(p) == S_REST || CAR(p) == S_AUX)
				has_opt = 1;
		if (has_opt && memo_get(form, 1) != ABSENT)
			return lw_tail(c, memo_get(form, 1), 1);
		if (has_opt) {
			/* (let* ((g1 a1)...) (let* ((p1 g1) ... (pk default)) (f p1..pk))) */
			L outer = NIL, inner = NIL, callargs = NIL, a = argforms;
			int state = 0; /* 0 req 1 opt 2 key */
			L supplied_keys = NIL;
			for (p = params; CONSP(p); p = CDR(p)) {
				L x = CAR(p), var, init = NIL;
				if (x == S_OPTIONAL) {
					state = 1;
					continue;
				}
				if (x == S_KEY) {
					state = 2;
					supplied_keys = a;
					continue;
				}
				if (x == S_REST || x == S_AUX || x == S_ALLOW_OTHER_KEYS)
					ctil_error(form, "&rest/&aux parameters are not supported at run time (%s)",
						  SYM_NAME(fsym));
				var = CONSP(x) ? CAR(x) : x;
				if (CONSP(var))
					var = car(CDR(var));
				if (CONSP(x))
					init = car(CDR(x));
				if (state == 0) {
					L g = make_symbol("A");
					if (!CONSP(a))
						ctil_error(form, "too few arguments to %s", SYM_NAME(fsym));
					outer = cons(list2(g, CAR(a)), outer);
					inner = cons(list2(var, g), inner);
					a = CDR(a);
				} else if (state == 1) {
					if (CONSP(a)) {
						L g = make_symbol("A");
						outer = cons(list2(g, CAR(a)), outer);
						inner = cons(list2(var, g), inner);
						a = CDR(a);
					} else
						inner = cons(list2(var, init), inner);
				} else {
					L kw = CONSP(x) && CONSP(CAR(x)) ? CAR(CAR(x)) : ABSENT, q, found = ABSENT;
					if (kw == ABSENT) {
						char buf[512];
						snprintf(buf, sizeof buf, ":%s", SYM_NAME(var));
						kw = intern(buf);
					}
					for (q = supplied_keys; CONSP(q) && CONSP(CDR(q)); q = CDR(CDR(q)))
						if (CAR(q) == kw) {
							found = CAR(CDR(q));
							break;
						}
					if (found != ABSENT) {
						L g = make_symbol("A");
						outer = cons(list2(g, found), outer);
						inner = cons(list2(var, g), inner);
					} else
						inner = cons(list2(var, init), inner);
				}
				callargs = cons(var, callargs);
			}
			if (state != 2 && a != NIL)
				ctil_error(form, "too many arguments to %s", SYM_NAME(fsym));
			{
				L call = cons(intern("%CALL-REQUIRED"), cons(fsym, nreverse(callargs)));
				L f2 = list3(intern("LET*"), nreverse(outer),
					     list3(intern("LET*"), nreverse(inner), call));
				OBJ_FILE(f2) = OBJ_FILE(form);
				OBJ_LINE(f2) = OBJ_LINE(form);
				memo_put(form, 1, f2);
				return lw_tail(c, f2, 1);
			}
		}
	}
	v = lw_args(c, argforms, &n);
	pass_args(c, fsym, argforms);
	np = list_length(params);
	if (np != n)
		ctil_error(form, "%s takes %d arguments, got %d", SYM_NAME(fsym), np, n);
	parse_body(FN_BODY(fn), &decls, NULL);
	decl_types(decls, &types);
	plt = ctil_step_alloc(sizeof(lt *) * (size_t)(n ? n : 1));
	{
		/* constant arguments specialise the callee (partial evaluation),
		 * up to CONST_SPECS specialisations per function; a parameter the
		 * callee assigns is not: the constant holds only until the assignment */
		sym_specs *mine = specs_of(fsym, 0);
		int nconst = mine ? mine->nconst : 0;
		int has_const_arg = 0;
		L a2 = argforms;
		for (i = 0, p = params; i < n; i++, p = CDR(p), a2 = CDR(a2)) {
			L dt = decl_type_of(types, CAR(p));
			iv k;
			if (dt != ABSENT)
				plt[i] = lt_parse(dt, form);
			else if (v[i].t && v[i].t->k == LT_BOT && c->sp && c->sp->unknown) {
				/* an argument of a type not found yet: nor is the callee's return */
				return CV("0", lt_k(LT_BOT));
			} else {
				if (!v[i].t || v[i].t->k == LT_NONE || v[i].t->k == LT_BOT)
					ctil_error(form, "argument %d of %s has no runtime value", i + 1, SYM_NAME(fsym));
				plt[i] = lt_storage(lt_clamp(v[i].t->k == LT_NIL ? lt_k(LT_BOOL) : v[i].t));
			}
			if (plt[i] && plt[i]->k == LT_INT && const_int(c, CAR(a2), &k) && iv_fits_i64(k)) {
				has_const_arg = 1;
				if (nconst < 8 && !body_assigns(FN_BODY(fn), CAR(p), FN_FENV(fn)))
					plt[i] = lt_int_const(plt[i]->sgn, plt[i]->bits, k);
			} else if (plt[i] && plt[i]->k == LT_KW && const_kw(c, CAR(a2), &k)) {
				has_const_arg = 1;
				if (nconst < 8 && !body_assigns(FN_BODY(fn), CAR(p), FN_FENV(fn)))
					/* a constant keyword specialises as an integer does: its tests fold */
					plt[i] = lt_kw_const((int)iv_to_i64(k));
			}
		}
		s = get_spec(fsym, fn, plt, n, form);
		if (c->sp)
			pass_cg_call(c->sp, s, has_const_arg);
	}
	if (s->state == 0)
		lower_spec(s);
	if (c->sp && s->state != 2 && s->low < c->sp->low)
		c->sp->low = s->low; /* the caller is in the callee's cycle */
	pf_call(s);
	{
		sbuf b = {0, 0, 0};
		sb_printf(&b, "%s(", s->cname);
		for (i = 0; i < n; i++) {
			if (i)
				sb_add(&b, ", ");
			sb_add(&b, conv(c, v[i], plt[i], form));
		}
		sb_add(&b, ")");
		if (s == c->sp)
			s->ret_used_while_lowering = 1;
		if (s->state != 2 && s->ret->k == LT_BOT) {
			/* recursion: no pass has found this return yet. A later one has it: this
			 * spec's next pass, or the next round of its cycle (lower_spec) */
			if (c->sp)
				c->sp->unknown = 1;
			emit(c, "%s;", sb_take(&b));
			return CV("0", lt_k(LT_BOT));
		}
		if (!s->ret || s->ret->k == LT_NONE || s->ret->k == LT_BOT || s->ret->k == LT_NIL) {
			emit(c, "%s;", sb_take(&b));
			if (s->ret && s->ret->k == LT_NIL)
				return CV("0", s->ret);
			return CV(NULL, lt_k(LT_NONE));
		}
		{
			char *e = sb_take(&b);
			/* calls have effects: evaluate now, keep order */
			char *t = newtmp(c, "c");
			if (!pass_call(c, s, v, plt, n, t, form))
				emit(c, "%s %s = %s;", lt_ctype(s->ret), t, e);
			return CV(t, s->ret);
		}
	}
}

/* ---- floats ------------------------------------------------------------------------ */

/* the name of C's function F for a float of the kind K. mathfn.def has each, and a kit's <math.h> declares those */
enum {
#define MF1(f) MF_##f,
#define MF2(f) MF_##f,
#include "../../ctil/resolute/common/inc/mathfn.def"
#undef MF1
#undef MF2
	MF_COUNT
};
static const char *const mf_name[MF_COUNT][2] = {
#define MF1(f) {#f, #f "f"},
#define MF2(f) {#f, #f "f"},
#include "../../ctil/resolute/common/inc/mathfn.def"
#undef MF1
#undef MF2
};
#define MF(f, k) mf_name[MF_##f][(k) == LT_F32]

static int is_flt(cv v) { return v.t && (v.t->k == LT_F32 || v.t->k == LT_F64); }

static cv to_flt(cv v, int k)
{
	if (v.t->k == k)
		return v;
	/* a 64-bit unsigned integer through ctilrt.h's one rounding (the x87 converts it signed, plus 2^64) */
	if (is_int(v) && !v.t->sgn && v.t->bits == 64)
		return CV(fmt(k == LT_F64 ? PFX "bits_f64(" PFX "f64_from_u64(%s))" : PFX "bits_f32(" PFX "f32_from_u64(%s))",
			      v.e),
			  lt_k(k));
	/* a wide integer (an exact product or sum past 64 bits) through ctilrt.h's flt_from_128: one rounding */
	if (is_wide_t(v.t) && v.t->bits <= 128)
		return CV(fmt(k == LT_F64 ? PFX "bits_f64(" PFX "flt_from_128(%s, %d, 0))"
					  : PFX "bits_f32((uint32_t)" PFX "flt_from_128(%s, %d, 1))",
			      v.e, v.t->sgn ? 1 : 0),
			  lt_k(k));
	return CV(fmt("((%s)(%s))", k == LT_F64 ? "double" : "float", v.e), lt_k(k));
}

/* is the C text S a zero as FLT_LIT writes it, in brackets or not? */
static int flt_zero_p(const char *s)
{
	char *end;
	while (*s == '(')
		s++;
	if (strtod(s, &end) != 0 || end == s)
		return 0;
	end += *end == 'f';
	return end[strspn(end, ")")] == 0;
}

/* (x op y) of floats of kind K, rounded to K once (ctilrt.h's rf32, rf64, dmul and ddiv: the identity but
   on the x87, where a result is held at another precision until it is stored) */
static char *flt_op(int k, char op, const char *x, const char *y)
{
	if (k == LT_F64 && (op == '*' || op == '/'))
		return fmt(PFX "%s(%s, %s)", op == '*' ? "dmul" : "ddiv", x, y);
	/* 0.0 - y is no negation (0.0 - 0.0 is +0.0), but GCC before 17 makes it one where it sees that y is never -0.0, a
	   converted integer or an absolute value, and 0.0 + -y too (GCC PR 126467): not through a function's parameters */
	if ((op == '-' && flt_zero_p(x)) || (op == '+' && (flt_zero_p(x) || flt_zero_p(y))))
		return fmt(PFX "%s%d(%s, %s)", op == '-' ? "zsub" : "zadd", k == LT_F64 ? 64 : 32, x, y);
	return fmt(PFX "rf%d((%s) %c (%s))", k == LT_F64 ? 64 : 32, x, op, y);
}

static cv flt_arith(cv *v, int n, char op, L form)
{
	int k = LT_F32, i;
	for (i = 0; i < n; i++) {
		if (v[i].t->k == LT_F64)
			k = LT_F64;
		else if (!is_flt(v[i]) && !is_int(v[i]))
			ctil_error(form, "number expected");
	}
	if (n == 1 && op == '-')
		return CV(fmt("(-%s)", to_flt(v[0], k).e), lt_k(k));
	if (n == 1 && op == '/')
		return CV(flt_op(k, '/', k == LT_F64 ? "1.0" : "1.0f", to_flt(v[0], k).e), lt_k(k));
	if (n == 1)
		return CV(fmt("(%s)", to_flt(v[0], k).e), lt_k(k));
	{
		char *e = flt_op(k, op, to_flt(v[0], k).e, to_flt(v[1], k).e);
		for (i = 2; i < n; i++)
			e = flt_op(k, op, e, to_flt(v[i], k).e);
		return CV(e, lt_k(k));
	}
}

/* ---- the dispatcher -------------------------------------------------------------- */

static cv lw_prim(fctx *c, L form, int want, int *handled);

static cv lw_one(fctx *c, L form, int want);

/* FORM's value; multiple values only where C->MV_OK asked for them (LW_TAIL), else the first */
cv lw(fctx *c, L form, int want)
{
	int km = c->mv_ok, save_here = c->mv_here;
	cv r;
	c->mv_ok = 0;
	c->mv_here = km;
	r = lw_one(c, form, want);
	c->mv_here = save_here;
	if (!km && r.t && r.t->k == LT_MV)
		r = r.e ? CV(fmt("(%s).v0", r.e), r.t->vs[0]) : CV(NULL, r.t->vs[0]);
	return r;
}

/* FORM in the tail of the form being lowered: its multiple values are that form's */
cv lw_tail(fctx *c, L form, int want)
{
	c->mv_ok = c->mv_here;
	return lw(c, form, want);
}

static cv lw_one(fctx *c, L form, int want)
{
	L save = ctil_cur_form;
	cv r;
	if (OBJ_LINE(form))
		ctil_cur_form = form;
	if (KIND(form) == K_SYM)
		r = lw_symbol(c, form, form);
	else if (KIND(form) == K_INT) {
		r = int_lit(INT_IV(form));
		if (!r.e)
			ctil_error(form, "integer literal exceeds 64 bits outside a modular context");
	} else if (KIND(form) == K_FLT)
		r = CV(flt_lit(FLT_V(form), FLT_DBL(form)), lt_k(FLT_DBL(form) ? LT_F64 : LT_F32));
	else if (KIND(form) != K_CONS) {
		if (!pass_form(c, form, want, &r))
			ctil_error(form, "this object has no runtime representation");
	} else {
		int handled = 0;
		iv k;
		/* an integer expression of constants: its value (even when a step,
		   such as (ash 1 128) in (1- (ash 1 128)), would not fit at run time) */
		if (SYMBOLP(CAR(form)) && CAR(form) != S_LW_IF && const_int(c, form, &k)) {
			r = int_lit(k);
			if (r.e) {
				ctil_cur_form = save;
				return r;
			}
		}
		handled = pass_form(c, form, want, &r);
		if (!handled)
			r = lw_prim(c, form, want, &handled);
		pf_form(form, handled, r.t);
		if (!handled) {
			L op = CAR(form);
			L m = mexpand1(form, c->fenv);
			if (m == form)
				m = cmexpand1(form, c->fenv);
			if (m != form)
				r = lw_tail(c, m, want);
			else if (SYMBOLP(op)) {
				L h = host_entry(op);
				if (h != ABSENT)
					r = lw_host_call(c, h, form);
				else
					r = lw_call(c, op, CDR(form), form);
			} else
				ctil_error(form, "illegal function call at run time");
		}
	}
	ctil_cur_form = save;
	if (!want && r.e && r.t && r.t->k != LT_NONE && r.t->k != LT_BOT) {
		/* a discarded value: emit it only if it may have effects */
		if (!pure_form(c, form, 0))
			emit(c, "(void)(%s);", r.e);
		return CV(NULL, lt_k(LT_NONE));
	}
	return r;
}

static cv lw_int_nary(fctx *c, L form, int op)
{
	int n, i;
	cv *v = lw_args(c, CDR(form), &n);
	cv r;
	for (i = 0; i < n; i++)
		if (is_flt(v[i]))
			return flt_arith(v, n, op == AR_ADD ? '+' : op == AR_SUB ? '-' : '*', form);
	if (n == 0)
		return op == AR_MUL ? CV("1u", lt_int(0, 1)) : CV("0u", lt_int(0, 1));
	if (n == 1) {
		if (op == AR_SUB)
			return arith2(c, AR_SUB, CV("0u", lt_int(0, 1)), v[0], form);
		return need_int(v[0], form);
	}
	r = v[0];
	for (i = 1; i < n; i++) {
		r = arith2(c, op, r, v[i], form);
		if (i + 1 < n && r.t->bits > 64)
			r = materialise(c, r);
	}
	return r;
}

/* (OP X Y) with OP named NAME: X and Y in *X, *Y */
int binop(L f, nview name, L *x, L *y)
{
	if (!CONSP(f) || !sym_is(CAR(f), name) || list_length(CDR(f)) != 2)
		return 0;
	*x = car(CDR(f));
	*y = car(CDR(CDR(f)));
	return 1;
}

/* an array's bound: its constant size, or a VLA's size by name */
char *arr_bound(const lt *t) { return t->ne ? t->ne : fmt("%ld", t->n); }

static cv lw_prim(fctx *c, L form, int want, int *handled)
{
	L op = CAR(form), a = CDR(form);
	const char *n;
	nview nv = NV_NONE;
	*handled = 1;
	if (!SYMBOLP(op)) {
		*handled = 0;
		return CV(NULL, NULL);
	}
	n = SYM_NAME(op);
	nv = SYM_NV(op);
	/* local macros (macrolet) shadow everything below */
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (op == S_QUOTE) {
			L x = car(a);
			if (INTP(x) || KIND(x) == K_FLT)
				return lw(c, x, want);
			if (x == NIL)
				return CV("0", lt_k(LT_NIL));
			if (x == T)
				return CV("1", lt_k(LT_BOOL));
			if (is_keyword(x))
				return lw(c, x, want);
			ctil_error(form, "quoted %s has no runtime representation", print_to_string(x, 1));
		}
		if (NV_EQ(nv, NV(IF)))
			return lw_if(c, form, want);
		if (NV_EQ(nv, NV(PROGN)))
			return lw_progn(c, a, want);
		if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star)))
			return lw_let(c, form, NV_EQ(nv, NV(LET_star)));
		if (NV_EQ(nv, NV(SETQ)))
			return lw_setq(c, form);
		if (NV_EQ(nv, NV(BLOCK)))
			return lw_block(c, form, want);
		if (NV_EQ(nv, NV(RETURN_FROM)))
			return lw_return_from(c, form);
		if (NV_EQ(nv, NV(TAGBODY)))
			return lw_tagbody(c, form);
		if (NV_EQ(nv, NV(GO)))
			return lw_go(c, form);
		if (NV_EQ(nv, NV(LOCALLY)))
			return lw_progn(c, parse_body(a, NULL, NULL), want);
		if (NV_EQ(nv, NV(EVAL_WHEN)))
			return lw_progn(c, CDR(a), want);
		if (NV_EQ(nv, NV(THE))) {
			lt *t = lt_parse(car(a), form);
			if (t && t->k == LT_INT)
				return lw_the_int(c, t, car(CDR(a)));
			return lw_tail(c, car(CDR(a)), want);
		}
		if (NV_EQ(nv, NV(LOAD_TIME_VALUE)))
			return lw(c, eval(car(a), NIL, NIL), want);
		if (NV_EQ(nv, NV(MACROLET))) {
			L saved = c->fenv;
			cv r;
			c->fenv = fenv_add_macrolet(car(a), c->fenv);
			r = lw_progn(c, parse_body(CDR(a), NULL, NULL), want);
			c->fenv = saved;
			return r;
		}
		ctil_error(form, "%s is not supported at run time", n);
	}
	if (SYM_FLAGS(op) & SF_MACRO) {
		if (NV_EQ(nv, NV(DOTIMES)) && SYM_HOME(op) == pkg_cl) {
			cv dcv;
			iv k;
			if (lw_dotimes_direct(c, form, want, &dcv))
				return dcv;
			/* its count is for the TAGBODY of its expansion */
			if (const_int(c, car(CDR(car(CDR(form)))), &k) && !iv_negp(k) && iv_fits_u64(k))
				pf_next_loop(iv_lo(k));
		}
		/* integer CASE becomes a C switch */
		if (NV_EQ(nv, NV(CASE)) && SYM_HOME(op) == pkg_cl && case_lowerable(form))
			return lw_case(c, form, want);
		/* a macro that is also one of our primitives is never expanded: the
		 * primitive table below lists functions only */
		*handled = 0;
		return CV(NULL, NULL);
	}
	if (NV_EQ(nv, NV(plus)))
		return lw_int_nary(c, form, AR_ADD);
	if (NV_EQ(nv, NV(minus)))
		return lw_int_nary(c, form, AR_SUB);
	if (NV_EQ(nv, NV(star)))
		return lw_int_nary(c, form, AR_MUL);
	if (NV_EQ(nv, NV(slash))) {
		int cnt;
		cv *v = lw_args(c, a, &cnt);
		return flt_arith(v, cnt, '/', form);
	}
	if (NV_EQ(nv, NV(1_plus)))
		return lw(c, list3(S_LW_ADD, car(a), mk_int64(1)), want);
	if (NV_EQ(nv, NV(1_minus)))
		return lw(c, list3(S_LW_SUB, car(a), mk_int64(1)), want);
	if (NV_EQ(nv, NV(LOGAND)) || NV_EQ(nv, NV(LOGIOR)) || NV_EQ(nv, NV(LOGXOR))) {
		int cnt, i;
		cv *v;
		char o = n[3] == 'A' ? '&' : n[3] == 'I' ? '|' : '^';
		cv r;
		/* (logand MASK e): e is needed modulo 2^(integer-length MASK) */
		if (o == '&' && list_length(a) == 2) {
			iv m;
			L other = ABSENT;
			if (const_int(c, car(a), &m))
				other = car(CDR(a));
			else if (const_int(c, car(CDR(a)), &m))
				other = car(a);
			if (other != ABSENT && !iv_negp(m) && iv_length(m) <= 64) {
				int len = iv_length(m);
				char *e = lw_mod(c, other, len ? len : 1);
				return CV(fmt("(%s & %s)", e, u_lit(iv_lo(m))), lt_int(0, len));
			}
		}
		v = lw_args(c, a, &cnt);
		if (cnt == 0)
			return o == '&' ? CV("-1", lt_int(1, 1)) : CV("0u", lt_int(0, 1));
		r = need_int(v[0], form);
		for (i = 1; i < cnt; i++)
			r = logop(o, r, v[i], form);
		return r;
	}
	if (NV_EQ(nv, NV(LOGNOT))) {
		cv v = need_int(lw(c, car(a), 1), form);
		if (is_wide(v) || (!v.t->sgn && v.t->bits >= 64)) {
			int w = wcls(v) > 128 ? wcls(v) : 128;
			if (!v.t->sgn && v.t->bits >= w) /* exact when below 2^(w-1) */
				return CV(fmt("%s(%s(%s, %s))", WN(w, PFX "not128"), WN(w, PFX "u2s128"), v.e, where(form)), lt_int(1, w));
			return CV(fmt("%s(%s)", WN(w, PFX "not128"), tow(v, w)), lt_int(1, v.t->sgn ? v.t->bits : v.t->bits + 1));
		}
		if (v.t->sgn)
			return CV(fmt("(~(int64_t)(%s))", v.e), v.t);
		return CV(fmt("((int64_t)~(uint64_t)(%s))", v.e), lt_int(1, v.t->bits + 1));
	}
	if (NV_EQ(nv, NV(ASH))) {
		cv x = need_int(lw(c, car(a), 1), form);
		int k;
		int wx = wcls(x) > 128 ? wcls(x) : 128;
		if (const_small(c, car(CDR(a)), &k) && (is_wide(x) || x.t->bits + k > 64) && k >= 0 && x.t->bits + k > wx) {
			/* the exact result may not fit 128 (a 256- or 512-bit x: its class) bits: checked */
			if (x.t->sgn)
				return CV(fmt("%s(%s, %d, %s)", WN(wx, PFX "shl128s_chk"), tow(x, wx), k, where(form)),
					  lt_int(1, wx));
			return CV(fmt("%s(%s, %d, %d, %s)", WN(wx, PFX "shl128_chk"), tow(x, wx), k, wx, where(form)),
				  lt_int(0, wx));
		}
		if (const_small(c, car(CDR(a)), &k) && (is_wide(x) || (x.t->bits + k > 64 && x.t->bits + k <= 128))) {
			int bits = x.t->bits + k, sg = x.t->sgn;
			char *e;
			if (bits < 1)
				bits = 1;
			e = k >= 0 ? fmt("%s(%s, %d)", WN(wx, PFX "shl128"), tow(x, wx), k)
			    : fmt("%s(%s, %d)", WN(wx, sg ? PFX "sar128" : PFX "shr128"), tow(x, wx), -k);
			if (bits <= 64)
				return CV(sg ? fmt("((int64_t)%s(%s))", LO64(wx), e) : fmt("%s(%s)", LO64(wx), e), lt_int(sg, bits));
			if (ncls(bits) < wx) /* a wider value shifted right into a narrower class */
				e = mcvt(e, wx, ncls(bits));
			return CV(e, lt_int(sg, bits));
		}
		if (is_wide(x)) {
			/* a wide value shifted by a variable count: right shifts are
			 * exact, left shifts checked to stay within its class */
			cv kv = need_int(lw(c, car(CDR(a)), 1), form);
			char *t = newtmp(c, "k");
			x = materialise(c, x);
			emit(c, "int64_t %s = (int64_t)(%s);", t, kv.t->sgn ? cnt64(kv, form) : to_dom(kv, 1, form));
			if (x.t->sgn)
				return CV(fmt("(%s <= 0 ? %s(%s, (uint64_t)-%s) : %s(%s, (uint64_t)%s, %s))", t, WN(wx, PFX "sar128"),
					      x.e, t, WN(wx, PFX "shl128s_chk"), x.e, t, where(form)),
					  lt_int(1, wx));
			return CV(fmt("(%s <= 0 ? %s(%s, (uint64_t)-%s) : %s(%s, (uint64_t)%s, %d, %s))", t, WN(wx, PFX "shr128"),
				      x.e, t, WN(wx, PFX "shl128_chk"), x.e, t, x.t->bits, where(form)),
				  lt_int(x.t->sgn, wx));
		}
		if (const_small(c, car(CDR(a)), &k)) {
			if (k >= 0) {
				int bits = x.t->bits + k;
				if (bits <= 64 || (!x.t->sgn && bits <= 64))
					return CV(fmt("((%s)((uint64_t)(%s) << %d))", dom(x.t->sgn), x.e, k), lt_int(x.t->sgn, bits));
				return CV(fmt("%s((%s)(%s), %d, %s)", x.t->sgn ? PFX "ash_s" : PFX "ash_u", dom(x.t->sgn), x.e, k,
					      where(form)),
					  lt_int(x.t->sgn, 64));
			}
			if (x.t->sgn)
				return CV(fmt(PFX "sar((int64_t)(%s), %d)", x.e, -k), lt_int(1, x.t->bits + k < 1 ? 1 : x.t->bits + k));
			return CV(fmt(PFX "shr((uint64_t)(%s), %d)", x.e, -k), lt_int(0, x.t->bits + k < 1 ? 1 : x.t->bits + k));
		}
		{
			/* a run-time count of known unsigned width b shifts left by at
			 * most 2^b - 1: the result width is bounded */
			cv kv = need_int(lw(c, car(CDR(a)), 1), form);
			char *t;
			if (!kv.t->sgn && kv.t->bits <= 7 && !is_wide(x)) {
				int maxsh = (1 << kv.t->bits) - 1, bits = x.t->bits + maxsh;
				if (bits <= 64 && !x.t->sgn)
					return CV(fmt("((uint64_t)(%s) << (uint64_t)(%s))", x.e, kv.e), lt_int(0, bits));
				if (bits <= 64)
					return CV(fmt("((int64_t)((uint64_t)(int64_t)(%s) << (uint64_t)(%s)))", x.e, kv.e), lt_int(1, bits));
				if (bits <= 128)
					return CV(fmt(PFX "shl128(%s, (uint64_t)(%s))", to128(x), kv.e), lt_int(x.t->sgn, bits));
			}
			/* otherwise the exact result may need up to 128 bits */
			t = newtmp(c, "k");
			x = materialise(c, x);
			emit(c, "int64_t %s = (int64_t)(%s);", t, kv.t->sgn ? cnt64(kv, form) : to_dom(kv, 1, form));
			if (x.t->sgn)
				return CV(fmt("(%s <= 0 ? " PFX "sar128(%s, (uint64_t)-%s) : " PFX "shl128s_chk(%s, (uint64_t)%s, %s))", t,
					      to128(x), t, to128(x), t, where(form)),
					  lt_int(1, 128));
			return CV(fmt("(%s <= 0 ? " PFX "shr128(%s, (uint64_t)-%s) : " PFX "shl128_chk(%s, (uint64_t)%s, 128, %s))", t,
				      to128(x), t, to128(x), t, where(form)),
				  lt_int(x.t->sgn, 128));
		}
		{
			cv kv = need_int(lw(c, car(CDR(a)), 1), form);
			kv.e = cnt64(kv, form);
			return CV(fmt("%s((%s)(%s), (int64_t)(%s), %s)", x.t->sgn ? PFX "ash_s" : PFX "ash_u", dom(x.t->sgn),
				      x.e, kv.e, where(form)),
				  lt_int(x.t->sgn, 64));
		}
	}
	if (NV_EQ(nv, NV(LDB))) {
		int s, p;
		if (const_bytespec(c, car(a), &s, &p) && (p < 0 || s < 0))
			return CV(fmt("(" PFX "trap(\"negative byte specifier\", %s), 0u)", where(form)), lt_int(0, 1));
		if (const_bytespec(c, car(a), &s, &p) && s <= 64) {
			char *e = lw_mod(c, form, s);
			return CV(s < 64 ? fmt("(%s & %s)", e, mask_lit(s)) : e, lt_int(0, s));
		}
		if (const_bytespec(c, car(a), &s, &p) && s <= 512) {
			int w = ncls(s);
			char *e = lw_modw(c, form, s);
			/* a field past 256 bits is a 512-bit value (LT_CLAMP) */
			return CV(s < w ? fmt("%s(%s, %d)", WN(w, PFX "low128"), e, s) : e, lt_int(0, s > 256 ? 512 : s));
		}
		{
			/* (ldb (byte s p) x) with a variable position */
			L bs = mexpand(car(a), c->fenv);
			if (CONSP(bs) && sym_is(CAR(bs), NV(BYTE)) && const_small(c, car(CDR(bs)), &s) && s <= 64) {
				cv pv = need_int(lw(c, car(CDR(CDR(bs))), 1), form);
				cv xv = need_int(lw(c, car(CDR(a)), 1), form);
				pv.e = cnt64(pv, form);
				char *sh = is_wide(xv) ? fmt("%s(%s(%s, (uint64_t)(%s)))", LO64(wcls(xv)),
							     WN(wcls(xv), xv.t->sgn ? PFX "sar128" : PFX "shr128"), xv.e, pv.e)
					   : xv.t->sgn ? fmt("(uint64_t)" PFX "sar((int64_t)(%s), (uint64_t)(%s))", xv.e, pv.e)
						     : fmt(PFX "shr((uint64_t)(%s), (uint64_t)(%s))", xv.e, pv.e);
				return CV(fmt("(%s & %s)", sh, mask_lit(s)), lt_int(0, s));
			}
		}
		{
			/* (ldb (byte s p) x) with a run-time size */
			L bs = mexpand(car(a), c->fenv);
			if (CONSP(bs) && sym_is(CAR(bs), NV(BYTE))) {
				cv sv = need_int(lw(c, car(CDR(bs)), 1), form);
				cv pv, xv;
				sv = materialise(c, sv);
				pv = need_int(lw(c, car(CDR(CDR(bs))), 1), form);
				pv = materialise(c, pv);
				xv = need_int(lw(c, car(CDR(a)), 1), form);
				sv.e = cnt64(sv, form);
				pv.e = cnt64(pv, form);
				if (!xv.t->sgn) {
					int w = wcls(xv);
					char *size = sv.e;
					if (sv.t->sgn || sv.t->bits >= iv_length(iv_from_i64(w)))
						size = fmt("((uint64_t)(%s) > %d ? %d : (uint64_t)(%s))", sv.e, w, w, sv.e);
					if (is_wide(xv))
						return CV(fmt("%s(%s(%s, (uint64_t)(%s)), (unsigned)(%s))",
							      WN(w, PFX "low128"), WN(w, PFX "shr128"), xv.e, pv.e, size),
							  lt_int(0, xv.t->bits));
					return CV(fmt("(" PFX "shr((uint64_t)(%s), (uint64_t)(%s)) & " PFX "mask((unsigned)(%s)))",
						      xv.e, pv.e, size), lt_int(0, xv.t->bits));
				}
				if (is_wide(xv))
					return CV(fmt("%s(%s, (uint64_t)(%s), (uint64_t)(%s), %s)", WN(wcls(xv), PFX "ldb_s128"), xv.e, sv.e,
						      pv.e, where(form)),
						  lt_int(0, wcls(xv)));
				return CV(fmt(PFX "ldb_s((int64_t)(%s), (uint64_t)(%s), (uint64_t)(%s), %s)", xv.e, sv.e, pv.e, where(form)),
					  lt_int(0, 64));
			}
		}
		ctil_error(form, "LDB needs a byte specifier");
	}
	if (NV_EQ(nv, NV(DPB))) {
		int s, p;
		if (const_bytespec(c, car(CDR(a)), &s, &p) && (p < 0 || s < 0))
			return CV(fmt("(" PFX "trap(\"negative byte specifier\", %s), 0u)", where(form)), lt_int(0, 1));
		if (const_bytespec(c, car(CDR(a)), &s, &p) && p + s <= 512) {
			cv x0 = need_int(lw(c, car(CDR(CDR(a))), 1), form);
			if (!x0.t->sgn && (is_wide(x0) || p + s > 64)) {
				int bits = x0.t->bits > p + s ? x0.t->bits : p + s, w;
				if (bits > 256) /* a 512-bit value (LT_CLAMP) */
					bits = 512;
				w = ncls(bits);
				char *nw = s > 64 ? lw_modc(c, car(a), s, w) : mcvt(lw_mod(c, car(a), s), 64, w);
				return CV(fmt("%s(%s, %s, %d, %d)", WN(w, PFX "dpb128"), tow(x0, w), nw, s, p), lt_int(0, bits));
			}
			if (p + s > 64)
				ctil_error(form, "DPB beyond 64 bits into a signed value");
		}
		if (const_bytespec(c, car(CDR(a)), &s, &p) && p + s <= 64) {
			cv x = need_int(lw(c, car(CDR(CDR(a))), 1), form);
			int bits = x.t->sgn ? (sbits(x.t) > p + s + 1 ? sbits(x.t) : p + s + 1)
					    : (x.t->bits > p + s ? x.t->bits : p + s);
			char *nw = lw_mod(c, car(a), s);
			char *m = fmt("(%s << %d)", mask64_lit(s), p);
			char *e = fmt("(((uint64_t)(%s) & ~%s) | ((%s << %d) & %s))", x.e, m, nw, p, m);
			if (x.t->sgn)
				e = fmt("((int64_t)%s)", e);
			return CV(e, lt_int(x.t->sgn, bits));
		}
		{
			/* constant size, run-time position */
			L bs = mexpand(car(CDR(a)), c->fenv);
			if (CONSP(bs) && sym_is(CAR(bs), NV(BYTE)) && const_small(c, car(CDR(bs)), &s) && s <= 64) {
				char *nw = lw_mod(c, car(a), s);
				cv pv, x;
				char *t = newtmp(c, "m");
				emit(c, "uint64_t %s = %s;", t, nw);
				pv = need_int(lw(c, car(CDR(CDR(bs))), 1), form);
				pv = materialise(c, pv);
				x = need_int(lw(c, car(CDR(CDR(a))), 1), form);
				if (is_wide(x) && !x.t->sgn)
					return CV(fmt("%s(%s, %s, %d, (uint64_t)(%s), %s)", WN(wcls(x), PFX "dpb128_var"), x.e, t, s,
						      cnt64(pv, form), where(form)),
						  lt_int(0, wcls(x)));
				if (is_wide(x) || x.t->sgn)
					ctil_error(form, "DPB with a run-time position into a signed value");
				return CV(fmt(PFX "dpb_var((uint64_t)(%s), %s, %d, (uint64_t)(%s), %s)", x.e, t, s, cnt64(pv, form),
					      where(form)),
					  lt_int(0, 64));
			}
		}
		{
			/* run-time size and position, into an unsigned value of at most 64 bits (BZHI's
			 * (dpb 0 (byte (- 32 n) n) dest)): checked to stay within 64 bits */
			L bs = mexpand(car(CDR(a)), c->fenv);
			if (CONSP(bs) && sym_is(CAR(bs), NV(BYTE))) {
				char *nw = lw_mod(c, car(a), 64);
				char *t = newtmp(c, "m");
				cv sv, pv, x;
				emit(c, "uint64_t %s = %s;", t, nw);
				sv = materialise(c, need_int(lw(c, car(CDR(bs)), 1), form));
				pv = materialise(c, need_int(lw(c, car(CDR(CDR(bs))), 1), form));
				x = need_int(lw(c, car(CDR(CDR(a))), 1), form);
				if (!is_wide(x) && !x.t->sgn)
					return CV(fmt(PFX "dpb_vs((uint64_t)(%s), %s, (uint64_t)(%s), (uint64_t)(%s), %s)", x.e, t,
						      cnt64(sv, form), cnt64(pv, form), where(form)),
						  lt_int(0, 64));
			}
		}
		ctil_error(form, "DPB needs a byte specifier of constant size");
	}
	if (NV_EQ(nv, NV(LOGBITP))) {
		int k;
		cv x;
		if (const_small(c, car(a), &k) && k >= 0) {
			x = need_int(lw(c, car(CDR(a)), 1), form);
			if (wcls(x) > 128)
				return CV(k >= wcls(x) ? (x.t->sgn ? fmt(PFX "neg%dp(%s)", wcls(x), x.e) : "0")
						       : fmt("(" PFX "lo64_%d(" PFX "shr%d(%s, %d)) & 1)", wcls(x), wcls(x), x.e, k),
					  lt_k(LT_BOOL));
			if (is_wide(x))
				return CV(k >= 128 ? (x.t->sgn ? fmt(PFX "neg128p(%s)", x.e) : "0") : k >= 64 ? fmt("((%s.hi >> %d) & 1)", x.e, k - 64) : fmt("((%s.lo >> %d) & 1)", x.e, k),
					  lt_k(LT_BOOL));
			if (k >= 64)
				return CV(x.t->sgn ? fmt("((int64_t)(%s) < 0)", x.e) : "0", lt_k(LT_BOOL));
			return CV(fmt("((((uint64_t)(%s)) >> %d) & 1)", x.e, k), lt_k(LT_BOOL));
		}
		{
			cv kv = need_int(lw(c, car(a), 1), form);
			x = need_int(lw(c, car(CDR(a)), 1), form);
			kv.e = cnt64(kv, form);
			if (is_wide(x))
				return CV(fmt("(%s(%s(%s, (uint64_t)(%s))) & 1)", LO64(wcls(x)), WN(wcls(x), x.t->sgn ? PFX "sar128" : PFX "shr128"),
					      x.e, kv.e),
					  lt_k(LT_BOOL));
			return CV(fmt("((%s ? (uint64_t)" PFX "sar((int64_t)(%s), (uint64_t)(%s)) : " PFX "shr((uint64_t)(%s), "
				      "(uint64_t)(%s))) & 1)",
				      x.t->sgn ? "1" : "0", x.e, kv.e, x.e, kv.e),
				  lt_k(LT_BOOL));
		}
	}
	if (NV_EQ(nv, NV(INTEGER_LENGTH))) {
		cv x = need_int(lw(c, car(a), 1), form);
		if (is_wide(x))
			return CV(fmt("%s(%s)", WN(wcls(x), x.t->sgn ? PFX "integer_length_s128" : PFX "integer_length128"), x.e),
				  lt_int(0, wcls(x) == 512 ? 10 : wcls(x) == 256 ? 9 : 8));
		return CV(fmt("%s(%s)", x.t->sgn ? PFX "integer_length_s" : PFX "integer_length_u", x.e), lt_int(0, 7));
	}
	if (NV_EQ(nv, NV(LOGCOUNT))) {
		cv x = need_int(lw(c, car(a), 1), form);
		if (is_wide(x))
			return CV(fmt("%s(%s)", WN(wcls(x), x.t->sgn ? PFX "logcount_s128" : PFX "logcount128"), x.e),
				  lt_int(0, wcls(x) == 512 ? 10 : wcls(x) == 256 ? 9 : 8));
		if (x.t->sgn)
			return CV(fmt(PFX "logcount((int64_t)(%s) < 0 ? ~(uint64_t)(%s) : (uint64_t)(%s))", x.e, x.e, x.e),
				  lt_int(0, 7));
		return CV(fmt(PFX "logcount(%s)", x.e), lt_int(0, 7));
	}
	if (NV_EQ(nv, NV(eq)) || NV_EQ(nv, NV(EQL)) || NV_EQ(nv, NV(EQ))) {
		if (n[0] != '=') {
			cv x = lw(c, car(a), 1), y;
			x = materialise(c, x);
			y = lw(c, car(CDR(a)), 1);
			if ((x.t->k == LT_BOOL || x.t->k == LT_NIL) && (y.t->k == LT_BOOL || y.t->k == LT_NIL))
				return CV(fmt("(!(%s) == !(%s))", x.e, y.e), lt_k(LT_BOOL));
			if (x.t->k == LT_STRUCT && y.t->k == LT_STRUCT)
				return CV(fmt("((void *)(%s) == (void *)(%s))", x.e, y.e), lt_k(LT_BOOL));
			if ((x.t->k == LT_KW && y.t->k == LT_NONE) || (x.t->k == LT_NONE && y.t->k == LT_KW))
				ctil_error(form, "a keyword compared with a value of no run-time type (a keyword or nil has none: a keyword is never nil)");
			if (x.t->k == LT_KW && y.t->k == LT_KW) {
				if (x.t->isconst && y.t->isconst)
					return CV(iv_eq(*x.t->cval, *y.t->cval) ? "1" : "0", lt_k(LT_BOOL));
				return CV(fmt("(%s == %s)", x.e, y.e), lt_k(LT_BOOL));
			}
			if (is_int(x) && is_int(y))
				return CV(cmp2(x, y, "==", form), lt_k(LT_BOOL));
			if (x.t->k == y.t->k && is_flt(x))
				return CV(fmt("(%s == %s)", x.e, y.e), lt_k(LT_BOOL));
			return CV("0", lt_k(LT_BOOL));
		}
		return lw_compare(c, form, "==");
	}
	if (NV_EQ(nv, NV(slash_eq)))
		return lw_compare(c, form, "!=");
	if (NV_EQ(nv, NV(lt)))
		return lw_compare(c, form, "<");
	if (NV_EQ(nv, NV(gt)))
		return lw_compare(c, form, ">");
	if (NV_EQ(nv, NV(lt_eq)))
		return lw_compare(c, form, "<=");
	if (NV_EQ(nv, NV(gt_eq)))
		return lw_compare(c, form, ">=");
	if (NV_EQ(nv, NV(ZEROP)))
		return lw(c, list3(S_LW_NUMEQ, car(a), mk_int64(0)), want);
	if (NV_EQ(nv, NV(PLUSP)))
		return lw(c, list3(S_LW_GT, car(a), mk_int64(0)), want);
	if (NV_EQ(nv, NV(MINUSP)))
		return lw(c, list3(S_LW_LT, car(a), mk_int64(0)), want);
	if (NV_EQ(nv, NV(ODDP)))
		return lw(c, list3(S_LW_LOGBITP, mk_int64(0), car(a)), want);
	if (NV_EQ(nv, NV(EVENP)))
		return lw(c, list2(S_LW_NOT, list3(S_LW_LOGBITP, mk_int64(0), car(a))), want);
	if (NV_EQ(nv, NV(NOT)) || NV_EQ(nv, NV(NULL))) {
		cv x = lw(c, car(a), 1);
		if (x.t->k == LT_BOOL || x.t->k == LT_NIL)
			return CV(fmt("(!(%s))", x.e), lt_k(LT_BOOL));
		return CV("0", lt_k(LT_BOOL)); /* any other value is non-nil */
	}
	if (NV_EQ(nv, NV(MIN)) || NV_EQ(nv, NV(MAX))) {
		int cnt, i;
		cv *v = lw_args(c, a, &cnt);
		cv r = materialise(c, v[0]);
		for (i = 1; i < cnt; i++) {
			cv y = materialise(c, v[i]);
			lt *jt = lt_clamp(lt_join(r.t, y.t));
			char *t = newtmp(c, "t");
			emit(c, "%s %s = %s ? %s : %s;", lt_ctype(jt), t,
			     cmp2(y, r, n[1] == 'I' ? "<" : ">", form), conv(c, y, jt, form), conv(c, r, jt, form));
			r = CV(t, jt);
		}
		return r;
	}
	if (NV_EQ(nv, NV(ABS))) {
		cv x = lw(c, car(a), 1);
		if (x.t->k == LT_F32)
			return CV(fmt("%s(%s)", MF(fabs, LT_F32), x.e), x.t);
		if (x.t->k == LT_F64)
			return CV(fmt("%s(%s)", MF(fabs, LT_F64), x.e), x.t);
		need_int(x, form);
		if (!x.t->sgn)
			return x;
		x = materialise(c, x);
		if (is_wide(x)) {
			int w = wcls(x);
			return CV(fmt("(%s(%s) ? %s(%s, %s) : %s)", WN(w, PFX "neg128p"), x.e, WN(w, PFX "sub128"), wzero(w),
				      x.e, x.e),
				  lt_int(0, x.t->bits));
		}
		return CV(fmt("((int64_t)(%s) < 0 ? (uint64_t)0 - (uint64_t)(%s) : (uint64_t)(%s))", x.e, x.e, x.e),
			  lt_int(0, x.t->bits));
	}
	if (NV_EQ(nv, NV(FLOOR)) || NV_EQ(nv, NV(TRUNCATE)) || NV_EQ(nv, NV(CEILING)) || NV_EQ(nv, NV(MOD)) ||
	    NV_EQ(nv, NV(REM))) {
		cv x = lw(c, car(a), 1), y;
		if (CDR(a) == NIL) {
			if (is_flt(x)) {
				int k = x.t->k;
				const char *f = n[0] == 'F' ? MF(floor, k) : n[0] == 'T' ? MF(trunc, k) : MF(ceil, k);
				return CV(fmt("((int64_t)%s(%s))", f, x.e), lt_int(1, 64));
			}
			return need_int(x, form);
		}
		x = materialise(c, x);
		y = lw(c, car(CDR(a)), 1);
		/* a float operand: the quotient of FLOOR, TRUNCATE or CEILING is the integer rounding of x/y, in the
		 * float type of the contagion (single when no operand is a double); a float MOD or REM is not lowered */
		if ((is_flt(x) || is_flt(y)) && n[0] != 'M' && n[0] != 'R') {
			int k = (!is_flt(x) || x.t->k == LT_F32) && (!is_flt(y) || y.t->k == LT_F32) ? LT_F32 : LT_F64;
			const char *f = n[0] == 'F' ? MF(floor, k) : n[0] == 'T' ? MF(trunc, k) : MF(ceil, k);
			const char *ty = k == LT_F32 ? "float" : "double";
			return CV(fmt("((int64_t)%s((%s)(%s) / (%s)(%s)))", f, ty, x.e, ty, y.e),
				  lt_int(1, 64));
		}
		need_int(x, form);
		need_int(y, form);
		/* a signed quotient of 64-bit operands needs 65 bits (-2^63 / -1 is
		 * 2^63): it is computed in the wide class, as a wider operand's is */
		if (is_wide(x) || is_wide(y) ||
		    ((x.t->sgn || y.t->sgn) && n[0] != 'M' && n[0] != 'R' &&
		     x.t->bits + (!x.t->sgn) >= 64)) {
			int sgn = x.t->sgn || y.t->sgn;
			int kind = n[0] == 'F' ? 0 : n[0] == 'T' ? 1 : n[0] == 'C' ? 2 : n[0] == 'M' ? 3 : 4;
			int bits = (x.t->bits > y.t->bits ? x.t->bits : y.t->bits) + (sgn ? 1 : 0);
			int w = wmax(x, y);
			char *xe = tow(x, w), *ye = tow(y, w);
			if (sgn && !x.t->sgn && x.t->bits >= w)
				xe = fmt("%s(%s, %s)", WN(w, PFX "u2s128"), xe, where(form));
			if (sgn && !y.t->sgn && y.t->bits >= w)
				ye = fmt("%s(%s, %s)", WN(w, PFX "u2s128"), ye, where(form));
			return CV(fmt("%s(%s, %s, %d, %d, %s)", WN(w, PFX "div128"), xe, ye, sgn, kind, where(form)),
				  lt_int(sgn, bits > w ? w : bits));
		}
		{
			iv d;
			int sgn = x.t->sgn || y.t->sgn;
			int bits = x.t->bits + (sgn && !x.t->sgn);
			if (NV_EQ(nv, NV(MOD)) && const_int(c, car(CDR(a)), &d) && iv_sign(d) > 0) {
				int o = 0;
				int rb = iv_length(iv_sub(d, iv_from_i64(1), &o));
				if (!x.t->sgn)
					return CV(fmt(PFX "rem_u((uint64_t)(%s), %s, %s)", x.e, y.e, where(form)), lt_int(0, rb));
				return CV(fmt("((uint64_t)" PFX "mod_s((int64_t)(%s), (int64_t)(%s), %s))", x.e, y.e, where(form)),
					  lt_int(0, rb));
			}
			if (!sgn) {
				if (n[0] == 'M' || n[0] == 'R')
					return CV(fmt(PFX "rem_u(%s, %s, %s)", x.e, y.e, where(form)), lt_int(0, y.t->bits));
				if (n[0] == 'C')
					/* ceiling(x/y) <= x for y >= 1 (y = 0 traps) */
					return CV(fmt("(" PFX "div_u(%s, %s, %s) + (%s %% %s != 0))", x.e, y.e, where(form), x.e,
						      y.e),
						  lt_int(0, x.t->bits));
				return CV(fmt(PFX "div_u(%s, %s, %s)", x.e, y.e, where(form)), lt_int(0, x.t->bits));
			}
			{
				const char *h = n[0] == 'F' ? PFX "floor_s" : n[0] == 'T' ? PFX "trunc_s"
							  : n[0] == 'C'                  ? PFX "ceil_s"
							  : n[0] == 'M'                  ? PFX "mod_s"
											 : PFX "rem_s";
				return CV(fmt("%s(%s, %s, %s)", h, to_dom(x, 1, form), to_dom(y, 1, form), where(form)),
					  lt_int(1, bits + 1 > 64 ? 64 : bits + 1));
			}
		}
	}
	if (NV_EQ(nv, NV(FLOAT))) {
		cv x = lw(c, car(a), 1);
		int k = LT_F32;
		if (CDR(a) != NIL) {
			L proto = car(CDR(a));
			if (KIND(proto) == K_FLT)
				k = FLT_DBL(proto) ? LT_F64 : LT_F32;
			else {
				cv pv = lw(c, proto, 1);
				k = pv.t->k;
			}
		} else if (is_flt(x))
			return x;
		return to_flt(x, k);
	}
	if (NV_EQ(nv, NV(ATAN)) && CDR(a) != NIL) {
		/* (atan y x): C's atan2 */
		cv y = lw(c, car(a), 1), x = lw(c, car(CDR(a)), 1);
		int k = (x.t->k == LT_F64 || y.t->k == LT_F64) ? LT_F64 : LT_F32;
		return CV(fmt("%s(%s, %s)", MF(atan2, k), to_flt(y, k).e, to_flt(x, k).e), lt_k(k));
	}
	if (NV_EQ(nv, NV(EXP)) || NV_EQ(nv, NV(SIN)) || NV_EQ(nv, NV(COS)) || NV_EQ(nv, NV(TAN)) || NV_EQ(nv, NV(ASIN)) ||
	    NV_EQ(nv, NV(ACOS)) || NV_EQ(nv, NV(ATAN))) {
		cv x = lw(c, car(a), 1);
		int k = x.t->k == LT_F64 ? LT_F64 : LT_F32;
		const char *f = NV_EQ(nv, NV(EXP)) ? MF(exp, k) : NV_EQ(nv, NV(SIN)) ? MF(sin, k)
			      : NV_EQ(nv, NV(COS)) ? MF(cos, k) : NV_EQ(nv, NV(TAN)) ? MF(tan, k)
			      : NV_EQ(nv, NV(ASIN)) ? MF(asin, k) : NV_EQ(nv, NV(ACOS)) ? MF(acos, k) : MF(atan, k);
		return CV(fmt("%s(%s)", f, to_flt(x, k).e), lt_k(k));
	}
	if (NV_EQ(nv, NV(LOG))) {
		cv x = lw(c, car(a), 1);
		int k = x.t->k == LT_F64 ? LT_F64 : LT_F32;
		const char *lg = MF(log, k);
		if (CDR(a) == NIL)
			return CV(fmt("%s(%s)", lg, to_flt(x, k).e), lt_k(k));
		{
			L b = car(CDR(a));
			if ((KIND(b) == K_FLT && FLT_V(b) == 2.0) || (INTP(b) && iv_to_i64(INT_IV(b)) == 2))
				return CV(fmt("%s(%s)", MF(log2, k), to_flt(x, k).e), lt_k(k));
			/* base 10: C's log10, as base 2 is its log2; logf(x) / logf(10) is not always log10f(x) */
			if ((KIND(b) == K_FLT && FLT_V(b) == 10.0) || (INTP(b) && iv_to_i64(INT_IV(b)) == 10))
				return CV(fmt("%s(%s)", MF(log10, k), to_flt(x, k).e), lt_k(k));
			{
				cv y = lw(c, b, 1);
				return CV(fmt("(%s(%s) / %s(%s))", lg, to_flt(x, k).e, lg, to_flt(y, k).e), lt_k(k));
			}
		}
	}
	if (NV_EQ(nv, NV(EXPT))) {
		cv x = lw(c, car(a), 1), y = lw(c, car(CDR(a)), 1);
		if (is_flt(x) || is_flt(y)) {
			int k = (x.t->k == LT_F64 || y.t->k == LT_F64) ? LT_F64 : LT_F32;
			return CV(fmt("%s(%s, %s)", MF(pow, k), to_flt(x, k).e, to_flt(y, k).e), lt_k(k));
		}
		ctil_error(form, "EXPT of integers is not lowered (fold it at transpile time)");
	}
	if (NV_EQ(nv, NV(SQRT))) {
		cv x = lw(c, car(a), 1);
		if (x.t->k == LT_F64)
			return CV(fmt(PFX "rf64(%s(%s))", MF(sqrt, LT_F64), x.e), x.t);
		return CV(fmt(PFX "rf32(%s(%s))", MF(sqrt, LT_F32), to_flt(x, LT_F32).e), lt_k(LT_F32));
	}
	if (NV_EQ(nv, NV(pct_FLOAT_BITS))) {
		cv x = lw(c, car(a), 1);
		if (x.t->k == LT_F64)
			return CV(fmt(PFX "f64_bits(%s)", x.e), lt_int(0, 64));
		if (x.t->k == LT_F32)
			return CV(fmt(PFX "f32_bits(%s)", x.e), lt_int(0, 32));
		ctil_error(form, "%%FLOAT-BITS of a non-float");
	}
	if (NV_EQ(nv, NV(pct_BITS_FLOAT))) {
		cv x = need_int(lw(c, car(a), 1), form);
		if (car(CDR(a)) != NIL)
			return CV(fmt(PFX "bits_f64((uint64_t)(%s))", x.e), lt_k(LT_F64));
		return CV(fmt(PFX "bits_f32((uint32_t)(%s))", x.e), lt_k(LT_F32));
	}
	if (NV_EQ(nv, NV(pct_STRUCT_REF)))
		return lw_struct_ref(c, form, 0);
	if (NV_EQ(nv, NV(pct_STRUCT_SET)))
		return lw_struct_ref(c, form, 1);
	if (NV_EQ(nv, NV(AREF)) || NV_EQ(nv, NV(SVREF)) || NV_EQ(nv, NV(ELT)) || NV_EQ(nv, NV(ROW_MAJOR_AREF)))
		return lw_aref(c, form, 0);
	if (NV_EQ(nv, NV(pct_SET_SVREF)))
		return lw_aref(c, form, 1);
	if (NV_EQ(nv, NV(LENGTH)) || NV_EQ(nv, NV(ARRAY_TOTAL_SIZE))) {
		cv x = lw(c, car(a), 1);
		if (NV_EQ(nv, NV(LENGTH)) && x.t->k == LT_STR)
			return CV(fmt("((uint32_t)strlen(%s))", x.e), lt_int(0, 32));
		if (x.t->k != LT_ARRAY)
			ctil_error(form, "LENGTH at run time needs an array");
		if (x.t->ne)
			return CV(fmt("((uint32_t)%s)", x.t->ne), lt_int(0, 32));
		return int_lit(iv_from_i64(x.t->n));
	}
	if (NV_EQ(nv, NV(VALUES))) {
		if (a == NIL)
			return CV("0", lt_k(LT_NIL));
		return lw(c, car(a), want); /* (values x): one value, x's first */
	}
	if (NV_EQ(nv, NV(FUNCALL))) {
		L f = car(a);
		L name = ABSENT;
		if (CONSP(f) && (CAR(f) == S_FUNCTION || CAR(f) == S_QUOTE))
			name = fn_name_sym(car(CDR(f)));
		if (name == ABSENT)
			ctil_error(form, "FUNCALL at run time needs a constant function name");
		if (NV_EQ(SYM_NV(name), NV(setf_AREF)) || NV_EQ(SYM_NV(name), NV(setf_SVREF)) ||
		    NV_EQ(SYM_NV(name), NV(setf_ELT)))
			return lw_aref(c, form, 2);
		{
			L h = host_entry(name);
			L f2 = cons(name, CDR(a));
			OBJ_FILE(f2) = OBJ_FILE(form);
			OBJ_LINE(f2) = OBJ_LINE(form);
			if (h != ABSENT)
				return lw_host_call(c, h, f2);
			return lw_call(c, name, CDR(a), f2);
		}
	}
	if (NV_EQ(nv, NV(pct_CALL_REQUIRED))) {
		/* a call whose &optional/&key arguments are all supplied positionally */
		L fsym = car(a);
		L fn = SYM_FN(fsym), p, req = NIL;
		/* strip lambda-list keywords into a positional list */
		for (p = FN_PARAMS(fn); CONSP(p); p = CDR(p))
			if (CAR(p) != S_OPTIONAL && CAR(p) != S_KEY && CAR(p) != S_ALLOW_OTHER_KEYS) {
				L x = CAR(p);
				L var = CONSP(x) ? CAR(x) : x;
				if (CONSP(var))
					var = car(CDR(var));
				req = cons(var, req);
			}
		req = nreverse(req);
		{
			/* lower via a positional twin of the function */
			L twin_name = getprop_sym(fsym, S_P_POSITIONAL_TWIN);
			if (twin_name == NIL) {
				L clo = obj_clone(fn);
				char buf[600];
				FN_PARAMS(clo) = req;
				snprintf(buf, sizeof buf, "%s/POS", SYM_NAME(fsym));
				twin_name = make_symbol(buf);
				SYM_FN(twin_name) = clo;
				SYM_FLAGS(twin_name) |= SF_FBOUND;
				{
					L pl = SYM_PLIST(fsym);
					SYM_PLIST(fsym) = cons(S_P_POSITIONAL_TWIN, cons(twin_name, pl));
				}
			}
			return lw_call(c, twin_name, CDR(a), form);
		}
	}
	if (NV_EQ(nv, NV(pct_STRUCT_TYPEP))) {
		cv x = lw(c, car(a), 1);
		L ts = car(CDR(a));
		if (CONSP(ts))
			ts = car(CDR(ts));
		return CV(x.t->k == LT_STRUCT && struct_isa(x.t->sname, ts) ? "1" : "0", lt_k(LT_BOOL));
	}
	if (NV_EQ(nv, NV(ERROR)))
		ctil_error(form, "ERROR has no runtime representation (use a host trap)");
	*handled = 0;
	return CV(NULL, NULL);
}

/* ---- specialisations ---------------------------------------------------------------- */

static spec *get_spec(L sym, L fn, lt **plt, int n, L form)
{
	spec *s;
	sym_specs *mine = specs_of(sym, 0);
	int i, k;
	(void)form;
	for (k = 0; mine && k < mine->n; k++) {
		s = mine->v[k];
		if (s->nargs != n)
			continue;
		for (i = 0; i < n; i++)
			if (!lt_same(s->plt[i], plt[i]))
				break;
		if (i == n)
			return s;
	}
	mine = specs_of(sym, 1);
	if (mine->n == mine->cap) {
		int cap = mine->cap ? 2 * mine->cap : 4;
		spec **v = realloc(mine->v, sizeof *v * (size_t)cap);
		if (!v)
			ctil_error(form, "lowering: no memory for %d specs of %s", cap, SYM_NAME(sym));
		mine->v = v;
		mine->cap = cap;
	}
	for (i = 0; i < n; i++)
		if (plt[i]->k == LT_INT && plt[i]->isconst) {
			mine->nconst++;
			break;
		}
	s = ctil_alloc(sizeof *s);
	memset(s, 0, sizeof *s);
	s->sym = sym;
	s->fn = fn;
	s->nargs = n;
	s->plt = ctil_alloc(sizeof(lt *) * (size_t)(n ? n : 1));
	if (n)
		memcpy(s->plt, plt, sizeof(lt *) * (size_t)n);
	s->ret = lt_k(LT_BOT);
	{
		char *name = fmt("%s_%d", mangle("f_", sym), ++spec_counter);
		s->cname = ctil_strdup(name, strlen(name));
	}
	s->id = (uint32_t)spec_counter;
	s->next = specs;
	specs = s;
	mine->v[mine->n++] = s;
	return s;
}

/* lower S's body until its own types settle, with the returns found so far of the specs it calls:
 * 1 when its return is not the one found before */
static int lower_body(spec *s)
{
	int iter;
	lt *before = s->ret;
	L params = FN_PARAMS(s->fn), body;
	L save_pkg = code_pkg;
	const char *save_fn = lowering_fn;
	const ctil_text_mark text = ctil_text_now();
	s->state = 1;
	pass_fn_begin(s);
	code_pkg = FN_PKG(s->fn);
	lowering_fn = SYM_NAME(s->sym);
	{
		sbuf out = {0, 0, 0};
		for (iter = 0; iter < 32; iter++) {
			fctx c;
			sbuf proto = {0, 0, 0};
			out.n = 0;
			if (out.p)
				out.p[0] = 0;
			ctil_text_release(text); /* the pass before */
			pass_fn_pass(s);
			L p;
			int i;
			cv r;
			lt *ret;
			memset(&c, 0, sizeof c);
			c.out = &out;
			c.ind = 1;
			c.sp = s;
			c.fenv = FN_FENV(s->fn);
			s->ret_used_while_lowering = 0;
			s->unknown = 0;
			for (i = 0, p = params; i < s->nargs; i++, p = CDR(p)) {
				lt *pt = s->plt[i];
				int assigned = 0;
				if ((pt->k == LT_INT || pt->k == LT_KW) && pt->isconst) {
					uint32_t e = store_entry(&c, s->fn, CAR(p));
					if (!e) {
						store_seed(&c, s->fn, CAR(p), pt);
						e = store_entry(&c, s->fn, CAR(p));
					}
					if (e && ts_assigned[e]) {
						assigned = 1;
						pt = pt->k == LT_INT ? lt_int(pt->sgn, pt->bits) : lt_k(LT_KW);
					}
				}
				var *v = bind_local(&c, CAR(p), pt, 1, s->fn);
				v->c = param_name(CAR(p), i);
				if (!assigned && (pt->k == LT_INT || pt->k == LT_KW) && pt->isconst) {
					v->has_const = 1;
					v->cval = pt->cval;
				}
			}
			body = parse_body(FN_BODY(s->fn), NULL, NULL);
			c.mv_here = 1; /* a function may return multiple values */
			r = lw_progn(&c, body, 1);
			ret = (r.e && r.t->k != LT_NONE) ? lt_clamp(r.t) : (r.t && r.t->k == LT_BOT ? lt_k(LT_BOT) : lt_k(LT_NONE));
			if (r.t && r.t->k == LT_ARRAY && r.t->local)
				ctil_error(s->fn, "%s returns a local array (MAKE-ARRAY), whose storage ends with the function",
					   SYM_NAME(s->sym));
			if (r.e && r.t->k != LT_NONE && r.t->k != LT_BOT && ret->k != LT_NONE && ret->k != LT_NIL)
				emit(&c, "return %s;", conv(&c, r, ret, s->fn));
			{
				int changed = c.changed || (s->ret_used_while_lowering && !lt_same(ret, s->ret));
				s->iters++;
				s->ret = ret;
				if (changed)
					continue;
				sb_printf(&proto, "static %s %s(", ret->k == LT_NONE || ret->k == LT_BOT || ret->k == LT_NIL ? "void" : lt_ctype(ret),
					  s->cname);
				for (i = 0, p = params; i < s->nargs; i++, p = CDR(p))
					sb_printf(&proto, "%s%s %s", i ? ", " : "", lt_ctype(s->plt[i]), param_name(CAR(p), i));
				if (!s->nargs)
					sb_add(&proto, "void");
				sb_add(&proto, ")");
				free(s->proto);
				free(s->code);
				s->proto = sb_hold(&proto);
				s->code = sb_hold(&out);
				pass_fn_done(s);
				break;
			}
		}
		if (iter == 32)
			free(out.p);
	}
	if (iter == 32)
		ctil_error(s->fn, "types of %s do not settle", SYM_NAME(s->sym));
	s->state = 3;
	code_pkg = save_pkg;
	lowering_fn = save_fn;
	pass_fn_end();
	ctil_text_release(text);
	return !lt_same(before, s->ret);
}

/* Lower S, and with it each spec it reaches that is not done. The return types of the specs of one
 * cycle of calls follow from one another, so none is done before all are: the cycles are the call
 * graph's strongly connected components (R. Tarjan, "Depth-first search and linear graph algorithms",
 * SIAM J. Comput. 1(2), 1972) *(unverified: from memory)*, found as the calls are met. The first spec
 * of a cycle lowers all of it again, in rounds, until no return changes and no spec joins it. */
static void lower_spec(spec *s)
{
	static spec *top; /* the specs not done, the last found first */
	static int found;
	spec *m, *first;
	int round, changed;
	s->index = s->low = ++found;
	s->below = top;
	top = s;
	lower_body(s);
	if (s->low < s->index)
		return; /* in the cycle of a spec found before it */
	if (top != s) {
		for (round = 0;; round++) {
			if (round == 32)
				ctil_error(s->fn, "types of %s do not settle", SYM_NAME(s->sym));
			changed = 0;
			first = top;
			for (m = first; m != s->below; m = m->below)
				changed |= lower_body(m);
			if (!changed && top == first)
				break;
		}
	}
	{
		int multi_scc = (top != s);
		do {
			m = top;
			top = m->below;
			m->state = 2;
			if (multi_scc)
				m->is_recursive = 1;
			if (m->ret->k == LT_BOT)
				m->ret = lt_k(LT_NONE); /* no pass found a value: it never returns */
			pass_spec_done(m);
		} while (m != s);
	}
}

typedef struct {
	L key; /* ABSENT = empty */
	gvar *val;
} gvar_slot;

static gvar_slot *gvar_ht;
static size_t gvar_ht_cap, gvar_ht_n;

static gvar *gvar_ht_find(L sym)
{
	size_t mask, s;
	if (!gvar_ht_cap)
		return NULL;
	mask = gvar_ht_cap - 1;
	s = sym_hash_l(sym) & mask;
	for (;;) {
		L k = gvar_ht[s].key;
		if (k == ABSENT)
			return NULL;
		if (k == sym)
			return gvar_ht[s].val;
		s = (s + 1) & mask;
	}
}

static void gvar_ht_put(L sym, gvar *g)
{
	size_t mask, s;
	if ((gvar_ht_n + 1) * 2 > gvar_ht_cap) {
		size_t ncap = gvar_ht_cap ? gvar_ht_cap * 2 : 256, i;
		gvar_slot *nt = malloc(ncap * sizeof *nt);
		if (!nt) {
			fputs("ctil: out of memory\n", stderr);
			exit(2);
		}
		for (i = 0; i < ncap; i++) {
			nt[i].key = ABSENT;
			nt[i].val = NULL;
		}
		mask = ncap - 1;
		for (i = 0; i < gvar_ht_cap; i++)
			if (gvar_ht[i].key != ABSENT) {
				s = sym_hash_l(gvar_ht[i].key) & mask;
				while (nt[s].key != ABSENT)
					s = (s + 1) & mask;
				nt[s] = gvar_ht[i];
			}
		free(gvar_ht);
		gvar_ht = nt;
		gvar_ht_cap = ncap;
	}
	mask = gvar_ht_cap - 1;
	s = sym_hash_l(sym) & mask;
	while (gvar_ht[s].key != ABSENT && gvar_ht[s].key != sym)
		s = (s + 1) & mask;
	if (gvar_ht[s].key == ABSENT)
		gvar_ht_n++;
	gvar_ht[s].key = sym;
	gvar_ht[s].val = g;
}

gvar *get_gvar(L sym, L form)
{
	gvar *g;
	L ty;
	g = gvar_ht_find(sym);
	if (g)
		return g;
	if (!(SYM_FLAGS(sym) & SF_BOUND))
		ctil_error(form, "global %s has no value", SYM_NAME(sym));
	g = ctil_alloc(sizeof *g);
	g->sym = sym;
	if (!pass_gvar_name(g))
		g->expr = g->cname = mangle("g_", sym);
	ty = getprop_sym(sym, S_P_TYPE);
	g->t = pass_gvar_type(g, ty, form);
	if (!g->t)
		g->t = lt_parse(ty, form);
	if (g->t->k == LT_STRUCT)
		need_struct(g->t->sname);
	if (g->t->k == LT_ARRAY && g->t->elem->k == LT_STRUCT)
		need_struct(g->t->elem->sname);
	g->next = gvars;
	gvars = g;
	{
		const char *name = g->cname, *expr = g->expr;
		g->cname = ctil_strdup(name, strlen(name));
		g->expr = expr == name ? g->cname : ctil_strdup(expr, strlen(expr));
	}
	gvar_ht_put(sym, g);
	return g;
}

typedef struct {
	L key; /* ABSENT = empty */
	sdef *val;
} sdef_slot;

static sdef_slot *sdef_ht;
static size_t sdef_ht_cap, sdef_ht_n;

static sdef *sdef_ht_find(L name)
{
	size_t mask, s;
	if (!sdef_ht_cap)
		return NULL;
	mask = sdef_ht_cap - 1;
	s = sym_hash_l(name) & mask;
	for (;;) {
		L k = sdef_ht[s].key;
		if (k == ABSENT)
			return NULL;
		if (k == name)
			return sdef_ht[s].val;
		s = (s + 1) & mask;
	}
}

static void sdef_ht_put(L name, sdef *d)
{
	size_t mask, s;
	if ((sdef_ht_n + 1) * 2 > sdef_ht_cap) {
		size_t ncap = sdef_ht_cap ? sdef_ht_cap * 2 : 128, i;
		sdef_slot *nt = malloc(ncap * sizeof *nt);
		if (!nt) {
			fputs("ctil: out of memory\n", stderr);
			exit(2);
		}
		for (i = 0; i < ncap; i++) {
			nt[i].key = ABSENT;
			nt[i].val = NULL;
		}
		mask = ncap - 1;
		for (i = 0; i < sdef_ht_cap; i++)
			if (sdef_ht[i].key != ABSENT) {
				s = sym_hash_l(sdef_ht[i].key) & mask;
				while (nt[s].key != ABSENT)
					s = (s + 1) & mask;
				nt[s] = sdef_ht[i];
			}
		free(sdef_ht);
		sdef_ht = nt;
		sdef_ht_cap = ncap;
	}
	mask = sdef_ht_cap - 1;
	s = sym_hash_l(name) & mask;
	while (sdef_ht[s].key != ABSENT && sdef_ht[s].key != name)
		s = (s + 1) & mask;
	if (sdef_ht[s].key == ABSENT)
		sdef_ht_n++;
	sdef_ht[s].key = name;
	sdef_ht[s].val = d;
}

void need_struct(L name)
{
	sdef *d;
	L slots, s;
	int i;
	if (sdef_ht_find(name))
		return;
	d = ctil_alloc(sizeof *d);
	d->name = name;
	d->next = sdefs;
	sdefs = d;
	sdef_ht_put(name, d);
	/* dependencies first: parent and embedded structs */
	if (struct_parent(name) != NIL)
		need_struct(struct_parent(name));
	slots = getprop_sym(name, S_P_STRUCT_OWN_SLOTS);
	for (s = slots; CONSP(s); s = CDR(s)) {
		lt *t = lt_parse(car(CDR(CDR(CAR(s)))), CAR(s));
		if (t && t->k == LT_STRUCT)
			need_struct(t->sname);
		if (t && t->k == LT_ARRAY && t->elem->k == LT_STRUCT)
			need_struct(t->elem->sname);
	}
	{
		sbuf sb = {0, 0, 0};
		sb_printf(&sb, "struct %s {\n", struct_cname(name));
		if (struct_parent(name) != NIL)
			sb_printf(&sb, "\tstruct %s base;\n", struct_cname(struct_parent(name)));
		for (i = 0, s = slots; CONSP(s); s = CDR(s), i++) {
			lt *t = lt_parse(car(CDR(CDR(CAR(s)))), CAR(s));
			char *f = field_cname(name, car(CAR(s)));
			if (!t)
				ctil_error(CAR(s), "slot %s of %s needs a :type for run time", SYM_NAME(car(CAR(s))), SYM_NAME(name));
			if (t->k == LT_STRUCT)
				sb_printf(&sb, "\tstruct %s %s;\n", struct_cname(t->sname), f);
			else if (t->k == LT_ARRAY)
				sb_printf(&sb, "\t%s %s[%ld];\n",
					  t->elem->k == LT_STRUCT ? fmt("struct %s", struct_cname(t->elem->sname)) : lt_ctype(t->elem),
					  f, t->n);
			else
				sb_printf(&sb, "\t%s %s;\n", lt_ctype(t), f);
		}
		if (i == 0 && struct_parent(name) == NIL)
			sb_add(&sb, "\tchar empty_;\n");
		sb_add(&sb, "};\n");
		if (!pass_struct(name, sb.p))
			sb_printf(&structs_out, "%s\n", sb.p);
		free(sb.p);
	}
}

static void emit_struct_init(sbuf *b, L v, L sname, L form)
{
	L slots = struct_slots(sname), parent = struct_parent(sname);
	int np = parent != NIL ? list_length(struct_slots(parent)) : 0, i;
	L s;
	if (KIND(v) != K_STRUCT)
		ctil_error(form, "struct value expected in global initialiser");
	if (b)
		sb_add(b, "{");
	if (parent != NIL) {
		/* the parent's part, from the first np slots: SNAME, not V's type, says the layout */
		emit_struct_init(b, v, parent, form);
		if (b)
			sb_add(b, ", ");
	}
	for (i = 0, s = slots; CONSP(s); s = CDR(s), i++) {
		if (i < np)
			continue;
		if (b && i > np)
			sb_add(b, ", ");
		emit_init(b, STRUCT_SLOTS(v)[i], lt_parse(car(CDR(CDR(CAR(s)))), CAR(s)), form);
	}
	if (b && i == 0 && parent == NIL)
		sb_add(b, "0");
	if (b)
		sb_add(b, "}");
}

void emit_init(sbuf *b, L v, lt *t, L form)
{
	switch (t->k) {
	case LT_KW:
		if (!SYMBOLP(v) || !is_keyword(v))
			ctil_error(form, "keyword expected in initialiser, got %s", print_to_string(v, 1));
		if (b)
			sb_printf(b, "%d", kw_id(v));
		break;
	case LT_INT:
		if (!INTP(v))
			ctil_error(form, "integer expected in initialiser, got %s", print_to_string(v, 1));
		if (wcls_t(t) == 512) {
			if (b) {
				const iv wide = INT_IV(v);
				const uint64_t *w = wide.w;
				sb_printf(b,
					  "{.lo = {.lo = {.lo = %s, .hi = %s}, .hi = {.lo = %s, .hi = %s}}, "
					  ".hi = {.lo = {.lo = %s, .hi = %s}, .hi = {.lo = %s, .hi = %s}}}",
					  u_lit(w[0]), u_lit(w[1]), u_lit(w[2]), u_lit(w[3]),
					  u_lit(w[4]), u_lit(w[5]), u_lit(w[6]), u_lit(w[7]));
			}
		} else if (wcls_t(t) == 256) {
			if (b)
				sb_printf(b,
					  "{.lo = {.lo = %s, .hi = %s}, .hi = {.lo = %s, .hi = %s}}",
					  u_lit(INT_IV(v).w[0]), u_lit(INT_IV(v).w[1]),
					  u_lit(INT_IV(v).w[2]), u_lit(INT_IV(v).w[3]));
		} else if (is_wide_t(t)) {
			if (b)
				sb_printf(b, "{.lo = %s, .hi = %s}", u_lit(INT_IV(v).w[0]), u_lit(INT_IV(v).w[1]));
		} else {
			cv lit = int_lit(INT_IV(v));
			if (!lit.e)
				ctil_error(form, "initial value exceeds 64 bits");
			if (b)
				sb_add(b, lit.e);
		}
		break;
	case LT_BOOL:
		if (b)
			sb_add(b, v == NIL ? "0" : "1");
		break;
	case LT_F32:
	case LT_F64:
		if (KIND(v) != K_FLT && !INTP(v))
			ctil_error(form, "number expected in initialiser, got %s", print_to_string(v, 1));
		if (b)
			sb_add(b, flt_lit(KIND(v) == K_FLT ? FLT_V(v) : iv_to_double(INT_IV(v)), t->k == LT_F64));
		break;
	case LT_STRUCT:
		emit_struct_init(b, v, t->sname, form);
		break;
	case LT_ARRAY: {
		size_t i, n;
		if (!arrp(v) && KIND(v) != K_STR)
			ctil_error(form, "vector expected in array initialiser");
		n = arrp(v) ? arr_n(v) : STR_N(v);
		if ((long)n != t->n)
			ctil_error(form, "array initialiser has %zu elements, type says %ld", n, t->n);
		/* trailing zeros are implicit in C; a boolean's zero is NIL, so an
		   integer 0 in a boolean array is not one to drop (it reads as 1) */
		if (KIND(v) == K_VEC && t->elem->k == LT_INT)
			while (n > 0 && (VEC_P(v)[n - 1] == NIL ||
					 (INTP(VEC_P(v)[n - 1]) && iv_sign(INT_IV(VEC_P(v)[n - 1])) == 0)))
				n--;
		if (KIND(v) == K_PVEC && t->elem->k == LT_INT && PVEC_TYPE(v) != PV_SINGLE && PVEC_TYPE(v) != PV_DOUBLE) {
			if (!PVEC_DIRTY(v))
				n = 0;
			else
				while (n > 0 && pv_zero_at(v, n - 1))
					n--;
		}
		if (!b) {
			if (KIND(v) == K_STR || (KIND(v) == K_PVEC && pv_raw(v, t->elem)))
				break;
			for (i = 0; i < n; i++)
				emit_init(NULL, arr_ref(v, i), t->elem, form);
			break;
		}
		sb_add(b, "{");
		for (i = 0; i < n; i++) {
			if (i)
				sb_add(b, i % 16 ? ", " : ",\n\t");
			if (KIND(v) == K_STR)
				sb_printf(b, "%u", (unsigned char)STR_P(v)[i]);
			/* no object for each element: nothing is collected in here, and a kit's tables have millions */
			else if (KIND(v) == K_PVEC && pv_raw(v, t->elem))
				sb_add(b, t->elem->k == LT_INT ? int_lit(pv_int(v, i)).e : flt_lit(pv_float(v, i), t->elem->k == LT_F64));
			else
				emit_init(b, arr_ref(v, i), t->elem, form);
		}
		if (!n) {
			/* A wide array element is itself an aggregate in C. */
			if (is_wide_t(t->elem))
				emit_init(b, mk_int(iv_from_i64(0)), t->elem, form);
			else
				sb_add(b, "0");
		}
		sb_add(b, "}");
		break;
	}
	default:
		ctil_error(form, "unsupported global initialiser type %s", lt_str(t));
	}
}

/* whether a packed vector V's bytes say what value_zero and leaf_same say of its elements as leaves of
 * type T: an integer type that is not wide, or a float of the same kind. Then two elements are the same leaf
 * when their bytes are, and a zero leaf when its bytes are all zero; else each element is read as a value */
int pv_raw(L v, lt *t)
{
	int ty = PVEC_TYPE(v);
	if (ty == PV_SINGLE)
		return t->k == LT_F32;
	if (ty == PV_DOUBLE)
		return t->k == LT_F64;
	return t->k == LT_INT && !is_wide_t(t);
}

/* element I of vector V (of either kind) is a zero leaf of type T */
int elt_zero(L v, size_t i, lt *t)
{
	if (KIND(v) == K_PVEC && pv_raw(v, t))
		return pv_zero_at(v, i);
	return value_zero(arr_ref(v, i), t);
}

static slayout *slayout_ht;
static size_t slayout_cap, slayout_n;

slayout *get_slayout(L sname)
{
	size_t mask, s;
	if (slayout_cap) {
		mask = slayout_cap - 1;
		s = sym_hash_l(sname) & mask;
		for (;;) {
			L k = slayout_ht[s].sname;
			if (k == ABSENT)
				break;
			if (k == sname)
				return &slayout_ht[s];
			s = (s + 1) & mask;
		}
	}
	if ((slayout_n + 1) * 2 > slayout_cap) {
		size_t ncap = slayout_cap ? slayout_cap * 2 : 128, i;
		slayout *nt = malloc(ncap * sizeof *nt);
		if (!nt) {
			fputs("ctil: out of memory\n", stderr);
			exit(2);
		}
		for (i = 0; i < ncap; i++) {
			nt[i].sname = ABSENT;
			nt[i].slots = NULL;
		}
		mask = ncap - 1;
		for (i = 0; i < slayout_cap; i++)
			if (slayout_ht[i].sname != ABSENT) {
				s = sym_hash_l(slayout_ht[i].sname) & mask;
				while (nt[s].sname != ABSENT)
					s = (s + 1) & mask;
				nt[s] = slayout_ht[i];
			}
		free(slayout_ht);
		slayout_ht = nt;
		slayout_cap = ncap;
	}
	{
		L slots = struct_slots(sname), parent = struct_parent(sname), sl;
		int np = parent != NIL ? list_length(struct_slots(parent)) : 0;
		int nslots = list_length(slots), i;
		slayout_slot *arr = ctil_alloc(sizeof *arr * (size_t)(nslots ? nslots : 1));
		for (i = 0, sl = slots; CONSP(sl); sl = CDR(sl), i++) {
			arr[i].t = lt_parse(car(CDR(CDR(CAR(sl)))), CAR(sl));
			arr[i].fname = i >= np ? field_cname(sname, car(CAR(sl))) : NULL;
		}
		mask = slayout_cap - 1;
		s = sym_hash_l(sname) & mask;
		while (slayout_ht[s].sname != ABSENT)
			s = (s + 1) & mask;
		slayout_ht[s].sname = sname;
		slayout_ht[s].parent = parent;
		slayout_ht[s].np = np;
		slayout_ht[s].nslots = nslots;
		slayout_ht[s].slots = arr;
		slayout_n++;
		return &slayout_ht[s];
	}
}

int value_zero(L v, lt *t)
{
	size_t i;
	switch (t->k) {
	case LT_INT:
		if (IMMP(v))
			return v == CTIL_IMM_BIT;
		return INTP(v) && iv_sign(INT_IV(v)) == 0;
	case LT_BOOL:
		return v == NIL;
	case LT_F32:
	case LT_F64: {
		/* a float leaf writes as 0.0 (or -0.0, which is not zero) */
		double d;
		if (KIND(v) == K_FLT)
			d = FLT_V(v);
		else if (INTP(v))
			d = iv_to_double(INT_IV(v));
		else
			return 0;
		return d == 0.0 && !signbit(d);
	}
	case LT_ARRAY:
		if (arrp(v)) {
			/* one {0} stands for a value only when emit_init writes every leaf as
			   zero, and it takes a vector of exactly the type's length: another
			   length is emit_init's to refuse, so this does not decide it */
			if ((long)arr_n(v) != t->n)
				return 0;
			if (KIND(v) == K_PVEC && pv_raw(v, t->elem)) {
				if (!PVEC_DIRTY(v) || !PVEC_P(v))
					return 1;
				{
					size_t bytes = arr_n(v) * pv_size(PVEC_TYPE(v)), off = 0;
					const unsigned char *base = (const unsigned char *)PVEC_P(v);
					while (off + 8 <= bytes) {
						uint64_t u;
						memcpy(&u, base + off, 8);
						if (u != 0)
							return 0;
						off += 8;
					}
					for (; off < bytes; off++)
						if (base[off] != 0)
							return 0;
					return 1;
				}
			}
			for (i = 0; i < arr_n(v); i++)
				if (!elt_zero(v, i, t->elem))
					return 0;
			return 1;
		}
		if (KIND(v) != K_STR)
			return 0;
		if ((long)STR_N(v) != t->n)
			return 0;
		for (i = 0; i < STR_N(v); i++)
			if (STR_P(v)[i])
				return 0;
		return 1;
	case LT_STRUCT: {
		slayout *ly;
		int i;
		if (KIND(v) != K_STRUCT)
			return 0;
		ly = get_slayout(t->sname);
		for (i = 0; i < ly->nslots; i++)
			if (!value_zero(STRUCT_SLOTS(v)[i], ly->slots[i].t))
				return 0;
		return 1;
	}
	default:
		return 0;
	}
}

/* ---- program ------------------------------------------------------------------------ */

/* validate every global's save-state membership and initialiser: shared by --check and --emit */
void check_globals(void)
{
	gvar *g;
	for (g = gvars; g; g = g->next) {
		(void)pass_in_state(g);
		if (!value_zero(SYM_VALUE(g->sym), g->t))
			emit_init(NULL, SYM_VALUE(g->sym), g->t, g->sym);
	}
}

/* the globals of the description's state (DEFINE-STATE), as <prefix>_state[], ended by a null name, for a
 * resolute's save states; only the end when there is none */
void emit_state(FILE *out)
{
	gvar *g;
	fprintf(out, "const struct ctil_state_var " PFX "state[] = {\n");
	for (g = gvars; g; g = g->next)
		if (pass_in_state(g))
			fprintf(out, "\t{\"%s\", &%s, sizeof %s},\n", g->cname, g->cname, g->cname);
	fprintf(out, "\t{0, 0, 0}\n};\n\n");
}

/* the Lisp objects the program state holds in malloc'd memory, which the collector's stack scan
 * doesn't see: the specialisations' names, closures and type stores (a store's key and variable:
 * the gensyms of macro expansions are often held by nothing else; a gensym collected and its cell
 * reused let another variable's entry match, and its type flow in), the globals, the structs */
static void lower_roots(void)
{
	spec *s;
	uint32_t e;
	gvar *g;
	sdef *d;
	/* lists made while lowering, held by nothing else: a macro of the next function may bring a collection, and a
	 * keyword that KW_TABLE lost would get a second number, unequal to its first */
	gc_mark(kw_table);
	pass_mark();
	for (s = specs; s; s = s->next) {
		gc_mark(s->sym);
		gc_mark(s->fn);
	}
	for (e = 1; e <= ts_n; e++) {
		gc_mark(ts_key[e]);
		gc_mark(ts_var[e]);
	}
	for (g = gvars; g; g = g->next)
		gc_mark(g->sym);
	for (d = sdefs; d; d = d->next)
		gc_mark(d->name);
}

void lower_init(void) { gc_root_fn(lower_roots); }
void lower_note_toplevel(L form) { (void)form; }

/* the entries lower_program lowers: the kit's (CORE::*CTIL-ENTRIES*, define-entry), or engine ENGINE's
 * (CORE::*CTIL-ENGINES*, define-engine-entry), its name in any case */
static L program_entries(const char *engine)
{
	L var, e;
	sbuf known = {0, 0, 0};
	if (!engine)
		return pass_entries();
	var = sym_in("CORE", "*CTIL-ENGINES*");
	if (var != ABSENT && (SYM_FLAGS(var) & SF_BOUND))
		for (e = SYM_VALUE(var); CONSP(e); e = CDR(e)) {
			const char *a, *b;
			if (!CONSP(CAR(e)) || !SYMBOLP(CAR(CAR(e))))
				continue;
			for (a = SYM_NAME(CAR(CAR(e))), b = engine; *a && toupper((unsigned char)*a) == toupper((unsigned char)*b);
			     a++, b++)
				;
			if (!*a && !*b && CDR(CAR(e)) != NIL)
				return CDR(CAR(e));
			sb_printf(&known, "%s%s", known.n ? ", " : "", SYM_NAME(CAR(CAR(e))));
		}
	ctil_error(ABSENT, "--engine %s: no engine of that name has entries (define-engine-entry); the files loaded have %s",
		   engine, known.n ? known.p : "none");
	return NIL;
}

/* after the entries of engine ENGINE (the N symbols SYMS, lowered as SPS, their arguments' types PLTS): the
 * trap of its lowered code and the table of its entries for ctil's evaluator (engine.h, engine.c) */
static void emit_engine(FILE *out, const char *engine, L *syms, L *cnames, spec **sps, lt ***plts, int n)
{
	char up[64], low[64], hex[65];
	int i, k, file;
	const char *path, *base;
	unsigned char *bytes, d[32];
	char c_hex[65];
	int loops;
	size_t nb;
	ctil_sha256 sh;
	for (i = 0; engine[i] && i < 63; i++) {
		if (!isalnum((unsigned char)engine[i]) && engine[i] != '-')
			ctil_error(ABSENT, "--engine %s: an engine's name is letters, digits and '-'", engine);
		up[i] = (char)toupper((unsigned char)engine[i]);
		low[i] = engine[i] == '-' ? '_' : (char)tolower((unsigned char)engine[i]);
	}
	if (engine[i])
		ctil_error(ABSENT, "--engine %s: an engine's name is 63 characters at most", engine);
	up[i] = low[i] = 0;
	file = engine_file(up);
	if (!file)
		ctil_error(ABSENT, "engine %s: no file loaded calls (%%engine '%s), which says where its entries are", up,
			   engine);
	path = ctil_file_name(file);
	base = strrchr(path, '/');
	bytes = ctil_read_whole(path, &nb);
	if (!bytes)
		ctil_error(syms[0], "engine %s: cannot read %s, the file of its entries", up, path);
	ctil_sha_init(&sh);
	ctil_sha_add(&sh, bytes, nb);
	ctil_sha_end(&sh, d);
	ctil_sha_hex(d, hex);
	free(bytes);
	fprintf(out, "/* engine %s: its trap, and its entries as ctil's evaluator calls them (engine.h) */\n", up);
	fprintf(out, "void " PFX "trap(const char *what, const char *where)\n{\n\tctil_engine_trap(\"%s\", what, where);\n}\n\n",
		up);
	for (k = 0; k < n; k++) {
		const lt *r = sps[k]->ret;
		if (r->k != LT_INT || r->bits > 64)
			ctil_error(syms[k], "engine %s: entry %s returns %s; the evaluator takes an integer of 64 bits at most",
				   up, SYM_NAME(syms[k]), lt_str(r));
		if (list_length(FN_PARAMS(SYM_FN(syms[k]))) > CTIL_ENGINE_ARGS)
			ctil_error(syms[k], "engine %s: entry %s takes %d arguments; an engine's entry takes %d at most", up,
				   SYM_NAME(syms[k]), list_length(FN_PARAMS(SYM_FN(syms[k]))), CTIL_ENGINE_ARGS);
		fprintf(out, "static uint64_t ctil_engine_call_%d(const uint64_t *a)\n{\n\t(void)a;\n\t", k);
		fprintf(out, r->sgn ? "return (uint64_t)(int64_t)" PFX "%s(" : "return (uint64_t)" PFX "%s(", STR_P(cnames[k]));
		for (i = 0; i < list_length(FN_PARAMS(SYM_FN(syms[k]))); i++) {
			const lt *t = plts[k][i];
			if (t->k != LT_INT || t->bits > 64)
				ctil_error(syms[k], "engine %s: argument %d of entry %s is %s; the evaluator gives an integer of 64 "
						    "bits at most",
					   up, i + 1, SYM_NAME(syms[k]), lt_str(t));
			fprintf(out, t->sgn ? "%s(%s)ctil_engine_signed(a[%d])" : "%s(%s)a[%d]", i ? ", " : "", lt_ctype(t), i);
		}
		fprintf(out, ");\n}\n\n");
	}
	fprintf(out, "static const struct ctil_engine_entry ctil_engine_entries[] = {\n");
	for (k = 0; k < n; k++) {
		int na = list_length(FN_PARAMS(SYM_FN(syms[k])));
		fprintf(out, "\t{\"%s\", \"%s\", %d, {", SYM_HOME(syms[k]) ? SYM_HOME(syms[k])->name : "", SYM_NAME(syms[k]), na);
		for (i = 0; i < na; i++)
			fprintf(out, "%s%d", i ? ", " : "", plts[k][i]->sgn ? -plts[k][i]->bits : plts[k][i]->bits);
		fprintf(out, "%s}, %d, ctil_engine_call_%d},\n", na ? "" : "0",
			sps[k]->ret->sgn ? -sps[k]->ret->bits : sps[k]->ret->bits, k);
	}
	fprintf(out, "};\n\n");
	loops = pass_engine_loops(out);
	/* the digest of all the C before the line that holds it (%ENGINE-DIGEST), read back from OUT, a temporary file
	 * (lower_program), where the prefix is still one character (PFX) */
	{
		unsigned char buf[4096];
		long at = fflush(out) == 0 ? ftell(out) : -1;
		size_t got, sum = 0;
		ctil_sha_init(&sh);
		if (at > 0 && fseek(out, 0, SEEK_SET) == 0)
			for (; (got = fread(buf, 1, sizeof buf, out)) > 0; sum += got)
				ctil_sha_add(&sh, buf, got);
		if (at <= 0 || sum != (size_t)at || fseek(out, at, SEEK_SET) != 0)
			ctil_error(ABSENT, "engine %s: its C cannot be read back for its digest (%zu bytes of %ld)", up, sum, at);
		ctil_sha_end(&sh, d);
		ctil_sha_hex(d, c_hex);
	}
	fprintf(out, "const struct ctil_engine ctil_engine_%s = {\"%s\", \"%s\", \"%s\", \"%s\", CTIL_ENGINE_BUILD, %d, "
		     "ctil_engine_entries", low, up, base ? base + 1 : path, hex, c_hex, n);
	if (loops)
		fprintf(out, ", ctil_engine_loops, %d", loops);
	fprintf(out, "};\n");
}

static void pfx_flush(FILE *dst, unsigned char *outbuf, size_t *outn)
{
	if (*outn) {
		fwrite(outbuf, 1, *outn, dst);
		*outn = 0;
	}
}

static void pfx_add(FILE *dst, unsigned char *outbuf, size_t *outn, const void *data, size_t n)
{
	const unsigned char *p = data;
	while (n) {
		size_t room = 65536 - *outn;
		size_t take = n < room ? n : room;
		if (take == 0) {
			pfx_flush(dst, outbuf, outn);
			continue;
		}
		memcpy(outbuf + *outn, p, take);
		*outn += take;
		p += take;
		n -= take;
		if (*outn == 65536)
			pfx_flush(dst, outbuf, outn);
	}
}

/* a temporary file that goes with its last close: in TMPDIR where that is set, for tmpfile() takes /tmp alone, which
 * a quota or a small tmpfs may not let hold a kit's C. A folder of its own holds it for a moment: mkdtemp takes no
 * name that is there already, and xcc's library, by which ctil is built too, has it and no mkstemp */
FILE *ctil_tmpfile(void)
{
#ifndef _WIN32
	const char *dir = getenv("TMPDIR");
#ifdef __ANDROID__
	if (!dir || !*dir)
		dir = ".";
#endif
	if (dir && *dir) {
		char folder[4096], path[4096 + 2];
		int n = snprintf(folder, sizeof folder, "%s/ctil-XXXXXX", dir);
		if (n > 0 && (size_t)n < sizeof folder) {
			FILE *f;
			if (!mkdtemp(folder))
				return NULL;
			snprintf(path, sizeof path, "%s/c", folder);
			f = fopen(path, "w+b");
			unlink(path);
			rmdir(folder);
			return f;
		}
	}
#endif
	return tmpfile();
}

void emit_pfx_copy(FILE *src, FILE *dst)
{
	unsigned char buf[65536];
	unsigned char outbuf[65536];
	size_t outn = 0;
	size_t plen = strlen(ctil_prefix);
	size_t got;
	/* a write that failed (a full disk, a quota) leaves a file cut short, and fclose alone does not say so.
	 * Checked before rewind, which clears the error */
	if (fflush(src) != 0 || ferror(src))
		ctil_error(ABSENT, "cannot write a temporary file (full disk or quota; TMPDIR chooses its place)");
	rewind(src);
	while ((got = fread(buf, 1, sizeof buf, src)) > 0) {
		unsigned char *p = buf, *end = buf + got, *hit;
		while ((hit = memchr(p, (unsigned char)PFX[0], (size_t)(end - p))) != NULL) {
			if (hit > p)
				pfx_add(dst, outbuf, &outn, p, (size_t)(hit - p));
			pfx_add(dst, outbuf, &outn, ctil_prefix, plen);
			pfx_add(dst, outbuf, &outn, "_", 1);
			p = hit + 1;
		}
		if (p < end)
			pfx_add(dst, outbuf, &outn, p, (size_t)(end - p));
	}
	pfx_flush(dst, outbuf, &outn);
	if (ferror(src) || fflush(dst) != 0 || ferror(dst))
		ctil_error(ABSENT, "cannot write the emitted C (full disk or quota)");
}

void emit_preamble(FILE *out, const char *resolutes, const char *engine)
{
	fprintf(out, "/* Generated by ctil from the description. Do not edit. */\n");
	fprintf(out, "#define CTIL_PREFIX %s\n#define CTIL_ENV_PREFIX \"", ctil_prefix);
	{
		const char *p;
		for (p = ctil_prefix; *p; p++)
			putc(toupper((unsigned char)*p), out);
	}
	fprintf(out, "_\"\n");
	fprintf(out, "#include <stddef.h>\n#include <stdint.h>\n#include <math.h>\n#include \"ctilrt.h\"\n");
	pass_includes(out);
	if (engine)
		fprintf(out, "#include \"engine.h\"\n");
	{
		char buf[256], *tok;
		snprintf(buf, sizeof buf, "%s", resolutes);
		for (tok = strtok(buf, ","); tok; tok = strtok(NULL, ","))
			fprintf(out, "#include \"%s.h\"\n", tok);
	}
	pass_preamble(out);
	if (engine && engine_hosts.p)
		fputs(engine_hosts.p, out);
}

/* the global G defined, STORAGE its class; what GINIT gets sets a large one to its zeros */
void emit_gvar_def(FILE *out, sbuf *ginit, const gvar *g, const char *storage)
{
	sbuf b = {0, 0, 0};
	char abuf[32];
	const char *apfx = pass_gvar_align(g, abuf, sizeof abuf), *gst = storage;
	if (!g->is_tls && (g->t->k == LT_STRUCT || g->t->k == LT_ARRAY) && pass_zeroed(ginit, g)) {
		if (g->t->k == LT_STRUCT)
			fprintf(out, "%s%sstruct %s %s;\n", apfx, gst, struct_cname(g->t->sname), g->cname);
		else
			fprintf(out, "%s%s%s %s[%ld];\n", apfx, gst,
				g->t->elem->k == LT_STRUCT ? fmt("struct %s", struct_cname(g->t->elem->sname))
							   : lt_ctype(g->t->elem),
				g->cname, g->t->n);
		return;
	}
	if ((g->t->k == LT_STRUCT || g->t->k == LT_ARRAY) && value_zero(SYM_VALUE(g->sym), g->t)) {
		/* one {0}: no compiler asks for more braces around an all-zero aggregate */
		if (g->t->k == LT_STRUCT)
			fprintf(out, "%s%sstruct %s %s = {0};\n", apfx, gst, struct_cname(g->t->sname), g->cname);
		else
			fprintf(out, "%s%s%s %s[%ld] = {0};\n", apfx, gst,
				g->t->elem->k == LT_STRUCT ? fmt("struct %s", struct_cname(g->t->elem->sname))
							   : lt_ctype(g->t->elem),
				g->cname, g->t->n);
		return;
	}
	emit_init(&b, SYM_VALUE(g->sym), g->t, g->sym);
	if (g->t->k == LT_STRUCT)
		fprintf(out, "%s%sstruct %s %s = %s;\n", apfx, gst, struct_cname(g->t->sname), g->cname, b.p);
	else if (g->t->k == LT_ARRAY)
		fprintf(out, "%s%s%s %s[%ld] = %s;\n", apfx, gst,
			g->t->elem->k == LT_STRUCT ? fmt("struct %s", struct_cname(g->t->elem->sname))
						   : lt_ctype(g->t->elem),
			g->cname, g->t->n, b.p);
	else
		fprintf(out, "%s%s%s %s = %s;\n", apfx, gst, lt_ctype(g->t), g->cname, b.p);
	free(b.p);
}

/* the globals that are not in the engine's or valloc's arenas */
static void emit_gvars(FILE *out, sbuf *ginit)
{
	gvar *g;
	for (g = gvars; g; g = g->next)
		if (!g->in_engine_arena && !g->in_valloc && !pass_gvar(out, ginit, g, "static "))
			emit_gvar_def(out, ginit, g, "static ");
	pass_tls(out);
}

#define CTIL_VALLOC_MIN_BYTES 4096u
#define CTIL_VALLOC_ARENA_MAX ((size_t)1024u * 1024u * 1024u)

static int sym_in_spec(L sym, L parts)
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

static size_t lt_approx_bytes(const lt *t)
{
	if (!t)
		return 0;
	switch (t->k) {
	case LT_INT:
		if (t->bits <= 8)
			return 1;
		if (t->bits <= 16)
			return 2;
		if (t->bits <= 32)
			return 4;
		if (t->bits <= 64)
			return 8;
		return (size_t)((t->bits + 7) / 8);
	case LT_BOOL:
	case LT_NIL:
		return 1;
	case LT_F32:
	case LT_KW:
		return 4;
	case LT_F64:
		return 8;
	case LT_STR:
		return sizeof(void *);
	case LT_ARRAY: {
		size_t esz = lt_approx_bytes(t->elem), n = t->n > 0 ? (size_t)t->n : 0;
		if (esz == 0 || n == 0)
			return 0;
		if (n > SIZE_MAX / esz)
			return SIZE_MAX;
		return n * esz;
	}
	case LT_STRUCT: {
		slayout *ly = get_slayout(t->sname);
		size_t sum = 0;
		int i;
		for (i = 0; i < ly->nslots; i++) {
			size_t ssz = lt_approx_bytes(ly->slots[i].t);
			if (ssz > SIZE_MAX - sum)
				return SIZE_MAX;
			sum += ssz;
		}
		return sum;
	}
	default:
		return 0;
	}
}

/* Standalone program globals opted into virtual-memory reservation (core:define-valloc):
 * pack zero- or gzero-initialised aggregate globals outside *CTIL-STATE*, TLS and host vars
 * into <= 1 GiB arena structs allocated lazily at entry via CTIL_N(valloc), keeping static .bss
 * and PE/ELF image span tiny while staying below 2 GiB per struct (x86-64 disp32 / xcc offsets). */
int classify_valloc_globals(sbuf *z_out)
{
	L va = sym_in("CORE", "*CTIL-VALLOC*");
	L vspec = va != ABSENT && (SYM_FLAGS(va) & SF_BOUND) ? SYM_VALUE(va) : NIL;
	gvar *g;
	int narenas = 0;
	size_t cur_bytes = 0;
	unsigned cur_field = 0;
	for (g = gvars; g; g = g->next) {
		size_t sz;
		g->in_valloc = 0;
		g->valloc_arena = 0;
		g->valloc_field = 0;
		if (vspec == NIL || g->is_tls || g->is_host_var)
			continue;
		if (pass_in_state(g))
			continue;
		if (!sym_in_spec(g->sym, vspec))
			continue;
		if (g->t->k != LT_STRUCT && !(g->t->k == LT_ARRAY && g->t->elem->k != LT_ARRAY))
			continue;
		sz = lt_approx_bytes(g->t);
		if (sz < CTIL_VALLOC_MIN_BYTES)
			continue;
		if (!value_zero(SYM_VALUE(g->sym), g->t) && !pass_zeroed(z_out, g))
			continue;
		if (narenas == 0) {
			narenas = 1;
			cur_bytes = 0;
			cur_field = 0;
		} else if (cur_field > 0 && (sz > CTIL_VALLOC_ARENA_MAX - cur_bytes)) {
			narenas++;
			cur_bytes = 0;
			cur_field = 0;
		}
		g->in_valloc = 1;
		g->valloc_arena = narenas - 1;
		g->valloc_field = cur_field++;
		cur_bytes = sz > SIZE_MAX - cur_bytes ? SIZE_MAX : cur_bytes + sz;
	}
	return narenas;
}

void emit_valloc_arena_decls(FILE *out, int narenas, int is_shared)
{
	int a;
	gvar *g;
	if (narenas <= 0)
		return;
	for (a = 0; a < narenas; a++) {
		fprintf(out, "struct ctil_valloc_arena_%d {\n", a);
		for (g = gvars; g; g = g->next) {
			char abuf[32];
			const char *apfx;
			if (!g->in_valloc || g->valloc_arena != a)
				continue;
			apfx = pass_gvar_align(g, abuf, sizeof abuf);
			if (g->t->k == LT_STRUCT)
				fprintf(out, "\t%sstruct %s m_%u;\n", apfx, struct_cname(g->t->sname), g->valloc_field);
			else
				fprintf(out, "\t%s%s m_%u[%ld];\n", apfx,
					g->t->elem->k == LT_STRUCT ? fmt("struct %s", struct_cname(g->t->elem->sname))
								   : lt_ctype(g->t->elem),
					g->valloc_field, g->t->n);
		}
		fprintf(out, "};\n");
		if (is_shared)
			fprintf(out, "extern CTIL_PART_VIS struct ctil_valloc_arena_%d *ctil_va_%d;\n", a, a);
		else
			fprintf(out, "static struct ctil_valloc_arena_%d *ctil_va_%d;\n", a, a);
	}
	for (g = gvars; g; g = g->next)
		if (g->in_valloc)
			fprintf(out, "#define %s (ctil_va_%d->m_%u)\n", g->cname, g->valloc_arena, g->valloc_field);
	fprintf(out, "\n");
}

void emit_valloc_arena_defs(FILE *out, int narenas, int is_part0, sbuf *valloc_ginit)
{
	int a;
	if (narenas <= 0)
		return;
	if (is_part0) {
		for (a = 0; a < narenas; a++)
			fprintf(out, "CTIL_PART_VIS struct ctil_valloc_arena_%d *ctil_va_%d;\n", a, a);
	}
	fprintf(out, "static int ctil_valloc_done;\n"
		     "static void ctil_valloc_init(void)\n{\n"
		     "\tif (ctil_valloc_done)\n\t\treturn;\n"
		     "\tctil_valloc_done = 1;\n");
	for (a = 0; a < narenas; a++)
		fprintf(out, "\tctil_va_%d = (struct ctil_valloc_arena_%d *)CTIL_N(valloc)(sizeof *ctil_va_%d);\n",
			a, a, a);
	if (valloc_ginit->p && valloc_ginit->n > 0)
		fputs(valloc_ginit->p, out);
	free(valloc_ginit->p);
	valloc_ginit->p = NULL;
	valloc_ginit->n = valloc_ginit->cap = 0;
	fprintf(out, "}\n\n");
}

/* Engine globals that belong in a lazy virtual-memory arena (ctil_valloc): zero-initialised or
 * gzero-initialised aggregate globals outside *CTIL-STATE* and TLS. Keeping them out of static
 * .bss avoids upfront commit charges on Windows CreateProcess for unused engines and lets unused
 * pages stay uncommitted until touched. Classify once per engine emission, caching g->in_engine_arena
 * and collecting gzero stores into z_out so gzero_stores() is walked at most once per global. */
static int classify_engine_arena(sbuf *z_out)
{
	gvar *g;
	int any = 0;
	for (g = gvars; g; g = g->next) {
		g->in_engine_arena = 0;
		if (g->is_tls || g->is_host_var || pass_in_state(g))
			continue;
		if (g->t->k != LT_STRUCT && g->t->k != LT_ARRAY)
			continue;
		if (value_zero(SYM_VALUE(g->sym), g->t)) {
			g->in_engine_arena = 1;
			any = 1;
			continue;
		}
		if (pass_zeroed(z_out, g)) {
			g->in_engine_arena = 1;
			any = 1;
		}
	}
	return any;
}

static int emit_engine_gvars_block(FILE *out, sbuf *ginit)
{
	sbuf fields = {0, 0, 0}, defs = {0, 0, 0};
	gvar *g;
	unsigned idx = 0;
	for (g = gvars; g; g = g->next) {
		if (g->in_engine_arena) {
			char abuf[32];
			const char *apfx = pass_gvar_align(g, abuf, sizeof abuf);
			if (g->t->k == LT_STRUCT)
				sb_printf(&fields, "\t%sstruct %s m_%u;\n", apfx, struct_cname(g->t->sname), idx);
			else
				sb_printf(&fields, "\t%s%s m_%u[%ld];\n", apfx,
					  g->t->elem->k == LT_STRUCT ? fmt("struct %s", struct_cname(g->t->elem->sname))
								     : lt_ctype(g->t->elem),
					  idx, g->t->n);
			sb_printf(&defs, "#define %s (ctil_ea->m_%u)\n", g->cname, idx);
			idx++;
		}
	}
	if (idx == 0) {
		free(fields.p);
		free(defs.p);
		fprintf(out, "#define CTIL_EA_BIND\n");
		emit_gvars(out, ginit);
		return 0;
	}
	fprintf(out, "struct ctil_engine_arena {\n%s};\n", fields.p);
	fprintf(out, "static struct ctil_engine_arena *ctil_engine_arena_p;\n");
	fprintf(out, "#define CTIL_EA_BIND struct ctil_engine_arena *const ctil_ea = ctil_engine_arena_p; (void)ctil_ea;\n");
	fputs(defs.p, out);
	free(fields.p);
	free(defs.p);
	emit_gvars(out, ginit);
	fprintf(out, "\nstatic void ctil_engine_arena_init(void)\n{\n"
		     "\tstruct ctil_engine_arena *const ctil_ea = (struct ctil_engine_arena *)ctil_valloc(sizeof *ctil_ea);\n"
		     "\tctil_engine_arena_p = ctil_ea;\n"
		     "\t(void)ctil_ea;\n");
	if (ginit->p) {
		fputs(ginit->p, out);
		free(ginit->p);
		ginit->p = NULL;
		ginit->n = ginit->cap = 0;
	}
	fprintf(out, "}\n");
	return 1;
}

/* the entries' C functions, after the specs they call */
void entry_functions(lowered *p, int arena)
{
	int k, i;
	for (k = 0; k < p->n; k++) {
		const spec *sp = p->sps[k];
		const char *name = STR_P(p->cnames[k]), *abi = pass_entry_abi(p, k);
		int vd = sp->ret->k == LT_NONE || sp->ret->k == LT_NIL;
		sb_printf(&p->wrappers, "%s%s " PFX "%s(", abi, vd ? "void" : lt_ctype(sp->ret), name);
		sb_printf(&p->protos, "%s%s " PFX "%s(", abi, vd ? "void" : lt_ctype(sp->ret), name);
		for (i = 0; i < sp->nargs; i++) {
			sb_printf(&p->wrappers, "%s%s a%d", i ? ", " : "", lt_ctype(p->plts[k][i]), i);
			sb_printf(&p->protos, "%s%s", i ? ", " : "", lt_ctype(p->plts[k][i]));
		}
		sb_printf(&p->protos, "%s);\n", i ? "" : "void");
		sb_printf(&p->wrappers, "%s)\n{\n", i ? "" : "void");
		if (arena)
			sb_add(&p->wrappers, "\tif (!ctil_engine_arena_p)\n\t\tctil_engine_arena_init();\n");
		else if (p->n_valloc_arenas > 0)
			sb_add(&p->wrappers, "\tif (!ctil_valloc_done)\n\t\tctil_valloc_init();\n");
		sb_printf(&p->wrappers, "\t%s%s(", vd ? "" : "return ", sp->cname);
		for (i = 0; i < sp->nargs; i++)
			sb_printf(&p->wrappers, "%sa%d", i ? ", " : "", i);
		sb_add(&p->wrappers, ");\n}\n\n");
	}
}

/* the program P as one C file, into FINAL */
static void emit_program(FILE *final, lowered *p)
{
	int arena = p->engine ? classify_engine_arena(&p->ginit) : 0;
	FILE *out = ctil_tmpfile();
	spec *s;
	if (!out)
		ctil_error(ABSENT, "cannot make a temporary file");
	p->n_valloc_arenas = !p->engine ? classify_valloc_globals(&p->valloc_ginit) : 0;
	entry_functions(p, arena);
	setvbuf(out, NULL, _IOFBF, 262144);
	setvbuf(final, NULL, _IOFBF, 262144);
	emit_preamble(out, p->resolutes, p->engine);
	fputs(structs_out.p ? structs_out.p : "", out);
	/* the entries first: lowered code may take their addresses */
	fputs(p->protos.p ? p->protos.p : "", out);
	for (s = specs; s; s = s->next) {
		if (s->local_inline)
			fprintf(out, "static inline %s%s;\n", s->force_inline ? "CTIL_FORCE_INLINE " : "",
				spec_proto_nostatic(s));
		else
			fprintf(out, "%s%s;\n", pass_spec_attr(s), s->proto);
	}
	fprintf(out, "\n");
	if (p->engine) {
		(void)emit_engine_gvars_block(out, &p->ginit);
	} else {
		emit_valloc_arena_decls(out, p->n_valloc_arenas, 0);
		emit_valloc_arena_defs(out, p->n_valloc_arenas, 0, &p->valloc_ginit);
		emit_gvars(out, &p->ginit);
	}
	pass_constructor(out, &p->ginit);
	fprintf(out, "\n");
	emit_state(out);
	for (s = specs; s; s = s->next) {
		if (s->par)
			fputs(s->par, out);
		if (s->local_inline)
			fprintf(out, "static inline %s%s\n{\n%s%s}\n\n", s->force_inline ? "CTIL_FORCE_INLINE " : "",
				spec_proto_nostatic(s), arena ? "\tCTIL_EA_BIND\n" : "", s->code);
		else
			fprintf(out, "%s%s\n{\n%s%s}\n\n", pass_spec_attr(s), s->proto,
				arena ? "\tCTIL_EA_BIND\n" : "", s->code);
	}
	fputs(p->wrappers.p ? p->wrappers.p : "", out);
	if (p->engine)
		emit_engine(out, p->engine, p->syms, p->cnames, p->sps, p->plts, p->n);
	/* PFX -> "<prefix>_" */
	emit_pfx_copy(out, final);
	fclose(out);
	free(p->wrappers.p);
	free(p->protos.p);
	free(p->ginit.p);
	free(p->valloc_ginit.p);
	lower_release_memos();
	gc_collect();
}

void lower_program(FILE *out, const char *resolutes, const char *engine)
{
	lowered p = {0};
	const ctil_text_mark text = ctil_text_now();
	L entries, e;
	size_t i;
	int k = 0;
	lower_syms_init();
	host_tab_sym = ABSENT;
	host_tab_head = ABSENT;
	for (i = 0; i < slayout_cap; i++) {
		slayout_ht[i].sname = ABSENT;
		slayout_ht[i].slots = NULL;
	}
	slayout_n = 0;
	lowering_engine = p.engine = engine;
	free(engine_hosts.p);
	memset(&engine_hosts, 0, sizeof engine_hosts);
	p.resolutes = resolutes;
	entries = program_entries(engine);
	p.n = list_length(entries);
	p.syms = ctil_alloc(sizeof(L) * (size_t)(p.n + 1));
	p.cnames = ctil_alloc(sizeof(L) * (size_t)(p.n + 1));
	p.sps = ctil_alloc(sizeof(spec *) * (size_t)(p.n + 1));
	p.plts = ctil_alloc(sizeof(lt **) * (size_t)(p.n + 1));
	pass_program_begin();
	for (e = entries; CONSP(e); e = CDR(e), k++) {
		L sym = car(CAR(e)), a, decls = NIL, types = NIL;
		L fn;
		int n, j;
		lt **plt;
		if (!(SYM_FLAGS(sym) & SF_FBOUND) || KIND(SYM_FN(sym)) != K_FN)
			ctil_error(sym, "entry %s is not a function", SYM_NAME(sym));
		fn = SYM_FN(sym);
		n = list_length(FN_PARAMS(fn));
		if (n < 0)
			ctil_error(fn, "entry with a non-simple lambda list");
		parse_body(FN_BODY(fn), &decls, NULL);
		decl_types(decls, &types);
		plt = ctil_step_alloc(sizeof(lt *) * (size_t)(n ? n : 1));
		for (j = 0, a = FN_PARAMS(fn); j < n; j++, a = CDR(a)) {
			L dt = decl_type_of(types, CAR(a));
			if (dt == ABSENT)
				ctil_error(fn, "entry parameter %s needs a declared type", SYM_NAME(CAR(a)));
			plt[j] = lt_parse(dt, fn);
		}
		p.syms[k] = sym;
		p.cnames[k] = cdr(CAR(e));
		p.sps[k] = get_spec(sym, fn, plt, n, fn);
		p.plts[k] = p.sps[k]->plt;
		if (p.sps[k]->state == 0)
			lower_spec(p.sps[k]);
	}
	ts_release();
	lower_release_memos();
	gc_collect();
	ctil_memory_note("it is lowered");
	if (!pass_program(out, &p)) {
		if (out)
			emit_program(out, &p);
		else {
			lower_release_memos();
			gc_collect();
		}
	} else {
		lower_release_memos();
		gc_collect();
	}
	ctil_text_release(text);
}
