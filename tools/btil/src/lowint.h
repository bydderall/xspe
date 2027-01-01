/* lowint.h - the lowering's own types and functions, for lower.c and its passes (pass.h)
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef CTIL_LOWINT_H
#define CTIL_LOWINT_H

#include "lower.h"

#include <string.h>

/* The C prefix (--prefix, default "kit"): every name the generated C shares
 * with the resolutes (the ctilrt.h helpers and types, host functions,
 * entries) starts with "<prefix>_". The lowering writes PFX for it, and
 * lower_program replaces each PFX byte as it writes the file. */
#define PFX "\001"
struct ts_store {
	uint32_t spec[CTIL_MAX_TYPE_ENTRIES];    /* the specialisation's id */
	L key[CTIL_MAX_TYPE_ENTRIES];            /* the binding form */
	L var[CTIL_MAX_TYPE_ENTRIES];            /* the variable (NIL: the form's own value) */
	lt *t[CTIL_MAX_TYPE_ENTRIES];
	int lastit[CTIL_MAX_TYPE_ENTRIES];       /* the spec's pass of the last growth (one a pass counts) */
	unsigned char nchg[CTIL_MAX_TYPE_ENTRIES]; /* passes in which the type grew, at most 255:
						    * widen after a few (loop counters) */
	unsigned char frozen[CTIL_MAX_TYPE_ENTRIES];   /* widened: later growth is checked at the assignment */
	unsigned char assigned[CTIL_MAX_TYPE_ENTRIES]; /* the variable is assigned (no constant propagation) */
};
#define ts_t (ts_st->t)
typedef struct spec {
	L sym;     /* function name symbol */
	L fn;      /* closure */
	int nargs;
	lt **plt;  /* parameter types */
	lt *ret;
	char *cname;
	int state; /* 0 new, 1 lowering its body, 2 done, 3 lowered, in a cycle of calls still open */
	int ret_used_while_lowering; /* this pass used the spec's own return */
	int unknown;    /* this pass used a return that no pass has found yet */
	int iters;      /* passes of lower_body done */
	int index, low; /* the order of discovery, and the least it reaches by calls (Tarjan) */
	struct spec *below; /* the stack of specs not done */
	uint32_t id;    /* from 1: its entries' owner in the type store */
	char *code;
	char *proto;
	int pgtab;      /* its DEFINE-PAGED cache is used (1, lw_call) and declared (2, pg_table) */
	char *par;      /* the functions its independent loops' workers run (lw_independent), before it */
	struct pfacts *facts; /* what its body does, counted as it was lowered (pf_..., lw_independent) */
	int has_text_host;    /* directly calls text/diagnostic output hosts (*CTIL-TEXT-HOSTS* / format) */
	int sec_cls;          /* solver section placement: 0 default (.text), 1 hot (.stext), -1 cold */
	uint32_t *cg_callees; /* dense 1-based spec->id targets called in this spec's final body */
	uint8_t *cg_flags;    /* bitmask of CG_IN_LOOP, CG_CONST_ARG, CG_LOOP_CONST */
	uint32_t cg_n, cg_cap;
	uint8_t is_recursive; /* 1 if self-recursive or in a Tarjan SCC of size > 1 */
	uint8_t inline_part;  /* 1 if emitted as static inline in <stem>_shared.h (--emit-parts > 1) */
	uint8_t local_part;   /* 1 if partition-local static in its own part (--emit-parts > 1, non-stable) */
	uint8_t local_inline; /* 1 if partition-local static inline in its own part or single-TU kit */
	uint8_t force_inline; /* 1 if loop-called pure const-arg helper gets CTIL_FORCE_INLINE */
	struct spec *next;
} spec;

enum { CG_IN_LOOP = 1u, CG_CONST_ARG = 2u, CG_LOOP_CONST = 4u };

static inline const char *spec_proto_nostatic(const spec *s)
{
	return !strncmp(s->proto, "static ", 7) ? s->proto + 7 : s->proto;
}
typedef struct gvar {
	L sym;
	char *cname;
	char *expr;
	lt *t;
	int is_tls;
	int is_host_var;
	int is_volatile;
	int8_t in_engine_arena;
	int8_t in_valloc;
	int valloc_arena;
	unsigned valloc_field;
	const char *host_cname;
	struct gvar *next;
} gvar;
/* each function's specs, beside the list above: GET-SPEC's lookup and LW-CALL's count of a function's
 * constant specialisations read that function's specs alone, not the whole list at every call site
 * (which made lowering O(call sites x specs): two thirds of the time on 15 680x0 models) */
typedef struct {
	L sym;
	spec **v; /* its specs, in the order they were made */
	int n, cap;
	int nconst; /* those with a constant integer parameter (lw_call's limit of 8) */
} sym_specs;
/* ---- function context ----------------------------------------------------------- */

typedef struct var {
	L sym;
	char *c;
	lt *t;
	int declared;
	int has_const; /* bound to a constant and never assigned */
	const iv *cval; /* the constant when HAS_CONST */
	uint8_t memo_arr; /* 1 when bound to a classified pure-function memo array */
	uint8_t has_hi; /* 1 inside a constant-count DOTIMES body: 0 <= var < hi_val */
	uint64_t hi_val; /* strict exclusive upper bound when HAS_HI */
	const char *ep_name; /* epoch counter C name if bound to a global/store array */
	L key; /* binding form, for the type store */
	struct var *next;
} var;
typedef struct blk {
	L name;
	char *label;
	char *res;
	L key;
	int want;
	int mv; /* its value may be multiple values */
	int defer; /* defer store_join into defer_t during speculative countf lowering */
	lt *defer_t;
	struct blk *next;
} blk;
typedef struct tag {
	L name;
	char *label;
	struct tag *next;
} tag;
typedef struct fctx {
	sbuf *out;
	int ind;
	var *vars;
	blk *blks;
	tag *tags;
	spec *sp;
	int changed;
	int tmp;
	L fenv; /* macrolet environment for macroexpansion */
	int mv_ok;   /* the next LW may give multiple values (its form's are wanted) */
	int mv_here; /* the form being lowered may give multiple values: its tail forms may */
} fctx;
typedef struct {
	char *e;
	lt *t;
} cv;
/* ---- calls ------------------------------------------------------------------------ */

typedef struct {
	L sym; /* ABSENT = empty */
	L entry;
} host_ent;
/* a value every leaf of which is zero: C takes one {0} for such a value, which no compiler
   asks for more braces around (an all-zero vector of structs asked for them, and -Werror makes
   the request an error) */
typedef struct {
	lt *t;
	const char *fname;
} slayout_slot;
typedef struct {
	L sname; /* ABSENT = empty */
	L parent;
	int np;
	int nslots;
	slayout_slot *slots;
} slayout;
/* a program lowered: its entries, in their order */
typedef struct {
	const char *resolutes, *engine;
	int n;
	L *syms, *cnames; /* each entry's function and C name */
	spec **sps;
	lt ***plts;
	sbuf wrappers, protos; /* the entries' C functions */
	sbuf ginit;	       /* stores that set the nonzero parts of large globals */
	sbuf valloc_ginit;     /* stores that set the nonzero parts of valloc arena globals */
	int n_valloc_arenas;
} lowered;

static inline size_t sym_hash_l(L s)
{
	uint32_t h = (uint32_t)s;
	h ^= h >> 16;
	h *= 0x85ebca6bu;
	h ^= h >> 13;
	return (size_t)h;
}
static inline int is_int(cv v) { return v.t && v.t->k == LT_INT; }
static inline cv CV(char *e, lt *t)
{
	cv r;
	r.e = e;
	r.t = t;
	return r;
}
extern const char *ctil_prefix;
void sb_addn(sbuf *b, const char *s, size_t n);
void sb_add(sbuf *b, const char *s);
void sb_printf(sbuf *b, const char *f, ...);
char *sb_take(sbuf *b);
char *fmt(const char *f, ...);
extern L S_P_TYPE, S_P_STRUCT_SLOTS, S_P_STRUCT_INCLUDE;
L getprop_sym(L sym, L k);
int sym_is(L x, nview name);
lt *lt_new(int k);
lt *lt_k(int k);
lt *lt_int(int sgn, int bits);
int lt_same(const lt *a, const lt *b);
L struct_parent(L s);
int struct_isa(L child, L parent);
lt *lt_join(lt *a, lt *b);
lt *lt_clamp(lt *t);
lt *lt_storage(lt *t);
int kw_id(L sym);
int is_struct_name(L s);
L expand_deftype(L spec, L form);
int int_of(L x, L form);
int len_of_iv(iv v);
lt *lt_parse(L spec, L form);
char *lt_str(const lt *t);
char *mangle(const char *prefix, L sym);
char *mangle_var(const char *prefix, L sym);
char *struct_cname(L sname);
const char *lt_ctype(const lt *t);
extern struct ts_store *ts_st;
extern uint32_t *ts_slot;
extern uint32_t ts_cap;
extern spec *specs;
sym_specs *specs_of(L sym, int make);
extern gvar *gvars;
extern sbuf structs_out;
extern const char *lowering_engine;
extern void emit(fctx *c, const char *f, ...)
#if defined(__GNUC__)
    __attribute__((format(printf, 2, 3)))
#endif
    ;
void emit(fctx *c, const char *f, ...)
#if defined(__GNUC__)
    __attribute__((format(printf, 2, 3)))
#endif
    ;
char *newtmp(fctx *c, const char *base);
char *where(L form);
uint32_t ts_find(uint32_t sp, L key, L v);
char *u64_lit(uint64_t v);
char *u_lit(uint64_t v);
char *s_lit(int64_t v);
int is_simple_lit(const char *e);
char *mask_lit(int n);
char *flt_lit(double v, int dbl);
L memo_get(L form, int tag);
void memo_put(L form, int tag, L val);
void lower_release_memos(void);
L mexpand(L form, L fenv);
L mexpand1(L form, L fenv);
int body_assigns_list(L forms, L sym, L fenv, int depth);
int fenv_local_fn(L fenv, L op);
int body_assigns_ll(L params, L body, L sym, L fenv, int depth);
int body_assigns(L body, L sym, L fenv);
int is_wide_t(const lt *t);
int is_wide(cv v);
int wmax(cv a, cv b);
extern const char *lowering_fn;
cv need_int(cv v, L form);
char *to_dom(cv v, int sgn, L form);
char *conv(fctx *c, cv v, lt *t, L form);
cv materialise(fctx *c, cv v);
int pure_form(fctx *c, L form, int depth);
cv *lw_args(fctx *c, L args, int *n);
int const_int(fctx *c, L form, iv *out);
int const_kw(fctx *c, L form, iv *out);
int const_small(fctx *c, L form, int *out);
extern int indep_depth;
L struct_slots(L s);
char *slot_path(L s, int idx);
lt *slot_type(L s, int idx, L form);
int aref_const_idx_p(fctx *c, cv arr, L idxf, uint64_t *out);
char *aref_index_expr(fctx *c, cv arr, cv idx, L idxf, L form, int cast_i64);
var *find_var(fctx *c, L sym);
void decl_types(L decls, L *types);
L decl_type_of(L types, L sym);
var *bind_local(fctx *c, L sym, lt *t, int declared, L key);
cv lw_progn(fctx *c, L body, int want);
int test_kind(cv t);
cv lw_if(fctx *c, L form, int want);
L host_entry(L sym);
cv lw(fctx *c, L form, int want);
cv lw_tail(fctx *c, L form, int want);
int binop(L f, nview name, L *x, L *y);
char *arr_bound(const lt *t);
gvar *get_gvar(L sym, L form);
void need_struct(L name);
void emit_init(sbuf *b, L v, lt *t, L form);
int pv_raw(L v, lt *t);
int elt_zero(L v, size_t i, lt *t);
slayout *get_slayout(L sname);
int value_zero(L v, lt *t);
void check_globals(void);
void emit_state(FILE *out);
FILE *ctil_tmpfile(void);
void emit_pfx_copy(FILE *src, FILE *dst);
void emit_preamble(FILE *out, const char *resolutes, const char *engine);
void emit_gvar_def(FILE *out, sbuf *ginit, const gvar *g, const char *storage);
int classify_valloc_globals(sbuf *z_out);
void emit_valloc_arena_decls(FILE *out, int narenas, int is_shared);
void emit_valloc_arena_defs(FILE *out, int narenas, int is_part0, sbuf *valloc_ginit);
void entry_functions(lowered *p, int arena);

#endif
