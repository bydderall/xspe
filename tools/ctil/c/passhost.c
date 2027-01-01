/* passhost.c - the engine passcore's side of C: its entries, called by the lowering, and the functions it calls
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The passes in Lisp (tools/ctil/src/pass*.lisp) reach btil's objects through the functions below, which
 * passheap.lisp declares: a handle is an L. They go when the heap and the lowering are Lisp too.
 */
#include "passes.h"
#include "engine.h"

#include <stdlib.h>
#include <string.h>

static fctx *cur; /* the function whose form a pass has */

/* ---- cells and symbols ---- */

uint32_t pasc_host_h_kind(uint32_t h) { return (uint32_t)KIND(h); }
uint32_t pasc_host_hp_car(uint32_t h) { return car(h); }
uint32_t pasc_host_hp_cdr(uint32_t h) { return cdr(h); }
uint32_t pasc_host_hp_cons(uint32_t a, uint32_t d) { return cons(a, d); }
uint32_t pasc_host_hp_set_car(uint32_t h, uint32_t a) { return CAR(h) = a; }
uint32_t pasc_host_hp_set_cdr(uint32_t h, uint32_t d) { return CDR(h) = d; }
uint32_t pasc_host_hp_copy_loc(uint32_t h, uint32_t from) { return copy_loc(h, from); }
uint32_t pasc_host_hp_int(int64_t v) { return mk_int64(v); }
uint32_t pasc_host_hp_u64_mk(uint64_t v) { return mk_int_u64(v); }
uint32_t pasc_host_hp_int_is(uint32_t h, int64_t v) { return INTP(h) && iv_eq(INT_IV(h), iv_from_i64(v)); }
uint32_t pasc_host_hp_u64_p(uint32_t h) { return INTP(h) && !iv_negp(INT_IV(h)) && iv_fits_u64(INT_IV(h)); }
uint64_t pasc_host_hp_u64(uint32_t h) { return iv_lo(INT_IV(h)); }
/* H is an integer of 64 bits whose negation is one too */
uint32_t pasc_host_hp_s64_p(uint32_t h)
{
	return INTP(h) && iv_fits_i64(INT_IV(h)) && iv_to_i64(INT_IV(h)) != INT64_MIN;
}
uint32_t pasc_host_hp_i64_p(uint32_t h) { return INTP(h) && iv_fits_i64(INT_IV(h)); }
int64_t pasc_host_hp_s64(uint32_t h) { return iv_to_i64(INT_IV(h)); }
uint32_t pasc_host_hp_equal(uint32_t a, uint32_t b) { return equal(a, b) != 0; }
uint32_t pasc_host_hp_eql(uint32_t a, uint32_t b) { return eql(a, b) != 0; }
uint32_t pasc_host_str_len(uint32_t s) { return KIND(s) == K_STR ? (uint32_t)STR_N(s) : 0; }
uint32_t pasc_host_str_at(uint32_t s, uint32_t i) { return (unsigned char)STR_P(s)[i]; }
uint32_t pasc_host_chr_code(uint32_t c) { return CHR_CODE(c); }
static sbuf str_build_buf;
void pasc_host_str_build_reset(void) { str_build_buf.n = 0; }
void pasc_host_str_build_byte(uint32_t b)
{
	char c = (char)b;
	sb_addn(&str_build_buf, &c, 1);
}
uint32_t pasc_host_str_build_len(void) { return (uint32_t)str_build_buf.n; }
uint32_t pasc_host_str_build_done(void)
{
	L s = mk_str(str_build_buf.p ? str_build_buf.p : "", str_build_buf.n);
	str_build_buf.n = 0;
	return s;
}
uint32_t pasc_host_sym_name(uint32_t h) { return SYMBOLP(h) ? SYM_NV(h).pos : 0; }
uint32_t pasc_host_sym_flags(uint32_t h) { return SYMBOLP(h) ? SYM_FLAGS(h) : 0; }
uint32_t pasc_host_sym_cl_p(uint32_t h) { return SYMBOLP(h) && SYM_HOME(h) == pkg_cl; }
uint32_t pasc_host_sym_type_prop(uint32_t sym) { return getprop(sym, "%TYPE"); }
uint32_t pasc_host_sym_fn(uint32_t h) { return SYM_FN(h); }
uint32_t pasc_host_sym_value(uint32_t h) { return SYM_VALUE(h); }
uint32_t pasc_host_sym_keyword_p(uint32_t h) { return is_keyword(h) != 0; }
uint32_t pasc_host_sym_core_p(uint32_t h)
{
	return SYMBOLP(h) && SYM_HOME(h) && NV_EQ(SYM_HOME(h)->nv, NV(CORE));
}
uint32_t pasc_host_struct_type(uint32_t h) { return KIND(h) == K_STRUCT ? STRUCT_TYPE(h) : NIL; }
int64_t pasc_host_form_line(uint32_t h) { return (h != ABSENT && h) ? (int64_t)OBJ_LINE(h) : 0; }
uint32_t pasc_host_fn_params(uint32_t h) { return FN_PARAMS(h); }
uint32_t pasc_host_fn_body(uint32_t h) { return FN_BODY(h); }
uint32_t pasc_host_fn_env(uint32_t h) { return FN_ENV(h); }
uint32_t pasc_host_fn_fenv(uint32_t h) { return FN_FENV(h); }
uint32_t pasc_host_fn_pkg(uint32_t h) { return FN_PKG(h); }
uint32_t pasc_host_cur_pkg(void) { return code_pkg; }
void pasc_host_set_cur_pkg(uint32_t p) { code_pkg = p; }

/* ---- names: the position in names.h's pool ---- */

static char name_buf[64]; /* the name PASC_HOST_NM_BYTE makes */
static size_t name_n;

static nview name_view(uint32_t n) { return (nview){n, np_size(n)}; }

void pasc_host_nm_byte(uint32_t b)
{
	if (name_n >= sizeof name_buf)
		ctil_error(ABSENT, "passcore: a name of more than %d bytes", (int)sizeof name_buf);
	name_buf[name_n++] = (char)b;
}
uint32_t pasc_host_nm_made(void)
{
	nview v = np_intern(name_buf, name_n);
	name_n = 0;
	return v.pos;
}
uint32_t pasc_host_nm_len(uint32_t n) { return np_size(n); }
uint32_t pasc_host_nm_at(uint32_t n, uint32_t i) { return (unsigned char)np_str(name_view(n))[i]; }
uint32_t pasc_host_nm_cl_symbol(uint32_t n) { return cl_sym(np_str(name_view(n))); }
uint32_t pasc_host_nm_keyword(uint32_t n) { return intern(np_str(name_view(n))); }
uint32_t pasc_host_nm_intern(uint32_t n)
{
	nview v = name_view(n);
	return intern_n(np_str(v), np_size(n));
}
uint32_t pasc_host_hp_gensym(uint32_t n) { return make_symbol(np_str(name_view(n))); }
uint32_t pasc_host_prim_name(uint32_t h)
{
	const char *s = PRIM_NAME(h);
	return np_intern(s, strlen(s)).pos;
}
uint32_t pasc_host_core_symbol(uint32_t n) { return sym_in("CORE", np_str(name_view(n))); }
uint32_t pasc_host_core_value(uint32_t n) { return core_value(np_str(name_view(n))); }

/* ---- the lowering ---- */

uint32_t pasc_host_memo_get(uint32_t form, uint32_t tag) { return memo_get(form, (int)tag); }
void pasc_host_memo_put(uint32_t form, uint32_t tag, uint32_t v) { memo_put(form, (int)tag, v); }
uint32_t pasc_host_cur_fenv(void) { return cur->fenv; }
/* the variable SYM of the function: 0 none, 2 an array of a block, 1 another */
uint32_t pasc_host_cur_var(uint32_t sym)
{
	var *v = find_var(cur, sym);
	return !v ? 0 : v->t && v->t->k == LT_ARRAY && v->t->local ? 2 : 1;
}
uint32_t pasc_host_mexpand(uint32_t form, uint32_t fenv) { return mexpand(form, fenv); }
uint32_t pasc_host_mexpand1(uint32_t form, uint32_t fenv) { return mexpand1(form, fenv); }
uint32_t pasc_host_fenv_macrolet(uint32_t defs, uint32_t fenv) { return fenv_add_macrolet(defs, fenv); }
uint32_t pasc_host_body_forms(uint32_t body) { return parse_body(body, NULL, NULL); }
uint32_t pasc_host_body_decls(uint32_t body)
{
	L decls = NIL;
	parse_body(body, &decls, NULL);
	return decls;
}
/* the value of a constant integer form, or ABSENT */
uint32_t pasc_host_const_int(uint32_t form)
{
	iv v;
	return const_int(cur, form, &v) ? mk_int(v) : ABSENT;
}
uint32_t pasc_host_const_kw_p(uint32_t form)
{
	iv v;
	return const_kw(cur, form, &v) != 0;
}

/* what passpure.lisp found of each function: function symbol -> its state there, 0 for one not seen */
static L pure_memo = ABSENT;
uint32_t pasc_host_pure_memo(uint32_t op)
{
	int found = 0;
	L v = pure_memo == ABSENT ? NIL : hash_get(pure_memo, op, &found);
	return found ? (uint32_t)iv_lo(INT_IV(v)) : 0;
}
void pasc_host_pure_memo_put(uint32_t op, uint32_t state)
{
	if (pure_memo == ABSENT) {
		pure_memo = mk_hash(0);
		gc_root(&pure_memo);
	}
	hash_put(pure_memo, op, mk_int64(state));
}

/* DEFINE-PAGED info and per-function walk memo for passpaged.lisp */
uint32_t pasc_host_paged_fn_p(uint32_t sym)
{
	int pa, pb;
	return pg_info(sym, &pa, &pb) != 0;
}
static L paged_memo_tab = ABSENT;
uint32_t pasc_host_paged_memo(uint32_t op)
{
	int found = 0;
	L v = paged_memo_tab == ABSENT ? ABSENT : hash_get(paged_memo_tab, op, &found);
	return found ? v : ABSENT;
}
void pasc_host_paged_memo_put(uint32_t op, uint32_t val)
{
	if (paged_memo_tab == ABSENT) {
		paged_memo_tab = mk_hash(0);
		gc_root(&paged_memo_tab);
	}
	hash_put(paged_memo_tab, op, val);
}
uint32_t pasc_host_ieee_dir_sym(void)
{
	if (s_ieee_dir == ABSENT) {
		s_ieee_dir = make_symbol("%IEEE-DIR");
		gc_root(&s_ieee_dir);
	}
	return s_ieee_dir;
}
uint32_t pasc_host_hp_eval(uint32_t form) { return eval(form, NIL, NIL); }
uint32_t pasc_host_indep_leaf_p(uint32_t form, uint32_t fenv, uint32_t depth)
{
	return indep_leaf(form, fenv, (int)depth) != 0;
}
uint32_t pasc_host_body_assigns_p(uint32_t forms, uint32_t sym, uint32_t fenv)
{
	return body_assigns_list(forms, sym, fenv, 0) != 0;
}
uint32_t pasc_host_hp_apply(uint32_t fn, uint32_t args) { return apply_fn(fn, args); }
uint32_t pasc_host_hp_fenv_local_fn(uint32_t fenv, uint32_t op) { return fenv_local_fn(fenv, op) != 0; }

/* GC-rooted hash tables for passes (slots 0..15) */
#define PASS_HTABS 16
static L pass_htabs[PASS_HTABS];
static int pass_htabs_rooted;
static void pass_htabs_mark(void)
{
	int i;
	for (i = 0; i < PASS_HTABS; i++)
		if (pass_htabs[i] != ABSENT && pass_htabs[i] != NIL)
			gc_mark(pass_htabs[i]);
}
static void pass_htabs_init(void)
{
	int i;
	if (pass_htabs_rooted)
		return;
	pass_htabs_rooted = 1;
	for (i = 0; i < PASS_HTABS; i++)
		pass_htabs[i] = ABSENT;
	gc_root_fn(pass_htabs_mark);
}
void pasc_host_htab_reset(uint32_t id)
{
	pass_htabs_init();
	if (id >= PASS_HTABS)
		ctil_error(ABSENT, "passcore: htab %u of %d", (unsigned)id, PASS_HTABS);
	pass_htabs[id] = mk_hash(0);
}
uint32_t pasc_host_htab_get(uint32_t id, uint32_t key)
{
	int found = 0;
	L v;
	pass_htabs_init();
	if (id >= PASS_HTABS || pass_htabs[id] == ABSENT || pass_htabs[id] == NIL)
		return ABSENT;
	v = hash_get(pass_htabs[id], key, &found);
	return found ? v : ABSENT;
}
void pasc_host_htab_put(uint32_t id, uint32_t key, uint32_t val)
{
	pass_htabs_init();
	if (id >= PASS_HTABS)
		ctil_error(ABSENT, "passcore: htab %u of %d", (unsigned)id, PASS_HTABS);
	if (pass_htabs[id] == ABSENT || pass_htabs[id] == NIL)
		pass_htabs[id] = mk_hash(0);
	hash_put(pass_htabs[id], key, val);
}

/* Error message builder for passes in Lisp */
static sbuf pass_err_buf;
void pasc_host_err_u64(uint64_t w, uint32_t n)
{
	uint32_t i;
	for (i = 0; i < n && i < 8u; i++) {
		char c = (char)((w >> (i * 8u)) & 0xFFu);
		sb_addn(&pass_err_buf, &c, 1);
	}
}
void pasc_host_err_byte(uint32_t b)
{
	char c = (char)b;
	sb_addn(&pass_err_buf, &c, 1);
}
void pasc_host_err_int(int64_t v) { sb_printf(&pass_err_buf, "%lld", (long long)v); }
void pasc_host_err_sym(uint32_t sym) { sb_add(&pass_err_buf, SYMBOLP(sym) ? SYM_NAME(sym) : "?"); }
void pasc_host_err_form(uint32_t f) { sb_add(&pass_err_buf, print_to_string(f, 1)); }
void pasc_host_err_die(uint32_t form)
{
	char *msg = pass_err_buf.p ? sb_take(&pass_err_buf) : "";
	pass_err_buf.p = NULL;
	pass_err_buf.n = pass_err_buf.cap = 0;
	ctil_error(form, "%s", msg);
}

/* the builtins that change or make something, or reach outside: a call of one has an effect (a fresh
   object's identity is one: two maps that shared it would share it) */
int vf_effect_prim(const char *n)
{
	static const char *const bad[] = {
	    "RPLACA", "RPLACD", "NCONC", "NREVERSE", "SET", "INTERN", "MAKE-SYMBOL", "GENSYM", "%SORT", "GETHASH",
	    "REMHASH", "CLRHASH", "VECTOR", "MAKE-STRING-OUTPUT-STREAM", "GET-OUTPUT-STREAM-STRING", "WRITE-STRING",
	    "WRITE-CHAR", "WRITE-BYTE", "PRINT", "PRIN1", "PRINC", "TERPRI", "FRESH-LINE", "FORMAT", "ERROR",
	    "FINISH-OUTPUT", "FORCE-OUTPUT",
	    "GET-INTERNAL-REAL-TIME", "GET-UNIVERSAL-TIME", "FUNCALL", "APPLY", "EVAL", "CONS", "LIST", "LIST*", "APPEND", "COPY-LIST",
	    "MAKE-LIST", "RANDOM", "THROW", "SIGNAL", NULL};
	if (!strncmp(n, "%SET", 4) || !strncmp(n, "%MAKE", 5) || !strncmp(n, "%PUT", 4) || !strncmp(n, "%WRITE", 6) ||
	    strstr(n, "STRUCT-SET") || strstr(n, "HASH-PAIRS") || !strncmp(n, "%LIST-TO", 8))
		return 1;
	static nview bad_nv[sizeof bad / sizeof *bad];
	nview v;
	return np_find(n, strlen(n), &v) && nv_member(v, bad, bad_nv);
}
uint32_t pasc_host_effect_prim_p(uint32_t fn) { return vf_effect_prim(PRIM_NAME(fn)) != 0; }

/* the elements of the array FORM when they are bytes, else 0; STATIC_ONLY: 0 too where their number is no constant.
 * Its code is made for its type alone: the form that comes makes it again */
uint64_t pasc_host_byte_array_size(uint32_t form, uint32_t static_only)
{
	sbuf scratch = {0, 0, 0};
	sbuf *save = cur->out;
	cv a;
	cur->out = &scratch;
	a = lw(cur, form, 1);
	cur->out = save;
	free(scratch.p);
	if (a.t->k != LT_ARRAY || (static_only && a.t->ne) || a.t->elem->k != LT_INT || a.t->elem->bits != 8 ||
	    a.t->elem->sgn || a.t->n <= 0)
		return 0;
	return (uint64_t)a.t->n;
}
/* the variant of the function that is being lowered: its number */
uint32_t pasc_host_cur_variant(void) { return mk_int64(cur->sp ? (int64_t)cur->sp->id : 0); }
uint32_t pasc_host_decl_types(uint32_t decls)
{
	L types = NIL;
	decl_types(decls, &types);
	return types;
}
uint32_t pasc_host_decl_type(uint32_t types, uint32_t sym) { return decl_type_of(types, sym); }

/* cells for what a pass keeps past one variable: roots of the collector */
#define PASS_CELLS 512
static L pass_cells[PASS_CELLS];
static void pass_cells_mark(void)
{
	int i;
	for (i = 0; i < PASS_CELLS; i++)
		gc_mark(pass_cells[i]);
}
uint32_t pasc_host_pass_cell(uint32_t i) { return pass_cells[i]; }
void pasc_host_pass_cell_put(uint32_t i, uint32_t h)
{
	static int rooted;
	if (!rooted) {
		rooted = 1;
		gc_root_fn(pass_cells_mark);
	}
	if (i >= PASS_CELLS)
		ctil_error(ABSENT, "passcore: cell %u of %d", (unsigned)i, PASS_CELLS);
	pass_cells[i] = h;
}

static int weak_global(L sym)
{
	L g;
	for (g = core_value("*CTIL-WEAK-GLOBALS*"); CONSP(g); g = CDR(g))
		if (CONSP(CAR(g)) && CAR(CAR(g)) == sym)
			return 1;
	return 0;
}

static L element_type(lt *elem)
{
	if (!elem)
		return ABSENT;
	if (elem->k == LT_F32)
		return cl_sym("SINGLE-FLOAT");
	if (elem->k == LT_F64)
		return cl_sym("DOUBLE-FLOAT");
	if (elem->k == LT_INT && elem->bits >= 1 && elem->bits <= 64)
		return list2(cl_sym(elem->sgn ? "SIGNED-BYTE" : "UNSIGNED-BYTE"), mk_int64(elem->bits));
	return ABSENT;
}

/* (element-type length global) of the array variable SYM where this function alone reads and writes its elements, LENGTH
 * -1 for one known at run time; ABSENT for another */
uint32_t pasc_host_array_facts(uint32_t sym)
{
	fctx *c = cur;
	var *v;
	lt *t = NULL;
	int is_glob = 0;
	if (!SYMBOLP(sym))
		return ABSENT;
	if (indep_is_memo_arr(c, sym, c->fenv) || gpu_epoch_of_form(c, sym, c->fenv))
		return ABSENT;
	v = find_var(c, sym);
	if (v) {
		if (!v->t || v->t->k != LT_ARRAY)
			return ABSENT;
		t = v->t;
	} else if ((SYM_FLAGS(sym) & SF_SPECIAL) && !(SYM_FLAGS(sym) & SF_CONST)) {
		gvar *g;
		if (weak_global(sym))
			return ABSENT;
		g = get_gvar(sym, sym);
		if (!g || !g->t || g->t->k != LT_ARRAY || g->is_host_var || g->is_volatile)
			return ABSENT;
		t = g->t;
		is_glob = 1;
	} else
		return ABSENT;
	if (!t->elem || element_type(t->elem) == ABSENT)
		return ABSENT;
	return list3(element_type(t->elem), mk_int64(t->ne ? -1 : (int64_t)t->n), mk_int64(is_glob));
}

/* the variable SYM, the function's or a global, holds an array */
uint32_t pasc_host_array_var_p(uint32_t sym)
{
	var *v = find_var(cur, sym);
	gvar *g;
	if (v)
		return v->t && v->t->k == LT_ARRAY;
	if (!(SYM_FLAGS(sym) & SF_SPECIAL) || (SYM_FLAGS(sym) & SF_CONST))
		return 0;
	g = get_gvar(sym, sym);
	return g && g->t && g->t->k == LT_ARRAY;
}

uint32_t pasc_host_struct_parent(uint32_t name) { return struct_parent(name); }
uint32_t pasc_host_struct_slots(uint32_t name) { return struct_slots(name); }
uint32_t pasc_host_defhost_entry(uint32_t sym) { return host_entry(sym); }
/* the host's function named N in the package of the symbol LIKE, or ABSENT */
uint32_t pasc_host_defhost_named(uint32_t like, uint32_t n)
{
	int st;
	L s;
	if (!SYM_HOME(like))
		return ABSENT;
	s = pkg_find_symbol(SYM_HOME(like), np_str(name_view(n)), (int)np_size(n), &st);
	return st && s != ABSENT && host_entry(s) != ABSENT ? s : ABSENT;
}
uint32_t pasc_host_setf_name(uint32_t name) { return fn_name_sym(name); }

/* ---- integer type queries, outer-var queries, handle vector, and --indep-debug output (passrecog.lisp) ---- */

static uint32_t lt_int_bits(const lt *t)
{
	if (!t || t->k != LT_INT)
		return 0;
	return ((uint32_t)t->bits << 1) | (t->sgn ? 1u : 0u);
}

uint32_t pasc_host_type_int_bits(uint32_t spec)
{
	if (spec == ABSENT || spec == NIL || spec == T)
		return 0;
	if (CONSP(spec) && sym_is(CAR(spec), NV(pct_BELOW)))
		return 0;
	if (CONSP(spec) && sym_is(CAR(spec), NV(INTEGER)) && (!INTP(car(CDR(spec))) || !INTP(car(CDR(CDR(spec))))))
		return 0;
	return lt_int_bits(lt_parse(spec, spec));
}

uint32_t pasc_host_arr_elem_int_bits(uint32_t ty, uint32_t val, uint32_t form)
{
	lt *t = NULL;
	if (CONSP(ty) && !sym_is(CAR(ty), NV(SIMPLE_VECTOR)))
		t = lt_parse(ty, form);
	if (!t || t->k != LT_ARRAY)
		t = KIND(val) == K_PVEC ? type_of_value(val, form) : NULL;
	return (t && t->k == LT_ARRAY) ? lt_int_bits(t->elem) : 0;
}

uint32_t pasc_host_val_int_bits(uint32_t ty, uint32_t val, uint32_t form)
{
	lt *t = ty != NIL ? lt_parse(ty, form) : type_of_value(val, form);
	return lt_int_bits(t);
}

/* non-shadowed integer variables of <= 64 bits in CUR->vars, in CUR->vars order */
uint32_t pasc_host_cur_int_vars(void)
{
	L out = NIL, rev = NIL, seen = NIL;
	for (var *v = cur->vars; v; v = v->next) {
		int shadowed = 0;
		for (var *w = cur->vars; w != v; w = w->next)
			if (w->sym == v->sym)
				shadowed = 1;
		if (shadowed || vf_memq(v->sym, seen) || !v->t || v->t->k != LT_INT || v->t->bits > 64)
			continue;
		seen = cons(v->sym, seen);
		rev = cons(v->sym, rev);
	}
	for (; CONSP(rev); rev = CDR(rev))
		out = cons(CAR(rev), out);
	return out;
}

uint32_t pasc_host_cur_var_int_bits(uint32_t sym)
{
	var *v = find_var(cur, sym);
	return v ? lt_int_bits(v->t) : 0;
}

uint32_t pasc_host_cur_var_const_p(uint32_t sym)
{
	var *v = find_var(cur, sym);
	return v && v->has_const && iv_fits_i64(*v->cval);
}

int64_t pasc_host_cur_var_const(uint32_t sym)
{
	var *v = find_var(cur, sym);
	return (v && v->has_const && iv_fits_i64(*v->cval)) ? iv_to_i64(*v->cval) : 0;
}

/* GC-rooted growable handle vector (1-based indices: 0 is empty) */
static L *pass_hvec;
static uint32_t pass_hvec_n, pass_hvec_cap;
static int pass_hvec_rooted;
static void pass_hvec_mark(void)
{
	uint32_t i;
	for (i = 0; i < pass_hvec_n; i++)
		gc_mark(pass_hvec[i]);
}
uint32_t pasc_host_hvec_len(void) { return pass_hvec_n; }
uint32_t pasc_host_hvec_push(uint32_t h)
{
	if (!pass_hvec_rooted) {
		pass_hvec_rooted = 1;
		gc_root_fn(pass_hvec_mark);
	}
	if (pass_hvec_n >= pass_hvec_cap) {
		uint32_t nc = pass_hvec_cap ? pass_hvec_cap * 2u : 256u;
		L *nv = (L *)realloc(pass_hvec, (size_t)nc * sizeof(L));
		if (!nv)
			ctil_error(ABSENT, "passcore: out of memory growing handle vector");
		pass_hvec = nv;
		pass_hvec_cap = nc;
	}
	pass_hvec[pass_hvec_n++] = h;
	return pass_hvec_n;
}
uint32_t pasc_host_hvec_get(uint32_t idx)
{
	if (idx == 0 || idx > pass_hvec_n)
		return ABSENT;
	return pass_hvec[idx - 1u];
}
void pasc_host_hvec_set(uint32_t idx, uint32_t h)
{
	if (idx == 0 || idx > pass_hvec_n)
		ctil_error(ABSENT, "passcore: handle vector index %u out of range %u", (unsigned)idx, (unsigned)pass_hvec_n);
	pass_hvec[idx - 1u] = h;
}
void pasc_host_hvec_trunc(uint32_t n)
{
	if (n < pass_hvec_n)
		pass_hvec_n = n;
}

uint32_t pasc_host_indep_debug_p(void) { return ctil_opt.indep_debug != 0; }
void pasc_host_dbg_byte(uint32_t b) { fputc((int)b, stderr); }
void pasc_host_dbg_s64(int64_t v) { fprintf(stderr, "%lld", (long long)v); }
void pasc_host_dbg_sym(uint32_t h) { fputs(SYM_NAME(h), stderr); }
void pasc_host_dbg_form(uint32_t h) { fputs(print_to_string(h, 1), stderr); }
void pasc_host_dbg_fn(void) { fputs(lowering_fn ? lowering_fn : "?", stderr); }

/* ---- the entries ---- */

/* entry NAME of passcore on the words A, for the function C; NONE where this ctil has no engine */
static uint32_t pass_run(fctx *c, const char *name, const uint64_t *a, uint32_t none)
{
	const struct ctil_engine_entry *e = engine_entry("PASSCORE", name);
	fctx *save = cur;
	uint32_t r;
	if (!e)
		return none;
	cur = c;
	r = (uint32_t)e->call(a);
	cur = save;
	return r;
}

static L pass_rewrite(fctx *c, const char *name, L form)
{
	uint64_t a[CTIL_ENGINE_ARGS] = {form};
	return pass_run(c, name, a, ABSENT);
}
L pass_loop(fctx *c, L form) { return pass_rewrite(c, "PAS-LOOP", form); }
L pass_promo(fctx *c, L form) { return pass_rewrite(c, "PAS-PROMO", form); }
L pass_let(fctx *c, L form) { return pass_rewrite(c, "PAS-LET", form); }

/* evaluating FORM changes nothing and reaches nothing outside (passpure.lisp); BOUND: the variables bound around it */
int vf_pure(L form, L fenv, L bound, int depth)
{
	uint64_t a[CTIL_ENGINE_ARGS] = {form, fenv, bound, (uint64_t)depth};
	return pass_run(cur, "PAS-PURE", a, 0) != 0;
}
int pass_exits(fctx *c, L form)
{
	uint64_t a[CTIL_ENGINE_ARGS] = {form};
	return pass_run(c, "PAS-EXITS", a, 1) != 0;
}
L pass_paged(fctx *c, L form) { return pass_rewrite(c, "PAS-PAGED", form); }
L pass_ieee_dir(fctx *c, L form, int flags)
{
	uint64_t a[CTIL_ENGINE_ARGS] = {form, (uint64_t)(flags != 0)};
	return pass_run(c, "PAS-IEEE-DIR", a, ABSENT);
}
L pass_wait_hoist(fctx *c, L body)
{
	uint64_t a[CTIL_ENGINE_ARGS] = {body};
	return pass_run(c, "PAS-WAIT-HOIST", a, body);
}
L pass_assign_parts(int nparts, uint64_t part0_bytes, L specs)
{
	int64_t p0 = part0_bytes > (uint64_t)INT64_MAX ? INT64_MAX : (int64_t)part0_bytes;
	uint64_t a[CTIL_ENGINE_ARGS] = {(uint64_t)nparts, mk_int64(p0), specs};
	return pass_run(NULL, "PAS-PARTS", a, ABSENT);
}
L pass_seq_let(fctx *c, L form) { return pass_rewrite(c, "PAS-SEQ-LET", form); }
L pass_seq_or(fctx *c, L form) { return pass_rewrite(c, "PAS-SEQ-OR", form); }
L pass_seq_find_pos_bool(fctx *c, L expr) { return pass_rewrite(c, "PAS-SEQ-FIND-BOOL", expr); }
L pass_seq_op(fctx *c, L form) { return pass_rewrite(c, "PAS-SEQ-OP", form); }
void pass_recog_check(fctx *c, L form)
{
	uint64_t a[CTIL_ENGINE_ARGS] = {form};
	(void)pass_run(c, "PAS-RECOG-CHECK", a, 0);
}
L pass_recog_rewrite(fctx *c, L form, int apply)
{
	uint64_t a[CTIL_ENGINE_ARGS] = {form, (uint64_t)(apply != 0)};
	return pass_run(c, "PAS-RECOG-REWRITE", a, ABSENT);
}
int text_host_p(L op)
{
	uint64_t a[CTIL_ENGINE_ARGS] = {op};
	return pass_run(cur, "PAS-TEXT-HOST-P", a, 0) != 0;
}
int text_form_p(L f)
{
	uint64_t a[CTIL_ENGINE_ARGS] = {f};
	return pass_run(cur, "PAS-TEXT-FORM-P", a, 0) != 0;
}
L text_rewrite(L forms)
{
	uint64_t a[CTIL_ENGINE_ARGS] = {forms};
	return pass_run(cur, "PAS-TEXT-REWRITE", a, forms);
}
void pass_weak_check(fctx *c, L lock, L body, L fsym)
{
	uint64_t a[CTIL_ENGINE_ARGS] = {lock, body, fsym};
	(void)pass_run(c, "PAS-WEAK-CHECK", a, 0);
}
void refuse_lock_nevers(L *esyms, int nent)
{
	L list = NIL;
	int k;
	uint64_t a[CTIL_ENGINE_ARGS] = {0};
	for (k = nent - 1; k >= 0; k--)
		list = cons(esyms[k], list);
	a[0] = list;
	(void)pass_run(NULL, "PAS-LOCK-NEVERS", a, 0);
}
