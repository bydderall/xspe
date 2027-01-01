/* forms.c - FLET and LABELS, multiple values, arrays of a block
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>


/* ---- FLET and LABELS: lifted to functions of their own ------------------------------
 *
 * Each local function F becomes a fresh global function LF whose first parameters are the
 * enclosing function's variables F's body may read (CAPS), then F's own. The forms see F as a
 * local macro, (F a...) -> (LF g... a...), G the CAPS' values bound to fresh variables where the
 * FLET starts: nothing inside can shadow them. A LABELS function sees its siblings the same way.
 * Refused: a captured variable assigned in a body or in the forms (the lifted function has a copy),
 * and #'F (a local function is no value). */

static int tree_has_function_of(L x, L name)
{
	if (!CONSP(x))
		return 0;
	if (CAR(x) == S_QUOTE)
		return 0;
	if (CAR(x) == S_FUNCTION && car(CDR(x)) == name)
		return 1;
	for (; CONSP(x); x = CDR(x))
		if (tree_has_function_of(CAR(x), name))
			return 1;
	return 0;
}

static int lift_count = 0;

/* the local macros (NAME (&rest a) (list* 'LF 'g... a)) for the definitions DEFS lifted to LIFTED */
static L lift_macros(L defs, L lifted, L gs)
{
	L out = NIL, d, l, a = make_symbol("ARGS");
	for (d = defs, l = lifted; CONSP(d); d = CDR(d), l = CDR(l)) {
		/* (list* 'LF (append 'gs a)) */
		L body = list3(intern("LIST*"), list2(S_QUOTE, CAR(l)), list3(intern("APPEND"), list2(S_QUOTE, gs), a));
		out = cons(list3(CAR(CAR(d)), list2(S_REST, a), body), out);
	}
	return nreverse(out);
}

L flet_lift(fctx *c, L form, int labels)
{
	L defs = car(CDR(form)), forms = CDR(CDR(form)), d, caps = NIL, gs = NIL, lifted = NIL, binds = NIL, p;
	var *v;
	L r = memo_get(form, 11);
	if (r != ABSENT)
		return r;
	for (d = defs; CONSP(d); d = CDR(d)) {
		if (!CONSP(CAR(d)) || !SYMBOLP(CAR(CAR(d))))
			ctil_error(form, "%s: a definition is (name lambda-list body...)", labels ? "LABELS" : "FLET");
		if (tree_has_function_of(forms, CAR(CAR(d))) ||
		    (labels && tree_has_function_of(defs, CAR(CAR(d)))))
			ctil_error(form, "#'%s: a local function is no value at run time", SYM_NAME(CAR(CAR(d))));
	}
	/* the captured variables: what any body may read of the enclosing function's, its own
	 * parameters aside (the innermost binding of a name only) */
	{
		L inner = c->fenv;
		for (d = defs; CONSP(d); d = CDR(d))
			inner = cons(cons(fn_name_sym(CAR(CAR(d))), T), inner);
		for (v = c->vars; v; v = v->next) {
			int shadowed = 0, used = 0;
			var *w;
			for (w = c->vars; w != v; w = w->next)
				if (w->sym == v->sym)
					shadowed = 1;
			if (shadowed)
				continue;
			for (d = defs; CONSP(d) && !used; d = CDR(d)) {
				L refs = lambda_refs(car(CDR(CAR(d))), CDR(CDR(CAR(d))), labels ? inner : c->fenv);
				L q;
				for (q = refs; CONSP(q); q = CDR(q))
					if (CAR(q) == v->sym)
						used = 1;
			}
			if (!used)
				continue;
			for (d = defs; CONSP(d); d = CDR(d))
				if (body_assigns_ll(car(CDR(CAR(d))), CDR(CDR(CAR(d))), v->sym, labels ? inner : c->fenv, 0))
					ctil_error(form, "%s %s assigns %s of the function around it: a lifted function has a copy, not the variable",
						   labels ? "LABELS function" : "FLET function", SYM_NAME(CAR(CAR(d))), SYM_NAME(v->sym));
			if (body_assigns(forms, v->sym, inner))
				ctil_error(form, "%s: %s is assigned while its local functions may read it: a lifted function has a copy",
					   labels ? "LABELS" : "FLET", SYM_NAME(v->sym));
			caps = cons(v->sym, caps);
		}
	}
	for (p = caps; CONSP(p); p = CDR(p)) {
		L g = make_symbol(SYM_NAME(CAR(p)));
		gs = cons(g, gs);
		binds = cons(list2(g, CAR(p)), binds);
	}
	gs = nreverse(gs);
	binds = nreverse(binds);
	for (d = defs; CONSP(d); d = CDR(d)) {
		const char *n = SYM_NAME(CAR(CAR(d)));
		int k = (int)strlen(n);
		if (!SYM_HOME(CAR(CAR(d)))) /* a GENSYM's counter is no part of the name (mangle_var) */
			while (k > 0 && isdigit((unsigned char)n[k - 1]))
				k--;
		lifted = cons(make_symbol(fmt("%.*s/%s%d", k, n, labels ? "LABELS" : "FLET", ++lift_count)), lifted);
	}
	lifted = nreverse(lifted);
	{
		L l;
		for (d = defs, l = lifted; CONSP(d); d = CDR(d), l = CDR(l)) {
			L decls, body = parse_body(CDR(CDR(CAR(d))), &decls, NULL);
			L inner = cons(cons(intern("BLOCK"), cons(CAR(CAR(d)), body)), NIL);
			L params = append2(caps, car(CDR(CAR(d))));
			L def;
			if (labels) {
				/* the siblings, through fresh variables bound to the captured parameters */
				L igs = NIL, ibinds = NIL, q;
				for (q = caps; CONSP(q); q = CDR(q)) {
					L g = make_symbol(SYM_NAME(CAR(q)));
					igs = cons(g, igs);
					ibinds = cons(list2(g, CAR(q)), ibinds);
				}
				igs = nreverse(igs);
				inner = list1(list3(intern("LET"), nreverse(ibinds),
						    cons(intern("MACROLET"), cons(lift_macros(defs, lifted, igs), inner))));
			}
			def = cons(intern("%DEFUN"), cons(CAR(l), cons(params, append2(decls, inner))));
			OBJ_FILE(def) = OBJ_FILE(form);
			OBJ_LINE(def) = OBJ_LINE(form);
			eval(def, NIL, c->fenv);
		}
	}
	r = list3(intern("LET"), binds, cons(intern("MACROLET"), cons(lift_macros(defs, lifted, gs), forms)));
	OBJ_FILE(r) = OBJ_FILE(form);
	OBJ_LINE(r) = OBJ_LINE(form);
	memo_put(form, 11, r);
	return r;
}

/* ---- multiple values: a struct of their storage types ---------------------------------------
 *
 * (values a b ...) of two or more is an LT_MV: a C struct whose members v0, v1, ... have the values'
 * storage types (an integer its 64-bit class), named from them and defined once. Multiple values
 * pass through the tails of the forms that give them (LW_TAIL: progn, if, let, block and return-from,
 * a macro's expansion) and a function's result; anywhere else the first is taken (LW). */

typedef struct mvname {
	char *name;
	struct mvname *next;
} mvname;
static mvname *mv_names; /* the structs defined */

const char *pass_mv_struct(const lt *t)
{
	sbuf b = {0, 0, 0};
	char *name;
	mvname *p;
	int i;
	sb_add(&b, PFX "mv");
	for (i = 0; i < t->nv; i++) {
		const char *s = lt_ctype(t->vs[i]);
		sb_add(&b, "_");
		for (; *s; s++)
			if (isalnum((unsigned char)*s))
				sb_addn(&b, s, 1);
			else if (*s == '*')
				sb_add(&b, "p");
	}
	name = sb_take(&b);
	for (p = mv_names; p; p = p->next)
		if (!strcmp(p->name, name))
			return fmt("struct %s", name);
	p = ctil_alloc(sizeof *p);
	p->name = ctil_strdup(name, strlen(name));
	p->next = mv_names;
	mv_names = p;
	sb_printf(&structs_out, "struct %s {", name);
	for (i = 0; i < t->nv; i++)
		sb_printf(&structs_out, " %s v%d;", lt_ctype(t->vs[i]), i);
	sb_add(&structs_out, " };\n\n");
	return fmt("struct %s", name);
}

/* a value's type as a member of multiple values */
static lt *mv_member(lt *t)
{
	if (t->k == LT_NIL)
		return lt_k(LT_BOOL);
	if (t->k == LT_INT && t->bits <= 64)
		return lt_int(t->sgn, 64);
	return lt_storage(lt_clamp(t));
}

/* the type of value I of a value of type T, or NULL where T gives no such value. A single NIL gives none: it is what a
 * WHEN or a COND without a true test leaves */
static lt *mv_value(lt *t, int i)
{
	if (t->k == LT_MV)
		return i < t->nv ? t->vs[i] : NULL;
	return i || t->k == LT_NIL ? NULL : mv_member(t);
}

/* A or B, one at least multiple values: as many as the longer has, each of the type of the branches that give it. A
 * branch without a value gives NIL there (CLHS 5.1.2.3), whose place in a typed C variable is its type's zero */
lt *pass_mv_join(lt *a, lt *b)
{
	lt *t = lt_new(LT_MV);
	int i;
	if (a->k == LT_NONE || b->k == LT_NONE || a->k == LT_STR || b->k == LT_STR)
		return lt_k(LT_NONE);
	t->nv = a->k == LT_MV && (b->k != LT_MV || a->nv > b->nv) ? a->nv : b->nv;
	t->vs = ctil_alloc(sizeof(lt *) * (size_t)t->nv);
	for (i = 0; i < t->nv; i++) {
		lt *x = mv_value(a, i), *y = mv_value(b, i);
		t->vs[i] = x && y ? lt_join(x, y) : x ? x : y;
		if (t->vs[i]->k == LT_NONE)
			return lt_k(LT_NONE);
	}
	return t;
}

/* V as the multiple values of type T: member by member, from a temporary when V is no variable (emitted here: the
 * caller takes the value after what it emitted, never inside an expression; see LW_IF). C makes zero the members
 * that an initializer leaves out (C99 6.7.8p21) */
char *pass_mv_conv(fctx *c, cv v, lt *t, L form)
{
	const char *tc = lt_ctype(t), *x = v.e, *q;
	sbuf b = {0, 0, 0};
	int i;
	if (v.t->k == LT_NIL)
		return fmt("((%s){0})", tc);
	if (v.t->k == LT_NONE || !v.e)
		ctil_error(form, "a branch without a value beside multiple values");
	if (v.t->k != LT_MV)
		return fmt("((%s){.v0 = %s})", tc, conv(c, v, t->vs[0], form));
	if (v.t->nv > t->nv)
		ctil_error(form, "%d values expected, got %d", t->nv, v.t->nv);
	if (!strcmp(lt_ctype(v.t), tc))
		return v.e;
	for (q = x; *q && (isalnum((unsigned char)*q) || *q == '_'); q++)
		;
	if (*q) {
		char *tmp = newtmp(c, "mv");
		emit(c, "%s %s = %s;", lt_ctype(v.t), tmp, v.e);
		x = tmp;
	}
	sb_printf(&b, "((%s){", tc);
	for (i = 0; i < v.t->nv; i++) {
		sb_add(&b, i ? ", " : "");
		if (v.t->nv < t->nv)
			sb_printf(&b, ".v%d = ", i);
		sb_add(&b, conv(c, CV(fmt("%s.v%d", x, i), v.t->vs[i]), t->vs[i], form));
	}
	sb_add(&b, "})");
	return sb_take(&b);
}

cv lw_values(fctx *c, L form)
{
	int n, i;
	cv *v = lw_args(c, CDR(form), &n);
	lt *t = lt_new(LT_MV);
	sbuf b = {0, 0, 0};
	t->nv = n;
	t->vs = ctil_alloc(sizeof(lt *) * (size_t)n);
	for (i = 0; i < n; i++) {
		if (!v[i].t || v[i].t->k == LT_BOT)
			return CV("0", lt_k(LT_BOT));
		if (!v[i].e || v[i].t->k == LT_NONE || v[i].t->k == LT_STR || v[i].t->k == LT_MV)
			ctil_error(form, "value %d of VALUES has no run-time value", i + 1);
		t->vs[i] = mv_member(v[i].t);
	}
	sb_printf(&b, "((%s){", lt_ctype(t));
	for (i = 0; i < n; i++)
		sb_printf(&b, "%s%s", i ? ", " : "", conv(c, v[i], t->vs[i], form));
	sb_add(&b, "})");
	return CV(sb_take(&b), t);
}

/* (multiple-value-bind (v...) form body...): FORM's values in a temporary, each variable bound to
 * one; past the last NIL, or the zero of the variable's declared type. A FLOOR or TRUNCATE of two integers gives the quotient and the remainder. */
cv lw_mvb(fctx *c, L form, int want)
{
	L vars = car(CDR(form)), init = car(CDR(CDR(form))), body = CDR(CDR(CDR(form)));
	L g, binds = NIL, p, f2, m;
	cv v;
	var *tv;
	int i;
	if (CONSP(init) && (sym_is(CAR(init), NV(FLOOR)) || sym_is(CAR(init), NV(TRUNCATE))) &&
	    SYM_HOME(CAR(init)) == pkg_cl && list_length(CDR(init)) == 2 && list_length(vars) > 1) {
		L r = memo_get(init, 12);
		if (r == ABSENT) {
			L x = make_symbol("X"), y = make_symbol("Y");
			r = list3(intern("LET"), list2(list2(x, car(CDR(init))), list2(y, car(CDR(CDR(init))))),
				  list3(intern("VALUES"), list3(CAR(init), x, y),
					list3(intern(sym_is(CAR(init), NV(FLOOR)) ? "MOD" : "REM"), x, y)));
			OBJ_FILE(r) = OBJ_FILE(init);
			OBJ_LINE(r) = OBJ_LINE(init);
			memo_put(init, 12, r);
		}
		init = r;
	}
	c->mv_ok = 1;
	v = lw(c, init, 1);
	m = memo_get(form, 2);
	if (m == ABSENT) {
		L decls = NIL, types = NIL;
		g = make_symbol("VALUES");
		parse_body(body, &decls, NULL);
		decl_types(decls, &types);
		for (p = vars, i = 0; CONSP(p); p = CDR(p), i++) {
			L t = decl_type_of(types, CAR(p));
			binds = cons(list2(CAR(p), cons(intern("%MV-REF"), cons(g, cons(mk_int64(i), t == ABSENT ? NIL : list1(t))))),
				     binds);
		}
		f2 = cons(intern("LET"), cons(nreverse(binds), body));
		OBJ_FILE(f2) = OBJ_FILE(form);
		OBJ_LINE(f2) = OBJ_LINE(form);
		m = cons(g, f2);
		memo_put(form, 2, m);
	}
	g = CAR(m);
	f2 = CDR(m);
	var *saved = c->vars;
	if (CONSP(vars) && v.t->k != LT_BOT && (!v.e || v.t->k == LT_NONE))
		ctil_error(init, "MULTIPLE-VALUE-BIND: no type holds the values this form gives: its branches give values of "
				 "different types, or none");
	if (v.t->k == LT_BOT || !v.e || v.t->k == LT_NONE) {
		/* not known yet (a callee's result in a fixpoint), or no variable: the variables unknown */
		tv = bind_local(c, g, lt_k(LT_BOT), 1, form);
		tv->c = "0";
	} else {
		char *t = newtmp(c, "mv");
		v = materialise(c, v);
		emit(c, "%s %s = %s;", lt_ctype(v.t), t, v.e);
		tv = bind_local(c, g, v.t, 1, form);
		tv->c = t;
	}
	{
		cv r = lw_tail(c, f2, want);
		c->vars = saved;
		return r;
	}
}

cv lw_mv_prog1(fctx *c, L form, int want)
{
	L a = CDR(form);
	cv v;
	if (!CONSP(a))
		return CV("0", lt_k(LT_NIL));
	v = lw_tail(c, CAR(a), want);
	if (v.t && v.t->k == LT_BOT)
		return v;
	if (CONSP(CDR(a))) {
		if (want && v.e && v.t && v.t->k != LT_NONE && v.t->k != LT_NIL && v.t->k != LT_STR) {
			char *t = newtmp(c, "mvp");
			v = materialise(c, v);
			emit(c, "%s %s = %s;", lt_ctype(v.t), t, v.e);
			v.e = t;
		}
		lw_progn(c, CDR(a), 0);
	}
	return v;
}

/* (%mv-ref g k [type]): value K of the multiple values LW_MVB keeps in G; TYPE: the declared type of its variable */
cv lw_mv_ref(fctx *c, L form)
{
	L a = CDR(form), ty = CDR(CDR(a));
	var *v = find_var(c, CAR(a));
	int k = (int)iv_to_i64(INT_IV(CAR(CDR(a))));
	if (!v)
		ctil_error(form, "%%MV-REF outside its MULTIPLE-VALUE-BIND");
	if (v->t->k == LT_BOT)
		return CV("0", lt_k(LT_BOT));
	if (v->t->k == LT_MV && k < v->t->nv)
		return CV(fmt("(%s).v%d", v->c, k), v->t->vs[k]);
	if (v->t->k != LT_MV && k == 0 && v->t->k != LT_NIL)
		return CV(v->c, v->t);
	if (ty != NIL) { /* no value here: this variant of a function may give fewer than another */
		lt *t = lt_parse(CAR(ty), form);
		if (t->k == LT_INT && t->bits <= 64)
			return CV("0", t);
		if (t->k == LT_F32 || t->k == LT_F64)
			return CV(t->k == LT_F32 ? "0.0f" : "0.0", t);
	}
	return CV("0", lt_k(LT_NIL));
}

/* (make-array N :element-type 'T [:initial-element K]) at run time: a local array of N elements of an integer or
 * float type T, its storage in the C block of the form and its value a pointer to it (docs/lisp.md, "Local
 * arrays"). A constant N gives a fixed array; another N a C99 variable-length array, whose size is kept in a
 * constant of its own (the bound of each index check and of LENGTH) and checked at run time: 1 to
 * LOCAL_ARRAY_MAX bytes, a trap else, as the stack is not the heap. K is a constant, 0 when not given. The array
 * must not leave its function: a function that returns it is refused. */
#define LOCAL_ARRAY_MAX 65536
cv lw_local_array(fctx *c, L form)
{
	L a = CDR(form), k, d = car(CDR(form));
	L ety = ABSENT, init = ABSENT;
	int n = -1;
	iv kv;
	lt *t;
	char *name, *size = NULL;
	if (CONSP(d) && CAR(d) != S_QUOTE) {
		if (CDR(d) != NIL || !const_small(c, CAR(d), &n))
			ctil_error(form, "MAKE-ARRAY at run time makes a one-dimensional array: a size, or a list of one "
			                 "constant size");
	} else if (!const_small(c, d, &n))
		n = -1;
	for (k = CDR(a); CONSP(k) && CONSP(CDR(k)); k = CDR(CDR(k))) {
		if (kw_is(CAR(k), NV(k_ELEMENT_TYPE)))
			ety = car(CDR(k));
		else if (kw_is(CAR(k), NV(k_INITIAL_ELEMENT)))
			init = car(CDR(k));
		else
			ctil_error(form, "MAKE-ARRAY at run time takes :element-type and :initial-element alone");
	}
	if (CONSP(k))
		ctil_error(form, "MAKE-ARRAY: a keyword without its value");
	if (!(CONSP(ety) && CAR(ety) == S_QUOTE))
		ctil_error(form, "MAKE-ARRAY at run time needs a quoted :element-type");
	t = lt_new(LT_ARRAY);
	t->elem = lt_parse(car(CDR(ety)), form);
	if (!t->elem || (t->elem->k != LT_INT && t->elem->k != LT_F32 && t->elem->k != LT_F64))
		ctil_error(form, "a local array's elements are integers or floats");
	t->local = 1;
	name = newtmp(c, "la");
	if (n >= 0) {
		if (n < 1 || (long)n * (long)sizeof(uint64_t) > LOCAL_ARRAY_MAX * 8L)
			ctil_error(form, "a local array has 1 to %d bytes: %d elements", LOCAL_ARRAY_MAX, n);
		t->n = n;
	} else {
		cv sz = lw(c, d, 1);
		need_int(sz, form);
		t->n = -1;
		t->ne = fmt("%s_n", name);
		t->ne = ctil_strdup(t->ne, strlen(t->ne)); /* the type store has T at the next pass */
		emit(c, "const int64_t %s = (int64_t)%s;", t->ne, to_dom(sz, 1, form));
		emit(c, "if (%s < 1 || %s > %d / (int64_t)sizeof(%s)) " PFX "trap(\"local array size\", %s);", t->ne, t->ne,
		     LOCAL_ARRAY_MAX, lt_ctype(t->elem), where(form));
		size = t->ne;
	}
	if (size) {
		emit(c, "%s %s[%s];", lt_ctype(t->elem), name, size);
		if (init == ABSENT || (const_int(c, init, &kv) && !iv_sign(kv)))
			emit(c, "memset(%s, 0, sizeof %s);", name, name);
	} else if (init == ABSENT || (const_int(c, init, &kv) && !iv_sign(kv)))
		emit(c, "%s %s[%d] = {0};", lt_ctype(t->elem), name, n);
	else
		emit(c, "%s %s[%d];", lt_ctype(t->elem), name, n);
	if (init != ABSENT && !(const_int(c, init, &kv) && !iv_sign(kv))) {
		cv iv0;
		if (!const_int(c, init, &kv) && KIND(init) != K_FLT)
			ctil_error(form, "MAKE-ARRAY at run time needs a constant :initial-element");
		iv0 = lw(c, init, 1);
		emit(c, "for (int64_t %s_i = 0; %s_i < (int64_t)(sizeof %s / sizeof %s[0]); %s_i++) %s[%s_i] = %s;", name,
		     name, name, name, name, name, name, conv(c, iv0, t->elem, form));
	}
	return CV(name, t);
}
