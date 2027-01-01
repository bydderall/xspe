/* none.c - what btil does without: the parts of ctil its C calls that the bootstrap has none of (tools/ctil/c has
 * them). Each does nothing here: no bytecode, no natives, no engine run as C, no kept answer, no profile, no --time.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "engine.h"
#include "pass.h"

#include <string.h>

/* bc.inc */
void bc_mark_proto(uint32_t id) { (void)id; }
void bc_post_gc(void) {}

/* natives.c: the prelude's (%native-eval 'name) leaves NAME its Lisp definition */
native_fn native_of(L fn, int *values)
{
	(void)fn, (void)values;
	return NULL;
}
void native_ht_clear(void) {}
static L p_native_eval(L args, L form)
{
	(void)form;
	return car(args);
}
void builtin_natives_init(void) { defprim("%NATIVE-EVAL", p_native_eval, 1, 1); }

/* engine.c: (%engine 'name) says where the entries of NAME are (engfile.c), and they run as Lisp */
const struct ctil_engine *const ctil_engines[] = {0};
static L p_engine(L args, L form)
{
	engine_note_file(car(args), form);
	return NIL;
}
void engine_init(void) { defprim("%ENGINE", p_engine, 1, 1); }

/* digest.c, runcache.c: nothing is kept, so no input is noted */
void ctil_note_load(const char *path, const void *bytes, size_t n) { (void)path, (void)bytes, (void)n; }
void ctil_note_file(const char *path) { (void)path; }
void ctil_note_setting(const char *name, const char *value) { (void)name, (void)value; }
void ctil_note_pkg_file(const char *path, const void *bytes, size_t n, const void *struct_bytes, size_t sn)
{
	(void)path, (void)bytes, (void)n, (void)struct_bytes, (void)sn;
}
void ctil_note_pkg_lookup(const char *pkg_name, const char *sym_name, const char *home_name, int status)
{
	(void)pkg_name, (void)sym_name, (void)home_name, (void)status;
}
void ctil_read_form_begin(void) {}
void ctil_read_pkg_save(ctil_read_pkg_state *st) { memset(st, 0, sizeof *st); }
void ctil_read_pkg_restore(const ctil_read_pkg_state *st) { (void)st; }
long ctil_form_seg(void) { return -1; }
void ctil_form_file_start(long seg, const void *buf) { (void)seg, (void)buf; }
void ctil_form_file_end(long seg) { (void)seg; }
long ctil_form_begin(long seg, const void *bytes, size_t n)
{
	(void)seg, (void)bytes, (void)n;
	return -1;
}
void ctil_form_end(long prev) { (void)prev; }
void ctil_form_def(L sym) { (void)sym; }
void runcache_wrote(const char *path) { (void)path; }

/* worker.c, prof.c, timing.c */
void worker_fail(const char *msg) { (void)msg; }
int prof_on;
volatile int prof_n;
L prof_stack[PROF_DEPTH];
int ctil_time_on;
void ctil_memory_note(const char *step) { (void)step; }
void ctil_time_note(const char *step, const char *what, uint64_t us) { (void)step, (void)what, (void)us; }

/* pass.h: each form is lowered the plain way */
int pass_form(fctx *c, L form, int want, cv *out) { (void)c, (void)form, (void)want, (void)out; return 0; }
L pass_body(fctx *c, L body) { (void)c; return body; }
const char *pass_mv_struct(const lt *t) { (void)t; return "void"; }
lt *pass_mv_join(lt *a, lt *b) { (void)a, (void)b; return lt_k(LT_NONE); }
char *pass_mv_conv(fctx *c, cv v, lt *t, L form)
{
	(void)c, (void)v, (void)t;
	ctil_error(form, "btil lowers no multiple values");
}
void pass_args(fctx *c, L fsym, L forms) { (void)c, (void)fsym, (void)forms; }
int pass_call(fctx *c, spec *s, cv *v, lt **plt, int n, char *t, L form)
{
	(void)c, (void)s, (void)v, (void)plt, (void)n, (void)t, (void)form;
	return 0;
}
int pass_host_call(fctx *c, L h, L form, cv *v, int n, cv *out)
{
	(void)c, (void)h, (void)form, (void)v, (void)n, (void)out;
	return 0;
}
char *pass_load(fctx *c, L af, const char *lv, lt *elem) { (void)c, (void)af, (void)lv, (void)elem; return NULL; }
int pass_store(fctx *c, L af, const char *lv, const char *e, lt *elem)
{
	(void)c, (void)af, (void)lv, (void)e, (void)elem;
	return 0;
}
void pass_stored(fctx *c, L af) { (void)c, (void)af; }
void pass_bind(fctx *c, var *v, L init) { (void)c, (void)v, (void)init; }
void pass_fn_begin(spec *s) { (void)s; }
void pass_fn_pass(spec *s) { (void)s; }
void pass_fn_done(spec *s) { (void)s; }
void pass_fn_end(void) {}
void pass_spec_done(spec *s) { (void)s; }

/* no fact is counted */
static const pf_at nowhere;
void pf_mem(lt *t, int store) { (void)t, (void)store; }
void pf_mod(L form, int n) { (void)form, (void)n; }
void pf_form(L form, int handled, lt *t) { (void)form, (void)handled, (void)t; }
void pf_host(void) {}
void pf_call(const spec *s) { (void)s; }
void pass_cg_call(spec *caller, spec *callee, int has_const_arg)
{
	(void)caller, (void)callee, (void)has_const_arg;
}
pf_at pf_loop(uint64_t count) { (void)count; return nowhere; }
pf_at pf_tagbody(int ntags) { (void)ntags; return nowhere; }
void pf_next_loop(uint64_t count) { (void)count; }
void pf_leave(pf_at at) { (void)at; }
struct pfacts *pf_save(void) { return NULL; }
void pf_restore(struct pfacts *f) { (void)f; }

/* no host's variable, no thread's, no saved state; a global declares its type */
lt *pass_type(L spec) { (void)spec; return NULL; }
const char *pass_struct_cname(L sname) { (void)sname; return NULL; }
char *pass_field_cname(L sname, L slot) { (void)sname, (void)slot; return NULL; }
int pass_struct(L name, const char *def) { (void)name, (void)def; return 0; }
int pass_gvar_name(gvar *g) { (void)g; return 0; }
lt *pass_gvar_type(gvar *g, L ty, L form)
{
	if (ty == NIL)
		ctil_error(form, "declaim the type of %s: btil takes none from a value", SYM_NAME(g->sym));
	return NULL;
}
int pass_in_state(const gvar *g) { (void)g; return 0; }

/* one engine, as one C file */
L pass_entries(void) { ctil_error(ABSENT, "btil lowers an engine alone (--engine)"); }
void pass_program_begin(void) {}
int pass_program(FILE *out, lowered *p) { (void)out, (void)p; return 0; }
void pass_mark(void) {}
const char *pass_entry_abi(const lowered *p, int k) { (void)p, (void)k; return ""; }
const char *pass_spec_attr(const spec *s) { (void)s; return ""; }
const char *pass_gvar_align(const gvar *g, char *buf, size_t n) { (void)g, (void)buf, (void)n; return ""; }
void pass_includes(FILE *out) { (void)out; }
void pass_preamble(FILE *out) { fputc('\n', out); }
int pass_gvar(FILE *out, sbuf *ginit, const gvar *g, const char *storage)
{
	(void)out, (void)ginit, (void)g, (void)storage;
	return 0;
}
void pass_tls(FILE *out) { (void)out; }
int pass_zeroed(sbuf *ginit, const gvar *g) { (void)ginit, (void)g; return 0; }
void pass_constructor(FILE *out, sbuf *ginit) { (void)out, (void)ginit; }
int pass_engine_loops(FILE *out) { (void)out; return 0; }
