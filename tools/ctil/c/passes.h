/* passes.h - what the files of ctil's lowering share
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef CTIL_PASSES_H
#define CTIL_PASSES_H

#include "engine.h"
#include "gpudisp.h"
#include "pass.h"
#include "value.h"

/* ---- weak sections & held-lock :never checks (tools/ctil/src/passlock.lisp) ---------------------------- */
/* ---- the facts of a body, for the plan of an independent loop (lw_independent) -------------------
 * Counts, not judgements: the operations a body does by class, as the lowering meets them, with their
 * types (an element's width). Each count is at the depth of the inner loops of no constant count around
 * it (0, 1, 2 for two or more); an inner DOTIMES of a constant count multiplies instead. A call adds the
 * callee's own facts (the spec's, counted when it was lowered). The plan engine (tools/ctil/src/plancore.lisp)
 * prices them; the classes are its +PLNK-...+ codes, in the same order. */
enum {
	PF_ALU, PF_MUL, PF_DIV, PF_SHIFT, PF_BRANCH,
	PF_LOAD8, PF_LOAD16, PF_LOAD32, PF_LOAD64, PF_STORE8, PF_STORE16, PF_STORE32, PF_STORE64,
	PF_FADD, PF_FMUL, PF_FDIV, PF_CALL, PF_HOST, PF_LOOP, PF_WIDE, PF_CLASSES
};
#define PF_DEPTHS 3
typedef struct pfacts {
	uint32_t n[PF_CLASSES][PF_DEPTHS];
	uint32_t wmax; /* the widest value met, in bits (64 at most) */
} pfacts;
/* ---- independent loops: workers and lanes (docs/ctil.md, "Independent loops") ---------------------------
 *
 * (dotimes (i n) (declare (independent)) body): the description says that no iteration reads what another
 * writes, and that the body leaves only by its end. The plans that map such a loop onto the host:
 *
 *   serial   the ordinary loop
 *   lanes    a leaf body (no loop, no call of a Lisp function or a host function: arithmetic, arrays,
 *            slots) is one C loop that the C compiler is told to vectorise without a dependence check
 *            (CTIL_LANES, ctilrt.h: clang's vectorize(assume_safety), GCC's ivdep): the host's vector width
 *            from the build's -march (AVX2: 8 lanes of 32 bits, SSE2: 4, NEON: 4)
 *   workers  the body becomes a C function of (context, i), the context a struct of the outer variables it
 *            reads, by value; the resolute's workers run the iterations (CTIL_PAR_FOR: the unix resolute's
 *            pool, ctil's own in an engine, engine.h; without one, a C loop). (par-worker) in the body is
 *            the worker's number, below +par-workers-max+, for the state each worker keeps of its own
 *   split    n < T ? (serial or lanes) : workers, both emitted
 *
 * lower.c decides none of it by cost. It lowers the body as the ordinary loop and counts its facts as it
 * goes (pf_...: the operations by class and depth, the calls with what their callees do), then asks the
 * plan engine (plancore, tools/ctil/src/plancore.lisp, through ctil_engines[]) with them, the leaf, the nesting,
 * the count and the context's bytes. ctil1 has no engine: its plan is the fixed one (a leaf: lanes; the
 * outermost other: workers; else serial), the bootstrap of the engines' own loops.
 *
 * The body may not assign an outer variable (a copy would take the write) or leave the loop: both are
 * refused with the form. ctil --independent serial|workers|lanes|all (default all) limits the plans, to
 * measure each (the speed of a plan against the ordinary loop): a plan it does not allow is serial, a
 * split's half it does not allow is serial. ctil --plan-debug says each loop's facts and plan on stderr. */

enum { PLAN_SERIAL, PLAN_LANES, PLAN_WORKERS, PLAN_SPLIT, PLAN_GPU }; /* plancore's +PLNK-...+ */
#define GPU_MAX_TARGETS 8
/* plancore's +PLNK-FLAG-...+: why a body cannot be a GPU kernel, or that it is one (kern.inc) */
#define PLNK_FLAG_F64       1u
#define PLNK_FLAG_STRUCT    2u
#define PLNK_FLAG_GLOBAL    4u
#define PLNK_FLAG_NO_KERNEL 8u
#define PLNK_FLAG_INDIRECT  16u
#define PLNK_FLAG_INT64     32u
#define PLNK_FLAG_KERNEL    64u
#define GPU_MAX_BUFS 32
#define GPU_MAX_SCALARS 32
/* a buffer of a kernel: an array a global holds (KB_GLOBAL), a slot of the struct a global holds (KB_SLOT, an
 * engine's store), a variable around the loop (KB_LOCAL) */
enum { KB_GLOBAL, KB_SLOT, KB_LOCAL };
typedef struct {
	uint8_t kind;
	L sym;       /* the global, or the variable */
	L sname;     /* KB_SLOT: the struct, and SLOT its slot (else NIL and -1) */
	int slot;
	char *c_expr; /* the host array, as C */
	lt *arr_t;
	lt *elem_t;
	uint8_t elem_bytes;
	uint8_t signed_elem;
	uint8_t is_float;
	uint8_t read;
	uint8_t write;
	uint8_t slice_n; /* 1 when every pass-1 access indexes exact gid (0..n-1): runtime stages min(n, len) */
} gpu_buf_info;
/* a parameter of a kernel: a variable around the loop (KS_CAPT, a field of the workers' context), a global
 * (KS_GLOBAL) or a slot of the struct a global holds (KS_SLOT), at its address */
enum { KS_CAPT, KS_GLOBAL, KS_SLOT };
typedef struct {
	uint8_t kind;
	L sym;
	L sname;
	int slot;
	char *c_field; /* KS_CAPT */
	char *c_addr;  /* KS_GLOBAL, KS_SLOT: a constant expression */
	lt *t;
	uint8_t size_bytes;
	uint8_t signed_val;
	uint8_t is_bool;
	uint8_t is_float;
	uint8_t word_count;
} gpu_scalar_info;
typedef struct {
	gpu_buf_info bufs[GPU_MAX_BUFS];
	int nbufs;
	gpu_scalar_info scalars[GPU_MAX_SCALARS];
	int nscalars;
	int scalar_words;
	int spill;
	uint32_t flags;
	const char *why; /* PLNK_FLAG_NO_KERNEL: what the kernel lowering refused, at WHY_FORM */
	L why_form;
	uint64_t key; /* PLNK_FLAG_KERNEL: the required target's ctil_gpu_kernel_key */
	int ntargets;
	char target_name[GPU_MAX_TARGETS][24];
	uint8_t target_ok[GPU_MAX_TARGETS];
	uint64_t target_key[GPU_MAX_TARGETS];
} gpu_loop_info;
/* the form lowered in FORM's place (a loop's rewrite, a LET*'s fusion): a GPU kernel walks what the C lowered
 * (kern.inc) */
#define MEMO_LOWERED_AS 30
#define RG_MEMO 40 /* memo_get tag: a DOTIMES form -> its recognition (NIL: none) */
/* ---- recognition (tools/ctil/src/passrecog.lisp) ---------------------------------------------------- */

L pass_wait_hoist(fctx *c, L body);
L core_value(const char *name);
void pass_weak_check(fctx *c, L lock, L body, L fsym);
cv lw_weak_section(fctx *c, L form, int want);
void refuse_lock_nevers(L *esyms, int nent);
extern pfacts *pf_cur;
extern int pf_depth;
extern uint32_t pf_mult;
uint32_t pf_sat(uint64_t x);
void pf_add(int cls, uint64_t n);
void pf_merge(const pfacts *from, int depth);
void assign_spec_sections(spec **esps, L *ecnames, int nent);
extern L indep_memos;
extern L all_memo_arrs;
extern int indep_in_worker;
int gpu_epoch_enabled(void);
const char *gpu_epoch_for(L sym, int slot, L form);
const char *gpu_epoch_of_form(fctx *c, L af, L fenv);
void indep_record_memos(L memos);
int indep_is_memo_arr(fctx *c, L af, L fenv);
cv lw_atomic_aref(fctx *c, L form, int set);
int host_word_bits_now(void);
extern L host_vars_sym;
extern int host_vars_known;
L host_vars_list(void);
extern sbuf host_structs_out;
extern sbuf os_externs_out;
extern int used_os_errno;
void os_externs_reset(void);
extern L host_abi_sym, host_abi_head;
lt *type_of_value(L v, L form);
int pg_info(L fsym, int *arg, int *bits);
int pass_exits(fctx *c, L form);
L pass_paged(fctx *c, L form);
L paged_scope_rewrite(fctx *c, L form);
cv lw_paged_prim(fctx *c, L form, int *handled);
int kw_is(L x, nview name);
extern L s_ieee_dir;
L pass_ieee_dir(fctx *c, L form, int flags);
cv lw_ieee_dir(fctx *c, L form);
cv lw_ieee(fctx *c, L form, int *handled);
int tree_has(L x, L s);
L copy_tree_loc(L x);
L pass_loop(fctx *c, L form);
int lu_has_tagbody(L forms);
cv lw_loop_prim(fctx *c, L form, int *handled);
int vf_size(L x);
int vf_memq(L x, L l);
int vf_effect_prim(const char *n);
L vf_bind_ll(L ll, L bound);
int vf_pure(L form, L fenv, L bound, int depth);
L pass_let(fctx *c, L form);
int64_t seq_i64_of(L x, L form);
int seq_cl_op(L x, nview nv);
L pass_seq_let(fctx *c, L form);
L pass_seq_or(fctx *c, L form);
L pass_seq_find_pos_bool(fctx *c, L expr);
L pass_seq_op(fctx *c, L form);
cv lw_seq_prim(fctx *c, L form, int want, int *handled);
L pass_promo(fctx *c, L form);
const struct ctil_engine_entry *plan_entry(const char *name);
extern uint32_t gpu_cal_wg_size;
extern uint32_t gpu_cal_nslots;
extern uint32_t gpu_cal_nkernels;
void plan_calibrate_gpu(void);
int plan_gpu_ok(void);
uint32_t lt_bytes(lt *t);
void sb_add_depth(sbuf *dst, const char *src, int depth);
extern L indep_reds;
extern L indep_greds;
extern sbuf *par_out;
extern int par_count;
int indep_decl(L body);
int indep_leaf(L form, L fenv, int depth);
void indep_outline(fctx *c, L form, L lvar, L body, L capt, lt *it,
			  char **out_fname, char **out_ctx, char **out_sname);
uint64_t pf_sum_ops(const pfacts *f);
cv lw_independent(fctx *c, L form, int want);
L flet_lift(fctx *c, L form, int labels);
cv lw_values(fctx *c, L form);
cv lw_mvb(fctx *c, L form, int want);
cv lw_mv_prog1(fctx *c, L form, int want);
cv lw_mv_ref(fctx *c, L form);
cv lw_local_array(fctx *c, L form);
int text_host_p(L op);
int text_form_p(L f);
L text_rewrite(L forms);
cv lw_text_prim(fctx *c, L form, const char *n, nview nv, int *handled);
extern L addr_entries;
int addr_entry_has(L sym);
char *c_string(L s);
cv lw_host_prim(fctx *c, L form, int *handled);
cv lw_layout_prim(fctx *c, L form, int *handled);
cv lw_env_prim(fctx *c, L form, int *handled);
L getprop(L sym, const char *ind);
char *c_ident_case(const char *s, int upper);
char *u_dec_lit(uint64_t v);
void lowered_as(L form, L r);
int core_sym(L s, nview name);
L cl_sym(const char *name);
L copy_loc(L dst, L src);
extern sbuf part0_defs;
int leaf_same(L a, L b, lt *t);
int core_list_has(const char *varname, L sym);
int core_alist_u32(const char *varname, L sym, uint32_t *out);
L pass_assign_parts(int nparts, uint64_t part0_bytes, L specs);
void emit_parts(FILE *out, lowered *p);
void kn_inspect(fctx *c, L form, L lvar, lt *it, L body, gpu_loop_info *gi);
void kn_emit_core(fctx *c, L form, L lvar, L body, L capt, lt *it, const char *nv, gpu_loop_info *gi,
			 const pfacts *pf, uint64_t gpu_launch, uint64_t gpu_per, uint64_t gpu_lat, uint64_t cpu_per,
			 int multi_target, const char *serial_c, int base_ind, int small_plan,
			 uint64_t cpu_small_mc, uint64_t cpu_wrk_start_mc, uint64_t cpu_wrk_per_mc, uint32_t wrk_avail);
void kn_emit(fctx *c, L form, L lvar, L body, L capt, lt *it, const char *nv, gpu_loop_info *gi, const pfacts *pf,
		    uint64_t gpu_launch, uint64_t gpu_per, uint64_t gpu_lat, uint64_t cpu_per);
void pass_recog_check(fctx *c, L form);
L pass_recog_rewrite(fctx *c, L form, int apply);

#endif
