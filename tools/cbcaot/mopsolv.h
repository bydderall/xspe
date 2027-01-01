/* mopsolv.h - minimal portable sparse-page resolute header for build-time MOP-SOLVE.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included by ctil-emitted per-ISA adapters (tools/cbcaot/mops/src/<name>.c, --prefix mop)
 * and the single ctil-emitted Lisp solver core (tools/cbcaot/mopsolv_core.c, --prefix mops
 * with -DMOPSOLV_CORE) via `-R mopsolv`. Pure ISO C99, zero OS-specific APIs.
 */
#ifndef XSPE_CBCAOT_MOPSOLV_H
#define XSPE_CBCAOT_MOPSOLV_H

#include <stddef.h>
#include <stdint.h>

/* ---- Sparse-page resolute (defined once in mopsolv_rt.c under prefix mop_) ---- */

uint8_t mop_host_mem_read8(uint32_t ea);
void mop_host_mem_write8(uint32_t ea, uint8_t v);
uint8_t mop_host_wmem_read8(uint64_t ea);
void mop_host_wmem_write8(uint64_t ea, uint8_t v);

#ifndef MOPSOLV_CORE
uint16_t mop_host_mem_read16(uint32_t ea);
uint32_t mop_host_mem_read32(uint32_t ea);
uint64_t mop_host_mem_read64(uint32_t ea);
mop_u128 mop_host_mem_read128(uint32_t ea);
void mop_host_mem_write16(uint32_t ea, uint16_t v);
void mop_host_mem_write32(uint32_t ea, uint32_t v);
void mop_host_mem_write64(uint32_t ea, uint64_t v);
void mop_host_mem_write128(uint32_t ea, mop_u128 v);
void mop_host_mem_get(uint8_t *dst, uint32_t ea, uint32_t n);
void mop_host_mem_put(const uint8_t *src, uint32_t ea, uint32_t n);
uint32_t mop_host_mem_cas32(uint32_t ea, uint32_t oldv, uint32_t newv);
uint64_t mop_host_mem_cas64(uint32_t ea, uint64_t oldv, uint64_t newv);
void mop_host_mem_zero(uint32_t ea, uint32_t n);
void mop_host_mem_move(uint32_t dst, uint32_t src, uint32_t n);
uint64_t mop_host_mem_hash(uint32_t ea, uint32_t n);
void mop_host_mem_alias(uint64_t ea);
uint8_t mop_host_mem_is_identity(void);
uint8_t mop_host_mem_plain_p(uint32_t ea, uint32_t len, uint8_t write);
int32_t mop_host_mem_guard(uint32_t ea, uint32_t size, uint8_t on);

void mop_host_wmem_reserve(uint8_t bits);
uint8_t mop_host_wmem_is_identity(void);
uint16_t mop_host_wmem_read16(uint64_t ea);
uint32_t mop_host_wmem_read32(uint64_t ea);
uint64_t mop_host_wmem_read64(uint64_t ea);
mop_u128 mop_host_wmem_read128(uint64_t ea);
void mop_host_wmem_write16(uint64_t ea, uint16_t v);
void mop_host_wmem_write32(uint64_t ea, uint32_t v);
void mop_host_wmem_write64(uint64_t ea, uint64_t v);
void mop_host_wmem_write128(uint64_t ea, mop_u128 v);
void mop_host_wmem_alias(uint64_t to, uint64_t from, uint64_t size);
void mop_host_wmem_unalias(uint64_t to, uint64_t size);
void mop_host_wmem_share_zero(uint64_t from, uint64_t size);
void mop_host_wmem_unshare(uint64_t from, uint64_t size);
void mop_host_wmem_zero(uint64_t to, uint64_t size);
void mop_host_wmem_copy_from_flat(uint64_t dst, uint32_t src, uint32_t n);
void mop_host_wmem_copy_to_flat(uint32_t dst, uint64_t src, uint32_t n);
uint8_t mop_host_wmem_cas8(uint64_t ea, uint8_t oldv, uint8_t newv);
uint16_t mop_host_wmem_cas16(uint64_t ea, uint16_t oldv, uint16_t newv);
uint32_t mop_host_wmem_cas32(uint64_t ea, uint32_t oldv, uint32_t newv);
uint32_t mop_host_wmem_load32(uint64_t ea);
uint64_t mop_host_wmem_cas64(uint64_t ea, uint64_t oldv, uint64_t newv);
uint8_t mop_host_wmem_cas128(uint64_t ea, uint64_t oldlo, uint64_t oldhi, uint64_t newlo, uint64_t newhi);
uint8_t mop_host_wmem_rmw8(uint64_t ea, uint8_t op, uint8_t v, uint8_t ord);
uint16_t mop_host_wmem_rmw16(uint64_t ea, uint8_t op, uint16_t v, uint8_t ord);
uint32_t mop_host_wmem_rmw32(uint64_t ea, uint8_t op, uint32_t v, uint8_t ord);
uint64_t mop_host_wmem_rmw64(uint64_t ea, uint8_t op, uint64_t v, uint8_t ord);
mop_u128 mop_host_wmem_cmpxchg128(uint64_t ea, mop_u128 v, mop_u128 c, uint8_t ord);
uint8_t mop_host_wmem_plain_p(uint64_t ea, uint64_t len, uint8_t write);
int32_t mop_host_wmem_guard(uint64_t ea, uint64_t size, uint8_t on);

void mop_host_fmem_share(uint32_t from, uint32_t size);
void mop_host_fmem_display(uint32_t from, uint32_t size);
void mop_host_fmem_alias(uint32_t to, uint32_t from, uint32_t size);
void mop_host_fmem_unalias(uint32_t to, uint32_t size);
void mop_host_line_lock(uint64_t ea);
void mop_host_line_unlock(uint64_t ea);
uint64_t mop_host_page_size(void);

/* Minimal host stubs any ISA step function may reference */
void mop_host_write_string(const char *s);
void mop_host_write_hex(uint64_t v, uint32_t digits);
void mop_host_write_udec(uint64_t v);
void mop_host_newline(void);
void mop_host_exit(int32_t code);
uint8_t mop_host_stop_requested(void);
uint64_t mop_host_a32_counter(void);
uint64_t mop_host_a64_counter(void);
uint64_t mop_host_timebase(void);
uint64_t mop_host_tsc(void);
uint64_t mop_host_now_ns(void);
uint64_t mop_host_monotonic_ns(void);
uint32_t mop_host_argc(void);
uint32_t mop_host_argv_len(uint32_t i);
uint8_t mop_host_argv_byte(uint32_t i, uint32_t j);
#endif /* !MOPSOLV_CORE */

/* ---- Minimal I/O, stream, and sparse-page helpers for the Lisp solver core ---- */

uint64_t mop_host_mop_random(uint32_t bits);
void mop_host_mop_push(uint64_t w);
void mop_host_mop_push_str(const char *s);
void mop_host_mop_solve(void);
uint64_t mop_host_mop_word_at(uint32_t idx);
uint32_t mop_host_mop_nwords(void);
uint8_t mop_host_mop_str_byte(uint32_t sidx, uint32_t pos);
uint32_t mop_host_mop_pages(void);
void mop_host_mop_forget_pages(void);
void mop_host_mop_reset_mem(void);
void mop_host_mop_out_str(const char *s);
void mop_host_mop_out_str_idx(uint32_t sidx);
void mop_host_mop_out_str_up(uint32_t sidx);
void mop_host_mop_out_u64(uint64_t v);
void mop_host_mop_out_s64(int64_t v);
void mop_host_mop_out_char(uint8_t ch);
void mop_host_mop_trap(const char *msg);

/* Callbacks emitted by MOP-SOLVE (*mop-emit-c* = t) into each per-ISA C file */
void mop_mop_isa_make(void);
void mop_mop_isa_start(uint64_t a);
void mop_mop_isa_others(void);
uint64_t mop_mop_isa_get_reg(uint32_t k);
void mop_mop_isa_set_reg(uint32_t k, uint64_t v);
uint32_t mop_mop_isa_step(void);
uint64_t mop_mop_isa_pc(void);
void mop_mop_run(void);

/* Entry points emitted once by ctil into mopsolv_core.c (--prefix mops) */
void mops_mop_solve_run(void);
uint64_t mops_mop_random(uint32_t bits);

/* When compiling mopsolv_core.c (--prefix mops), route host calls to mop_* resolute & ISA callbacks
 * so mops_state never collides with each per-ISA file's mop_state. */
#ifdef MOPSOLV_CORE
#define mops_host_mem_read8        mop_host_mem_read8
#define mops_host_mem_write8       mop_host_mem_write8
#define mops_host_wmem_read8       mop_host_wmem_read8
#define mops_host_wmem_write8      mop_host_wmem_write8
#define mops_host_mop_word_at      mop_host_mop_word_at
#define mops_host_mop_nwords       mop_host_mop_nwords
#define mops_host_mop_str_byte     mop_host_mop_str_byte
#define mops_host_mop_pages        mop_host_mop_pages
#define mops_host_mop_forget_pages mop_host_mop_forget_pages
#define mops_host_mop_reset_mem    mop_host_mop_reset_mem
#define mops_host_mop_out_str      mop_host_mop_out_str
#define mops_host_mop_out_str_idx  mop_host_mop_out_str_idx
#define mops_host_mop_out_str_up   mop_host_mop_out_str_up
#define mops_host_mop_out_u64      mop_host_mop_out_u64
#define mops_host_mop_out_s64      mop_host_mop_out_s64
#define mops_host_mop_out_char     mop_host_mop_out_char
#define mops_host_mop_trap         mop_host_mop_trap
#define mops_host_mop_isa_make     mop_mop_isa_make
#define mops_host_mop_isa_start    mop_mop_isa_start
#define mops_host_mop_isa_others   mop_mop_isa_others
#define mops_host_mop_isa_get_reg  mop_mop_isa_get_reg
#define mops_host_mop_isa_set_reg  mop_mop_isa_set_reg
#define mops_host_mop_isa_step     mop_mop_isa_step
#define mops_host_mop_isa_pc       mop_mop_isa_pc
#endif

#endif /* XSPE_CBCAOT_MOPSOLV_H */
