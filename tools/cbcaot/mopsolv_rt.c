/* mopsolv_rt.c - minimal portable ISO C99 sparse-page resolute for build-time MOP-SOLVE.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Provides only the sparse 4 KiB page-table guest memory, descriptor stream buffer,
 * and atomic file output needed by the ctil-lowered Lisp solver core (src/rec/mopsolv.lisp
 * -> mopsolv_core_objs) and per-ISA step adapters (tools/cbcaot/mops/src/<name>.c).
 *
 * Pure ISO C99 with zero OS dependencies (Linux, FreeBSD, macOS, Windows MSVC/MinGW).
 */
#define CTIL_PREFIX mop
#define CTIL_ENV_PREFIX "MOP_"

#include <inttypes.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "ctilrt.h"
#include "mopsolv.h"

/* ============================================================================
 * 1. Sparse 4 KiB page-table guest memory (matches src/core/mem.lisp)
 * ============================================================================ */

#define MOP_LOW_PAGES  16u
#define MOP_HT_SIZE    16384u
#define MOP_HT_MASK    (MOP_HT_SIZE - 1u)
#define MOP_POOL_CHUNK 64u
#define MOP_MAX_CHUNKS 128u /* up to 8192 pages = 32 MiB max (<= 50% of MOP_HT_SIZE) */

struct mop_page_slot {
	uint64_t pn;
	uint8_t *data;
	uint8_t used;
};

struct mop_space {
	uint8_t low[MOP_LOW_PAGES][4096];
	uint8_t low_present[MOP_LOW_PAGES];
	struct mop_page_slot ht[MOP_HT_SIZE];
	uint8_t *chunks[MOP_MAX_CHUNKS];
	uint32_t nchunks;
	uint32_t pool_used;
	uint32_t low_count;
	uint32_t hi_count;
};

static struct mop_space g_mem32;
static struct mop_space g_mem64;
static uint64_t g_wmem_mask = UINT64_MAX;

static uint8_t *mop_alloc_page(struct mop_space *sp)
{
	uint32_t ci = sp->pool_used / MOP_POOL_CHUNK;
	uint32_t off = sp->pool_used % MOP_POOL_CHUNK;
	if (ci >= MOP_MAX_CHUNKS) {
		fprintf(stderr, "mopsolv: sparse page pool exhausted (%u pages)\n", sp->pool_used);
		exit(1);
	}
	if (!sp->chunks[ci]) {
		sp->chunks[ci] = (uint8_t *)calloc((size_t)MOP_POOL_CHUNK * 4096u, 1u);
		if (!sp->chunks[ci]) {
			fprintf(stderr, "mopsolv: out of memory allocating page chunk\n");
			exit(1);
		}
		if (ci >= sp->nchunks)
			sp->nchunks = ci + 1u;
	}
	sp->pool_used++;
	{
		uint8_t *p = sp->chunks[ci] + (size_t)off * 4096u;
		memset(p, 0, 4096u);
		return p;
	}
}

static uint8_t *mop_space_page(struct mop_space *sp, uint64_t ea)
{
	uint64_t pn = ea >> 12;
	uint32_t idx;
	if (pn < MOP_LOW_PAGES) {
		if (!sp->low_present[pn]) {
			sp->low_present[pn] = 1u;
			sp->low_count++;
		}
		return sp->low[pn];
	}
	idx = (uint32_t)((pn ^ (pn >> 13) ^ (pn >> 27)) & MOP_HT_MASK);
	for (;;) {
		struct mop_page_slot *s = &sp->ht[idx];
		if (!s->used) {
			s->used = 1u;
			s->pn = pn;
			s->data = mop_alloc_page(sp);
			sp->hi_count++;
			return s->data;
		}
		if (s->pn == pn)
			return s->data;
		idx = (idx + 1u) & MOP_HT_MASK;
	}
}

static void mop_space_forget(struct mop_space *sp)
{
	if (sp->low_count + sp->hi_count > 2048u) {
		memset(sp->ht, 0, sizeof sp->ht);
		sp->hi_count = 0u;
		sp->pool_used = 0u;
	}
}

static void mop_space_reset(struct mop_space *sp)
{
	memset(sp->low, 0, sizeof sp->low);
	memset(sp->low_present, 0, sizeof sp->low_present);
	memset(sp->ht, 0, sizeof sp->ht);
	sp->low_count = 0u;
	sp->hi_count = 0u;
	sp->pool_used = 0u;
}

uint32_t CTIL_N(host_mop_pages)(void)
{
	return g_mem32.low_count + g_mem32.hi_count + g_mem64.low_count + g_mem64.hi_count;
}

void CTIL_N(host_mop_forget_pages)(void)
{
	mop_space_forget(&g_mem32);
	mop_space_forget(&g_mem64);
}

void CTIL_N(host_mop_reset_mem)(void)
{
	mop_space_reset(&g_mem32);
	mop_space_reset(&g_mem64);
}

/* ---- ctilrt.h required hooks ---- */

#if defined(__GNUC__) || defined(__clang__)
__attribute__((noreturn))
#elif defined(_MSC_VER)
__declspec(noreturn)
#endif
void CTIL_N(trap)(const char *what, const char *where)
{
	fprintf(stderr, "mopsolv trap: %s (%s)\n", what ? what : "", where ? where : "");
	exit(1);
}

#if defined(__GNUC__) || defined(__clang__)
__attribute__((noreturn))
#elif defined(_MSC_VER)
__declspec(noreturn)
#endif
void mops_trap(const char *what, const char *where)
{
	CTIL_N(trap)(what, where);
}

void *CTIL_N(valloc)(size_t bytes)
{
	void *p = calloc(1u, bytes ? bytes : 1u);
	if (!p) {
		fprintf(stderr, "mopsolv: valloc(%zu) failed\n", bytes);
		exit(1);
	}
	return p;
}

void *mops_valloc(size_t bytes)
{
	return CTIL_N(valloc)(bytes);
}

/* ---- Flat 32-bit big-endian host_mem_* ---- */

uint8_t CTIL_N(host_mem_read8)(uint32_t ea)
{
	return mop_space_page(&g_mem32, (uint64_t)ea)[ea & 4095u];
}

void CTIL_N(host_mem_write8)(uint32_t ea, uint8_t v)
{
	mop_space_page(&g_mem32, (uint64_t)ea)[ea & 4095u] = v;
}

uint16_t CTIL_N(host_mem_read16)(uint32_t ea)
{
	return (uint16_t)(((uint32_t)CTIL_N(host_mem_read8)(ea) << 8) |
			  (uint32_t)CTIL_N(host_mem_read8)((uint32_t)(ea + 1u)));
}

uint32_t CTIL_N(host_mem_read32)(uint32_t ea)
{
	return ((uint32_t)CTIL_N(host_mem_read16)(ea) << 16) |
	       (uint32_t)CTIL_N(host_mem_read16)((uint32_t)(ea + 2u));
}

uint64_t CTIL_N(host_mem_read64)(uint32_t ea)
{
	return ((uint64_t)CTIL_N(host_mem_read32)(ea) << 32) |
	       (uint64_t)CTIL_N(host_mem_read32)((uint32_t)(ea + 4u));
}

CTIL_N(u128) CTIL_N(host_mem_read128)(uint32_t ea)
{
	uint64_t hi = CTIL_N(host_mem_read64)(ea);
	uint64_t lo = CTIL_N(host_mem_read64)((uint32_t)(ea + 8u));
	return CTIL_N(mk128)(hi, lo);
}

void CTIL_N(host_mem_write16)(uint32_t ea, uint16_t v)
{
	CTIL_N(host_mem_write8)(ea, (uint8_t)(v >> 8));
	CTIL_N(host_mem_write8)((uint32_t)(ea + 1u), (uint8_t)(v & 0xFFu));
}

void CTIL_N(host_mem_write32)(uint32_t ea, uint32_t v)
{
	CTIL_N(host_mem_write16)(ea, (uint16_t)(v >> 16));
	CTIL_N(host_mem_write16)((uint32_t)(ea + 2u), (uint16_t)(v & 0xFFFFu));
}

void CTIL_N(host_mem_write64)(uint32_t ea, uint64_t v)
{
	CTIL_N(host_mem_write32)(ea, (uint32_t)(v >> 32));
	CTIL_N(host_mem_write32)((uint32_t)(ea + 4u), (uint32_t)(v & 0xFFFFFFFFu));
}

void CTIL_N(host_mem_write128)(uint32_t ea, CTIL_N(u128) v)
{
	CTIL_N(host_mem_write64)(ea, CTIL_N(hi64)(v));
	CTIL_N(host_mem_write64)((uint32_t)(ea + 8u), CTIL_N(lo64)(v));
}

void CTIL_N(host_mem_get)(uint8_t *dst, uint32_t ea, uint32_t n)
{
	uint32_t i;
	for (i = 0; i < n; i++)
		dst[i] = CTIL_N(host_mem_read8)((uint32_t)(ea + i));
}

void CTIL_N(host_mem_put)(const uint8_t *src, uint32_t ea, uint32_t n)
{
	uint32_t i;
	for (i = 0; i < n; i++)
		CTIL_N(host_mem_write8)((uint32_t)(ea + i), src[i]);
}

uint32_t CTIL_N(host_mem_cas32)(uint32_t ea, uint32_t oldv, uint32_t newv)
{
	uint32_t cur = CTIL_N(host_mem_read32)(ea);
	if (cur == oldv)
		CTIL_N(host_mem_write32)(ea, newv);
	return cur;
}

uint64_t CTIL_N(host_mem_cas64)(uint32_t ea, uint64_t oldv, uint64_t newv)
{
	uint64_t cur = CTIL_N(host_mem_read64)(ea);
	if (cur == oldv)
		CTIL_N(host_mem_write64)(ea, newv);
	return cur;
}

void CTIL_N(host_mem_zero)(uint32_t ea, uint32_t n)
{
	uint32_t i;
	for (i = 0; i < n; i++)
		CTIL_N(host_mem_write8)((uint32_t)(ea + i), 0u);
}

void CTIL_N(host_mem_move)(uint32_t dst, uint32_t src, uint32_t n)
{
	uint32_t i;
	if (dst < src) {
		for (i = 0; i < n; i++)
			CTIL_N(host_mem_write8)((uint32_t)(dst + i), CTIL_N(host_mem_read8)((uint32_t)(src + i)));
	} else {
		for (i = n; i > 0u; i--)
			CTIL_N(host_mem_write8)((uint32_t)(dst + i - 1u), CTIL_N(host_mem_read8)((uint32_t)(src + i - 1u)));
	}
}

uint64_t CTIL_N(host_mem_hash)(uint32_t ea, uint32_t n)
{
	uint64_t h = UINT64_C(14695981039346656037);
	uint32_t i;
	for (i = 0; i < n; i++) {
		h ^= CTIL_N(host_mem_read8)((uint32_t)(ea + i));
		h *= UINT64_C(1099511628211);
	}
	return h;
}

void CTIL_N(host_mem_alias)(uint64_t ea) { (void)ea; }
uint8_t CTIL_N(host_mem_is_identity)(void) { return 0u; }
uint8_t CTIL_N(host_mem_plain_p)(uint32_t ea, uint32_t len, uint8_t write) { (void)ea; (void)len; (void)write; return 0u; }
int32_t CTIL_N(host_mem_guard)(uint32_t ea, uint32_t size, uint8_t on) { (void)ea; (void)size; (void)on; return -1; }

/* ---- Wide 64-bit little-endian host_wmem_* ---- */

void CTIL_N(host_wmem_reserve)(uint8_t bits)
{
	g_wmem_mask = (bits < 64u) ? ((UINT64_C(1) << bits) - 1u) : UINT64_MAX;
}

uint8_t CTIL_N(host_wmem_is_identity)(void) { return 0u; }

uint8_t CTIL_N(host_wmem_read8)(uint64_t ea)
{
	uint64_t a = ea & g_wmem_mask;
	return mop_space_page(&g_mem64, a)[a & 4095u];
}

void CTIL_N(host_wmem_write8)(uint64_t ea, uint8_t v)
{
	uint64_t a = ea & g_wmem_mask;
	mop_space_page(&g_mem64, a)[a & 4095u] = v;
}

uint16_t CTIL_N(host_wmem_read16)(uint64_t ea)
{
	return (uint16_t)((uint32_t)CTIL_N(host_wmem_read8)(ea) |
			  ((uint32_t)CTIL_N(host_wmem_read8)(ea + 1u) << 8));
}

uint32_t CTIL_N(host_wmem_read32)(uint64_t ea)
{
	return (uint32_t)CTIL_N(host_wmem_read16)(ea) |
	       ((uint32_t)CTIL_N(host_wmem_read16)(ea + 2u) << 16);
}

uint64_t CTIL_N(host_wmem_read64)(uint64_t ea)
{
	return (uint64_t)CTIL_N(host_wmem_read32)(ea) |
	       ((uint64_t)CTIL_N(host_wmem_read32)(ea + 4u) << 32);
}

CTIL_N(u128) CTIL_N(host_wmem_read128)(uint64_t ea)
{
	uint64_t lo = CTIL_N(host_wmem_read64)(ea);
	uint64_t hi = CTIL_N(host_wmem_read64)(ea + 8u);
	return CTIL_N(mk128)(hi, lo);
}

void CTIL_N(host_wmem_write16)(uint64_t ea, uint16_t v)
{
	CTIL_N(host_wmem_write8)(ea, (uint8_t)(v & 0xFFu));
	CTIL_N(host_wmem_write8)(ea + 1u, (uint8_t)(v >> 8));
}

void CTIL_N(host_wmem_write32)(uint64_t ea, uint32_t v)
{
	CTIL_N(host_wmem_write16)(ea, (uint16_t)(v & 0xFFFFu));
	CTIL_N(host_wmem_write16)(ea + 2u, (uint16_t)(v >> 16));
}

void CTIL_N(host_wmem_write64)(uint64_t ea, uint64_t v)
{
	CTIL_N(host_wmem_write32)(ea, (uint32_t)(v & 0xFFFFFFFFu));
	CTIL_N(host_wmem_write32)(ea + 4u, (uint32_t)(v >> 32));
}

void CTIL_N(host_wmem_write128)(uint64_t ea, CTIL_N(u128) v)
{
	CTIL_N(host_wmem_write64)(ea, CTIL_N(lo64)(v));
	CTIL_N(host_wmem_write64)(ea + 8u, CTIL_N(hi64)(v));
}

void CTIL_N(host_wmem_alias)(uint64_t to, uint64_t from, uint64_t size) { (void)to; (void)from; (void)size; }
void CTIL_N(host_wmem_unalias)(uint64_t to, uint64_t size) { (void)to; (void)size; }
void CTIL_N(host_wmem_share_zero)(uint64_t from, uint64_t size) { CTIL_N(host_wmem_zero)(from, size); }
void CTIL_N(host_wmem_unshare)(uint64_t from, uint64_t size) { CTIL_N(host_wmem_zero)(from, size); }

void CTIL_N(host_wmem_zero)(uint64_t to, uint64_t size)
{
	uint64_t i;
	for (i = 0; i < size; i++)
		CTIL_N(host_wmem_write8)(to + i, 0u);
}

void CTIL_N(host_wmem_copy_from_flat)(uint64_t dst, uint32_t src, uint32_t n)
{
	uint32_t i;
	for (i = 0; i < n; i++)
		CTIL_N(host_wmem_write8)(dst + i, CTIL_N(host_mem_read8)((uint32_t)(src + i)));
}

void CTIL_N(host_wmem_copy_to_flat)(uint32_t dst, uint64_t src, uint32_t n)
{
	uint32_t i;
	for (i = 0; i < n; i++)
		CTIL_N(host_mem_write8)((uint32_t)(dst + i), CTIL_N(host_wmem_read8)(src + i));
}

uint8_t CTIL_N(host_wmem_cas8)(uint64_t ea, uint8_t oldv, uint8_t newv)
{
	uint8_t cur = CTIL_N(host_wmem_read8)(ea);
	if (cur == oldv)
		CTIL_N(host_wmem_write8)(ea, newv);
	return cur;
}

uint16_t CTIL_N(host_wmem_cas16)(uint64_t ea, uint16_t oldv, uint16_t newv)
{
	uint16_t cur = CTIL_N(host_wmem_read16)(ea);
	if (cur == oldv)
		CTIL_N(host_wmem_write16)(ea, newv);
	return cur;
}

uint32_t CTIL_N(host_wmem_cas32)(uint64_t ea, uint32_t oldv, uint32_t newv)
{
	uint32_t cur = CTIL_N(host_wmem_read32)(ea);
	if (cur == oldv)
		CTIL_N(host_wmem_write32)(ea, newv);
	return cur;
}

uint32_t CTIL_N(host_wmem_load32)(uint64_t ea) { return CTIL_N(host_wmem_read32)(ea); }

uint64_t CTIL_N(host_wmem_cas64)(uint64_t ea, uint64_t oldv, uint64_t newv)
{
	uint64_t cur = CTIL_N(host_wmem_read64)(ea);
	if (cur == oldv)
		CTIL_N(host_wmem_write64)(ea, newv);
	return cur;
}

uint8_t CTIL_N(host_wmem_cas128)(uint64_t ea, uint64_t oldlo, uint64_t oldhi, uint64_t newlo, uint64_t newhi)
{
	uint64_t clo = CTIL_N(host_wmem_read64)(ea);
	uint64_t chi = CTIL_N(host_wmem_read64)(ea + 8u);
	if (clo == oldlo && chi == oldhi) {
		CTIL_N(host_wmem_write64)(ea, newlo);
		CTIL_N(host_wmem_write64)(ea + 8u, newhi);
		return 1u;
	}
	return 0u;
}

static uint64_t mop_rmw_apply(uint8_t op, uint64_t cur, uint64_t v, uint64_t mask, uint64_t sbit)
{
	int64_t sc = (cur & sbit) ? (int64_t)(cur | ~mask) : (int64_t)cur;
	int64_t sv = (v & sbit) ? (int64_t)(v | ~mask) : (int64_t)v;
	switch (op) {
	case 0: return (cur + v) & mask;
	case 1: return (cur & ~v) & mask;
	case 2: return (cur ^ v) & mask;
	case 3: return (cur | v) & mask;
	case 4: return (sc > sv ? cur : v) & mask;
	case 5: return (sc < sv ? cur : v) & mask;
	case 6: return (cur > v ? cur : v) & mask;
	case 7: return (cur < v ? cur : v) & mask;
	case 8: return v & mask;
	case 9: return (cur & v) & mask;
	default: return cur & mask;
	}
}

uint8_t CTIL_N(host_wmem_rmw8)(uint64_t ea, uint8_t op, uint8_t v, uint8_t ord)
{
	uint8_t cur = CTIL_N(host_wmem_read8)(ea);
	(void)ord;
	CTIL_N(host_wmem_write8)(ea, (uint8_t)mop_rmw_apply(op, cur, v, 0xFFu, 0x80u));
	return cur;
}

uint16_t CTIL_N(host_wmem_rmw16)(uint64_t ea, uint8_t op, uint16_t v, uint8_t ord)
{
	uint16_t cur = CTIL_N(host_wmem_read16)(ea);
	(void)ord;
	CTIL_N(host_wmem_write16)(ea, (uint16_t)mop_rmw_apply(op, cur, v, 0xFFFFu, 0x8000u));
	return cur;
}

uint32_t CTIL_N(host_wmem_rmw32)(uint64_t ea, uint8_t op, uint32_t v, uint8_t ord)
{
	uint32_t cur = CTIL_N(host_wmem_read32)(ea);
	(void)ord;
	CTIL_N(host_wmem_write32)(ea, (uint32_t)mop_rmw_apply(op, cur, v, 0xFFFFFFFFu, 0x80000000u));
	return cur;
}

uint64_t CTIL_N(host_wmem_rmw64)(uint64_t ea, uint8_t op, uint64_t v, uint8_t ord)
{
	uint64_t cur = CTIL_N(host_wmem_read64)(ea);
	(void)ord;
	CTIL_N(host_wmem_write64)(ea, mop_rmw_apply(op, cur, v, UINT64_MAX, UINT64_C(1) << 63));
	return cur;
}

CTIL_N(u128) CTIL_N(host_wmem_cmpxchg128)(uint64_t ea, CTIL_N(u128) v, CTIL_N(u128) c, uint8_t ord)
{
	CTIL_N(u128) cur = CTIL_N(host_wmem_read128)(ea);
	(void)ord;
	if (CTIL_N(lo64)(cur) == CTIL_N(lo64)(c) && CTIL_N(hi64)(cur) == CTIL_N(hi64)(c))
		CTIL_N(host_wmem_write128)(ea, v);
	return cur;
}

uint8_t CTIL_N(host_wmem_plain_p)(uint64_t ea, uint64_t len, uint8_t write) { (void)ea; (void)len; (void)write; return 0u; }
int32_t CTIL_N(host_wmem_guard)(uint64_t ea, uint64_t size, uint8_t on) { (void)ea; (void)size; (void)on; return -1; }
void CTIL_N(host_fmem_share)(uint32_t from, uint32_t size) { (void)from; (void)size; }
void CTIL_N(host_fmem_display)(uint32_t from, uint32_t size) { (void)from; (void)size; }
void CTIL_N(host_fmem_alias)(uint32_t to, uint32_t from, uint32_t size) { (void)to; (void)from; (void)size; }
void CTIL_N(host_fmem_unalias)(uint32_t to, uint32_t size) { (void)to; (void)size; }
void CTIL_N(host_line_lock)(uint64_t ea) { (void)ea; }
void CTIL_N(host_line_unlock)(uint64_t ea) { (void)ea; }
uint64_t CTIL_N(host_page_size)(void) { return 4096u; }

void CTIL_N(host_write_string)(const char *s) { if (s) fputs(s, stderr); }
void CTIL_N(host_write_hex)(uint64_t v, uint32_t digits) { fprintf(stderr, "%0*" PRIx64, (int)digits, v); }
void CTIL_N(host_write_udec)(uint64_t v) { fprintf(stderr, "%" PRIu64, v); }
void CTIL_N(host_newline)(void) { fputc('\n', stderr); }
void CTIL_N(host_exit)(int32_t code) { exit((int)code); }
uint8_t CTIL_N(host_stop_requested)(void) { return 0u; }
uint64_t CTIL_N(host_a32_counter)(void) { return 0u; }
uint64_t CTIL_N(host_a64_counter)(void) { return 0u; }
uint64_t CTIL_N(host_timebase)(void) { return 0u; }
uint64_t CTIL_N(host_tsc)(void) { return 0u; }
uint64_t CTIL_N(host_now_ns)(void) { return 0u; }
uint64_t CTIL_N(host_monotonic_ns)(void) { return 0u; }
uint32_t CTIL_N(host_argc)(void) { return 0u; }
uint32_t CTIL_N(host_argv_len)(uint32_t i) { (void)i; return 0u; }
uint8_t CTIL_N(host_argv_byte)(uint32_t i, uint32_t j) { (void)i; (void)j; return 0u; }

/* ============================================================================
 * 2. Descriptor stream, string table, buffered output, and entry point
 * ============================================================================ */

static uint64_t *g_words = NULL;
static size_t g_nwords = 0, g_cap_words = 0;
static const char **g_strs = NULL;
static size_t *g_str_lens = NULL;
static size_t g_nstrs = 0, g_cap_strs = 0;
static FILE *g_out = NULL;

void CTIL_N(host_mop_push)(uint64_t w)
{
	if (g_nwords == g_cap_words) {
		size_t nc = g_cap_words ? g_cap_words * 2u : 4096u;
		uint64_t *nw = (uint64_t *)realloc(g_words, nc * sizeof(uint64_t));
		if (!nw) {
			fprintf(stderr, "mopsolv: out of memory (words)\n");
			exit(1);
		}
		g_words = nw;
		g_cap_words = nc;
	}
	g_words[g_nwords++] = w;
}

void CTIL_N(host_mop_push_str)(const char *s)
{
	if (g_nstrs == g_cap_strs) {
		size_t nc = g_cap_strs ? g_cap_strs * 2u : 256u;
		const char **ns = (const char **)realloc(g_strs, nc * sizeof(const char *));
		size_t *nl = (size_t *)realloc(g_str_lens, nc * sizeof(size_t));
		if (!ns || !nl) {
			fprintf(stderr, "mopsolv: out of memory (strs)\n");
			exit(1);
		}
		g_strs = ns;
		g_str_lens = nl;
		g_cap_strs = nc;
	}
	g_strs[g_nstrs] = s ? s : "";
	g_str_lens[g_nstrs] = strlen(g_strs[g_nstrs]);
	g_nstrs++;
}

uint64_t CTIL_N(host_mop_word_at)(uint32_t idx)
{
	if ((size_t)idx >= g_nwords) {
		fprintf(stderr, "mopsolv: word index %u out of range (%zu)\n", idx, g_nwords);
		exit(1);
	}
	return g_words[idx];
}

uint32_t CTIL_N(host_mop_nwords)(void)
{
	return (uint32_t)g_nwords;
}

uint8_t CTIL_N(host_mop_str_byte)(uint32_t sidx, uint32_t pos)
{
	if ((size_t)sidx >= g_nstrs || (size_t)pos >= g_str_lens[sidx])
		return 0u;
	return (uint8_t)g_strs[sidx][pos];
}

void CTIL_N(host_mop_out_str)(const char *s)
{
	if (s)
		fputs(s, g_out);
}

void CTIL_N(host_mop_out_str_idx)(uint32_t sidx)
{
	if ((size_t)sidx < g_nstrs)
		fputs(g_strs[sidx], g_out);
}

void CTIL_N(host_mop_out_str_up)(uint32_t sidx)
{
	if ((size_t)sidx < g_nstrs) {
		const char *s = g_strs[sidx];
		size_t i;
		for (i = 0; i < g_str_lens[sidx]; i++) {
			char c = s[i];
			fputc((c >= 'a' && c <= 'z') ? (c - 'a' + 'A') : c, g_out);
		}
	}
}

void CTIL_N(host_mop_out_u64)(uint64_t v)
{
	fprintf(g_out, "%" PRIu64, v);
}

void CTIL_N(host_mop_out_s64)(int64_t v)
{
	fprintf(g_out, "%" PRId64, v);
}

void CTIL_N(host_mop_out_char)(uint8_t ch)
{
	fputc((int)ch, g_out);
}

void CTIL_N(host_mop_trap)(const char *msg)
{
	fprintf(stderr, "mopsolv: %s\n", msg ? msg : "error");
	exit(1);
}

uint64_t CTIL_N(host_mop_random)(uint32_t bits)
{
	return mops_mop_random(bits);
}

void CTIL_N(host_mop_solve)(void)
{
	mops_mop_solve_run();
}

int main(int argc, char **argv)
{
	char *tmp_path = NULL;
	if (argc > 1 && argv[1][0] != '\0') {
		size_t n = strlen(argv[1]);
		tmp_path = (char *)malloc(n + 5u);
		if (!tmp_path) {
			fprintf(stderr, "mopsolv: out of memory\n");
			return 1;
		}
		memcpy(tmp_path, argv[1], n);
		memcpy(tmp_path + n, ".new", 5u);
		g_out = fopen(tmp_path, "wb");
		if (!g_out) {
			fprintf(stderr, "mopsolv: cannot open %s for writing\n", tmp_path);
			free(tmp_path);
			return 1;
		}
	} else {
		g_out = stdout;
	}

	mop_mop_run();

	if (tmp_path) {
		int err = ferror(g_out);
		if (fclose(g_out) != 0 || err) {
			remove(tmp_path);
			fprintf(stderr, "mopsolv: write error on %s\n", tmp_path);
			free(tmp_path);
			return 1;
		}
#ifdef _WIN32
		remove(argv[1]);
#endif
		if (rename(tmp_path, argv[1]) != 0) {
			remove(tmp_path);
			fprintf(stderr, "mopsolv: rename %s -> %s failed\n", tmp_path, argv[1]);
			free(tmp_path);
			return 1;
		}
		free(tmp_path);
	} else {
		fflush(stdout);
	}
	return 0;
}
