/* Objects, allocation, symbols, lists, errors.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#if defined(__APPLE__)
#ifndef _DARWIN_C_SOURCE
#define _DARWIN_C_SOURCE /* Darwin: MAP_ANON under -std=c99 */
#endif
#endif
#if defined(__FreeBSD__)
#ifndef __BSD_VISIBLE
#define __BSD_VISIBLE 1 /* FreeBSD: MAP_ANON under -std=c99 */
#endif
#endif
#if !defined(_WIN32)
#ifndef _DEFAULT_SOURCE
#define _DEFAULT_SOURCE /* glibc: MAP_ANONYMOUS, MAP_NORESERVE under -std=c99 */
#endif
#endif
#include "lisp.h"
#include "value.h"

#include <ctype.h>
#include <math.h>
#include <stdarg.h>
#include <stdlib.h>
#include <string.h>
#ifdef CTIL_WIN32_VALLOC
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#ifndef NOMINMAX
#define NOMINMAX
#endif
#undef BOOL
#include <windows.h>
#define BOOL(c) ((c) ? T : NIL)
#elif defined(CTIL_POSIX_MMAP)
#include <sys/mman.h>
#if defined(MAP_ANONYMOUS)
#define CTIL_MAP_ANON MAP_ANONYMOUS
#else
#define CTIL_MAP_ANON MAP_ANON
#endif
#if defined(MAP_NORESERVE)
#define CTIL_MAP_NORESERVE MAP_NORESERVE
#else
#define CTIL_MAP_NORESERVE 0
#endif
#endif

/* ---- arena ---------------------------------------------------------------- */

static char *arena_p, *arena_end;
static size_t arena_chunk_sz = 1u << 18; /* starts at 256 KiB, doubles up to 4 MiB */
static char *str_arena_p, *str_arena_end;
static size_t str_chunk_sz = 1u << 18;

size_t ctil_alloc_bytes, ctil_strdup_bytes, ctil_text_bytes, ctil_text_most;

void *ctil_alloc(size_t n)
{
	void *r;
	n = (n + 15) & ~(size_t)15;
	ctil_alloc_bytes += n;
	if ((size_t)(arena_end - arena_p) < n) {
		size_t sz = n > arena_chunk_sz ? n : arena_chunk_sz;
		if (arena_chunk_sz < (1u << 22))
			arena_chunk_sz <<= 1;
		/* zeroed: callers rely on fields they don't set being 0 (lower.c's bind_local leaves a
		   variable's has_const to note_const); malloc's memory may hold what free'd strings held */
		arena_p = calloc(1, sz);
		if (!arena_p) {
			fputs("ctil: out of memory\n", stderr);
			exit(2);
		}
		arena_end = arena_p + sz;
	}
	r = arena_p;
	arena_p += n;
	return r;
}

char *ctil_strdup(const char *s, size_t n)
{
	size_t need = n + 1;
	char *r;
	ctil_strdup_bytes += need;
	if ((size_t)(str_arena_end - str_arena_p) < need) {
		size_t sz = need > str_chunk_sz ? need : str_chunk_sz;
		if (str_chunk_sz < (1u << 22))
			str_chunk_sz <<= 1;
		str_arena_p = malloc(sz);
		if (!str_arena_p) {
			fputs("ctil: out of memory\n", stderr);
			exit(2);
		}
		str_arena_end = str_arena_p + sz;
	}
	r = str_arena_p;
	str_arena_p += need;
	memcpy(r, s, n);
	r[n] = 0;
	return r;
}

/* ---- text that a step makes and lets go ---------------------------------------------------------- */

/* The lowering writes each expression as text and copies it into the one around it, several times for a function whose
 * types take more than one pass: for a kit this is many times what is kept. So it stands on a stack, and who ends a
 * step releases what the step made. What outlives a function is copied (ctil_strdup, sb_hold). What was released is
 * overwritten: a name that somebody kept shows in the C at once. */
typedef struct text_piece {
	struct text_piece *below;
	size_t size, used, before; /* BEFORE: the bytes in the pieces below */
	char b[];
} text_piece;
static text_piece *text_top, *text_spare; /* the spare: the piece released last, so that one loop does not ask for it each time */
enum { TEXT_PIECE = 1 << 20 };

char *ctil_text(const char *s, size_t n)
{
	text_piece *p = text_top;
	char *r;
	if (!p || p->size - p->used < n + 1) {
		size_t size = n + 1 > TEXT_PIECE ? n + 1 : TEXT_PIECE;
		if (text_spare && text_spare->size >= size) {
			p = text_spare;
			text_spare = NULL;
		} else {
			p = malloc(sizeof *p + size);
			if (!p) {
				fputs("ctil: out of memory\n", stderr);
				exit(2);
			}
			p->size = size;
		}
		p->used = 0;
		p->before = text_top ? text_top->before + text_top->used : 0;
		p->below = text_top;
		text_top = p;
	}
	r = p->b + p->used;
	p->used += n + 1;
	ctil_text_bytes += n + 1;
	if (p->before + p->used > ctil_text_most)
		ctil_text_most = p->before + p->used;
	memcpy(r, s, n);
	r[n] = 0;
	return r;
}

void *ctil_step_alloc(size_t n)
{
	text_piece *p = text_top;
	size_t pad, need;
	void *r;
	n = n ? (n + 15u) & ~(size_t)15u : 16u;
	pad = p ? ((16u - ((uintptr_t)(p->b + p->used) & 15u)) & 15u) : 0;
	need = pad + n;
	if (!p || p->size - p->used < need) {
		size_t size = n + 16u > TEXT_PIECE ? n + 16u : TEXT_PIECE;
		if (text_spare && text_spare->size >= size) {
			p = text_spare;
			text_spare = NULL;
		} else {
			p = malloc(sizeof *p + size);
			if (!p) {
				fputs("ctil: out of memory\n", stderr);
				exit(2);
			}
			p->size = size;
		}
		p->used = 0;
		p->before = text_top ? text_top->before + text_top->used : 0;
		p->below = text_top;
		text_top = p;
		pad = (16u - ((uintptr_t)p->b & 15u)) & 15u;
		need = pad + n;
	}
	r = p->b + p->used + pad;
	p->used += need;
	ctil_text_bytes += need;
	if (p->before + p->used > ctil_text_most)
		ctil_text_most = p->before + p->used;
	memset(r, 0, n);
	return r;
}

ctil_text_mark ctil_text_now(void)
{
	ctil_text_mark m = {text_top, text_top ? text_top->used : 0};
	return m;
}

void ctil_text_release(ctil_text_mark m)
{
	while (text_top != m.piece) {
		text_piece *p = text_top;
		text_top = p->below;
		memset(p->b, '@', p->used);
		if (p->size == TEXT_PIECE && !text_spare)
			text_spare = p;
		else
			free(p);
	}
	if (text_top) {
		memset(text_top->b + m.used, '@', text_top->used - m.used);
		text_top->used = m.used;
	}
}

/* ---- the containers and their collector ---------------------------------------------------------- */

/* Each kind's objects are indices of its container: one array per field (struct ctil_objs, lisp.h), each
 * reserved at the kind's bound (config.h) and never moved, so a handle stays valid and a field's address
 * too. A slot in use has its residency bit set; the collector marks from the roots (the symbol tables,
 * the registered variables and root functions, the C stack read as 32-bit words) and gives back every
 * resident slot left unmarked. */

#define OBJ_COLUMNS(X) \
	X(K_SYM, sym) \
	X(K_CONS, cons) \
	X(K_INT, i) \
	X(K_FLT, f) \
	X(K_STR, str) \
	X(K_CHR, ch) \
	X(K_PRIM, prim) \
	X(K_FN, fn) \
	X(K_VEC, vec) \
	X(K_STRUCT, st) \
	X(K_HASH, h) \
	X(K_STREAM, sm) \
	X(K_PKG, pk) \
	X(K_PVEC, pv)

#ifdef CTIL_VALLOC_OBJS
struct ctil_objs *g_objs_p;
unsigned short *g_obj_file[K_NKINDS];
unsigned *g_obj_line[K_NKINDS];
#else
struct ctil_objs g_objs;
#define FILE_COLUMN(k, member) [k] = g_objs.member.file,
#define LINE_COLUMN(k, member) [k] = g_objs.member.line,
unsigned short *const g_obj_file[K_NKINDS] = {OBJ_COLUMNS(FILE_COLUMN)};
unsigned *const g_obj_line[K_NKINDS] = {OBJ_COLUMNS(LINE_COLUMN)};
#undef FILE_COLUMN
#undef LINE_COLUMN
#endif

typedef struct {
	const char *what, *macro; /* for the bound's error */
	uint32_t max;             /* the bound */
	uint32_t first;           /* the first index made (the conses below it are the evaluator's stack) */
	uint32_t top;             /* past the highest index made */
	uint32_t hwm;             /* highest top reached since last page trim */
	uint32_t used;            /* the slots in use */
	uint32_t due;             /* used this far brings the next collection forward: half the room left */
	uint32_t cur;             /* where the search for a free slot goes on: no slot below it is free */
#ifdef CTIL_WIN32_VALLOC
	uint32_t committed;       /* high-water mark of committed slots across every column of this kind */
#endif
	uint64_t *res;  /* a slot in use */
	uint64_t *mark; /* reached at the last mark */
} box;

static box g_box[K_NKINDS];
static size_t live_after_gc;
static size_t ctil_phase_limit = CTIL_PHASE_OBJECTS;
size_t ctil_made;
int ctil_cut_due;
static char *stack_bottom;
int gc_enabled;
static L **roots;
static size_t nroots, roots_cap;
static void (**root_fns)(void);
static size_t nroot_fns, root_fns_cap;
static void (**pre_fns)(void);
static size_t npre_fns, pre_fns_cap;

void gc_pre_fn(void (*fn)(void))
{
	if (npre_fns == pre_fns_cap) {
		pre_fns_cap = pre_fns_cap ? pre_fns_cap * 2 : 8;
		pre_fns = realloc(pre_fns, pre_fns_cap * sizeof *pre_fns);
	}
	pre_fns[npre_fns++] = fn;
}
static L *mark_stack;
static size_t mark_sp, mark_cap;
static unsigned long gc_count;
static void int_tab_rebuild(void);

/* the lowest set bit's index and the set bits of a word: the compiler's instruction where it has one */
#if defined(__GNUC__)
#define CTZ64(x) ((uint32_t)__builtin_ctzll(x))
#define POPCOUNT64(x) ((uint32_t)__builtin_popcountll(x))
#else
static uint32_t CTZ64(uint64_t x)
{
	uint32_t n = 0;
	while (!(x & 1)) {
		x >>= 1;
		n++;
	}
	return n;
}
static uint32_t POPCOUNT64(uint64_t x)
{
	uint32_t n = 0;
	for (; x; x &= x - 1)
		n++;
	return n;
}
#endif

#define BIT_GET(a, i) (((a)[(i) >> 6] >> ((i) & 63)) & 1u)
#define BIT_SET(a, i) ((a)[(i) >> 6] |= (uint64_t)1 << ((i) & 63))
#define BIT_CLR(a, i) ((a)[(i) >> 6] &= ~((uint64_t)1 << ((i) & 63)))

/* N elements of SIZE bytes, zeroed: the pages a container never reaches are never touched */
static void *reserve(size_t n, size_t size)
{
	void *p = calloc(n ? n : 1, size);
	if (!p) {
		fprintf(stderr, "ctil: out of memory reserving %zu objects of %zu bytes\n", n, size);
		exit(2);
	}
	return p;
}

#define RESERVE(field, n) ((field) = reserve((n), sizeof *(field)))

/* Every array of object fields, by address: a word of the C stack that points into one keeps the object
 * whose field it points at, as a pointer into a cell kept its cell before handles (a local may hold &CDR(x)
 * and no longer x). */
typedef struct {
	uintptr_t lo, hi;
	size_t size;
	int k;
} field_span;

static field_span g_spans[128];
static int g_nspans;
#ifdef CTIL_VALLOC_OBJS
/* Kinds with a column of stride 2^s, for conservative stack scanning. */
static uint32_t scaled_kinds[32];
#endif
static uintptr_t g_spans_lo = UINTPTR_MAX, g_spans_hi;

static void field_span_add(int k, void *p, size_t bytes, size_t size)
{
	field_span *f;
	if (g_nspans == (int)(sizeof g_spans / sizeof g_spans[0])) {
		fprintf(stderr, "ctil: internal error: more than %d arrays of object fields\n", g_nspans);
		abort();
	}
	f = &g_spans[g_nspans++];
	f->lo = (uintptr_t)p;
	f->hi = f->lo + bytes;
	f->size = size;
	f->k = k;
#ifdef CTIL_VALLOC_OBJS
	if (size > 1 && !(size & (size - 1)))
		scaled_kinds[CTZ64(size)] |= 1u << k;
#endif
	if (f->lo < g_spans_lo)
		g_spans_lo = f->lo;
	if (f->hi > g_spans_hi)
		g_spans_hi = f->hi;
}

#define FIELDS(k, field) field_span_add((k), (field), sizeof(field), sizeof (field)[0])

static int span_cmp(const void *a, const void *b)
{
	uintptr_t x = ((const field_span *)a)->lo, y = ((const field_span *)b)->lo;
	return x < y ? -1 : x > y;
}

#ifdef CTIL_WIN32_VALLOC
/* Grow per-kind columns in 4096-slot increments (capped at b->max) so Windows commits only the
 * pages a process actually reaches instead of charging all 1.15 GB of struct ctil_objs upfront. */
#define WIN_OBJS_COMMIT_STEP 4096u
/* Lazy virtual-memory arenas (ctil_valloc): reserve with MEM_RESERVE (0 commit charge) and commit
 * 64 KiB chunks on demand in a lock-free VEH handler when pages are first touched. VEH only catches
 * user-mode faults: never pass an uncommitted ctil_valloc buffer directly to a kernel syscall
 * (ReadFile/fread) without touching/committing the pages first. */
#define WIN_VALLOC_MAX_ARENAS 128
#define WIN_VALLOC_COMMIT_CHUNK ((size_t)65536)

struct win_valloc_arena {
	uintptr_t lo, hi;
};

static struct win_valloc_arena win_valloc_arenas[WIN_VALLOC_MAX_ARENAS];
static volatile LONG win_valloc_narenas;
static volatile LONG win_valloc_lock;
static PVOID win_valloc_veh_handle;

static void win_valloc_release(void)
{
	LONG i, n;
	if (win_valloc_veh_handle) {
		RemoveVectoredExceptionHandler(win_valloc_veh_handle);
		win_valloc_veh_handle = NULL;
	}
	n = InterlockedExchange(&win_valloc_narenas, 0);
	for (i = 0; i < n; i++)
		if (win_valloc_arenas[i].lo)
			VirtualFree((void *)win_valloc_arenas[i].lo, 0, MEM_RELEASE);
}

static void win_objs_release(void)
{
	win_valloc_release();
	VirtualFree(g_objs_p, 0, MEM_RELEASE);
}

static size_t win_buf_str(char *buf, size_t cap, size_t at, const char *s)
{
	while (*s && at + 1 < cap)
		buf[at++] = *s++;
	buf[at] = '\0';
	return at;
}

static size_t win_buf_u64(char *buf, size_t cap, size_t at, uint64_t v)
{
	char tmp[24];
	size_t n = 0;
	do {
		tmp[n++] = (char)('0' + (unsigned)(v % 10u));
		v /= 10u;
	} while (v != 0);
	while (n > 0 && at + 1 < cap)
		buf[at++] = tmp[--n];
	buf[at] = '\0';
	return at;
}

#if defined(__GNUC__)
__attribute__((noreturn))
#endif
static void win_valloc_fatal_what(const char *op, const char *what, size_t bytes, unsigned long err, int allow_worker_fail)
{
	char msg[256];
	size_t n = 0;
	HANDLE herr;
	n = win_buf_str(msg, sizeof msg, n, "ctil: VirtualAlloc ");
	n = win_buf_str(msg, sizeof msg, n, op);
	n = win_buf_str(msg, sizeof msg, n, " failed for ");
	n = win_buf_str(msg, sizeof msg, n, what);
	n = win_buf_str(msg, sizeof msg, n, " (");
	n = win_buf_u64(msg, sizeof msg, n, (uint64_t)bytes);
	n = win_buf_str(msg, sizeof msg, n, " bytes, GetLastError=");
	n = win_buf_u64(msg, sizeof msg, n, (uint64_t)err);
	n = win_buf_str(msg, sizeof msg, n, ")\n");
	if (allow_worker_fail) {
		if (n > 0)
			msg[n - 1] = '\0';
		worker_fail(msg + 6);
		if (n > 0)
			msg[n - 1] = '\n';
	}
	herr = GetStdHandle(STD_ERROR_HANDLE);
	if (herr && herr != INVALID_HANDLE_VALUE) {
		DWORD wrote = 0;
		(void)WriteFile(herr, msg, (DWORD)n, &wrote, NULL);
	}
	if (!allow_worker_fail)
		TerminateProcess(GetCurrentProcess(), 2);
	ExitProcess(2);
}

#if defined(__GNUC__)
__attribute__((noreturn))
#endif
static void win_valloc_fatal(const char *op, int k, size_t bytes, unsigned long err)
{
	const char *what = (k >= 0 && k < K_NKINDS && g_box[k].what) ? g_box[k].what : "g_objs";
	win_valloc_fatal_what(op, what, bytes, err, 1);
}

static LONG CALLBACK win_valloc_veh(PEXCEPTION_POINTERS ep)
{
	EXCEPTION_RECORD *er = ep->ExceptionRecord;
	uintptr_t addr;
	LONG i, n;
	if (er->ExceptionCode != EXCEPTION_ACCESS_VIOLATION || er->NumberParameters < 2 ||
	    (er->ExceptionInformation[0] != 0 && er->ExceptionInformation[0] != 1))
		return EXCEPTION_CONTINUE_SEARCH;
	addr = (uintptr_t)er->ExceptionInformation[1];
	n = InterlockedCompareExchange(&win_valloc_narenas, 0, 0);
	for (i = 0; i < n; i++) {
		uintptr_t lo = win_valloc_arenas[i].lo;
		uintptr_t hi = win_valloc_arenas[i].hi;
		if (lo && addr >= lo && addr < hi) {
			uintptr_t clo = lo + ((addr - lo) & ~(WIN_VALLOC_COMMIT_CHUNK - 1u));
			uintptr_t chi = clo + WIN_VALLOC_COMMIT_CHUNK;
			size_t bytes;
			DWORD saved_err;
			if (chi > hi)
				chi = hi;
			bytes = (size_t)(chi - clo);
			saved_err = GetLastError();
			if (!VirtualAlloc((void *)clo, bytes, MEM_COMMIT, PAGE_READWRITE))
				win_valloc_fatal_what("commit", "arena", bytes, GetLastError(), 0);
			SetLastError(saved_err);
			return EXCEPTION_CONTINUE_EXECUTION;
		}
	}
	return EXCEPTION_CONTINUE_SEARCH;
}

void *ctil_valloc(size_t bytes)
{
	size_t span;
	void *p;
	LONG idx;
	if (bytes == 0)
		bytes = 1;
	span = (bytes + 4095u) & ~(size_t)4095u;
	if (span < bytes)
		span = bytes;
	while (InterlockedCompareExchange(&win_valloc_lock, 1, 0) != 0)
		SwitchToThread();
	if (win_valloc_narenas >= WIN_VALLOC_MAX_ARENAS) {
		InterlockedExchange(&win_valloc_lock, 0);
		p = VirtualAlloc(NULL, span, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE);
		if (!p)
			win_valloc_fatal_what("reserve+commit", "arena", span, GetLastError(), 1);
		return p;
	}
	if (!win_valloc_veh_handle) {
		win_valloc_veh_handle = AddVectoredExceptionHandler(1, win_valloc_veh);
		if (!win_valloc_veh_handle) {
			InterlockedExchange(&win_valloc_lock, 0);
			p = VirtualAlloc(NULL, span, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE);
			if (!p)
				win_valloc_fatal_what("reserve+commit", "arena", span, GetLastError(), 1);
			return p;
		}
	}
	p = VirtualAlloc(NULL, span, MEM_RESERVE, PAGE_READWRITE);
	if (!p) {
		unsigned long err = GetLastError();
		InterlockedExchange(&win_valloc_lock, 0);
		win_valloc_fatal_what("reserve", "arena", span, err, 1);
	}
	idx = win_valloc_narenas;
	win_valloc_arenas[idx].lo = (uintptr_t)p;
	win_valloc_arenas[idx].hi = (uintptr_t)p + span;
	InterlockedIncrement(&win_valloc_narenas);
	InterlockedExchange(&win_valloc_lock, 0);
	return p;
}

void ctil_vfree(void *p, size_t bytes)
{
	LONG i, n;
	(void)bytes;
	if (!p)
		return;
	while (InterlockedCompareExchange(&win_valloc_lock, 1, 0) != 0)
		SwitchToThread();
	n = win_valloc_narenas;
	for (i = 0; i < n; i++)
		if (win_valloc_arenas[i].lo == (uintptr_t)p) {
			win_valloc_arenas[i].lo = 0;
			win_valloc_arenas[i].hi = 0;
			break;
		}
	InterlockedExchange(&win_valloc_lock, 0);
	VirtualFree(p, 0, MEM_RELEASE);
}

static void win_objs_reserve(void)
{
	g_objs_p = VirtualAlloc(NULL, sizeof *g_objs_p, MEM_RESERVE, PAGE_READWRITE);
	if (!g_objs_p)
		win_valloc_fatal("reserve", -1, sizeof *g_objs_p, GetLastError());
	atexit(win_objs_release);
#define BIND_COLUMNS(k, member) \
	g_obj_file[k] = g_objs.member.file; \
	g_obj_line[k] = g_objs.member.line;
	OBJ_COLUMNS(BIND_COLUMNS)
#undef BIND_COLUMNS
}

static void win_box_commit_to(int k, uint32_t min_slots)
{
	box *b = &g_box[k];
	uint32_t target;
	int s;
	if (min_slots <= b->committed)
		return;
	target = (min_slots + WIN_OBJS_COMMIT_STEP - 1u) & ~(WIN_OBJS_COMMIT_STEP - 1u);
	if (target > b->max)
		target = b->max;
	/* MEM_COMMIT rounds the byte interval out to pages within the reservation. Adjacent
	 * columns can share a page with custom bounds. Recommitting it preserves its contents
	 * and incurs no second commit charge. Never decommit when GC lowers top. */
	for (s = 0; s < g_nspans; s++) {
		const field_span *f = &g_spans[s];
		uintptr_t start;
		size_t bytes;
		if (f->k != k)
			continue;
		start = f->lo + (size_t)b->committed * f->size;
		bytes = (size_t)(target - b->committed) * f->size;
		if (!VirtualAlloc((void *)start, bytes, MEM_COMMIT, PAGE_READWRITE))
			win_valloc_fatal("commit", k, bytes, GetLastError());
	}
	b->committed = target;
}
#elif defined(CTIL_POSIX_MMAP)
void *ctil_valloc(size_t bytes)
{
	void *p;
	if (bytes == 0)
		bytes = 1;
	p = mmap(NULL, bytes, PROT_READ | PROT_WRITE, MAP_PRIVATE | CTIL_MAP_ANON | CTIL_MAP_NORESERVE, -1, 0);
	if (p == MAP_FAILED) {
		fprintf(stderr, "ctil: out of memory mapping %zu bytes\n", bytes);
		exit(2);
	}
	return p;
}

void ctil_vfree(void *p, size_t bytes)
{
	if (p)
		munmap(p, bytes ? bytes : 1);
}

static void posix_objs_reserve(void)
{
	g_objs_p = (struct ctil_objs *)ctil_valloc(sizeof *g_objs_p);
#define BIND_COLUMNS(k, member) \
	g_obj_file[k] = g_objs.member.file; \
	g_obj_line[k] = g_objs.member.line;
	OBJ_COLUMNS(BIND_COLUMNS)
#undef BIND_COLUMNS
}
#else
void *ctil_valloc(size_t bytes)
{
	void *raw;
	uintptr_t aligned;
	if (bytes == 0)
		bytes = 1;
	if (bytes > SIZE_MAX - 4095u - sizeof(void *)) {
		fprintf(stderr, "ctil: out of memory allocating %zu bytes\n", bytes);
		exit(2);
	}
	raw = calloc(1, bytes + 4095u + sizeof(void *));
	if (!raw) {
		fprintf(stderr, "ctil: out of memory allocating %zu bytes\n", bytes);
		exit(2);
	}
	aligned = ((uintptr_t)raw + sizeof(void *) + (uintptr_t)4095u) & ~(uintptr_t)4095u;
	((void **)aligned)[-1] = raw;
	return (void *)aligned;
}

void ctil_vfree(void *p, size_t bytes)
{
	(void)bytes;
	if (p)
		free(((void **)p)[-1]);
}
#endif
#undef OBJ_COLUMNS

static size_t ctil_probe_phase_objects(void)
{
	uint64_t avail = 0;
#ifdef CTIL_WIN32_VALLOC
	MEMORYSTATUSEX ms;
	ms.dwLength = sizeof ms;
	if (GlobalMemoryStatusEx(&ms) && ms.ullAvailPhys > 0)
		avail = (uint64_t)ms.ullAvailPhys;
#else
	{
		FILE *f = fopen("/proc/meminfo", "r");
		if (f) {
			char line[128];
			uint64_t total_kb = 0, avail_kb = 0;
			while (fgets(line, sizeof line, f)) {
				unsigned long long kb = 0;
				if (!strncmp(line, "MemAvailable:", 13) && sscanf(line + 13, "%llu", &kb) == 1) {
					avail_kb = (uint64_t)kb;
					break;
				}
				if (!strncmp(line, "MemTotal:", 9) && sscanf(line + 9, "%llu", &kb) == 1)
					total_kb = (uint64_t)kb;
			}
			fclose(f);
			if (avail_kb > 0)
				avail = avail_kb * 1024ull;
			else if (total_kb > 0)
				avail = (total_kb * 1024ull) / 2u;
		}
	}
	{
		FILE *fmax = fopen("/sys/fs/cgroup/memory.max", "r");
		if (fmax) {
			char buf[64];
			unsigned long long cg_max = 0, cg_cur = 0;
			if (fgets(buf, sizeof buf, fmax) && strncmp(buf, "max", 3) != 0 &&
			    sscanf(buf, "%llu", &cg_max) == 1 && cg_max > 0) {
				FILE *fcur = fopen("/sys/fs/cgroup/memory.current", "r");
				if (fcur) {
					if (fgets(buf, sizeof buf, fcur) && sscanf(buf, "%llu", &cg_cur) == 1) {
						uint64_t cg_avail = cg_max > cg_cur ? (uint64_t)(cg_max - cg_cur) : 0;
						if (avail == 0 || cg_avail < avail)
							avail = cg_avail;
					}
					fclose(fcur);
				}
			}
			fclose(fmax);
		}
	}
#endif
	if (avail > 0) {
		uint64_t objs = (avail / 16u) / 32u;
		if (objs < 65536u)
			objs = 65536u;
		if (objs < (uint64_t)CTIL_PHASE_OBJECTS)
			return (size_t)objs;
	}
	return (size_t)CTIL_PHASE_OBJECTS;
}

static uint32_t box_next_due(const box *b)
{
	uint32_t room = (b->max - b->used) / 2u;
	if ((size_t)room > ctil_phase_limit)
		room = (uint32_t)ctil_phase_limit;
	return b->used + (room ? room : 1u);
}

static void box_trim_pages(int k, uint32_t top, uint32_t hwm)
{
#if defined(CTIL_POSIX_MMAP) && defined(MADV_DONTNEED) && !defined(__xspe_cc__)
	int s;
	const uintptr_t pmask = 4095u;
	if (hwm <= top)
		return;
	for (s = 0; s < g_nspans; s++) {
		const field_span *f = &g_spans[s];
		uintptr_t lo, hi;
		if (f->k != k)
			continue;
		lo = (f->lo + (size_t)top * f->size + pmask) & ~pmask;
		hi = f->lo + (size_t)hwm * f->size;
		if (hi > f->hi)
			hi = f->hi;
		hi &= ~pmask;
		if (hi > lo && hi - lo >= (64u << 10))
			(void)madvise((void *)lo, (size_t)(hi - lo), MADV_DONTNEED);
	}
#else
	(void)k, (void)top, (void)hwm;
#endif
}

static void box_init(int k, const char *what, const char *macro, uint32_t max)
{
	box *b = &g_box[k];
	b->what = what;
	b->macro = macro;
	b->max = max;
	b->due = box_next_due(b);
#ifdef CTIL_WIN32_VALLOC
	b->committed = 0;
#endif
	RESERVE(b->res, (max + 63) / 64);
	RESERVE(b->mark, (max + 63) / 64);
	field_span_add(k, g_obj_file[k], max * sizeof g_obj_file[k][0], sizeof g_obj_file[k][0]);
	field_span_add(k, g_obj_line[k], max * sizeof g_obj_line[k][0], sizeof g_obj_line[k][0]);
}

static void objs_init(void)
{
#if CTIL_MAX_SYMBOLS < 2 || CTIL_MAX_FRAME_SLOTS >= CTIL_MAX_CONS
#error "ctil needs NIL, ABSENT and space for the evaluator stack after cons 0"
#endif
	enum { OBJS_UNDER_2_GIB = sizeof(char[sizeof(struct ctil_objs) < 0x7FFFFFFFu ? 1 : -1]) }; /* config.h */
	ctil_phase_limit = ctil_probe_phase_objects();
#ifdef CTIL_WIN32_VALLOC
	win_objs_reserve();
#elif defined(CTIL_POSIX_MMAP)
	posix_objs_reserve();
#endif
	box_init(K_SYM, "symbol", "CTIL_MAX_SYMBOLS", CTIL_MAX_SYMBOLS);
	FIELDS(K_SYM, g_objs.sym.nv);
	FIELDS(K_SYM, g_objs.sym.value);
	FIELDS(K_SYM, g_objs.sym.fn);
	FIELDS(K_SYM, g_objs.sym.plist);
	FIELDS(K_SYM, g_objs.sym.kw);
	FIELDS(K_SYM, g_objs.sym.flags);
	FIELDS(K_SYM, g_objs.sym.id);
	FIELDS(K_SYM, g_objs.sym.home);
	box_init(K_CONS, "cons", "CTIL_MAX_CONS", CTIL_MAX_CONS);
	FIELDS(K_CONS, g_objs.cons.car);
	FIELDS(K_CONS, g_objs.cons.cdr);
	box_init(K_INT, "integer", "CTIL_MAX_BIGNUMS", CTIL_MAX_BIGNUMS);
	FIELDS(K_INT, g_objs.i.v);
	box_init(K_FLT, "float", "CTIL_MAX_FLOATS", CTIL_MAX_FLOATS);
	FIELDS(K_FLT, g_objs.f.v);
	FIELDS(K_FLT, g_objs.f.dbl);
	box_init(K_STR, "string", "CTIL_MAX_STRINGS", CTIL_MAX_STRINGS);
	FIELDS(K_STR, g_objs.str.p);
	FIELDS(K_STR, g_objs.str.n);
	box_init(K_CHR, "character", "CTIL_MAX_CHARS", CTIL_MAX_CHARS);
	FIELDS(K_CHR, g_objs.ch.code);
	box_init(K_PRIM, "primitive", "CTIL_MAX_PRIMS", CTIL_MAX_PRIMS);
	FIELDS(K_PRIM, g_objs.prim.name);
	FIELDS(K_PRIM, g_objs.prim.fn);
	FIELDS(K_PRIM, g_objs.prim.min);
	FIELDS(K_PRIM, g_objs.prim.max);
	box_init(K_FN, "closure", "CTIL_MAX_CLOSURES", CTIL_MAX_CLOSURES);
	FIELDS(K_FN, g_objs.fn.name);
	FIELDS(K_FN, g_objs.fn.params);
	FIELDS(K_FN, g_objs.fn.body);
	FIELDS(K_FN, g_objs.fn.env);
	FIELDS(K_FN, g_objs.fn.fenv);
	FIELDS(K_FN, g_objs.fn.pkg);
	FIELDS(K_FN, g_objs.fn.bc);
	box_init(K_VEC, "vector", "CTIL_MAX_VECTORS", CTIL_MAX_VECTORS);
	FIELDS(K_VEC, g_objs.vec.p);
	FIELDS(K_VEC, g_objs.vec.n);
	box_init(K_STRUCT, "structure", "CTIL_MAX_STRUCTS", CTIL_MAX_STRUCTS);
	FIELDS(K_STRUCT, g_objs.st.type);
	FIELDS(K_STRUCT, g_objs.st.slots);
	FIELDS(K_STRUCT, g_objs.st.n);
	box_init(K_HASH, "hash table", "CTIL_MAX_HASHES", CTIL_MAX_HASHES);
	FIELDS(K_HASH, g_objs.h.keys);
	FIELDS(K_HASH, g_objs.h.vals);
	FIELDS(K_HASH, g_objs.h.cap);
	FIELDS(K_HASH, g_objs.h.count);
	FIELDS(K_HASH, g_objs.h.tombs);
	FIELDS(K_HASH, g_objs.h.test);
	box_init(K_STREAM, "stream", "CTIL_MAX_STREAMS", CTIL_MAX_STREAMS);
	FIELDS(K_STREAM, g_objs.sm.f);
	FIELDS(K_STREAM, g_objs.sm.buf);
	FIELDS(K_STREAM, g_objs.sm.n);
	FIELDS(K_STREAM, g_objs.sm.cap);
	FIELDS(K_STREAM, g_objs.sm.pos);
	FIELDS(K_STREAM, g_objs.sm.input);
	box_init(K_PKG, "package", "CTIL_MAX_PACKAGES", CTIL_MAX_PACKAGES);
	FIELDS(K_PKG, g_objs.pk.p);
	box_init(K_PVEC, "packed vector", "CTIL_MAX_PVECS", CTIL_MAX_PVECS);
	FIELDS(K_PVEC, g_objs.pv.p);
	FIELDS(K_PVEC, g_objs.pv.n);
	FIELDS(K_PVEC, g_objs.pv.type);
	FIELDS(K_PVEC, g_objs.pv.dirty);
	qsort(g_spans, (size_t)g_nspans, sizeof g_spans[0], span_cmp);
#ifdef CTIL_WIN32_VALLOC
	/* Include slot zero of every kind, NIL and ABSENT, and the whole evaluator stack. */
	for (int k = 0; k < K_NKINDS; k++)
		win_box_commit_to(k, k == K_CONS ? 1 + CTIL_MAX_FRAME_SLOTS : k == K_SYM ? 2 : 1);
#endif
	/* symbol 0 is NIL, the first symbol made; symbol 1 is ABSENT, never made, never given back */
	BIT_SET(g_box[K_SYM].res, 1);
	/* cons 0 unused (a handle that stands out), then the evaluator's stack */
	g_box[K_CONS].first = g_box[K_CONS].top = g_box[K_CONS].hwm = g_box[K_CONS].cur = 1 + CTIL_MAX_FRAME_SLOTS;
}

/* ---- the evaluator's stack (lisp.h) ------------------------------------------ */

L estk, estk_top, estk_end;

void estk_full(void)
{
	ctil_error(ABSENT, "the evaluator's stack is full: all %u of its conses (CTIL_MAX_FRAME_SLOTS) hold argument "
			   "lists and bindings of forms still running (a recursion with no end?)",
		   (unsigned)CTIL_MAX_FRAME_SLOTS);
}

/* what the conses still on the stack hold */
static void estk_mark(void)
{
	L c;
	for (c = estk; c != estk_top; c++) {
		if (!in_estk(CAR(c)))
			gc_mark(CAR(c));
		if (!in_estk(CDR(c)))
			gc_mark(CDR(c));
	}
}

/* a heap object or a root holds a cons of the stack, which its form gives back (or gave back) when
 * it ends: a value kept past its call, a bug of ctil's */
static void estk_escaped(L o)
{
	fprintf(stderr,
		"ctil: internal error: a heap object or a root holds cons %u of the evaluator's stack (%u in use), "
		"which a form running at %s:%u or below it pushed: an argument list or binding kept past its form\n",
		(unsigned)(o - estk), (unsigned)(estk_top - estk),
		ctil_cur_form != ABSENT && OBJ_LINE(ctil_cur_form) ? ctil_file_name(OBJ_FILE(ctil_cur_form)) : "?",
		ctil_cur_form != ABSENT ? OBJ_LINE(ctil_cur_form) : 0);
	abort();
}

L estk_copy(L x)
{
	L head = NIL, tail = NIL;
	for (; in_estk(x); x = CDR(x)) {
		L c = cons(estk_copy(CAR(x)), NIL);
		if (tail == NIL)
			head = c;
		else
			CDR(tail) = c;
		tail = c;
	}
	if (tail == NIL)
		return x;
	CDR(tail) = x;
	return head;
}

void gc_init(void *bottom)
{
	stack_bottom = bottom;
	/* One process-wide heap. Re-entry must not replace live bitmaps or register roots twice. */
	if (gc_enabled)
		return;
	objs_init();
	gc_enabled = 1;
	estk = estk_top = H_MAKE(K_CONS, 1);
	estk_end = estk + CTIL_MAX_FRAME_SLOTS;
#ifdef CTIL_ASAN
	ASAN_POISON_MEMORY_REGION(&CAR(estk), CTIL_MAX_FRAME_SLOTS * sizeof(L));
	ASAN_POISON_MEMORY_REGION(&CDR(estk), CTIL_MAX_FRAME_SLOTS * sizeof(L));
#endif
	gc_root_fn(estk_mark);
}

void gc_root(L *p)
{
	if (nroots == roots_cap) {
		roots_cap = roots_cap ? roots_cap * 2 : 64;
		roots = realloc(roots, roots_cap * sizeof *roots);
	}
	roots[nroots++] = p;
}

void gc_root_fn(void (*fn)(void))
{
	if (nroot_fns == root_fns_cap) {
		root_fns_cap = root_fns_cap ? root_fns_cap * 2 : 16;
		root_fns = realloc(root_fns, root_fns_cap * sizeof *root_fns);
	}
	root_fns[nroot_fns++] = fn;
}

static void push_mark(L o)
{
	if (mark_sp == mark_cap) {
		mark_cap = mark_cap ? mark_cap * 2 : 4096;
		mark_stack = realloc(mark_stack, mark_cap * sizeof *mark_stack);
	}
	mark_stack[mark_sp++] = o;
}

#define GC_CHILD_KINDS \
	((1u << K_CONS) | (1u << K_SYM) | (1u << K_FN) | (1u << K_VEC) | (1u << K_STRUCT) | (1u << K_HASH))

static inline void gc_mark_inline(L o)
{
	int k;
	box *b;
	uint32_t i;
	if (IMMP(o) || o == ABSENT)
		return;
	k = H_KIND(o);
	if (k >= K_NKINDS)
		return;
	if (k == K_CONS && in_estk(o))
		estk_escaped(o);
	b = &g_box[k];
	i = H_IDX(o);
	if (i >= b->top || !BIT_GET(b->res, i) || BIT_GET(b->mark, i))
		return;
	BIT_SET(b->mark, i);
	if ((GC_CHILD_KINDS >> k) & 1u)
		push_mark(o);
}

/* O, an object in use, is marked (and what it holds after it) */
void gc_mark(L o)
{
	gc_mark_inline(o);
}

static void trace(L o)
{
	size_t i;
	switch (KIND(o)) {
	case K_CONS:
		for (;;) {
			L d;
			gc_mark_inline(CAR(o));
			d = CDR(o);
			if (IMMP(d) || d == ABSENT || H_KIND(d) != K_CONS) {
				gc_mark_inline(d);
				break;
			}
			if (in_estk(d))
				estk_escaped(d);
			{
				box *b = &g_box[K_CONS];
				uint32_t idx = H_IDX(d);
				if (idx >= b->top || !BIT_GET(b->res, idx) || BIT_GET(b->mark, idx))
					break;
				BIT_SET(b->mark, idx);
				o = d;
			}
		}
		break;
	case K_SYM:
		gc_mark_inline(SYM_VALUE(o));
		gc_mark_inline(SYM_FN(o));
		gc_mark_inline(SYM_PLIST(o));
		gc_mark_inline(SYM_KW(o));
		break;
	case K_FN:
		gc_mark_inline(FN_NAME(o));
		gc_mark_inline(FN_PARAMS(o));
		gc_mark_inline(FN_BODY(o));
		gc_mark_inline(FN_ENV(o));
		gc_mark_inline(FN_FENV(o));
		gc_mark_inline(FN_PKG(o));
		if (FN_BC(o) != 0)
			bc_mark_proto(FN_BC(o));
		break;
	case K_VEC:
		for (i = 0; i < VEC_N(o); i++)
			gc_mark_inline(VEC_P(o)[i]);
		break;
	case K_STRUCT:
		gc_mark_inline(STRUCT_TYPE(o));
		for (i = 0; i < STRUCT_N(o); i++)
			gc_mark_inline(STRUCT_SLOTS(o)[i]);
		break;
	case K_HASH:
		for (i = 0; i < HASH_CAP(o); i++)
			if (HASH_KEYS(o)[i] != ABSENT) {
				gc_mark_inline(HASH_KEYS(o)[i]);
				gc_mark_inline(HASH_VALS(o)[i]);
			}
		break;
	default:
		break;
	}
}

#ifdef CTIL_ASAN
/* the scan reads every word of the C stack, the sanitizer's redzones between locals too */
__attribute__((no_sanitize("address")))
#endif
/* What a local may keep of an object, which the compiler chooses: its handle, in any register-sized half
 * of a slot; its index alone (H_IDX of it, the kind's bits gone); or the address of one of its fields. So
 * every 32-bit word between FROM and TO that is a handle marks that object, one that is an index marks the
 * object of that index of every kind, and every pointer-sized word that points into an array of object
 * fields marks the object of that field. A word that only looks like one keeps an object a while more. */
static void scan_range(const void *from, const void *to)
{
	const char *p, *e = to;
	uintptr_t a = ((uintptr_t)from + sizeof(uint32_t) - 1) & ~(uintptr_t)(sizeof(uint32_t) - 1);
	for (p = (const char *)a; p + sizeof(uint32_t) <= e; p += sizeof(uint32_t)) {
		uint32_t w;
		memcpy(&w, p, sizeof w);
		if (IMMP(w) || w == ABSENT)
			continue;
#ifdef CTIL_VALLOC_OBJS
		/* With a runtime base the compiler can keep only index * stride over an
		 * allocation, e.g. the byte offset of a cons while constructing a list.
		 * Treat it like a candidate index, never as an address to dereference. */
		if (w && !(w & 1u)) {
			uint32_t idx = w;
			for (unsigned shift = 1; !(idx & 1u); shift++) {
				uint32_t kinds = scaled_kinds[shift];
				idx >>= 1;
				for (; kinds; kinds &= kinds - 1) {
					int k = (int)CTZ64(kinds);
					if (idx >= g_box[k].first && idx < g_box[k].top)
						gc_mark_inline(H_MAKE(k, idx));
				}
			}
		}
#endif
		if (w <= CTIL_INDEX_MASK) {
			/* an index with no kind (a local the compiler keeps as H_IDX(x), not x): the object of that
			 * index in every container */
			int k;
			for (k = 0; k < K_NKINDS; k++)
				if (!in_estk(H_MAKE(k, w)))
					gc_mark(H_MAKE(k, w));
		} else if (H_KIND(w) < K_NKINDS && !in_estk(w))
			gc_mark(w);
	}
	a = ((uintptr_t)from + sizeof(uintptr_t) - 1) & ~(uintptr_t)(sizeof(uintptr_t) - 1);
	for (p = (const char *)a; p + sizeof(uintptr_t) <= e; p += sizeof(uintptr_t)) {
		uintptr_t w;
		int lo = 0, hi = g_nspans;
		memcpy(&w, p, sizeof w);
		if (w < g_spans_lo || w >= g_spans_hi)
			continue;
		while (lo < hi) {
			int mid = (lo + hi) / 2;
			if (w < g_spans[mid].lo)
				hi = mid;
			else if (w >= g_spans[mid].hi)
				lo = mid + 1;
			else {
				L o = H_MAKE(g_spans[mid].k, (w - g_spans[mid].lo) / g_spans[mid].size);
				if (!in_estk(o))
					gc_mark(o);
				break;
			}
		}
	}
}

static L symtab_mark_all(void);

static void finalize(L o)
{
	switch (KIND(o)) {
	case K_STR:
		free(STR_P(o));
		break;
	case K_VEC:
		free(VEC_P(o));
		break;
	case K_PVEC:
		free(PVEC_P(o));
		break;
	case K_STRUCT:
		free(STRUCT_SLOTS(o));
		break;
	case K_HASH:
		free(HASH_KEYS(o));
		free(HASH_VALS(o));
		break;
	case K_STREAM:
		free(STREAM_BUF(o));
		break;
	default:
		break;
	}
}

static size_t live_count(void)
{
	size_t n = 0;
	int k;
	for (k = 0; k < K_NKINDS; k++)
		n += g_box[k].used;
	return n;
}

/* whether kind K's objects own memory that finalize gives back */
static int owns_memory(int k)
{
	return k == K_STR || k == K_VEC || k == K_PVEC || k == K_STRUCT || k == K_HASH || k == K_STREAM || k == K_SYM;
}

static void gc_collect_inner(void)
{
	size_t i;
	int k;
	uint32_t used[K_NKINDS];
	char here;
	for (i = 0; i < npre_fns; i++)
		pre_fns[i]();
	/* roots */
	symtab_mark_all();
	for (i = 0; i < nroots; i++)
		gc_mark(*roots[i]);
	for (i = 0; i < nroot_fns; i++)
		root_fns[i]();
	if (stack_bottom) {
		char *lo = &here < stack_bottom ? &here : stack_bottom;
		char *hi = &here < stack_bottom ? stack_bottom : &here;
		scan_range(lo, hi);
	}
	while (mark_sp)
		trace(mark_stack[--mark_sp]);
	for (k = 0; k < K_NKINDS; k++)
		used[k] = g_box[k].used;
	/* sweep: a resident slot left unmarked is free again, its residency bit cleared 64 at a time; only the
	 * kinds that own memory look at each one */
	for (k = 0; k < K_NKINDS; k++) {
		box *b = &g_box[k];
		uint32_t w, nw = (b->top + 63) / 64, first_w = b->first / 64;
		uint32_t first_free = UINT32_MAX, last_live_w = 0;
		int any_live = 0;
		for (w = first_w; w < nw; w++) {
			uint64_t dead = b->res[w] & ~b->mark[w];
			uint64_t live;
			if (k == K_SYM && w == 0)
				dead &= ~(uint64_t)2; /* ABSENT */
			b->mark[w] = 0;
			if (dead) {
				b->res[w] &= ~dead;
				b->used -= POPCOUNT64(dead);
				if (owns_memory(k))
					for (; dead; dead &= dead - 1)
						finalize(H_MAKE(k, w * 64 + CTZ64(dead)));
			}
			live = b->res[w];
			if (live) {
				last_live_w = w;
				any_live = 1;
			}
			if (first_free == UINT32_MAX) {
				uint64_t avail = ~live;
				if (w == first_w)
					avail &= (~(uint64_t)0 << (b->first & 63));
				if (avail)
					first_free = w * 64 + CTZ64(avail);
			}
		}
		if (any_live) {
			uint32_t nt = (last_live_w + 1) * 64;
			if (nt > b->max)
				nt = b->max;
			if (nt < b->first)
				nt = b->first;
			if (nt < b->top)
				b->top = nt;
		} else if (b->first < b->top) {
			b->top = b->first;
		}
		b->cur = (first_free != UINT32_MAX && first_free < b->max) ? first_free : b->top;
		if (b->cur < b->first)
			b->cur = b->first;
		if (b->hwm > b->top) {
			box_trim_pages(k, b->top, b->hwm);
			b->hwm = b->top;
		}
		b->due = box_next_due(b);
	}
	int_tab_rebuild();
	bc_post_gc();
	live_after_gc = live_count();
	gc_count++;
	if (ctil_opt.gc_stats) {
		fprintf(stderr, "ctil: gc %lu: %zu made since the last, %zu live; in use at the collection:", gc_count,
			ctil_made, live_after_gc);
		for (k = 0; k < K_NKINDS; k++)
			if (used[k])
				fprintf(stderr, " %s %u of %u,", g_box[k].what, used[k], (unsigned)g_box[k].max);
		fputc('\n', stderr);
	}
	ctil_made = 0;
	ctil_cut_due = 0;
}

size_t ctil_objects(void) { return live_count(); }

void gc_collect(void)
{
#if defined(__GNUC__) && !defined(__xspe_cc__)
	/* every callee-saved register onto this frame, as it is: glibc's setjmp mangles some (rbp on x86-64),
	 * and a handle may live in one */
	__builtin_unwind_init();
#else
	jmp_buf regs; /* the callee-saved registers, onto the stack the scan reads */
	(void)CTIL_SETJMP(regs);
#endif
	gc_collect_inner();
}

L gc_cut(L keep)
{
	L stk = estk_top;
	estk_cons(keep, NIL); /* KEEP may be in no callee-saved register, nor on the stack */
	gc_collect();
	estk_release(stk);
	return keep;
}


/* a slot of kind K's container, all its fields 0 but its objects ABSENT */
static void box_full(const box *b)
#if defined(__GNUC__)
    __attribute__((noreturn))
#endif
    ;
static void box_full(const box *b)
{
	ctil_error(ABSENT,
		   "the %s container is full: %s is %u, all in use; %zu objects were made since the last "
		   "collection (one runs where a call returns, once CTIL_PHASE_OBJECTS = %u were made or a "
		   "container used half the room it had left)",
		   b->what, b->macro, (unsigned)b->max, ctil_made, (unsigned)CTIL_PHASE_OBJECTS);
}

/* the first slot from the cursor whose residency bit is clear (symbol 1's, ABSENT's, never is) */
static uint32_t slot_new_slow(int k)
{
	box *b = &g_box[k];
	uint32_t i, w = b->cur >> 6, nw = (b->max + 63) / 64;
	uint64_t avail;
	if (w >= nw)
		box_full(b);
	avail = ~b->res[w] & (~(uint64_t)0 << (b->cur & 63));
	while (!avail) {
		if (++w >= nw)
			box_full(b);
		avail = ~b->res[w];
	}
	i = w * 64 + CTZ64(avail);
	if (i >= b->max)
		box_full(b);
#ifdef CTIL_WIN32_VALLOC
	if (i >= b->committed)
		win_box_commit_to(k, i + 1);
#endif
	b->cur = i + 1;
	if (i >= b->top) {
		b->top = i + 1;
		if (b->top > b->hwm)
			b->hwm = b->top;
	}
	if (++b->used >= b->due)
		ctil_cut_due = 1;
	BIT_SET(b->res, i);
	return i;
}

static inline uint32_t slot_new_fast(int k)
{
	box *b = &g_box[k];
	uint32_t i = b->cur;
	if (i >= b->top && i < b->max && !BIT_GET(b->res, i)) {
#ifdef CTIL_WIN32_VALLOC
		if (i >= b->committed)
			win_box_commit_to(k, i + 1);
#endif
		b->cur = b->top = i + 1;
		if (b->top > b->hwm)
			b->hwm = b->top;
		if (++b->used >= b->due)
			ctil_cut_due = 1;
		BIT_SET(b->res, i);
		return i;
	}
	return slot_new_slow(k);
}

static inline uint32_t slot_alloc(int kind)
{
	uint32_t i;
	/* --gc-stress N collects at the allocation itself, a stricter place than a call's return */
	if (ctil_opt.gc_stress > 0 && gc_enabled && ctil_made >= (size_t)ctil_opt.gc_stress)
		gc_collect();
	i = slot_new_fast(kind);
	if (++ctil_made >= ctil_phase_limit)
		ctil_cut_due = 1;
	return i;
}

L obj_new(int kind)
{
	uint32_t i = slot_alloc(kind);
	L o = H_MAKE(kind, i);
	g_obj_file[kind][i] = 0;
	g_obj_line[kind][i] = 0;
	switch (kind) {
	case K_SYM:
		SYM_NV(o) = NV_NONE;
		SYM_VALUE(o) = SYM_FN(o) = SYM_PLIST(o) = SYM_KW(o) = ABSENT;
		SYM_FLAGS(o) = SYM_ID(o) = 0;
		SYM_HOME(o) = NULL;
		break;
	case K_CONS:
		CAR(o) = CDR(o) = ABSENT;
		break;
	case K_INT:
		memset(&g_objs.i.v[i], 0, sizeof g_objs.i.v[i]);
		break;
	case K_FLT:
		FLT_V(o) = 0;
		FLT_DBL(o) = 0;
		break;
	case K_STR:
		STR_P(o) = NULL;
		STR_N(o) = 0;
		break;
	case K_CHR:
		CHR_CODE(o) = 0;
		break;
	case K_PRIM:
		PRIM_NAME(o) = NULL;
		PRIM_FN(o) = NULL;
		PRIM_MIN(o) = PRIM_MAX(o) = 0;
		break;
	case K_FN:
		FN_NAME(o) = FN_PARAMS(o) = FN_BODY(o) = FN_ENV(o) = FN_FENV(o) = FN_PKG(o) = ABSENT;
		FN_BC(o) = 0;
		break;
	case K_VEC:
		VEC_P(o) = NULL;
		VEC_N(o) = 0;
		break;
	case K_STRUCT:
		STRUCT_TYPE(o) = ABSENT;
		STRUCT_SLOTS(o) = NULL;
		STRUCT_N(o) = 0;
		break;
	case K_HASH:
		HASH_KEYS(o) = HASH_VALS(o) = NULL;
		HASH_CAP(o) = HASH_COUNT(o) = HASH_TOMBS(o) = 0;
		HASH_TEST(o) = 0;
		break;
	case K_STREAM:
		STREAM_F(o) = NULL;
		STREAM_BUF(o) = NULL;
		STREAM_N(o) = STREAM_CAP(o) = STREAM_POS(o) = 0;
		STREAM_INPUT(o) = 0;
		break;
	case K_PKG:
		PKG_P(o) = NULL;
		break;
	case K_PVEC:
		PVEC_P(o) = NULL;
		PVEC_N(o) = 0;
		PVEC_TYPE(o) = 0;
		PVEC_DIRTY(o) = 0;
		break;
	default:
		break;
	}
	return o;
}

/* a shallow copy of a closure or a structure (the structure's slots are its caller's to copy) */
L obj_clone(L o)
{
	L c = obj_new(KIND(o));
	switch (KIND(o)) {
	case K_FN:
		FN_NAME(c) = FN_NAME(o);
		FN_PARAMS(c) = FN_PARAMS(o);
		FN_BODY(c) = FN_BODY(o);
		FN_ENV(c) = FN_ENV(o);
		FN_FENV(c) = FN_FENV(o);
		FN_PKG(c) = FN_PKG(o);
		FN_BC(c) = 0;
		break;
	case K_STRUCT:
		STRUCT_TYPE(c) = STRUCT_TYPE(o);
		STRUCT_SLOTS(c) = STRUCT_SLOTS(o);
		STRUCT_N(c) = STRUCT_N(o);
		break;
	default:
		ctil_error(o, "internal: obj_clone of a kind it does not copy");
	}
	OBJ_FILE(c) = OBJ_FILE(o);
	OBJ_LINE(c) = OBJ_LINE(o);
	return c;
}

static L new_obj(int kind) { return obj_new(kind); }

L *absent_slots(size_t n)
{
	L *p = malloc((n ? n : 1) * sizeof *p);
	size_t i;
	if (!p) {
		fputs("ctil: out of memory\n", stderr);
		exit(2);
	}
	for (i = 0; i < n; i++)
		p[i] = ABSENT;
	return p;
}

L T;
L S_QUOTE, S_QUASI, S_UNQUOTE, S_UNQUOTE_SPLICING, S_FUNCTION, S_LAMBDA,
    S_OPTIONAL, S_REST, S_BODY, S_KEY, S_AUX, S_ALLOW_OTHER_KEYS, S_WHOLE,
    S_ENVIRONMENT, S_DECLARE;

L cons(L a, L d)
{
	uint32_t i = slot_alloc(K_CONS);
	L o = H_MAKE(K_CONS, i);
	g_objs.cons.car[i] = a;
	g_objs.cons.cdr[i] = d;
	if (ctil_cur_form != ABSENT) {
		g_objs.cons.file[i] = OBJ_FILE(ctil_cur_form);
		g_objs.cons.line[i] = OBJ_LINE(ctil_cur_form);
	} else {
		g_objs.cons.file[i] = 0;
		g_objs.cons.line[i] = 0;
	}
	return o;
}

/* the integers from -256 to -1 were shared objects before immediates: they still are (NIL, the zeroed
 * slot, is no integer: not made yet) */
#define SMALL_MIN (-256)
static L small_negs[-SMALL_MIN];

static void mark_small_negs(void)
{
	int i;
	for (i = 0; i < -SMALL_MIN; i++)
		gc_mark(small_negs[i]);
}

/* Weak hash-consing table for live boxed integers (K_INT), excluding small_negs (-256..-1):
 * each entry stores (idx + 1), with 0 = empty. Heap-allocated so it adds 0 bytes to ctil's
 * static image, and rebuilt from surviving live K_INT slots on each GC sweep so tombstones
 * never accumulate and duplicate bignums reuse one canonical slot. */
static uint32_t *int_tab;
static uint32_t int_tab_cap;
static uint32_t int_tab_n;

static inline uint64_t int_mix64(uint64_t h)
{
	h ^= h >> 33;
	h *= 0xff51afd7ed558ccdull;
	h ^= h >> 33;
	h *= 0xc4ceb9fe1a85ec53ull;
	h ^= h >> 33;
	return h;
}

/* Canonical hash shared by mk_int, mk_int64, mk_int_u64 and int_tab_rebuild:
 * values whose upper words w[1..IV_WORDS-1] are all 0 or all ~0 hash from (w[0], ext). */
static inline uint64_t iv_hash_word(uint64_t w0, uint64_t ext)
{
	return int_mix64(w0 ^ (ext & 0x9E3779B97F4A7C15ull));
}

static uint64_t iv_hash_wide(const iv *v)
{
	uint64_t h = int_mix64(v->w[0]);
	int i;
	for (i = 1; i < IV_WORDS; i++)
		if (v->w[i])
			h = int_mix64(h ^ v->w[i] ^ ((uint64_t)i * 0xBF58476D1CE4E5B9ull));
	return h;
}

static uint64_t iv_hash_any(const iv *v)
{
	uint64_t any = 0, all = ~(uint64_t)0;
	int i;
	for (i = 1; i < IV_WORDS; i++)
		any |= v->w[i], all &= v->w[i];
	if (any == 0)
		return iv_hash_word(v->w[0], 0);
	if (all == ~(uint64_t)0)
		return iv_hash_word(v->w[0], ~(uint64_t)0);
	return iv_hash_wide(v);
}

static inline int iv_eq_word(const iv *v, uint64_t w0, uint64_t ext)
{
	int i;
	if (v->w[0] != w0)
		return 0;
	for (i = 1; i < IV_WORDS; i++)
		if (v->w[i] != ext)
			return 0;
	return 1;
}

static void int_tab_grow(uint32_t min_cap)
{
	uint32_t ncap = int_tab_cap ? int_tab_cap * 2 : 4096u;
	uint32_t *nt, i, mask;
	while (ncap < min_cap)
		ncap *= 2;
	nt = calloc(ncap, sizeof *nt);
	if (!nt) {
		fputs("ctil: out of memory in integer intern table\n", stderr);
		exit(2);
	}
	mask = ncap - 1;
	for (i = 0; i < int_tab_cap; i++) {
		uint32_t e = int_tab[i];
		if (e) {
			uint32_t s = (uint32_t)iv_hash_any(&g_objs.i.v[e - 1]) & mask;
			while (nt[s])
				s = (s + 1) & mask;
			nt[s] = e;
		}
	}
	free(int_tab);
	int_tab = nt;
	int_tab_cap = ncap;
}

static void int_tab_insert(uint32_t idx, uint64_t h)
{
	uint32_t mask, s;
	if (!int_tab_cap || (int_tab_n + 1) * 2 > int_tab_cap)
		int_tab_grow(int_tab_cap ? int_tab_cap * 2 : 4096u);
	mask = int_tab_cap - 1;
	s = (uint32_t)h & mask;
	while (int_tab[s])
		s = (s + 1) & mask;
	int_tab[s] = idx + 1;
	int_tab_n++;
}

static void int_tab_rebuild(void)
{
	box *b = &g_box[K_INT];
	uint32_t need = 4096u, w, nw = (b->top + 63) / 64, mask;
	if (!int_tab_cap)
		return;
	while (need < b->used * 2 + 16)
		need *= 2;
	if (need > int_tab_cap || (int_tab_cap > 4096u && int_tab_cap > need * 4)) {
		free(int_tab);
		int_tab = calloc(need, sizeof *int_tab);
		if (!int_tab) {
			fputs("ctil: out of memory in integer intern table\n", stderr);
			exit(2);
		}
		int_tab_cap = need;
	} else {
		memset(int_tab, 0, (size_t)int_tab_cap * sizeof *int_tab);
	}
	int_tab_n = 0;
	mask = int_tab_cap - 1;
	for (w = 0; w < nw; w++) {
		uint64_t live = b->res[w];
		for (; live; live &= live - 1) {
			uint32_t idx = w * 64 + CTZ64(live);
			const iv *vp = &g_objs.i.v[idx];
			uint32_t s;
			int dup = 0;
			if ((int64_t)vp->w[0] >= SMALL_MIN && (int64_t)vp->w[0] < 0) {
				uint64_t all = ~(uint64_t)0;
				int j;
				for (j = 1; j < IV_WORDS; j++)
					all &= vp->w[j];
				if (all == ~(uint64_t)0)
					continue;
			}
			s = (uint32_t)iv_hash_any(vp) & mask;
			while (int_tab[s]) {
				if (iv_eq(g_objs.i.v[int_tab[s] - 1], *vp)) {
					dup = 1;
					break;
				}
				s = (s + 1) & mask;
			}
			if (!dup) {
				int_tab[s] = idx + 1;
				int_tab_n++;
			}
		}
	}
}

static L int_intern_word(uint64_t w0, uint64_t ext)
{
	uint64_t h = iv_hash_word(w0, ext);
	uint32_t idx;
	if (int_tab_cap) {
		uint32_t mask = int_tab_cap - 1;
		uint32_t s = (uint32_t)h & mask;
		uint32_t e;
		while ((e = int_tab[s]) != 0) {
			if (iv_eq_word(&g_objs.i.v[e - 1], w0, ext))
				return H_MAKE(K_INT, e - 1);
			s = (s + 1) & mask;
		}
	}
	idx = slot_alloc(K_INT);
	g_objs.i.file[idx] = 0;
	g_objs.i.line[idx] = 0;
	{
		int i;
		g_objs.i.v[idx].w[0] = w0;
		for (i = 1; i < IV_WORDS; i++)
			g_objs.i.v[idx].w[i] = ext;
	}
	int_tab_insert(idx, h);
	return H_MAKE(K_INT, idx);
}

iv int_iv(L o)
{
	if (IMMP(o))
		return iv_from_i64(ctil_imm_decode(o));
	return g_objs.i.v[H_IDX(o)];
}

/* an integer an immediate can hold is always one, never a box: eql and hash_obj rely on it */
L mk_int(iv v)
{
	uint64_t any = 0, all = ~(uint64_t)0;
	int i;
	for (i = 1; i < IV_WORDS; i++)
		any |= v.w[i], all &= v.w[i];
	if (v.w[0] <= (uint64_t)CTIL_IMM_MAX && any == 0)
		return ctil_imm_encode((int64_t)v.w[0]);
	if ((int64_t)v.w[0] >= SMALL_MIN && (int64_t)v.w[0] < 0 && all == ~(uint64_t)0) {
		int k = (int)(int64_t)v.w[0] - SMALL_MIN;
		if (small_negs[k] == NIL) {
			static int rooted;
			if (!rooted) {
				rooted = 1;
				gc_root_fn(mark_small_negs);
			}
			small_negs[k] = new_obj(K_INT);
			g_objs.i.v[H_IDX(small_negs[k])] = v;
		}
		return small_negs[k];
	}
	if (any == 0)
		return int_intern_word(v.w[0], 0);
	if (all == ~(uint64_t)0)
		return int_intern_word(v.w[0], ~(uint64_t)0);
	{
		uint64_t h = iv_hash_wide(&v);
		uint32_t idx;
		if (int_tab_cap) {
			uint32_t mask = int_tab_cap - 1;
			uint32_t s = (uint32_t)h & mask;
			uint32_t e;
			while ((e = int_tab[s]) != 0) {
				if (iv_eq(g_objs.i.v[e - 1], v))
					return H_MAKE(K_INT, e - 1);
				s = (s + 1) & mask;
			}
		}
		idx = slot_alloc(K_INT);
		g_objs.i.file[idx] = 0;
		g_objs.i.line[idx] = 0;
		g_objs.i.v[idx] = v;
		int_tab_insert(idx, h);
		return H_MAKE(K_INT, idx);
	}
}

L mk_int64(int64_t v)
{
	if (ctil_imm_fits(v))
		return ctil_imm_encode(v);
	if (v >= SMALL_MIN && v < 0) {
		int k = (int)v - SMALL_MIN;
		if (small_negs[k] == NIL) {
			static int rooted;
			if (!rooted) {
				rooted = 1;
				gc_root_fn(mark_small_negs);
			}
			small_negs[k] = new_obj(K_INT);
			g_objs.i.v[H_IDX(small_negs[k])] = iv_from_i64(v);
		}
		return small_negs[k];
	}
	return int_intern_word((uint64_t)v, v < 0 ? ~(uint64_t)0 : 0);
}

L mk_int_u64(uint64_t v)
{
	if (v <= (uint64_t)CTIL_IMM_MAX)
		return CTIL_IMM_BIT | (uint32_t)v;
	return int_intern_word(v, 0);
}

L mk_flt(double v, int dbl)
{
	L o = new_obj(K_FLT);
	FLT_V(o) = v;
	FLT_DBL(o) = dbl;
	return o;
}

static unsigned char *str_no_pkg_bits;

void str_set_no_pkg_note(L o)
{
	if (!STRP(o))
		return;
	if (!str_no_pkg_bits) {
		str_no_pkg_bits = calloc((CTIL_MAX_STRINGS + 7) / 8, 1);
		if (!str_no_pkg_bits)
			return;
	}
	str_no_pkg_bits[H_IDX(o) >> 3] |= (unsigned char)(1u << (H_IDX(o) & 7));
}

int str_no_pkg_note(L o)
{
	if (!STRP(o) || !str_no_pkg_bits)
		return 0;
	return (str_no_pkg_bits[H_IDX(o) >> 3] & (1u << (H_IDX(o) & 7))) != 0;
}

L mk_str(const char *p, size_t n)
{
	/* the characters copied before the object is made: making it may collect, and P may be the storage of
	   an object that only this call still reads (FORMAT NIL's stream, #806), which the collection frees */
	char *q = malloc(n + 1);
	L o;
	if (!q) {
		fprintf(stderr, "ctil: out of memory for a string of %zu characters\n", n);
		exit(2);
	}
	memcpy(q, p, n);
	q[n] = 0;
	o = new_obj(K_STR);
	STR_P(o) = q;
	STR_N(o) = n;
	if (str_no_pkg_bits)
		str_no_pkg_bits[H_IDX(o) >> 3] &= (unsigned char)~(1u << (H_IDX(o) & 7));
	return o;
}

/* the characters from 0 to 255, one object each, made once and kept: a character is never changed, and
 * EQL compares them by code anyway (NIL, the zeroed slot, is no character: not made yet) */
static L chars[256];

static void mark_chars(void)
{
	int i;
	for (i = 0; i < 256; i++)
		gc_mark(chars[i]);
}

L mk_chr(int c)
{
	L o;
	if (c >= 0 && c < 256 && chars[c] != NIL)
		return chars[c];
	o = new_obj(K_CHR);
	CHR_CODE(o) = c;
	if (c >= 0 && c < 256) {
		static int rooted;
		if (!rooted) {
			rooted = 1;
			gc_root_fn(mark_chars);
		}
		chars[c] = o;
	}
	return o;
}

L mk_vec(size_t n, L init)
{
	L o = new_obj(K_VEC);
	size_t i;
	VEC_P(o) = malloc((n ? n : 1) * sizeof(L));
	VEC_N(o) = n;
	for (i = 0; i < n; i++)
		VEC_P(o)[i] = init;
	return o;
}

/* ---- packed vectors (lisp.h) ------------------------------------------------ */

size_t pv_size(int type)
{
	int bits = type < 0 ? -type : type;
	if (type == PV_SINGLE)
		return sizeof(float);
	if (type == PV_DOUBLE)
		return sizeof(double);
	return bits <= 8 ? 1 : bits <= 16 ? 2 : bits <= 32 ? 4 : 8;
}

void *pv_buf(L v)
{
	void *p = PVEC_P(v);
	if (!p) {
		size_t n = PVEC_N(v), w = pv_size(PVEC_TYPE(v));
		p = calloc(n ? n : 1, w);
		if (!p)
			ctil_error(ABSENT, "no memory for a packed vector of %zu elements of %zu bytes", n, w);
		PVEC_P(v) = p;
	}
	return p;
}

L mk_pvec(size_t n, int type)
{
	L o = new_obj(K_PVEC);
	PVEC_P(o) = NULL;
	PVEC_N(o) = n;
	PVEC_TYPE(o) = (signed char)type;
	PVEC_DIRTY(o) = 0;
	return o;
}

int pv_parse_type(L spec)
{
	L n;
	if (SYMBOLP(spec) && spec != NIL) {
		if (NV_EQ(SYM_NV(spec), NV(SINGLE_FLOAT)))
			return PV_SINGLE;
		if (NV_EQ(SYM_NV(spec), NV(DOUBLE_FLOAT)))
			return PV_DOUBLE;
		return 0;
	}
	if (!CONSP(spec) || !SYMBOLP(CAR(spec)) || !CONSP(CDR(spec)) || CDR(CDR(spec)) != NIL)
		return 0;
	n = CAR(CDR(spec));
	if (!IMMP(n) || ctil_imm_decode(n) < 1 || ctil_imm_decode(n) > 64)
		return 0;
	if (NV_EQ(SYM_NV(CAR(spec)), NV(UNSIGNED_BYTE)))
		return (int)ctil_imm_decode(n);
	if (NV_EQ(SYM_NV(CAR(spec)), NV(SIGNED_BYTE)))
		return -(int)ctil_imm_decode(n);
	return 0;
}

L pv_type_spec(int type)
{
	if (type == PV_SINGLE)
		return intern("SINGLE-FLOAT");
	if (type == PV_DOUBLE)
		return intern("DOUBLE-FLOAT");
	return list2(intern(type < 0 ? "SIGNED-BYTE" : "UNSIGNED-BYTE"), mk_int64(type < 0 ? -type : type));
}

int pv_fits(int type, L x)
{
	int bits = type < 0 ? -type : type;
	iv v;
	if (type == PV_SINGLE || type == PV_DOUBLE)
		return KIND(x) == K_FLT && FLT_DBL(x) == (type == PV_DOUBLE);
	if (IMMP(x)) { /* 0 to 2^31 - 1 */
		int64_t w = ctil_imm_decode(x);
		return type > 0 ? bits >= 32 || (w >> bits) == 0 : bits >= 33 || w < (INT64_C(1) << (bits - 1));
	}
	if (!INTP(x))
		return 0;
	v = INT_IV(x);
	if (type > 0)
		return !iv_negp(v) && iv_fits_u64(v) && (bits == 64 || (iv_lo(v) >> bits) == 0);
	return iv_fits_i64(v) && (bits == 64 || (iv_to_i64(v) >= -(INT64_C(1) << (bits - 1)) &&
						 iv_to_i64(v) < (INT64_C(1) << (bits - 1))));
}

/* element I of a vector of integers in 64 bits, a signed one with its sign */
static uint64_t pv_word(L v, size_t i)
{
	const void *p = PVEC_P(v);
	int type = PVEC_TYPE(v), size = (int)pv_size(type);
	if (!p)
		return 0;
	switch (type < 0 ? -size : size) {
	case 1:
		return ((const uint8_t *)p)[i];
	case 2:
		return ((const uint16_t *)p)[i];
	case 4:
		return ((const uint32_t *)p)[i];
	case -1:
		return (uint64_t)(int64_t)((const int8_t *)p)[i];
	case -2:
		return (uint64_t)(int64_t)((const int16_t *)p)[i];
	case -4:
		return (uint64_t)(int64_t)((const int32_t *)p)[i];
	default:
		return ((const uint64_t *)p)[i];
	}
}

iv pv_int(L v, size_t i)
{
	uint64_t w = pv_word(v, i);
	return PVEC_TYPE(v) < 0 ? iv_from_i64((int64_t)w) : iv_from_u64(w);
}

double pv_float(L v, size_t i)
{
	const void *p = PVEC_P(v);
	if (!p)
		return 0.0;
	return PVEC_TYPE(v) == PV_SINGLE ? (double)((const float *)p)[i] : ((const double *)p)[i];
}

L pv_ref(L v, size_t i)
{
	int type = PVEC_TYPE(v);
	uint64_t w;
	if (type == PV_SINGLE || type == PV_DOUBLE)
		return mk_flt(pv_float(v, i), type == PV_DOUBLE);
	w = pv_word(v, i);
	return type < 0 || w <= (uint64_t)INT64_MAX ? mk_int64((int64_t)w) : mk_int(iv_from_u64(w));
}

void pv_put(L v, size_t i, L x)
{
	void *p;
	int type = PVEC_TYPE(v);
	uint64_t w;
	if (type == PV_SINGLE) {
		float f = (float)FLT_V(x);
		if (f != 0.0f || signbit(f))
			PVEC_DIRTY(v) = 1;
		else if (!PVEC_DIRTY(v))
			return;
		p = pv_buf(v);
		((float *)p)[i] = f;
		return;
	}
	if (type == PV_DOUBLE) {
		double d = FLT_V(x);
		if (d != 0.0 || signbit(d))
			PVEC_DIRTY(v) = 1;
		else if (!PVEC_DIRTY(v))
			return;
		p = pv_buf(v);
		((double *)p)[i] = d;
		return;
	}
	w = IMMP(x) ? (uint64_t)ctil_imm_decode(x) : iv_lo(INT_IV(x)); /* the low bytes of the two's complement */
	if (w != 0)
		PVEC_DIRTY(v) = 1;
	else if (!PVEC_DIRTY(v))
		return;
	p = pv_buf(v);
	switch (pv_size(type)) {
	case 1:
		((uint8_t *)p)[i] = (uint8_t)w;
		break;
	case 2:
		((uint16_t *)p)[i] = (uint16_t)w;
		break;
	case 4:
		((uint32_t *)p)[i] = (uint32_t)w;
		break;
	default:
		((uint64_t *)p)[i] = w;
		break;
	}
}

int pv_zero_at(L v, size_t i)
{
	size_t w = pv_size(PVEC_TYPE(v)), k;
	const unsigned char *b;
	if (!PVEC_P(v))
		return 1;
	b = (const unsigned char *)PVEC_P(v) + i * w;
	for (k = 0; k < w; k++)
		if (b[k])
			return 0;
	return 1;
}

void arr_set(L v, size_t i, L x, L form)
{
	if (KIND(v) == K_VEC) {
		VEC_P(v)[i] = x;
		return;
	}
	if (!pv_fits(PVEC_TYPE(v), x))
		ctil_error(form, "%s is not of type %s, the element type of the array", print_to_string(x, 1),
			   print_to_string(pv_type_spec(PVEC_TYPE(v)), 1));
	pv_put(v, i, x);
}

/* ---- symbols -------------------------------------------------------------- */

static unsigned sym_count; /* every symbol, interned or not: stable ids */

static L new_symbol(nview name)
{
	L s = new_obj(K_SYM);
	SYM_NV(s) = name;
	SYM_VALUE(s) = ABSENT;
	SYM_FN(s) = ABSENT;
	SYM_PLIST(s) = NIL;
	SYM_ID(s) = sym_count++;
	SYM_HOME(s) = NULL;
	return s;
}

/* ---- packages ------------------------------------------------------------ */

pkg *pkg_cl, *pkg_user, *pkg_kw;
static pkg *packages;
static int cl_sealed;

struct pkg_alias {
	char *from;
	char *to;
};
static struct pkg_alias *pkg_aliases;
static int pkg_alias_n, pkg_alias_cap;

struct file_pkg_aliases {
	struct pkg_alias *entries;
	int n;
	int scoped; /* 1 for user files (after cl_sealed); 0 for prelude/unknown -> use active aliases */
};
static struct file_pkg_aliases file_aliases[4096];

static char *dup_upper(const char *s)
{
	size_t i, n = strlen(s);
	char *r = malloc(n + 1);
	if (!r) {
		fputs("ctil: out of memory in package alias\n", stderr);
		exit(1);
	}
	for (i = 0; i < n; i++)
		r[i] = (char)toupper((unsigned char)s[i]);
	r[n] = '\0';
	return r;
}

static const char *alias_lookup(const struct pkg_alias *tab, int n, const char *name)
{
	int i;
	for (i = 0; i < n; i++)
		if (!strcmp(tab[i].from, name))
			return tab[i].to;
	return name;
}

const char *pkg_alias_resolve(const char *name)
{
	if (!pkg_alias_n)
		return name;
	return alias_lookup(pkg_aliases, pkg_alias_n, name);
}

const char *pkg_alias_resolve_file(int file_id, const char *name)
{
	if (file_id > 0 && file_id < 4096 && file_aliases[file_id].scoped)
		return alias_lookup(file_aliases[file_id].entries, file_aliases[file_id].n, name);
	return pkg_alias_resolve(name);
}

const char *pkg_alias_resolve_form(L form, const char *name)
{
	int id = form != ABSENT ? (int)OBJ_FILE(form) : 0;
	return pkg_alias_resolve_file(id, name);
}

void pkg_alias_set(const char *from, const char *to)
{
	char *uf = dup_upper(from);
	char *ut = dup_upper(to);
	int i;
	if (!strcmp(uf, ut)) {
		/* A=A is an identity alias; clear any prior alias for A */
		pkg_alias_unset(uf);
		free(uf);
		free(ut);
		return;
	}
	for (i = 0; i < pkg_alias_n; i++) {
		const char *ef = pkg_aliases[i].from;
		const char *et = pkg_aliases[i].to;
		if (!strcmp(ef, uf))
			continue;
		if (!strcmp(ef, ut) && !strcmp(et, uf)) {
			fprintf(stderr, "ctil: --package-alias %s=%s forms an alias ring with %s=%s\n", uf, ut, ef, et);
			free(uf);
			free(ut);
			exit(2);
		}
		if (!strcmp(ef, ut) || !strcmp(et, uf)) {
			fprintf(stderr, "ctil: --package-alias %s=%s forms an alias chain with %s=%s\n", uf, ut, ef, et);
			free(uf);
			free(ut);
			exit(2);
		}
	}
	for (i = 0; i < pkg_alias_n; i++) {
		if (!strcmp(pkg_aliases[i].from, uf)) {
			free(uf);
			free(pkg_aliases[i].to);
			pkg_aliases[i].to = ut;
			return;
		}
	}
	if (pkg_alias_n == pkg_alias_cap) {
		int cap = pkg_alias_cap ? pkg_alias_cap * 2 : 8;
		struct pkg_alias *nv = realloc(pkg_aliases, (size_t)cap * sizeof *nv);
		if (!nv) {
			fputs("ctil: out of memory in package alias\n", stderr);
			exit(1);
		}
		pkg_aliases = nv;
		pkg_alias_cap = cap;
	}
	pkg_aliases[pkg_alias_n].from = uf;
	pkg_aliases[pkg_alias_n].to = ut;
	pkg_alias_n++;
}

void pkg_alias_unset(const char *from)
{
	char *uf = dup_upper(from);
	int i;
	for (i = 0; i < pkg_alias_n; i++) {
		if (!strcmp(pkg_aliases[i].from, uf)) {
			free(pkg_aliases[i].from);
			free(pkg_aliases[i].to);
			pkg_aliases[i] = pkg_aliases[--pkg_alias_n];
			break;
		}
	}
	free(uf);
}

void pkg_alias_clear(void)
{
	int i;
	for (i = 0; i < pkg_alias_n; i++) {
		free(pkg_aliases[i].from);
		free(pkg_aliases[i].to);
	}
	pkg_alias_n = 0;
}

pkg *pkg_make(const char *name)
{
	pkg *p = calloc(1, sizeof *p);
	p->nv = np_intern(name, strlen(name));
	p->name = np_str(p->nv);
	p->nicknames = NIL;
	p->obj = new_obj(K_PKG);
	PKG_P(p->obj) = p;
	p->next = packages;
	packages = p;
	return p;
}

pkg *pkg_find_raw(const char *name)
{
	pkg *p;
	nview v = NV_NONE;
	np_find(name, strlen(name), &v);
	for (p = packages; p; p = p->next) {
		L n;
		if (v.pos && NV_EQ(p->nv, v))
			return p;
		for (n = p->nicknames; n != ABSENT && CONSP(n); n = CDR(n))
			if (!strcmp(STR_P(CAR(n)), name))
				return p;
	}
	return NULL;
}

pkg *pkg_find(const char *name)
{
	return pkg_find_raw(pkg_alias_resolve(name));
}

pkg *pkg_find_in(L form, const char *name)
{
	return pkg_find_raw(pkg_alias_resolve_form(form, name));
}

/* the symbol of P named V: a name the pool does not have names no symbol */
static L tab_get(pkg *p, nview v)
{
	size_t mask, i;
	if (!p->cap || !v.pos)
		return ABSENT;
	mask = p->cap - 1;
	for (i = np_hash(v.pos) & mask; p->tab[i] != ABSENT; i = (i + 1) & mask)
		if (NV_EQ(SYM_NV(p->tab[i]), v))
			return p->tab[i];
	return ABSENT;
}

static void tab_put(pkg *p, L sym)
{
	size_t mask, i;
	if ((p->count + 1) * 2 > p->cap) {
		L *old = p->tab;
		size_t oc = p->cap, j;
		p->cap = p->cap ? p->cap * 2 : 1024;
		p->tab = absent_slots(p->cap);
		p->count = 0;
		for (j = 0; j < oc; j++)
			if (old[j] != ABSENT)
				tab_put(p, old[j]);
		free(old);
	}
	mask = p->cap - 1;
	for (i = np_hash(SYM_NV(sym).pos) & mask; p->tab[i] != ABSENT; i = (i + 1) & mask)
		if (p->tab[i] == sym)
			return;
	p->tab[i] = sym;
	p->count++;
}

L pkg_find_symbol(pkg *p, const char *name, size_t n, int *status)
{
	nview v = NV_NONE;
	L s;
	int i;
	np_find(name, n, &v);
	s = tab_get(p, v);
	if (s != ABSENT) {
		*status = (SYM_FLAGS(s) & SF_EXTERNAL) && SYM_HOME(s) == p ? 2 : 1;
		if ((SYM_FLAGS(s) & SF_EXTERNAL) && SYM_HOME(s) != p)
			*status = 1; /* imported */
		return s;
	}
	for (i = 0; i < p->nuse; i++) {
		s = tab_get(p->use[i], v);
		if (s != ABSENT && (SYM_FLAGS(s) & SF_EXTERNAL)) {
			*status = 3;
			return s;
		}
	}
	*status = 0;
	return ABSENT;
}

L pkg_intern(pkg *p, const char *name, size_t n)
{
	int st;
	L s = pkg_find_symbol(p, name, n, &st);
	if (s != ABSENT)
		return s;
	if (p == pkg_kw && name[0] != ':') {
		char *buf = malloc(n + 2);
		L r;
		buf[0] = ':';
		memcpy(buf + 1, name, n);
		r = pkg_intern(p, buf, n + 1);
		free(buf);
		return r;
	}
	s = new_symbol(np_intern(name, n));
	SYM_HOME(s) = p;
	tab_put(p, s);
	if (p == pkg_kw) {
		SYM_VALUE(s) = s;
		SYM_FLAGS(s) |= SF_CONST | SF_BOUND | SF_EXTERNAL;
	}
	/* COMMON-LISP: until it is sealed (after the prelude) everything is
	 * external; afterwards only ctil's %-prefixed builtins become so */
	if (p == pkg_cl && (!cl_sealed || name[0] == '%'))
		SYM_FLAGS(s) |= SF_EXTERNAL;
	return s;
}

/* keep exactly the standard names (and %-prefixed builtins) external */
void pkg_seal_cl(L names)
{
	size_t i;
	L n;
	for (i = 0; i < pkg_cl->cap; i++) {
		L sym = pkg_cl->tab[i];
		if (sym != ABSENT && SYM_HOME(sym) == pkg_cl && SYM_NAME(sym)[0] != '%')
			SYM_FLAGS(sym) &= ~SF_EXTERNAL;
	}
	for (n = names; CONSP(n); n = CDR(n)) {
		const char *nm = STR_P(CAR(n));
		SYM_FLAGS(pkg_intern(pkg_cl, nm, strlen(nm))) |= SF_EXTERNAL;
	}
	cl_sealed = 1;
}

void pkg_import(pkg *p, L sym)
{
	if (!SYM_HOME(sym))
		SYM_HOME(sym) = p;
	tab_put(p, sym);
}

void pkg_export(pkg *p, L sym)
{
	int st;
	const char *nm = SYM_NAME(sym);
	L present = pkg_find_symbol(p, nm, strlen(nm), &st);
	if (present == ABSENT || st == 3)
		pkg_import(p, sym);
	if (SYM_HOME(sym) == p || !SYM_HOME(sym))
		SYM_FLAGS(sym) |= SF_EXTERNAL;
	else {
		/* re-exporting an imported symbol: its external status lives on
		 * the symbol, which is shared */
		SYM_FLAGS(sym) |= SF_EXTERNAL;
	}
}

void pkg_use(pkg *p, pkg *u)
{
	int i;
	for (i = 0; i < p->nuse; i++)
		if (p->use[i] == u)
			return;
	if (p->nuse == p->usecap) {
		p->usecap = p->usecap ? p->usecap * 2 : 4;
		p->use = realloc(p->use, (size_t)p->usecap * sizeof *p->use);
	}
	p->use[p->nuse++] = u;
	if (u->export_deferred)
		p->uses_deferred = 1;
}

void pkg_mark_export_deferred(pkg *p)
{
	pkg *q;
	int i;
	if (!p)
		return;
	p->export_deferred = 1;
	for (q = packages; q; q = q->next)
		for (i = 0; i < q->nuse; i++)
			if (q->use[i] == p) {
				q->uses_deferred = 1;
				break;
			}
}

L pkg_all(void)
{
	L r = NIL;
	pkg *p;
	for (p = packages; p; p = p->next)
		r = cons(p->obj, r);
	return r;
}

static L S_PACKAGE = ABSENT;

pkg *cur_pkg(void)
{
	if (S_PACKAGE != ABSENT && (SYM_FLAGS(S_PACKAGE) & SF_BOUND) && SYM_VALUE(S_PACKAGE) != ABSENT &&
	    KIND(SYM_VALUE(S_PACKAGE)) == K_PKG)
		return PKG_P(SYM_VALUE(S_PACKAGE));
	return pkg_user ? pkg_user : pkg_cl;
}

pkg *pkg_designator(L x, L form)
{
	pkg *p;
	const char *n, *r;
	if (KIND(x) == K_PKG)
		return PKG_P(x);
	if (STRP(x))
		n = STR_P(x);
	else if (SYMBOLP(x))
		n = SYM_NAME(x)[0] == ':' ? SYM_NAME(x) + 1 : SYM_NAME(x);
	else
		ctil_error(form, "not a package designator");
	r = pkg_alias_resolve_form(form, n);
	p = pkg_find_raw(r);
	if (!p) {
		if (strcmp(r, n) != 0)
			ctil_error(form, "there is no package named %s (aliased from %s)", r, n);
		ctil_error(form, "there is no package named %s", n);
	}
	return p;
}

L sym_in(const char *pkgname, const char *name)
{
	pkg *p = pkg_find_raw(pkgname);
	int st;
	if (!p)
		return ABSENT;
	return pkg_find_symbol(p, name, strlen(name), &st);
}

L intern_n(const char *name, size_t n)
{
	if (n && name[0] == ':')
		return pkg_intern(pkg_kw, name, n);
	return pkg_intern(pkg_cl, name, n);
}

L intern(const char *name) { return intern_n(name, strlen(name)); }

static L symtab_mark_all(void)
{
	pkg *p;
	size_t i;
	for (p = packages; p; p = p->next) {
		gc_mark(p->obj);
		gc_mark(p->nicknames);
		for (i = 0; i < p->cap; i++)
			if (p->tab[i] != ABSENT)
				gc_mark(p->tab[i]);
	}
	gc_mark(ctil_cur_form);
	return NIL;
}

L make_symbol(const char *name)
{
	L s = new_symbol(np_intern(name, strlen(name)));
	SYM_FLAGS(s) |= SF_UNINTERNED;
	SYM_PLIST(s) = NIL;
	return s;
}

int is_keyword(L x) { return KIND(x) == K_SYM && SYM_NAME(x)[0] == ':'; }

L mk_prim(const char *name, prim_fn fn, int min, int max)
{
	L o = new_obj(K_PRIM);
	PRIM_NAME(o) = name;
	PRIM_FN(o) = fn;
	PRIM_MIN(o) = min;
	PRIM_MAX(o) = max;
	return o;
}

void defprim(const char *name, prim_fn fn, int min, int max)
{
	L s = intern(name);
	SYM_FN(s) = mk_prim(SYM_NAME(s), fn, min, max);
	SYM_FLAGS(s) |= SF_FBOUND | SF_BUILTIN;
}

/* ---- lists ---------------------------------------------------------------- */

L car(L x)
{
	if (x == NIL)
		return NIL;
	if (!CONSP(x))
		ctil_error(x, "CAR of non-list");
	return CAR(x);
}

L cdr(L x)
{
	if (x == NIL)
		return NIL;
	if (!CONSP(x))
		ctil_error(x, "CDR of non-list");
	return CDR(x);
}

L nth(int n, L x)
{
	while (n-- > 0)
		x = cdr(x);
	return car(x);
}

L list1(L a) { return cons(a, NIL); }
L list2(L a, L b) { return cons(a, list1(b)); }
L list3(L a, L b, L c) { return cons(a, list2(b, c)); }
L list4(L a, L b, L c, L d) { return cons(a, list3(b, c, d)); }

int list_length(L x)
{
	int n = 0;
	while (CONSP(x)) {
		n++;
		x = CDR(x);
	}
	return x == NIL ? n : -1;
}

L nreverse(L x)
{
	L r = NIL;
	while (CONSP(x)) {
		L n = CDR(x);
		CDR(x) = r;
		r = x;
		x = n;
	}
	return r;
}

L append2(L a, L b)
{
	L head = NIL, tail = NIL;
	if (a == NIL)
		return b;
	for (; CONSP(a); a = CDR(a)) {
		L c = cons(CAR(a), NIL);
		if (tail == NIL)
			head = c;
		else
			CDR(tail) = c;
		tail = c;
	}
	CDR(tail) = b;
	return head;
}

/* ---- files and errors ------------------------------------------------------ */

static const char *files[4096];
static int nfiles = 1; /* 0 = unknown */

int ctil_add_file(const char *path)
{
	int id;
	if (nfiles >= 4096)
		return 0;
	id = nfiles++;
	files[id] = ctil_strdup(path, strlen(path));
	if (cl_sealed) {
		file_aliases[id].scoped = 1;
		file_aliases[id].n = pkg_alias_n;
		if (pkg_alias_n > 0) {
			int i;
			file_aliases[id].entries = malloc((size_t)pkg_alias_n * sizeof *file_aliases[id].entries);
			if (!file_aliases[id].entries) {
				fputs("ctil: out of memory snapshotting package aliases\n", stderr);
				exit(1);
			}
			for (i = 0; i < pkg_alias_n; i++) {
				file_aliases[id].entries[i].from = dup_upper(pkg_aliases[i].from);
				file_aliases[id].entries[i].to = dup_upper(pkg_aliases[i].to);
			}
		} else {
			file_aliases[id].entries = NULL;
		}
	}
	return id;
}

const char *ctil_file_name(int id) { return id > 0 && id < nfiles ? files[id] : "?"; }

/* the file whose path ends with TAIL (whole names, '/' between them): LIKELY when it is that one, else the first; 0: none */
int ctil_file_by_tail(const char *tail, int likely)
{
	size_t n = strlen(tail);
	int k;
	if (!n)
		return 0;
	for (k = 0; k < nfiles; k++) {
		int id = k == 0 ? likely : k;
		const char *f;
		size_t m;
		if (id <= 0 || id >= nfiles)
			continue;
		f = files[id];
		m = strlen(f);
		if (m >= n && !strcmp(f + (m - n), tail) &&
		    (m == n || tail[0] == '/' || tail[0] == '\\' || f[m - n - 1] == '/' || f[m - n - 1] == '\\'))
			return id;
	}
	return 0;
}

jmp_buf *ctil_err_jmp;
char ctil_err_msg[1024];
L ctil_cur_form = ABSENT;

void ctil_check_if(L form)
{
	int n = list_length(form);
	if (n < 3 || n > 4)
		ctil_error(form, "IF takes a test, a then form and an optional else form, not %d forms", n - 1);
}

void ctil_error(L form, const char *fmt, ...)
{
	va_list ap;
	int n = 0;
	L where = form != ABSENT && OBJ_LINE(form) ? form : ctil_cur_form;
	if (where != ABSENT && OBJ_LINE(where))
		n = snprintf(ctil_err_msg, sizeof ctil_err_msg, "%s:%u: ", ctil_file_name(OBJ_FILE(where)),
			     OBJ_LINE(where));
	va_start(ap, fmt);
	vsnprintf(ctil_err_msg + n, sizeof ctil_err_msg - (size_t)n, fmt, ap);
	va_end(ap);
	if (form != ABSENT && (KIND(form) != K_CONS || CAR(form) != ABSENT)) {
		char *s = print_to_string(form, 1);
		size_t len = strlen(ctil_err_msg);
		snprintf(ctil_err_msg + len, sizeof ctil_err_msg - len, ": %.300s", s);
	}
	if (ctil_err_jmp)
		CTIL_LONGJMP(*ctil_err_jmp, 1);
	fprintf(stderr, "ctil: %s\n", ctil_err_msg);
	exit(1);
}

/* ---- initialisation of the base symbols ------------------------------------ */

void lisp_init_symbols(void);
void lisp_init_symbols(void)
{
	nm_init();
	pkg_cl = pkg_make("COMMON-LISP");
	pkg_kw = pkg_make("KEYWORD");
	if (intern("NIL") != NIL) {
		fprintf(stderr, "ctil: internal error: the symbol NIL is the object 0x%08x, not 0x%08x\n",
			(unsigned)intern("NIL"), (unsigned)NIL);
		abort();
	}
	SYM_PLIST(NIL) = NIL;
	SYM_VALUE(NIL) = NIL;
	SYM_FLAGS(NIL) |= SF_CONST | SF_BOUND;
	T = intern("T");
	SYM_PLIST(T) = NIL;
	SYM_VALUE(T) = T;
	SYM_FLAGS(T) |= SF_CONST | SF_BOUND;
	S_QUOTE = intern("QUOTE");
	S_QUASI = intern("QUASIQUOTE");
	S_UNQUOTE = intern("UNQUOTE");
	S_UNQUOTE_SPLICING = intern("UNQUOTE-SPLICING");
	S_FUNCTION = intern("FUNCTION");
	S_LAMBDA = intern("LAMBDA");
	S_OPTIONAL = intern("&OPTIONAL");
	S_REST = intern("&REST");
	S_BODY = intern("&BODY");
	S_KEY = intern("&KEY");
	S_AUX = intern("&AUX");
	S_ALLOW_OTHER_KEYS = intern("&ALLOW-OTHER-KEYS");
	S_WHOLE = intern("&WHOLE");
	S_ENVIRONMENT = intern("&ENVIRONMENT");
	S_DECLARE = intern("DECLARE");
	pkg_cl->nicknames = cons(mk_str("CL", 2), NIL);
	pkg_kw->nicknames = NIL;
	pkg_user = pkg_make("COMMON-LISP-USER");
	pkg_user->nicknames = cons(mk_str("CL-USER", 7), NIL);
	pkg_use(pkg_user, pkg_cl);
	S_PACKAGE = intern("*PACKAGE*");
	SYM_FLAGS(S_PACKAGE) |= SF_SPECIAL | SF_BOUND;
	SYM_VALUE(S_PACKAGE) = pkg_cl->obj; /* the prelude loads into CL */
}
