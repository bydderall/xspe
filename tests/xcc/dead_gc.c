/* dead_gc.c - verify whole-program dead-function/global GC and word-wide string.c.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include "dispatch.h"

/* ---- Unreachable dead code and large globals (must be pruned by GC) ---- */
static const unsigned char dead_static_blob[65536] = { 1, 2, 3, 4, 5, 6, 7, 8 };
const unsigned char dead_extern_blob[65536] = { 9, 10, 11, 12, 13, 14, 15, 16 };

static int
dead_static_fn(int x)
{
	return x + dead_static_blob[x & 65535];
}

int
dead_extern_fn(int x)
{
	return dead_static_fn(x) + dead_extern_blob[x & 65535];
}

/* ---- Live GC roots that MUST be preserved ---- */
static int ctor_state = 0;

__attribute__((constructor))
static void
gc_ctor_init(void)
{
	ctor_state = 42;
}

__attribute__((used))
int gc_used_sentinel = 0x13572468;

__attribute__((weak))
int
gc_weak_overridden(int x)
{
	return x - 999;
}

__attribute__((weak))
int
gc_weak_fallback(int x)
{
	return x + 77;
}

static int
live_indirect_a(int x)
{
	return x * 3 + 1;
}

static int
live_indirect_b(int x)
{
	return x * 5 + 2;
}

static int (*const live_vtable[2])(int) = {
	live_indirect_a,
	live_indirect_b,
};

static int
live_local_cb(int x)
{
	return x ^ 0x5A;
}

/* CBCDISP1 descriptor never referenced directly by main(): must stay live */
static int gc_disp_sw(int x) { return x + 100; }
int gc_disp_target(int x) { return x - 500; }

static const struct cbc_dispatch_tier gc_disp_tiers[1] = {
	{ 0ull, (cbc_dispatch_fn_t)gc_disp_sw },
};
CBC_DISPATCH_TIERS(gc_disp_unreferenced, gc_disp_target, gc_disp_tiers, 1, 0);

/* ---- Objects that nobody writes have their initialisers' values, and what only the other arm reaches goes ---- */
static unsigned char unw_dead_blob[8 << 20];
static int unw_off, unw_opened, unw_chain;
static const unsigned char unw_narrow = 0x1FF & 0xFE;	/* 254 */
static int unw_late;
static int unw_late = 7;
static struct { int a; } unw_struct;
static volatile int unw_volatile;
static int unw_taken, unw_in_table, unw_stepped;
static int unw_used __attribute__((used));	/* an asm may name it */
static int *const unw_table[1] = { &unw_in_table };

static int unw_dead_read(int x) { return unw_dead_blob[x & 0x7FFFFF]; }
static int unw_dead_local(int x) { return x + unw_dead_blob[1]; }
static int unw_dead_after(int x) { return x + unw_dead_blob[2]; }
static int unw_dead_loop(int x) { return x + unw_dead_blob[3]; }
static int unw_dead_chain(int x) { return x + unw_dead_blob[4]; }
static int unw_dead_both(int x) { return x + unw_dead_blob[5]; }
static int unw_dead_open(void) { unw_opened = 1; return unw_opened; }	/* the only writer, and nobody calls it */
static int unw_live_volatile(int x) { return x + 1000; }
static int unw_live_taken(int x) { return x + 2000; }
static int unw_live_table(int x) { return x + 3000; }
static int unw_live_stepped(int x) { return x + 4000; }
static int unw_live_used(int x) { return x + 5000; }
static int unw_live_label(int x) { return x + 6000; }
static int unw_live_case(int x) { return x + 7000; }
static int unw_live_kept(int x) { return x + 8000; }
static int unw_live_twice(int x) { return x + 9000; }
static int unw_live_through(int x) { return x + 10000; }

__attribute__((noinline))
static int
unw_known(int x)
{
	unsigned char off = unw_off;	/* as ctil writes a flag's read */
	int n = unw_off ? unw_dead_read(x) : x;
	int both, later;	/* and as it writes an "and" of two conditions */

	if (off == 1) {
		both = x == 3;
	} else {
		both = 0;
	}
	if (both) {
		later = unw_dead_both(x);
	} else {
		later = both;
	}
	if (later)
		n += unw_dead_both(later);
	if (off)
		n += unw_dead_local(x);
	if (!unw_opened && !unw_struct.a)
		n += 1;
	else if (unw_opened)
		n += unw_dead_loop(n);
	while (unw_opened && n < 100)
		n = unw_dead_loop(n);
	for (int i = 0; unw_off; i++)
		n = unw_dead_loop(n + i);
	if (unw_chain)
		n = unw_dead_chain(n);
	if (off)
		unw_chain = 1;		/* goes with its arm, and then what it opens */
	if (off || unw_opened)
		goto dead;
	return n + unw_narrow + unw_late;
dead:
	return unw_dead_after(n);
}

__attribute__((noinline))
static int
unw_entered(int x)
{
	int n = 0, turn = 0;

	if (unw_off) {
again:
		n += unw_live_label(x);
		turn = 2;
	}
	switch (x) {
	case 1:
		if (unw_off) {
	case 2:
			n += unw_live_case(x);
		}
	}
	if (turn++ == 0)
		goto again;
	return n;
}

/* what is behind an arm that leaves and one that is never taken, but entered: it runs */
__attribute__((noinline))
static int
unw_behind(int x)
{
	int n = 0;

	do {
		if (unw_off) {
in:
			n += 1;
		} else {
			if (x == 1)
				goto in;
			break;
		}
		n += 10;
	} while (0);
	switch (x) {
	case 2:
		if (!unw_off) {
			break;
		} else {
	case 3:
			n += 100;
		}
		n += 1000;
	}
	return n;
}

__attribute__((noinline))
static int
unw_may_change(int step)
{
	int n = 0;
	int *at = &unw_taken;

	*at = step;
	*unw_table[0] = step;
	unw_stepped += step;
	n += unw_volatile ? 1 : unw_live_volatile(1);
	n += unw_taken ? unw_live_taken(1) : 0;
	n += unw_in_table ? unw_live_table(1) : 0;
	n += unw_stepped ? unw_live_stepped(1) : 0;
	n += unw_used ? unw_live_used(1) : 1;
	return n;
}

/* objects with one assignment of a number that are another number somewhere all the same */
__attribute__((noinline))
static int
unw_assigned(int x)
{
	static int kept;
	int n = 0, twice, through, *at = &through;

	n += kept ? unw_live_kept(x) : 0;
	kept = 1;
	through = 0;
	*at = x;
	n += through ? unw_live_through(x) : 0;
	twice = 0;
	while (twice == 0)
		twice = x;
	n += twice ? unw_live_twice(x) : 0;
	return n;
}

/* ---- Word-wide & SWAR string.c verification ---- */
static int
check_memset(void)
{
	unsigned char buf[200];
	static const unsigned char vals[6] = { 0x00, 0x01, 0x7F, 0x80, 0xA5, 0xFF };
	size_t off, len, vi, i;

	for (vi = 0; vi < 6; vi++) {
		unsigned char fill = vals[vi];
		unsigned char guard = (unsigned char)(fill ^ 0x3C);

		for (off = 0; off < 8; off++) {
			for (len = 0; len <= 130; len++) {
				for (i = 0; i < sizeof buf; i++)
					buf[i] = guard;
				if (memset(buf + 16 + off, fill, len) != buf + 16 + off)
					return 1;
				for (i = 0; i < 16 + off; i++)
					if (buf[i] != guard)
						return 2;
				for (i = 0; i < len; i++)
					if (buf[16 + off + i] != fill)
						return 3;
				for (i = 16 + off + len; i < sizeof buf; i++)
					if (buf[i] != guard)
						return 4;
			}
		}
	}
	return 0;
}

static int
check_memcpy(void)
{
	static const size_t sizes[] = {
		0, 1, 2, 3, 4, 7, 8, 9, 15, 16, 17, 23, 24, 25, 31, 32, 33, 47, 63, 64, 65, 97, 128, 131
	};
	unsigned char src[200], dst[200];
	size_t doff, soff, si, i;

	for (i = 0; i < sizeof src; i++)
		src[i] = (unsigned char)((i * 37 + 11) & 0xFF);

	for (doff = 0; doff < 8; doff++) {
		for (soff = 0; soff < 8; soff++) {
			for (si = 0; si < sizeof sizes / sizeof sizes[0]; si++) {
				size_t n = sizes[si];

				for (i = 0; i < sizeof dst; i++)
					dst[i] = 0xCC;
				if (memcpy(dst + 16 + doff, src + 16 + soff, n) != dst + 16 + doff)
					return 10;
				for (i = 0; i < 16 + doff; i++)
					if (dst[i] != 0xCC)
						return 11;
				for (i = 0; i < n; i++)
					if (dst[16 + doff + i] != src[16 + soff + i])
						return 12;
				for (i = 16 + doff + n; i < sizeof dst; i++)
					if (dst[i] != 0xCC)
						return 13;
			}
		}
	}
	return 0;
}

static int
check_memmove(void)
{
	static const size_t sizes[] = { 0, 1, 7, 8, 9, 15, 16, 17, 24, 31, 32, 33, 64, 67, 129 };
	unsigned char buf[256], ref[256];
	size_t base, shift, si, i;

	for (base = 0; base < 8; base++) {
		for (shift = 0; shift <= 19; shift++) {
			for (si = 0; si < sizeof sizes / sizeof sizes[0]; si++) {
				size_t n = sizes[si];

				/* backward overlap: dst > src */
				for (i = 0; i < sizeof buf; i++)
					buf[i] = ref[i] = (unsigned char)((i * 53 + 7) & 0xFF);
				for (i = n; i > 0; i--)
					ref[32 + base + shift + i - 1] = ref[32 + base + i - 1];
				if (memmove(buf + 32 + base + shift, buf + 32 + base, n) != buf + 32 + base + shift)
					return 20;
				for (i = 0; i < sizeof buf; i++)
					if (buf[i] != ref[i])
						return 21;

				/* forward overlap: dst < src */
				for (i = 0; i < sizeof buf; i++)
					buf[i] = ref[i] = (unsigned char)((i * 71 + 3) & 0xFF);
				for (i = 0; i < n; i++)
					ref[32 + base + i] = ref[32 + base + shift + i];
				if (memmove(buf + 32 + base, buf + 32 + base + shift, n) != buf + 32 + base)
					return 22;
				for (i = 0; i < sizeof buf; i++)
					if (buf[i] != ref[i])
						return 23;
			}
		}
	}
	return 0;
}

static int
check_memcmp_strcmp(void)
{
	unsigned char a[128], b[128];
	size_t aoff, boff, pos, i;

	for (aoff = 0; aoff < 8; aoff++) {
		for (boff = 0; boff < 8; boff++) {
			for (i = 0; i < 80; i++)
				a[aoff + i] = b[boff + i] = (unsigned char)(1 + ((i * 29) % 250));
			a[aoff + 72] = b[boff + 72] = 0;
			if (memcmp(a + aoff, b + boff, 72) != 0)
				return 30;
			if (strcmp((const char *)(a + aoff), (const char *)(b + boff)) != 0)
				return 31;

			for (pos = 0; pos < 72; pos++) {
				unsigned char orig = a[aoff + pos];

				a[aoff + pos] = 0x7F;
				b[boff + pos] = 0x80;
				if (memcmp(a + aoff, b + boff, 72) >= 0)
					return 32;
				if (strcmp((const char *)(a + aoff), (const char *)(b + boff)) >= 0)
					return 33;

				a[aoff + pos] = 0xFF;
				b[boff + pos] = 0x80;
				if (memcmp(a + aoff, b + boff, 72) <= 0)
					return 34;
				if (strcmp((const char *)(a + aoff), (const char *)(b + boff)) <= 0)
					return 35;

				a[aoff + pos] = orig;
				b[boff + pos] = orig;
			}
		}
	}
	return 0;
}

static int
check_strlen_memchr(void)
{
	unsigned char buf[128];
	static const unsigned char fills[5] = { 0x01, 0x7F, 0x80, 0x81, 0xFF };
	size_t off, len, fi, i;

	for (fi = 0; fi < 5; fi++) {
		unsigned char ch = fills[fi];
		unsigned char target = (unsigned char)(ch ^ 0x55);

		for (off = 0; off < 8; off++) {
			for (len = 0; len <= 72; len++) {
				for (i = 0; i < sizeof buf; i++)
					buf[i] = ch;
				buf[16 + off + len] = 0;

				if (strlen((const char *)(buf + 16 + off)) != len)
					return 40;
				if (strnlen((const char *)(buf + 16 + off), 0) != 0)
					return 41;
				if (strnlen((const char *)(buf + 16 + off), len) != len)
					return 42;
				if (strnlen((const char *)(buf + 16 + off), len + 17) != len)
					return 43;
				if (len > 0 && strnlen((const char *)(buf + 16 + off), len - 1) != len - 1)
					return 44;

				if (memchr(buf + 16 + off, 0, len + 1) != buf + 16 + off + len)
					return 45;
				if (memchr(buf + 16 + off, 0, len) != NULL)
					return 46;
				if (memchr(buf + 16 + off, target, len + 1) != NULL)
					return 47;

				if (len > 0) {
					buf[16 + off + len - 1] = target;
					if (memchr(buf + 16 + off, target, len + 1) != buf + 16 + off + len - 1)
						return 48;
					/* duplicate target: must return first occurrence */
					buf[16 + off] = target;
					if (memchr(buf + 16 + off, target, len + 1) != buf + 16 + off)
						return 49;
				}
			}
		}
	}
	return 0;
}

int
main(void)
{
	static int (*const local_cb)(int) = live_local_cb;
	int rc;

	if (ctor_state != 42) {
		fprintf(stderr, "FAIL: ctor_state=%d (expected 42)\n", ctor_state);
		return 1;
	}
	if (gc_weak_overridden(10) != 109) {
		fprintf(stderr, "FAIL: gc_weak_overridden(10)=%d (expected 109)\n", gc_weak_overridden(10));
		return 2;
	}
	if (gc_weak_fallback(10) != 87) {
		fprintf(stderr, "FAIL: gc_weak_fallback(10)=%d (expected 87)\n", gc_weak_fallback(10));
		return 3;
	}
	if (live_vtable[0](7) != 22 || live_vtable[1](7) != 37 || local_cb(0x33) != 0x69) {
		fprintf(stderr, "FAIL: address-taken indirect callbacks failed\n");
		return 4;
	}
	if (gc_disp_target(10) != 110) {
		fprintf(stderr, "FAIL: gc_disp_target(10)=%d (expected 110)\n", gc_disp_target(10));
		return 5;
	}

	if (unw_known(3) != 3 + 1 + 254 + 7 || unw_entered(1) != 6001 || unw_entered(2) != 2 * 7002 + 6002) {
		fprintf(stderr, "FAIL: unw_known(3)=%d unw_entered(1)=%d unw_entered(2)=%d\n", unw_known(3), unw_entered(1), unw_entered(2));
		return 6;
	}
	if (unw_behind(1) != 11 || unw_behind(2) != 0 || unw_behind(3) != 1100) {
		fprintf(stderr, "FAIL: unw_behind(1)=%d (2)=%d (3)=%d\n", unw_behind(1), unw_behind(2), unw_behind(3));
		return 9;
	}
	if (unw_may_change(1) != 1001 + 2001 + 3001 + 4001 + 1) {
		fprintf(stderr, "FAIL: unw_may_change(1)=%d\n", unw_may_change(1));
		return 7;
	}
	if (unw_assigned(1) != 10001 + 9001 || unw_assigned(1) != 8001 + 10001 + 9001) {
		fprintf(stderr, "FAIL: unw_assigned(1)=%d\n", unw_assigned(1));
		return 8;
	}

	if ((rc = check_memset()) != 0 ||
	    (rc = check_memcpy()) != 0 ||
	    (rc = check_memmove()) != 0 ||
	    (rc = check_memcmp_strcmp()) != 0 ||
	    (rc = check_strlen_memchr()) != 0) {
		fprintf(stderr, "FAIL: string.c edge-case check failed rc=%d\n", rc);
		return 10 + rc;
	}

	puts("dead_gc ok");
	return 0;
}
