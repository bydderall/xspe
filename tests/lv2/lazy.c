/* lazy.c - memory on demand on LV2 (tools/ctil/resolute/lv2/lazy.h): more addresses than the console has memory, zeros where
 * they are touched, by the program and by LV2 itself, and LV2 gives no more than that. With LAZY_ALL it touches more than
 * there is, and the run ends with both numbers; with LAZY_TWICE it gives a part of a table back twice, and ends there.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include "check.h"

#define MIB 0x100000u
enum { TABLES = 3 };

static uint32_t lv2_free(void)
{
	struct {
		uint32_t total, free;
	} m = { 0, 0 };
	CHECK(LV2_SC(sys_memory_get_user_memory_size, lv2_ptr(&m)) == 0, m.total);
	return m.free;
}

/* the table T of BYTES: a part of it is touched, given back and touched again, and then all of it */
static void give_back(volatile uint8_t *t, uint32_t bytes)
{
	enum { PAGE = 0x10000, FROM = 101, PAGES = 64 }; /* an odd page more than the first: the second of a piece */
	volatile uint8_t *p = t + 120 * MIB, *q = NULL;
	uint32_t before = lv2_free(), with, k, bad = 0;
	for (k = 0; k < (FROM + PAGES + 8) * PAGE; k += PAGE / 2)
		p[k] = 7;
	with = lv2_free();
	CHECK(before - with >= (FROM + PAGES + 8) * PAGE, before - with);
	/* from the middle of a page to the middle of another: those two stay as they are */
	CTIL_N(vtrim)((void *)(uintptr_t)(p + FROM * PAGE - PAGE / 2), (PAGES + 1) * PAGE);
	CHECK(lv2_free() - with >= (PAGES - 2) * PAGE, lv2_free() - with);
	for (k = 0; k < (FROM + PAGES + 8) * PAGE; k += PAGE / 2) {
		int gone = k / PAGE >= FROM && k / PAGE < FROM + PAGES;
		bad += p[k] != (gone ? 0 : 7);
		p[k] = 9;
	}
	CHECK(bad == 0, bad);
	CHECK(lv2_free() == with, lv2_free() - with);
	/* more addresses than LV2 has, one time after another, and none of their memory stays */
	for (k = 0; k < 12; k++) {
		q = CTIL_N(valloc)(400 * MIB);
		bad += q[0] != 0 || q[400 * MIB - 1] != 0;
		q[0] = q[400 * MIB - 1] = 1;
		CTIL_N(vfree)((void *)(uintptr_t)q, 400 * MIB);
	}
	CHECK(bad == 0, bad);
	CHECK(lv2_free() == with, lv2_free() - with);
	CTIL_N(vtrim)((void *)(uintptr_t)t, bytes);
	CHECK(lv2_free() > before, lv2_free() - before);
}

void CTIL_N(main)(void)
{
	static const uint32_t bytes[TABLES] = { 300 * MIB, 1, 200 * MIB + 5 };
	volatile uint8_t *t[TABLES];
	uint32_t before, i, k, bad = 0, n = 0;
	uint64_t us;
	int32_t h;
	for (i = 0; i < TABLES; i++)
		t[i] = CTIL_N(valloc)(bytes[i]);
	before = lv2_free();
	/* the first and the last byte of each, and some between: zero, and then its own */
	for (i = 0; i < TABLES; i++)
		for (k = 0;; k = bytes[i] - 1 - k > 50 * MIB ? k + 50 * MIB : bytes[i] - 1) {
			bad += t[i][k] != 0;
			t[i][k] = (uint8_t)(i + k / MIB + 1);
			n++;
			if (k == bytes[i] - 1)
				break;
		}
	CHECK(bad == 0, bad);
	for (i = 0; i < TABLES; i++)
		for (k = 0;; k = bytes[i] - 1 - k > 50 * MIB ? k + 50 * MIB : bytes[i] - 1) {
			bad += t[i][k] != (uint8_t)(i + k / MIB + 1);
			if (k == bytes[i] - 1)
				break;
		}
	CHECK(bad == 0, bad);
	CHECK(before - lv2_free() <= n * 2 * 0x10000u, before - lv2_free());
	/* LV2 reads from memory that nobody has touched, and writes to it: guest memory comes on demand too */
	h = CTIL_N(host_file_create)(0, guest_put(0, "lazy.bin"));
	CHECK(h >= 0, h);
	CHECK(CTIL_N(host_file_write)((uint32_t)h, 0, 0x3FFF0, 0x20020) == 0x20020, h);
	CTIL_N(host_file_close)((uint32_t)h);
	h = CTIL_N(host_file_open)(0, guest_put(0, "lazy.bin"));
	CHECK(CTIL_N(host_file_read)((uint32_t)h, 0, 0x7FFF0, 0x20020) == 0x20020, h);
	CTIL_N(host_file_close)((uint32_t)h);
	for (k = 0; k < 0x20020; k++)
		bad += CTIL_N(host_mem_read8)(0x7FFF0 + k) != 0;
	CHECK(bad == 0, bad);
	/* what a piece costs: a number for a real console */
	us = lv2_usec();
	for (k = 0; k < 16 * MIB; k += 0x10000u)
		t[0][60 * MIB + k] = 1;
	lv2_puts("lazy: 16 MiB in ");
	CTIL_N(host_write_host_string)(CTIL_UDEC((uint32_t)(lv2_usec() - us)));
	lv2_puts(" us\n");
	give_back(t[0], bytes[0]);
#ifdef LAZY_TWICE
	CTIL_N(vfree)((void *)(uintptr_t)t[2], 3 * MIB);
	CTIL_N(vfree)((void *)(uintptr_t)(t[2] + 2 * MIB), 2 * MIB);
#endif
#ifdef LAZY_ALL
	for (k = 0; k < bytes[0]; k += 0x10000u)
		t[0][k] = 1;
#endif
#ifdef LAZY_PULSE /* --pulse 1: a second of work, and its lines */
	while (lv2_usec() - us < 1200000u)
		;
#endif
	check_end("lazy");
}
