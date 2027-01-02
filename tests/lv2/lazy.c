/* lazy.c - memory on demand on LV2 (tools/ctil/resolute/lv2/lazy.h): more addresses than the console has memory, zeros where
 * they are touched, by the program and by LV2 itself, and LV2 gives no more than that. With LAZY_ALL it touches more than
 * there is, and the run ends with both numbers.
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
