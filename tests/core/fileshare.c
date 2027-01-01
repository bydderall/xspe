/* fileshare.c - a host file read into guest memory that other addresses show too, the flat memory being the wide
 * space's first 4 GiB (CTIL_MEM_IN_WMEM), with the reads that may map the file in the memory's place (CTIL_FILE_MMAP,
 * tools/ctil/resolute/unix/filerd.h): the bytes are at every address, before and after the range that was shared is
 * given back, and memory that is shared no more is private again.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "unix.h"

const struct ctil_state_var CTIL_N(state)[] = {{NULL, NULL, 0}};

#define SIZE 0x24000u /* more than a page of any host */
#define STORE 0x10000000u
#define VIEW 0x20000000u
#define NAME 0x1000u

static void check(int ok, const char *what)
{
	if (!ok) {
		fprintf(stderr, "fileshare failed: %s\n", what);
		exit(1);
	}
}

static uint32_t word(uint32_t at) { return at * 2654435761u; }

/* the file at EA, by one read, and its words there and at OTHER */
static void take(uint32_t ea, uint32_t other, const char *what)
{
	static const char path[] = "fileshare.bin";
	uint32_t i;
	int32_t h;
	for (i = 0; i < sizeof path - 1; i++)
		CTIL_N(host_mem_write8)(NAME + i, (uint8_t)path[i]);
	h = CTIL_N(host_file_open)(NAME, sizeof path - 1);
	check(h >= 0, "the file opens");
	check(CTIL_N(host_file_read)((uint32_t)h, 0, ea, SIZE) == SIZE, "the file is read");
	CTIL_N(host_file_close)((uint32_t)h);
	for (i = 0; i < SIZE; i += 4)
		check(CTIL_N(host_wmem_read32)(ea + i) == word(i) && CTIL_N(host_wmem_read32)(other + i) == word(i), what);
}

void CTIL_N(main)(void)
{
	uint32_t i, v;
	FILE *f = fopen("fileshare.bin", "wb");
	check(f != NULL, "the file is made");
	for (i = 0; i < SIZE; i += 4) {
		v = word(i);
		fwrite(&v, 4, 1, f);
	}
	check(fclose(f) == 0, "the file is written");

	/* into the range that is shared, before its view and after */
	CTIL_N(host_wmem_share_zero)(STORE, SIZE);
	take(STORE, STORE, "the shared range has the file");
	CTIL_N(host_wmem_alias)(VIEW, STORE, SIZE);
	check(CTIL_N(host_wmem_read32)(VIEW + 4) == word(4), "a view made after the read has the file");
	CTIL_N(host_wmem_write32)(VIEW + 4, 7);
	check(CTIL_N(host_wmem_read32)(STORE + 4) == 7, "a write by the view is seen in the range");
	take(STORE, VIEW, "a read into the range is seen in the view");
	/* and into the view; two views share when the range is gone */
	CTIL_N(host_wmem_alias)(VIEW + SIZE, STORE, SIZE);
	CTIL_N(host_wmem_unshare)(STORE, SIZE);
	check(CTIL_N(host_wmem_read32)(STORE + 4) == 0, "the range given back is zeros");
	check(CTIL_N(host_wmem_read32)(VIEW + 8) == word(8), "a view outlives the range");
	CTIL_N(host_wmem_write32)(VIEW + 8, 9);
	take(VIEW, VIEW + SIZE, "a read into a view is seen in the other");
	/* private again */
	take(STORE, VIEW, "a read into the range given back");
	CTIL_N(host_wmem_write32)(STORE + 12, 11);
	check(CTIL_N(host_wmem_read32)(VIEW + 12) == word(12), "which no view shows");
	remove("fileshare.bin");
	printf("fileshare ok\n");
}
