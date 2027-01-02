/* files.c - the guest's files on LV2: made, read back, listed in order; a save made anew takes the old one's place
 * only when it is whole, and one that the power cut before its rename is found again. Then the host files (the ones a
 * disc's image is read from), which lv2_files_lisp takes from src/os/lv2/host.lisp in the place of lv2.c's. Last the blob
 * cache (console/conblob.h), whose files are looked at as the guest's, as they lie in the same folder.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include "check.h"
#include "concodes.h"

#define NAME 0x02000000u /* guest addresses: a path, a second one, bytes */
#define BUF 0x02010000u

static int32_t open_(const char *path, uint32_t flags) { return CTIL_N(host_fs_open)(NAME, guest_put(NAME, path), flags); }
static int64_t stat_(const char *path) { return CTIL_N(host_fs_stat)(NAME, guest_put(NAME, path)); }
static int32_t unlink_(const char *path) { return CTIL_N(host_fs_unlink)(NAME, guest_put(NAME, path)); }

static void write_(const char *path, uint32_t flags, const char *text)
{
	int32_t h = open_(path, flags), r;
	int64_t n;
	CHECK(h >= 0, h);
	n = CTIL_N(host_fs_write)((uint32_t)h, BUF, guest_put(BUF, text));
	CHECK(n == (int64_t)strlen(text), n);
	r = CTIL_N(host_fs_close)((uint32_t)h);
	CHECK(r == 0, r);
}

/* PATH holds TEXT and no more */
static int holds(const char *path, const char *text)
{
	int32_t h = open_(path, 0);
	char got[64] = { 0 };
	int64_t n;
	if (h < 0)
		return 0;
	CTIL_N(host_mem_zero)(BUF, 64);
	n = CTIL_N(host_fs_read)((uint32_t)h, BUF, 64);
	CTIL_N(host_mem_get)((uint8_t *)got, BUF, 63);
	CHECK(CTIL_N(host_fs_size)((uint32_t)h) == n, n);
	CTIL_N(host_fs_close)((uint32_t)h);
	return n == (int64_t)strlen(text) && !strcmp(got, text);
}

#define CACHE "/shader-cache/"
#define KIT1 "0000000000000001"
#define BLOB "/0000000000000004_0000000000000003.bin"

static int64_t dir_(const char *name) { char p[64]; strcpy(p, CACHE); strcpy(p + strlen(p), name); return stat_(p); }

static void blobs(void)
{
	static const char old[] = "00000000000000bb\n00000000000000cc\n00000000000000dd\n";
	static const char *const were[] = { "00000000000000aa", "00000000000000bb", "00000000000000cc", "00000000000000dd" };
	static uint8_t at[4096], got[1100];
	char path[80];
	uint32_t i, k;
	int32_t n, h;
	/* what runs of other kits left: the two used last stay beside this one's, and the others go with their files */
	CHECK(CTIL_N(host_fs_mkdir)(NAME, guest_put(NAME, "/shader-cache")) == 0, 0);
	write_(CACHE "kits", 01101, old);
	for (i = 0; i < 4; i++) {
		strcpy(path, CACHE);
		strcpy(path + strlen(path), were[i]);
		CHECK(CTIL_N(host_fs_mkdir)(NAME, guest_put(NAME, path)) == 0, i);
		strcpy(path + strlen(path), BLOB);
		write_(path, 01101, "old");
	}
	for (i = 0; i < 1000; i++)
		at[i] = (uint8_t)(i * 7 + (i >> 8));
	n = CTIL_N(host_blobcache_kit_get)(1, 3, 4, got, 1000);
	CHECK(n == 0, n);
	CHECK(dir_(were[0]) == CON_FS_ENOENT && dir_(were[3]) == CON_FS_ENOENT, 0);
	CHECK(dir_(were[1]) == CON_FS_EISDIR && dir_(were[2]) == CON_FS_EISDIR, 0);
	CHECK(holds(CACHE "kits", KIT1 "\n00000000000000bb\n00000000000000cc\n"), 0);
	n = CTIL_N(host_blobcache_kit_put)(1, 3, 4, at, 1000);
	CHECK(n == 1, n);
	n = CTIL_N(host_blobcache_kit_get)(1, 3, 4, got, 1000);
	CHECK(n == 1000 && !memcmp(at, got, 1000), n);
	n = CTIL_N(host_blobcache_kit_get)(1, 3, 4, got, 999);
	CHECK(n == 0, n); /* more than fits */
	n = CTIL_N(host_blobcache_kit_get)(2, 3, 4, got, 1000);
	CHECK(n == 0, n); /* another kit's */
	n = CTIL_N(host_blobcache_kit_put)(1, 3, 4, at + 1, 50);
	CHECK(n == 1, n);
	n = CTIL_N(host_blobcache_kit_get)(1, 3, 4, got, 1000);
	CHECK(n == 50 && !memcmp(at + 1, got, 50), n); /* the newer one's, and no more */
	n = CTIL_N(host_blobcache_put)(3, 4, at, 10);
	CHECK(n == 1 && stat_(CACHE "0000000000000004_0000000000000003.bin") == 24 + 10, n); /* no kit's */
	n = CTIL_N(host_blobcache_kit_put)(1, 3, 4, at, 0);
	CHECK(n == 0, n);
	/* a byte that is not the one written: no blob */
	h = open_(CACHE KIT1 BLOB, 2);
	CHECK(h >= 0, h);
	CHECK(CTIL_N(host_fs_seek)((uint32_t)h, 30, 0) == 30, 0);
	guest_put(BUF, "?");
	CHECK(CTIL_N(host_fs_write)((uint32_t)h, BUF, 1) == 1, 0);
	CHECK(CTIL_N(host_fs_close)((uint32_t)h) == 0, 0);
	n = CTIL_N(host_blobcache_kit_get)(1, 3, 4, got, 1000);
	CHECK(n == 0, n);
	/* beside the run: the writer has a copy, and a put waits for the one before it */
	for (k = 0; k < 3; k++) {
		for (i = 0; i < 1000; i++)
			at[100 + i] = (uint8_t)(i * 3 + k);
		n = CTIL_N(host_blobcache_kit_put_beside)(1, 9, k, at, 100, 1000 - k);
		memset(at, 0, sizeof at);
		CHECK(n == 1, n);
		if (k == 0)
			continue;
		n = CTIL_N(host_blobcache_kit_get)(1, 9, k - 1, got, 1000);
		CHECK(n == (int32_t)(1001 - k), n);
		for (i = 0; i < 1001 - k && got[i] == (uint8_t)(i * 3 + k - 1); i++)
			;
		CHECK(i == 1001 - k, i);
	}
	/* four kits of one run: all stay */
	for (k = 3; k < 5; k++)
		CHECK(CTIL_N(host_blobcache_kit_put)(k, 3, 4, got, 9) == 1, k);
	for (k = 1; k < 5; k++) {
		char name[] = KIT1;
		name[15] = (char)('0' + k);
		CHECK(dir_(name) == CON_FS_EISDIR, k);
	}
	/* the power went while the file was written: its first half */
	n = CTIL_N(host_blobcache_kit_put)(1, 3, 4, got, 1000);
	CHECK(n == 1, n);
	h = open_(CACHE KIT1 BLOB, 0);
	CHECK(h >= 0 && CTIL_N(host_fs_read)((uint32_t)h, BUF, 512) == 512, h);
	CHECK(CTIL_N(host_fs_close)((uint32_t)h) == 0, 0);
	h = open_(CACHE KIT1 BLOB, 01101);
	CHECK(h >= 0 && CTIL_N(host_fs_write)((uint32_t)h, BUF, 512) == 512, h);
	CHECK(CTIL_N(host_fs_close)((uint32_t)h) == 0, 0);
	n = CTIL_N(host_blobcache_kit_get)(1, 3, 4, got, 1000);
	CHECK(n == 0, n);
	/* a file that cannot be written (here a folder is in its way): the one before it stays, and no other is tried */
	n = CTIL_N(host_blobcache_kit_put)(1, 3, 4, at, 10);
	CHECK(n == 1, n);
	CHECK(CTIL_N(host_fs_mkdir)(NAME, guest_put(NAME, CACHE KIT1 BLOB ".tmp")) == 0, 0);
	n = CTIL_N(host_blobcache_kit_put)(1, 3, 4, at, 20);
	CHECK(n == 0, n);
	n = CTIL_N(host_blobcache_kit_get)(1, 3, 4, got, 1000);
	CHECK(n == 10 && !memcmp(at, got, 10), n);
	n = CTIL_N(host_blobcache_kit_put_beside)(1, 9, 9, at, 0, 20);
	CHECK(n == 0, n);
}

#ifdef CTIL_LV2_LISP_HOST
/* the functions that are in Lisp alone (src/os/lv2/host.lisp): a file made, written and read back, a folder's names */
static void more_files(void)
{
	static const char *const names[] = { "0", "Z", "a", "alpha", "beta", "sub", "z" };
	char got[16];
	uint32_t i, n;
	int64_t w;
	int32_t r, h = CTIL_N(host_file_create)(NAME, guest_put(NAME, "made/new.txt"));
	CHECK(h == -1, h); /* no folder of that name */
	CHECK(CTIL_N(host_fs_mkdir)(NAME, guest_put(NAME, "/u")) == 0, 0);
	CHECK(CTIL_N(host_fs_mkdir)(NAME, guest_put(NAME, "/u/sub")) == 0, 0);
	for (i = 0; i < 7; i++) {
		static const char *const order[] = { "z", "alpha", "0", "beta", "Z", "a" };
		if (i == 6)
			break;
		strcpy(got, "fs/u/");
		strcpy(got + 5, order[i]);
		h = CTIL_N(host_file_create)(NAME, guest_put(NAME, got));
		CHECK(h == 0, h);
		CHECK(CTIL_N(host_file_close)((uint32_t)h) == 0, h);
	}
	/* in the order of their bytes, the folder with its mark; each folder's list is its own */
	n = guest_put(NAME, "fs/u");
	for (i = 0; i < 7; i++) {
		r = CTIL_N(host_file_dirent)(NAME, n, i, BUF, 15);
		CHECK((r & 0xFFFF) == (int32_t)strlen(names[i]), r);
		CHECK((r >> 16) == (i == 5), r);
		CTIL_N(host_mem_get)((uint8_t *)got, BUF, 15);
		got[r & 15] = 0;
		CHECK(!strcmp(got, names[i]), i);
	}
	r = CTIL_N(host_file_dirent)(NAME, n, 7, BUF, 15);
	CHECK(r == -1, r);
	r = CTIL_N(host_file_dirent)(NAME, n, 3, BUF, 2);
	CHECK(r == 2, r); /* as much of a name as there is room for */
	r = CTIL_N(host_file_dirent)(NAME, guest_put(NAME, "fs/none"), 0, BUF, 15);
	CHECK(r == -1, r);
	r = CTIL_N(host_file_dirent)(NAME, guest_put(NAME, "/dev_usb007/games"), 0, BUF, 15);
	CHECK(r == -1, r); /* a drive that is not plugged in */
	r = CTIL_N(host_file_dirent)(NAME, guest_put(NAME, "fs/u/z"), 0, BUF, 15);
	CHECK(r == -5, r); /* a file is no folder: an error, and said */
	r = CTIL_N(host_file_dirent)(NAME, guest_put(NAME, "fs/u/sub"), 0, BUF, 15);
	CHECK(r == -1, r); /* a folder with nothing in it */
	/* a new file is in the list that was read before it */
	h = CTIL_N(host_file_create)(NAME, guest_put(NAME, "fs/u/b"));
	CHECK(h == 0, h);
	r = CTIL_N(host_file_dirent)(NAME, guest_put(NAME, "fs/u"), 4, BUF, 15);
	CHECK(r == 1 && CTIL_N(host_mem_read8)(BUF) == 'b', r);
	/* written, over itself and past its end */
	guest_put(BUF, "0123456789");
	w = CTIL_N(host_file_write)((uint32_t)h, 0, BUF, 10);
	CHECK(w == 10, w);
	w = CTIL_N(host_file_write)((uint32_t)h, 3, BUF, 2);
	CHECK(w == 2, w);
	w = CTIL_N(host_file_write)((uint32_t)h, 12, BUF, 1);
	CHECK(w == 1, w);
	w = CTIL_N(host_file_write)((uint32_t)h, 0, BUF, 0);
	CHECK(w == 0, w);
	w = CTIL_N(host_file_size)((uint32_t)h);
	CHECK(w == 13, w);
	w = CTIL_N(host_file_read)((uint32_t)h, 0, BUF, 100);
	CTIL_N(host_mem_get)((uint8_t *)got, BUF, 13);
	CHECK(w == 13 && !memcmp(got, "0120156789\0\0" "0", 13), w);
	CHECK(CTIL_N(host_file_close)((uint32_t)h) == 0, h);
	w = CTIL_N(host_file_write)((uint32_t)h, 0, BUF, 1);
	CHECK(w == -4, w);
	h = CTIL_N(host_file_create)(NAME, guest_put(NAME, "fs/u/b"));
	w = CTIL_N(host_file_size)((uint32_t)h);
	CHECK(w == 0, w); /* emptied */
	CHECK(CTIL_N(host_file_close)((uint32_t)h) == 0, h);
	/* a file that begins as a program does can be started; another, a folder and nothing can not */
	CHECK(CTIL_N(host_file_exec_p)(NAME, guest_put(NAME, "fs/u/b")) == 0, 0); /* empty */
	for (i = 0; i < 4; i++) {
		static const char begin[4][5] = { "\177ELF", "SCE", "SCE", "[  0" }; /* the third of 3 bytes */
		h = CTIL_N(host_file_create)(NAME, guest_put(NAME, "fs/u/b"));
		CTIL_N(host_mem_put)((const uint8_t *)begin[i], BUF, 4);
		w = CTIL_N(host_file_write)((uint32_t)h, 0, BUF, i == 2 ? 3 : 4);
		CHECK(w == (i == 2 ? 3 : 4), w);
		CHECK(CTIL_N(host_file_close)((uint32_t)h) == 0, h);
		CHECK(CTIL_N(host_file_exec_p)(NAME, guest_put(NAME, "fs/u/b")) == (i < 2), i);
	}
	CHECK(CTIL_N(host_file_exec_p)(NAME, guest_put(NAME, "fs/u")) == 0, 0);
	CHECK(CTIL_N(host_file_exec_p)(NAME, guest_put(NAME, "fs/u/c")) == 0, 0);
	/* a folder made, again, in one that is not there, and where a file is; a file in it. No program runs beside this one */
	CHECK(CTIL_N(host_file_mkdir)(NAME, guest_put(NAME, "fs/u/new")) == 0, 0);
	CHECK(CTIL_N(host_file_mkdir)(NAME, guest_put(NAME, "fs/u/new")) == 0, 0);
	CHECK(CTIL_N(host_file_mkdir)(NAME, guest_put(NAME, "fs/none/new")) == -1, 0);
	CHECK(CTIL_N(host_file_mkdir)(NAME, guest_put(NAME, "fs/u/b")) == -1, 0);
	h = CTIL_N(host_file_create)(NAME, guest_put(NAME, "fs/u/new/x"));
	CHECK(h >= 0, h);
	CHECK(CTIL_N(host_file_close)((uint32_t)h) == 0, h);
	/* the time of a file, of this year or later, and of none */
	w = CTIL_N(host_file_time)(NAME, guest_put(NAME, "fs/u/new/x"));
	CHECK(w > 1766000000, w);
	CHECK(CTIL_N(host_file_time)(NAME, guest_put(NAME, "fs/u/new/y")) == -1, 0);
	CHECK(CTIL_N(host_file_replace)(NAME, guest_put(NAME, "fs/u/new/x"), BUF, 3) == -3, 0);
	/* the file removed: gone, and no longer there to be removed; one of a folder that is not there */
	CHECK(CTIL_N(host_file_remove)(NAME, guest_put(NAME, "fs/u/new/x")) == 0, 0);
	CHECK(CTIL_N(host_file_time)(NAME, guest_put(NAME, "fs/u/new/x")) == -1, 0);
	CHECK(CTIL_N(host_file_remove)(NAME, guest_put(NAME, "fs/u/new/x")) == -1, 0);
	CHECK(CTIL_N(host_file_remove)(NAME, guest_put(NAME, "fs/none/x")) == -1, 0);
	CHECK(CTIL_N(host_user_dir)(0, BUF, 100) == -1 && CTIL_N(host_user_dir)(1, BUF, 100) == -1, 0);
	CHECK(CTIL_N(host_child_start)(0, NAME, 4) == -3, 0);
	r = CTIL_N(host_self_dir)(BUF, 100);
	CTIL_N(host_mem_get)((uint8_t *)got, BUF, 9);
	CHECK(r == 9 && !memcmp(got, "/app_home", 9), r);
	CHECK(CTIL_N(host_self_dir)(BUF, 8) == -1, 0);
}
#endif

void CTIL_N(main)(void)
{
	static const char *const names[] = { "Beta", "alpha.sav", "gamma", "sub" };
	uint32_t i;
	int32_t h, r;
	int64_t n;
	r = CTIL_N(host_fs_mkdir)(NAME, guest_put(NAME, "/t"));
	CHECK(r == 0, r);
	r = CTIL_N(host_fs_mkdir)(NAME, guest_put(NAME, "/t"));
	CHECK(r == -2, r); /* there already */
	CHECK(open_("/t/none", 0) == -1, 0);
	CHECK(open_("/../out", 0101) == -7, 0); /* a path that climbs out of the root */
	n = stat_("/t");
	CHECK(n == -3, n); /* a folder */

	write_("/t/alpha.sav", 01101, "first");
	CHECK(holds("/t/alpha.sav", "first"), 0);
	n = stat_("/t/alpha.sav");
	CHECK(n == 5, n);
	CHECK(stat_("/t/alpha.sav.new") == -1, 0);

	/* made anew: until the close the old one is there, after it the new one alone */
	h = open_("/t/alpha.sav", 01101);
	CHECK(h >= 0, h);
	CTIL_N(host_fs_write)((uint32_t)h, BUF, guest_put(BUF, "the second"));
	CHECK(holds("/t/alpha.sav", "first"), 0);
	CHECK(open_("/t/alpha.sav", 01101) == -5, 0); /* anew twice at once */
	r = CTIL_N(host_fs_close)((uint32_t)h);
	CHECK(r == 0, r);
	CHECK(holds("/t/alpha.sav", "the second"), 0);
	CHECK(stat_("/t/alpha.sav.new") == -1, 0);

	/* the power went after the old one was removed: the whole new one is NAME.new */
	write_("/t/cut.sav.new", 0101, "whole");
	CHECK(holds("/t/cut.sav", "whole"), 0);
	CHECK(stat_("/t/cut.sav.new") == -1, 0);
	/* and before: the old one is there */
	write_("/t/cut.sav.new", 0101, "newer");
	CHECK(holds("/t/cut.sav", "whole"), 0);
	write_("/t/cut.sav", 01101, "next");
	CHECK(holds("/t/cut.sav", "next"), 0);
	CHECK(stat_("/t/cut.sav.new") == -1, 0);
	r = unlink_("/t/cut.sav");
	CHECK(r == 0, r);
	CHECK(unlink_("/t/cut.sav") == -1, 0);
	/* the power went while a first save was written: what there is of it is no save */
	write_("/t/one.sav.part", 0101, "ha");
	CHECK(open_("/t/one.sav", 0) == -1, 0);
	write_("/t/one.sav", 01101, "one");
	CHECK(holds("/t/one.sav", "one"), 0);
	CHECK(stat_("/t/one.sav.part") == -1, 0);
	unlink_("/t/one.sav");

	/* positions: a read and a write in the middle of a file kept as it is */
	write_("/t/gamma", 0101, "0123456789");
	h = open_("/t/gamma", 2);
	CHECK(h >= 0, h);
	n = CTIL_N(host_fs_seek)((uint32_t)h, 4, 0);
	CHECK(n == 4, n);
	CTIL_N(host_fs_write)((uint32_t)h, BUF, guest_put(BUF, "ab"));
	n = CTIL_N(host_fs_seek)((uint32_t)h, -3, 1);
	CHECK(n == 3, n);
	n = CTIL_N(host_fs_seek)((uint32_t)h, 0, 2);
	CHECK(n == 10, n);
	CTIL_N(host_fs_close)((uint32_t)h);
	CHECK(holds("/t/gamma", "0123ab6789"), 0);
	CHECK(open_("/t/gamma", 0301) == -2, 0); /* made only if it is not there */
	CHECK(open_("/t/gamma", 01301) == -2, 0); /* and not emptied to find out */
	CHECK(holds("/t/gamma", "0123ab6789"), 0);

	/* a listing: by the names' bytes, the folder marked */
	write_("/t/Beta", 0101, "b");
	CTIL_N(host_fs_mkdir)(NAME, guest_put(NAME, "/t/sub"));
	for (i = 0; i < 4; i++) {
		char got[16] = { 0 };
		r = CTIL_N(host_fs_dirent)(NAME, guest_put(NAME, "/t"), i, BUF, 15);
		CHECK((r & 0xFFFF) == (int32_t)strlen(names[i]), r);
		CHECK((r >> 16) == (i == 3), r);
		CTIL_N(host_mem_get)((uint8_t *)got, BUF, 15);
		got[r & 15] = 0;
		CHECK(!strcmp(got, names[i]), i);
	}
	r = CTIL_N(host_fs_dirent)(NAME, guest_put(NAME, "/t"), 4, BUF, 15);
	CHECK(r == -1, r);
	/* the same folder listed as a host path (relative to the program's folder) */
	for (i = 0; i < 4; i++) {
		char got[16] = { 0 };
		r = CTIL_N(host_file_dirent)(NAME, guest_put(NAME, "fs/t"), i, BUF, 15);
		CHECK((r & 0xFFFF) == (int32_t)strlen(names[i]), r);
		CHECK((r >> 16) == (i == 3), r);
		CTIL_N(host_mem_get)((uint8_t *)got, BUF, 15);
		got[r & 15] = 0;
		CHECK(!strcmp(got, names[i]), i);
	}
	r = CTIL_N(host_file_dirent)(NAME, guest_put(NAME, "fs/t"), 4, BUF, 15);
	CHECK(r == -1, r);

	/* a host file, by a name of the program's folder */
	h = CTIL_N(host_file_open)(NAME, guest_put(NAME, "fs/t/gamma"));
	CHECK(h >= 0, h);
	n = CTIL_N(host_file_size)((uint32_t)h);
	CHECK(n == 10, n);
	n = CTIL_N(host_file_read)((uint32_t)h, 8, BUF, 100);
	CHECK(n == 2 && CTIL_N(host_mem_read8)(BUF) == '8', n);
	n = CTIL_N(host_file_read)((uint32_t)h, 10, BUF, 100);
	CHECK(n == 0, n); /* from its end on */
	n = CTIL_N(host_file_read)((uint32_t)h, 1000, BUF, 100);
	CHECK(n == 0, n);
	n = CTIL_N(host_file_read)((uint32_t)h, 0, BUF, 0);
	CHECK(n == 0, n);
	CHECK(CTIL_N(host_file_close)((uint32_t)h) == 0, h);
	CHECK(CTIL_N(host_file_close)((uint32_t)h) == -4, h);
	n = CTIL_N(host_file_size)((uint32_t)h);
	CHECK(n == -4, n); /* closed */
	n = CTIL_N(host_file_read)((uint32_t)h, 0, BUF, 4);
	CHECK(n == -4, n);
	n = CTIL_N(host_file_size)(1000);
	CHECK(n == -4, n); /* never one */
	h = CTIL_N(host_file_open)(NAME, guest_put(NAME, "fs/t/none"));
	CHECK(h == -1, h);
	h = CTIL_N(host_file_open)(NAME, 5000); /* longer than a path can be */
	CHECK(h == -1, h);
	/* sixteen at once and no more; one closed makes room for one */
	guest_put(NAME, "fs/t/gamma");
	for (i = 0; i < 16; i++)
		CHECK(CTIL_N(host_file_open)(NAME, 10) == (int32_t)i, i);
	h = CTIL_N(host_file_open)(NAME, 10);
	CHECK(h == -6, h);
	CHECK(CTIL_N(host_file_close)(7) == 0, 7);
	h = CTIL_N(host_file_open)(NAME, 10);
	CHECK(h == 7, h);
	for (i = 0; i < 16; i++)
		CHECK(CTIL_N(host_file_close)(i) == 0, i);
	/* an error that is not expected is said, with the path: a folder is no file */
	h = CTIL_N(host_file_open)(NAME, guest_put(NAME, "fs/t"));
	CHECK(h == -1, h);
#ifdef CTIL_LV2_LISP_HOST
	more_files();
#endif
	blobs();
	check_end("files");
}
