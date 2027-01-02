/* conblob.h - the blob cache (../common/blobcache.h: what it is for, its folders and the files' format) on a system with
 * file calls of its own: host_blobcache_* over conhost.h's gfs_*, included behind it.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The cache is the folder that SHADER_CACHE names, else shader-cache beside the guest's files. No such system says when a
 * file was last used, so the order of the kits is a list, <cache>/kits, the last one used first; the first use of a kit in
 * a run puts it in front, removes the folders of those that came after BLOBCACHE_KITS, and empties its own when that is
 * over a kit's cap. A file is written beside its place, as <name>.bin.tmp, and takes it at the end; a power cut between
 * the two loses that one file, which is then made again. Its head has its bytes' sum: a file that the power cut short, or
 * that changed on the disk, is not taken. A file that cannot be written, as on a full disk, is the last one that the run
 * tries: a part is of no use without those before it, and each try would hold up a thread. The log has a line for both.
 *
 * The system's file has con_pause() too, a wait of about 100 us. One whose threads can write while the run goes on
 * defines, before this:
 *
 *   int con_beside(void (*fn)(void))   FN on a thread of its own -> 1, or 0: none was to be had
 *   void con_beside_wait(void)         until that thread is done
 *   uint8_t *con_beside_copy(n)        N bytes for it, the same at each call while they are enough, or NULL
 *   CON_BESIDE
 *
 * and calls blob_end() before the program ends.
 */
#ifndef CTIL_CONBLOB_H
#define CTIL_CONBLOB_H

#include "../common/blobfmt.h"

static char blob_dir[CON_PATH_BYTES];
static int32_t blob_state; /* 0: nobody asked, 1: the cache is at blob_dir, -1: there is none */

static int blob_on(void)
{
	char dir[CON_PATH_BYTES];
	const char *given;
	int bad = 0;
	int32_t state = __atomic_load_n(&blob_state, __ATOMIC_ACQUIRE);
	if (state)
		return state > 0;
	given = CTIL_N(setting)("SHADER_CACHE");
	if (!given)
		bad = path_join(dir, fs_root_dir(), "shader-cache");
	else if (blobcache_is_disabled_str(given))
		bad = -1;
	else if (given[0] != '/')
		bad = path_join(dir, con_dir(), given);
	else if (strlen(given) < sizeof dir)
		strcpy(dir, given);
	else
		bad = -1;
	state = bad ? -1 : 1;
	CON_LOCK();
	if (!bad)
		strcpy(blob_dir, dir);
	CON_UNLOCK();
	__atomic_store_n(&blob_state, state, __ATOMIC_RELEASE);
	return state > 0;
}

static int32_t blob_full; /* 1: a file could not be written, and no other is tried */

static void blob_say(const char *path, const char *what)
{
	CTIL_N(host_fresh_line)();
	text_puts(CTIL_NAME ": ");
	text_puts(path);
	text_puts(what);
	con_putc('\n');
}

static void blob_hex(char *to, uint64_t v)
{
	int i;
	for (i = 15; i >= 0; i--, v >>= 4)
		to[i] = "0123456789abcdef"[v & 15];
	to[16] = 0;
}

#define BLOB_KITS_RUN 8u /* kits that one run keeps something for: its own, and those of what it loads */
static uint64_t blob_kits[BLOB_KITS_RUN];
static uint32_t blob_kits_n;
static uint32_t blob_busy;

/* is NAME a kit's folder that this run has no use for? KEEP, N names: the kits used last */
static int blob_old_kit(const char *name, char keep[][17], uint32_t n)
{
	char used[17];
	uint32_t i;
	if (strlen(name) != 16 || !blobcache_hex(name, 16))
		return 0;
	for (i = 0; i < n; i++)
		if (!strcmp(keep[i], name))
			return 0;
	for (i = 0; i < blob_kits_n; i++) {
		blob_hex(used, blob_kits[i]);
		if (!strcmp(used, name))
			return 0;
	}
	return 1;
}

/* the files of the cache in the folder DIR: how many there are, and *BYTES; with GO they are removed, and so is DIR, which counts
 * (a folder whose entries go while it is read may leave some out: it is read until none is left) */
static uint32_t blob_files(const char *dir, uint64_t *bytes, int go)
{
	char name[256], path[CON_PATH_BYTES];
	uint32_t n, all = 0;
	*bytes = 0;
	do {
		uint64_t d, size;
		int is_dir;
		n = 0;
		if (gfs_opendir(dir, &d, CON_FS_ENOENT) < 0)
			return all;
		while (gfs_readdir(d, name, &is_dir) > 0) {
			if (is_dir || !blobcache_own_file(name) || path_join(path, dir, name))
				continue;
			if (go) {
				if (gfs_unlink(path, CON_FS_ENOENT) == 0)
					n++;
			} else if (gfs_stat(path, &is_dir, &size, CON_FS_ENOENT) == 0) {
				*bytes += size;
				all++;
			}
		}
		gfs_closedir(d);
		all += n;
	} while (n);
	if (go && gfs_rmdir(dir, CON_FS_ENOENT) == 0)
		all++;
	return all;
}

static int blob_put(const char *path, const char *part, const uint8_t *head, uint32_t head_n, const uint8_t *src, uint32_t n)
{
	int64_t fd = gfs_open(part, CON_O_WRONLY | CON_O_CREATE | CON_O_EMPTY);
	int ok;
	if (fd < 0)
		return 0;
	ok = (head_n == 0 || gfs_write((int32_t)fd, head, head_n) == (int64_t)head_n) && gfs_write((int32_t)fd, src, n) == (int64_t)n;
	if (gfs_close((int32_t)fd) < 0 || !ok) {
		gfs_unlink(part, CON_FS_ENOENT);
		return 0;
	}
	gfs_unlink(path, CON_FS_ENOENT);
	return gfs_rename(part, path, 0) == 0;
}

/* HEAD's bytes and SRC's as the file PATH, whole or not at all -> was it written? */
static int blob_write(const char *path, const uint8_t *head, uint32_t head_n, const uint8_t *src, uint32_t n)
{
	char part[CON_PATH_BYTES];
	if (__atomic_load_n(&blob_full, __ATOMIC_RELAXED) || fs_beside(part, path, ".tmp"))
		return 0;
	if (blob_put(path, part, head, head_n, src, n))
		return 1;
	__atomic_store_n(&blob_full, 1, __ATOMIC_RELAXED);
	blob_say(path, " was not written (is the disk full?): this run keeps no more shaders and blocks, and the next one tries again");
	return 0;
}

/* KIT's first use in this run: in front of the list, the kits that fell off it gone, its own folder there and under its
 * cap. One thread at a time (blob_kit_dir) */
static void blob_first(const char *dir, const char *kit)
{
	char list[BLOBCACHE_KITS * 17], keep[BLOBCACHE_KITS][17], path[CON_PATH_BYTES], name[256];
	uint32_t n = 1, i, same;
	uint64_t d, bytes;
	int64_t fd, got = 0;
	int is_dir, more;
	make_folders(blob_dir);
	strcpy(keep[0], kit);
	if (path_join(path, blob_dir, "kits"))
		return;
	fd = gfs_open(path, 0);
	if (fd >= 0) {
		got = gfs_read((int32_t)fd, list, sizeof list);
		gfs_close((int32_t)fd);
	}
	for (i = 0; got > 0 && (i + 1) * 17 <= (uint64_t)got && n < BLOBCACHE_KITS; i++)
		if (list[i * 17 + 16] == '\n' && blobcache_hex(list + i * 17, 16) && memcmp(list + i * 17, kit, 16)) {
			memcpy(keep[n], list + i * 17, 16);
			keep[n++][16] = 0;
		}
	same = (uint64_t)got == n * 17 && !memcmp(list, kit, 16);
	for (i = 0; i < n; i++) {
		memcpy(list + i * 17, keep[i], 16);
		list[i * 17 + 16] = '\n';
	}
	if (!same)
		blob_write(path, NULL, 0, (const uint8_t *)list, n * 17);
	do {
		more = 0;
		if (gfs_opendir(blob_dir, &d, CON_FS_ENOENT) < 0)
			break;
		while (!more && gfs_readdir(d, name, &is_dir) > 0)
			more = is_dir && blob_old_kit(name, keep, n) && !path_join(path, blob_dir, name);
		gfs_closedir(d);
		if (more)
			more = blob_files(path, &bytes, 1) > 0;
	} while (more);
	if (blob_files(dir, &bytes, 0) > BLOBCACHE_MAX_FILES || bytes > BLOBCACHE_MAX_BYTES)
		blob_files(dir, &bytes, 1);
	make_folders(dir);
}

/* the file of KIT's blob under the key, in PATH -> 0, or -1: there is no cache, or the path is too long */
static int blob_path(char *path, uint64_t kit, uint64_t key_lo, uint64_t key_hi)
{
	char name[17 + 17 + 4 + 1], dir[CON_PATH_BYTES], folder[17];
	uint32_t i;
	if (!blob_on())
		return -1;
	if (kit)
		blob_hex(folder, kit);
	if (!kit)
		strcpy(dir, blob_dir);
	else if (path_join(dir, blob_dir, folder))
		return -1;
	/* (the flag alone is held over the files' calls: the console's lock would stop every thread that says something) */
	while (__atomic_exchange_n(&blob_busy, 1u, __ATOMIC_ACQUIRE))
		con_pause();
	for (i = 0; i < blob_kits_n && blob_kits[i] != kit; i++)
		;
	if (i == blob_kits_n && blob_kits_n < BLOB_KITS_RUN) {
		if (kit)
			blob_first(dir, folder);
		else
			make_folders(dir);
		blob_kits[blob_kits_n++] = kit;
	}
	__atomic_store_n(&blob_busy, 0u, __ATOMIC_RELEASE);
	blob_hex(name, key_hi);
	name[16] = '_';
	blob_hex(name + 17, key_lo);
	strcpy(name + 33, ".bin");
	return path_join(path, dir, name);
}

int32_t CTIL_N(host_blobcache_kit_get)(uint64_t kit, uint64_t key_lo, uint64_t key_hi, uint8_t *dst, uint32_t cap)
{
	char path[CON_PATH_BYTES];
	uint8_t hdr[BLOBCACHE_HDR_BYTES];
	uint32_t n = 0;
	int64_t fd, size;
	if (!dst || cap == 0 || blob_path(path, kit, key_lo, key_hi) || (fd = gfs_open(path, 0)) < 0)
		return 0;
	size = gfs_size((int32_t)fd);
	if (size >= (int64_t)BLOBCACHE_HDR_BYTES && gfs_read((int32_t)fd, hdr, sizeof hdr) == (int64_t)sizeof hdr)
		n = blobcache_head_len(hdr, (uint64_t)size, cap);
	if (n && gfs_read((int32_t)fd, dst, n) != (int64_t)n)
		n = 0;
	gfs_close((int32_t)fd);
	if (n && blobcache_whole(hdr, dst, n))
		return (int32_t)n;
	blob_say(path, " is cut short, damaged or of another version: it is not taken, and made again");
	return 0;
}

int32_t CTIL_N(host_blobcache_kit_put)(uint64_t kit, uint64_t key_lo, uint64_t key_hi, const uint8_t *src, uint32_t len)
{
	char path[CON_PATH_BYTES];
	uint8_t hdr[BLOBCACHE_HDR_BYTES];
	if (!src || len == 0 || len > BLOBCACHE_MAX_LEN || blob_path(path, kit, key_lo, key_hi))
		return 0;
	blobcache_head(hdr, src, len);
	return blob_write(path, hdr, sizeof hdr, src, len);
}

#ifdef CON_BESIDE
static struct {
	uint64_t kit, key_lo, key_hi;
	const uint8_t *src;
	uint32_t len;
	int on;
} blob_beside;

static void blob_beside_main(void)
{
	CTIL_N(host_blobcache_kit_put)(blob_beside.kit, blob_beside.key_lo, blob_beside.key_hi, blob_beside.src, blob_beside.len);
}

/* the part on its way is on the disk, or never gets there, before the program goes */
static void blob_end(void)
{
	if (blob_beside.on)
		con_beside_wait();
	blob_beside.on = 0;
}
#endif

/* host_blobcache_kit_put of the LEN bytes at AT of SRC on a thread of its own, copied first -> 1 once it is on its way.
 * One at a time: a second one waits for the first. Where no thread or no memory is to be had, it is the plain put */
int32_t CTIL_N(host_blobcache_kit_put_beside)(uint64_t kit, uint64_t key_lo, uint64_t key_hi, const uint8_t *src, uint32_t at,
                                              uint32_t len)
{
#ifdef CON_BESIDE
	uint8_t *copy;
	if (!src || len == 0 || len > BLOBCACHE_MAX_LEN || !blob_on() || __atomic_load_n(&blob_full, __ATOMIC_RELAXED))
		return 0;
	blob_end();
	copy = con_beside_copy(len);
	if (copy) {
		memcpy(copy, src + at, len);
		blob_beside.kit = kit;
		blob_beside.key_lo = key_lo;
		blob_beside.key_hi = key_hi;
		blob_beside.src = copy;
		blob_beside.len = len;
		blob_beside.on = con_beside(blob_beside_main);
		if (blob_beside.on)
			return 1;
	}
#endif
	return CTIL_N(host_blobcache_kit_put)(kit, key_lo, key_hi, src + at, len);
}

int32_t CTIL_N(host_blobcache_get)(uint64_t key_lo, uint64_t key_hi, uint8_t *dst, uint32_t cap)
{
	return CTIL_N(host_blobcache_kit_get)(0, key_lo, key_hi, dst, cap);
}

int32_t CTIL_N(host_blobcache_put)(uint64_t key_lo, uint64_t key_hi, const uint8_t *src, uint32_t len)
{
	return CTIL_N(host_blobcache_kit_put)(0, key_lo, key_hi, src, len);
}

#endif
