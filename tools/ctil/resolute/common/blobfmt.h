/* blobfmt.h - what the files of the blob cache are, for every system's side of it: blobcache.h (Win32, POSIX) and
 * ../console/conblob.h (a console's own file calls). The format and the names are at the top of blobcache.h.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef CTIL_COMMON_BLOBFMT_H
#define CTIL_COMMON_BLOBFMT_H

#include <stddef.h>
#include <stdint.h>
#include <string.h>

#define BLOBCACHE_MAGIC      0x43425358u /* "XSBC" little-endian */
#define BLOBCACHE_VERSION    1u
#define BLOBCACHE_HDR_BYTES  24u
#define BLOBCACHE_MAX_LEN    0x7FFFFFFFu
#define BLOBCACHE_KITS       3u /* two kits side by side and an update of one */
#ifndef BLOBCACHE_MAX_BYTES
#define BLOBCACHE_MAX_BYTES  (256ULL * 1024ULL * 1024ULL) /* per-kit disk cap */
#endif
#ifndef BLOBCACHE_MAX_FILES
#define BLOBCACHE_MAX_FILES  8192u /* per-kit blob count cap */
#endif
#define BLOBCACHE_FNV_BASIS  0xcbf29ce484222325ULL
#define BLOBCACHE_FNV_PRIME  0x100000001b3ULL

static inline uint64_t blobcache_fnv1a(uint64_t h, const uint8_t *data, size_t n)
{
	size_t i;
	for (i = 0; i < n; i++)
		h = (h ^ (uint64_t)data[i]) * BLOBCACHE_FNV_PRIME;
	return h;
}

static inline void blobcache_put_u32(uint8_t *p, uint32_t v)
{
	p[0] = (uint8_t)(v & 0xFFu);
	p[1] = (uint8_t)((v >> 8) & 0xFFu);
	p[2] = (uint8_t)((v >> 16) & 0xFFu);
	p[3] = (uint8_t)((v >> 24) & 0xFFu);
}

static inline uint32_t blobcache_get_u32(const uint8_t *p)
{
	return (uint32_t)p[0]
	     | ((uint32_t)p[1] << 8)
	     | ((uint32_t)p[2] << 16)
	     | ((uint32_t)p[3] << 24);
}

static inline void blobcache_put_u64(uint8_t *p, uint64_t v)
{
	blobcache_put_u32(p, (uint32_t)(v & 0xFFFFFFFFULL));
	blobcache_put_u32(p + 4, (uint32_t)(v >> 32));
}

static inline uint64_t blobcache_get_u64(const uint8_t *p)
{
	return (uint64_t)blobcache_get_u32(p)
	     | ((uint64_t)blobcache_get_u32(p + 4) << 32);
}

static inline int blobcache_is_disabled_str(const char *s)
{
	if (!s || !s[0])
		return 1;
	if (strcmp(s, "0") == 0)
		return 1;
	if (strcmp(s, "off") == 0 || strcmp(s, "OFF") == 0 || strcmp(s, "Off") == 0)
		return 1;
	if (strcmp(s, "false") == 0 || strcmp(s, "FALSE") == 0 || strcmp(s, "False") == 0)
		return 1;
	if (strcmp(s, "none") == 0 || strcmp(s, "NONE") == 0 || strcmp(s, "None") == 0)
		return 1;
	return 0;
}

/* 1 when S starts with N lower case hex digits */
static inline int blobcache_hex(const char *s, int n)
{
	int i;
	for (i = 0; i < n; i++)
		if (!((s[i] >= '0' && s[i] <= '9') || (s[i] >= 'a' && s[i] <= 'f')))
			return 0;
	return 1;
}

/* 1 when NAME is one this cache gives a file in a kit's folder: a blob, a blob being written, "used" */
static inline int blobcache_own_file(const char *name)
{
	size_t n = strlen(name);
	if (strcmp(name, "used") == 0)
		return 1;
	if (n < 37 || !blobcache_hex(name, 16) || name[16] != '_' || !blobcache_hex(name + 17, 16) || name[33] != '.')
		return 0;
	return strcmp(name + 33, ".bin") == 0 || strcmp(name + n - 8, ".bin.tmp") == 0;
}

static inline int blobcache_own_bin(const char *name)
{
	return strlen(name) == 37 && blobcache_hex(name, 16) && name[16] == '_' &&
	       blobcache_hex(name + 17, 16) && strcmp(name + 33, ".bin") == 0;
}

/* HDR, the head of a file with the LEN bytes at SRC */
static inline void blobcache_head(uint8_t *hdr, const uint8_t *src, uint32_t len)
{
	uint64_t crc;
	blobcache_put_u32(hdr + 0, BLOBCACHE_MAGIC);
	blobcache_put_u32(hdr + 4, BLOBCACHE_VERSION);
	blobcache_put_u32(hdr + 8, len);
	blobcache_put_u32(hdr + 12, 0u);
	crc = blobcache_fnv1a(BLOBCACHE_FNV_BASIS, hdr, 16);
	crc = blobcache_fnv1a(crc, src, (size_t)len);
	blobcache_put_u64(hdr + 16, crc);
}

/* HDR, the head of a file of SZ bytes -> how many its payload has, or 0: no file of this cache, or CAP bytes do not hold it */
static inline uint32_t blobcache_head_len(const uint8_t *hdr, uint64_t sz, uint32_t cap)
{
	uint32_t plen = blobcache_get_u32(hdr + 8);
	if (blobcache_get_u32(hdr + 0) != BLOBCACHE_MAGIC || blobcache_get_u32(hdr + 4) != BLOBCACHE_VERSION ||
	    blobcache_get_u32(hdr + 12) != 0 || plen == 0 || plen > BLOBCACHE_MAX_LEN || plen > cap ||
	    sz != (uint64_t)BLOBCACHE_HDR_BYTES + (uint64_t)plen)
		return 0;
	return plen;
}

/* are the PLEN bytes at P those that HDR was made for? */
static inline int blobcache_whole(const uint8_t *hdr, const uint8_t *p, uint32_t plen)
{
	uint64_t crc = blobcache_fnv1a(BLOBCACHE_FNV_BASIS, hdr, 16);
	return blobcache_fnv1a(crc, p, (size_t)plen) == blobcache_get_u64(hdr + 16);
}

#endif /* CTIL_COMMON_BLOBFMT_H */
