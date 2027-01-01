/* ctil: the C / OS boundary of the digest engine (tools/ctil/src/passdigest.lisp, engine digestcore).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Input, export and per-form digest tracking, %NOTES-MARK/%NOTES-RESET, %FORM-LINES/%FORM-LINES-SET,
 * $SRC/$BIN path canonicalisation, --mux shared-prefix settings and ELF/PE binary metadata scrubbing
 * live in Lisp (tools/ctil/src/passdigest.lisp). This file keeps only the SHA-256 handle pool,
 * byte-buffer slots, file I/O (%CACHE-READ/%CACHE-WRITE/%CACHE-NAMES, ctil_self_digest) and the
 * evaluator primitive wrappers declared in tools/btil/src/lisp.h.
 */
#define _POSIX_C_SOURCE 200809L /* rename, getpid: ctil is C99 */
#include "lisp.h"
#include "engine.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#if defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <process.h>
#else
#include <unistd.h>
#endif
#if (defined(__unix__) || defined(__APPLE__)) && !defined(__xspe_cc__) && !defined(__DJGPP__)
#include <sys/utsname.h>
#define HAVE_UNAME 1
#endif

const char *ctil_argv0;

/* ---- engine call dispatch ---------------------------------------------------------------------- */

static L cur_err_form = ABSENT;

static uint64_t dig_call(const char *name, const uint64_t *a, uint64_t fallback)
{
	const struct ctil_engine_entry *e = engine_entry("DIGESTCORE", name);
	return e ? e->call(a) : fallback;
}

static uint64_t dig_call0(const char *name, uint64_t fallback)
{
	uint64_t a[CTIL_ENGINE_ARGS] = {0};
	return dig_call(name, a, fallback);
}

static uint64_t dig_call1(const char *name, uint64_t a0, uint64_t fallback)
{
	uint64_t a[CTIL_ENGINE_ARGS] = {a0};
	return dig_call(name, a, fallback);
}

static uint64_t dig_call2(const char *name, uint64_t a0, uint64_t a1, uint64_t fallback)
{
	uint64_t a[CTIL_ENGINE_ARGS] = {a0, a1};
	return dig_call(name, a, fallback);
}

static uint64_t dig_call3(const char *name, uint64_t a0, uint64_t a1, uint64_t a2, uint64_t fallback)
{
	uint64_t a[CTIL_ENGINE_ARGS] = {a0, a1, a2};
	return dig_call(name, a, fallback);
}

/* ---- host buffer slots, output buffer and live segment buffers --------------------------------- */

static const unsigned char *hbuf[8];
static size_t hlen[8];
static unsigned char *wbuf;
static size_t wlen;
static unsigned char *obuf;
static size_t olen, ocap;
static const unsigned char **seg_bufs;
static size_t seg_bufs_cap;

static uint32_t check_u32_size(size_t n, const char *what)
{
	if (n > (size_t)UINT32_MAX)
		ctil_error(cur_err_form, "digest: %s too large (%zu bytes, limit %u)",
			   what, n, UINT32_MAX);
	return (uint32_t)n;
}

static void set_buf(int slot, const void *p, size_t n)
{
	hbuf[slot] = (const unsigned char *)p;
	hlen[slot] = p ? check_u32_size(n, "input buffer") : 0;
}

static void set_str_buf(int slot, const char *s)
{
	hbuf[slot] = (const unsigned char *)s;
	hlen[slot] = s ? check_u32_size(strlen(s), "input string") : 0;
}

static void set_root_bufs(void)
{
	set_str_buf(2, ctil_opt.cache_src && *ctil_opt.cache_src ? ctil_opt.cache_src : NULL);
	set_str_buf(3, ctil_opt.cache_bin && *ctil_opt.cache_bin ? ctil_opt.cache_bin : NULL);
	set_str_buf(4, ctil_lisp_paths[0]);
}

static void out_ensure(size_t need)
{
	check_u32_size(need, "output buffer");
	if (need <= ocap)
		return;
	size_t ncap = ocap ? ocap * 2 : 256;
	while (ncap < need) {
		if (ncap > ((size_t)UINT32_MAX) / 2) {
			ncap = need;
			break;
		}
		ncap *= 2;
	}
	unsigned char *p = realloc(obuf, ncap);
	if (!p)
		ctil_error(cur_err_form, "digest: out of memory");
	obuf = p;
	ocap = ncap;
}

/* ---- SHA-256 handle pool (1-based; 0 = invalid) ------------------------------------------------ */

static ctil_sha256 *sha_pool;
static uint32_t *sha_free_list;
static uint32_t sha_n = 1, sha_cap, sha_free_n, sha_free_cap;

uint32_t digc_host_sha_new(void)
{
	uint32_t h;
	if (sha_free_n) {
		h = sha_free_list[--sha_free_n];
	} else {
		if (sha_n >= sha_cap) {
			uint32_t ncap = sha_cap ? sha_cap * 2 : 64;
			ctil_sha256 *np = realloc(sha_pool, (size_t)ncap * sizeof *np);
			if (!np)
				ctil_error(cur_err_form, "digest: out of memory for SHA state");
			sha_pool = np;
			sha_cap = ncap;
		}
		h = sha_n++;
	}
	ctil_sha_init(&sha_pool[h]);
	return h;
}

void digc_host_sha_free(uint32_t h)
{
	if (!h)
		return;
	if (sha_free_n >= sha_free_cap) {
		uint32_t ncap = sha_free_cap ? sha_free_cap * 2 : 64;
		uint32_t *np = realloc(sha_free_list, (size_t)ncap * sizeof *np);
		if (!np)
			return;
		sha_free_list = np;
		sha_free_cap = ncap;
	}
	sha_free_list[sha_free_n++] = h;
}

void digc_host_sha_init(uint32_t h) { ctil_sha_init(&sha_pool[h]); }
void digc_host_sha_copy(uint32_t dst, uint32_t src) { sha_pool[dst] = sha_pool[src]; }

void digc_host_sha_add_byte(uint32_t h, uint32_t b)
{
	unsigned char c = (unsigned char)b;
	ctil_sha_add(&sha_pool[h], &c, 1);
}

void digc_host_sha_add_u64(uint32_t h, uint64_t v) { ctil_sha_add(&sha_pool[h], &v, sizeof v); }

void digc_host_sha_add_buf(uint32_t h, uint32_t slot, uint32_t off, uint32_t len)
{
	if (len)
		ctil_sha_add(&sha_pool[h], hbuf[slot] + off, len);
}

void digc_host_sha_add_seg_buf(uint32_t h, uint32_t seg, uint32_t off, uint32_t len)
{
	if (len && seg < seg_bufs_cap && seg_bufs[seg])
		ctil_sha_add(&sha_pool[h], seg_bufs[seg] + off, len);
}

void digc_host_sha_end_to_out(uint32_t h, uint32_t out_off)
{
	ctil_sha256 copy = sha_pool[h];
	out_ensure((size_t)out_off + 32);
	ctil_sha_end(&copy, obuf + out_off);
}

void digc_host_sha_hex_to_out(uint32_t in_off, uint32_t out_off)
{
	out_ensure((size_t)out_off + 65);
	ctil_sha_hex(obuf + in_off, (char *)(obuf + out_off));
}

void digc_host_sha_add_out(uint32_t h, uint32_t out_off, uint32_t len)
{
	if (len)
		ctil_sha_add(&sha_pool[h], obuf + out_off, len);
}

uint32_t digc_host_sha_add_ctil_id(uint32_t h)
{
	unsigned char self[32];
	if (ctil_sources_id[0]) {
		ctil_sha_add(&sha_pool[h], ctil_sources_id, strlen(ctil_sources_id));
		if (ctil_engines_id[0]) {
			ctil_sha_add(&sha_pool[h], "\0", 1);
			ctil_sha_add(&sha_pool[h], ctil_engines_id, strlen(ctil_engines_id));
		}
		return 1;
	}
	if (!ctil_self_digest(self))
		return 0;
	ctil_sha_add(&sha_pool[h], self, sizeof self);
	return 1;
}

/* ---- host buffer, cons and file primitives for digestcore -------------------------------------- */

uint32_t digc_host_buf_len(uint32_t slot) { return (uint32_t)hlen[slot]; }
uint32_t digc_host_buf_at(uint32_t slot, uint32_t i) { return hbuf[slot][i]; }
uint32_t digc_host_wbuf_len(void) { return (uint32_t)wlen; }
uint32_t digc_host_wbuf_at(uint32_t i) { return wbuf[i]; }
void digc_host_wbuf_zero(uint32_t off, uint32_t len)
{
	if (len)
		memset(wbuf + off, 0, len);
}

void digc_host_out_reset(void) { olen = 0; }
uint32_t digc_host_out_len(void) { return (uint32_t)olen; }
uint32_t digc_host_out_at(uint32_t i) { return obuf[i]; }

void digc_host_out_set_len(uint32_t n)
{
	out_ensure(n);
	olen = n;
}

void digc_host_out_put(uint32_t i, uint32_t b)
{
	out_ensure((size_t)i + 1);
	obuf[i] = (unsigned char)b;
}

void digc_host_out_push(uint32_t b)
{
	out_ensure(olen + 1);
	obuf[olen++] = (unsigned char)b;
}

void digc_host_out_push_buf(uint32_t slot, uint32_t off, uint32_t len)
{
	if (!len)
		return;
	out_ensure(olen + len);
	memcpy(obuf + olen, hbuf[slot] + off, len);
	olen += len;
}

void digc_host_out_push_u32(uint32_t v)
{
	char tmp[16];
	int n = snprintf(tmp, sizeof tmp, "%u", v);
	if (n > 0) {
		out_ensure(olen + (size_t)n);
		memcpy(obuf + olen, tmp, (size_t)n);
		olen += (size_t)n;
	}
}

uint32_t digc_host_is_win32(void)
{
#ifdef _WIN32
	return 1;
#else
	return 0;
#endif
}

void digc_host_dig_error(uint32_t code, uint32_t val, uint32_t limit)
{
	switch (code) {
	case 1: ctil_error(cur_err_form, "%%form-digest: too many file segments (%u, limit %u)", val, limit);
	case 2: ctil_error(cur_err_form, "%%form-digest: too many top-level forms (%u, limit %u)", val, limit);
	case 3: ctil_error(cur_err_form, "%%form-tag: too many tags (%u, limit %u)", val, limit);
	case 4: ctil_error(cur_err_form, "%%form-tag: too many owned symbols (%u, limit %u)", val, limit);
	case 5: ctil_error(cur_err_form, "%%notes-mark: mark stack full (%u, limit %u)", val, limit);
	case 6: ctil_error(cur_err_form, "%%notes-reset: no %%notes-mark is open");
	case 7: ctil_error(cur_err_form, "%%form-digest: read-pkg stack full (%u, limit %u)", val, limit);
	case 8:
		fprintf(stderr, "ctil: --mux: shared-settings store full (%u, limit %u)\n", val, limit);
		exit(1);
	case 9: ctil_error(cur_err_form, "%%form-lines: walk stack full (%u, limit %u)", val, limit);
	case 10: ctil_error(cur_err_form, "%%form-tag: tag string pool full (%u bytes, limit %u)", val, limit);
	case 11: ctil_error(cur_err_form, "%%notes-mark: pkg undo log full (%u, limit %u)", val, limit);
	case 12: ctil_error(cur_err_form, "%%form-digest: pkg lookup table full (%u, limit %u)", val, limit);
	case 13: ctil_error(cur_err_form, "%%form-digest: pkg lookup string pool full (%u bytes, limit %u)", val, limit);
	default: ctil_error(cur_err_form, "digest: internal limit reached (code %u, value %u, limit %u)", code, val, limit);
	}
}

uint32_t digc_host_obj_consp(uint32_t x) { return x != NIL && CONSP(x) ? 1 : 0; }
uint32_t digc_host_obj_car(uint32_t x) { return CAR(x); }
uint32_t digc_host_obj_cdr(uint32_t x) { return CDR(x); }
uint32_t digc_host_obj_idx(uint32_t x) { return H_IDX(x); }
uint32_t digc_host_obj_file(uint32_t x) { return OBJ_FILE(x); }
uint32_t digc_host_obj_line(uint32_t x) { return OBJ_LINE(x); }

void digc_host_obj_set_loc(uint32_t x, uint32_t f, uint32_t l)
{
	OBJ_FILE(x) = (unsigned short)f;
	OBJ_LINE(x) = l;
}

uint32_t digc_host_file_name_to_buf(uint32_t f, uint32_t slot)
{
	const char *s = ctil_file_name((int)f);
	set_str_buf((int)slot, s);
	return (uint32_t)hlen[slot];
}

uint32_t digc_host_file_by_tail(uint32_t slot, uint32_t off, uint32_t len, uint32_t hint)
{
	char tmp[1024];
	if (len >= sizeof tmp)
		return 0;
	if (len)
		memcpy(tmp, hbuf[slot] + off, len);
	tmp[len] = 0;
	return (uint32_t)ctil_file_by_tail(tmp, (int)hint);
}

/* ---- public C ABI declared in tools/btil/src/lisp.h -------------------------------------------- */

static void bytes_hex(const void *p, size_t n, char hex[65])
{
	ctil_sha256 s;
	unsigned char d[32];
	ctil_sha_init(&s);
	ctil_sha_add(&s, p, n);
	ctil_sha_end(&s, d);
	ctil_sha_hex(d, hex);
}

void ctil_note_input(const char *kind, const void *a, size_t na, const void *b, size_t nb)
{
	set_str_buf(0, kind);
	set_buf(1, a, na);
	set_buf(2, b, nb);
	dig_call0("DIG-NOTE-INPUT", 0);
}

void ctil_note_load(const char *path, const void *bytes, size_t n)
{
	set_str_buf(0, path);
	set_buf(1, bytes, n);
	dig_call0("DIG-NOTE-LOAD", 0);
	if (runcache_notes())
		runcache_note_load(path, bytes, n);
}

void ctil_note_pkg_file(const char *path, const void *bytes, size_t n, const void *struct_bytes, size_t sn)
{
	set_str_buf(0, path);
	set_buf(1, bytes, n);
	set_buf(2, struct_bytes, sn);
	dig_call0("DIG-NOTE-PKG-FILE", 0);
	if (runcache_notes())
		runcache_note_load(path, bytes, n);
}

void ctil_note_pkg_lookup(const char *pkg_name, const char *sym_name, const char *home_name, int status)
{
	set_str_buf(0, pkg_name);
	set_str_buf(1, sym_name);
	set_str_buf(2, home_name);
	dig_call1("DIG-NOTE-PKG-LOOKUP", (uint64_t)(status & 7), 0);
}

void ctil_read_form_begin(void) { dig_call0("DIG-READ-FORM-BEGIN", 0); }

void ctil_read_pkg_save(ctil_read_pkg_state *st)
{
	memset(st, 0, sizeof *st);
	st->active = (int)dig_call0("DIG-READ-PKG-SAVE", 0);
}

void ctil_read_pkg_restore(const ctil_read_pkg_state *st)
{
	dig_call1("DIG-READ-PKG-RESTORE", (uint64_t)(uint32_t)st->active, 0);
}

long ctil_form_seg(void) { return (long)dig_call0("DIG-FORM-SEG", 0); }

void ctil_form_file_start(long seg, const void *buf)
{
	if (seg <= 0)
		return;
	if ((size_t)seg >= seg_bufs_cap) {
		size_t ncap = seg_bufs_cap ? seg_bufs_cap * 2 : 256;
		while (ncap <= (size_t)seg)
			ncap *= 2;
		const unsigned char **np = realloc(seg_bufs, ncap * sizeof *np);
		if (!np)
			ctil_error(ABSENT, "%%form-digest: out of memory");
		memset(np + seg_bufs_cap, 0, (ncap - seg_bufs_cap) * sizeof *np);
		seg_bufs = np;
		seg_bufs_cap = ncap;
	}
	seg_bufs[seg] = (const unsigned char *)buf;
	dig_call1("DIG-FORM-FILE-START", (uint64_t)(uint32_t)seg, 0);
}

void ctil_form_file_end(long seg)
{
	dig_call1("DIG-FORM-FILE-END", (uint64_t)(seg > 0 ? (uint32_t)seg : 0), 0);
	if (seg > 0 && (size_t)seg < seg_bufs_cap)
		seg_bufs[seg] = NULL;
}

long ctil_form_begin(long seg, const void *bytes, size_t n)
{
	uint32_t ulen = check_u32_size(n, "form");
	uint32_t useg = seg > 0 ? check_u32_size((size_t)seg, "segment index") : 0;
	uint32_t off = 0;
	if (useg > 0 && (size_t)useg < seg_bufs_cap && seg_bufs[useg]) {
		const unsigned char *p = (const unsigned char *)bytes;
		if (p < seg_bufs[useg])
			ctil_error(cur_err_form, "%%form-digest: form pointer precedes segment buffer");
		off = check_u32_size((size_t)(p - seg_bufs[useg]), "form offset");
	} else {
		set_buf(0, bytes, ulen);
	}
	return (long)dig_call3("DIG-FORM-BEGIN", (uint64_t)useg, (uint64_t)off, (uint64_t)ulen, 0);
}

void ctil_form_end(long prev) { dig_call1("DIG-FORM-END", (uint64_t)(uint32_t)prev, 0); }

void ctil_form_def(L sym)
{
	if (SYMBOLP(sym))
		dig_call1("DIG-FORM-DEF", (uint64_t)SYM_ID(sym), 0);
}

const char *ctil_src_root(void)
{
	static char buf[CTIL_LISP_PATH_MAX];
	set_root_bufs();
	if (!dig_call0("DIG-SRC-ROOT", 0) || olen >= sizeof buf)
		return NULL;
	if (olen)
		memcpy(buf, obuf, olen);
	buf[olen] = 0;
	return buf;
}

const char *ctil_bin_root(void)
{
	static char buf[CTIL_LISP_PATH_MAX];
	set_root_bufs();
	if (!dig_call0("DIG-BIN-ROOT", 0) || olen >= sizeof buf)
		return NULL;
	if (olen)
		memcpy(buf, obuf, olen);
	buf[olen] = 0;
	return buf;
}

const char *ctil_canon_path(const char *path, char *buf, size_t cap)
{
	uint32_t ucap;
	if (!path || !buf || cap < 6)
		return path;
	ucap = cap > (size_t)UINT32_MAX ? UINT32_MAX : (uint32_t)cap;
	set_str_buf(0, path);
	set_root_bufs();
	if (dig_call2("DIG-CANON-PATH", (uint64_t)ucap, 0, 0) && olen < cap) {
		if (olen)
			memcpy(buf, obuf, olen);
		buf[olen] = 0;
		return buf;
	}
	return path;
}

const char *ctil_canon_file_path(const char *path, char *buf, size_t cap)
{
	uint32_t ucap;
	if (!path || !buf || !cap)
		return path;
	ucap = cap > (size_t)UINT32_MAX ? UINT32_MAX : (uint32_t)cap;
	set_str_buf(0, path);
	set_root_bufs();
	if (dig_call2("DIG-CANON-PATH", (uint64_t)ucap, 1, 0) && olen < cap) {
		if (olen)
			memcpy(buf, obuf, olen);
		buf[olen] = 0;
		return buf;
	}
	return path;
}

const char *ctil_uncanon_path(const char *path, char *buf, size_t cap)
{
	uint32_t ucap;
	uint64_t r;
	if (!path || !buf || !cap)
		return path;
	ucap = cap > (size_t)UINT32_MAX ? UINT32_MAX : (uint32_t)cap;
	set_str_buf(0, path);
	set_root_bufs();
	r = dig_call1("DIG-UNCANON-PATH", (uint64_t)ucap, 0);
	if (r == 2) {
		const char *bin = ctil_bin_root();
		return bin ? bin : path;
	}
	if (r == 3) {
		const char *src = ctil_src_root();
		return src ? src : path;
	}
	if (r == 1 && olen < cap) {
		if (olen)
			memcpy(buf, obuf, olen);
		buf[olen] = 0;
		return buf;
	}
	return path;
}

void ctil_note_file(const char *path)
{
	size_t n;
	unsigned char *p = ctil_read_whole(path, &n);
	char hex[65], cbuf[CTIL_LISP_PATH_MAX];
	const char *canon = ctil_canon_file_path(path, cbuf, sizeof cbuf);
	if (p)
		ctil_note_input("file", canon, strlen(canon), p, n);
	else
		ctil_note_input("no file", canon, strlen(canon), "", 0);
	if (runcache_notes()) {
		if (p)
			bytes_hex(p, n, hex);
		runcache_note("file", canon, p ? hex : "none");
	}
	free(p);
}

void ctil_note_probe(const char *path, int there)
{
	char cbuf[CTIL_LISP_PATH_MAX];
	const char *canon = ctil_canon_file_path(path, cbuf, sizeof cbuf);
	ctil_note_input(there ? "probe there" : "probe missing", canon, strlen(canon), "", 0);
	if (runcache_notes())
		runcache_note("probe", canon, there ? "there" : "missing");
}

void digest_mux_record_start(void) { dig_call0("DIG-MUX-REC-START", 0); }
void digest_mux_record_stop(void) { dig_call0("DIG-MUX-REC-STOP", 0); }

int digest_mux_setting_conflict(const struct ctil_opts *job_opt)
{
	uint32_t i, nm = (uint32_t)dig_call0("DIG-MUX-COUNT", 0);
	for (i = 0; i < nm; i++) {
		size_t nlen = (size_t)dig_call1("DIG-MUX-NAME-OUT", i, 0);
		const char *jv = NULL;
		int k;
		for (k = 0; k < job_opt->nsets; k++)
			if (job_opt->set_name_len[k] == nlen && !memcmp(job_opt->set_name[k], obuf, nlen)) {
				jv = job_opt->set_value[k];
				break;
			}
		set_str_buf(0, jv);
		if (dig_call2("DIG-MUX-VAL-CONFLICT", i, jv != NULL, 0))
			return 1;
	}
	return 0;
}

void ctil_note_setting(const char *name, const char *value)
{
	char hex[65];
	uint64_t has_out;
	set_str_buf(0, name);
	set_str_buf(1, value);
	set_root_bufs();
	has_out = dig_call1("DIG-NOTE-SETTING", value != NULL, (uint64_t)-1);
	if (runcache_notes()) {
		if (has_out == (uint64_t)-1) {
			/* ctil0 (no digestcore engine): record raw setting for runcache */
			if (!strcmp(name, "search-cache")) {
				const char *mode = (value && *value) ? "on" : "off";
				bytes_hex(mode, strlen(mode), hex);
				runcache_note("set", name, hex);
			} else {
				if (value)
					bytes_hex(value, strlen(value), hex);
				runcache_note("set", name, value ? hex : "none");
			}
		} else if (has_out) {
			bytes_hex(obuf ? obuf : (const unsigned char *)"", olen, hex);
			runcache_note("set", name, hex);
		} else {
			runcache_note("set", name, "none");
		}
	}
}

int ctil_self_digest(unsigned char out[32])
{
	static int known;
	static unsigned char digest[32];
	if (!known) {
		size_t n, i, at = 0, found = 0;
		const size_t field = sizeof ctil_lisp_paths;
		unsigned char *p = ctil_read_whole("/proc/self/exe", &n);
#if defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
		if (!p) {
			char exe[4096];
			DWORD m = GetModuleFileNameA(NULL, exe, sizeof exe);
			if (m > 0 && m < sizeof exe)
				p = ctil_read_whole(exe, &n);
		}
#endif
		if (!p && ctil_argv0 && (strchr(ctil_argv0, '/') || strchr(ctil_argv0, '\\')))
			p = ctil_read_whole(ctil_argv0, &n);
		if (p) {
			ctil_sha256 s;
			for (i = 0; i + field <= n; i++)
				if (p[i] == (unsigned char)ctil_lisp_paths[0][0] && !memcmp(p + i, ctil_lisp_paths, field)) {
					at = i;
					found++;
				}
			if (found == 1) {
				memset(p + at, 0, field);
				wbuf = p;
				wlen = check_u32_size(n, "self binary");
				dig_call0("DIG-SELF-SCRUB", 0);
				wbuf = NULL;
				wlen = 0;
			}
			ctil_sha_init(&s);
			ctil_sha_add(&s, p, n);
			ctil_sha_end(&s, digest);
			known = 1;
			free(p);
		} else {
			known = -1;
		}
	}
	if (known > 0)
		memcpy(out, digest, 32);
	return known > 0;
}

/* ---- evaluator primitives ---------------------------------------------------------------------- */

#define DEF(name) static L name(L args, L form)
#define A0 car(args)
#define A1 car(cdr(args))

static const char *string_arg(L x, size_t *n, L form)
{
	if (!STRP(x))
		ctil_error(form, "%s is not a string", print_to_string(x, 1));
	*n = STR_N(x);
	return STR_P(x);
}

static const char *searches_entry(const char *path, char **dir)
{
	const char *d = ctil_setting("search-cache-files") ? NULL : ctil_setting("search-cache");
	size_t off;
	if (!d || !*d)
		return NULL;
	set_str_buf(0, path);
	set_str_buf(1, d);
	off = (size_t)dig_call0("DIG-SEARCHES-ENTRY", 0);
	if (!off)
		return NULL;
	*dir = malloc(off);
	if (!*dir)
		return NULL;
	memcpy(*dir, d, off - 1);
	(*dir)[off - 1] = 0;
	return path + off;
}

static unsigned char *kept_read(const char *path, size_t *n)
{
	char *dir = NULL;
	const char *name = searches_entry(path, &dir);
	unsigned char *p = name ? pack_get(dir, name, n) : NULL;
	if (!p) {
		p = ctil_read_whole(path, n);
		if (p && name)
			(void)pack_put(dir, name, p, *n);
	}
	free(dir);
	return p;
}

static L out_str(void) { return mk_str(obuf ? (const char *)obuf : "", olen); }

DEF(p_input_digest)
{
	size_t nn;
	const char *name = string_arg(A0, &nn, form);
	cur_err_form = form;
	set_buf(0, name, nn);
	if (!dig_call0("DIG-INPUT-DIGEST", 0))
		ctil_error(form, "%%input-digest: ctil cannot read its own binary (/proc/self/exe, nor %s): no digest for %.*s",
			   ctil_argv0 ? ctil_argv0 : "a path it was started by", (int)nn, name);
	return out_str();
}

DEF(p_ctil_build)
{
	unsigned char self[32];
	char hex[65], s[160];
	(void)args;
	if (!ctil_self_digest(self))
		ctil_error(form, "%%ctil-build: ctil cannot read its own binary (/proc/self/exe, nor %s)",
			   ctil_argv0 ? ctil_argv0 : "a path it was started by");
	ctil_sha_hex(self, hex);
#ifdef HAVE_UNAME
	{
		struct utsname u;
		if (uname(&u) == 0) {
			snprintf(s, sizeof s, "%.16s %.60s %.60s", hex, u.sysname, u.machine);
			return mk_str(s, strlen(s));
		}
	}
#endif
	snprintf(s, sizeof s, "%.16s", hex);
	return mk_str(s, strlen(s));
}

DEF(p_form_tag)
{
	size_t n;
	const char *tag = string_arg(A0, &n, form);
	L p;
	cur_err_form = form;
	set_buf(0, tag, n);
	if (!dig_call0("DIG-FORM-TAG-ADD", 0))
		return NIL;
	for (p = CDR(args); CONSP(p); p = CDR(p)) {
		if (!SYMBOLP(CAR(p)))
			ctil_error(form, "%%form-tag: %s is not a symbol", print_to_string(CAR(p), 1));
		dig_call1("DIG-FORM-TAG-OWN", (uint64_t)SYM_ID(CAR(p)), 0);
	}
	return T;
}

DEF(p_form_digest)
{
	size_t nn, nt;
	const char *name = string_arg(A0, &nn, form);
	const char *tag = string_arg(A1, &nt, form);
	cur_err_form = form;
	set_buf(0, name, nn);
	set_buf(1, tag, nt);
	if (!dig_call0("DIG-FORM-DIGEST", 0))
		ctil_error(form, "%%form-digest: ctil cannot read its own binary (/proc/self/exe, nor %s): no digest for %.*s",
			   ctil_argv0 ? ctil_argv0 : "a path it was started by", (int)nn, name);
	return out_str();
}

DEF(p_cache_read)
{
	size_t plen, n = 0;
	const char *path = string_arg(A0, &plen, form);
	unsigned char *p = NULL;
	L r;
	if (ctil_cache_verify && (!CONSP(CDR(args)) || A1 == NIL))
		return NIL;
	if (!worker_replay_cache_read(&p, &n)) {
		p = kept_read(path, &n);
		worker_record_cache_read(p, n);
	}
	if (!p)
		return NIL;
	runcache_search_hit(path);
	r = mk_str((const char *)p, n);
	str_set_no_pkg_note(r);
	free(p);
	return r;
}

DEF(p_input_last)
{
	int64_t n;
	(void)args, (void)form;
	n = (int64_t)dig_call0("DIG-INPUT-LAST", 0);
	return cons(mk_int64(n), out_str());
}

DEF(p_export_digest)
{
	(void)args;
	cur_err_form = form;
	dig_call0("DIG-EXPORT-DIGEST", 0);
	return out_str();
}

DEF(p_cache_verify_p)
{
	(void)args, (void)form;
	return BOOL(ctil_cache_verify);
}

DEF(p_cache_write)
{
	size_t plen, n;
	const char *path = string_arg(A0, &plen, form);
	const char *text = string_arg(A1, &n, form);
	char *tmp, *dir = NULL;
	const char *name;
	int packed;
	FILE *f;
	if (worker_in_replay() || ctil_cache_verify)
		return T;
	name = searches_entry(path, &dir);
	packed = name && pack_put(dir, name, text, n);
	free(dir);
	if (packed)
		return T;
	tmp = malloc(plen + 32);
	if (!tmp)
		ctil_error(form, "%%cache-write: no memory for the name of %s's temporary file", path);
#if defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
	sprintf(tmp, "%s.%ld.tmp", path, (long)_getpid());
#else
	sprintf(tmp, "%s.%ld.tmp", path, (long)getpid());
#endif
	f = fopen(tmp, "wb");
	if (!f || fwrite(text, 1, n, f) != n || fclose(f) != 0) {
		if (f)
			remove(tmp);
		ctil_error(form, "%%cache-write: cannot write %s", tmp);
	}
#if defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
	if (!MoveFileExA(tmp, path, MOVEFILE_REPLACE_EXISTING)) {
		remove(tmp);
		ctil_error(form, "%%cache-write: cannot rename %s to %s", tmp, path);
	}
#else
	if (rename(tmp, path) != 0) {
		remove(tmp);
		ctil_error(form, "%%cache-write: cannot rename %s to %s", tmp, path);
	}
#endif
	free(tmp);
	return T;
}

static void name_cons(void *u, const char *name, size_t name_n, size_t n)
{
	L *l = u;
	(void)n;
	*l = cons(mk_str(name, name_n), *l);
}

DEF(p_cache_names)
{
	size_t n;
	L l = NIL;
	pack_each(string_arg(A0, &n, form), name_cons, &l);
	return l;
}

DEF(p_form_lines)
{
	cur_err_form = form;
	dig_call1("DIG-FORM-LINES", (uint64_t)A0, 0);
	return out_str();
}

DEF(p_form_lines_set)
{
	size_t n = 0;
	const char *p = "";
	int has_str = A1 != NIL;
	if (has_str)
		p = string_arg(A1, &n, form);
	cur_err_form = form;
	set_buf(0, p, n);
	if (!dig_call2("DIG-FORM-LINES-SET", (uint64_t)A0, (uint64_t)has_str, 0))
		ctil_error(form, "%%form-lines-set: not a text of %%form-lines");
	return A0;
}

DEF(p_notes_mark)
{
	(void)args;
	cur_err_form = form;
	dig_call0("DIG-NOTES-MARK", 0);
	return T;
}

DEF(p_notes_reset)
{
	(void)args;
	cur_err_form = form;
	return dig_call0("DIG-NOTES-RESET", 0) ? out_str() : NIL;
}

void digest_init(void)
{
	defprim("%NOTES-MARK", p_notes_mark, 0, 0);
	defprim("%NOTES-RESET", p_notes_reset, 0, 0);
	defprim("%FORM-LINES", p_form_lines, 1, 1);
	defprim("%FORM-LINES-SET", p_form_lines_set, 2, 2);
	defprim("%CACHE-NAMES", p_cache_names, 1, 1);
	defprim("%INPUT-DIGEST", p_input_digest, 1, 1);
	defprim("%CTIL-BUILD", p_ctil_build, 0, 0);
	defprim("%CACHE-READ", p_cache_read, 1, 2);
	defprim("%INPUT-LAST", p_input_last, 0, 0);
	defprim("%EXPORT-DIGEST", p_export_digest, 0, 0);
	defprim("%CACHE-VERIFY-P", p_cache_verify_p, 0, 0);
	defprim("%CACHE-WRITE", p_cache_write, 2, 2);
	defprim("%FORM-TAG", p_form_tag, 1, -1);
	defprim("%FORM-DIGEST", p_form_digest, 2, 2);
}
