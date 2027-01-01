/* run.c - the signed loader: it starts a program that nobody signed, the image of one in an ELF file, in its own process.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * A console with PS3HEN starts only signed programs, and the keys to sign with are not ours to give away. So what is made
 * on the console stays unsigned: it is a program as every other (lv2.ld, start.c), linked at the addresses that this one
 * keeps free, its code behind this one's own in the code segment and its data in this one's .bss. PS3HEN maps a program's
 * code segment writable (codelv2.c, which writes its code there too).
 *
 * The first argument is the image's path; the image gets the rest with its own path before them, as LV2 gives them. What
 * LV2 does for a program is done here: the segments are read, the words of its imports get the descriptors that LV2
 * gave this program, which so has to import all that an image may (run.cmake), and what its threads' own storage begins
 * with takes the place of this program's, which liblv2 copies for each new thread. The main thread's stack is this
 * program's. What can't be done is said, in LV2's TTY and in run.log beside this program, and nothing is started. */
#include "lv2prx.h"

LV2_PRX(void, sys_process_exit, int32_t status);

#ifndef RUN_CODE_MIB
#error "RUN_CODE_MIB and RUN_DATA_MIB: the room for an image's code, the recompiler's included, and for its data (run.cmake)"
#endif

#define TEXT_OF(x) #x
#define TEXT(x) TEXT_OF(x)
__asm__(".globl lv2_code_bytes\n.set lv2_code_bytes, " TEXT(RUN_CODE_MIB) " << 20\n");
extern uint8_t lv2_codecache[], lv2_codecache_end[];
static uint8_t data_room[(uint32_t)RUN_DATA_MIB << 20] __attribute__((aligned(0x10000), section(".bss.hole")));

enum {
	ELF_EXEC = 2, ELF_PPC64 = 21,
	PART_LOAD = 1, PART_TLS = 7, PART_PRX = 0x60000002,
	PRX_MAGIC = 0x1B434CEC,
	PROT_READ_ONLY = 0x80000, /* sys_memory_get_page_attribute (codelv2.c) */
	LINE = 128,
	STORAGE = 512, /* bytes of thread-local storage that an image may have: a kit of several threads has 244 */
	PARTS = 16
};

struct elf_head {
	uint8_t ident[16];
	uint16_t type, machine;
	uint32_t version;
	uint64_t entry, phoff, shoff;
	uint32_t flags;
	uint16_t ehsize, phentsize, phnum, shentsize, shnum, shstrndx;
};
struct elf_part {
	uint32_t type, flags;
	uint64_t offset, at, physical, file_bytes, bytes, align;
};
struct prx_param {
	uint32_t size, magic, version, sdk, exports, exports_end, imports, imports_end;
};
/* a library's entry (lv2imp.lisp): the words of its functions are at SLOTS, in the order of their NIDs */
struct library {
	uint8_t bytes, pad;
	uint16_t version, attributes, functions, variables, tls;
	uint32_t hash, name, nids, slots, more[4];
};
extern const struct elf_head __ehdr_start;
extern const struct library __libstubstart[], __libstubend[];

static uint8_t buffer[0x10000];
static volatile __thread uint8_t storage[STORAGE] __attribute__((aligned(16))) = { 1 }; /* (volatile: only a later thread reads it) */
static char said[1024], log_path[1024];
static uint32_t said_n;

static void say(const char *s)
{
	while (*s && said_n < sizeof said)
		said[said_n++] = *s++;
}

static void say_hex(uint64_t v)
{
	int i;
	for (i = 60; i > 0 && !(v >> i); i -= 4)
		;
	for (; i >= 0; i -= 4) {
		const char c[2] = { "0123456789ABCDEF"[v >> i & 15], 0 };
		say(c);
	}
}

/* WHAT, and what else was said, into the TTY and the log; then the end */
__attribute__((noreturn)) static void refuse(const char *path, const char *what, uint64_t v, const char *more)
{
	uint32_t fd = 0, n = 0;
	uint64_t done = 0;
	say("run: ");
	say(path);
	say(": ");
	say(what);
	if (v) {
		say(" ");
		say_hex(v);
	}
	if (more) {
		say(" ");
		say(more);
	}
	say("\n");
	LV2_SC(sys_tty_write, 0, lv2_ptr(said), said_n, lv2_ptr(&n));
	if (log_path[0] && !LV2_SC(sys_fs_open, lv2_ptr(log_path), 01101, lv2_ptr(&fd), 0666, 0, 0)) {
		LV2_SC(sys_fs_write, fd, lv2_ptr(said), said_n, lv2_ptr(&done));
		LV2_SC(sys_fs_close, fd);
		LV2_SC(sys_fs_chmod, lv2_ptr(log_path), 0666); /* as lv2.c's gfs_open: the FTP server reads it */
	}
	sys_process_exit(1);
	__builtin_trap();
}

/* the N bytes at OFF of the file, N at most sizeof buffer, into the buffer */
static void take(const char *path, uint32_t fd, uint64_t off, uint32_t n)
{
	uint64_t pos = 0, got = 0;
	uint32_t done = 0;
	int64_t r = LV2_SC(sys_fs_lseek, fd, off, 0, lv2_ptr(&pos));
	while (r == 0 && done < n) {
		r = LV2_SC(sys_fs_read, fd, lv2_ptr(buffer + done), n - done, lv2_ptr(&got));
		if (r == 0 && got == 0)
			refuse(path, "the file ends before its byte", off + n, 0);
		done += (uint32_t)got;
	}
	if (r != 0)
		refuse(path, "LV2 doesn't read it:", (uint32_t)r, 0);
}

static int in_room(uint64_t at, uint64_t bytes, uint64_t from, uint64_t to)
{
	return at >= from && at <= to && bytes <= to - at;
}

static int in_image(uint64_t at, uint64_t bytes)
{
	return in_room(at, bytes, lv2_ptr(lv2_codecache), lv2_ptr(lv2_codecache_end)) ||
	       in_room(at, bytes, lv2_ptr(data_room), lv2_ptr(data_room) + sizeof data_room);
}

static void load(const char *path, uint32_t fd, const struct elf_part *p)
{
	uint8_t *to = (uint8_t *)(uintptr_t)p->at, *l, *line = (uint8_t *)((uintptr_t)to & ~(uintptr_t)(LINE - 1));
	uint64_t done = 0;
	uint32_t i, n;
	if (p->file_bytes > p->bytes || !in_image(p->at, p->bytes))
		refuse(path, "no room here for what it has at", p->at, "(linked for another place, or larger than the room)");
	/* by way of the buffer: this program may write where its code is, and whether LV2 writes there for it is not known */
	for (; done < p->file_bytes; done += n) {
		n = p->file_bytes - done < sizeof buffer ? (uint32_t)(p->file_bytes - done) : sizeof buffer;
		take(path, fd, p->offset + done, n);
		for (i = 0; i < n; i++)
			to[done + i] = buffer[i];
	}
	/* (the rest is 0 as LV2 left it) */
	for (l = line; l < to + p->file_bytes; l += LINE)
		__asm__ __volatile__("dcbst 0,%0" : : "r"(l) : "memory");
	__asm__ __volatile__("sync" : : : "memory");
	for (l = line; l < to + p->file_bytes; l += LINE)
		__asm__ __volatile__("icbi 0,%0" : : "r"(l) : "memory");
	__asm__ __volatile__("sync\n\tisync" : : : "memory");
}

static int same(const char *a, const char *b)
{
	while (*a && *a == *b)
		a++, b++;
	return *a == *b;
}

/* each word of the image's imports as LV2 filled this program's for the same function */
static void bind(const char *path, const struct prx_param *x)
{
	const struct library *l, *own;
	uint32_t i, k;
	if (x->magic != PRX_MAGIC || x->exports != x->exports_end || x->imports > x->imports_end ||
	    !in_image(x->imports, x->imports_end - x->imports))
		refuse(path, "its module parameters are not a program's", 0, 0);
	for (l = (const struct library *)(uintptr_t)x->imports; lv2_ptr(l) < x->imports_end; l++) {
		const char *name = (const char *)(uintptr_t)l->name;
		const uint32_t *nids = (const uint32_t *)(uintptr_t)l->nids;
		uint32_t *slots = (uint32_t *)(uintptr_t)l->slots;
		if (x->imports_end - lv2_ptr(l) < sizeof *l || l->bytes != sizeof *l || l->variables || l->tls || !in_image(l->name, 1) ||
		    !in_image(l->nids, 4u * l->functions) || !in_image(l->slots, 4u * l->functions))
			refuse(path, "an import of another kind than functions at", lv2_ptr(l), 0);
		for (own = __libstubstart; own < __libstubend && !same((const char *)(uintptr_t)own->name, name); own++)
			;
		for (i = 0; i < l->functions; i++) {
			for (k = 0; own < __libstubend && k < own->functions; k++)
				if (((const uint32_t *)(uintptr_t)own->nids)[k] == nids[i])
					break;
			if (own == __libstubend || k == own->functions)
				refuse(path, "it calls a function that this loader does not import, NID", nids[i], name);
			slots[i] = ((const uint32_t *)(uintptr_t)own->slots)[k];
		}
	}
}

/* what each thread's own storage begins with: this thread's has it at once, the later ones by this program's PT_TLS */
static void load_storage(const char *path, uint32_t fd, const struct elf_part *p)
{
	const struct elf_part *own = (const struct elf_part *)((const uint8_t *)&__ehdr_start + __ehdr_start.phoff);
	uint32_t i;
	if (p->bytes > STORAGE || p->file_bytes > p->bytes || p->align > 16)
		refuse(path, "no room here for its thread-local storage, bytes", p->bytes, 0);
	take(path, fd, p->offset, (uint32_t)p->file_bytes);
	while (own->type != PART_TLS)
		own++;
	for (i = 0; i < STORAGE; i++)
		storage[i] = ((volatile uint8_t *)(uintptr_t)own->at)[i] = i < p->file_bytes ? buffer[i] : 0;
}

__attribute__((noreturn)) static void enter(const struct lv2_opd *entry, int argc, char **argv, char **envp)
{
	register uint64_t a __asm__("r3") = (uint64_t)argc;
	register char **b __asm__("r4") = argv;
	register char **c __asm__("r5") = envp;
	__asm__ __volatile__("mtctr %0\n\tmr 2,%1\n\tbctrl\n\ttrap"
			     : : "r"((uint64_t)entry->code), "r"((uint64_t)entry->toc), "r"(a), "r"(b), "r"(c)
			     : "ctr", "lr", "memory");
	__builtin_unreachable();
}

int main(int argc, char **argv, char **envp)
{
	static const char log_name[] = "run.log";
	static struct elf_part parts[PARTS];
	struct {
		uint64_t prot, right;
		uint32_t page, pad;
	} page = { 0, 0, 0, 0 };
	struct elf_head h;
	const struct prx_param *prx = 0;
	const struct lv2_opd *entry;
	const char *path;
	uint32_t fd = 0, i, n = 0;
	int64_t r;
	for (i = 0; argc > 0 && argv[0][i] && i < sizeof log_path - sizeof log_name; i++) {
		log_path[i] = argv[0][i];
		if (log_path[i] == '/')
			n = i + 1;
	}
	for (i = 0; i < sizeof log_name; i++)
		log_path[n + i] = log_name[i];
#ifdef RUN_IMAGE /* a test's: our PS3 kit gives a program no arguments */
	static char image[] = RUN_IMAGE;
	static char *image_argv[] = { 0, image, 0 };
	argc = 2;
	argv = image_argv;
#endif
	if (argc < 2)
		refuse("-", "no program was named: run.self PATH [ARGUMENT...]", 0, 0);
	path = argv[1];
	r = LV2_SC(sys_memory_get_page_attribute, lv2_ptr(lv2_codecache), lv2_ptr(&page));
	if (r != 0 || (page.prot & PROT_READ_ONLY))
		refuse(path, "this system lets no program write code, so only a signed one runs. Page attribute", r ? (uint32_t)r : page.prot, 0);
	r = LV2_SC(sys_fs_open, lv2_ptr(path), 0, lv2_ptr(&fd), 0, 0, 0);
	if (r != 0)
		refuse(path, "LV2 doesn't open it:", (uint32_t)r, 0);
	take(path, fd, 0, sizeof h);
	h = *(const struct elf_head *)buffer;
	if (h.ident[0] == 'S' && h.ident[1] == 'C' && h.ident[2] == 'E')
		refuse(path, "it is a signed program, which LV2 starts by itself", 0, 0);
	if (h.ident[0] != 0x7F || h.ident[1] != 'E' || h.ident[2] != 'L' || h.ident[3] != 'F' || h.ident[4] != 2 || h.ident[5] != 2 ||
	    h.type != ELF_EXEC || h.machine != ELF_PPC64 || h.phentsize != sizeof *parts || h.phnum == 0 || h.phnum > PARTS)
		refuse(path, "it is no program for this console", 0, 0);
	take(path, fd, h.phoff, h.phnum * (uint32_t)sizeof *parts);
	for (i = 0; i < h.phnum; i++)
		parts[i] = ((const struct elf_part *)buffer)[i];
	for (i = 0; i < h.phnum; i++) {
		if (parts[i].type == PART_TLS)
			load_storage(path, fd, &parts[i]);
		if (parts[i].type == PART_PRX)
			prx = (const struct prx_param *)(uintptr_t)parts[i].at;
	}
	for (i = 0; i < h.phnum; i++)
		if (parts[i].type == PART_LOAD && parts[i].bytes)
			load(path, fd, &parts[i]);
	LV2_SC(sys_fs_close, fd);
	if (!prx || !in_image(lv2_ptr(prx), sizeof *prx) || !in_image(h.entry, sizeof(struct lv2_opd)))
		refuse(path, "it has no module parameters or no entry", 0, 0);
	entry = (const struct lv2_opd *)(uintptr_t)h.entry;
	if (!in_room(entry->code, 4, lv2_ptr(lv2_codecache), lv2_ptr(lv2_codecache_end)))
		refuse(path, "its entry is not in its code but at", entry->code, 0);
	bind(path, prx);
	enter(entry, argc - 1, argv + 1, envp);
}
