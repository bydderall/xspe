/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * calls.c: the calls of <xcc/sys.h> that are more than one system call, for a
 * program without a C runtime (xcc --standalone). The compiler calls
 * __xcc_sys_K for __xcc_sys(K, ...) where <xcc/sys.h> declares it; the calls
 * that it does not declare are the kernel's own, one each
 * (tools/cbcaot/syslin.lisp).
 *
 * Every number is Linux's for x86-64 and goes to the kernel by XCC_SYS_SYSCALL, which
 * every host of cbcaot has; what two machines do not share (AArch64 has no
 * fork, no open) is not called here. An error is minus its number.
 */
#include <errno.h>
#include <stddef.h>
#include <stdint.h>
#include <string.h>
#include <xcc/sys.h>

#define AT_FDCWD (-100)

enum { /* Linux's for x86-64 */
	NR_CLOSE = 3, NR_MPROTECT = 10, NR_RT_SIGACTION = 13, NR_RT_SIGPROCMASK = 14, NR_SCHED_YIELD = 24,
	NR_SETITIMER = 38, NR_CLONE = 56, NR_EXECVE = 59, NR_EXIT = 60, NR_WAIT4 = 61, NR_SIGALTSTACK = 131,
	NR_FUTEX = 202, NR_SCHED_GETAFFINITY = 204, NR_GETDENTS64 = 217, NR_OPENAT = 257, NR_FACCESSAT = 269,
	NR_PPOLL = 271, NR_PRLIMIT64 = 302
};

#define RAW(nr, a, b, c, d, e) \
	__xcc_sys(XCC_SYS_SYSCALL, (nr), (long long)(a), (long long)(b), (long long)(c), (long long)(d), (long long)(e))
#define P(p) ((long long)(uintptr_t)(p))

/* what the program's start keeps (elfstandalone.lisp, _start) */
struct start {
	uint64_t argc;
	char **argv, **envp;
	uint64_t *auxv;
	const unsigned char *tls_init;
	uint64_t tls_init_size, tls_size;
	uint64_t on_signal; /* the handler for the kernel, which runs this file's on_signal */
	uint64_t r[256];    /* the first thread's registers */
};

static struct start *
start(void)
{
	return (struct start *)(uintptr_t)__xcc_sys(XCC_SYS_START, 0, 0, 0, 0, 0, 0);
}

/* fork: AArch64 and RISC-V have clone alone; 17 is SIGCHLD */
long long
__xcc_sys_14(int k, long long a0, long long a1, long long a2, long long a3, long long a4, long long a5)
{
	return RAW(NR_CLONE, 17, 0, 0, 0, 0);
}

/* wait (pid, int *status, nohang) */
long long
__xcc_sys_15(int k, long long pid, long long status, long long nohang, long long a3, long long a4, long long a5)
{
	return RAW(NR_WAIT4, pid, status, nohang & 1, 0, 0);
}

/* poll (fds, nfds, timeout_ms): AArch64 and RISC-V have ppoll alone */
long long
__xcc_sys_21(int k, long long fds, long long nfds, long long timeout_ms, long long a3, long long a4, long long a5)
{
	struct { long long sec, nsec; } ts;
	int ms = (int)timeout_ms;

	if (ms >= 0) {
		ts.sec = ms / 1000;
		ts.nsec = (long long)(ms % 1000) * 1000000LL;
	}
	return RAW(NR_PPOLL, fds, nfds, ms < 0 ? 0 : P(&ts), 0, 8);
}

/* alarm (seconds): AArch64 and RISC-V have setitimer alone */
long long
__xcc_sys_23(int k, long long seconds, long long a1, long long a2, long long a3, long long a4, long long a5)
{
	struct { long long isec, iusec, vsec, vusec; } nv = {0, 0, (unsigned)seconds, 0}, ov = {0, 0, 0, 0};
	long long r = RAW(NR_SETITIMER, 0, P(&nv), P(&ov), 0, 0);

	if (r < 0)
		return 0;
	return ov.vsec + (ov.vusec >= 500000 || (ov.vsec == 0 && ov.vusec > 0) ? 1 : 0);
}

/* cpus: those that this thread may run on */
long long
__xcc_sys_25(int k, long long a0, long long a1, long long a2, long long a3, long long a4, long long a5)
{
	uint64_t mask[128];
	long long n = RAW(NR_SCHED_GETAFFINITY, 0, sizeof mask, P(mask), 0, 0), i, cpus = 0;

	for (i = 0; i < n / 8; i++)
		cpus += __builtin_popcountll(mask[i]);
	return cpus < 1 ? 1 : cpus;
}

/* dir (path, buf, max): a record an entry, its number in 8 bytes, its type in one and its name with the NUL; the
 * bytes that all of them take, those past MAX not written */
long long
__xcc_sys_27(int k, long long path, long long buf, long long max, long long a3, long long a4, long long a5)
{
	_Alignas(8) unsigned char got[4096];
	unsigned char *out = (unsigned char *)(uintptr_t)buf;
	uint64_t at = 0;
	/* O_RDONLY | O_NONBLOCK | O_CLOEXEC. O_DIRECTORY is not one bit everywhere: getdents64 says what is none, and
	 * O_NONBLOCK keeps the open of a FIFO from waiting for its other end */
	long long fd = RAW(NR_OPENAT, AT_FDCWD, path, 0x80800, 0, 0), n;

	if (fd < 0)
		return fd;
	while ((n = RAW(NR_GETDENTS64, fd, P(got), sizeof got, 0, 0)) > 0) {
		long long pos = 0;

		while (pos < n) {
			const char *name = (const char *)got + pos + 19;
			size_t len = strlen(name) + 1;
			uint16_t step;

			memcpy(&step, got + pos + 16, 2);
			if (out != NULL && at + 9 + len <= (uint64_t)max) {
				memcpy(out + at, got + pos, 8);
				out[at + 8] = got[pos + 18];
				memcpy(out + at + 9, name, len);
			}
			at += 9 + len;
			pos += step;
		}
	}
	RAW(NR_CLOSE, fd, 0, 0, 0, 0);
	return n < 0 ? n : (long long)at;
}

/* exec (path, argv), with the environment that the program started with */
long long
__xcc_sys_29(int k, long long path, long long argv, long long a2, long long a3, long long a4, long long a5)
{
	return RAW(NR_EXECVE, path, argv, P(start()->envp), 0, 0);
}

/* pathconf (path, name): 3 is _PC_NAME_MAX and 4 is _PC_PATH_MAX */
long long
__xcc_sys_43(int k, long long path, long long name, long long a2, long long a3, long long a4, long long a5)
{
	long long r = RAW(NR_FACCESSAT, AT_FDCWD, path, 0, 0, 0);

	return r < 0 ? r : name == 3 ? 255 : name == 4 ? 4096 : -EINVAL;
}

/* pagesize: AT_PAGESZ, which is 4096, 16384 or 65536 on AArch64 */
long long
__xcc_sys_56(int k, long long a0, long long a1, long long a2, long long a3, long long a4, long long a5)
{
	long long page = __xcc_sys(XCC_SYS_GETAUXVAL, 6, 0, 0, 0, 0, 0);

	return page < 4096 ? 4096 : page;
}

/* rlimit (which, new, old) of this process */
long long
__xcc_sys_84(int k, long long which, long long new, long long old, long long a3, long long a4, long long a5)
{
	return (uint64_t)which > 15 ? -EINVAL : RAW(NR_PRLIMIT64, 0, which, new, old, 0);
}

/* ---- getaddrinfo: numbers and "localhost", no name server ---- */

static int
ipv4(const char *s, unsigned char out[4])
{
	int i;

	for (i = 0; i < 4; i++) {
		unsigned v = 0, digits = 0;

		while (*s >= '0' && *s <= '9' && digits < 3) {
			v = v * 10 + (unsigned)(*s++ - '0');
			digits++;
		}
		if (digits == 0 || v > 255 || *s != (i < 3 ? '.' : '\0'))
			return 0;
		out[i] = (unsigned char)v;
		s++;
	}
	return 1;
}

static int
hex_digit(char c)
{
	return c >= '0' && c <= '9' ? c - '0' : (c | 32) >= 'a' && (c | 32) <= 'f' ? (c | 32) - 'a' + 10 : -1;
}

/* [RFC 4291] 2.2: groups of 16 bits, one "::" for the zeros, the last two perhaps as IPv4 */
static int
ipv6(const char *s, unsigned char out[16])
{
	unsigned char v[16] = {0};
	int n = 0, gap = -1;

	if (s[0] == ':' && s[1] == ':') {
		gap = 0;
		s += 2;
	}
	while (*s != '\0') {
		const char *group = s;
		unsigned w = 0, digits = 0;

		if (n > 14)
			return 0;
		while (hex_digit(*s) >= 0 && digits < 4) {
			w = w << 4 | (unsigned)hex_digit(*s++);
			digits++;
		}
		if (*s == '.') {
			if (n > 12 || !ipv4(group, v + n))
				return 0;
			n += 4;
			break;
		}
		if (digits == 0)
			return 0;
		v[n++] = (unsigned char)(w >> 8);
		v[n++] = (unsigned char)w;
		if (*s == '\0')
			break;
		if (*s++ != ':')
			return 0;
		if (*s == ':') {
			if (gap >= 0)
				return 0;
			gap = n;
			s++;
		} else if (*s == '\0') {
			return 0;
		}
	}
	if (gap < 0 ? n != 16 : n == 16)
		return 0;
	memset(out, 0, 16);
	if (gap < 0)
		gap = 16;
	memcpy(out, v, (size_t)(gap < n ? gap : n));
	if (gap < n)
		memcpy(out + 16 - (n - gap), v + gap, (size_t)(n - gap));
	return 1;
}

/* getaddrinfo (node, service, const int hints[4] {flags, family, type, protocol}, out, max): the records written, of
 * {int flags, family, type, protocol; u32 address's length, 4 bytes, the address in 128}; an error is an EAI_ one */
long long
__xcc_sys_79(int k, long long node, long long service, long long hints, long long out, long long max, long long a5)
{
	const char *np = (const char *)(uintptr_t)node, *sp = (const char *)(uintptr_t)service;
	int32_t h[4] = {0, 0, 0, 0}, f[4] = {0, 0, 0, 0};
	unsigned char a4[4] = {0, 0, 0, 0}, a6[16] = {0}, rec[152];
	uint32_t port = 0, len;

	if (hints != 0)
		memcpy(h, (const void *)(uintptr_t)hints, sizeof h);
	for (; sp != NULL && *sp != '\0'; sp++) {
		if (*sp < '0' || *sp > '9' || (port = port * 10 + (uint32_t)(*sp - '0')) > 65535)
			return -8; /* EAI_SERVICE */
	}
	f[2] = h[2] != 0 ? h[2] : 1;
	f[3] = h[3] != 0 ? h[3] : f[2] == 2 ? 17 : 6;
	if (np == NULL || strcmp(np, "localhost") == 0) {
		f[1] = h[1] == 10 ? 10 : 2;
		if (np != NULL || (h[0] & 1) == 0) { /* not AI_PASSIVE: the loopback */
			a4[0] = 127;
			a4[3] = a6[15] = 1;
		}
		if (np != NULL && h[1] != 0 && h[1] != 2 && h[1] != 10)
			return -2; /* EAI_NONAME */
	} else if ((h[1] == 0 || h[1] == 2) && ipv4(np, a4)) {
		f[1] = 2;
	} else if ((h[1] == 0 || h[1] == 10) && ipv6(np, a6)) {
		f[1] = 10;
	} else {
		return -2;
	}
	if (max == 0)
		return 0;
	len = f[1] == 2 ? 16 : 28;
	memset(rec, 0, sizeof rec);
	memcpy(rec, f, sizeof f);
	memcpy(rec + 16, &len, 4);
	rec[24] = (unsigned char)f[1];
	rec[26] = (unsigned char)(port >> 8);
	rec[27] = (unsigned char)port;
	if (f[1] == 2)
		memcpy(rec + 28, a4, 4);
	else
		memcpy(rec + 32, a6, 16);
	memcpy((void *)(uintptr_t)out, rec, sizeof rec);
	return 1;
}

/* ---- signals ---- */

/*
 * The kernel calls a handler on a stack of its own, with the registers of the code it interrupted: some of the
 * bitcode's are in them, so what the thread's state has in memory is old, and the handler runs on another state.
 * Each thread has a place for its handlers, whose first bytes, the kernel's stack for them (sigaltstack), are
 * aligned to SIGNAL_STACK: start's on_signal finds struct signal_way from its stack pointer. A handler that another
 * signal interrupts is one deeper, with the next state and the next stack of the bitcode.
 */
#define GUARD 0x10000ull                /* a page that nothing may touch, 64 KiB at most */
#define STATE_SIZE 4096ull              /* the registers of the bitcode, 2112 bytes of them */
#define SIGNAL_STACK 0x40000ull         /* elfstandalone.lisp has it too, and STATE_SIZE */
#define SIGNAL_DEPTH 32ull
#define SIGNAL_STATES SIGNAL_STACK
#define SIGNAL_GUARD (SIGNAL_STATES + SIGNAL_DEPTH * STATE_SIZE)
#define SIGNAL_SIZE (SIGNAL_GUARD + GUARD + SIGNAL_DEPTH * SIGNAL_STACK)

struct signal_way {
	uint64_t depth, pc, tls;
	uint64_t sp; /* the outermost handler's; one deeper has SIGNAL_STACK less */
	unsigned char *states;
};

static struct {
	uint64_t fn;
	uint32_t info; /* it takes the kernel's three arguments */
} handlers[65];

static struct signal_way *main_way;

static void
on_signal(uint64_t s, uint64_t info, uint64_t context)
{
	uintptr_t fn = (uintptr_t)handlers[s].fn;

	if (handlers[s].info)
		((void (*)(int, void *, void *))fn)((int)s, (void *)(uintptr_t)info, (void *)(uintptr_t)context);
	else
		((void (*)(int))fn)((int)s);
}

/* this thread's handlers run at AT, SIGNAL_SIZE bytes of zeros at a multiple of SIGNAL_STACK */
static long long
signal_way(uint64_t at, uint64_t tls)
{
	struct signal_way *w = (struct signal_way *)(uintptr_t)at;
	struct {
		uint64_t sp;
		uint32_t flags, pad;
		uint64_t size;
	} stack = {at, 0, 0, SIGNAL_STACK};

	w->depth = 0;
	w->pc = (uint64_t)(uintptr_t)on_signal;
	w->tls = tls;
	w->sp = at + SIGNAL_SIZE;
	w->states = (unsigned char *)(uintptr_t)(at + SIGNAL_STATES);
	RAW(NR_MPROTECT, at + SIGNAL_GUARD, GUARD, 0, 0, 0);
	return RAW(NR_SIGALTSTACK, &stack, 0, 0, 0, 0);
}

/* SIZE zeroed bytes at a multiple of SIGNAL_STACK, or 0. They stay. */
static uint64_t
pages(uint64_t size)
{
	/* PROT_READ | PROT_WRITE; MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE */
	long long r = __xcc_sys(XCC_SYS_MMAP_EX, 0, (long long)(size + SIGNAL_STACK), 3, 0x4022, -1, 0);

	return r < 0 ? 0 : ((uint64_t)r + SIGNAL_STACK - 1) & ~(SIGNAL_STACK - 1);
}

/* the first thread's own: before the first handler is set, and before there is a second thread, which could set one */
static long long
first_way(void)
{
	uint64_t at;

	if (main_way != NULL)
		return 0;
	at = pages(SIGNAL_SIZE);
	if (at == 0)
		return -ENOMEM;
	main_way = (struct signal_way *)(uintptr_t)at;
	return signal_way(at, start()->r[252]);
}

/* sigaction-ex (signal, handler, flags, mask) -> the handler before; 0 is the default and 1 is none */
long long
__xcc_sys_53(int k, long long s, long long fn, long long flags, long long mask, long long a4, long long a5)
{
	struct {
		uint64_t fn, flags, restorer, mask;
	} act;
	uint64_t old;
	uint32_t was;
	long long r;

	if (s < 1 || s > 64 || s == 9)
		return -EINVAL;
	r = first_way();
	if (r < 0)
		return r;
	/* SA_ONSTACK and SA_RESTORER; on_signal ends with the kernel's sigreturn itself, and x86-64's takes no
	 * handler without the restorer that another would return to */
	act.flags = ((uint64_t)flags & 0xFFFFFFFF) | 0x0C000000;
	act.fn = (uint64_t)fn < 2 ? (uint64_t)fn : start()->on_signal;
	act.restorer = start()->on_signal;
	act.mask = (uint64_t)mask;
	old = handlers[s].fn;
	was = handlers[s].info;
	handlers[s].fn = (uint64_t)fn;
	handlers[s].info = (flags & 4) != 0;
	r = RAW(NR_RT_SIGACTION, s, &act, 0, 8, 0);
	if (r < 0) {
		handlers[s].fn = old;
		handlers[s].info = was;
		return r;
	}
	return (long long)old;
}

/* signal (signal, handler): SA_RESTART */
long long
__xcc_sys_22(int k, long long s, long long fn, long long a2, long long a3, long long a4, long long a5)
{
	return __xcc_sys_53(53, s, fn, 0x10000000, 0, 0, 0);
}

/* ---- threads ---- */

/* cas128 (address, u64 expected[2], low, high): 1 where the 16 bytes were EXPECTED and are the new ones now, else 0
 * and EXPECTED has them. One at a time in the whole program, as in every runtime of cbcaot. */
long long
__xcc_sys_80(int k, long long address, long long expected, long long low, long long high, long long a4, long long a5)
{
	static uint32_t taken;
	volatile uint64_t *at = (volatile uint64_t *)(uintptr_t)address;
	uint64_t *want = (uint64_t *)(uintptr_t)expected, had[2];
	int same;

	if ((address & 15) != 0)
		return -EINVAL;
	while (__atomic_exchange_n(&taken, 1, __ATOMIC_ACQUIRE) != 0)
		RAW(NR_SCHED_YIELD, 0, 0, 0, 0, 0);
	had[0] = at[0];
	had[1] = at[1];
	same = had[0] == want[0] && had[1] == want[1];
	if (same) {
		at[0] = (uint64_t)low;
		at[1] = (uint64_t)high;
	}
	__atomic_store_n(&taken, 0, __ATOMIC_RELEASE);
	if (!same) {
		want[0] = had[0];
		want[1] = had[1];
	}
	return same;
}

/* futex-wait (addr, expected, timeout, clock): CLOCK 0 waits for TIMEOUT, 1 and 2 until it, the time of
 * CLOCK_REALTIME and CLOCK_MONOTONIC */
long long
__xcc_sys_61(int k, long long addr, long long expected, long long timeout, long long clock, long long a4, long long a5)
{
	const long long *t = (const long long *)(uintptr_t)timeout;

	if (t != NULL && (t[0] < 0 || (uint64_t)t[1] >= 1000000000))
		return -EINVAL;
	if (t == NULL || clock == 0)
		return RAW(NR_FUTEX, addr, 128, expected, timeout, 0); /* FUTEX_WAIT_PRIVATE */
	if (clock != 1 && clock != 2)
		return -EINVAL;
	/* FUTEX_WAIT_BITSET_PRIVATE, CLOCK_REALTIME. Its bits are what the raw call gives as its sixth, and a wake
	 * of any bit wakes it. */
	return RAW(NR_FUTEX, addr, 9 | 128 | (clock == 1 ? 256 : 0), expected, timeout, 0);
}

#define STACK_SIZE (256ull << 20) /* the bitcode's stack, as every runtime of cbcaot gives: pages come when touched */
#define HOST_STACK (1ull << 20)   /* the frames of its blocks */

/* what XCC_SYS_SPAWN reads, in the new thread too: it stays as long as the thread runs */
struct spawn {
	uint64_t flags, host_sp;
	uint32_t *ktid;
	unsigned char *state;
	uint64_t sp, tls, pc, arg;
};

#define FIRST 1 /* the first thread's number: it has no record */
enum { RUNNING, DETACHED, JOINED, DONE };

/* a thread, at the top of its block; its address is its name. A block is used again and never goes. */
struct thread {
	struct spawn s;
	struct thread *next;
	uint32_t ktid;  /* the kernel's number, 0 once the thread no longer needs its stacks */
	uint32_t busy;  /* 0: the block is free, once ktid is 0 */
	uint32_t state; /* RUNNING, DETACHED, JOINED; DONE after the function of one that nobody has detached */
	uint64_t fn, arg, result;
	uint64_t signals, mask;
};

static struct thread *threads;
static _Thread_local struct thread *self;

static void
thread_main(struct thread *t)
{
	self = t;
	signal_way(t->signals, t->s.tls);
	RAW(NR_RT_SIGPROCMASK, 2, &t->mask, 0, 8, 0);
	t->result = ((uint64_t (*)(uint64_t))(uintptr_t)t->fn)(t->arg);
	/* nobody asks for a detached one's result: its block is free when the kernel clears ktid */
	if (__atomic_exchange_n(&t->state, DONE, __ATOMIC_ACQ_REL) == DETACHED)
		__atomic_store_n(&t->busy, 0, __ATOMIC_RELEASE);
	RAW(NR_EXIT, 0, 0, 0, 0, 0);
}

static struct thread *
thread_find(uint64_t name)
{
	struct thread *t = __atomic_load_n(&threads, __ATOMIC_ACQUIRE);

	while (t != NULL && P(t) != (long long)name)
		t = t->next;
	return t != NULL && __atomic_load_n(&t->busy, __ATOMIC_ACQUIRE) != 0 ? t : NULL;
}

/* a block with a thread's stacks and its thread-local objects, or NULL */
static struct thread *
thread_block(const struct start *st)
{
	uint64_t tls_room = (st->tls_size + 127) & ~63ull;
	struct thread *t;
	uint64_t at;

	for (t = __atomic_load_n(&threads, __ATOMIC_ACQUIRE); t != NULL; t = t->next) {
		uint32_t idle = 0;

		if (__atomic_load_n(&t->ktid, __ATOMIC_ACQUIRE) == 0 &&
		    __atomic_compare_exchange_n(&t->busy, &idle, 1, 0, __ATOMIC_ACQ_REL, __ATOMIC_RELAXED)) {
			/* another thread had it between the two, and the kernel has yet to clear its number */
			if (__atomic_load_n(&t->ktid, __ATOMIC_ACQUIRE) == 0)
				return t;
			__atomic_store_n(&t->busy, 0, __ATOMIC_RELEASE);
		}
	}
	at = pages(SIGNAL_SIZE + STACK_SIZE + HOST_STACK + tls_room + STATE_SIZE + sizeof(struct thread));
	if (at == 0)
		return NULL;
	/* nothing may touch the foot of a stack */
	RAW(NR_MPROTECT, at + SIGNAL_SIZE, GUARD, 0, 0, 0);
	RAW(NR_MPROTECT, at + SIGNAL_SIZE + STACK_SIZE, GUARD, 0, 0, 0);
	t = (struct thread *)(uintptr_t)(at + SIGNAL_SIZE + STACK_SIZE + HOST_STACK + tls_room + STATE_SIZE);
	t->busy = 1;
	t->signals = at;
	t->s.sp = at + SIGNAL_SIZE + STACK_SIZE;
	t->s.host_sp = t->s.sp + HOST_STACK;
	t->s.tls = t->s.host_sp;
	t->s.state = (unsigned char *)(uintptr_t)(t->s.tls + tls_room);
	t->next = __atomic_load_n(&threads, __ATOMIC_RELAXED);
	while (!__atomic_compare_exchange_n(&threads, &t->next, t, 0, __ATOMIC_RELEASE, __ATOMIC_RELAXED))
		;
	return t;
}

/* thread-create (fn, arg, detached): the thread */
long long
__xcc_sys_57(int k, long long fn, long long arg, long long detached, long long a3, long long a4, long long a5)
{
	const struct start *st = start();
	uint64_t all = ~0ull;
	struct thread *t;
	long long r;

	if (self == NULL && (r = first_way()) < 0)
		return r;
	t = thread_block(st);
	if (t == NULL)
		return -ENOMEM;
	memset(t->s.state, 0, STATE_SIZE);
	memset((void *)(uintptr_t)t->s.tls, 0, st->tls_size);
	memcpy((void *)(uintptr_t)t->s.tls, st->tls_init, st->tls_init_size);
	t->fn = (uint64_t)fn;
	t->arg = (uint64_t)arg;
	t->state = detached != 0 ? DETACHED : RUNNING;
	/* CLONE_VM, _FS, _FILES, _SIGHAND, _THREAD, _SYSVSEM, _PARENT_SETTID, _CHILD_CLEARTID */
	t->s.flags = 0x350F00;
	t->s.ktid = &t->ktid;
	t->s.pc = (uint64_t)(uintptr_t)thread_main;
	t->s.arg = (uint64_t)(uintptr_t)t;
	/* no handler runs in the new thread before it has a stack for them; 2 is SIG_SETMASK */
	RAW(NR_RT_SIGPROCMASK, 2, &all, &t->mask, 8, 0);
	r = __xcc_sys(XCC_SYS_SPAWN, P(&t->s), 0, 0, 0, 0, 0);
	RAW(NR_RT_SIGPROCMASK, 2, &t->mask, 0, 8, 0);
	if (r < 0) {
		__atomic_store_n(&t->busy, 0, __ATOMIC_RELEASE);
		return r;
	}
	return P(t);
}

/* thread-join (thread, u64 *result) */
long long
__xcc_sys_58(int k, long long name, long long result, long long a2, long long a3, long long a4, long long a5)
{
	struct thread *t = thread_find((uint64_t)name);
	uint32_t was, ktid;

	if (t == NULL) /* the first thread has no record, and ends with the program */
		return name == FIRST && self == NULL ? -EDEADLK : -ESRCH;
	if (t == self)
		return -EDEADLK;
	was = __atomic_load_n(&t->state, __ATOMIC_ACQUIRE);
	do {
		if (was == DETACHED || was == JOINED)
			return -EINVAL;
		if (was == DONE) /* its function has returned: the number below is all there is to wait for */
			break;
	} while (!__atomic_compare_exchange_n(&t->state, &was, JOINED, 0, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE));
	/* the kernel's wake is not of the private kind */
	while ((ktid = __atomic_load_n(&t->ktid, __ATOMIC_ACQUIRE)) != 0)
		RAW(NR_FUTEX, P(&t->ktid), 0, ktid, 0, 0);
	if (result != 0)
		memcpy((void *)(uintptr_t)result, &t->result, 8);
	__atomic_store_n(&t->busy, 0, __ATOMIC_RELEASE);
	return 0;
}

/* thread-detach (thread) */
long long
__xcc_sys_59(int k, long long name, long long a1, long long a2, long long a3, long long a4, long long a5)
{
	struct thread *t = thread_find((uint64_t)name);
	uint32_t was;

	if (t == NULL)
		return -ESRCH;
	was = __atomic_load_n(&t->state, __ATOMIC_ACQUIRE);
	do {
		if (was == DETACHED || was == JOINED)
			return -EINVAL;
	} while (!__atomic_compare_exchange_n(&t->state, &was, DETACHED, 0, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE));
	if (was == DONE)
		__atomic_store_n(&t->busy, 0, __ATOMIC_RELEASE);
	return 0;
}

/* thread-self: 1 is the first */
long long
__xcc_sys_60(int k, long long a0, long long a1, long long a2, long long a3, long long a4, long long a5)
{
	return self != NULL ? P(self) : FIRST;
}

static struct signal_way *
thread_way(void)
{
	return self != NULL ? (struct signal_way *)(uintptr_t)self->signals : main_way;
}

uint32_t __xcc_signal_depth(void);
_Noreturn void __xcc_signal_leave(const long *env, int val, int has_mask, uint64_t mask, uint32_t target_depth);

uint32_t
__xcc_signal_depth(void)
{
	struct signal_way *w = thread_way();

	return w != NULL ? (uint32_t)w->depth : 0;
}

/* Leave one or more nested signal handlers via siglongjmp: restore the target
 * state's bitcode registers, lower signal_way.depth while signals are blocked,
 * and hand off to __cbc_sys_leave to switch host SP off sigaltstack before
 * unmasking. */
_Noreturn void
__xcc_signal_leave(const long *env, int val, int has_mask, uint64_t mask, uint32_t target_depth)
{
	struct signal_way *w = thread_way();
	unsigned char *dst;
	uint64_t *r;
	uint64_t all = ~0ull, cur = 0;

	if (target_depth == 0)
		dst = self != NULL ? self->s.state : (unsigned char *)&start()->r[0];
	else
		dst = w->states + (uint64_t)(target_depth - 1) * STATE_SIZE;
	r = (uint64_t *)dst;
	r[0] = (uint64_t)(uint32_t)val;
	r[255] = (uint64_t)env[0];
	memcpy(&r[244], &env[2], 8 * sizeof(uint64_t));
	r[256] = (uint64_t)env[1]; /* pc */
	dst[0x810] = 0;            /* exc */
	RAW(NR_RT_SIGPROCMASK, 2, &all, &cur, 8, 0);
	w->depth = target_depth;
	__xcc_sys(XCC_SYS_LEAVE, P(dst), (long long)(has_mask ? mask : cur), target_depth > 0 ? 1 : 0, 0, 0, 0);
	for (;;)
		;
}
