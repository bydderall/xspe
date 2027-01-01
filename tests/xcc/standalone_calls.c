/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * The calls that the library of a program without a C runtime makes itself
 * (src/os/linux/libc/calls.c): threads, signals, processes, folders. Each line
 * that it prints but the last is a fault. Argument 1 is a folder of its own;
 * with argument 2 it is the program that the first one runs.
 */
#include <dirent.h>
#include <errno.h>
#include <limits.h>
#include <poll.h>
#include <pthread.h>
#include <sched.h>
#include <setjmp.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/resource.h>
#include <sys/wait.h>
#include <unistd.h>
#include <xcc/sys.h>

#define THREADS 64
#define CHECK(c) \
	do { \
		if (!(c)) \
			wrong(__LINE__, #c); \
	} while (0)

static __thread int apart = 1234;
static __thread char zeros[300];
static int counted, faults;
static volatile sig_atomic_t seen, depth, deepest;
static __thread volatile int mine;
static __thread sigjmp_buf jmp_env, inner_env;
static __thread volatile int jmp_hits, inner_ret;

static void
wrong(int line, const char *what)
{
	__atomic_fetch_add(&faults, 1, __ATOMIC_RELAXED);
	printf("line %d: not so: %s (errno %d)\n", line, what, errno);
}

/* ---- threads ---- */

static int
deep(int n)
{
	char room[1000];

	memset(room, n, sizeof room);
	return n == 0 ? 0 : deep(n - 1) + (room[n % 1000] == (char)n);
}

static void *
count(void *arg)
{
	long long i, n = (intptr_t)arg, fresh = apart == 1234;

	for (i = 0; i < (long long)sizeof zeros; i++)
		fresh += zeros[i];
	apart = (int)n;
	memset(zeros, 1, sizeof zeros);
	for (i = 0; i < 1000; i++)
		__atomic_fetch_add(&counted, 1, __ATOMIC_RELAXED);
	return (void *)(intptr_t)(apart == n && fresh == 1 && deep(2000) == 2000 ? n : -1);
}

static void
threads(void)
{
	pthread_t t[THREADS];
	pthread_attr_t detached;
	int round, i, right = 0;
	void *r;

	for (round = 0; round < 3; round++) {
		for (i = 0; i < THREADS; i++)
			if (pthread_create(&t[i], NULL, count, (void *)(intptr_t)(i + 1)) != 0)
				wrong(__LINE__, "pthread_create");
		for (i = 0; i < THREADS; i++)
			right += pthread_join(t[i], &r) == 0 && (intptr_t)r == i + 1;
	}
	CHECK(right == 3 * THREADS && counted == right * 1000);
	CHECK(pthread_join(pthread_self(), NULL) == EDEADLK);
	pthread_attr_init(&detached);
	pthread_attr_setdetachstate(&detached, PTHREAD_CREATE_DETACHED);
	for (i = 0; i < THREADS; i++) {
		CHECK(pthread_create(&t[0], i % 2 ? &detached : NULL, count, (void *)1) == 0);
		if (i % 2 == 0)
			CHECK(pthread_detach(t[0]) == 0);
	}
	while (__atomic_load_n(&counted, __ATOMIC_ACQUIRE) != 4 * THREADS * 1000)
		sched_yield();
}

/* ---- signals ---- */

static void
note(int s)
{
	int i, sum = 0;

	depth++;
	if (depth > deepest)
		deepest = depth;
	for (i = 0; i < 100; i++)
		sum += i * s;
	if (s == SIGUSR1)
		raise(SIGUSR2); /* a handler in a handler */
	seen = seen * 100 + s + (sum != 4950 * s);
	mine += s;
	depth--;
}

static void
note_info(int s, siginfo_t *info, void *context)
{
	seen = s * 1000 + (info->si_signo == s) * 10 + (context != NULL);
}

/* gettid and tkill, by x86-64's numbers as every raw call: a signal for one thread, which may be another */
static int
number(void)
{
	return (int)__xcc_sys(XCC_SYS_SYSCALL, 186, 0, 0, 0, 0, 0);
}

struct shot {
	int thread, signal;
};

static void *
shoot(void *arg)
{
	struct shot *s = arg;

	return (void *)(intptr_t)__xcc_sys(XCC_SYS_SYSCALL, 200, s->thread, s->signal, 0, 0, 0);
}

static void
signals(void)
{
	struct sigaction a, was;
	pthread_t t;
	void *r;
	struct shot alarm = {number(), SIGALRM};
	double x = 1.0;
	long i;

	CHECK(signal(SIGUSR1, note) == SIG_DFL);
	CHECK(signal(SIGUSR2, note) == SIG_DFL);
	CHECK(signal(SIGUSR2, note) == note);
	CHECK(raise(SIGUSR1) == 0);
	CHECK(seen == SIGUSR2 * 100 + SIGUSR1 && deepest == 2);
	memset(&a, 0, sizeof a);
	a.sa_sigaction = note_info;
	a.sa_flags = SA_SIGINFO | SA_RESETHAND;
	CHECK(sigaction(SIGUSR2, &a, &was) == 0 && was.sa_handler == note);
	CHECK(raise(SIGUSR2) == 0);
	CHECK(seen == SIGUSR2 * 1000 + 11);
	CHECK(signal(SIGKILL, note) == SIG_ERR && errno == EINVAL);
	CHECK(signal(SIGPIPE, SIG_IGN) == SIG_DFL && raise(SIGPIPE) == 0);

	/* one from another thread in the middle of arithmetic, whose values are in registers */
	CHECK(signal(SIGALRM, note) == SIG_DFL);
	mine = 0;
	CHECK(pthread_create(&t, NULL, shoot, &alarm) == 0);
	for (i = 0; mine == 0 || i < 1000000; i++)
		x = x * 0.5 + 1.0;
	CHECK(x > 1.99 && x <= 2.0 && mine == SIGALRM);
	CHECK(pthread_join(t, &r) == 0 && r == NULL);
}

static void *
waits_for_signal(void *arg)
{
	mine = 0;
	__atomic_store_n((int *)arg, number(), __ATOMIC_RELEASE);
	while (mine == 0)
		sched_yield();
	return (void *)(intptr_t)mine;
}

static void
signals_to_threads(void)
{
	struct shot alarm[8];
	pthread_t t[8];
	int i, round, right = 0;
	void *r;

	for (round = 0; round < 10; round++) {
		for (i = 0; i < 8; i++) {
			alarm[i].thread = 0;
			alarm[i].signal = SIGALRM;
			CHECK(pthread_create(&t[i], NULL, waits_for_signal, &alarm[i].thread) == 0);
		}
		for (i = 7; i >= 0; i--) {
			while (__atomic_load_n(&alarm[i].thread, __ATOMIC_ACQUIRE) == 0)
				sched_yield();
			CHECK(shoot(&alarm[i]) == NULL);
			right += pthread_join(t[i], &r) == 0 && (intptr_t)r == SIGALRM;
		}
	}
	CHECK(right == 80);
}

static void
jmp_out(int s)
{
	jmp_hits++;
	siglongjmp(jmp_env, s);
}

static void
jmp_inner_out(int s)
{
	siglongjmp(inner_env, s + 100);
}

static void
jmp_outer(int s)
{
	int r = sigsetjmp(inner_env, 1);

	if (r == 0) {
		__xcc_sys(XCC_SYS_SYSCALL, 200, number(), SIGUSR2, 0, 0, 0);
		inner_ret = -1;
	} else {
		inner_ret = r;
	}
	(void)s;
}

static void
jmp_normal(int s)
{
	mine += s;
}

static int
run_siglongjmp_loop(int n)
{
	volatile int i, ok = 1;
	volatile long keep = 0x12345678L;
	sigset_t mask, cur;

	jmp_hits = 0;
	for (i = 0; i < n; i++) {
		int r = sigsetjmp(jmp_env, 1);

		if (r == 0) {
			/* Deliver to this exact thread (works in both main and pthreads). */
			__xcc_sys(XCC_SYS_SYSCALL, 200, number(), SIGUSR1, 0, 0, 0);
			ok = 0;
		} else if (r != SIGUSR1) {
			ok = 0;
		}
	}
	if (jmp_hits != n || keep != 0x12345678L)
		ok = 0;
	/* SIGUSR1 must be unblocked again after the last siglongjmp. */
	sigemptyset(&cur);
	if (sigprocmask(SIG_SETMASK, NULL, &cur) != 0 || sigismember(&cur, SIGUSR1) != 0)
		ok = 0;
	/* A normal returning signal after siglongjmp must not clobber our restored state. */
	mine = 0;
	__xcc_sys(XCC_SYS_SYSCALL, 200, number(), SIGUSR2, 0, 0, 0);
	if (mine != SIGUSR2 || keep != 0x12345678L)
		ok = 0;
	/* savesigs == 0 must leave the signal mask untouched; val == 0 must return 1. */
	sigemptyset(&mask);
	sigaddset(&mask, SIGUSR1);
	if (sigsetjmp(jmp_env, 0) == 0) {
		sigprocmask(SIG_BLOCK, &mask, NULL);
		siglongjmp(jmp_env, 0);
	}
	sigemptyset(&cur);
	if (sigprocmask(SIG_SETMASK, NULL, &cur) != 0 || sigismember(&cur, SIGUSR1) != 1)
		ok = 0;
	sigprocmask(SIG_UNBLOCK, &mask, NULL);
	return ok;
}

static void *
siglongjmp_thread(void *arg)
{
	(void)arg;
	return (void *)(intptr_t)run_siglongjmp_loop(64);
}

static void
signal_longjmp(void)
{
	struct sigaction a;
	pthread_t t;
	void *r = NULL;

	/* Explicitly omit SA_NODEFER so the kernel blocks SIGUSR1 on handler entry. */
	memset(&a, 0, sizeof a);
	a.sa_handler = jmp_out;
	CHECK(sigaction(SIGUSR1, &a, NULL) == 0);
	a.sa_handler = jmp_normal;
	CHECK(sigaction(SIGUSR2, &a, NULL) == 0);

	/* >32 (and >sigaltstack/sigframe) jumps on main thread, plus a normal returning signal. */
	CHECK(run_siglongjmp_loop(300) == 1);

	/* >32 jumps on a spawned pthread as well. */
	CHECK(pthread_create(&t, NULL, siglongjmp_thread, NULL) == 0);
	CHECK(pthread_join(t, &r) == 0 && (intptr_t)r == 1);

	/* Nested sigsetjmp inside an outer signal handler (depth 2 -> 1 -> normal rt_sigreturn -> 0). */
	memset(&a, 0, sizeof a);
	a.sa_handler = jmp_outer;
	CHECK(sigaction(SIGUSR1, &a, NULL) == 0);
	a.sa_handler = jmp_inner_out;
	CHECK(sigaction(SIGUSR2, &a, NULL) == 0);
	inner_ret = 0;
	CHECK(raise(SIGUSR1) == 0 && inner_ret == SIGUSR2 + 100);
	/* Verify depth returned cleanly to 0 by repeating >32 nested outer+inner jumps. */
	{
		int i, ok = 1;

		for (i = 0; i < 40; i++) {
			inner_ret = 0;
			if (raise(SIGUSR1) != 0 || inner_ret != SIGUSR2 + 100)
				ok = 0;
		}
		CHECK(ok == 1);
	}
}

/* ---- files and processes ---- */

static void
folder(const char *path)
{
	static char names[40][32];
	char file[PATH_MAX];
	struct dirent *e;
	DIR *d;
	int i, n = 0, right = 1;

	for (i = 0; i < 40; i++) {
		FILE *f;

		snprintf(file, sizeof file, "%s/a-file-of-some-length-%02d", path, i);
		f = fopen(file, "w");
		CHECK(f != NULL && fclose(f) == 0);
	}
	d = opendir(path);
	CHECK(d != NULL);
	while (d != NULL && (e = readdir(d)) != NULL) {
		if (e->d_name[0] == '.')
			continue;
		if (n < 40)
			snprintf(names[n++], sizeof names[0], "%s", e->d_name);
		right &= e->d_ino != 0;
	}
	closedir(d);
	qsort(names, (size_t)n, sizeof names[0], (int (*)(const void *, const void *))strcmp);
	for (i = 0; i < n; i++) {
		snprintf(file, sizeof file, "a-file-of-some-length-%02d", i);
		right &= strcmp(names[i], file) == 0;
		snprintf(file, sizeof file, "%s/%s", path, names[i]);
		right &= unlink(file) == 0;
	}
	CHECK(n == 40 && right);
	snprintf(file, sizeof file, "%s/none", path);
	errno = 0;
	CHECK(opendir(file) == NULL && errno == ENOENT);
	CHECK(opendir("/proc/self/stat") == NULL && errno == ENOTDIR);
	CHECK(pathconf(path, _PC_NAME_MAX) == 255);
	CHECK(pathconf(path, _PC_PATH_MAX) == 4096);
	CHECK(pathconf(file, _PC_NAME_MAX) == -1 && errno == ENOENT);
}

static void
processes(const char *self, const char *path)
{
	struct rlimit l, m;
	char *args[] = {(char *)self, (char *)path, "end", NULL};
	int status = 0;
	pid_t pid;

	CHECK(sysconf(_SC_NPROCESSORS_ONLN) == (long)__xcc_sys(XCC_SYS_CPUS, 0, 0, 0, 0, 0, 0));
	CHECK(sysconf(_SC_PAGESIZE) == (long)__xcc_sys(XCC_SYS_PAGESIZE, 0, 0, 0, 0, 0, 0));
	CHECK(getrlimit(RLIMIT_NOFILE, &l) == 0 && l.rlim_cur > 0);
	m = l;
	m.rlim_cur = 37;
	CHECK(setrlimit(RLIMIT_NOFILE, &m) == 0 && getrlimit(RLIMIT_NOFILE, &m) == 0 && m.rlim_cur == 37);
	CHECK(setrlimit(RLIMIT_NOFILE, &l) == 0);
	fflush(stdout);
	pid = fork();
	if (pid == 0) {
		execv(self, args);
		_exit(99);
	}
	CHECK(pid > 0 && waitpid(pid, &status, 0) == pid);
	CHECK(WIFEXITED(status) && WEXITSTATUS(status) == 41); /* ends() */
	fflush(stdout);
	pid = fork();
	if (pid == 0) {
		signal(SIGTERM, SIG_DFL);
		raise(SIGTERM);
		_exit(98);
	}
	CHECK(pid > 0 && waitpid(pid, &status, 0) == pid);
	CHECK(WIFSIGNALED(status) && WTERMSIG(status) == SIGTERM);
	CHECK(waitpid(-1, &status, WNOHANG) == -1 && errno == ECHILD);
	CHECK(execv("/none/such", args) == -1 && errno == ENOENT);
}

static void
ends(int s)
{
	exit(s == SIGTERM ? 41 : 42);
}

int
main(int argc, char **argv)
{
	_Alignas(16) static uint64_t pair[2] = {1, 2};
	uint64_t want[2] = {1, 3};
	pthread_t t;

	if (argc == 3) {
		const char *e = getenv("STANDALONE_CALLS");
		struct shot end = {number(), SIGTERM};

		if (e == NULL || strcmp(e, "this environment") != 0 || strcmp(argv[2], "end") != 0)
			return 43;
		signal(SIGTERM, ends);
		pthread_create(&t, NULL, shoot, &end);
		for (;;)
			pause();
	}
	if (argc != 2)
		return 2;
	setvbuf(stdout, NULL, _IOLBF, 0); /* what was printed before a hang */
	CHECK(__xcc_sys(XCC_SYS_CAS128, (long long)(uintptr_t)pair, (long long)(uintptr_t)want, 5, 6, 0, 0) == 0);
	CHECK(want[0] == 1 && want[1] == 2 && pair[1] == 2);
	CHECK(__xcc_sys(XCC_SYS_CAS128, (long long)(uintptr_t)pair, (long long)(uintptr_t)want, 5, 6, 0, 0) == 1);
	CHECK(pair[0] == 5 && pair[1] == 6);
	{
		int pfd[2];
		char b = 'z';
		struct pollfd pf;

		CHECK(pipe(pfd) == 0);
		pf.fd = pfd[0];
		pf.events = POLLIN;
		pf.revents = 0;
		CHECK(poll(&pf, 1, 0) == 0);
		CHECK(write(pfd[1], &b, 1) == 1);
		CHECK(poll(&pf, 1, 100) == 1 && (pf.revents & POLLIN) != 0);
		CHECK(read(pfd[0], &b, 1) == 1 && b == 'z');
		close(pfd[0]);
		close(pfd[1]);
		CHECK(alarm(10) == 0);
		CHECK(alarm(0) >= 1);
	}
	signals();
	signal_longjmp();
	threads();
	signals_to_threads();
	folder(argv[1]);
	processes(argv[0], argv[1]);
	if (faults == 0)
		printf("standalone_calls ok\n");
	return faults != 0;
}
