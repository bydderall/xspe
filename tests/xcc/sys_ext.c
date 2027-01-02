/* SPDX-License-Identifier: GPL-3.0-or-later */
/* End-to-end xcc -o test for portable sys 33..56 and tools/xcc/libc B1, B2, B4, B5:
 *   B1: mkdtemp, mkdir, pwrite, pread, fstat, lstat, ftruncate, fcntl, access, pathconf,
 *       utimensat, futimens (explicit times), fsync, fdatasync, readlink, nftw, rmdir
 *   B2: mmap, mprotect, mincore, munmap, memfd_create (file-backed mmap)
 *   B4: nanosleep, sigprocmask (SIG_BLOCK / SIG_UNBLOCK), sigaction (SA_SIGINFO)
 *   B5: ioctl (FIONREAD on pipe), syscall (SYS_gettid), sysconf (_SC_PAGESIZE), getuid,
 *       flock (two openers of one file), fchmod, gethostname, uname, fnmatch, glob, symlink, chdir
 *   B6: exec of this program with more than 256 arguments, one longer than a page
 *   B8: what the raw X11 window asks for: shared memory of System V, a descriptor sent over a socket */
#include <errno.h>
#include <fcntl.h>
#include <fnmatch.h>
#include <ftw.h>
#include <glob.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef __FreeBSD__
#include <sched.h>
#include <sys/procctl.h>
#include <sys/resource.h>
#include <sys/thr.h>
#else
#include <sys/auxv.h>
#include <sys/syscall.h>
#include <sys/sysmacros.h>
#endif
#include <sys/file.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <sys/shm.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/uio.h>
#include <sys/un.h>
#include <sys/utsname.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

#ifndef SIG_BLOCK
#define SIG_BLOCK 0
#define SIG_UNBLOCK 1
#define SIG_SETMASK 2
int sigprocmask(int how, const sigset_t *restrict set, sigset_t *restrict oldset);
#endif

static volatile sig_atomic_t got_usr1;
static volatile sig_atomic_t got_usr2;
static volatile sig_atomic_t got_si_signo;
static int nftw_files, nftw_dirs;

/* [POSIX] fnmatch: what each pattern says of a name */
static const struct {
	const char *pat, *name;
	int flags, want;
} patterns[] = {
	{"*.c", "a.c", 0, 0}, {"*.c", "a.h", 0, FNM_NOMATCH}, {"*", "", 0, 0}, {"", "a", 0, FNM_NOMATCH},
	{"a?c", "abc", 0, 0}, {"a?c", "ac", 0, FNM_NOMATCH}, {"*ab*ab", "abxabab", 0, 0}, {"*ab*ab", "abxaba", 0, FNM_NOMATCH},
	{"[a-c]x", "bx", 0, 0}, {"[!a-c]x", "bx", 0, FNM_NOMATCH}, {"[]x]", "]", 0, 0}, {"[a-]", "-", 0, 0},
	{"[[:digit:]_]*", "7z", 0, 0}, {"[[:digit:]_]*", "z7", 0, FNM_NOMATCH}, {"[ab", "[ab", 0, 0},
	{"\\*", "*", 0, 0}, {"\\*", "x", 0, FNM_NOMATCH}, {"\\*", "\\x", FNM_NOESCAPE, 0},
	{"*", "a/b", 0, 0}, {"*", "a/b", FNM_PATHNAME, FNM_NOMATCH}, {"*/b", "a/b", FNM_PATHNAME, 0},
	{"a[/]b", "a/b", FNM_PATHNAME, FNM_NOMATCH}, {"*", ".a", FNM_PERIOD, FNM_NOMATCH}, {".*", ".a", FNM_PERIOD, 0},
	{"*", ".a", 0, 0}, {"x/*", "x/.a", FNM_PATHNAME | FNM_PERIOD, FNM_NOMATCH},
};

static void
on_usr1(int s)
{
	got_usr1 = s;
}

static void
on_usr2_info(int s, siginfo_t *info, void *uctx)
{
	(void)uctx;
	got_usr2 = s;
	got_si_signo = info != NULL ? info->si_signo : 0;
}

static int
rm_cb(const char *path, const struct stat *sb, int tf, struct FTW *info)
{
	(void)sb;
	(void)info;
	if (tf == FTW_DP || tf == FTW_D) {
		nftw_dirs++;
		return rmdir(path);
	}
	nftw_files++;
	return unlink(path);
}

static int
fail(int code, const char *msg)
{
	fprintf(stderr, "sys_ext fail %d: %s (errno=%d %s)\n", code, msg, errno, strerror(errno));
	return code;
}

#define MANY 1000
static char longarg[5000];

int
main(int argc, char **argv)
{
	char tmpl[512], sub[512], fpath[512], buf[64];
	struct stat st;
	struct timespec ts[2], t0, t1, rq;
	int fd, dupfd, pfd[2], avail = 0;
	ssize_t n;
	long pg;
	void *p;
	unsigned char vec[4];
	struct sigaction sa;
	sigset_t set, oldset;

	if (argc == MANY) /* the one that the exec below starts */
		return strlen(argv[1]) == sizeof longarg - 1 && !strcmp(argv[MANY - 1], "last") && argv[MANY] == NULL ? 42 : 1;
	if (argc != 2)
		return fail(1, "need work dir arg");
	{
		static char *many[MANY + 1];
		int st = 0;
		pid_t pid;

		memset(longarg, 'x', sizeof longarg - 1);
		for (int i = 0; i < MANY; i++)
			many[i] = "a";
		many[0] = argv[0];
		many[1] = longarg;
		many[MANY - 1] = "last";
		pid = fork();
		if (pid == 0) {
			execv(argv[0], many);
			_exit(errno == E2BIG ? 7 : 1);
		}
		if (pid < 0 || waitpid(pid, &st, 0) != pid || !WIFEXITED(st))
			return fail(89, "the program with many arguments");
		if (WEXITSTATUS(st) != 42)
			return fail(90, WEXITSTATUS(st) == 7 ? "exec refuses many arguments (E2BIG)" : "exec's many arguments");
	}

	/* ---- B1: filesystem & descriptor ops ---- */
	snprintf(tmpl, sizeof tmpl, "%s/ext-XXXXXX", argv[1]);
	if (mkdtemp(tmpl) == NULL)
		return fail(2, "mkdtemp");
	snprintf(sub, sizeof sub, "%s/sub", tmpl);
	if (mkdir(sub, 0755) != 0)
		return fail(3, "mkdir");
	if (access(sub, F_OK | R_OK | W_OK) != 0)
		return fail(4, "access dir");
	if (pathconf(sub, _PC_NAME_MAX) <= 0 || pathconf(sub, _PC_PATH_MAX) <= 0)
		return fail(5, "pathconf");

	snprintf(fpath, sizeof fpath, "%s/data.bin", sub);
	fd = open(fpath, O_RDWR | O_CREAT | O_TRUNC, 0644);
	if (fd < 0)
		return fail(6, "open");
	if (pwrite(fd, "0123456789abcdef", 16, 0) != 16)
		return fail(7, "pwrite 0");
	if (pwrite(fd, "XYZW", 4, 4) != 4)
		return fail(8, "pwrite 4");
	memset(buf, 0, sizeof buf);
	if (pread(fd, buf, 8, 2) != 8 || memcmp(buf, "23XYZW89", 8) != 0)
		return fail(9, "pread 2");
	if (ftruncate(fd, 10) != 0)
		return fail(10, "ftruncate");
	if (fsync(fd) != 0 || fdatasync(fd) != 0)
		return fail(11, "fsync/fdatasync");
	if (fstat(fd, &st) != 0 || !S_ISREG(st.st_mode) || st.st_size != 10)
		return fail(12, "fstat");
	if (lstat(fpath, &st) != 0 || !S_ISREG(st.st_mode) || st.st_size != 10)
		return fail(13, "lstat");

	/* fcntl */
	if (fcntl(fd, F_SETFD, FD_CLOEXEC) != 0 || (fcntl(fd, F_GETFD) & FD_CLOEXEC) == 0)
		return fail(14, "fcntl GETFD/SETFD");
	if (fcntl(fd, F_SETFL, O_APPEND) != 0 || (fcntl(fd, F_GETFL) & O_APPEND) == 0)
		return fail(15, "fcntl GETFL/SETFL");
	dupfd = fcntl(fd, F_DUPFD_CLOEXEC, 0);
	if (dupfd < 0 || (fcntl(dupfd, F_GETFD) & FD_CLOEXEC) == 0)
		return fail(16, "fcntl F_DUPFD_CLOEXEC");
	close(dupfd);

	/* explicit timestamps via futimens + utimensat */
	ts[0].tv_sec = 1700000001;
	ts[0].tv_nsec = 123000;
	ts[1].tv_sec = 1700000002;
	ts[1].tv_nsec = 456000;
	if (futimens(fd, ts) != 0)
		return fail(17, "futimens explicit");
	if (fstat(fd, &st) != 0 || st.st_mtime != 1700000002)
		return fail(18, "fstat after futimens");
	ts[1].tv_sec = 1700000010;
	ts[1].tv_nsec = 0;
	if (utimensat(AT_FDCWD, fpath, ts, 0) != 0)
		return fail(19, "utimensat");
	if (stat(fpath, &st) != 0 || st.st_mtime != 1700000010)
		return fail(20, "stat after utimensat");
	close(fd);

	/* readlink on regular file fails with EINVAL */
	errno = 0;
	n = readlink(fpath, buf, sizeof buf);
	if (n != -1 || errno != EINVAL)
		return fail(21, "readlink on regular file");

	/* nftw post-order removal of entire tree */
	if (nftw(tmpl, rm_cb, 16, FTW_DEPTH | FTW_PHYS) != 0)
		return fail(22, "nftw");
	if (nftw_files != 1 || nftw_dirs != 2)
		return fail(23, "nftw counts");
	if (access(tmpl, F_OK) == 0)
		return fail(24, "nftw left root");

	/* ---- B2: mmap / mprotect / mincore / munmap / memfd_create ---- */
	pg = sysconf(_SC_PAGESIZE);
	if (pg < 4096)
		return fail(25, "sysconf pagesize");
	p = mmap(NULL, (size_t)pg * 2, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
	if (p == MAP_FAILED)
		return fail(26, "mmap anon");
	((unsigned char *)p)[0] = 0x5A;
	((unsigned char *)p)[(size_t)pg] = 0xA5;
	memset(vec, 0, sizeof vec);
	if (mincore(p, (size_t)pg * 2, vec) != 0 || (vec[0] & 1) == 0 || (vec[1] & 1) == 0)
		return fail(27, "mincore");
	if (mprotect(p, (size_t)pg, PROT_READ) != 0)
		return fail(28, "mprotect ro");
	if (((const unsigned char *)p)[0] != 0x5A)
		return fail(29, "read after mprotect ro");
	if (mprotect(p, (size_t)pg, PROT_READ | PROT_WRITE) != 0)
		return fail(30, "mprotect rw");
	((unsigned char *)p)[0] = 0x77;
	if (munmap(p, (size_t)pg * 2) != 0)
		return fail(31, "munmap anon");

	fd = memfd_create("xcc-test", MFD_CLOEXEC);
	if (fd < 0)
		return fail(32, "memfd_create");
	if (ftruncate(fd, pg) != 0 || pwrite(fd, "memfd-ok", 8, 0) != 8)
		return fail(33, "memfd pwrite");
	p = mmap(NULL, (size_t)pg, PROT_READ, MAP_SHARED, fd, 0);
	if (p == MAP_FAILED || memcmp(p, "memfd-ok", 8) != 0)
		return fail(34, "memfd mmap");
	if (munmap(p, (size_t)pg) != 0 || close(fd) != 0)
		return fail(35, "memfd cleanup");
#ifdef __linux__
	/* a POSIX shared memory object: made once, opened again by its name, gone with it */
	{
		char name[48];
		int again;

		snprintf(name, sizeof name, "/xcc-sys-ext-%ld", (long)getpid());
		fd = shm_open(name, O_RDWR | O_CREAT | O_EXCL, 0600);
		if (fd < 0 || ftruncate(fd, pg) != 0 || pwrite(fd, "shm-ok", 6, 0) != 6)
			return fail(75, "shm_open");
		if (shm_open(name, O_RDWR | O_CREAT | O_EXCL, 0600) != -1 || errno != EEXIST)
			return fail(76, "shm_open of a name that is taken");
		again = shm_open(name, O_RDONLY, 0);
		p = again < 0 ? MAP_FAILED : mmap(NULL, (size_t)pg, PROT_READ, MAP_SHARED, again, 0);
		if (p == MAP_FAILED || memcmp(p, "shm-ok", 6) != 0)
			return fail(77, "shm_open by name");
		if (munmap(p, (size_t)pg) != 0 || close(again) != 0 || close(fd) != 0 || shm_unlink(name) != 0)
			return fail(78, "shm cleanup");
		if (shm_open(name, O_RDONLY, 0) != -1 || errno != ENOENT)
			return fail(79, "shm_unlink");
		if (shm_open("/a/b", O_RDONLY, 0) != -1 || errno != EINVAL)
			return fail(80, "shm_open of a name with two parts");
	}
#endif

	/* ---- B4: nanosleep, sigprocmask, sigaction(SA_SIGINFO) ---- */
	if (clock_gettime(CLOCK_MONOTONIC, &t0) != 0)
		return fail(36, "clock t0");
	rq.tv_sec = 0;
	rq.tv_nsec = 2000000; /* 2 ms */
	if (nanosleep(&rq, NULL) != 0)
		return fail(37, "nanosleep");
	if (clock_gettime(CLOCK_MONOTONIC, &t1) != 0)
		return fail(38, "clock t1");
	if (((int64_t)(t1.tv_sec - t0.tv_sec) * 1000000000LL + (t1.tv_nsec - t0.tv_nsec)) < 1000000LL)
		return fail(39, "nanosleep duration");

	memset(&sa, 0, sizeof sa);
	sa.sa_handler = on_usr1;
	sigemptyset(&sa.sa_mask);
	if (sigaction(SIGUSR1, &sa, NULL) != 0)
		return fail(40, "sigaction usr1");
	sigemptyset(&set);
	sigaddset(&set, SIGUSR1);
	if (sigprocmask(SIG_BLOCK, &set, &oldset) != 0)
		return fail(41, "sigprocmask block");
	raise(SIGUSR1);
	if (got_usr1 != 0)
		return fail(42, "signal delivered while blocked");
	if (sigprocmask(SIG_UNBLOCK, &set, NULL) != 0)
		return fail(43, "sigprocmask unblock");
	if (got_usr1 != SIGUSR1)
		return fail(44, "signal not delivered on unblock");

	memset(&sa, 0, sizeof sa);
	sa.sa_sigaction = on_usr2_info;
	sa.sa_flags = SA_SIGINFO;
	sigemptyset(&sa.sa_mask);
	if (sigaction(SIGUSR2, &sa, NULL) != 0)
		return fail(45, "sigaction SA_SIGINFO");
	{
		/* the layout the runtime fills (tools/ctil/resolute/unix/unix.c, cbc_on_siginfo) */
		static siginfo_t si;
		if (sizeof si != 128 || (char *)&si.si_code - (char *)&si != 8 || (char *)&si.si_addr - (char *)&si != 16)
			return fail(45, "siginfo_t layout");
	}
	raise(SIGUSR2);
	if (got_usr2 != SIGUSR2 || got_si_signo != SIGUSR2)
		return fail(46, "SA_SIGINFO handler");

	/* ---- B5: ioctl + syscall ---- */
	if (pipe(pfd) != 0)
		return fail(47, "pipe");
	if (write(pfd[1], "hello", 5) != 5)
		return fail(48, "pipe write");
	if (ioctl(pfd[0], FIONREAD, &avail) != 0 || avail != 5)
		return fail(49, "ioctl FIONREAD");
	close(pfd[0]);
	close(pfd[1]);

#ifdef __FreeBSD__
	long tid;
	struct rusage usage;
	cpu_set_t cpus;
	int sig = 0;
	if (procctl(P_PID, 0, PROC_PDEATHSIG_CTL, NULL) != -1 || errno != EFAULT ||
	    procctl(P_PID, 1, PROC_PDEATHSIG_CTL, &sig) != -1 || errno != EINVAL)
		return fail(92, "procctl invalid arguments");
	if (sched_getaffinity(0, sizeof cpus, &cpus) != 0)
		return fail(93, "sched_getaffinity");
	if (thr_self(&tid) != 0 || tid <= 0)
		return fail(50, "thr_self");
	/* A short process can finish before FreeBSD samples its resident size. */
	memset(&usage, 0xff, sizeof usage);
	if (getrusage(RUSAGE_SELF, &usage) != 0 || usage.ru_maxrss < 0 || usage.ru_nivcsw < 0 ||
	    (unsigned long)usage.ru_utime.tv_usec >= 1000000 || (unsigned long)usage.ru_stime.tv_usec >= 1000000)
		return fail(91, "getrusage");
	if (getuid() == (uid_t)-1)
		return fail(55, "getuid");
#else
	if (syscall(SYS_gettid) <= 0)
		return fail(50, "syscall SYS_gettid");

	/* the user the kernel gave the program at its start (AT_UID; 0 is root's, or a host that gives none) */
	if (getuid() == (uid_t)-1 || (getauxval(11) != 0 && getauxval(11) != getuid()))
		return fail(55, "getuid");
#endif

	/* a lock is its opener's: a second opener of the file has to wait for it */
	{
		char lock[512];
		int a, b;

		snprintf(lock, sizeof lock, "%s/lock", argv[1]);
		a = open(lock, O_CREAT | O_RDWR, 0600);
		b = a < 0 ? -1 : open(lock, O_RDWR);
		if (a < 0 || b < 0)
			return fail(51, "flock: the file");
		if (flock(a, LOCK_EX) != 0)
			return fail(52, "flock LOCK_EX");
		errno = 0;
		if (flock(b, LOCK_EX | LOCK_NB) != -1 || errno != EWOULDBLOCK)
			return fail(53, "flock LOCK_NB, held by another");
		if (flock(a, LOCK_UN) != 0 || flock(b, LOCK_EX | LOCK_NB) != 0)
			return fail(54, "flock LOCK_UN, then the other's");
		if (fchmod(a, 0640) != 0 || lstat(lock, &st) != 0 || (st.st_mode & 07777) != 0640)
			return fail(58, "fchmod");
		close(a);
		errno = 0;
		if (fchmod(a, 0600) != -1 || errno != EBADF)
			return fail(59, "fchmod of a closed file");
		close(b);
		unlink(lock);
	}

	/* a child in a group of its own is reached by the group's number */
	{
		int st = 0;
		pid_t kid = fork();

		if (kid == 0)
			for (;;)
				pause();
		if (kid < 0 || setpgid(kid, kid) != 0)
			return fail(56, "setpgid");
		if (kill(-kid, SIGKILL) != 0 || waitpid(kid, &st, 0) != kid || !WIFSIGNALED(st) || WTERMSIG(st) != SIGKILL)
			return fail(57, "the group's signal");
	}

	/* a device's number and its two parts, as the system lays them out in 64 bits */
	if (major((dev_t)0xe201) != 226 || minor((dev_t)0xe201) != 1 || makedev(226, 1) != 0xe201)
		return fail(60, "a small device number");
#ifdef __FreeBSD__
	if (major((dev_t)0x1234567890abcdef) != 0x123456cd || minor((dev_t)0x1234567890abcdef) != 0x90ab78ef ||
	    makedev(0x123456cd, 0x90ab78ef) != 0x1234567890abcdef)
#else
	if (major((dev_t)0x1234567890abcdef) != 0x12345bcd || minor((dev_t)0x1234567890abcdef) != 0x67890aef ||
	    makedev(0x12345bcd, 0x67890aef) != 0x1234567890abcdef)
#endif
		return fail(61, "a large device number");

	/* System V's shared memory: marked for removal while attached, it lives until the last detach */
	{
		int id = shmget(IPC_PRIVATE, 8192, IPC_CREAT | 0600);
		char *m, *m2;

		if (id < 0)
			return fail(62, "shmget");
		m = shmat(id, NULL, 0);
		m2 = shmat(id, NULL, SHM_RDONLY);
		if (shmctl(id, IPC_RMID, NULL) != 0)
			return fail(63, "shmctl IPC_RMID");
		if (m == (char *)-1 || m2 == (char *)-1 || m == m2)
			return fail(64, "shmat");
		memcpy(m + 4096, "shared", 7);
		if (strcmp(m2 + 4096, "shared") != 0)
			return fail(65, "the second view of the shared memory");
		if (shmdt(m) != 0 || shmdt(m2) != 0)
			return fail(66, "shmdt");
		errno = 0;
		if (shmdt(m) != -1 || errno != EINVAL)
			return fail(67, "shmdt of what is not attached");
	}
	/* a pipe's write end sent over a Unix socket, and written to by the number that arrives, which a program that
	 * this one starts would not have */
	{
		int sv[2], sent[2], got = -1;
		char byte = 'x', c = 0;
		union { char b[CMSG_SPACE(sizeof(int))]; size_t align; } u;
		struct iovec io = {&byte, 1};
		struct msghdr h = {0};

		if (sizeof(struct sockaddr_un) != 110 || CMSG_LEN(4) != 20 || CMSG_SPACE(4) != 24)
			return fail(68, "the layout of a control message");
		if (socketpair(AF_UNIX, SOCK_STREAM, 0, sv) != 0 || pipe(sent) != 0)
			return fail(69, "socketpair");
		memset(&u, 0, sizeof u);
		h.msg_iov = &io;
		h.msg_iovlen = 1;
		h.msg_control = u.b;
		h.msg_controllen = sizeof u.b;
		CMSG_FIRSTHDR(&h)->cmsg_level = SOL_SOCKET;
		CMSG_FIRSTHDR(&h)->cmsg_type = SCM_RIGHTS;
		CMSG_FIRSTHDR(&h)->cmsg_len = CMSG_LEN(sizeof(int));
		memcpy(CMSG_DATA(CMSG_FIRSTHDR(&h)), &sent[1], sizeof(int));
		if (sendmsg(sv[0], &h, 0) != 1)
			return fail(70, "sendmsg with a descriptor");
		memset(&u, 0, sizeof u);
		if (recvmsg(sv[1], &h, MSG_CMSG_CLOEXEC) != 1 || CMSG_FIRSTHDR(&h) == NULL ||
		    CMSG_FIRSTHDR(&h)->cmsg_type != SCM_RIGHTS || CMSG_NXTHDR(&h, CMSG_FIRSTHDR(&h)) != NULL)
			return fail(71, "recvmsg with a descriptor");
		memcpy(&got, CMSG_DATA(CMSG_FIRSTHDR(&h)), sizeof(int));
		if (got < 0 || got == sent[1] || write(got, "y", 1) != 1 || read(sent[0], &c, 1) != 1 || c != 'y')
			return fail(72, "the descriptor that arrived");
		if (fcntl(got, F_GETFD) != FD_CLOEXEC)
			return fail(74, "MSG_CMSG_CLOEXEC");
		close(got), close(sv[0]), close(sv[1]), close(sent[0]), close(sent[1]);
	}
	if (gethostname(buf, sizeof buf) != 0 || buf[0] == 0)
		return fail(73, "gethostname");
	{
		struct utsname uts;

		if (uname(&uts) != 0 || strcmp(uts.nodename, buf) != 0 || uts.sysname[0] == 0 || uts.machine[0] == 0)
			return fail(81, "uname");
	}
	for (size_t i = 0; i < sizeof patterns / sizeof patterns[0]; i++)
		if (fnmatch(patterns[i].pat, patterns[i].name, patterns[i].flags) != patterns[i].want)
			return fail(82, patterns[i].pat);
	{
		glob_t g;

		if (chdir(argv[1]) != 0 || mkdir("g", 0700) != 0 || mkdir("g/b", 0700) != 0 || (fd = open("g/b/2.c", O_CREAT | O_WRONLY, 0600)) < 0 ||
		    close(fd) != 0 || (fd = open("g/b/1.c", O_CREAT | O_WRONLY, 0600)) < 0 || close(fd) != 0)
			return fail(83, "glob's files");
		if (glob("g/?/*.c", 0, NULL, &g) != 0 || g.gl_pathc != 2 || strcmp(g.gl_pathv[0], "g/b/1.c") != 0 ||
		    strcmp(g.gl_pathv[1], "g/b/2.c") != 0 || g.gl_pathv[2] != NULL)
			return fail(84, "glob");
		if (glob("g/*", GLOB_APPEND | GLOB_MARK, NULL, &g) != 0 || g.gl_pathc != 3 || strcmp(g.gl_pathv[2], "g/b/") != 0)
			return fail(85, "glob, more of them");
		globfree(&g);
		if (symlink("b/1.c", "g/to") != 0 || readlink("g/to", buf, sizeof buf) != 5 || memcmp(buf, "b/1.c", 5) != 0 ||
		    access("g/to", F_OK) != 0 || symlink("b", "g/to") != -1 || errno != EEXIST)
			return fail(88, "symlink");
		if (glob("g/*.h", 0, NULL, &g) != GLOB_NOMATCH || glob("g/b/1.c", 0, NULL, &g) != 0 || g.gl_pathc != 1)
			return fail(86, "glob of no file, and of one");
		globfree(&g);
		if (nftw("g", rm_cb, 8, FTW_DEPTH | FTW_PHYS) != 0)
			return fail(87, "glob's files, away");
	}

	puts("sys_ext ok");
	return 0;
}
