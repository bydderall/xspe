/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * proc.c: POSIX's calls of a process ([POSIX]) through the bitcode's sys
 * calls 14 to 32 (src/isa/cbc/sys.lisp, <xcc/sys.h>): fork, exec and wait, pipes
 * and descriptors, poll, signals and their sets, alarm, the parent's death
 * (Linux's prctl or FreeBSD's procctl), the processors, stat and the names of a directory.
 * Failed calls set errno (tools/xcc/README.md, B3 to B9).
 */
#include <arpa/inet.h>
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <ftw.h>
#include <ifaddrs.h>
#include <limits.h>
#include <net/if.h>
#include <netdb.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <poll.h>
#include <setjmp.h>
#include <signal.h>
#include <stdarg.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/auxv.h>
#include <sys/file.h>
#include <sys/ioctl.h>
#include <sys/shm.h>
#include <sys/mman.h>
#include <sys/prctl.h>
#include <sys/select.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/syscall.h>
#include <sys/sysctl.h>
#include <sys/time.h>
#include <sys/utsname.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>
#include <xcc/sys.h>

/* a sys call's answer as POSIX gives it: -1 with errno set for a negative one */
static long long
proc_ret(long long r)
{
	if (r < 0) {
		errno = (int)-r;
		return -1;
	}
	return r;
}

/* ---- resource limits: the sys call's words are 64-bit, rlim_t a long ---- */

#include <sys/resource.h>

static rlim_t
rlim_of(uint64_t v)
{
	return v > (uint64_t)RLIM_INFINITY ? RLIM_INFINITY : (rlim_t)v;
}

int
getrlimit(int r, struct rlimit *l)
{
	uint64_t w[2];

	if (proc_ret(__xcc_sys(XCC_SYS_RLIMIT, r, 0, (long long)(uintptr_t)w, 0, 0, 0)) < 0)
		return -1;
	l->rlim_cur = rlim_of(w[0]);
	l->rlim_max = rlim_of(w[1]);
	return 0;
}

int
setrlimit(int r, const struct rlimit *l)
{
	uint64_t w[2];

	w[0] = l->rlim_cur == RLIM_INFINITY ? ~0ULL : l->rlim_cur;
	w[1] = l->rlim_max == RLIM_INFINITY ? ~0ULL : l->rlim_max;
	return (int)proc_ret(__xcc_sys(XCC_SYS_RLIMIT, r, (long long)(uintptr_t)w, 0, 0, 0, 0));
}

/* ---- fork: system.c's, with the handlers of pthread_atfork ---- */

long long __xcc_fork(void);

pid_t fork(void) { return (pid_t)proc_ret(__xcc_fork()); }

/* the options: WNOHANG only; another is EINVAL */
pid_t
waitpid(pid_t p, int *s, int o)
{
	if (o & ~WNOHANG) {
		errno = EINVAL;
		return -1;
	}
	return (pid_t)proc_ret(__xcc_sys(XCC_SYS_WAIT, p, (long long)(uintptr_t)s, o, 0, 0, 0));
}

pid_t wait(int *s) { return waitpid(-1, s, 0); }

int
pipe(int fd[2])
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_PIPE, (long long)(uintptr_t)fd, 0, 0, 0, 0, 0));
}

int dup(int fd) { return (int)proc_ret(__xcc_sys(XCC_SYS_DUP, fd, 0, 0, 0, 0, 0)); }
int dup2(int a, int b) { return (int)proc_ret(__xcc_sys(XCC_SYS_DUP2, a, b, 0, 0, 0, 0)); }
int kill(pid_t p, int s) { return (int)proc_ret(__xcc_sys(XCC_SYS_KILL, p, s, 0, 0, 0, 0)); }
pid_t getppid(void) { return (pid_t)__xcc_sys(XCC_SYS_GETPPID, 0, 0, 0, 0, 0, 0); }
unsigned alarm(unsigned s) { return (unsigned)__xcc_sys(XCC_SYS_ALARM, s, 0, 0, 0, 0, 0); }

/* struct pollfd is the sys call's entry: 8 bytes, the descriptor, the
 * events asked, the events that came */
int
poll(struct pollfd *f, nfds_t n, int t)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_POLL, (long long)(uintptr_t)f, (long long)n, t, 0, 0, 0));
}

/* Linux's prctl: PR_SET_PDEATHSIG only; another option is EINVAL */
int
prctl(int o, unsigned long a, unsigned long b, unsigned long c, unsigned long d)
{
	(void)b, (void)c, (void)d;
	if (o != PR_SET_PDEATHSIG) {
		errno = EINVAL;
		return -1;
	}
	return (int)proc_ret(__xcc_sys(XCC_SYS_PARENT_DEATH, (long long)a, 0, 0, 0, 0, 0));
}

#ifdef __FreeBSD__
#include <sched.h>
#include <sys/procctl.h>
#include <sys/thr.h>

int
getrusage(int who, struct rusage *usage)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_RUSAGE, who, (long long)(uintptr_t)usage, 0, 0, 0, 0));
}

int
thr_self(long *id)
{
	if (!id) {
		errno = EFAULT;
		return -1;
	}
	long long tid = proc_ret(__xcc_sys(XCC_SYS_SYSCALL, SYS_gettid, 0, 0, 0, 0, 0));
	if (tid < 0)
		return -1;
	*id = (long)tid;
	return 0;
}

int
sched_setaffinity(pid_t pid, size_t n, const cpu_set_t *set)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_SYSCALL, SYS_sched_setaffinity, pid, n, (long long)(uintptr_t)set, 0, 0));
}

int
sched_getaffinity(pid_t pid, size_t n, cpu_set_t *set)
{
	long long len = proc_ret(__xcc_sys(XCC_SYS_SYSCALL, SYS_sched_getaffinity, pid, n, (long long)(uintptr_t)set, 0, 0));
	if (len < 0)
		return -1;
	if ((size_t)len < n)
		memset((char *)set + len, 0, n - (size_t)len);
	return 0;
}

/* The bitcode parent-death operation acts on the calling process only. */
int
procctl(idtype_t type, id_t id, int cmd, void *data)
{
	if (type != P_PID || id != 0 || cmd != PROC_PDEATHSIG_CTL) {
		errno = EINVAL;
		return -1;
	}
	if (!data) {
		errno = EFAULT;
		return -1;
	}
	return (int)proc_ret(__xcc_sys(XCC_SYS_PARENT_DEATH, *(int *)data, 0, 0, 0, 0, 0));
}
#endif

/* _SC_NPROCESSORS_ONLN and _SC_PAGESIZE; another name is EINVAL */
long
sysconf(int n)
{
	if (n == _SC_NPROCESSORS_ONLN)
		return (long)__xcc_sys(XCC_SYS_CPUS, 0, 0, 0, 0, 0, 0);
	if (n == _SC_PAGESIZE)
		return (long)__xcc_sys(XCC_SYS_PAGESIZE, 0, 0, 0, 0, 0, 0);
	errno = EINVAL;
	return -1;
}

/* BSD/macOS sysctl and sysctlbyname: no portable bitcode sys call yet, so refuse with ENOSYS */
int
sysctl(const int *name, unsigned int namelen, void *oldp, size_t *oldlenp, const void *newp, size_t newlen)
{
	(void)name, (void)namelen, (void)oldp, (void)oldlenp, (void)newp, (void)newlen;
	errno = ENOSYS;
	return -1;
}

int
sysctlbyname(const char *name, void *oldp, size_t *oldlenp, const void *newp, size_t newlen)
{
	(void)name, (void)oldp, (void)oldlenp, (void)newp, (void)newlen;
	errno = ENOSYS;
	return -1;
}

/* the program at P in place of this one, with this process's environment:
 * returns only on failure ([POSIX] exec). execvp takes P as it is when it
 * has a '/', else each directory of PATH in turn */
int
execv(const char *p, char *const a[])
{
	fflush(NULL);
	return (int)proc_ret(__xcc_sys(XCC_SYS_EXEC, (long long)(uintptr_t)p, (long long)(uintptr_t)a, 0, 0, 0, 0));
}

int
execvp(const char *f, char *const a[])
{
	const char *path, *e;
	char full[4096];
	int err = ENOENT;
	size_t n, m;

	if (strchr(f, '/') != NULL)
		return execv(f, a);
	path = getenv("PATH");
	if (path == NULL)
		path = "/usr/bin:/bin";
	m = strlen(f);
	for (;;) {
		e = strchr(path, ':');
		n = e ? (size_t)(e - path) : strlen(path);
		if (n + m + 2 <= sizeof full) {
			memcpy(full, n ? path : ".", n ? n : 1);
			full[n ? n : 1] = '/';
			memcpy(full + (n ? n : 1) + 1, f, m + 1);
			execv(full, a);
			if (errno != ENOENT)
				err = errno;
		}
		if (e == NULL)
			break;
		path = e + 1;
	}
	errno = err;
	return -1;
}

/* ---- files and directories ---- */

mode_t umask(mode_t m) { return (mode_t)__xcc_sys(XCC_SYS_UMASK, m, 0, 0, 0, 0, 0); }

/* the working directory's path into B, N bytes with its ending zero: B, or NULL with errno (ERANGE where it does
 * not fit, EINVAL for no room at all). POSIX leaves a null B open; glibc's allocation for it is not done here */
char *
getcwd(char *b, size_t n)
{
	if (b == NULL || n == 0) {
		errno = EINVAL;
		return NULL;
	}
	return proc_ret(__xcc_sys(XCC_SYS_GETCWD, (long long)(uintptr_t)b, (long long)n, 0, 0, 0, 0)) < 0 ? NULL : b;
}

int
chmod(const char *p, mode_t m)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_CHMOD, (long long)(uintptr_t)p, m, 0, 0, 0, 0));
}

int
stat(const char *restrict p, struct stat *restrict b)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_STAT, (long long)(uintptr_t)p, (long long)(uintptr_t)b, 0, 0, 0, 0));
}

/* futimens: NULL sets to now (sys touch), explicit times go through sys utimensat with path 0 */
int
futimens(int fd, const struct timespec t[2])
{
	if (t == NULL)
		return (int)proc_ret(__xcc_sys(XCC_SYS_TOUCH, fd, 0, 0, 0, 0, 0));
	return (int)proc_ret(__xcc_sys(XCC_SYS_UTIMENSAT, fd, 0, (long long)(uintptr_t)t, 0, 0, 0));
}

int
utimensat(int dirfd, const char *p, const struct timespec t[2], int flags)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_UTIMENSAT, dirfd, (long long)(uintptr_t)p, (long long)(uintptr_t)t,
	    flags, 0, 0));
}

/* ---- B1: extended file and filesystem calls (sys 33..45) ---- */

ssize_t
pread(int fd, void *b, size_t n, off_t o)
{
	return (ssize_t)proc_ret(__xcc_sys(XCC_SYS_PREAD, fd, (long long)(uintptr_t)b, (long long)n, (long long)o,
	    0, 0));
}

ssize_t
pwrite(int fd, const void *b, size_t n, off_t o)
{
	return (ssize_t)proc_ret(__xcc_sys(XCC_SYS_PWRITE, fd, (long long)(uintptr_t)b, (long long)n, (long long)o,
	    0, 0));
}

int
fstat(int fd, struct stat *b)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_FSTAT, fd, (long long)(uintptr_t)b, 0, 0, 0, 0));
}

int
lstat(const char *restrict p, struct stat *restrict b)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_LSTAT, (long long)(uintptr_t)p, (long long)(uintptr_t)b, 0, 0, 0, 0));
}

/* the sys calls give no file away: an owner that the file has already, or -1 for
 * any, is a success, and another is ENOSYS */
static int
own_ret(int r, const struct stat *b, uid_t u, gid_t g)
{
	if (r != 0)
		return -1;
	if ((u == (uid_t)-1 || u == b->st_uid) && (g == (gid_t)-1 || g == b->st_gid))
		return 0;
	errno = ENOSYS;
	return -1;
}

int
chown(const char *p, uid_t u, gid_t g)
{
	struct stat b;

	return own_ret(stat(p, &b), &b, u, g);
}

int
lchown(const char *p, uid_t u, gid_t g)
{
	struct stat b;

	return own_ret(lstat(p, &b), &b, u, g);
}

int
fchown(int fd, uid_t u, gid_t g)
{
	struct stat b;

	return own_ret(fstat(fd, &b), &b, u, g);
}

int
ftruncate(int fd, off_t l)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_FTRUNCATE, fd, (long long)l, 0, 0, 0, 0));
}

int
fcntl(int fd, int c, ...)
{
	long arg = 0;

	if (c == F_DUPFD || c == F_SETFD || c == F_SETFL || c == F_DUPFD_CLOEXEC || c == F_ADD_SEALS) {
		va_list ap;

		va_start(ap, c);
		arg = va_arg(ap, long);
		va_end(ap);
	}
	return (int)proc_ret(__xcc_sys(XCC_SYS_FCNTL, fd, c, (long long)arg, 0, 0, 0));
}

int
mkdir(const char *p, mode_t m)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_MKDIR, (long long)(uintptr_t)p, m, 0, 0, 0, 0));
}

int
rmdir(const char *p)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_RMDIR, (long long)(uintptr_t)p, 0, 0, 0, 0, 0));
}

ssize_t
readlink(const char *restrict p, char *restrict b, size_t n)
{
	return (ssize_t)proc_ret(__xcc_sys(XCC_SYS_READLINK, (long long)(uintptr_t)p, (long long)(uintptr_t)b,
	    (long long)n, 0, 0, 0));
}

int
chdir(const char *p)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_SYSCALL, SYS_chdir, (long long)(uintptr_t)p, 0, 0, 0, 0));
}

int
symlink(const char *to, const char *p)
{
	return (int)proc_ret(
	    __xcc_sys(XCC_SYS_SYSCALL, SYS_symlink, (long long)(uintptr_t)to, (long long)(uintptr_t)p, 0, 0, 0));
}

/* P with no link, "." or ".." left in it ([POSIX] realpath), every name of it there: into R, PATH_MAX bytes, or, for
 * a null R, memory that the caller frees. NULL with errno: the calls' own, ENOTDIR where a path goes on after what is
 * no directory, ENAMETOOLONG for one that does not fit PATH_MAX bytes, and ELOOP after REALPATH_LINKS links, as many
 * as Linux follows. R is written only when it is right */
#define REALPATH_LINKS 40
char *
realpath(const char *restrict p, char *restrict r)
{
	char out[PATH_MAX], rest[PATH_MAX], text[PATH_MAX], *s = rest;
	size_t n = 0; /* OUT's bytes; the root is none */
	int links = 0;

	if (p == NULL || *p == 0) {
		errno = p == NULL ? EINVAL : ENOENT;
		return NULL;
	}
	if (strlen(p) >= sizeof rest) {
		errno = ENAMETOOLONG;
		return NULL;
	}
	strcpy(rest, p);
	if (*p != '/') {
		if (getcwd(out, sizeof out) == NULL) {
			if (errno == ERANGE)
				errno = ENAMETOOLONG;
			return NULL;
		}
		n = strcmp(out, "/") == 0 ? 0 : strlen(out);
	}
	for (;;) {
		struct stat st;
		size_t len, was = n;

		s += strspn(s, "/");
		len = strcspn(s, "/");
		if (len == 0)
			break;
		if (len == 1 && s[0] == '.') {
			s++;
			continue;
		}
		if (len == 2 && s[0] == '.' && s[1] == '.') {
			while (n > 0 && out[--n] != '/')
				;
			s += 2;
			continue;
		}
		if (n + 1 + len >= sizeof out) {
			errno = ENAMETOOLONG;
			return NULL;
		}
		out[n++] = '/';
		memcpy(out + n, s, len);
		n += len;
		out[n] = 0;
		s += len;
		if (lstat(out, &st) != 0)
			return NULL;
		if (S_ISLNK(st.st_mode)) {
			ssize_t k;

			if (++links > REALPATH_LINKS) {
				errno = ELOOP;
				return NULL;
			}
			k = readlink(out, text, sizeof text);
			if (k < 0)
				return NULL;
			if ((size_t)k + strlen(s) >= sizeof text) {
				errno = ENAMETOOLONG;
				return NULL;
			}
			strcpy(text + k, s); /* the link's text, then what stood after it */
			strcpy(rest, text);
			s = rest;
			n = *s == '/' ? 0 : was;
		} else if (*s == '/' && !S_ISDIR(st.st_mode)) {
			errno = ENOTDIR;
			return NULL;
		}
	}
	if (n == 0)
		out[n++] = '/';
	out[n] = 0;
	return r == NULL ? strdup(out) : strcpy(r, out);
}

int
access(const char *p, int m)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_ACCESS, (long long)(uintptr_t)p, m, 0, 0, 0, 0));
}

long
pathconf(const char *p, int n)
{
	return (long)proc_ret(__xcc_sys(XCC_SYS_PATHCONF, (long long)(uintptr_t)p, n, 0, 0, 0, 0));
}

int fsync(int fd) { return (int)proc_ret(__xcc_sys(XCC_SYS_FSYNC, fd, 0, 0, 0, 0, 0)); }
int fdatasync(int fd) { return (int)proc_ret(__xcc_sys(XCC_SYS_FSYNC, fd, 1, 0, 0, 0, 0)); }

/* the trailing "XXXXXX" of T replaced until a new directory (FD null) or a new file
 * (its descriptor to *FD) has the name -> 0, or -1 */
static int
temp_name(char *t, int *fd)
{
	static const char alnum[] = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz";
	static uint64_t seq;
	size_t n = strlen(t);
	int tries, i, r;
	uint64_t seed;

	if (n < 6 || memcmp(t + n - 6, "XXXXXX", 6) != 0) {
		errno = EINVAL;
		return -1;
	}
	seed = ((uint64_t)getpid() << 20) ^ (++seq * 6364136223846793005ULL) ^ (uintptr_t)t;
	for (tries = 0; tries < 256; tries++) {
		uint64_t v = seed + (uint64_t)tries * 2654435761ULL;

		for (i = 0; i < 6; i++) {
			t[n - 6 + (size_t)i] = alnum[v % 62];
			v /= 62;
		}
		r = fd == NULL ? mkdir(t, 0700) : (*fd = open(t, O_RDWR | O_CREAT | O_EXCL, 0600));
		if (r >= 0)
			return 0;
		if (errno != EEXIST)
			return -1;
	}
	errno = EEXIST;
	return -1;
}

char *
mkdtemp(char *t)
{
	return temp_name(t, NULL) == 0 ? t : NULL;
}

int
mkstemp(char *t)
{
	int fd;

	return temp_name(t, &fd) == 0 ? fd : -1;
}

int
truncate(const char *p, off_t l)
{
	int fd = open(p, O_WRONLY), r, e;

	if (fd < 0)
		return -1;
	r = ftruncate(fd, l);
	e = errno;
	close(fd);
	errno = e;
	return r;
}

/* nftw / ftw: recursive tree walk over opendir/readdir + stat/lstat ([POSIX] nftw) */
static int
nftw_base(const char *p)
{
	const char *s = strrchr(p, '/');

	return s ? (int)(s - p + 1) : 0;
}

static int
nftw_walk(const char *path, int (*fn)(const char *, const struct stat *, int, struct FTW *), int level, int flags)
{
	struct stat sb;
	struct FTW info;
	int st_rc, tf, rc;

	info.base = nftw_base(path);
	info.level = level;
	st_rc = (flags & FTW_PHYS) ? lstat(path, &sb) : stat(path, &sb);
	if (st_rc != 0) {
		if (!(flags & FTW_PHYS) && lstat(path, &sb) == 0 && S_ISLNK(sb.st_mode))
			return fn(path, &sb, FTW_SLN, &info);
		memset(&sb, 0, sizeof sb);
		return fn(path, &sb, FTW_NS, &info);
	}
	if (S_ISLNK(sb.st_mode))
		return fn(path, &sb, FTW_SL, &info);
	if (!S_ISDIR(sb.st_mode))
		return fn(path, &sb, FTW_F, &info);
	{
		DIR *d = opendir(path);
		struct dirent *de;
		size_t plen = strlen(path);
		int need_slash = plen > 0 && path[plen - 1] != '/';

		if (d == NULL)
			return fn(path, &sb, FTW_DNR, &info);
		if (!(flags & FTW_DEPTH)) {
			rc = fn(path, &sb, FTW_D, &info);
			if (rc != 0) {
				closedir(d);
				return rc;
			}
		}
		while ((de = readdir(d)) != NULL) {
			size_t nlen;
			char *child;

			if (strcmp(de->d_name, ".") == 0 || strcmp(de->d_name, "..") == 0)
				continue;
			nlen = strlen(de->d_name);
			child = malloc(plen + (size_t)need_slash + nlen + 1);
			if (child == NULL) {
				closedir(d);
				errno = ENOMEM;
				return -1;
			}
			memcpy(child, path, plen);
			if (need_slash)
				child[plen] = '/';
			memcpy(child + plen + (size_t)need_slash, de->d_name, nlen + 1);
			rc = nftw_walk(child, fn, level + 1, flags);
			free(child);
			if (rc != 0) {
				closedir(d);
				return rc;
			}
		}
		closedir(d);
		tf = (flags & FTW_DEPTH) ? FTW_DP : FTW_D;
		if (flags & FTW_DEPTH)
			return fn(path, &sb, tf, &info);
	}
	return 0;
}

int
nftw(const char *p, int (*fn)(const char *, const struct stat *, int, struct FTW *), int n, int f)
{
	(void)n;
	return nftw_walk(p, fn, 0, f);
}

static int (*g_ftw_fn)(const char *, const struct stat *, int);

static int
ftw_tramp(const char *p, const struct stat *sb, int tf, struct FTW *info)
{
	(void)info;
	return g_ftw_fn(p, sb, tf);
}

int
ftw(const char *p, int (*fn)(const char *, const struct stat *, int), int n)
{
	g_ftw_fn = fn;
	return nftw(p, ftw_tramp, n, 0);
}

/* ---- B2: memory mapping calls (sys 46..50) ---- */

void *
mmap(void *a, size_t n, int p, int f, int fd, off_t o)
{
	long long r = __xcc_sys(XCC_SYS_MMAP_EX, (long long)(uintptr_t)a, (long long)n, p, f, fd, (long long)o);

	if (r < 0) {
		errno = (int)-r;
		return MAP_FAILED;
	}
	return (void *)(uintptr_t)r;
}

int
munmap(void *a, size_t n)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_MUNMAP_EX, (long long)(uintptr_t)a, (long long)n, 0, 0, 0, 0));
}

int
mprotect(void *a, size_t n, int p)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_MPROTECT, (long long)(uintptr_t)a, (long long)n, p, 0, 0, 0));
}

int
mincore(void *a, size_t n, unsigned char *v)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_MINCORE, (long long)(uintptr_t)a, (long long)n,
	    (long long)(uintptr_t)v, 0, 0, 0));
}

int
memfd_create(const char *name, unsigned int flags)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_MEMFD_CREATE, (long long)(uintptr_t)name, flags, 0, 0, 0, 0));
}

int
madvise(void *a, size_t n, int adv)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_SYSCALL, SYS_madvise, (long long)(uintptr_t)a, (long long)n, adv, 0, 0));
}

/* ---- B4: time and signal masks (sys 51..53) ---- */

int
nanosleep(const struct timespec *r, struct timespec *rem)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_NANOSLEEP, (long long)(uintptr_t)r, (long long)(uintptr_t)rem,
	    0, 0, 0, 0));
}

/* the seconds of S not slept, where a signal's handler ended it */
unsigned
sleep(unsigned s)
{
	struct timespec t = {(time_t)s, 0}, rem = {0, 0};

	return nanosleep(&t, &rem) == 0 ? 0 : (unsigned)rem.tv_sec + (rem.tv_nsec > 0);
}

int
usleep(unsigned u)
{
	struct timespec t = {(time_t)(u / 1000000), (long)(u % 1000000) * 1000};

	return nanosleep(&t, NULL);
}

/* a sleep that only a signal's handler ends (the host restarts one that a stop broke off) */
int
pause(void)
{
	struct timespec t = {1L << 30, 0};

	while (nanosleep(&t, NULL) == 0)
		;
	return -1;
}

int sigprocmask(int how, const sigset_t *restrict set, sigset_t *restrict oldset);

int
sigprocmask(int how, const sigset_t *restrict set, sigset_t *restrict oldset)
{
	uint64_t in = 0, out = 0;
	long long r;

	if (set != NULL)
		in = (uint64_t)set->__val[0];
	r = proc_ret(__xcc_sys(XCC_SYS_SIGPROCMASK, how, set ? (long long)(uintptr_t)&in : 0,
	    oldset ? (long long)(uintptr_t)&out : 0, 0, 0, 0));
	if (r < 0)
		return -1;
	if (oldset != NULL) {
		memset(oldset, 0, sizeof *oldset);
		oldset->__val[0] = (unsigned long)out;
	}
	return 0;
}

/* the calling thread's mask is what the kernel's call changes: the same call, the error returned and errno as it was */
int pthread_sigmask(int how, const sigset_t *restrict set, sigset_t *restrict oldset);

int
pthread_sigmask(int how, const sigset_t *restrict set, sigset_t *restrict oldset)
{
	int saved = errno, e = 0;

	if (sigprocmask(how, set, oldset) != 0)
		e = errno;
	errno = saved;
	return e;
}

/* sigsetjmp/siglongjmp metadata stored at byte offset 80 of sigjmp_buf (past
 * _setjmp's 10 slots: SP, PC, and r244..r251; fits inside long[25] on 32-bit
 * and 64-bit targets). */
struct xcc_sigjmp_meta {
	uint64_t mask;
	uint32_t has_mask;
	uint32_t depth;
};

#if defined __XCC_STANDALONE__ && defined __linux__
uint32_t __xcc_signal_depth(void);
_Noreturn void __xcc_signal_leave(const long *env, int val, int has_mask, uint64_t mask, uint32_t target_depth);
#endif

long *
__xcc_sigjmp_save(sigjmp_buf e, int m)
{
	struct xcc_sigjmp_meta meta;

	meta.mask = 0;
	meta.has_mask = m != 0 ? 1u : 0u;
	if (m != 0)
		__xcc_sys(XCC_SYS_SIGPROCMASK, SIG_SETMASK, 0, (long long)(uintptr_t)&meta.mask, 0, 0, 0);
#if defined __XCC_STANDALONE__ && defined __linux__
	meta.depth = __xcc_signal_depth();
#else
	meta.depth = 0;
#endif
	memcpy((unsigned char *)e + 80, &meta, sizeof meta);
	return e;
}

_Noreturn void
siglongjmp(sigjmp_buf e, int v)
{
	struct xcc_sigjmp_meta meta;

	memcpy(&meta, (const unsigned char *)e + 80, sizeof meta);
#if defined __XCC_STANDALONE__ && defined __linux__
	if (__xcc_signal_depth() > meta.depth)
		__xcc_signal_leave(e, v != 0 ? v : 1, (int)meta.has_mask, meta.mask, meta.depth);
#endif
	if (meta.has_mask != 0)
		__xcc_sys(XCC_SYS_SIGPROCMASK, SIG_SETMASK, (long long)(uintptr_t)&meta.mask, 0, 0, 0, 0);
	_longjmp(e, v);
}

/* ---- B5: device ioctl and portable syscall (sys 54..55) ---- */

int
ioctl(int fd, unsigned long req, ...)
{
	unsigned long arg = 0;

	if (_IOC_DIR(req) != _IOC_NONE || _IOC_SIZE(req) != 0 || req == FIONREAD || req == FIONBIO ||
	    (req >= 0x8900UL && req <= 0x89ffUL)) {
		va_list ap;

		va_start(ap, req);
		arg = va_arg(ap, unsigned long);
		va_end(ap);
	}
	return (int)proc_ret(__xcc_sys(XCC_SYS_IOCTL, fd, (long long)req, (long long)arg, 0, 0, 0));
}

/* a terminal is what answers the request for a terminal's settings. An ioctl's number is the host's, and one program
 * of the bitcode runs on each, so each system's is asked: Linux's TCGETS, and TIOCGETA with FreeBSD's struct termios
 * (44 bytes; Linux's number on PowerPC too) and with macOS's (72 bytes) */
int
isatty(int fd)
{
	static const unsigned long ask[] = {0x5401, 0x402c7413, 0x40487413};
	long long t[16];
	size_t i;

	for (i = 0; i < sizeof ask / sizeof ask[0]; i++) {
		if (ioctl(fd, ask[i], t) == 0)
			return 1;
		if (errno == EBADF)
			return 0;
	}
	errno = ENOTTY;
	return 0;
}

/* the arguments that the kernel's call NR takes, of the five that sys 55 carries: io_uring_enter's sixth, the size of
 * a signal mask, and the eight bytes of epoll_pwait's are the runtime's. IORING_ENTER_EXT_ARG, whose fifth is a record
 * and whose sixth is that record's size, does not go this way: the kernel answers EINVAL to the mask's size */
static int
syscall_args(long nr)
{
	switch (nr) {
	case SYS_epoll_create1:
		return 1;
	case SYS_memfd_create:
	case SYS_eventfd2:
	case SYS_io_uring_setup:
		return 2;
	case SYS_madvise:
	case SYS_sched_setaffinity:
	case SYS_sched_getaffinity:
	case SYS_futex: /* FUTEX_WAKE; a wait has its time too */
		return 3;
	case SYS_epoll_ctl:
		return 4;
	case SYS_epoll_pwait:
	case SYS_epoll_pwait2:
	case SYS_io_uring_enter:
		return 5;
	default:
		return 0;
	}
}

long
syscall(long nr, ...)
{
	long long a[5] = {0, 0, 0, 0, 0};
	int i, n = syscall_args(nr);
	va_list ap;

	va_start(ap, nr);
	for (i = 0; i < n; i++) {
		a[i] = (long long)va_arg(ap, long);
		if (nr == SYS_futex && i == 1 && (a[1] & 0x7f) == 0) /* FUTEX_WAIT */
			n = 4;
	}
	va_end(ap);
	return (long)proc_ret(__xcc_sys(XCC_SYS_SYSCALL, (long long)nr, a[0], a[1], a[2], a[3], a[4]));
}

int
flock(int fd, int op)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_SYSCALL, SYS_flock, fd, op, 0, 0, 0));
}

int
fchmod(int fd, mode_t m)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_SYSCALL, SYS_fchmod, fd, m, 0, 0, 0));
}

/* System V's shared memory, what the raw X11 window (MIT-SHM) asks of it: Linux's calls */
int
shmget(key_t k, size_t n, int f)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_SYSCALL, SYS_shmget, k, (long long)n, f, 0, 0));
}

void *
shmat(int id, const void *a, int f)
{
	return (void *)(uintptr_t)proc_ret(__xcc_sys(XCC_SYS_SYSCALL, SYS_shmat, id, (long long)(uintptr_t)a, f, 0, 0));
}

int
shmdt(const void *a)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_SYSCALL, SYS_shmdt, (long long)(uintptr_t)a, 0, 0, 0, 0));
}

int
shmctl(int id, int c, struct shmid_ds *b)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_SYSCALL, SYS_shmctl, id, c, (long long)(uintptr_t)b, 0, 0));
}

int
uname(struct utsname *u)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_SYSCALL, SYS_uname, (long long)(uintptr_t)u, 0, 0, 0, 0));
}

int
gethostname(char *b, size_t n)
{
	struct utsname u;

	if (uname(&u) < 0)
		return -1;
	if (strlen(u.nodename) >= n) {
		errno = ENAMETOOLONG;
		return -1;
	}
	strcpy(b, u.nodename);
	return 0;
}

uid_t
getuid(void)
{
	return (uid_t)proc_ret(__xcc_sys(XCC_SYS_SYSCALL, SYS_getuid, 0, 0, 0, 0, 0));
}

int
setpgid(pid_t p, pid_t g)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_SYSCALL, SYS_setpgid, p, g, 0, 0, 0));
}

/* a directory: packed entries read at opendir via sys 27 (each entry: 8-byte LE d_ino,
 * 1-byte Linux DT_* d_type, then NUL-terminated d_name), given one at a time */
struct __dirstream {
	char *names;
	size_t len, at;
	struct dirent ent;
};

DIR *
opendir(const char *p)
{
	DIR *d = calloc(1, sizeof *d);
	long long n, want = 4096;

	if (d == NULL)
		return NULL;
	for (;;) {
		d->names = malloc((size_t)want);
		if (d->names == NULL) {
			free(d);
			return NULL;
		}
		n = proc_ret(__xcc_sys(XCC_SYS_DIR, (long long)(uintptr_t)p, (long long)(uintptr_t)d->names, want, 0,
		    0, 0));
		if (n < 0) {
			free(d->names);
			free(d);
			return NULL;
		}
		if (n <= want)
			break;
		/* the names did not fit: once more with room for them, and for more that came since */
		free(d->names);
		want = n + n / 4 + 256;
	}
	d->len = (size_t)n;
	return d;
}

struct dirent *
readdir(DIR *d)
{
	const unsigned char *p;
	uint64_t ino = 0;
	size_t n, full;

	if (d->at + 9 >= d->len)
		return NULL;
	p = (const unsigned char *)(d->names + d->at);
	memcpy(&ino, p, 8);
	d->ent.d_ino = (ino_t)ino;
	d->ent.d_type = p[8];
	full = strlen((const char *)(p + 9));
	n = full;
	if (n >= sizeof d->ent.d_name)
		n = sizeof d->ent.d_name - 1;
	memcpy(d->ent.d_name, p + 9, n);
	d->ent.d_name[n] = 0;
	d->ent.d_reclen = (unsigned short)(sizeof d->ent);
	d->at += 9 + full + 1;
	d->ent.d_off = (off_t)d->at;
	return &d->ent;
}

int
closedir(DIR *d)
{
	free(d->names);
	free(d);
	return 0;
}

/* ---- signals ---- */

/* what signal and sigaction set (system.c) */
extern sighandler_t __xcc_sig[32];
extern int __xcc_sig_flags[32];
extern sigset_t __xcc_sig_mask[32];

int
sigaction(int s, const struct sigaction *restrict a, struct sigaction *restrict o)
{
	sighandler_t was;
	int was_flags;
	sigset_t was_mask;

	if (s <= 0 || s >= 32) {
		errno = EINVAL;
		return -1;
	}
	was = __xcc_sig[s];
	was_flags = __xcc_sig_flags[s];
	was_mask = __xcc_sig_mask[s];
	if (a != NULL) {
		uintptr_t fn = (a->sa_flags & SA_SIGINFO) ? (uintptr_t)a->sa_sigaction : (uintptr_t)a->sa_handler;
		long long r = proc_ret(__xcc_sys(XCC_SYS_SIGACTION_EX, s, (long long)fn, a->sa_flags,
		    (long long)(uint64_t)a->sa_mask.__val[0], 0, 0));

		if (r < 0)
			return -1;
		__xcc_sig[s] = (sighandler_t)fn;
		__xcc_sig_flags[s] = a->sa_flags;
		__xcc_sig_mask[s] = a->sa_mask;
	}
	if (o != NULL) {
		memset(o, 0, sizeof *o);
		o->sa_handler = was;
		o->sa_flags = was_flags;
		o->sa_mask = was_mask;
	}
	return 0;
}

int sigemptyset(sigset_t *m) { memset(m, 0, sizeof *m); return 0; }
int sigfillset(sigset_t *m) { memset(m, 0xFF, sizeof *m); return 0; }

static int
sig_bit(int s, unsigned long *bit)
{
	if (s <= 0 || s > 1024) {
		errno = EINVAL;
		return 0;
	}
	*bit = 1UL << ((s - 1) % 64);
	return 1;
}

int
sigaddset(sigset_t *m, int s)
{
	unsigned long b;

	if (!sig_bit(s, &b))
		return -1;
	m->__val[(s - 1) / 64] |= b;
	return 0;
}

int
sigdelset(sigset_t *m, int s)
{
	unsigned long b;

	if (!sig_bit(s, &b))
		return -1;
	m->__val[(s - 1) / 64] &= ~b;
	return 0;
}

int
sigismember(const sigset_t *m, int s)
{
	unsigned long b;

	if (!sig_bit(s, &b))
		return -1;
	return (m->__val[(s - 1) / 64] & b) != 0;
}

/* interval timers via sys 83 (ITIMER_REAL 0, ITIMER_VIRTUAL 1, ITIMER_PROF 2) */
int
getitimer(int w, struct itimerval *v)
{
	int64_t ov[4];

	if (v == NULL) {
		errno = EFAULT;
		return -1;
	}
	if (proc_ret(__xcc_sys(XCC_SYS_SETITIMER, (long long)w, 0, (long long)(uintptr_t)ov, 0, 0, 0)) < 0)
		return -1;
	v->it_interval.tv_sec = (time_t)ov[0];
	v->it_interval.tv_usec = (suseconds_t)ov[1];
	v->it_value.tv_sec = (time_t)ov[2];
	v->it_value.tv_usec = (suseconds_t)ov[3];
	return 0;
}

int
setitimer(int w, const struct itimerval *restrict v, struct itimerval *restrict o)
{
	int64_t nv[4], ov[4];

	if (v != NULL) {
		nv[0] = (int64_t)v->it_interval.tv_sec;
		nv[1] = (int64_t)v->it_interval.tv_usec;
		nv[2] = (int64_t)v->it_value.tv_sec;
		nv[3] = (int64_t)v->it_value.tv_usec;
	}
	if (proc_ret(__xcc_sys(XCC_SYS_SETITIMER, (long long)w, v ? (long long)(uintptr_t)nv : 0,
	    o ? (long long)(uintptr_t)ov : 0, 0, 0, 0)) < 0)
		return -1;
	if (o != NULL) {
		o->it_interval.tv_sec = (time_t)ov[0];
		o->it_interval.tv_usec = (suseconds_t)ov[1];
		o->it_value.tv_sec = (time_t)ov[2];
		o->it_value.tv_usec = (suseconds_t)ov[3];
	}
	return 0;
}

/* POSIX's _exit: the end with no handlers and no flush, as _Exit ([POSIX]) */
_Noreturn void _exit(int s) { _Exit(s); }

/* ---- auxv (sys 63) ---- */

unsigned long
getauxval(unsigned long type)
{
	long long r = __xcc_sys(XCC_SYS_GETAUXVAL, (long long)type, 0, 0, 0, 0, 0);

	if (r <= 0) {
		errno = ENOENT;
		return 0;
	}
	return (unsigned long)r;
}

/* ---- BSD sockets & resolver (B8, sys 64..79) ---- */

uint16_t
htons(uint16_t x)
{
#if __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__
	return x;
#else
	return (uint16_t)((x >> 8) | (x << 8));
#endif
}

uint16_t
ntohs(uint16_t x)
{
	return htons(x);
}

uint32_t
htonl(uint32_t x)
{
#if __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__
	return x;
#else
	return ((x & 0xffu) << 24) | ((x & 0xff00u) << 8) | ((x >> 8) & 0xff00u) | ((x >> 24) & 0xffu);
#endif
}

uint32_t
ntohl(uint32_t x)
{
	return htonl(x);
}

int
socket(int domain, int type, int protocol)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_SOCKET, domain, type, protocol, 0, 0, 0));
}

int
bind(int fd, const struct sockaddr *addr, socklen_t addrlen)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_BIND, fd, (long long)(uintptr_t)addr, (long long)addrlen, 0, 0, 0));
}

int
listen(int fd, int backlog)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_LISTEN, fd, backlog, 0, 0, 0, 0));
}

int
accept(int fd, struct sockaddr *restrict addr, socklen_t *restrict addrlen)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_ACCEPT, fd, (long long)(uintptr_t)addr, (long long)(uintptr_t)addrlen,
	    0, 0, 0));
}

int
connect(int fd, const struct sockaddr *addr, socklen_t addrlen)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_CONNECT, fd, (long long)(uintptr_t)addr, (long long)addrlen, 0, 0, 0));
}

ssize_t
sendto(int fd, const void *buf, size_t len, int flags, const struct sockaddr *addr, socklen_t addrlen)
{
	return (ssize_t)proc_ret(__xcc_sys(XCC_SYS_SENDTO, fd, (long long)(uintptr_t)buf, (long long)len, flags,
	    (long long)(uintptr_t)addr, (long long)addrlen));
}

ssize_t
send(int fd, const void *buf, size_t len, int flags)
{
	return sendto(fd, buf, len, flags, NULL, 0);
}

ssize_t
recvfrom(int fd, void *restrict buf, size_t len, int flags, struct sockaddr *restrict addr, socklen_t *restrict addrlen)
{
	return (ssize_t)proc_ret(__xcc_sys(XCC_SYS_RECVFROM, fd, (long long)(uintptr_t)buf, (long long)len, flags,
	    (long long)(uintptr_t)addr, (long long)(uintptr_t)addrlen));
}

ssize_t
recv(int fd, void *buf, size_t len, int flags)
{
	return recvfrom(fd, buf, len, flags, NULL, NULL);
}

ssize_t
sendmsg(int fd, const struct msghdr *msg, int flags)
{
	return (ssize_t)proc_ret(__xcc_sys(XCC_SYS_SENDMSG, fd, (long long)(uintptr_t)msg, flags, 0, 0, 0));
}

ssize_t
recvmsg(int fd, struct msghdr *msg, int flags)
{
	return (ssize_t)proc_ret(__xcc_sys(XCC_SYS_RECVMSG, fd, (long long)(uintptr_t)msg, flags, 0, 0, 0));
}

int
setsockopt(int fd, int level, int optname, const void *optval, socklen_t optlen)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_SETSOCKOPT, fd, level, optname, (long long)(uintptr_t)optval,
	    (long long)optlen, 0));
}

int
getsockopt(int fd, int level, int optname, void *restrict optval, socklen_t *restrict optlen)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_GETSOCKOPT, fd, level, optname, (long long)(uintptr_t)optval,
	    (long long)(uintptr_t)optlen, 0));
}

int
shutdown(int fd, int how)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_SHUTDOWN, fd, how, 0, 0, 0, 0));
}

int
getsockname(int fd, struct sockaddr *restrict addr, socklen_t *restrict addrlen)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_GETSOCKNAME, fd, (long long)(uintptr_t)addr,
	    (long long)(uintptr_t)addrlen, 0, 0, 0));
}

int
getpeername(int fd, struct sockaddr *restrict addr, socklen_t *restrict addrlen)
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_GETPEERNAME, fd, (long long)(uintptr_t)addr,
	    (long long)(uintptr_t)addrlen, 0, 0, 0));
}

int
socketpair(int domain, int type, int protocol, int sv[2])
{
	return (int)proc_ret(__xcc_sys(XCC_SYS_SOCKETPAIR, domain, type, protocol, (long long)(uintptr_t)sv, 0, 0));
}

static int
parse_ipv4(const char *s, uint8_t out[4])
{
	int i;

	for (i = 0; i < 4; i++) {
		unsigned v = 0;
		int nd = 0;

		if (*s < '0' || *s > '9')
			return 0;
		if (*s == '0' && s[1] >= '0' && s[1] <= '9')
			return 0;
		while (*s >= '0' && *s <= '9') {
			v = v * 10u + (unsigned)(*s++ - '0');
			if (++nd > 3 || v > 255u)
				return 0;
		}
		out[i] = (uint8_t)v;
		if (i < 3) {
			if (*s != '.')
				return 0;
			s++;
		}
	}
	return *s == '\0';
}

static int
hex_val(int c)
{
	if (c >= '0' && c <= '9') return c - '0';
	if (c >= 'a' && c <= 'f') return c - 'a' + 10;
	if (c >= 'A' && c <= 'F') return c - 'A' + 10;
	return -1;
}

static int
parse_ipv6(const char *s, uint8_t out[16])
{
	uint16_t words[8];
	int n = 0, dbl = -1;

	memset(words, 0, sizeof words);
	if (s[0] == ':' && s[1] == ':') {
		dbl = 0;
		s += 2;
		if (*s == '\0') {
			memset(out, 0, 16);
			return 1;
		}
	} else if (s[0] == ':') {
		return 0;
	}
	while (*s != '\0') {
		const char *p = s;
		unsigned v = 0;
		int nd = 0;

		if (n >= 8)
			return 0;
		/* Check for embedded IPv4 tail (e.g. ::ffff:127.0.0.1) */
		if (n <= 6) {
			uint8_t v4[4];

			if (parse_ipv4(s, v4)) {
				words[n++] = (uint16_t)(((unsigned)v4[0] << 8) | v4[1]);
				words[n++] = (uint16_t)(((unsigned)v4[2] << 8) | v4[3]);
				s += strlen(s);
				break;
			}
		}
		while (*p) {
			int d = hex_val((unsigned char)*p);

			if (d < 0)
				break;
			v = (v << 4) | (unsigned)d;
			if (++nd > 4)
				return 0;
			p++;
		}
		if (nd == 0)
			return 0;
		words[n++] = (uint16_t)v;
		s = p;
		if (*s == '\0')
			break;
		if (*s != ':')
			return 0;
		s++;
		if (*s == ':') {
			if (dbl >= 0)
				return 0;
			dbl = n;
			s++;
			if (*s == '\0')
				break;
		} else if (*s == '\0') {
			return 0;
		}
	}
	if (dbl < 0) {
		if (n != 8)
			return 0;
	} else {
		int gap = 8 - n, i;

		if (gap <= 0)
			return 0;
		for (i = n - 1; i >= dbl; i--)
			words[i + gap] = words[i];
		for (i = dbl; i < dbl + gap; i++)
			words[i] = 0;
	}
	{
		int i;

		for (i = 0; i < 8; i++) {
			out[2 * i] = (uint8_t)(words[i] >> 8);
			out[2 * i + 1] = (uint8_t)(words[i] & 0xffu);
		}
	}
	return 1;
}

int
inet_pton(int af, const char *restrict src, void *restrict dst)
{
	if (af == AF_INET)
		return parse_ipv4(src, (uint8_t *)dst);
	if (af == AF_INET6)
		return parse_ipv6(src, (uint8_t *)dst);
	errno = EAFNOSUPPORT;
	return -1;
}

const char *
inet_ntop(int af, const void *restrict src, char *restrict dst, socklen_t size)
{
	const uint8_t *b = src;
	char tmp[INET6_ADDRSTRLEN];
	size_t len;

	if (af == AF_INET) {
		snprintf(tmp, sizeof tmp, "%u.%u.%u.%u", b[0], b[1], b[2], b[3]);
	} else if (af == AF_INET6) {
		uint16_t w[8];
		int i, best_at = -1, best_len = 0, cur_at = -1, cur_len = 0;
		char *p = tmp;

		for (i = 0; i < 8; i++)
			w[i] = (uint16_t)(((unsigned)b[2 * i] << 8) | b[2 * i + 1]);
		for (i = 0; i < 8; i++) {
			if (w[i] == 0) {
				if (cur_at < 0) {
					cur_at = i;
					cur_len = 1;
				} else {
					cur_len++;
				}
				if (cur_len > best_len) {
					best_at = cur_at;
					best_len = cur_len;
				}
			} else {
				cur_at = -1;
				cur_len = 0;
			}
		}
		if (best_len < 2)
			best_at = -1;
		for (i = 0; i < 8; ) {
			if (i == best_at) {
				*p++ = ':';
				*p++ = ':';
				i += best_len;
				continue;
			}
			if (i > 0 && !(best_at >= 0 && i == best_at + best_len))
				*p++ = ':';
			p += snprintf(p, (size_t)(tmp + sizeof tmp - p), "%x", (unsigned)w[i]);
			i++;
		}
		*p = '\0';
	} else {
		errno = EAFNOSUPPORT;
		return NULL;
	}
	len = strlen(tmp) + 1;
	if ((size_t)size < len) {
		errno = ENOSPC;
		return NULL;
	}
	memcpy(dst, tmp, len);
	return dst;
}

in_addr_t
inet_addr(const char *cp)
{
	struct in_addr a;

	if (inet_pton(AF_INET, cp, &a) != 1)
		return INADDR_NONE;
	return a.s_addr;
}

char *
inet_ntoa(struct in_addr in)
{
	static char buf[INET_ADDRSTRLEN];

	(void)inet_ntop(AF_INET, &in, buf, sizeof buf);
	return buf;
}

int
getaddrinfo(const char *restrict node, const char *restrict service, const struct addrinfo *restrict hints,
            struct addrinfo **restrict res)
{
	struct {
		int32_t flags, family, socktype, protocol;
		uint32_t addrlen, pad;
		uint8_t addr[128];
	} recs[32];
	int32_t hbuf[4];
	long long n, i;
	struct addrinfo *head = NULL, **tail = &head;

	*res = NULL;
	if (hints != NULL) {
		hbuf[0] = hints->ai_flags;
		hbuf[1] = hints->ai_family;
		hbuf[2] = hints->ai_socktype;
		hbuf[3] = hints->ai_protocol;
	}
	n = __xcc_sys(XCC_SYS_GETADDRINFO, (long long)(uintptr_t)node, (long long)(uintptr_t)service,
	    hints ? (long long)(uintptr_t)hbuf : 0, (long long)(uintptr_t)recs, 32, 0);
	if (n < 0)
		return (int)n;
	if (n == 0)
		return EAI_NONAME;
	for (i = 0; i < n; i++) {
		struct addrinfo *ai = calloc(1, sizeof *ai + sizeof(struct sockaddr_storage));

		if (ai == NULL) {
			freeaddrinfo(head);
			return EAI_MEMORY;
		}
		ai->ai_flags = recs[i].flags;
		ai->ai_family = recs[i].family;
		ai->ai_socktype = recs[i].socktype;
		ai->ai_protocol = recs[i].protocol;
		ai->ai_addrlen = recs[i].addrlen;
		ai->ai_addr = (struct sockaddr *)(void *)(ai + 1);
		memcpy(ai->ai_addr, recs[i].addr, recs[i].addrlen <= 128 ? recs[i].addrlen : 128);
		*tail = ai;
		tail = &ai->ai_next;
	}
	*res = head;
	return 0;
}

void
freeaddrinfo(struct addrinfo *res)
{
	while (res != NULL) {
		struct addrinfo *next = res->ai_next;

		free(res);
		res = next;
	}
}

const char *
gai_strerror(int errcode)
{
	switch (errcode) {
	case 0: return "Success";
	case EAI_BADFLAGS: return "Bad value for ai_flags";
	case EAI_NONAME: return "Name or service not known";
	case EAI_AGAIN: return "Temporary failure in name resolution";
	case EAI_FAIL: return "Non-recoverable failure in name resolution";
	case EAI_NODATA: return "No address associated with hostname";
	case EAI_FAMILY: return "ai_family not supported";
	case EAI_SOCKTYPE: return "ai_socktype not supported";
	case EAI_SERVICE: return "Servname not supported for ai_socktype";
	case EAI_MEMORY: return "Memory allocation failure";
	case EAI_SYSTEM: return "System error";
	case EAI_OVERFLOW: return "Argument buffer overflow";
	default: return "Unknown error";
	}
}

int
getnameinfo(const struct sockaddr *restrict addr, socklen_t addrlen, char *restrict host, socklen_t hostlen,
            char *restrict serv, socklen_t servlen, int flags)
{
	uint16_t port = 0;

	(void)flags;
	if (addr == NULL)
		return EAI_FAIL;
	if (addr->sa_family == AF_INET) {
		const struct sockaddr_in *sin = (const struct sockaddr_in *)(const void *)addr;

		if (addrlen < sizeof *sin)
			return EAI_FAIL;
		port = ntohs(sin->sin_port);
		if (host != NULL && hostlen > 0) {
			if (inet_ntop(AF_INET, &sin->sin_addr, host, hostlen) == NULL)
				return EAI_OVERFLOW;
		}
	} else if (addr->sa_family == AF_INET6) {
		const struct sockaddr_in6 *sin6 = (const struct sockaddr_in6 *)(const void *)addr;

		if (addrlen < sizeof *sin6)
			return EAI_FAIL;
		port = ntohs(sin6->sin6_port);
		if (host != NULL && hostlen > 0) {
			if (inet_ntop(AF_INET6, &sin6->sin6_addr, host, hostlen) == NULL)
				return EAI_OVERFLOW;
		}
	} else {
		return EAI_FAMILY;
	}
	if (serv != NULL && servlen > 0) {
		int k = snprintf(serv, (size_t)servlen, "%u", (unsigned)port);

		if (k < 0 || (socklen_t)k >= servlen)
			return EAI_OVERFLOW;
	}
	return 0;
}

int
select(int nfds, fd_set *restrict rfds, fd_set *restrict wfds, fd_set *restrict efds, struct timeval *restrict tv)
{
	struct pollfd pfd[FD_SETSIZE];
	int n = 0, fd, timeout = -1, r, ready = 0;

	if (nfds < 0 || nfds > FD_SETSIZE) {
		errno = EINVAL;
		return -1;
	}
	if (tv != NULL) {
		if (tv->tv_sec < 0 || tv->tv_usec < 0 || tv->tv_usec >= 1000000) {
			errno = EINVAL;
			return -1;
		}
		{
			long long ms = (long long)tv->tv_sec * 1000 + (tv->tv_usec + 999) / 1000;

			timeout = ms > 0x7fffffffLL ? 0x7fffffff : (int)ms;
		}
	}
	for (fd = 0; fd < nfds; fd++) {
		short ev = 0;

		if (rfds && FD_ISSET(fd, rfds)) ev |= POLLIN;
		if (wfds && FD_ISSET(fd, wfds)) ev |= POLLOUT;
		if (efds && FD_ISSET(fd, efds)) ev |= POLLPRI;
		if (ev != 0) {
			pfd[n].fd = fd;
			pfd[n].events = ev;
			pfd[n].revents = 0;
			n++;
		}
	}
	r = poll(pfd, (nfds_t)n, timeout);
	if (r < 0)
		return -1;
	if (rfds) FD_ZERO(rfds);
	if (wfds) FD_ZERO(wfds);
	if (efds) FD_ZERO(efds);
	for (fd = 0; fd < n; fd++) {
		short rev = pfd[fd].revents;

		if (rev & POLLNVAL) {
			errno = EBADF;
			return -1;
		}
		if (rfds && (pfd[fd].events & POLLIN) && (rev & (POLLIN | POLLHUP | POLLERR))) {
			FD_SET(pfd[fd].fd, rfds);
			ready++;
		}
		if (wfds && (pfd[fd].events & POLLOUT) && (rev & (POLLOUT | POLLERR))) {
			FD_SET(pfd[fd].fd, wfds);
			ready++;
		}
		if (efds && (pfd[fd].events & POLLPRI) && (rev & POLLPRI)) {
			FD_SET(pfd[fd].fd, efds);
			ready++;
		}
	}
	return ready;
}

#ifndef SIG_SETMASK
#define SIG_SETMASK 2
#endif

int
pselect(int nfds, fd_set *restrict rfds, fd_set *restrict wfds, fd_set *restrict efds,
        const struct timespec *restrict ts, const sigset_t *restrict sigmask)
{
	struct timeval tv, *tvp = NULL;
	sigset_t old;
	int r;

	if (ts != NULL) {
		if (ts->tv_sec < 0 || ts->tv_nsec < 0 || ts->tv_nsec >= 1000000000L) {
			errno = EINVAL;
			return -1;
		}
		tv.tv_sec = ts->tv_sec;
		tv.tv_usec = (suseconds_t)((ts->tv_nsec + 999) / 1000);
		if (tv.tv_usec >= 1000000) {
			tv.tv_sec++;
			tv.tv_usec -= 1000000;
		}
		tvp = &tv;
	}
	if (sigmask != NULL)
		sigprocmask(SIG_SETMASK, sigmask, &old);
	r = select(nfds, rfds, wfds, efds, tvp);
	if (sigmask != NULL) {
		int e = errno;

		sigprocmask(SIG_SETMASK, &old, NULL);
		errno = e;
	}
	return r;
}

/* Enumerate IPv4 network interfaces via Linux SIOCGIFCONF / SIOCGIFFLAGS / SIOCGIFNETMASK ioctls */
struct xcc_ifreq {
	char ifr_name[IFNAMSIZ];
	union {
		struct sockaddr ifr_addr;
		short ifr_flags;
		char ifr_pad[24];
	} u;
};

struct xcc_ifconf {
	int ifc_len;
	int ifc_pad;
	struct xcc_ifreq *ifc_req;
};

int
getifaddrs(struct ifaddrs **ifap)
{
	struct xcc_ifreq reqs[64];
	struct xcc_ifconf ifc;
	struct ifaddrs *head = NULL, **tail = &head;
	int fd, i, n;

	*ifap = NULL;
	fd = socket(AF_INET, SOCK_DGRAM, 0);
	if (fd < 0)
		return -1;
	memset(&ifc, 0, sizeof ifc);
	ifc.ifc_len = (int)sizeof reqs;
	ifc.ifc_req = reqs;
	if (ioctl(fd, 0x8912UL, &ifc) < 0) { /* SIOCGIFCONF */
		int e = errno;

		close(fd);
		errno = e;
		return -1;
	}
	n = ifc.ifc_len / (int)sizeof reqs[0];
	for (i = 0; i < n; i++) {
		struct ifaddrs *ent;
		struct xcc_ifreq q;
		char *namep;
		struct sockaddr *addrp, *maskp;

		ent = calloc(1, sizeof *ent + IFNAMSIZ + 2 * sizeof(struct sockaddr_storage));
		if (ent == NULL) {
			close(fd);
			freeifaddrs(head);
			errno = ENOMEM;
			return -1;
		}
		namep = (char *)(void *)(ent + 1);
		addrp = (struct sockaddr *)(void *)(namep + IFNAMSIZ);
		maskp = (struct sockaddr *)(void *)((char *)addrp + sizeof(struct sockaddr_storage));
		memcpy(namep, reqs[i].ifr_name, IFNAMSIZ - 1);
		namep[IFNAMSIZ - 1] = '\0';
		ent->ifa_name = namep;
		memcpy(addrp, &reqs[i].u.ifr_addr, sizeof(struct sockaddr));
		ent->ifa_addr = addrp;

		memset(&q, 0, sizeof q);
		memcpy(q.ifr_name, namep, IFNAMSIZ);
		if (ioctl(fd, 0x8913UL, &q) == 0) /* SIOCGIFFLAGS */
			ent->ifa_flags = (unsigned short)q.u.ifr_flags;

		memset(&q, 0, sizeof q);
		memcpy(q.ifr_name, namep, IFNAMSIZ);
		if (ioctl(fd, 0x891bUL, &q) == 0) { /* SIOCGIFNETMASK */
			memcpy(maskp, &q.u.ifr_addr, sizeof(struct sockaddr));
			ent->ifa_netmask = maskp;
		}
		*tail = ent;
		tail = &ent->ifa_next;
	}
	close(fd);
	*ifap = head;
	return 0;
}

void
freeifaddrs(struct ifaddrs *ifa)
{
	while (ifa != NULL) {
		struct ifaddrs *next = ifa->ifa_next;

		free(ifa);
		ifa = next;
	}
}
