;;;; chead.lisp - the C headers that the Unix systems share, over those of the C standard.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What [POSIX] and the BSDs add to xcc's headers (tools/xcc/src/ppdata.lisp): a header of their own, or more of one
;;;; of C's. The values and layouts are those of Linux on x86-64, in which the bitcode's system calls answer
;;;; (src/isa/cbc/sys.lisp); each host's resolute turns them into its own. The functions are in libc/ and stdio.lisp.

(in-package :os.cc)

(defcc-header unix "strings.h"
  "#include <stddef.h>
int strcasecmp(const char *a, const char *b); int strncasecmp(const char *a, const char *b, size_t n); int ffs(int i);
")

(defcc-header unix "sys/types.h"
  "#include <stddef.h>
#include <xcc/time_t.h>
typedef long ssize_t; typedef long off_t; typedef int pid_t; typedef unsigned mode_t; typedef unsigned uid_t; typedef unsigned gid_t; typedef int clockid_t; typedef long suseconds_t; typedef unsigned long dev_t; typedef unsigned long ino_t; typedef unsigned long nlink_t; typedef long blksize_t; typedef long blkcnt_t; typedef int key_t;
#ifdef __FreeBSD__
/* FreeBSD sys/types.h encodes dev_t as MMMmmmMm, one letter per byte. */
#define major(d) __major(d)
static inline unsigned __major(dev_t d) { return ((d >> 32) & 0xffffff00u) | ((d >> 8) & 255u); }
#define minor(d) __minor(d)
static inline unsigned __minor(dev_t d) { return ((d >> 24) & 0xff00u) | (d & 0xffff00ffu); }
#define makedev(a, b) __makedev((a), (b))
static inline dev_t __makedev(unsigned a, unsigned b) {
 return ((dev_t)(a & 0xffffff00u) << 32) | ((a & 255u) << 8) | ((dev_t)(b & 0xff00u) << 24) | (b & 0xffff00ffu);
}
#endif
")

(defcc-header unix "unistd.h"
  "#include <sys/types.h>
ssize_t read(int fd, void *b, size_t n); ssize_t write(int fd, const void *b, size_t n); ssize_t pread(int fd, void *b, size_t n, off_t o); ssize_t pwrite(int fd, const void *b, size_t n, off_t o); int close(int fd); off_t lseek(int fd, off_t o, int w); int ftruncate(int fd, off_t l); int truncate(const char *p, off_t l); int fsync(int fd); int fdatasync(int fd); int pipe(int fd[2]); int dup(int fd); int dup2(int a, int b); pid_t fork(void); int execv(const char *p, char *const a[]); int execvp(const char *f, char *const a[]); _Noreturn void _exit(int s); pid_t getpid(void); int gethostname(char *b, size_t n); pid_t getppid(void); uid_t getuid(void); int pause(void); int setpgid(pid_t p, pid_t g); uid_t geteuid(void); gid_t getgid(void); gid_t getegid(void); int isatty(int fd); int access(const char *p, int m); int unlink(const char *p); int chown(const char *p, uid_t u, gid_t g); int fchown(int fd, uid_t u, gid_t g); int lchown(const char *p, uid_t u, gid_t g); int rmdir(const char *p); int chdir(const char *p); char *getcwd(char *b, size_t n); ssize_t readlink(const char *__restrict p, char *__restrict b, size_t n); int symlink(const char *to, const char *p); unsigned sleep(unsigned s); int usleep(unsigned u); long sysconf(int n); long pathconf(const char *p, int n); long fpathconf(int fd, int n); long syscall(long n, ...); unsigned alarm(unsigned s);
#define _SC_PAGESIZE 30
#define _SC_PAGE_SIZE 30
#define _SC_NPROCESSORS_ONLN 84
#define _PC_NAME_MAX 3
#define _PC_PATH_MAX 4
#define STDIN_FILENO 0
#define STDOUT_FILENO 1
#define STDERR_FILENO 2
#define F_OK 0
#define X_OK 1
#define W_OK 2
#define R_OK 4
#define SEEK_SET 0
#define SEEK_CUR 1
#define SEEK_END 2
#define SEEK_DATA 3
#define SEEK_HOLE 4
")

(defcc-header unix "sys/time.h"
  "#include <sys/types.h>
struct timeval { time_t tv_sec; suseconds_t tv_usec; }; struct itimerval { struct timeval it_interval, it_value; }; int getitimer(int w, struct itimerval *v); int setitimer(int w, const struct itimerval *__restrict v, struct itimerval *__restrict o); int gettimeofday(struct timeval *__restrict t, void *__restrict zone);
#define ITIMER_REAL 0
#define ITIMER_VIRTUAL 1
#define ITIMER_PROF 2
")

(defcc-header unix "pthread.h"
  "#include <time.h>
typedef unsigned long pthread_t; typedef union { char __size[56]; long __align; } pthread_attr_t; typedef union { char __size[40]; long __align; } pthread_mutex_t; typedef union { char __size[48]; long long __align; } pthread_cond_t; typedef union { char __size[4]; int __align; } pthread_mutexattr_t; typedef union { char __size[4]; int __align; } pthread_condattr_t; typedef int pthread_once_t; typedef unsigned pthread_key_t; int pthread_create(pthread_t *__restrict t, const pthread_attr_t *__restrict a, void *(*f)(void *), void *__restrict arg); int pthread_join(pthread_t t, void **r); int pthread_detach(pthread_t t); pthread_t pthread_self(void); int pthread_equal(pthread_t a, pthread_t b); int pthread_attr_init(pthread_attr_t *a); int pthread_attr_destroy(pthread_attr_t *a); int pthread_attr_setdetachstate(pthread_attr_t *a, int s); int pthread_attr_setstacksize(pthread_attr_t *a, size_t n); int pthread_mutex_init(pthread_mutex_t *__restrict m, const pthread_mutexattr_t *__restrict a); int pthread_mutex_destroy(pthread_mutex_t *m); int pthread_mutex_lock(pthread_mutex_t *m); int pthread_mutex_trylock(pthread_mutex_t *m); int pthread_mutex_unlock(pthread_mutex_t *m); int pthread_mutexattr_init(pthread_mutexattr_t *a); int pthread_mutexattr_destroy(pthread_mutexattr_t *a); int pthread_mutexattr_settype(pthread_mutexattr_t *a, int t); int pthread_cond_init(pthread_cond_t *__restrict c, const pthread_condattr_t *__restrict a); int pthread_cond_destroy(pthread_cond_t *c); int pthread_cond_wait(pthread_cond_t *__restrict c, pthread_mutex_t *__restrict m); int pthread_cond_timedwait(pthread_cond_t *__restrict c, pthread_mutex_t *__restrict m, const struct timespec *__restrict t); int pthread_cond_signal(pthread_cond_t *c); int pthread_cond_broadcast(pthread_cond_t *c); int pthread_condattr_init(pthread_condattr_t *a); int pthread_condattr_destroy(pthread_condattr_t *a); int pthread_condattr_setclock(pthread_condattr_t *a, clockid_t c); int pthread_condattr_getclock(const pthread_condattr_t *__restrict a, clockid_t *__restrict c); int pthread_once(pthread_once_t *o, void (*f)(void)); int pthread_atfork(void (*prepare)(void), void (*parent)(void), void (*child)(void)); int pthread_key_create(pthread_key_t *k, void (*dtor)(void *)); int pthread_key_delete(pthread_key_t k); void *pthread_getspecific(pthread_key_t k); int pthread_setspecific(pthread_key_t k, const void *v);
#define PTHREAD_MUTEX_INITIALIZER {{0}}
#define PTHREAD_COND_INITIALIZER {{0}}
#define PTHREAD_ONCE_INIT 0
#define PTHREAD_CREATE_JOINABLE 0
#define PTHREAD_CREATE_DETACHED 1
")

(defcc-header unix "fcntl.h"
  "#include <sys/types.h>
int open(const char *p, int f, ...); int openat(int dfd, const char *p, int f, ...); int fcntl(int fd, int c, ...);
#define O_RDONLY 0
#define O_WRONLY 1
#define O_RDWR 2
#define O_ACCMODE 3
#define O_CREAT 0100
#define O_EXCL 0200
#define O_TRUNC 01000
#define O_APPEND 02000
#define O_NONBLOCK 04000
#define O_CLOEXEC 02000000
#define F_DUPFD 0
#define F_GETFD 1
#define F_SETFD 2
#define F_GETFL 3
#define F_SETFL 4
#define F_DUPFD_CLOEXEC 1030
#define FD_CLOEXEC 1
#define F_ADD_SEALS 1033
#define F_GET_SEALS 1034
#define F_SEAL_SEAL 1
#define F_SEAL_SHRINK 2
#define F_SEAL_GROW 4
#define F_SEAL_WRITE 8
#define AT_FDCWD (-100)
#define AT_SYMLINK_NOFOLLOW 0x100
#define AT_REMOVEDIR 0x200
#ifndef UTIME_NOW
#define UTIME_NOW 0x3fffffff
#define UTIME_OMIT 0x3ffffffe
#endif
")

(defcc-header unix "sys/stat.h"
  "#include <time.h>
struct stat { dev_t st_dev; ino_t st_ino; nlink_t st_nlink; mode_t st_mode; uid_t st_uid; gid_t st_gid; int __pad0; dev_t st_rdev; off_t st_size; blksize_t st_blksize; blkcnt_t st_blocks; struct timespec st_atim, st_mtim, st_ctim; long __unused[3]; }; int stat(const char *__restrict p, struct stat *__restrict b); int lstat(const char *__restrict p, struct stat *__restrict b); int fstat(int fd, struct stat *b); int fstatat(int dfd, const char *__restrict p, struct stat *__restrict b, int f); int mkdir(const char *p, mode_t m); mode_t umask(mode_t m); int chmod(const char *p, mode_t m); int fchmod(int fd, mode_t m); int futimens(int fd, const struct timespec t[2]); int utimensat(int dfd, const char *p, const struct timespec t[2], int f);
#define st_atime st_atim.tv_sec
#define st_mtime st_mtim.tv_sec
#define st_ctime st_ctim.tv_sec
#ifdef __APPLE__
#define st_atimespec st_atim
#define st_mtimespec st_mtim
#define st_ctimespec st_ctim
#endif
#define S_IFMT 0170000
#define S_IFIFO 0010000
#define S_IFCHR 0020000
#define S_IFDIR 0040000
#define S_IFBLK 0060000
#define S_IFREG 0100000
#define S_IFLNK 0120000
#define S_IFSOCK 0140000
#define S_ISFIFO(m) (((m) & S_IFMT) == S_IFIFO)
#define S_ISCHR(m) (((m) & S_IFMT) == S_IFCHR)
#define S_ISDIR(m) (((m) & S_IFMT) == S_IFDIR)
#define S_ISBLK(m) (((m) & S_IFMT) == S_IFBLK)
#define S_ISREG(m) (((m) & S_IFMT) == S_IFREG)
#define S_ISLNK(m) (((m) & S_IFMT) == S_IFLNK)
#define S_ISSOCK(m) (((m) & S_IFMT) == S_IFSOCK)
#define S_IRWXU 0700
#define S_IRUSR 0400
#define S_IWUSR 0200
#define S_IXUSR 0100
#define S_IRWXG 0070
#define S_IRGRP 0040
#define S_IWGRP 0020
#define S_IXGRP 0010
#define S_IRWXO 0007
#define S_IROTH 0004
#define S_IWOTH 0002
#define S_IXOTH 0001
#ifndef UTIME_NOW
#define UTIME_NOW 0x3fffffff
#define UTIME_OMIT 0x3ffffffe
#endif
")

(defcc-header unix "dirent.h"
  "#include <sys/types.h>
typedef struct __dirstream DIR; struct dirent { ino_t d_ino; off_t d_off; unsigned short d_reclen; unsigned char d_type; char d_name[256]; }; DIR *opendir(const char *p); struct dirent *readdir(DIR *d); int closedir(DIR *d);
#define DT_UNKNOWN 0
#define DT_FIFO 1
#define DT_CHR 2
#define DT_DIR 4
#define DT_BLK 6
#define DT_REG 8
#define DT_LNK 10
#define DT_SOCK 12
#define DT_WHT 14
")

(defcc-header unix "sys/un.h"
  "#include <sys/socket.h>
struct sockaddr_un { sa_family_t sun_family; char sun_path[108]; };
")

(defcc-header unix "sys/uio.h"
  "#include <sys/socket.h>
")

(defcc-header unix "sys/ipc.h"
  "#include <sys/types.h>
#define IPC_PRIVATE ((key_t)0)
#define IPC_CREAT 01000
#define IPC_EXCL 02000
#define IPC_RMID 0
")

(defcc-header unix "sys/shm.h"
  "#include <sys/ipc.h>
struct shmid_ds; int shmget(key_t k, size_t n, int f); void *shmat(int id, const void *a, int f); int shmdt(const void *a); int shmctl(int id, int c, struct shmid_ds *b);
#define SHM_RDONLY 010000
")

(defcc-header unix "sys/times.h"
  "#include <time.h>
struct tms { clock_t tms_utime, tms_stime, tms_cutime, tms_cstime; };
")

(defcc-header unix "sys/wait.h"
  "#include <sys/types.h>
pid_t wait(int *s); pid_t waitpid(pid_t p, int *s, int o);
#define WNOHANG 1
#define WEXITSTATUS(s) (((s) & 0xff00) >> 8)
#define WTERMSIG(s) ((s) & 0x7f)
#define WIFEXITED(s) (WTERMSIG(s) == 0)
#define WIFSIGNALED(s) (((signed char)(((s) & 0x7f) + 1) >> 1) > 0)
")

(defcc-header unix "sys/mman.h"
  "#include <sys/types.h>
void *mmap(void *a, size_t n, int p, int f, int fd, off_t o); int munmap(void *a, size_t n); int mprotect(void *a, size_t n, int p); int mincore(void *a, size_t n, unsigned char *v); int memfd_create(const char *name, unsigned int flags); int madvise(void *a, size_t n, int adv); int msync(void *a, size_t n, int f); int mlock(const void *a, size_t n); int munlock(const void *a, size_t n); int shm_open(const char *name, int f, mode_t m); int shm_unlink(const char *name);
#define PROT_NONE 0
#define PROT_READ 1
#define PROT_WRITE 2
#define PROT_EXEC 4
#define MAP_SHARED 1
#define MAP_PRIVATE 2
#define MAP_FIXED 0x10
#define MAP_ANONYMOUS 0x20
#define MAP_ANON MAP_ANONYMOUS
#define MAP_NORESERVE 0x4000
#define MAP_POPULATE 0x8000
#define MAP_FIXED_NOREPLACE 0x100000
#define MAP_FAILED ((void *)-1)
#define MFD_CLOEXEC 0x1
#define MFD_ALLOW_SEALING 0x2
#define MADV_NORMAL 0
#define MADV_RANDOM 1
#define MADV_SEQUENTIAL 2
#define MADV_WILLNEED 3
#define MADV_DONTNEED 4
")

(defcc-header unix "sys/resource.h"
  "#include <sys/types.h>
#ifdef __FreeBSD__
#include <sys/time.h>
#define RUSAGE_SELF 0
#define RUSAGE_CHILDREN (-1)
struct rusage {
 struct timeval ru_utime, ru_stime;
 long ru_maxrss, ru_ixrss, ru_idrss, ru_isrss, ru_minflt, ru_majflt, ru_nswap;
 long ru_inblock, ru_oublock, ru_msgsnd, ru_msgrcv, ru_nsignals, ru_nvcsw, ru_nivcsw;
};
int getrusage(int who, struct rusage *usage);
#endif
typedef unsigned long rlim_t; struct rlimit { rlim_t rlim_cur, rlim_max; }; int getrlimit(int r, struct rlimit *l); int setrlimit(int r, const struct rlimit *l);
#define RLIMIT_CPU 0
#define RLIMIT_FSIZE 1
#define RLIMIT_DATA 2
#define RLIMIT_STACK 3
#define RLIMIT_CORE 4
#define RLIMIT_NOFILE 7
#define RLIMIT_AS 9
#define RLIM_INFINITY (~0UL)
#define RLIM_SAVED_CUR RLIM_INFINITY
#define RLIM_SAVED_MAX RLIM_INFINITY
")

(defcc-header unix "poll.h"
  "struct pollfd { int fd; short events, revents; }; typedef unsigned long nfds_t; int poll(struct pollfd *f, nfds_t n, int t);
#define POLLIN 1
#define POLLPRI 2
#define POLLOUT 4
#define POLLERR 8
#define POLLHUP 16
#define POLLNVAL 32
")

(defcc-header unix "dlfcn.h"
  "void *dlopen(const char *f, int m); void *dlsym(void *__restrict h, const char *__restrict s); int dlclose(void *h); char *dlerror(void);
#define RTLD_LAZY 1
#define RTLD_NOW 2
#define RTLD_GLOBAL 0x100
#define RTLD_NEXT ((void *)-1L)
#define RTLD_DEFAULT ((void *)0)
")

(defcc-header unix "sys/sysctl.h"
  "#include <stddef.h>
#ifdef __FreeBSD__
#define CTL_KERN 1
#define KERN_PROC 14
#define KERN_PROC_PATHNAME 12
#endif
int sysctl(const int *name, unsigned int namelen, void *oldp, size_t *oldlenp, const void *newp, size_t newlen);
int sysctlbyname(const char *name, void *oldp, size_t *oldlenp, const void *newp, size_t newlen);
")

(defcc-header unix "ftw.h"
  "#include <sys/stat.h>
struct FTW { int base; int level; }; int ftw(const char *p, int (*fn)(const char *, const struct stat *, int), int n); int nftw(const char *p, int (*fn)(const char *, const struct stat *, int, struct FTW *), int n, int f);
#define FTW_F 0
#define FTW_D 1
#define FTW_DNR 2
#define FTW_NS 3
#define FTW_SL 4
#define FTW_DP 5
#define FTW_SLN 6
#define FTW_PHYS 1
#define FTW_MOUNT 2
#define FTW_CHDIR 4
#define FTW_DEPTH 8
")

(defcc-header unix "fnmatch.h"
  "int fnmatch(const char *pattern, const char *string, int flags);
#define FNM_NOMATCH 1
#define FNM_PATHNAME 1
#define FNM_NOESCAPE 2
#define FNM_PERIOD 4
")

(defcc-header unix "glob.h"
  "#include <stddef.h>
typedef struct { size_t gl_pathc; char **gl_pathv; size_t gl_offs; } glob_t; int glob(const char *__restrict pattern, int flags, int (*err)(const char *path, int e), glob_t *__restrict g); void globfree(glob_t *g);
#define GLOB_ERR 1
#define GLOB_MARK 2
#define GLOB_NOSORT 4
#define GLOB_DOOFFS 8
#define GLOB_NOCHECK 16
#define GLOB_APPEND 32
#define GLOB_NOESCAPE 64
#define GLOB_NOSPACE 1
#define GLOB_ABORTED 2
#define GLOB_NOMATCH 3
")

(defcc-header unix "sys/utsname.h"
  "struct utsname { char sysname[65]; char nodename[65]; char release[65]; char version[65]; char machine[65]; char domainname[65]; }; int uname(struct utsname *u);
")

(defcc-header unix "sched.h"
  "#include <sys/types.h>
typedef struct { unsigned long __bits[16]; } cpu_set_t; int sched_yield(void); int sched_setaffinity(pid_t pid, size_t cpusetsize, const cpu_set_t *mask); int sched_getaffinity(pid_t pid, size_t cpusetsize, cpu_set_t *mask);
#define CPU_SETSIZE 1024
#define CPU_ZERO(s) do { size_t __i; for (__i = 0; __i < 16; __i++) (s)->__bits[__i] = 0; } while (0)
#define CPU_SET(c, s) ((s)->__bits[(size_t)(c) / (8 * sizeof(unsigned long))] |= 1UL << ((size_t)(c) % (8 * sizeof(unsigned long))))
#define CPU_CLR(c, s) ((s)->__bits[(size_t)(c) / (8 * sizeof(unsigned long))] &= ~(1UL << ((size_t)(c) % (8 * sizeof(unsigned long)))))
#define CPU_ISSET(c, s) (((s)->__bits[(size_t)(c) / (8 * sizeof(unsigned long))] >> ((size_t)(c) % (8 * sizeof(unsigned long)))) & 1UL)
")

(defcc-header unix "sys/file.h"
  "#define LOCK_SH 1
#define LOCK_EX 2
#define LOCK_NB 4
#define LOCK_UN 8
int flock(int fd, int op);
")

(defcc-header unix "sys/ioctl.h"
  "int ioctl(int fd, unsigned long req, ...);
#define FIONREAD 0x541b
#define FIONBIO 0x5421
#define _IOC_NRBITS 8
#define _IOC_TYPEBITS 8
#define _IOC_SIZEBITS 14
#define _IOC_DIRBITS 2
#define _IOC_NRMASK ((1 << _IOC_NRBITS) - 1)
#define _IOC_TYPEMASK ((1 << _IOC_TYPEBITS) - 1)
#define _IOC_SIZEMASK ((1 << _IOC_SIZEBITS) - 1)
#define _IOC_DIRMASK ((1 << _IOC_DIRBITS) - 1)
#define _IOC_NRSHIFT 0
#define _IOC_TYPESHIFT 8
#define _IOC_SIZESHIFT 16
#define _IOC_DIRSHIFT 30
#define _IOC_NONE 0U
#define _IOC_WRITE 1U
#define _IOC_READ 2U
#define _IOC(dir, type, nr, size) (((dir) << _IOC_DIRSHIFT) | ((type) << _IOC_TYPESHIFT) | ((nr) << _IOC_NRSHIFT) | ((size) << _IOC_SIZESHIFT))
#define _IOC_TYPECHECK(t) (sizeof(t))
#define _IO(type, nr) _IOC(_IOC_NONE, (type), (nr), 0)
#define _IOR(type, nr, argtype) _IOC(_IOC_READ, (type), (nr), _IOC_TYPECHECK(argtype))
#define _IOW(type, nr, argtype) _IOC(_IOC_WRITE, (type), (nr), _IOC_TYPECHECK(argtype))
#define _IOWR(type, nr, argtype) _IOC(_IOC_READ | _IOC_WRITE, (type), (nr), _IOC_TYPECHECK(argtype))
#define _IOC_DIR(nr) (((nr) >> _IOC_DIRSHIFT) & _IOC_DIRMASK)
#define _IOC_TYPE(nr) (((nr) >> _IOC_TYPESHIFT) & _IOC_TYPEMASK)
#define _IOC_NR(nr) (((nr) >> _IOC_NRSHIFT) & _IOC_NRMASK)
#define _IOC_SIZE(nr) (((nr) >> _IOC_SIZESHIFT) & _IOC_SIZEMASK)
")

(defcc-header unix "sys/select.h"
  "#include <sys/time.h>
#include <signal.h>
typedef struct { unsigned long fds_bits[16]; } fd_set; int select(int nfds, fd_set *__restrict r, fd_set *__restrict w, fd_set *__restrict e, struct timeval *__restrict tv); int pselect(int nfds, fd_set *__restrict r, fd_set *__restrict w, fd_set *__restrict e, const struct timespec *__restrict ts, const sigset_t *__restrict sm);
#define FD_SETSIZE 1024
#define FD_ZERO(s) do { unsigned __i; for (__i = 0; __i < 16; __i++) (s)->fds_bits[__i] = 0; } while (0)
#define FD_SET(d, s) ((s)->fds_bits[(unsigned)(d) / (8 * sizeof(unsigned long))] |= 1UL << ((unsigned)(d) % (8 * sizeof(unsigned long))))
#define FD_CLR(d, s) ((s)->fds_bits[(unsigned)(d) / (8 * sizeof(unsigned long))] &= ~(1UL << ((unsigned)(d) % (8 * sizeof(unsigned long)))))
#define FD_ISSET(d, s) (((s)->fds_bits[(unsigned)(d) / (8 * sizeof(unsigned long))] >> ((unsigned)(d) % (8 * sizeof(unsigned long)))) & 1UL)
")

(defcc-header unix "sys/socket.h"
  "#include <sys/types.h>
#include <stdint.h>
typedef unsigned int socklen_t; typedef unsigned short sa_family_t; struct sockaddr { sa_family_t sa_family; char sa_data[14]; }; struct sockaddr_storage { sa_family_t ss_family; char __ss_padding[118]; unsigned long __ss_align; }; struct iovec { void *iov_base; size_t iov_len; }; struct msghdr { void *msg_name; socklen_t msg_namelen; struct iovec *msg_iov; size_t msg_iovlen; void *msg_control; size_t msg_controllen; int msg_flags; }; struct linger { int l_onoff; int l_linger; }; int socket(int d, int t, int p); int bind(int fd, const struct sockaddr *a, socklen_t n); int listen(int fd, int b); int accept(int fd, struct sockaddr *__restrict a, socklen_t *__restrict n); int connect(int fd, const struct sockaddr *a, socklen_t n); ssize_t send(int fd, const void *b, size_t n, int f); ssize_t recv(int fd, void *b, size_t n, int f); ssize_t sendto(int fd, const void *b, size_t n, int f, const struct sockaddr *a, socklen_t al); ssize_t recvfrom(int fd, void *__restrict b, size_t n, int f, struct sockaddr *__restrict a, socklen_t *__restrict al); ssize_t sendmsg(int fd, const struct msghdr *m, int f); ssize_t recvmsg(int fd, struct msghdr *m, int f); int shutdown(int fd, int how); int setsockopt(int fd, int lvl, int opt, const void *v, socklen_t n); int getsockopt(int fd, int lvl, int opt, void *__restrict v, socklen_t *__restrict n); int getsockname(int fd, struct sockaddr *__restrict a, socklen_t *__restrict n); int getpeername(int fd, struct sockaddr *__restrict a, socklen_t *__restrict n); int socketpair(int d, int t, int p, int sv[2]);
#define AF_UNSPEC 0
#define AF_UNIX 1
#define AF_LOCAL 1
#define AF_INET 2
#define AF_INET6 10
#define PF_UNSPEC AF_UNSPEC
#define PF_UNIX AF_UNIX
#define PF_LOCAL AF_LOCAL
#define PF_INET AF_INET
#define PF_INET6 AF_INET6
#define SOCK_STREAM 1
#define SOCK_DGRAM 2
#define SOCK_RAW 3
#define SOCK_SEQPACKET 5
#define SOCK_NONBLOCK 0x800
#define SOCK_CLOEXEC 0x80000
#define SOL_SOCKET 1
#define SO_DEBUG 1
#define SO_REUSEADDR 2
#define SO_TYPE 3
#define SO_ERROR 4
#define SO_DONTROUTE 5
#define SO_BROADCAST 6
#define SO_SNDBUF 7
#define SO_RCVBUF 8
#define SO_KEEPALIVE 9
#define SO_OOBINLINE 10
#define SO_LINGER 13
#define SO_REUSEPORT 15
#define SO_RCVLOWAT 18
#define SO_SNDLOWAT 19
#define SO_RCVTIMEO 20
#define SO_SNDTIMEO 21
#define MSG_OOB 0x1
#define MSG_PEEK 0x2
#define MSG_DONTROUTE 0x4
#define MSG_DONTWAIT 0x40
#define MSG_WAITALL 0x100
#define MSG_NOSIGNAL 0x4000
#define MSG_CMSG_CLOEXEC 0x40000000
#define SHUT_RD 0
#define SHUT_WR 1
#define SHUT_RDWR 2
#define SCM_RIGHTS 1
struct cmsghdr { size_t cmsg_len; int cmsg_level; int cmsg_type; };
#define CMSG_ALIGN(n) (((n) + 7) & ~(size_t)7)
#define CMSG_LEN(n) (sizeof(struct cmsghdr) + (n))
#define CMSG_SPACE(n) (sizeof(struct cmsghdr) + CMSG_ALIGN(n))
#define CMSG_DATA(c) ((unsigned char *)((struct cmsghdr *)(c) + 1))
#define CMSG_FIRSTHDR(m) ((m)->msg_controllen >= sizeof(struct cmsghdr) ? (struct cmsghdr *)(m)->msg_control : (struct cmsghdr *)0)
#define CMSG_NXTHDR(m, c) ((c)->cmsg_len < sizeof(struct cmsghdr) || (size_t)((char *)(m)->msg_control + (m)->msg_controllen - (char *)(c)) < CMSG_ALIGN((c)->cmsg_len) + sizeof(struct cmsghdr) ? (struct cmsghdr *)0 : (struct cmsghdr *)((char *)(c) + CMSG_ALIGN((c)->cmsg_len)))
")

(defcc-header unix "netinet/in.h"
  "#include <sys/socket.h>
typedef uint16_t in_port_t; typedef uint32_t in_addr_t; struct in_addr { in_addr_t s_addr; }; struct sockaddr_in { sa_family_t sin_family; in_port_t sin_port; struct in_addr sin_addr; unsigned char sin_zero[8]; }; struct in6_addr { union { uint8_t __u6_addr8[16]; uint16_t __u6_addr16[8]; uint32_t __u6_addr32[4]; } __in6_u; }; struct sockaddr_in6 { sa_family_t sin6_family; in_port_t sin6_port; uint32_t sin6_flowinfo; struct in6_addr sin6_addr; uint32_t sin6_scope_id; }; struct ip_mreq { struct in_addr imr_multiaddr; struct in_addr imr_interface; }; uint32_t htonl(uint32_t x); uint16_t htons(uint16_t x); uint32_t ntohl(uint32_t x); uint16_t ntohs(uint16_t x);
#define s6_addr __in6_u.__u6_addr8
#define IPPROTO_IP 0
#define IPPROTO_ICMP 1
#define IPPROTO_TCP 6
#define IPPROTO_UDP 17
#define IPPROTO_IPV6 41
#define IPPROTO_ICMPV6 58
#define IPPROTO_RAW 255
#define IP_TOS 1
#define IP_TTL 2
#define IP_MULTICAST_IF 32
#define IP_MULTICAST_TTL 33
#define IP_MULTICAST_LOOP 34
#define IP_ADD_MEMBERSHIP 35
#define IP_DROP_MEMBERSHIP 36
#define IPV6_UNICAST_HOPS 16
#define IPV6_MULTICAST_HOPS 18
#define IPV6_MULTICAST_LOOP 19
#define IPV6_V6ONLY 26
#define INADDR_ANY 0U
#define INADDR_BROADCAST 0xffffffffU
#define INADDR_LOOPBACK 0x7f000001U
#define INADDR_NONE 0xffffffffU
#define INET_ADDRSTRLEN 16
#define INET6_ADDRSTRLEN 46
")

(defcc-header unix "netinet/tcp.h"
  "#define TCP_NODELAY 1
")

(defcc-header unix "arpa/inet.h"
  "#include <netinet/in.h>
in_addr_t inet_addr(const char *cp); char *inet_ntoa(struct in_addr in); int inet_pton(int af, const char *__restrict src, void *__restrict dst); const char *inet_ntop(int af, const void *__restrict src, char *__restrict dst, socklen_t size);
")

(defcc-header unix "netdb.h"
  "#include <netinet/in.h>
struct addrinfo { int ai_flags; int ai_family; int ai_socktype; int ai_protocol; socklen_t ai_addrlen; struct sockaddr *ai_addr; char *ai_canonname; struct addrinfo *ai_next; }; int getaddrinfo(const char *__restrict node, const char *__restrict service, const struct addrinfo *__restrict hints, struct addrinfo **__restrict res); void freeaddrinfo(struct addrinfo *res); const char *gai_strerror(int errcode); int getnameinfo(const struct sockaddr *__restrict addr, socklen_t addrlen, char *__restrict host, socklen_t hostlen, char *__restrict serv, socklen_t servlen, int flags);
#define EAI_BADFLAGS (-1)
#define EAI_NONAME (-2)
#define EAI_AGAIN (-3)
#define EAI_FAIL (-4)
#define EAI_NODATA (-5)
#define EAI_FAMILY (-6)
#define EAI_SOCKTYPE (-7)
#define EAI_SERVICE (-8)
#define EAI_MEMORY (-10)
#define EAI_SYSTEM (-11)
#define EAI_OVERFLOW (-12)
#define AI_PASSIVE 0x1
#define AI_CANONNAME 0x2
#define AI_NUMERICHOST 0x4
#define AI_NUMERICSERV 0x400
#define NI_NUMERICHOST 0x1
#define NI_NUMERICSERV 0x2
#define NI_NOFQDN 0x4
#define NI_NAMEREQD 0x8
#define NI_DGRAM 0x10
")

(defcc-header unix "net/if.h"
  "#include <sys/socket.h>
unsigned int if_nametoindex(const char *ifname); char *if_indextoname(unsigned int ifindex, char *ifname);
#define IFNAMSIZ 16
#define IFF_UP 0x1
#define IFF_BROADCAST 0x2
#define IFF_LOOPBACK 0x8
#define IFF_RUNNING 0x40
")

(defcc-header unix "ifaddrs.h"
  "#include <sys/socket.h>
struct ifaddrs { struct ifaddrs *ifa_next; char *ifa_name; unsigned int ifa_flags; struct sockaddr *ifa_addr; struct sockaddr *ifa_netmask; union { struct sockaddr *ifu_broadaddr; struct sockaddr *ifu_dstaddr; } ifa_ifu; void *ifa_data; }; int getifaddrs(struct ifaddrs **ifap); void freeifaddrs(struct ifaddrs *ifa);
#define ifa_broadaddr ifa_ifu.ifu_broadaddr
#define ifa_dstaddr ifa_ifu.ifu_dstaddr
")

(defcc-header unix "alloca.h"
  "#include <stddef.h>
void *alloca(size_t n);
")

(defcc-header unix "utime.h"
  "#include <sys/types.h>
struct utimbuf { time_t actime, modtime; }; int utime(const char *p, const struct utimbuf *t);
")

(defcc-header unix "string.h"
  "char *strtok_r(char *__restrict s, const char *__restrict d, char **__restrict save); size_t strnlen(const char *s, size_t n); void *memmem(const void *h, size_t hn, const void *n, size_t nn); char *strcasestr(const char *h, const char *n);
")

(defcc-header unix "stdlib.h"
  "void *alloca(size_t n); int setenv(const char *name, const char *v, int over); int unsetenv(const char *name); char *realpath(const char *__restrict p, char *__restrict r); char *mkdtemp(char *t); int mkstemp(char *t); int mkstemps(char *t, int suffixlen);
")

(defcc-header unix "stdio.h"
  "#include <sys/types.h>
FILE *fdopen(int fd, const char *m); int fseeko(FILE *f, off_t o, int w); off_t ftello(FILE *f); int fileno(FILE *f); FILE *popen(const char *c, const char *m); int pclose(FILE *f); FILE *open_memstream(char **p, size_t *n); FILE *fmemopen(void *__restrict b, size_t n, const char *__restrict m);
#define SEEK_DATA 3
#define SEEK_HOLE 4
")

(defcc-header unix "time.h"
  "#include <sys/types.h>
int clock_gettime(clockid_t c, struct timespec *t); int nanosleep(const struct timespec *r, struct timespec *rem); char *asctime_r(const struct tm *__restrict t, char *__restrict b);
#define CLOCK_REALTIME 0
#define CLOCK_MONOTONIC 1
#define CLOCK_PROCESS_CPUTIME_ID 2
#define CLOCK_THREAD_CPUTIME_ID 3
")

(defcc-header unix "setjmp.h"
  "typedef long sigjmp_buf[25]; int _setjmp(jmp_buf e); _Noreturn void _longjmp(jmp_buf e, int v); long *__xcc_sigjmp_save(sigjmp_buf e, int m); int sigsetjmp(sigjmp_buf e, int m); _Noreturn void siglongjmp(sigjmp_buf e, int v);
#define sigsetjmp(e, m) _setjmp(__xcc_sigjmp_save((e), (m)))
")

(defcc-header unix "limits.h"
  "#define PATH_MAX 4096
#define NAME_MAX 255
")

(defcc-header unix "signal.h"
  "#include <sys/types.h>
typedef void (*sighandler_t)(int); int kill(pid_t p, int s);
#define SIGHUP 1
#define SIGQUIT 3
#define SIGTRAP 5
#define SIGBUS 7
#define SIGKILL 9
#define SIGUSR1 10
#define SIGUSR2 12
#define SIGPIPE 13
#define SIGALRM 14
#define SIGCHLD 17
#define SIGXCPU 24
#define SIGXFSZ 25
#define SIGVTALRM 26
#define SIGPROF 27
union sigval { int sival_int; void *sival_ptr; };
#ifdef __mips__
typedef struct { int si_signo, si_code, si_errno; union { int __pad[128 / sizeof(int) - (sizeof(void *) == 8 ? 4 : 3)]; void *__addr; struct { int __pid; unsigned int __uid; union { int __status; union sigval __value; } __u; } __who; } __f; } siginfo_t;
#else
typedef struct { int si_signo, si_errno, si_code; union { int __pad[128 / sizeof(int) - (sizeof(void *) == 8 ? 4 : 3)]; void *__addr; struct { int __pid; unsigned int __uid; union { int __status; union sigval __value; } __u; } __who; } __f; } siginfo_t;
#endif
#define si_addr __f.__addr
#define si_pid __f.__who.__pid
#define si_uid __f.__who.__uid
#define si_status __f.__who.__u.__status
#define si_value __f.__who.__u.__value
typedef struct { unsigned long __val[16]; } sigset_t; struct sigaction { union { sighandler_t sa_handler; void (*sa_sigaction)(int, siginfo_t *, void *); } __sa_handler; sigset_t sa_mask; int sa_flags; void (*sa_restorer)(void); }; int sigaction(int s, const struct sigaction *__restrict a, struct sigaction *__restrict o); int sigemptyset(sigset_t *m); int sigfillset(sigset_t *m); int sigaddset(sigset_t *m, int s); int sigdelset(sigset_t *m, int s); int sigismember(const sigset_t *m, int s); int sigprocmask(int how, const sigset_t *__restrict set, sigset_t *__restrict old); int pthread_sigmask(int how, const sigset_t *__restrict set, sigset_t *__restrict old);
#define SA_SIGINFO 4
#define SA_ONSTACK 0x08000000
#define SA_RESTART 0x10000000
#define SIG_BLOCK 0
#define SIG_UNBLOCK 1
#define SIG_SETMASK 2
#define SA_NODEFER 0x40000000
#define SA_RESETHAND 0x80000000
#define sa_handler __sa_handler.sa_handler
#define sa_sigaction __sa_handler.sa_sigaction
")

(defcc-header unix "errno.h"
  "#define EINVAL 22
#define ENOMEM 12
#define EINTR 4
#define EAGAIN 11
#define ENOENT 2
#define EEXIST 17
#define EPIPE 32
#define EACCES 13
#define EIO 5
#define EBADF 9
#define ENOTDIR 20
#define EISDIR 21
#define EMFILE 24
#define ENOSPC 28
#define ESPIPE 29
#define EROFS 30
#define EDEADLK 35
#define ENAMETOOLONG 36
#define ENOSYS 38
#define EOVERFLOW 75
#define EFAULT 14
#define EPERM 1
#define ESRCH 3
#define E2BIG 7
#define ECHILD 10
#define EBUSY 16
#define ENFILE 23
#define ENOTEMPTY 39
#define EWOULDBLOCK 11
#define EINPROGRESS 115
#define EALREADY 114
#define ENOTSOCK 88
#define EDESTADDRREQ 89
#define EMSGSIZE 90
#define EPROTOTYPE 91
#define ENOPROTOOPT 92
#define EPROTONOSUPPORT 93
#define ESOCKTNOSUPPORT 94
#define EOPNOTSUPP 95
#define ENOTSUP 95
#define EPFNOSUPPORT 96
#define EAFNOSUPPORT 97
#define EADDRINUSE 98
#define EADDRNOTAVAIL 99
#define ENETDOWN 100
#define ENETUNREACH 101
#define ENETRESET 102
#define ECONNABORTED 103
#define ECONNRESET 104
#define ENOBUFS 105
#define EISCONN 106
#define ENOTCONN 107
#define ESHUTDOWN 108
#define ETOOMANYREFS 109
#define ETIMEDOUT 110
#define ECONNREFUSED 111
#define EHOSTDOWN 112
#define EHOSTUNREACH 113
#define ECANCELED 125
#define EOWNERDEAD 130
#define ETIME 62
#define ELOOP 40
#define EXDEV 18
#define ENODEV 19
#define ENXIO 6
#define ENOEXEC 8
#define ENOTTY 25
")

(defcc-header unix "math.h"
  "#define M_E 2.7182818284590452354
#define M_LN2 0.69314718055994530942
#define M_LN10 2.30258509299404568402
#define M_PI 3.14159265358979323846
#define M_PI_2 1.57079632679489661923
#define M_SQRT2 1.41421356237309504880
")
