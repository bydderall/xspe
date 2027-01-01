;;;; chead.lisp - the C headers of Linux and of GNU's C library alone.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.cc)

(defcc-header linux "sys/prctl.h"
  "int prctl(int o, unsigned long a, unsigned long b, unsigned long c, unsigned long d);
#define PR_SET_PDEATHSIG 1
#define PR_SET_NAME 15
#define PR_GET_NAME 16
#define PR_SET_TIMERSLACK 29
#define PR_GET_TIMERSLACK 30
#define PR_SVE_GET_VL 51
#define PR_SVE_VL_LEN_MASK 0xffff
#define PR_GET_TAGGED_ADDR_CTRL 56
")

(defcc-header linux "sys/sysmacros.h"
  "#include <sys/types.h>
#define major(d) ((unsigned)(((unsigned long long)(d) >> 8 & 0xfff) | ((unsigned long long)(d) >> 32 & 0xfffff000)))
#define minor(d) ((unsigned)(((unsigned long long)(d) & 0xff) | ((unsigned long long)(d) >> 12 & 0xffffff00)))
#define makedev(a, b) ((dev_t)(((a) & 0xfffff000ull) << 32 | ((a) & 0xfffull) << 8 | ((b) & 0xffffff00ull) << 12 | ((b) & 0xffull)))
")

(defcc-header linux "sys/syscall.h"
  "#define __NR_madvise 28
#define __NR_shmget 29
#define __NR_shmat 30
#define __NR_shmctl 31
#define __NR_uname 63
#define __NR_shmdt 67
#define __NR_flock 73
#define __NR_chdir 80
#define __NR_symlink 88
#define __NR_fchmod 91
#define __NR_getuid 102
#define __NR_setpgid 109
#define __NR_gettid 186
#define __NR_futex 202
#define __NR_sched_setaffinity 203
#define __NR_sched_getaffinity 204
#define __NR_epoll_ctl 233
#define __NR_epoll_pwait 281
#define __NR_eventfd2 290
#define __NR_epoll_create1 291
#define __NR_memfd_create 319
#define __NR_io_uring_setup 425
#define __NR_io_uring_enter 426
#define __NR_epoll_pwait2 441
#define SYS_madvise __NR_madvise
#define SYS_shmget __NR_shmget
#define SYS_shmat __NR_shmat
#define SYS_shmctl __NR_shmctl
#define SYS_uname __NR_uname
#define SYS_shmdt __NR_shmdt
#define SYS_flock __NR_flock
#define SYS_chdir __NR_chdir
#define SYS_symlink __NR_symlink
#define SYS_fchmod __NR_fchmod
#define SYS_getuid __NR_getuid
#define SYS_setpgid __NR_setpgid
#define SYS_gettid __NR_gettid
#define SYS_futex __NR_futex
#define SYS_sched_setaffinity __NR_sched_setaffinity
#define SYS_sched_getaffinity __NR_sched_getaffinity
#define SYS_epoll_ctl __NR_epoll_ctl
#define SYS_epoll_pwait __NR_epoll_pwait
#define SYS_eventfd2 __NR_eventfd2
#define SYS_epoll_create1 __NR_epoll_create1
#define SYS_memfd_create __NR_memfd_create
#define SYS_io_uring_setup __NR_io_uring_setup
#define SYS_io_uring_enter __NR_io_uring_enter
#define SYS_epoll_pwait2 __NR_epoll_pwait2
")

(defcc-header linux "sys/auxv.h"
  "unsigned long getauxval(unsigned long type);
#define AT_PAGESZ 6
#define AT_HWCAP 16
#define AT_HWCAP2 26
")

(defcc-header linux "sys/epoll.h"
  "#include <stdint.h>
#include <signal.h>
#include <time.h>
#ifdef __x86_64__
#define __EPOLL_PACKED __attribute__((packed))
#else
#define __EPOLL_PACKED
#endif
typedef union epoll_data { void *ptr; int fd; uint32_t u32; uint64_t u64; } epoll_data_t; struct epoll_event { uint32_t events; epoll_data_t data; } __EPOLL_PACKED; int epoll_create(int size); int epoll_create1(int flags); int epoll_ctl(int epfd, int op, int fd, struct epoll_event *event); int epoll_wait(int epfd, struct epoll_event *events, int maxevents, int timeout); int epoll_pwait(int epfd, struct epoll_event *events, int maxevents, int timeout, const sigset_t *sigmask); int epoll_pwait2(int epfd, struct epoll_event *events, int maxevents, const struct timespec *timeout, const sigset_t *sigmask);
#define EPOLLIN 0x1
#define EPOLLPRI 0x2
#define EPOLLOUT 0x4
#define EPOLLERR 0x8
#define EPOLLHUP 0x10
#define EPOLLET 0x80000000
#define EPOLL_CLOEXEC 0x80000
#define EPOLL_CTL_ADD 1
#define EPOLL_CTL_DEL 2
#define EPOLL_CTL_MOD 3
")

(defcc-header linux "sys/eventfd.h"
  "#include <stdint.h>
typedef uint64_t eventfd_t; int eventfd(unsigned n, int flags); int eventfd_read(int fd, eventfd_t *v); int eventfd_write(int fd, eventfd_t v);
#define EFD_SEMAPHORE 1
#define EFD_NONBLOCK 0x800
#define EFD_CLOEXEC 0x80000
")

(defcc-header linux "linux/futex.h"
  "#define FUTEX_WAIT 0
#define FUTEX_WAKE 1
#define FUTEX_PRIVATE_FLAG 128
#define FUTEX_CLOCK_REALTIME 256
#define FUTEX_WAIT_PRIVATE (FUTEX_WAIT | FUTEX_PRIVATE_FLAG)
#define FUTEX_WAKE_PRIVATE (FUTEX_WAKE | FUTEX_PRIVATE_FLAG)
")

(defcc-header linux "linux/udmabuf.h"
  "#include <stdint.h>
#include <sys/ioctl.h>
#define UDMABUF_FLAGS_CLOEXEC 0x01
struct udmabuf_create { uint32_t memfd; uint32_t flags; uint64_t offset; uint64_t size; }; struct udmabuf_create_item { uint32_t memfd; uint32_t __pad; uint64_t offset; uint64_t size; }; struct udmabuf_create_list { uint32_t flags; uint32_t count; struct udmabuf_create_item list[]; };
#define UDMABUF_CREATE _IOW('u', 0x42, struct udmabuf_create)
#define UDMABUF_CREATE_LIST _IOW('u', 0x43, struct udmabuf_create_list)
")

(defcc-header linux "errno.h"
  "char **__xcc_invocation(int base);
#define program_invocation_name (*__xcc_invocation(0))
#define program_invocation_short_name (*__xcc_invocation(1))
")

(defcc-header linux "stdio_ext.h"
  "#include <stdio.h>
size_t __fpending(FILE *f);
")

;; the kernel's own interfaces, which uapi.lisp describes
(macrolet ((uapi-headers ()
             `(progn ,@(loop for header in os.linux.uapi:*headers*
                             collect `(defcc-header linux ,(first header) ,(os.linux.uapi:uapi-text header))))))
  (uapi-headers))
