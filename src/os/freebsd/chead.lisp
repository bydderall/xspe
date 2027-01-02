;;;; chead.lisp - what FreeBSD's C headers have that the other Unix systems' do not.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.cc)

(defcc-header freebsd "stdlib.h"
  "const char *getprogname(void); void setprogname(const char *name);
")

;; sys/procctl.h, sys/wait.h and sys/_types.h. The parent-death command
;; takes the signal by address. P_PID is the first idtype_t enumerator.
(defcc-header freebsd "sys/procctl.h"
  "typedef enum { P_PID } idtype_t;
typedef long long id_t;
#define PROC_PDEATHSIG_CTL 11
int procctl(idtype_t type, id_t id, int cmd, void *data);
")

;; sys/umtx.h and sys/_umtx.h, for the wait ABI probe.
(defcc-header freebsd "sys/umtx.h"
  "#include <time.h>
#define UMTX_OP_WAIT_UINT_PRIVATE 15
#define UMTX_OP_WAKE_PRIVATE 16
struct _umtx_time { struct timespec _timeout; unsigned _flags, _clockid; };
")

(defcc-header freebsd "sys/resource.h"
  "#include <sys/time.h>
#define RUSAGE_SELF 0
#define RUSAGE_CHILDREN (-1)
struct rusage {
 struct timeval ru_utime, ru_stime;
 long ru_maxrss, ru_ixrss, ru_idrss, ru_isrss, ru_minflt, ru_majflt, ru_nswap;
 long ru_inblock, ru_oublock, ru_msgsnd, ru_msgrcv, ru_nsignals, ru_nvcsw, ru_nivcsw;
};
int getrusage(int who, struct rusage *usage);
")
