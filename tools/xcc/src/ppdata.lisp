;;;; ppdata.lisp - the built-in headers of xcc's preprocessor, and the declarations of every unit
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; pp.c's preludes[] and builtins_text, with their comments: a known system header (#include <name>) is
;;;; read as this text, once a unit; an unknown one gives nothing. The <stdint.h>, <stddef.h> and
;;;; <limits.h> texts are written with the macros the target defines (pp.lisp, TARGET-PREDEFINES), so one
;;;; text serves every target. The texts become one byte table at compile time (PRELUDE-...).
;;;;
;;;; <inttypes.h>: printf's conversions of <stdint.h>'s types (C11 7.8.1); no scanf in tools/xcc/libc, so
;;;; none of its. <errno.h>, <xcc/sys.h>: the bitcode's system calls (src/isa/cbc/sys.lisp), for xcc's C
;;;; library (tools/xcc/libc), a result or minus an errno. <math.h>: the quiet comparisons (C23 7.12.17),
;;;; each operand worked out once, lower.c's floating comparisons, which raise nothing. <stdarg.h>: xcc's
;;;; convention (lower.c), the variable arguments in an area of the caller's frame, each in a multiple of 8 bytes.
;;;;
;;;; These are the C standard's headers and the compiler's own. What a system has beside them, its headers and what it
;;;; adds to C's, is in src/os/<os>/chead.lisp (defcc-header of src/os/ccos.lisp), for --syslib.
;;;;
;;;; The declarations of every unit (*BUILTINS-TEXT*): GNU's builtins that C code calls without a header;
;;;; the type-generic overflow checks take any arguments; GCC's atomics, on the bitcode's (lower.c's
;;;; atomic_call), the type of a value the one the pointer points to (parse.c).

(in-package :xcc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; (name text): the order is pp.c's, which the bits of a unit's known headers follow; ppmath.lisp's after
  (defparameter *c-preludes*
    (append
      '(("stdint.h"
         "typedef __INT8_TYPE__ int8_t; typedef __UINT8_TYPE__ uint8_t; typedef __INT8_TYPE__ int_least8_t; typedef __UINT8_TYPE__ uint_least8_t; typedef __INT8_TYPE__ int_fast8_t; typedef __UINT8_TYPE__ uint_fast8_t; typedef __INT16_TYPE__ int16_t; typedef __UINT16_TYPE__ uint16_t; typedef __INT16_TYPE__ int_least16_t; typedef __UINT16_TYPE__ uint_least16_t; typedef __INTPTR_TYPE__ int_fast16_t; typedef __UINTPTR_TYPE__ uint_fast16_t; typedef __INT32_TYPE__ int32_t; typedef __UINT32_TYPE__ uint32_t; typedef __INT32_TYPE__ int_least32_t; typedef __UINT32_TYPE__ uint_least32_t; typedef __INTPTR_TYPE__ int_fast32_t; typedef __UINTPTR_TYPE__ uint_fast32_t; typedef __INT64_TYPE__ int64_t; typedef __UINT64_TYPE__ uint64_t; typedef __INT64_TYPE__ int_least64_t; typedef __UINT64_TYPE__ uint_least64_t; typedef __INT64_TYPE__ int_fast64_t; typedef __UINT64_TYPE__ uint_fast64_t; typedef __INTPTR_TYPE__ intptr_t; typedef __UINTPTR_TYPE__ uintptr_t; typedef __INT64_TYPE__ intmax_t; typedef __UINT64_TYPE__ uintmax_t;
#define INT8_MIN (-128)
#define INT8_MAX 127
#define UINT8_MAX 255
#define INT16_MIN (-32767-1)
#define INT16_MAX 32767
#define UINT16_MAX 65535
#define INT32_MIN (-INT32_MAX-1)
#define INT32_MAX __INT32_MAX__
#define UINT32_MAX __UINT32_MAX__
#define INT64_MIN (-INT64_MAX-1)
#define INT64_MAX __INT64_MAX__
#define UINT64_MAX __UINT64_MAX__
#define SIZE_MAX __SIZE_MAX__
#define INTPTR_MAX __INTPTR_MAX__
#define INTPTR_MIN (-INTPTR_MAX-1)
#define PTRDIFF_MAX __INTPTR_MAX__
#define PTRDIFF_MIN (-PTRDIFF_MAX-1)
#define INTMAX_MAX __INT64_MAX__
#define INTMAX_MIN (-INTMAX_MAX-1)
#define UINTMAX_MAX __UINT64_MAX__
#define UINTPTR_MAX __UINTPTR_MAX__
#define INT8_C(x) x
#define INT16_C(x) x
#define INT32_C(x) __INT32_C(x)
#define INT64_C(x) __INT64_C(x)
#define UINT8_C(x) x
#define UINT16_C(x) x
#define UINT32_C(x) __UINT32_C(x)
#define UINT64_C(x) __UINT64_C(x)
")
        ("inttypes.h"
         "#include <stdint.h>
#define PRId8 \"d\"
#define PRIi8 \"i\"
#define PRIu8 \"u\"
#define PRIo8 \"o\"
#define PRIx8 \"x\"
#define PRIX8 \"X\"
#define PRId16 \"d\"
#define PRIi16 \"i\"
#define PRIu16 \"u\"
#define PRIo16 \"o\"
#define PRIx16 \"x\"
#define PRIX16 \"X\"
#define PRId32 __PRI32 \"d\"
#define PRIi32 __PRI32 \"i\"
#define PRIu32 __PRI32 \"u\"
#define PRIo32 __PRI32 \"o\"
#define PRIx32 __PRI32 \"x\"
#define PRIX32 __PRI32 \"X\"
#define PRId64 __PRI64 \"d\"
#define PRIi64 __PRI64 \"i\"
#define PRIu64 __PRI64 \"u\"
#define PRIo64 __PRI64 \"o\"
#define PRIx64 __PRI64 \"x\"
#define PRIX64 __PRI64 \"X\"
#define PRIdMAX PRId64
#define PRIiMAX PRIi64
#define PRIuMAX PRIu64
#define PRIoMAX PRIo64
#define PRIxMAX PRIx64
#define PRIXMAX PRIX64
#define PRIdPTR __PRIPTR \"d\"
#define PRIiPTR __PRIPTR \"i\"
#define PRIuPTR __PRIPTR \"u\"
#define PRIoPTR __PRIPTR \"o\"
#define PRIxPTR __PRIPTR \"x\"
#define PRIXPTR __PRIPTR \"X\"
#define SCNd8 \"hhd\"
#define SCNi8 \"hhi\"
#define SCNu8 \"hhu\"
#define SCNo8 \"hho\"
#define SCNx8 \"hhx\"
#define SCNd16 \"hd\"
#define SCNi16 \"hi\"
#define SCNu16 \"hu\"
#define SCNo16 \"ho\"
#define SCNx16 \"hx\"
#define SCNd32 __PRI32 \"d\"
#define SCNi32 __PRI32 \"i\"
#define SCNu32 __PRI32 \"u\"
#define SCNo32 __PRI32 \"o\"
#define SCNx32 __PRI32 \"x\"
#define SCNd64 __PRI64 \"d\"
#define SCNi64 __PRI64 \"i\"
#define SCNu64 __PRI64 \"u\"
#define SCNo64 __PRI64 \"o\"
#define SCNx64 __PRI64 \"x\"
#define SCNdMAX SCNd64
#define SCNiMAX SCNi64
#define SCNuMAX SCNu64
#define SCNoMAX SCNo64
#define SCNxMAX SCNx64
#define SCNdPTR __PRIPTR \"d\"
#define SCNiPTR __PRIPTR \"i\"
#define SCNuPTR __PRIPTR \"u\"
#define SCNoPTR __PRIPTR \"o\"
#define SCNxPTR __PRIPTR \"x\"
intmax_t imaxabs(intmax_t x); intmax_t strtoimax(const char *__restrict s, char **__restrict e, int b); uintmax_t strtoumax(const char *__restrict s, char **__restrict e, int b);
")
        ("stddef.h"
         "typedef __SIZE_TYPE__ size_t; typedef __PTRDIFF_TYPE__ ptrdiff_t; typedef __WCHAR_TYPE__ wchar_t; typedef void *nullptr_t;
#define NULL ((void*)0)
#define offsetof(t, m) ((size_t)&((t*)0)->m)
")
        ("stdbool.h"
         "#define bool _Bool
#define true 1
#define false 0
#define __bool_true_false_are_defined 1
")
        ("limits.h"
         "#define CHAR_BIT __CHAR_BIT__
#define SCHAR_MIN (-SCHAR_MAX-1)
#define SCHAR_MAX __SCHAR_MAX__
#define UCHAR_MAX __UCHAR_MAX__
#define BOOL_MAX 1
#define BOOL_WIDTH 1
#define MB_LEN_MAX 1
#define CHAR_WIDTH __CHAR_BIT__
#define SCHAR_WIDTH __CHAR_BIT__
#define UCHAR_WIDTH __CHAR_BIT__
#define SHRT_WIDTH (__SIZEOF_SHORT__*__CHAR_BIT__)
#define USHRT_WIDTH SHRT_WIDTH
#define INT_WIDTH (__SIZEOF_INT__*__CHAR_BIT__)
#define UINT_WIDTH INT_WIDTH
#define LONG_WIDTH (__SIZEOF_LONG__*__CHAR_BIT__)
#define ULONG_WIDTH LONG_WIDTH
#define LLONG_WIDTH (__SIZEOF_LONG_LONG__*__CHAR_BIT__)
#define ULLONG_WIDTH LLONG_WIDTH
#define CHAR_MIN __CHAR_MIN__
#define CHAR_MAX __CHAR_MAX__
#define SHRT_MIN (-SHRT_MAX-1)
#define SHRT_MAX __SHRT_MAX__
#define USHRT_MAX __USHRT_MAX__
#define INT_MIN (-INT_MAX-1)
#define INT_MAX __INT_MAX__
#define UINT_MAX __UINT_MAX__
#define LONG_MIN (-LONG_MAX-1)
#define LONG_MAX __LONG_MAX__
#define ULONG_MAX __ULONG_MAX__
#define LLONG_MIN (-LLONG_MAX-1)
#define LLONG_MAX __LONG_LONG_MAX__
#define ULLONG_MAX __ULLONG_MAX__
")
        ("string.h"
         "#include <stddef.h>
void *memcpy(void *__restrict d, const void *__restrict s, size_t n); void *memmove(void *d, const void *s, size_t n); void *memset(void *d, int c, size_t n); int memcmp(const void *a, const void *b, size_t n); size_t strlen(const char *s); int strcmp(const char *a, const char *b); char *strcpy(char *__restrict d, const char *__restrict s); void *memchr(const void *s, int c, size_t n); char *strchr(const char *s, int c); int strncmp(const char *a, const char *b, size_t n); char *strncpy(char *__restrict d, const char *__restrict s, size_t n); char *strcat(char *__restrict d, const char *__restrict s); char *strrchr(const char *s, int c); char *strncat(char *__restrict d, const char *__restrict s, size_t n); char *strstr(const char *h, const char *n); size_t strspn(const char *s, const char *a); size_t strcspn(const char *s, const char *r); char *strpbrk(const char *s, const char *a); char *strtok(char *__restrict s, const char *__restrict d); char *strerror(int e); int strcoll(const char *a, const char *b); char *strdup(const char *s); char *strndup(const char *s, size_t n); void *memccpy(void *__restrict d, const void *__restrict s, int c, size_t n); void *memset_explicit(void *s, int c, size_t n); size_t strxfrm(char *__restrict d, const char *__restrict s, size_t n);
")
        ("stdlib.h"
         "#include <stddef.h>
void *malloc(size_t n); void *calloc(size_t n, size_t m); void *realloc(void *p, size_t n); void free(void *p); void abort(void); void exit(int s); void _Exit(int s); int atexit(void (*f)(void)); int abs(int x); long labs(long x); long long llabs(long long x); int rand(void); void srand(unsigned s); int atoi(const char *s); long atol(const char *s); long long atoll(const char *s); double atof(const char *s); long strtol(const char *__restrict s, char **__restrict e, int b); unsigned long strtoul(const char *__restrict s, char **__restrict e, int b); long long strtoll(const char *__restrict s, char **__restrict e, int b); unsigned long long strtoull(const char *__restrict s, char **__restrict e, int b); double strtod(const char *__restrict s, char **__restrict e); float strtof(const char *__restrict s, char **__restrict e); long double strtold(const char *__restrict s, char **__restrict e); void qsort(void *b, size_t n, size_t sz, int (*cmp)(const void *, const void *)); void *bsearch(const void *k, const void *b, size_t n, size_t sz, int (*cmp)(const void *, const void *)); char *getenv(const char *name); int system(const char *cmd); size_t memalignment(const void *p); void free_sized(void *p, size_t n);
#define EXIT_SUCCESS 0
#define EXIT_FAILURE 1
#define RAND_MAX 2147483647
#define MB_CUR_MAX ((size_t)1)
")
        ("locale.h"
         "#include <stddef.h>
struct lconv { char *decimal_point, *thousands_sep, *grouping, *int_curr_symbol, *currency_symbol, *mon_decimal_point, *mon_thousands_sep, *mon_grouping, *positive_sign, *negative_sign; char int_frac_digits, frac_digits, p_cs_precedes, p_sep_by_space, n_cs_precedes, n_sep_by_space, p_sign_posn, n_sign_posn, int_p_cs_precedes, int_p_sep_by_space, int_n_cs_precedes, int_n_sep_by_space, int_p_sign_posn, int_n_sign_posn; }; char *setlocale(int c, const char *l); struct lconv *localeconv(void);
#define LC_CTYPE 0
#define LC_NUMERIC 1
#define LC_TIME 2
#define LC_COLLATE 3
#define LC_MONETARY 4
#define LC_MESSAGES 5
#define LC_ALL 6
")
        ("ctype.h"
         "int isdigit(int c); int isalpha(int c); int isalnum(int c); int isspace(int c); int isupper(int c); int islower(int c); int isxdigit(int c); int isprint(int c); int ispunct(int c); int iscntrl(int c); int isgraph(int c); int isblank(int c); int toupper(int c); int tolower(int c);
")
        ("errno.h"
         "#ifdef __xspe_cc_native__
int *__xcc_errno(void);
#define errno (*__xcc_errno())
#elif defined(__xspe_cc_errno__)
int *__xspe_cc_errno__(void);
#define errno (*__xspe_cc_errno__())
#else
extern int errno;
#endif
#define EDOM 33
#define ERANGE 34
#define EILSEQ 84
")
        ("stdio.h"
         "#include <stddef.h>
#include <stdarg.h>
typedef struct __FILE FILE; typedef long fpos_t; extern FILE *stdin, *stdout, *stderr; int printf(const char *__restrict f, ...); int fprintf(FILE *__restrict o, const char *__restrict f, ...); int puts(const char *s); int putchar(int c); int fputs(const char *__restrict s, FILE *__restrict o); int fputc(int c, FILE *o); int putc(int c, FILE *o); size_t fwrite(const void *__restrict p, size_t s, size_t n, FILE *__restrict o); int sprintf(char *__restrict d, const char *__restrict f, ...); int snprintf(char *__restrict d, size_t n, const char *__restrict f, ...); int vprintf(const char *__restrict f, va_list a); int vfprintf(FILE *__restrict o, const char *__restrict f, va_list a); int vsprintf(char *__restrict d, const char *__restrict f, va_list a); int vsnprintf(char *__restrict d, size_t n, const char *__restrict f, va_list a); int vscanf(const char *__restrict f, va_list a); int vfscanf(FILE *__restrict i, const char *__restrict f, va_list a); int vsscanf(const char *__restrict s, const char *__restrict f, va_list a); int fgetpos(FILE *__restrict f, fpos_t *__restrict p); int fsetpos(FILE *f, const fpos_t *p); void setbuf(FILE *__restrict f, char *__restrict b); char *tmpnam(char *s); int scanf(const char *__restrict f, ...); int fscanf(FILE *__restrict i, const char *__restrict f, ...); int sscanf(const char *__restrict s, const char *__restrict f, ...); FILE *fopen(const char *__restrict p, const char *__restrict m); FILE *freopen(const char *__restrict p, const char *__restrict m, FILE *__restrict f); int fclose(FILE *f); int fflush(FILE *f); size_t fread(void *__restrict p, size_t s, size_t n, FILE *__restrict f); int fgetc(FILE *f); int getc(FILE *f); int getchar(void); int ungetc(int c, FILE *f); char *fgets(char *__restrict s, int n, FILE *__restrict f); int fseek(FILE *f, long o, int w); long ftell(FILE *f); void rewind(FILE *f); int feof(FILE *f); int ferror(FILE *f); void clearerr(FILE *f); void perror(const char *s); int setvbuf(FILE *__restrict f, char *__restrict b, int m, size_t n); FILE *tmpfile(void); int remove(const char *p); int rename(const char *a, const char *b);
#define EOF (-1)
#define BUFSIZ 8192
#define FOPEN_MAX 16
#define FILENAME_MAX 4096
#define L_tmpnam 32
#define TMP_MAX 10000
#define SEEK_SET 0
#define SEEK_CUR 1
#define SEEK_END 2
#define _IOFBF 0
#define _IOLBF 1
#define _IONBF 2
")
        ("assert.h"
         "#undef assert
#ifdef NDEBUG
#define assert(...) ((void)0)
#else
_Noreturn void __assert_fail(const char *e, const char *file, unsigned line, const char *func);
#define assert(...) ((__VA_ARGS__) ? (void)0 : __assert_fail(#__VA_ARGS__, __FILE__, __LINE__, \"?\"))
#endif
#ifndef static_assert
#define static_assert _Static_assert
#endif
")
        ("immintrin.h"
         "typedef struct __cf_m128i { long long __v[2]; } __m128i; typedef struct __cf_m256i { long long __v[4]; } __m256i; typedef struct __cf_m512i { long long __v[8]; } __m512i; typedef struct __cf_m128 { float __v[4]; } __m128; typedef struct __cf_m256 { float __v[8]; } __m256; typedef struct __cf_m512 { float __v[16]; } __m512; typedef struct __cf_m128d { double __v[2]; } __m128d; typedef struct __cf_m256d { double __v[4]; } __m256d; typedef struct __cf_m512d { double __v[8]; } __m512d; unsigned long long __rdtsc(void); void _mm_lfence(void); void _mm_sfence(void); void _mm_mfence(void); void _mm_pause(void);
")
        ("x86intrin.h"
         "#include <immintrin.h>
")
        ("emmintrin.h"
         "#include <immintrin.h>
")
        ("smmintrin.h"
         "#include <immintrin.h>
")
        ("nmmintrin.h"
         "#include <immintrin.h>
")
        ("tmmintrin.h"
         "#include <immintrin.h>
")
        ("xmmintrin.h"
         "#include <immintrin.h>
")
        ("mm_malloc.h"
         "#ifndef __MM_MALLOC_H
#define __MM_MALLOC_H
#include <stdlib.h>
#ifdef _WIN32
extern void *__mingw_aligned_malloc(__SIZE_TYPE__, __SIZE_TYPE__);
extern void __mingw_aligned_free(void *);
static inline void *_mm_malloc(__SIZE_TYPE__ __size, __SIZE_TYPE__ __align) {
  if (__align < sizeof(void *)) __align = sizeof(void *);
  return __mingw_aligned_malloc(__size, __align);
}
static inline void _mm_free(void *__p) { __mingw_aligned_free(__p); }
#else
static inline void *_mm_malloc(__SIZE_TYPE__ __size, __SIZE_TYPE__ __align) {
  if (__align < sizeof(void *)) __align = sizeof(void *);
  return aligned_alloc(__align, (__size + __align - 1) & ~(__align - 1));
}
static inline void _mm_free(void *__p) { free(__p); }
#endif
#endif
")
        ("setjmp.h"
         "typedef long jmp_buf[25]; int setjmp(jmp_buf e); _Noreturn void longjmp(jmp_buf e, int v);
")
        ("xcc/sys.h"
         "long long __xcc_sys(int k, long long a0, long long a1, long long a2, long long a3, long long a4, long long a5);
#define XCC_SYS_EXIT 0
#define XCC_SYS_READ 1
#define XCC_SYS_WRITE 2
#define XCC_SYS_OPEN 3
#define XCC_SYS_CLOSE 4
#define XCC_SYS_SEEK 5
#define XCC_SYS_UNLINK 6
#define XCC_SYS_RENAME 7
#define XCC_SYS_CLOCK 8
#define XCC_SYS_GETPID 9
#define XCC_SYS_MAP 10
#define XCC_SYS_UNMAP 11
#define XCC_SYS_ARG 12
#define XCC_SYS_ENV 13
#define XCC_SYS_FORK 14
#define XCC_SYS_WAIT 15
#define XCC_SYS_PIPE 16
#define XCC_SYS_DUP 17
#define XCC_SYS_DUP2 18
#define XCC_SYS_KILL 19
#define XCC_SYS_GETPPID 20
#define XCC_SYS_POLL 21
#define XCC_SYS_SIGNAL 22
#define XCC_SYS_ALARM 23
#define XCC_SYS_PARENT_DEATH 24
#define XCC_SYS_CPUS 25
#define XCC_SYS_STAT 26
#define XCC_SYS_DIR 27
#define XCC_SYS_TOUCH 28
#define XCC_SYS_EXEC 29
#define XCC_SYS_UMASK 30
#define XCC_SYS_CHMOD 31
#define XCC_SYS_GETCWD 32
#define XCC_SYS_PREAD 33
#define XCC_SYS_PWRITE 34
#define XCC_SYS_FSTAT 35
#define XCC_SYS_LSTAT 36
#define XCC_SYS_FTRUNCATE 37
#define XCC_SYS_FCNTL 38
#define XCC_SYS_MKDIR 39
#define XCC_SYS_RMDIR 40
#define XCC_SYS_READLINK 41
#define XCC_SYS_ACCESS 42
#define XCC_SYS_PATHCONF 43
#define XCC_SYS_UTIMENSAT 44
#define XCC_SYS_FSYNC 45
#define XCC_SYS_MMAP_EX 46
#define XCC_SYS_MUNMAP_EX 47
#define XCC_SYS_MPROTECT 48
#define XCC_SYS_MINCORE 49
#define XCC_SYS_MEMFD_CREATE 50
#define XCC_SYS_NANOSLEEP 51
#define XCC_SYS_SIGPROCMASK 52
#define XCC_SYS_SIGACTION_EX 53
#define XCC_SYS_IOCTL 54
#define XCC_SYS_SYSCALL 55
#define XCC_SYS_PAGESIZE 56
#define XCC_SYS_THREAD_CREATE 57
#define XCC_SYS_THREAD_JOIN 58
#define XCC_SYS_THREAD_DETACH 59
#define XCC_SYS_THREAD_SELF 60
#define XCC_SYS_FUTEX_WAIT 61
#define XCC_SYS_FUTEX_WAKE 62
#define XCC_SYS_GETAUXVAL 63
#define XCC_SYS_SOCKET 64
#define XCC_SYS_BIND 65
#define XCC_SYS_LISTEN 66
#define XCC_SYS_ACCEPT 67
#define XCC_SYS_CONNECT 68
#define XCC_SYS_SENDTO 69
#define XCC_SYS_RECVFROM 70
#define XCC_SYS_SENDMSG 71
#define XCC_SYS_RECVMSG 72
#define XCC_SYS_SETSOCKOPT 73
#define XCC_SYS_GETSOCKOPT 74
#define XCC_SYS_SHUTDOWN 75
#define XCC_SYS_GETSOCKNAME 76
#define XCC_SYS_GETPEERNAME 77
#define XCC_SYS_SOCKETPAIR 78
#define XCC_SYS_GETADDRINFO 79
#define XCC_SYS_CAS128 80
#define XCC_SYS_WAIT_LINE 81
#define XCC_SYS_RDTSC 82
#define XCC_SYS_SETITIMER 83
#define XCC_SYS_RLIMIT 84
#define XCC_SYS_SPAWN 88
#define XCC_SYS_START 89
#define XCC_SYS_LEAVE 90
#define XCC_SYS_RUSAGE 91
#if defined __XCC_STANDALONE__ && defined __linux__
#define __XCC_CALL(k) long long __xcc_sys_##k(int, long long, long long, long long, long long, long long, long long);
__XCC_CALL(14) __XCC_CALL(15) __XCC_CALL(21) __XCC_CALL(22) __XCC_CALL(23) __XCC_CALL(25) __XCC_CALL(27)
__XCC_CALL(29) __XCC_CALL(43) __XCC_CALL(53) __XCC_CALL(56) __XCC_CALL(57) __XCC_CALL(58) __XCC_CALL(59)
__XCC_CALL(60) __XCC_CALL(61) __XCC_CALL(79) __XCC_CALL(80) __XCC_CALL(84)
#undef __XCC_CALL
#endif
")
        ("stdarg.h"
         "typedef __builtin_va_list va_list;
#define va_start(a, ...) __builtin_va_start(a, __VA_ARGS__)
#define va_arg(a, t) __builtin_va_arg(a, t)
#define va_end(a) __builtin_va_end(a)
#define va_copy(d, s) __builtin_va_copy(d, s)
")
        ("stdatomic.h"
         "typedef enum { memory_order_relaxed, memory_order_consume, memory_order_acquire, memory_order_release, memory_order_acq_rel, memory_order_seq_cst } memory_order;
typedef struct { _Bool __set; } atomic_flag;
#define ATOMIC_FLAG_INIT { 0 }
#define atomic_thread_fence(o) __atomic_thread_fence(o)
#define atomic_signal_fence(o) __atomic_signal_fence(o)
#define atomic_flag_test_and_set_explicit(f, o) __atomic_test_and_set(&(f)->__set, (o))
#define atomic_flag_test_and_set(f) atomic_flag_test_and_set_explicit((f), memory_order_seq_cst)
#define atomic_flag_clear_explicit(f, o) __atomic_clear(&(f)->__set, (o))
#define atomic_flag_clear(f) atomic_flag_clear_explicit((f), memory_order_seq_cst)
")
        ;; the types that <time.h> shares with the systems' headers
        ("xcc/time_t.h"
         "typedef long time_t; typedef long clock_t;
")
        ("time.h"
         "#include <stddef.h>
#include <xcc/time_t.h>
struct timespec { time_t tv_sec; long tv_nsec; }; struct tm { int tm_sec, tm_min, tm_hour, tm_mday, tm_mon, tm_year, tm_wday, tm_yday, tm_isdst; long tm_gmtoff; const char *tm_zone; }; clock_t clock(void); time_t time(time_t *t); double difftime(time_t a, time_t b); struct tm *localtime(const time_t *t); struct tm *gmtime(const time_t *t); size_t strftime(char *__restrict s, size_t n, const char *__restrict f, const struct tm *__restrict t); struct tm *gmtime_r(const time_t *__restrict t, struct tm *__restrict r); struct tm *localtime_r(const time_t *__restrict t, struct tm *__restrict r); time_t mktime(struct tm *t); time_t timegm(struct tm *t); char *asctime(const struct tm *t); char *ctime(const time_t *t);
#define CLOCKS_PER_SEC 1000000L
#define TIME_UTC 1
int timespec_get(struct timespec *t, int base);
")
        ("signal.h"
         "typedef int sig_atomic_t; void (*signal(int s, void (*h)(int)))(int); int raise(int s);
#define SIGINT 2
#define SIGILL 4
#define SIGABRT 6
#define SIGFPE 8
#define SIGSEGV 11
#define SIGTERM 15
#define SIG_DFL ((void (*)(int))0)
#define SIG_IGN ((void (*)(int))1)
#define SIG_ERR ((void (*)(int))-1)
")
        ("complex.h"
         "#define complex _Complex
#define _Complex_I ((double _Complex)1.0)
#define I _Complex_I
double creal(double _Complex z); double cimag(double _Complex z); double cabs(double _Complex z); double carg(double _Complex z); double _Complex conj(double _Complex z); double _Complex cexp(double _Complex z); double _Complex clog(double _Complex z); double _Complex cpow(double _Complex a, double _Complex b); double _Complex csqrt(double _Complex z); double _Complex csin(double _Complex z); double _Complex ccos(double _Complex z); double _Complex ctan(double _Complex z); double _Complex csinh(double _Complex z); double _Complex ccosh(double _Complex z); double _Complex ctanh(double _Complex z); double _Complex casin(double _Complex z); double _Complex cacos(double _Complex z); double _Complex catan(double _Complex z); float crealf(float _Complex z); float cimagf(float _Complex z); float cabsf(float _Complex z); float _Complex conjf(float _Complex z);
")
        ("cpuid.h"
         "static inline int __get_cpuid(unsigned int __leaf, unsigned int *__eax, unsigned int *__ebx, unsigned int *__ecx, unsigned int *__edx) { *__eax = 0; *__ebx = 0; *__ecx = 0; *__edx = 0; (void)__leaf; return 0; } static inline int __get_cpuid_count(unsigned int __leaf, unsigned int __subleaf, unsigned int *__eax, unsigned int *__ebx, unsigned int *__ecx, unsigned int *__edx) { *__eax = 0; *__ebx = 0; *__ecx = 0; *__edx = 0; (void)__leaf; (void)__subleaf; return 0; }
#define __cpuid(level, a, b, c, d) ((a) = 0, (b) = 0, (c) = 0, (d) = 0, (void)(level))
#define __cpuid_count(level, count, a, b, c, d) ((a) = 0, (b) = 0, (c) = 0, (d) = 0, (void)(level), (void)(count))
")
        ("wchar.h"
         "#include <stddef.h>
#include <stdarg.h>
#include <stdio.h>
typedef unsigned int wint_t; typedef struct __mbstate_t { unsigned int __units[4]; unsigned int __n; } mbstate_t; struct tm;
#define WEOF ((wint_t)-1)
#define WCHAR_MIN __WCHAR_MIN__
#define WCHAR_MAX __WCHAR_MAX__
int wprintf(const wchar_t *__restrict f, ...); int fwprintf(FILE *__restrict s, const wchar_t *__restrict f, ...); int swprintf(wchar_t *__restrict d, size_t n, const wchar_t *__restrict f, ...); int vwprintf(const wchar_t *__restrict f, va_list a); int vfwprintf(FILE *__restrict s, const wchar_t *__restrict f, va_list a); int vswprintf(wchar_t *__restrict d, size_t n, const wchar_t *__restrict f, va_list a);
int wscanf(const wchar_t *__restrict f, ...); int fwscanf(FILE *__restrict s, const wchar_t *__restrict f, ...); int swscanf(const wchar_t *__restrict d, const wchar_t *__restrict f, ...); int vwscanf(const wchar_t *__restrict f, va_list a); int vfwscanf(FILE *__restrict s, const wchar_t *__restrict f, va_list a); int vswscanf(const wchar_t *__restrict d, const wchar_t *__restrict f, va_list a);
wint_t fgetwc(FILE *f); wchar_t *fgetws(wchar_t *__restrict s, int n, FILE *__restrict f); wint_t fputwc(wchar_t c, FILE *f); int fputws(const wchar_t *__restrict s, FILE *__restrict f); int fwide(FILE *f, int mode); wint_t getwc(FILE *f); wint_t getwchar(void); wint_t putwc(wchar_t c, FILE *f); wint_t putwchar(wchar_t c); wint_t ungetwc(wint_t c, FILE *f);
double wcstod(const wchar_t *__restrict s, wchar_t **__restrict e); float wcstof(const wchar_t *__restrict s, wchar_t **__restrict e); long double wcstold(const wchar_t *__restrict s, wchar_t **__restrict e); long wcstol(const wchar_t *__restrict s, wchar_t **__restrict e, int b); long long wcstoll(const wchar_t *__restrict s, wchar_t **__restrict e, int b); unsigned long wcstoul(const wchar_t *__restrict s, wchar_t **__restrict e, int b); unsigned long long wcstoull(const wchar_t *__restrict s, wchar_t **__restrict e, int b);
wchar_t *wcscpy(wchar_t *__restrict d, const wchar_t *__restrict s); wchar_t *wcsncpy(wchar_t *__restrict d, const wchar_t *__restrict s, size_t n); wchar_t *wmemcpy(wchar_t *__restrict d, const wchar_t *__restrict s, size_t n); wchar_t *wmemmove(wchar_t *d, const wchar_t *s, size_t n); wchar_t *wcscat(wchar_t *__restrict d, const wchar_t *__restrict s); wchar_t *wcsncat(wchar_t *__restrict d, const wchar_t *__restrict s, size_t n);
int wcscmp(const wchar_t *a, const wchar_t *b); int wcscoll(const wchar_t *a, const wchar_t *b); int wcsncmp(const wchar_t *a, const wchar_t *b, size_t n); size_t wcsxfrm(wchar_t *__restrict d, const wchar_t *__restrict s, size_t n); int wmemcmp(const wchar_t *a, const wchar_t *b, size_t n);
wchar_t *wcschr(const wchar_t *s, wchar_t c); size_t wcscspn(const wchar_t *s, const wchar_t *set); wchar_t *wcspbrk(const wchar_t *s, const wchar_t *set); wchar_t *wcsrchr(const wchar_t *s, wchar_t c); size_t wcsspn(const wchar_t *s, const wchar_t *set); wchar_t *wcsstr(const wchar_t *s, const wchar_t *n); wchar_t *wcstok(wchar_t *__restrict s, const wchar_t *__restrict set, wchar_t **__restrict p); wchar_t *wmemchr(const wchar_t *s, wchar_t c, size_t n); size_t wcslen(const wchar_t *s); wchar_t *wmemset(wchar_t *s, wchar_t c, size_t n);
size_t wcsftime(wchar_t *__restrict d, size_t n, const wchar_t *__restrict f, const struct tm *__restrict t);
wint_t btowc(int c); int wctob(wint_t c); int mbsinit(const mbstate_t *ps); size_t mbrlen(const char *__restrict s, size_t n, mbstate_t *__restrict ps); size_t mbrtowc(wchar_t *__restrict w, const char *__restrict s, size_t n, mbstate_t *__restrict ps); size_t wcrtomb(char *__restrict s, wchar_t c, mbstate_t *__restrict ps); size_t mbsrtowcs(wchar_t *__restrict d, const char **__restrict s, size_t n, mbstate_t *__restrict ps); size_t wcsrtombs(char *__restrict d, const wchar_t **__restrict s, size_t n, mbstate_t *__restrict ps);
")
        ("wctype.h"
         "#include <wchar.h>
typedef int wctype_t; typedef int wctrans_t;
int iswalnum(wint_t c); int iswalpha(wint_t c); int iswblank(wint_t c); int iswcntrl(wint_t c); int iswdigit(wint_t c); int iswgraph(wint_t c); int iswlower(wint_t c); int iswprint(wint_t c); int iswpunct(wint_t c); int iswspace(wint_t c); int iswupper(wint_t c); int iswxdigit(wint_t c); wint_t towlower(wint_t c); wint_t towupper(wint_t c); int iswctype(wint_t c, wctype_t t); wctype_t wctype(const char *p); wint_t towctrans(wint_t c, wctrans_t t); wctrans_t wctrans(const char *p);
")
        ("uchar.h"
         "#include <wchar.h>
typedef unsigned char char8_t; typedef __UINT16_TYPE__ char16_t; typedef __UINT32_TYPE__ char32_t;
size_t mbrtoc8(char8_t *__restrict c, const char *__restrict s, size_t n, mbstate_t *__restrict ps); size_t c8rtomb(char *__restrict s, char8_t c, mbstate_t *__restrict ps); size_t mbrtoc16(char16_t *__restrict c, const char *__restrict s, size_t n, mbstate_t *__restrict ps); size_t c16rtomb(char *__restrict s, char16_t c, mbstate_t *__restrict ps); size_t mbrtoc32(char32_t *__restrict c, const char *__restrict s, size_t n, mbstate_t *__restrict ps); size_t c32rtomb(char *__restrict s, char32_t c, mbstate_t *__restrict ps);
"))
      *math-preludes*))

  ;; a header of C's ends with what the target's system adds to it: <xcc/unix/stdio.h> is there where the systems'
  ;; headers are, and not for a program of the C standard alone
  (defun prelude-with-hooks (name text)
    (let ((out text))
      (dolist (h (os.cc:cc-headers) out)
        (when (string= (second h) name)
          (setq out (format nil "~A#if __has_include(<xcc/~(~A~)/~A>)~%#include <xcc/~(~A~)/~A>~%#endif~%"
                            out (first h) name (first h) name))))))

  ;; (name text layer): C's and the compiler's own have layer 0, a system's the system's bit (src/os/<os>/chead.lisp)
  (defparameter *preludes*
    (append (loop for (name text) in *c-preludes* collect (list name (prelude-with-hooks name text) 0))
            (loop for (os name text) in (os.cc:cc-headers)
                  collect (list (if (assoc name *c-preludes* :test #'string=)
                                    (format nil "xcc/~(~A~)/~A" os name)
                                    name)
                                text (os.cc:cc-layer-bit os)))))

    ;; GCC's built-in forms of library functions [GCC16]: each is the function declared with its type, under the
    ;; library's own name, so a call links to the program's definition or to the C library's. A row is the name,
    ;; the result and the parameters. __SIZE_TYPE__ is defined after this text, so size_t has a name of its own.
    (defparameter *builtin-library*
      '(("abort" "_Noreturn void" "void") ("exit" "_Noreturn void" "int") ("_Exit" "_Noreturn void" "int")
        ("malloc" "void *" "__xcc_size_t") ("calloc" "void *" "__xcc_size_t, __xcc_size_t")
        ("realloc" "void *" "void *, __xcc_size_t") ("free" "void" "void *")
        ("memcpy" "void *" "void *, const void *, __xcc_size_t")
        ("memmove" "void *" "void *, const void *, __xcc_size_t")
        ("mempcpy" "void *" "void *, const void *, __xcc_size_t")
        ("memset" "void *" "void *, int, __xcc_size_t")
        ("memcmp" "int" "const void *, const void *, __xcc_size_t")
        ("memchr" "void *" "const void *, int, __xcc_size_t")
        ("bzero" "void" "void *, __xcc_size_t") ("bcopy" "void" "const void *, void *, __xcc_size_t")
        ("bcmp" "int" "const void *, const void *, __xcc_size_t")
        ("strlen" "__xcc_size_t" "const char *") ("strcpy" "char *" "char *, const char *")
        ("stpcpy" "char *" "char *, const char *") ("strcat" "char *" "char *, const char *")
        ("strncpy" "char *" "char *, const char *, __xcc_size_t")
        ("stpncpy" "char *" "char *, const char *, __xcc_size_t")
        ("strncat" "char *" "char *, const char *, __xcc_size_t")
        ("strcmp" "int" "const char *, const char *")
        ("strncmp" "int" "const char *, const char *, __xcc_size_t")
        ("strncasecmp" "int" "const char *, const char *, __xcc_size_t")
        ("strchr" "char *" "const char *, int") ("strrchr" "char *" "const char *, int")
        ("index" "char *" "const char *, int") ("rindex" "char *" "const char *, int")
        ("strstr" "char *" "const char *, const char *") ("strpbrk" "char *" "const char *, const char *")
        ("strspn" "__xcc_size_t" "const char *, const char *")
        ("strcspn" "__xcc_size_t" "const char *, const char *")
        ("strdup" "char *" "const char *") ("strndup" "char *" "const char *, __xcc_size_t")
        ("printf" "int" "const char *, ...") ("fprintf" "int" "void *, const char *, ...")
        ("sprintf" "int" "char *, const char *, ...")
        ("snprintf" "int" "char *, __xcc_size_t, const char *, ...")
        ("vprintf" "int" "const char *, __builtin_va_list")
        ("vfprintf" "int" "void *, const char *, __builtin_va_list")
        ("vsprintf" "int" "char *, const char *, __builtin_va_list")
        ("vsnprintf" "int" "char *, __xcc_size_t, const char *, __builtin_va_list")
        ("puts" "int" "const char *") ("putchar" "int" "int") ("fputs" "int" "const char *, void *")
        ("fputc" "int" "int, void *") ("fwrite" "__xcc_size_t" "const void *, __xcc_size_t, __xcc_size_t, void *")
        ("sqrt" "double" "double") ("sqrtf" "float" "float") ("floor" "double" "double")
        ("floorf" "float" "float") ("ceil" "double" "double") ("ceilf" "float" "float")
        ("trunc" "double" "double") ("round" "double" "double") ("rint" "double" "double")
        ("fmod" "double" "double, double") ("fmax" "double" "double, double")
        ("fmin" "double" "double, double") ("pow" "double" "double, double") ("exp" "double" "double")
        ("log" "double" "double") ("sin" "double" "double") ("cos" "double" "double")
        ("ldexp" "double" "double, int") ("frexp" "double" "double, int *") ("modf" "double" "double, double *")
        ("modff" "float" "float, float *") ("imaxabs" "long" "long")))

    (defparameter *builtins-text*
     (concatenate 'string
      "int __builtin_popcount(unsigned x); int __builtin_popcountl(unsigned long x); int __builtin_popcountll(unsigned long long x); int __builtin_clz(unsigned x); int __builtin_clzl(unsigned long x); int __builtin_clzll(unsigned long long x); int __builtin_ctz(unsigned x); int __builtin_ctzl(unsigned long x); int __builtin_ctzll(unsigned long long x); int __builtin_parity(unsigned x); int __builtin_parityl(unsigned long x); int __builtin_parityll(unsigned long long x); int __builtin_ffs(int x); int __builtin_ffsl(long x); int __builtin_ffsll(long long x); unsigned short __builtin_bswap16(unsigned short x); unsigned __builtin_bswap32(unsigned x); unsigned long long __builtin_bswap64(unsigned long long x); int __builtin_abs(int x); long __builtin_labs(long x); long long __builtin_llabs(long long x); float __builtin_fabsf(float x); double __builtin_fabs(double x); long double __builtin_fabsl(long double x); float __builtin_copysignf(float x, float y); double __builtin_copysign(double x, double y); float __builtin_inff(void); float __builtin_huge_valf(void); double __builtin_huge_val(void); long double __builtin_huge_vall(void); float __builtin_nanf(const char *s); _Bool __builtin_add_overflow(); _Bool __builtin_sub_overflow(); _Bool __builtin_mul_overflow(); void __builtin_prefetch(const void *p, ...); void __builtin___clear_cache(void *begin, void *end); _Noreturn void __builtin_unreachable(void); _Noreturn void __builtin_trap(void); int __builtin_cbc_cas128(void *addr, void *expected, unsigned long long new_lo, unsigned long long new_hi); void __builtin_cbc_wait(const volatile void *addr, unsigned int ticks); void __builtin_ia32_pause(void); void __builtin_ia32_sfence(void); void __builtin_ia32_lfence(void); void __builtin_ia32_mfence(void); int __builtin_isgreater(); int __builtin_isgreaterequal(); int __builtin_isless(); int __builtin_islessequal(); int __builtin_islessgreater(); int __builtin_isunordered(); typedef __int128 __int128_t; typedef unsigned __int128 __uint128_t; typedef char *__builtin_va_list; char *__xcc_va_area(void);
void __atomic_thread_fence(); void __atomic_signal_fence(); _Bool __atomic_always_lock_free(); _Bool __atomic_is_lock_free(); _Bool __atomic_test_and_set(); void __atomic_clear(); int __atomic_load_n(); void __atomic_load(); void __atomic_store_n(); void __atomic_store(); int __atomic_exchange_n(); void __atomic_exchange(); _Bool __atomic_compare_exchange_n(); _Bool __atomic_compare_exchange(); int __atomic_fetch_add(); int __atomic_fetch_sub(); int __atomic_fetch_and(); int __atomic_fetch_or(); int __atomic_fetch_xor(); int __atomic_fetch_nand(); int __atomic_add_fetch(); int __atomic_sub_fetch(); int __atomic_and_fetch(); int __atomic_or_fetch(); int __atomic_xor_fetch(); int __atomic_nand_fetch();
int __sync_fetch_and_add(); int __sync_fetch_and_sub(); int __sync_fetch_and_and(); int __sync_fetch_and_or(); int __sync_fetch_and_xor(); int __sync_fetch_and_nand(); int __sync_add_and_fetch(); int __sync_sub_and_fetch(); int __sync_and_and_fetch(); int __sync_or_and_fetch(); int __sync_xor_and_fetch(); int __sync_nand_and_fetch(); int __sync_val_compare_and_swap(); _Bool __sync_bool_compare_and_swap(); int __sync_lock_test_and_set(); void __sync_lock_release(); void __sync_synchronize(void);
#define __ATOMIC_RELAXED 0
#define __ATOMIC_CONSUME 1
#define __ATOMIC_ACQUIRE 2
#define __ATOMIC_RELEASE 3
#define __ATOMIC_ACQ_REL 4
#define __ATOMIC_SEQ_CST 5
#define __builtin_expect(e, c) (e)
#define __xcc_va_slot(t) ((sizeof(t) + 7) / 8 * 8)
#define __builtin_va_start(a, ...) ((void)((a) = __xcc_va_area()))
#if __BYTE_ORDER__ == 4321
#define __builtin_va_arg(a, t) (*(t *)(((a) += __xcc_va_slot(t)) - (sizeof(t) < 8 ? sizeof(t) : __xcc_va_slot(t))))
#else
#define __builtin_va_arg(a, t) (*(t *)(((a) += __xcc_va_slot(t)) - __xcc_va_slot(t)))
#endif
#define __builtin_va_end(a) ((void)(a))
#define __builtin_va_copy(d, s) ((void)((d) = (s)))
#define __builtin_offsetof(t, m) ((__SIZE_TYPE__)&((t*)0)->m)
"
      ;; the other __builtin_ forms that the language itself can say [GCC16]: the object size is unknown, which
      ;; is (size_t)-1 for the types 0 and 1 and 0 for 2 and 3, and its argument is not evaluated
      "#define __builtin_object_size(p, t) ((void)sizeof((p) != 0), ((t) & 2 ? (__SIZE_TYPE__)0 : (__SIZE_TYPE__)-1))
#define __builtin_expect_with_probability(e, c, p) (e)
#define __builtin_assume_aligned(p, ...) ((void *)(p))
#define __builtin_inf() __builtin_huge_val()
#define __builtin_infl() __builtin_huge_vall()
typedef __typeof__(sizeof 0) __xcc_size_t;
int __builtin_isnan(double x) __asm__(\"__cf_isnan\");
int __builtin_isinf(double x) __asm__(\"__cf_isinf\");
int __builtin_isfinite(double x) __asm__(\"__cf_isfinite\");
int __builtin_signbit(double x) __asm__(\"__cf_signbit\");
"
      (format nil "~{~A~}"
              (mapcar (lambda (r)
                        (format nil "~A __builtin_~A(~A) __asm__(~S);~%" (second r) (first r) (third r) (first r)))
                      *builtin-library*)))))

(defconstant +npreludes+ #.(length *preludes*))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun text-codes (s) (map 'list #'char-code s))
  (defparameter *prelude-table*
    ;; every prelude's bytes, then the builtins' text: (bytes . offsets), offset k the start of prelude k,
    ;; offset +npreludes+ the builtins' start, and one more the end
    (let ((bytes nil) (offs nil) (at 0))
      (dolist (p *preludes*)
        (push at offs)
        (dolist (c (text-codes (second p))) (push c bytes))
        (setq at (+ at (length (second p)))))
      (push at offs)
      (dolist (c (text-codes *builtins-text*)) (push c bytes))
      (setq at (+ at (length *builtins-text*)))
      (push at offs)
      (cons (nreverse bytes) (nreverse offs)))))

(defconstant +prelude-bytes+ #.(length (car *prelude-table*)))
(declaim (type (simple-array (unsigned-byte 8) (#.(length (car *prelude-table*)))) *prelude-bytes*))
(defvar *prelude-bytes*
  (make-array #.(length (car *prelude-table*)) :element-type '(unsigned-byte 8)
              :initial-contents '#.(car *prelude-table*)))
(declaim (type (simple-array (unsigned-byte 32) (#.(+ 2 (length *preludes*)))) *prelude-off*))
(defvar *prelude-off*
  (make-array #.(+ 2 (length *preludes*)) :element-type '(unsigned-byte 32)
              :initial-contents '#.(cdr *prelude-table*)))

(defun prelude-start (k) (declare (type (unsigned-byte 32) k)) (aref *prelude-off* k))
(defun prelude-len (k)
  "the bytes of prelude K, +npreludes+ for the builtins' text"
  (declare (type (unsigned-byte 32) k))
  (- (aref *prelude-off* (+ k 1)) (aref *prelude-off* k)))

;;; ---- the systems' layer ----------------------------------------------------------------------------------------

(defvar *os-layer* #xFFFFFFFF "the systems whose headers and functions the units see, a bit each; 0: C's alone")
(declaim (type (unsigned-byte 32) *os-layer*))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; the functions (1) and macros (2) that the systems' headers declare: the kind, the name, 0
  (defparameter *os-word-codes*
    (let ((out nil))
      (dolist (w (os.cc:cc-header-words (mapcar #'second *c-preludes*)) (nreverse out))
        (push (if (eq (car w) :function) 1 2) out)
        (loop for c across (cdr w) do (push (char-code c) out))
        (push 0 out)))))

(defconstant +os-word-bytes+ #.(length *os-word-codes*))
(declaim (type (simple-array (unsigned-byte 8) (#.(length *os-word-codes*))) *os-words*))
(defvar *os-words*
  (make-array #.(length *os-word-codes*) :element-type '(unsigned-byte 8) :initial-contents '#.*os-word-codes*))

(defun os-word-next (at)
  "the place after the word at AT of *os-words*"
  (declare (type (unsigned-byte 32) at))
  (loop while (/= (aref *os-words* at) 0) do (setq at (+ at 1)))
  (+ at 1))

(defun os-word-p (id)
  "is the name ID one that only a system's headers declare"
  (declare (type (unsigned-byte 32) id))
  (let ((at 0) (n (name-len id)))
    (declare (type (unsigned-byte 32) at n))
    (loop while (< at +os-word-bytes+)
          do (let ((next (os-word-next at)) (k 0))
               (declare (type (unsigned-byte 32) next k))
               (when (= (- next at 2) n)
                 (loop while (and (< k n) (= (aref *os-words* (+ at 1 k)) (name-byte id k))) do (setq k (+ k 1)))
                 (when (= k n) (return-from os-word-p t)))
               (setq at next)))
    nil))

(defun prelude-find-scr (off len layers)
  "the prelude, of C or of the systems LAYERS, of the header named by the scratch's LEN bytes at OFF, or #xFFFFFFFF"
  (declare (type (unsigned-byte 32) off len layers))
  (let ((r #xFFFFFFFF))
    (declare (type (unsigned-byte 32) r))
    (macrolet ((tries ()
                 `(progn
                    ,@(loop for p in *preludes* for i from 0
                            collect `(when (and (= r #xFFFFFFFF) (= len ,(length (first p)))
                                                ,@(when (/= (third p) 0) `((/= (logand layers ,(third p)) 0)))
                                                ,@(loop for c across (first p) for j from 0
                                                        collect `(= (tx scr (+ off ,j)) ,(char-code c))))
                                       (setq r ,i))))))
      (tries))
    r))
