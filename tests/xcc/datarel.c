/* SPDX-License-Identifier: GPL-3.0-or-later
 * The addresses that static data holds, in an object of xcc -c --tu-obj (CBCDREL1, tools/xcc/src/irdata.lisp,
 * src/rec/aot.lisp): the object's place is the linker's and the system's, so each has to be a relocation.
 * What it prints is the same from every compiler (datarel.cmake compares it with the build's). */
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <stdarg.h>
#include <stddef.h>

typedef int op(int, int);

static int add(int a, int b) { return a + b; }
static int sub(int a, int b) { return a - b; }
int shared_mul(int a, int b) { return a * b; }
static double half(double x) { return x * 0.5; }
static int by_value(const void *a, const void *b) { return *(const int *)a - *(const int *)b; }

static const char *const names[] = { "add", "sub", "mul", "" };
static op *const ops[] = { add, sub, shared_mul };
op *exported_op = sub;
static double (*fp)(double) = half;
static int (*order)(const void *, const void *) = by_value;

static int zeroed[1000];
static int filled[4] = { 40, 10, 30, 20 };
static int *const to_zeroed = zeroed, *const in_zeroed = &zeroed[500], *const past_zeroed = zeroed + 1000;
static int *const to_filled = filled, *const past_filled = filled + 4;

struct node { const struct node *next; const char *name; int v[3]; const int *mid; };
static const struct node last = { 0, "last", { 1, 2, 3 }, &last.v[1] };
static const struct node first = { &last, "first", { 4, 5, 6 }, &first.v[2] };
static const struct node *const list = &first;

#ifndef ALIGNED_ONLY	/* datarel.cmake: a linker that takes no pointer out of line */
#pragma pack(push, 1)
#endif
static const struct { char c; const char *s; char d; op *f; } packed = { 'c', "unaligned", 'd', add };
#ifndef ALIGNED_ONLY
#pragma pack(pop)
#endif

/* a later initialiser takes the place of an address: no address is there any more */
static const char *const twice[3] = { [0] = "first", [1] = "gone", [1] = 0, [2] = (const char *)0x12345 };
static union { const char *p; unsigned char b[8]; } over = { .p = "gone", .b = { 1, 2, 3, 4, 5, 6, 7, 8 } };
static const uintptr_t as_number = (uintptr_t)&filled[2];

static const char *words(int i)
{
	static const void *const go[] = { &&zero, &&one, &&many };

	goto *go[i > 2 ? 2 : i];
zero:
	return "zero";
one:
	return "one";
many:
	return "many";
}

/* a label whose address the code takes, beside one that static data holds */
static int label_in_code(int i)
{
	static const void *const there = &&two;
	const void *p = i == 1 ? &&one : &&two;

	if (i == 3)
		return there == &&two;
	goto *p;
one:
	return 10;
two:
	return 20;
}

/* the last initialised object, perhaps: its end is where the zeroed bytes may start */
static int tail[3] = { 7, 8, 9 };
static int *const tail_end = tail + 3;

/* errno is the C library's own, a thread-local object there */
static int errno_of_the_library(void)
{
	int seen;

	errno = 0;
	(void)strtol("99999999999999999999999", 0, 10);
	seen = errno == ERANGE;
	errno = 0;
	return seen;
}

/* a thread of the host's: xcc has no <pthread.h> yet; pthread_t is a word on every system this runs on */
typedef uintptr_t thread;
int pthread_create(thread *, const void *, void *(*)(void *), void *);
int pthread_join(thread, void **);

/* what each thread has of its own: with a value and zeroed, of the file, and of two functions under one name */
static _Thread_local int mine = 5;
_Thread_local long long big[40];
static int next_a(void) { static _Thread_local int n = 100; return n++; }
static int next_b(void) { static _Thread_local int n = 200; return n += 10; }
static int next_c(void) { static _Thread_local int n; return --n; }

static void *in_thread(void *p)
{
	mine += *(int *)p;
	big[39] = mine;
	*(int *)p = (int)(big[39] * 100) + (next_a() == 100) + (next_b() == 210) + (next_c() == -1) + (big[3] == 0);
	return p;
}

/* arguments past the registers, named and not */
static int sum_of(int n, ...)
{
	va_list ap;
	int s = 0;

	va_start(ap, n);
	for (int i = 0; i < n; i++)
		s = s * 3 + va_arg(ap, int);
	va_end(ap);
	return s;
}

static int order_made[4], made;
static void __attribute__((constructor)) first_made(void) { order_made[made++] = 1; }
static void __attribute__((constructor)) then_made(void) { order_made[made++] = 2; }
static void __attribute__((constructor(200))) before_them(void) { order_made[made++] = 3; }
static void __attribute__((constructor(101))) before_all(void) { order_made[made++] = 4; }

int main(void)
{
	int sum = 0, add = 2;
	void *back = 0;
	thread t;

	for (int i = 0; i < 3; i++)
		printf("%s %d\n", names[i], ops[i](12, 5));
	printf("[%s] %d %g\n", names[3], exported_op(1, 9), fp(5));
	printf("same %d %d %d\n", ops[0] == add, exported_op == sub, fp == half);
	zeroed[500] = 77;
	printf("zeroed %d %td %td\n", *in_zeroed, in_zeroed - to_zeroed, past_zeroed - zeroed);
	qsort(to_filled, past_filled - to_filled, sizeof *to_filled, order);
	for (const int *p = filled; p != past_filled; p++)
		printf("%d ", *p);
	for (const struct node *n = list; n; n = n->next)
		printf("%s %d ", n->name, *n->mid);
	printf("\n%c %s %c %d\n", packed.c, packed.s, packed.d, packed.f(20, 3));
	printf("%s %d %lx\n", twice[0], twice[1] == NULL, (unsigned long)(uintptr_t)twice[2]);
	for (int i = 0; i < 8; i++)
		printf("%d", over.b[i]);
	printf(" %d\n", as_number == (uintptr_t)&filled[2]);
	printf("%s %s %s\n", words(0), words(1), words(9));
	printf("%d %d %d\n", label_in_code(1), label_in_code(2), label_in_code(3));
	printf("errno %d\n", errno_of_the_library());
	for (const int *p = tail; p != tail_end && p - tail < 100; p++)
		sum += *p;
	printf("tail %d %td\n", sum, tail_end - tail);
	printf("constructors %d: %d %d %d %d\n", made, order_made[0], order_made[1], order_made[2], order_made[3]);
	for (int i = 0; i < 2; i++) {
		int a = next_a(), b = next_b(), c = next_c();

		printf("own %d %d %d\n", a, b, c);
	}
	if (pthread_create(&t, 0, in_thread, &add) || pthread_join(t, &back) || back != &add)
		return 1;
	printf("thread %d, here %d %lld\n", add, mine, big[39]);
	printf("%d %s %g %c %ld %d %s %g %d %u %d\n", 1, "two", 3.5, '4', 5L, 6, "seven", 8.25, 9, 10u, sum_of(9, 1, 2, 0, 1, 2, 0, 1, 2, 1));
	return 0;
}
