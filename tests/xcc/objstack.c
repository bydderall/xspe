// SPDX-License-Identifier: GPL-3.0-or-later
// The bitcode's stack in an object by xcc -c --tu-obj (src/rec/aot.lisp, aot-stack-bounds), which is the host's: frames of
// every size, recursion by every kind of argument and result, calls back from the host, and cycles that tail calls close.
// tests/xcc/datarel.cmake prints this by xcc and by the build's compiler, and compares.
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

struct big { long a[6]; };
struct pair { double x; long y; };

static int depth(int n, int k)
{
	volatile char b[300];
	b[n % 300] = (char)k;
	return n ? depth(n - 1, k) + (b[n % 300] == (char)k) : 0;
}

static int even(int n);
static int odd(int n) { return n ? even(n - 1) : 0; }
static int even(int n) { return n ? odd(n - 1) : 1; }

// the cycle has a call and a tail call: the way back is the callee's
static int weave(int n);
static int over(int n, int s) { return n & 1 ? over(n - 1, s + 1) : weave(n - s); }
static int weave(int n) { volatile char b[40]; b[1] = 3; return n > 0 ? over(n - 1, 1) + b[1] : 1; }

static struct big make(int n)
{
	struct big r;
	int i;
	if (n > 0) {
		r = make(n - 1);
		for (i = 0; i < 6; i++)
			r.a[i] += i;
		return r;
	}
	memset(&r, 0, sizeof r);
	return r;
}

static double sum(int n, double d, float f) { return n ? sum(n - 1, d, f) + d * f : 0.5; }

static int vsum(int n, ...)
{
	va_list a;
	int i, s = 0;
	va_start(a, n);
	for (i = 0; i < n; i++)
		s += va_arg(a, int);
	va_end(a);
	return s + (n > 2 ? vsum(n - 1, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12) : 0);
}

static int many(int a, int b, int c, int d, int e, int f, int g, int h, int i, int j, int k)
{
	return a ? many(a - 1, b + 1, c, d, e, f, g, h, i, j, k + 1) :
		b + 2 * c + 3 * d + 4 * e + 5 * f + 6 * g + 7 * h + 8 * i + 9 * j + 10 * k;
}

static struct pair turn(struct pair p, int n)
{
	struct pair r;
	if (n)
		return turn(p, n - 1);
	r.x = p.y;
	r.y = (long)p.x;
	return r;
}

static int large(int n)
{
	char b[200000];
	memset(b, n, sizeof b);
	return b[n] + b[sizeof b - 1];
}

// from the host's qsort, which the first is called in again: an entry inside an entry
static int level;
static int by_value(const void *a, const void *b)
{
	int x = *(const int *)a, y = *(const int *)b;
	if (level < 3) {
		int v[3] = { 2, 3, 1 };
		level++;
		qsort(v, 3, sizeof *v, by_value);
		level--;
		if (v[0] != 1 || v[2] != 3)
			return 0;
	}
	return (x > y) - (x < y) + 0 * depth(3, 1);
}

// a machine of labels' addresses: a jump to an address inside the function
static int labels(const char *s)
{
	static const void *const to[] = { &&end, &&add, &&twice, &&call };
	int n = 1;
	goto *to[*s & 3];
add:
	n += 5;
	goto *to[*++s & 3];
twice:
	n *= 2;
	goto *to[*++s & 3];
call:
	n += depth(n & 7, 1);
	goto *to[*++s & 3];
end:
	return n;
}

// two ways out by tails, of functions with frames of two sizes
__attribute__((noinline)) static int either(int n, int a)
{
	return n & 1 ? depth(n, a) : many(a, n, 1, 1, 1, 1, 1, 1, 1, 1, 1);
}

int (*by_pointer)(int, int) = depth;
int nest(int n) { int (*volatile f)(int) = nest; return n ? f(n - 1) + 1 : 0; }

// every divide of every width: a host whose object writes it itself has no interpreter to ask
#define DIV(name, type) \
static long long name(type a, type b) { return (long long)(type)(a / b) * 1000 + (type)(a % b); }
DIV(div_i8, signed char) DIV(div_u8, unsigned char) DIV(div_i16, short) DIV(div_u16, unsigned short)
DIV(div_i32, int) DIV(div_u32, unsigned) DIV(div_i64, long long) DIV(div_u64, unsigned long long)

int main(void)
{
	int v[9] = { 5, 3, 9, 1, 7, 2, 8, 6, 4 }, i;
	struct big b = make(50);
	struct pair p = { 3.5, 42 };
	printf("depth %d %d, cycles %d %d %d\n", depth(10000, 7), by_pointer(500, 3), even(20001), odd(7777), weave(3000));
	printf("results %ld %ld %.3f\n", b.a[1], b.a[5], sum(20, 1.25, 2.0f));
	printf("arguments %d %d\n", vsum(3, 4, 5, 6), many(30, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10));
	p = turn(p, 3);
	printf("divides %lld %lld %lld %lld %lld %lld %lld %lld\n", div_i8(-100, 7), div_u8(200, 7), div_i16(-30000, 7),
	       div_u16(60000, 7), div_i32(-2000000000, 7), div_u32(4000000000u, 7), div_i64(-4000000000000, -7),
	       div_u64(0xFFFFFFFFFFFFFFF0u, 0x7000000000000001u));
	printf("large %d, pair %.1f %ld, pointers %d\n", large(5), p.x, p.y, nest(100));
	printf("labels %d, either %d %d\n", labels("\1\2\3\1\3\2"), either(5, 2), either(6, 3));
	qsort(v, 9, sizeof *v, by_value);
	for (i = 0; i < 9; i++)
		printf("%d", v[i]);
	printf("\n");
	return 0;
}
