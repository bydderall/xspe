/* objargs.c - arguments that are less than their place on the caller's stack, for an object's tests (object.cmake): the
 * object's side. The host's (objhost.c) calls these, and they call its printf with more than the registers hold.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdarg.h>

struct three {
	char c[3];
};

/* KINDS says what follows: i int, l long long, d double, t a struct three */
long long object_sum(const char *kinds, ...)
{
	va_list a;
	long long s = 0;
	va_start(a, kinds);
	for (; *kinds; kinds++) {
		struct three t;
		switch (*kinds) {
		case 'i': s = s * 10 + va_arg(a, int); break;
		case 'l': s = s * 10 + va_arg(a, long long); break;
		case 'd': s = s * 10 + (long long)va_arg(a, double); break;
		case 't': t = va_arg(a, struct three), s = s * 10 + t.c[0] + t.c[1] + t.c[2]; break;
		}
	}
	va_end(a);
	return s;
}

static int twelve(int a, int b, int c, int d, int e, int f, int g, int h, int i, short j, signed char k, unsigned l)
{
	return a + b + c + d + e + f + g + h + i * 10 + j * 100 + k * 1000 + (int)l * 10000;
}

int object_twelve(int a, int b, int c, int d, int e, int f, int g, int h, int i, short j, signed char k, unsigned l)
{
	printf("places %d %d %d %d %d %d %d %d %d %d %d %ld %d\n", a, b, c, d, e, f, g, h, i, j, k, (long)l, -1);
	return twelve(a, b, c, d, e, f, g, h, i, j, k, l);
}
