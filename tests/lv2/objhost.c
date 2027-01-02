/* objhost.c - what a program of an object's tests (tests/xcc/objstack.c) calls of a C library, on LV2, which has none: the
 * host's side of the calls into C, by the system's own compiler, and the program's start.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdarg.h>
#include <stddef.h>

#include "check.h"

int object_main(void);
struct three {
	char c[3];
};
long long object_sum(const char *kinds, ...); /* objargs.c */
int object_twelve(int a, int b, int c, int d, int e, int f, int g, int h, int i, short j, signed char k, unsigned l);
void object_floats(void); /* objfloat.c */
void object_fields(void); /* objfield.c */
int printf(const char *f, ...);
void qsort(void *at, size_t n, size_t size, int (*less)(const void *, const void *));

static void number(unsigned long long v, int width)
{
	char s[24];
	int i = 23;
	s[i] = 0;
	do {
		s[--i] = (char)('0' + v % 10);
		v /= 10;
	} while (v || 23 - i < width);
	lv2_puts(s + i);
}

/* %d, %ld, %lld and %.Nf */
int printf(const char *f, ...)
{
	va_list a;
	va_start(a, f);
	for (; *f; f++) {
		long long v;
		int l = 0, d = 0, i;
		if (*f != '%') {
			lv2_putc(*f);
			continue;
		}
		for (f++; *f == 'l' || *f == '.' || (*f >= '0' && *f <= '9'); f++)
			if (*f == 'l')
				l++;
			else if (*f != '.')
				d = *f - '0';
		if (*f == 'f') {
			double x = va_arg(a, double), one = 1;
			for (i = 0; i < d; i++)
				one *= 10;
			if (x < 0) {
				lv2_putc('-');
				x = -x;
			}
			v = (long long)(x * one + 0.5);
			number((unsigned long long)v / (unsigned long long)one, 1);
			lv2_putc('.');
			number((unsigned long long)v % (unsigned long long)one, d);
			continue;
		}
		v = l ? va_arg(a, long long) : va_arg(a, int);
		if (v < 0)
			lv2_putc('-');
		number(v < 0 ? 0ull - (unsigned long long)v : (unsigned long long)v, 1);
	}
	va_end(a);
	return 0;
}

void qsort(void *at, size_t n, size_t size, int (*less)(const void *, const void *))
{
	char *b = at, t;
	size_t i, j, k;
	for (i = 1; i < n; i++)
		for (j = i; j && less(b + (j - 1) * size, b + j * size) > 0; j--)
			for (k = 0; k < size; k++)
				t = b[j * size + k], b[j * size + k] = b[(j - 1) * size + k], b[(j - 1) * size + k] = t;
}

void CTIL_N(main)(void)
{
	struct three t = { { 1, 2, 3 } };
	object_main();
	printf("%d ", object_twelve(1, 2, 3, 4, 5, 6, 7, 8, 9, -10, -11, 12));
	printf("%lld\n", object_sum("iildlilidt", -1, -2, -3ll, -4.0, -5ll, -6, -7ll, -8, -9.0, t));
	object_floats();
	object_fields();
	check_end("object");
}
