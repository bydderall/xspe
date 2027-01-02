/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Constants that one way of a branch reads (sink_to_way.cmake; tools/xcc/src/optsink.lisp). In checked and in wide the other
 * way is the one that runs, and has no business with them; in nested the constant goes through two branches; in both each way
 * reads it, and it stays; in past_loop the way from the loop has it, and who jumps past the loop comes to the same place. */
#include <stdio.h>

static int failed;
static unsigned table[64];

static __attribute__((noinline)) int fail(const char *what, unsigned i)
{
	failed++;
	printf("%s %u\n", what, i);
	return 1;
}

static __attribute__((noinline)) void tell(unsigned long long v) { printf("%llx\n", v); }

static inline int past(unsigned i, unsigned n, const char *what) { return i >= n ? fail(what, i) : 0; }

__attribute__((noinline)) unsigned checked(const unsigned char *at, int n)
{
	unsigned s = 0;
	for (int i = 0; i < n; i++) {
		if (past(at[i], 64, "first"))
			return s;
		s += table[at[i]];
		if (past(s, 100000, "second"))
			return s;
	}
	return s;
}

__attribute__((noinline)) unsigned wide(unsigned x)
{
	unsigned long long v = 0x123456789abcdefull;
	if (x & 1)
		tell(v ^ x);
	return x * 3;
}

__attribute__((noinline)) unsigned nested(unsigned x, unsigned y)
{
	unsigned long long v = 0xfedcba987654321ull;
	x *= 5;
	if (x & 2) {
		y += x;
		if (y & 4)
			tell(v);
	}
	return x + y;
}

__attribute__((noinline)) unsigned both(unsigned x)
{
	unsigned long long v = 0x55aa55aa55aaull;
	if (x & 1)
		tell(v);
	else
		tell(v + x);
	return x;
}

__attribute__((noinline)) unsigned long long past_loop(signed char x, unsigned short y)
{
	if (x > 3)
		for (long i = 1; i != 64; i++)
			y = 0;
	return y * 5ull ^ x;
}

int main(void)
{
	static const unsigned char good[] = { 1, 2, 3, 63 }, bad[] = { 5, 64, 7 }, much[] = { 9, 60, 60, 1 };
	for (unsigned i = 0; i < 64; i++)
		table[i] = i == 60 ? 50001 : i * i;
	printf("%u\n", checked(good, 4));
	printf("%u\n", checked(bad, 3));
	printf("%u\n", checked(much, 4));
	for (unsigned i = 0; i < 4; i++)
		printf("%u %u %u %u\n", wide(i), nested(i, 1), nested(i, 6), both(i));
	printf("%llu %llu\n", past_loop(40, 7), past_loop(2, 7));
	printf("%d\n", failed);
	return 0;
}
