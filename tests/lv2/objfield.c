/* objfield.c - fields near and past the 16 bits that an instruction has for a displacement, for an object's tests
 * (object.cmake), where more values live than there are registers: the address and the value of a store are then both in
 * memory, and the store has no register to spare.
 * SPDX-License-Identifier: GPL-3.0-or-later */

static unsigned char object_far[2 * 65536] __attribute__((aligned(16)));

#define NEAR_AND_FAR(X) X(1, 32752) X(2, 32760) X(3, 32764) X(4, 32768) X(5, 40000) X(6, -32760) X(7, -32768) X(8, -32776) X(9, -40000)
#define LIVE(X) X(0) X(1) X(2) X(3) X(4) X(5) X(6) X(7) X(8) X(9) X(10) X(11) X(12) X(13) X(14) X(15) X(16) X(17) X(18) X(19) X(20) \
	X(21) X(22) X(23) X(24) X(25) X(26) X(27) X(28) X(29) X(30) X(31) X(32) X(33) X(34) X(35) X(36) X(37) X(38) X(39)

#define MAKE(n) unsigned long long v##n = (x ^ n * 0x0123456789ABCDEFull) * (2 * n + 3);
#define KEEP(n) s = s * 31 + v##n;
/* a place of eight bytes for each, at both of a pointer's sides */
#define AT8(n, d) *(unsigned long long *)(p + d) = v##n;
#define AT4(n, d) *(int *)(p + d + 400 * 4) = (int)v##n + n;
#define AT2(n, d) *(short *)(p + d + 800 * 4) = (short)(v##n >> 7);
#define AT1(n, d) *(signed char *)(p + d + 1200 * 4) = (signed char)(v##n >> 13);
#define BACK(n, d) s = s * 31 + *(unsigned long long *)(p + d) + *(int *)(p + d + 400 * 4) + *(short *)(p + d + 800 * 4) + *(signed char *)(p + d + 1200 * 4);

unsigned long long object_store(unsigned char *p, unsigned long long x)
{
	unsigned long long s = 0;
	LIVE(MAKE)
	NEAR_AND_FAR(AT8)
	NEAR_AND_FAR(AT4)
	NEAR_AND_FAR(AT2)
	NEAR_AND_FAR(AT1)
	LIVE(KEEP)
	return s;
}

unsigned long long object_load(unsigned char *p, unsigned long long s)
{
	NEAR_AND_FAR(BACK)
	return s;
}

void object_fields(void)
{
	unsigned char *p = object_far + 65536;
	unsigned long long a = object_store(p, 0x1122334455667788ull), h = 0;
	unsigned i;
	for (i = 0; i < sizeof object_far; i++)
		h = h * 31 + object_far[i];
	printf("fields %lld %lld %lld\n", (long long)a, (long long)object_load(p, 5), (long long)h);
}
