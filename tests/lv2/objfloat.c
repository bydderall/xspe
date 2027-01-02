/* objfloat.c - every scalar float operation of the bitcode over each kind of operand, for an object's tests (object.cmake):
 * an object for a linker has no interpreter to ask for the cases that a host's own instruction gives otherwise, a NaN above
 * all. Each line is one hash an operation; a NaN counts as a NaN, whose bits C does not say.
 * SPDX-License-Identifier: GPL-3.0-or-later */

static unsigned long long object_hash;

static void object_mix(unsigned long long v) { object_hash = (object_hash ^ v) * 0x100000001B3ull, object_hash ^= object_hash >> 29; }
static void object_mix_f(float v)
{
	union { float f; unsigned u; } x = { v };
	object_mix(v != v ? 1 : x.u);
}
static void object_mix_d(double v)
{
	union { double f; unsigned long long u; } x = { v };
	object_mix(v != v ? 1 : x.u);
}

/* zeros, subnormals, halves, the integers' edges, the largest, infinities, a quiet and a signalling NaN */
static const unsigned object_f[] = { 0, 0x80000000u, 1, 0x807FFFFFu, 0x00800000u, 0x3F000000u, 0xBF800000u, 0x3FC00001u, 0x40490FDBu,
	0x4B000001u, 0xCEFFFFFFu, 0x4F7FFFFFu, 0x5EFFFFFFu, 0xDF000000u, 0x7F7FFFFFu, 0x7F800000u, 0xFF800000u, 0x7FC00001u, 0xFF812345u };
static const unsigned long long object_d[] = { 0, 1ull << 63, 1, 0x800FFFFFFFFFFFFFull, 0x0010000000000000ull, 0x3FE0000000000000ull,
	0xBFF0000000000000ull, 0x3FF8000000000001ull, 0x400921FB54442D18ull, 0x36A0000000000001ull, 0x380FFFFFFFFFFFFFull, 0x41DFFFFFFFC00000ull,
	0xC1E0000000000000ull, 0x41EFFFFFFFE00000ull, 0x43DFFFFFFFFFFFFFull, 0xC3E0000000000000ull, 0x43EFFFFFFFFFFFFFull, 0x47EFFFFFEFFFFFFFull,
	0x47EFFFFFF0000000ull, 0x7FEFFFFFFFFFFFFFull, 0x7FF0000000000000ull, 0xFFF0000000000000ull, 0x7FF8000000000001ull, 0xFFF0000012345678ull };
static const long long object_i[] = { 0, 1, -1, 7, -128, 16777217, -16777217, 2147483647, -2147483647 - 1, 4294967295, 9007199254740993,
	-9007199254740993, 1152921573326323713, 9223372036854775807, -9223372036854775807 - 1, -4611686293305294849, 0x7FFFFFBFFFFFFFFF, -1025 };

#define COUNT(a) (int)(sizeof(a) / sizeof *(a))
#define FLOATS(name, type, bits, from, mix, lo31, hi31, lo63, hi63, hi64, hi32)                                                 \
static type name##_at(int i) { union { bits u; type f; } x; x.u = from[i]; return x.f; }                                        \
__attribute__((noinline)) static type name##_add(type a, type b) { return a + b; }                                              \
__attribute__((noinline)) static type name##_sub(type a, type b) { return a - b; }                                              \
__attribute__((noinline)) static type name##_mul(type a, type b) { return a * b; }                                              \
__attribute__((noinline)) static type name##_div(type a, type b) { return a / b; }                                              \
__attribute__((noinline)) static type name##_neg(type a) { return -a; }                                                         \
__attribute__((noinline)) static int name##_cmp(type a, type b)                                                                 \
	{ return (a < b) | (a <= b) << 1 | (a == b) << 2 | (a != b) << 3 | (a > b) << 4 | (a >= b) << 5; }                     \
__attribute__((noinline)) static int name##_i32(type a) { return (int)a; }                                                      \
__attribute__((noinline)) static unsigned name##_u32(type a) { return (unsigned)a; }                                            \
__attribute__((noinline)) static long long name##_i64(type a) { return (long long)a; }                                          \
__attribute__((noinline)) static unsigned long long name##_u64(type a) { return (unsigned long long)a; }                        \
__attribute__((noinline)) static type name##_of_i32(int a) { return (type)a; }                                                  \
__attribute__((noinline)) static type name##_of_u32(unsigned a) { return (type)a; }                                             \
__attribute__((noinline)) static type name##_of_i64(long long a) { return (type)a; }                                            \
__attribute__((noinline)) static type name##_of_u64(unsigned long long a) { return (type)a; }                                   \
static long long name##_done(void) { long long h = (long long)object_hash; object_hash = 0; return h; }                         \
static void name##_all(void)                                                                                                    \
{                                                                                                                               \
	static type (*const two[])(type, type) = { name##_add, name##_sub, name##_mul, name##_div };                           \
	int n = COUNT(from), i, j, k;                                                                                           \
	for (k = 0; k < 4; k++) {                                                                                               \
		for (i = 0; i < n; i++)                                                                                         \
			for (j = 0; j < n; j++)                                                                                 \
				mix(two[k](name##_at(i), name##_at(j)));                                                       \
		printf(#name " +-*/ %d: %lld\n", k, name##_done());                                                             \
	}                                                                                                                       \
	for (i = 0; i < n; i++)                                                                                                 \
		for (j = 0; j < n; j++)                                                                                         \
			object_mix((unsigned)name##_cmp(name##_at(i), name##_at(j)));                                           \
	printf(#name " compare: %lld\n", name##_done());                                                                        \
	for (i = 0; i < n; i++) {                                                                                               \
		type a = name##_at(i);                                                                                          \
		if (a == a)                                                                                                     \
			mix(name##_neg(a));                                                                                     \
		if (a > lo31 && a < hi31)                                                                                       \
			object_mix((unsigned)name##_i32(a));                                                                    \
		if (a > -1 && a < hi32)                                                                                         \
			object_mix(name##_u32(a));                                                                              \
		if (a >= lo63 && a < hi63)                                                                                      \
			object_mix((unsigned long long)name##_i64(a));                                                          \
		if (a > -1 && a < hi64)                                                                                         \
			object_mix(name##_u64(a));                                                                              \
	}                                                                                                                       \
	printf(#name " to integers: %lld\n", name##_done());                                                                    \
	for (i = 0; i < COUNT(object_i); i++) {                                                                                 \
		mix(name##_of_i32((int)object_i[i])), mix(name##_of_u32((unsigned)object_i[i]));                                \
		mix(name##_of_i64(object_i[i])), mix(name##_of_u64((unsigned long long)object_i[i]));                           \
	}                                                                                                                       \
	printf(#name " of integers: %lld\n", name##_done());                                                                    \
}
FLOATS(single, float, unsigned, object_f, object_mix_f, -2147483904.0f, 2147483648.0f, -9223372036854775808.0f, 9223372036854775808.0f,
       18446744073709551616.0f, 4294967296.0f)
FLOATS(real, double, unsigned long long, object_d, object_mix_d, -2147483649.0, 2147483648.0, -9223372036854775808.0, 9223372036854775808.0,
       18446744073709551616.0, 4294967296.0)

__attribute__((noinline)) static float object_narrow(double a) { return (float)a; }
__attribute__((noinline)) static double object_widen(float a) { return a; }

void object_floats(void)
{
	int i;
	single_all();
	real_all();
	for (i = 0; i < COUNT(object_d); i++)
		object_mix_f(object_narrow(real_at(i)));
	for (i = 0; i < COUNT(object_f); i++)
		object_mix_d(object_widen(single_at(i)));
	printf("widths: %lld\n", real_done());
}
