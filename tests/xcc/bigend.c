/* bigend.c: check(k) is one thing that a big-endian target lays out its own way: each value is what GCC's
   big-endian ABIs give ([C23] leaves the layout to the implementation). tests/xcc/tests.cmake runs it in the C
   bitcode's interpreter built big-endian. */
#include <stdarg.h>
#include <stdint.h>

struct bits { unsigned a : 4, b : 12, c : 3, d : 13; };
struct odd { unsigned char x; unsigned long long y : 40; };
union word { uint32_t u; uint16_t h[2]; uint8_t b[4]; };

static uint32_t word = 0x01020304;
static struct bits sbits = { 0xa, 0xbcd, 5, 0x1234 };
static struct odd sodd = { 0x11, 0x23456789abULL };
static uint16_t halves[2] = { 0x1122, 0x3344 };
static const char *names[2] = { "ab", "cd" };
static int64_t wide = 0x0102030405060708LL;

static uint32_t be32(const void *p)
{
    const uint8_t *b = p;
    return (uint32_t)b[0] << 24 | (uint32_t)b[1] << 16 | (uint32_t)b[2] << 8 | b[3];
}

/* the bitcode's system call (<xcc/sys.h>) */
long long __xcc_sys(int, ...);

static __attribute__((noinline)) int sum(int n, ...)
{
    va_list ap;
    int s = 0;
    va_start(ap, n);
    for (int i = 0; i < n; i++) {
        s = s * 16 + va_arg(ap, int);
        s = s * 16 + (int)va_arg(ap, long long);
        s = s * 16 + (int)va_arg(ap, double);
    }
    va_end(ap);
    return s;
}

struct three {
    uint8_t b[3];
};

/* the bytes of the caller's places themselves: a value of less than 8 bytes is a place's last ones, as another compiler's
 * code for the target has it (version 2 of the PowerPC64 ABI) */
static __attribute__((noinline)) uint32_t places(int n, ...)
{
    va_list ap;
    const uint8_t *p;
    struct three t;
    va_start(ap, n);
    p = (const uint8_t *)ap;
    if (va_arg(ap, int) != 0x11223344)
        return 1;
    t = va_arg(ap, struct three);
    va_end(ap);
    return (uint32_t)p[4] << 24 | (uint32_t)p[7] << 16 | (uint32_t)p[13] << 8 | (p[15] == t.b[2] ? t.b[0] : 0);
}

static __attribute__((noinline)) int many(int a, int b, int c, int d, int e, int f, int g, int h, char i, short j, int k)
{
    return a + b + c + d + e + f + g + h + i * 100 + j * 1000 + k * 100000;
}

uint32_t
check(uint32_t k)
{
    volatile uint32_t v = 0x0a0b0c0d;
    union word w;
    struct bits lb = { 1, 2, 3, 4 };
    struct odd lo = { 2, 0x1122334455ULL };
    int x = 0x55667788;
    long long ts[2] = { 0, 0 };
    switch (k) {
    case 0: return *(uint8_t *)&word;
    case 1: w.u = v; return (uint32_t)w.b[0] << 8 | w.b[3];
    case 2: w.u = v; return w.h[0];
    case 3: return be32(&sbits);
    case 4: return sbits.a << 28 | sbits.b << 16 | sbits.c << 13 | sbits.d;
    case 5: return be32(&lb);
    case 6: lb.b = 0xfed; lb.d += 7; return be32(&lb);
    case 7: return be32(&sodd);
    case 8: return (uint32_t)(sodd.y >> 8);
    case 9: lo.y += 3; return be32((char *)&lo + 2);
    case 10: return (uint32_t)lo.y;
    case 11: return be32(halves);
    case 12: return (uint32_t)names[1][0] << 8 | (uint32_t)names[0][1];
    case 13: return be32(&wide);
    case 14: return (uint32_t)wide;
    case 15: return sum(2, 1, 2LL, 3.0, 4, 5LL, 6.0);
    case 16: return many(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11);
    case 17: return *(char *)&x;                    /* a narrower load of a wider store */
    case 18: return *(uint16_t *)((char *)&x + 2);
    case 19: return __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__;
    /* the clock's record is the host's: -ENOSYS, and nothing written */
    case 20: return (uint32_t)-__xcc_sys(8, 0, (long long)(uintptr_t)ts) + (uint32_t)(ts[0] != 0) * 1000;
    case 21: {
        struct three t = { { 0x55, 0x66, 0x77 } };
        return places(1, 0x11223344, t);
    }
    default: return 0;
    }
}
