/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Registers saved over calls that hold a constant (constant_saves.cmake; tools/xcc/src/optsaves.lisp). In stepped the
 * address of cpu is set once and lives over two calls of a loop. The others have to keep their saves: two_values
 * comes to its call with one of two constants, counted changes what it saves, narrowed has values narrower than a
 * register, each written after its initialiser: one that nobody writes is a number in the code (lknown.lisp). */
#include <stdint.h>
#include <stdio.h>

#define NOINLINE __attribute__((noinline))

struct cpu {
	uint32_t pc, next;
	uint64_t count;
	uint8_t flag, last;
};
static struct cpu cpu;
static uint32_t words[8] = { 3, 1, 4, 1, 5, 9, 2, 6 };

NOINLINE uint32_t fetch(uint32_t pc) { return words[pc & 7]; }
NOINLINE uint32_t execute(struct cpu *c, uint32_t w) { c->count += w; return w & 1; }

static inline uint32_t
step(struct cpu *c)
{
	uint32_t w = fetch(c->pc), r;

	c->last = c->flag;
	c->next = c->pc + 1;
	r = execute(c, w);
	c->flag = (uint8_t)r;
	c->pc = c->next + (c->last & r);
	return r;
}

NOINLINE uint64_t
stepped(int n)
{
	struct cpu *c = &cpu;
	uint64_t odd = 0;

	while (n-- > 0)
		odd += step(c);
	return odd + c->count * 1000 + c->pc;
}

NOINLINE uint64_t
two_values(uint64_t x)
{
	uint64_t k = x & 1 ? 17 : 1000003;

	x += fetch((uint32_t)x);
	return x * k + k;
}

NOINLINE uint64_t
counted(int n)
{
	uint64_t k = 5, s = 0;

	for (int i = 0; i < n; i++) {
		s += k * fetch((uint32_t)i);
		k += 7;
	}
	return s + k;
}

NOINLINE uint64_t
narrowed(int32_t x)
{
	int32_t k = 0;
	int8_t b = 0;
	uint16_t h = 0;
	uint64_t u;

	k = -7;
	b = -3;
	h = 65000;
	u = fetch((uint32_t)x);
	return (uint64_t)(uint32_t)k * (u + 1) + ((uint64_t)(uint32_t)k ^ (uint64_t)(uint32_t)x)
	    + (uint64_t)(uint8_t)b * (u + 2) + ((uint64_t)(uint8_t)b ^ u)
	    + (uint64_t)(uint16_t)h * (u + 3) + ((uint64_t)(uint16_t)h ^ (u + 1));
}

uint64_t
helper_with_save(uint64_t x)
{
	return x * 3 + fetch((uint32_t)x);
}

NOINLINE uint64_t
inlined_save(uint64_t y)
{
	return (99 + helper_with_save(y)) + ((y + 10) + helper_with_save(7));
}

int
main(void)
{
	uint64_t s = stepped(1000);

	printf("%llu %u %llu\n", (unsigned long long)s, cpu.pc, (unsigned long long)cpu.count);
	for (int i = 0; i < 9; i++)
		printf("%llu %llu %llu %llu\n", (unsigned long long)two_values((uint64_t)i), (unsigned long long)counted(i),
		    (unsigned long long)narrowed(i - 4), (unsigned long long)inlined_save((uint64_t)i));
	return 0;
}
