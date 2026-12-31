/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Regression test for #6392: CBC sys 84 (rlimit) must not collide with
 * CBC sys 85 (cpuid) in an xcc -O2 -static AOT build. */
#include <stdint.h>
#include <stdio.h>
#include <sys/resource.h>

int
main(void)
{
	struct rlimit rl;

	rl.rlim_cur = 0;
	rl.rlim_max = 0;
	if (getrlimit(RLIMIT_STACK, &rl) != 0)
		return 1;
	if (rl.rlim_cur == 0 || rl.rlim_max == 0)
		return 2;
	if (setrlimit(RLIMIT_STACK, &rl) != 0)
		return 3;
#if defined(__x86_64__) || defined(__i386__)
	{
		uint32_t a = 0, b = 0, c = 0, d = 0;
		__asm__ volatile("cpuid"
		                 : "=a"(a), "=b"(b), "=c"(c), "=d"(d)
		                 : "a"(0u), "c"(0u));
		if (a == 0 || (b | c | d) == 0)
			return 4;
	}
#endif
	puts("rlimit_cpuid ok");
	return 0;
}
