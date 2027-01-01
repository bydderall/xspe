/* step.c - a step of make.cmake's recipes: it says its options and ends with the status that the first one names, or not at
 * all when that is "--dies". It must not see who is started after it (lv2.c, --back).
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include "check.h"

#define EA 0x02000000u

void CTIL_N(main)(void)
{
	char got[64];
	int32_t i, n;
	uint32_t status = 0;
	for (i = 0; (n = CTIL_N(host_arg)((uint32_t)i, EA, sizeof got - 1)) >= 0; i++) {
		CTIL_N(host_mem_get)((uint8_t *)got, EA, (uint32_t)n);
		got[n] = 0;
		lv2_puts("an option: ");
		lv2_puts(got);
		lv2_putc('\n');
		if (i == 0 && !strcmp(got, "--dies"))
			lv2_fatal("as it was told to", "step.c");
		if (i == 1)
			status = (uint32_t)(got[0] - '0');
	}
	CTIL_N(host_exit_status)((int32_t)status);
}
