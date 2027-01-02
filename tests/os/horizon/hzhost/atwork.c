/* atwork.c - the screen of a tool of the build (tools/ctil/resolute/common/toolscr.c) over a program of Horizon that only
 * computes: a picture each second, and the program returns to its loader with no handle left.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include "horizon.h"
#include "hzstart.h"

void CTIL_N(main)(void)
{
	uint64_t from = hz_usec();
	while (hz_usec() - from < 2200000)
		;
	hz_say_line("atwork: the work is done\n");
}
