/* atwork.c - the screen of a tool of the build (tools/ctil/resolute/common/toolscr.c) over a program that only computes: a
 * picture each second, and the system's "Quit Game", which ends a program that looks for nothing. Our kit has no such
 * menu; the system's error dialog of the kinds from 100 on asks for the same end.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include "check.h"
#include "../../tools/ctil/resolute/lv2/lv2prx.h"

LV2_PRX(int32_t, cellGameContentErrorDialog, int32_t type, int32_t need_kb, uint32_t dir_name);

static void work(uint32_t us)
{
	uint64_t from = lv2_usec();
	while (lv2_usec() - from < us)
		;
}

void CTIL_N(main)(void)
{
	work(2200000);
	check_end("atwork");
#ifdef ATWORK_QUIT
	LV2_PRX_CALL("the system's end of the program", cellGameContentErrorDialog, 100, 0, 0);
	work(5000000);
	lv2_puts("atwork: nobody ended it\n");
#endif
}
