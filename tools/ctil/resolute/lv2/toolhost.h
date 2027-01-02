/* toolhost.h - what LV2 gives the screen of a tool (../common/toolscr.h). SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The RSX gets what it gets for each picture of the window, the scaling and the flip (../window/winlv2.c), and no other
 * command. The system's own menu is drawn over a program only with such flips. */
#include "../window/toolwin.h"
#include "lv2.h"
#include "lv2core.h"

static uint64_t toolhost_tid;
static void (*toolhost_run)(void);

static uint64_t tool_usec(void) { return lv2_usec(); }

static void tool_frame(void)
{
	CTIL_N(win_pump)();
	LV2_SC(sys_timer_usleep, toolwin_period());
}

static int tool_ends(void) { return lv2_stop != 0; } /* "Quit Game" of the system's menu */
static void tool_quit(void) { lv2_fatal("the system asked for this program's end", "toolscr.c"); }

static int tool_memory(uint64_t *used, uint64_t *all)
{
	struct {
		uint32_t total, free;
	} m = { 0, 0 };
	if (LV2_SC(sys_memory_get_user_memory_size, lv2_ptr(&m)) != 0)
		return -1;
	*used = m.total - m.free;
	*all = m.total;
	return 0;
}

static void toolhost_thread(void *arg)
{
	(void)arg;
	toolhost_run();
}

static int tool_thread(void (*run)(void))
{
	toolhost_run = run;
	return lv2_thread_start(&toolhost_tid, toolhost_thread, NULL, 1001, 0x4000, "toolscr") == 0 ? 0 : -1;
}

static void tool_join(void) { lv2_thread_join(toolhost_tid); }
static void tool_say(const char *line) { lv2_say_line(line); }
