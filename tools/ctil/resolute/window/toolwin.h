/* toolwin.h - the display of a tool's screen (common/toolscr.h) where the host has a window: window 0 of window.h.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef CTIL_TOOLWIN_H
#define CTIL_TOOLWIN_H
#include "window.h"

static uint32_t toolwin_w, toolwin_h;

/* (CTIL_WIN_PIC takes red in the lowest byte, and is the window's order) */
#define TOOL_RGB(c) CTIL_WIN_PIC(0xFF000000u | ((c) & 0xFFu) << 16 | ((c) & 0xFF00u) | ((c) >> 16 & 0xFFu))

static int tool_display(uint32_t w, uint32_t h)
{
	toolwin_w = w;
	toolwin_h = h;
	return CTIL_N(win_open)(0, w, h, CTIL_WIN_OPEN_PICTURE);
}

static uint32_t *tool_picture(uint32_t *row)
{
	*row = toolwin_w;
	return CTIL_N(win_pic_begin)(0, toolwin_w, toolwin_h);
}

static void tool_show(void) { CTIL_N(win_pic_show)(0, toolwin_w, toolwin_h); }

/* a period of the display in us: what the window says, or 59.94 Hz */
static uint32_t toolwin_period(void)
{
	uint32_t mhz = CTIL_N(win_load32)(&CTIL_N(win).refresh_mhz[0]);
	return mhz ? 1000000000u / mhz : 16683u;
}
#endif
