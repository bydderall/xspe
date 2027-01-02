/* toolscr.c - what the screen shows while a tool of the build works: which one, for how long, and the memory.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * A tool computes for minutes and shows nothing by itself. Where no terminal shows what it writes, a dark screen is taken
 * for a machine that hangs, and a system that draws over a program (the PS3's menu) needs the program's pictures. So a
 * thread beside the tool has the display: it draws the lines anew each second, by the processor, and looks each period for
 * what the system asks. Where that is the program's end, it ends there: what the tool was writing is not finished. Each
 * minute the log gets a line: after a machine that stopped, the last one says when.
 *
 * toolscr.h says what a host gives.
 */
#include <stdint.h>

#include "../../../gui/font.h"
#include "digits.h"
#include "toolscr.h"
#include CTIL_TOOL_HOST

enum {
	PULSE_S = 60, /* between two lines in the log */
	WIDE = 320, HIGH = 180, LEFT = 16, /* dots, which the display makes as large as fit */
	BACK = 0x10141C, INK = 0xE8ECF0, DIM = 0x8C98A8
};

static uint32_t stop, runs, quits;
static char line[96];

/* TEXT with its left upper dot at X, Y, each dot K wide and high -> where the next letter begins. ROW: pixels a line */
static uint32_t put(uint32_t *to, uint32_t row, uint32_t x, uint32_t y, uint32_t k, uint32_t ink, const char *text)
{
	uint32_t r, c;
	for (; *text && x + FONT_SMALL_W * k <= WIDE; text++, x += FONT_SMALL_W * k) {
		uint32_t n = (unsigned char)*text - 32u;
		for (r = 0; r < FONT_SMALL_H * k; r++)
			for (c = 0; c < FONT_SMALL_W * k; c++)
				if (n < 95 && font_small[n][r / k] & 0x80u >> c / k)
					to[(y + r) * row + x + c] = TOOL_RGB(ink);
	}
	return x;
}

static void draw(uint32_t seconds)
{
	uint64_t used, all;
	uint32_t row = WIDE, x, y, *to = tool_picture(&row);
	if (!to)
		return;
	for (y = 0; y < HIGH; y++)
		for (x = 0; x < WIDE; x++)
			to[y * row + x] = TOOL_RGB(BACK);
	put(to, row, LEFT, 48, 3, INK, CTIL_NAME);
	x = put(to, row, LEFT, 84, 2, INK, "at work for ");
	if (seconds >= 60)
		x = put(to, row, put(to, row, x, 84, 2, INK, CTIL_UDEC(seconds / 60)), 84, 2, INK, " min ");
	put(to, row, put(to, row, x, 84, 2, INK, CTIL_UDEC(seconds % 60)), 84, 2, INK, " s");
	if (tool_memory(&used, &all) == 0) {
		x = put(to, row, LEFT, 112, 1, DIM, "memory: ");
		x = put(to, row, put(to, row, x, 112, 1, DIM, CTIL_UDEC(used >> 20)), 112, 1, DIM, " of ");
		put(to, row, put(to, row, x, 112, 1, DIM, CTIL_UDEC(all >> 20)), 112, 1, DIM, " MiB");
	}
	tool_show();
}

/* TEXT at AT in the line for the log -> where the next goes */
static uint32_t add(uint32_t at, const char *text)
{
	while (*text && at < sizeof line - 1)
		line[at++] = *text++;
	line[at] = 0;
	return at;
}

static void pulse(uint32_t seconds)
{
	uint64_t used, all;
	uint32_t n = add(add(0, CTIL_NAME ": at work for "), CTIL_UDEC(seconds));
	n = add(n, " s");
	if (tool_memory(&used, &all) == 0) {
		n = add(add(n, ", memory: "), CTIL_UDEC(used >> 20));
		n = add(add(add(n, " of "), CTIL_UDEC(all >> 20)), " MiB");
	}
	add(n, "\n");
	tool_say(line);
}

static void screen(void)
{
	uint32_t shown = 0, due = PULSE_S;
	uint64_t from = tool_usec();
	while (!__atomic_load_n(&stop, __ATOMIC_ACQUIRE)) {
		uint32_t seconds = (uint32_t)((tool_usec() - from) / 1000000u);
		if (seconds >= shown) {
			draw(seconds);
			shown = seconds + 1;
		}
		if (seconds >= due) {
			pulse(seconds);
			due = seconds + PULSE_S;
		}
		tool_frame();
		if (tool_ends()) {
			quits = 1;
			tool_quit();
		}
	}
}

void CTIL_N(tool_screen)(void)
{
	if (tool_display(WIDE, HIGH) != 0 || tool_thread(screen) != 0) {
		tool_say(CTIL_NAME ": the screen stays as it is while this program works\n");
		return;
	}
	runs = 1;
}

void CTIL_N(tool_screen_end)(void)
{
	__atomic_store_n(&stop, 1u, __ATOMIC_RELEASE);
	if (runs && !quits)
		tool_join();
	runs = 0;
}
