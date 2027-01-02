/* toolscr.h - the screen of a tool of the build, where nobody reads what it writes (toolscr.c, CTIL_TOOL_SCREEN).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Which system needs it follows from its facts (cmake/platforms.cmake). The host calls tool_screen before the tool's own
 * main, and tool_screen_end before it closes the display or ends the process.
 *
 * What a host gives is in the header that CTIL_TOOL_HOST names, <host>/toolhost.h, all of it static:
 *   TOOL_RGB(c)                            0xRRGGBB as a pixel of the host's pictures
 *   uint64_t tool_usec(void)               a clock that never goes back
 *   int tool_display(uint32_t w, h)        the display taken, for pictures of W x H -> 0, or -1
 *   uint32_t *tool_picture(uint32_t *row)  a picture to draw, *ROW the pixels from a line to the next; NULL: none now
 *   void tool_show(void)                   that picture shown
 *   void tool_frame(void)                  a period of the display waited, and the system's events taken
 *   int tool_ends(void)                    does the system ask for the program's end?
 *   void tool_quit(void)                   the program ended, with status 70, from the screen's thread
 *   int tool_memory(uint64_t *used, *all)  the bytes that the program has, and may have -> 0, or -1: not known
 *   int tool_thread(void (*run)(void))     RUN in a thread that the tool's work does not keep from running -> 0, or -1
 *   void tool_join(void)                   that thread's end waited for, unless it is the one that asks
 *   void tool_say(const char *line)        LINE into the log, whole, and kept whatever happens to the machine after it
 */
#ifndef CTIL_TOOLSCR_H
#define CTIL_TOOLSCR_H
#include "ctilrt.h"
void CTIL_N(tool_screen)(void);
void CTIL_N(tool_screen_end)(void);
#endif
