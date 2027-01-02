/* toolhost.h - what Horizon gives the screen of a tool (../common/toolscr.h). SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The pictures go to a layer of the display by disphz.c, for this host has no window of window.h yet. The system asks a
 * program of the homebrew loader for nothing: HOME stops its threads, and closing it there ends the process. */
#include "horizon.h"
#include "hzstart.h"
#include "hzsys.h"

HZ_SVC(GetInfo);
HZ_CONST(+pseudo-process+);
HZ_CONST(info-total-memory);
HZ_CONST(info-used-memory);

#define TOOL_RGB(c) (0xFF000000u | ((c) & 0xFFu) << 16 | ((c) & 0xFF00u) | ((c) >> 16 & 0xFFu))

enum { TOOLHOST_BYTES = 0x80000 }; /* two frames of 320 x 180, their lines aligned */
static _Alignas(4096) uint8_t toolhost_mem[TOOLHOST_BYTES];
static struct hz_layer toolhost_layer;
static struct hz_frames toolhost_frames;
static uint32_t toolhost_running;
static __thread int toolhost_mine; /* 1 in the screen's own thread */

static uint64_t tool_usec(void) { return hz_usec(); }

static int tool_display(uint32_t w, uint32_t h)
{
	uint32_t rc;
	if (hz_frames_bytes(w, h) > TOOLHOST_BYTES)
		return -1;
	rc = hz_layer_open(&toolhost_layer);
	if (!rc)
		rc = hz_frames_open(&toolhost_frames, &toolhost_layer, w, h, toolhost_mem);
	if (rc)
		hz_say_result("the display for a tool's screen", rc);
	return rc ? -1 : 0;
}

static uint32_t *tool_picture(uint32_t *row)
{
	uint32_t *px = NULL;
	if (hz_frame_begin(&toolhost_frames, &toolhost_layer, &px))
		return NULL;
	*row = toolhost_frames.stride;
	return px;
}

static void tool_show(void) { hz_frame_end(&toolhost_frames, &toolhost_layer); }
static void tool_frame(void) { CTIL_N(host_sleep_usec)(16667); } /* the display's 60 Hz */
static int tool_ends(void) { return 0; }
static void tool_quit(void) { }

static int tool_memory(uint64_t *used, uint64_t *all)
{
	return hz_svc_GetInfo(used, HZ_INFO_USED_MEMORY, HZ_PSEUDO_PROCESS, 0) ||
	       hz_svc_GetInfo(all, HZ_INFO_TOTAL_MEMORY, HZ_PSEUDO_PROCESS, 0) ? -1 : 0;
}

static void (*toolhost_run)(void);

static void toolhost_thread(void)
{
	toolhost_mine = 1;
	toolhost_run();
	hz_frames_close(&toolhost_frames, &toolhost_layer);
	hz_layer_close(&toolhost_layer);
	__atomic_store_n(&toolhost_running, 0u, __ATOMIC_RELEASE);
}

static int tool_thread(void (*run)(void))
{
	toolhost_run = run;
	toolhost_running = 1;
	if (hz_thread_start(toolhost_thread) == 0)
		return 0;
	toolhost_running = 0;
	hz_frames_close(&toolhost_frames, &toolhost_layer);
	hz_layer_close(&toolhost_layer);
	return -1;
}

static void tool_join(void)
{
	while (!toolhost_mine && __atomic_load_n(&toolhost_running, __ATOMIC_ACQUIRE))
		CTIL_N(host_sleep_usec)(1000);
}

static void tool_say(const char *line) { hz_say_line(line); }
