/* toolhost.h - what a POSIX system gives the screen of a tool (../common/toolscr.h): an app of Android or iOS, whose output
 * nobody reads. SPDX-License-Identifier: GPL-3.0-or-later */
#include <pthread.h>
#include <stdio.h>
#include <sys/resource.h>
#include <time.h>
#include <unistd.h>

#include "../window/toolwin.h"

static pthread_t toolhost_id;
static void (*toolhost_run)(void);

static uint64_t tool_usec(void)
{
	struct timespec t;
	clock_gettime(CLOCK_MONOTONIC, &t);
	return (uint64_t)t.tv_sec * 1000000u + (uint64_t)t.tv_nsec / 1000u;
}

static void tool_frame(void)
{
	struct timespec t = { 0, (long)toolwin_period() * 1000 };
	CTIL_N(win_pump)();
	nanosleep(&t, NULL);
}

static int tool_ends(void) { return CTIL_N(host_win_stamp)(0, CTIL_WIN_STAMP_CLOSE) != 0; }

static void tool_quit(void)
{
	fprintf(stderr, CTIL_NAME ": the system asked for this program's end\n");
	_exit(70);
}

/* what the process has had at the most, for what it has now is another file of each system; and the machine's */
static int tool_memory(uint64_t *used, uint64_t *all)
{
	struct rusage u;
	long pages = sysconf(_SC_PHYS_PAGES), page = sysconf(_SC_PAGESIZE);
	if (getrusage(RUSAGE_SELF, &u) != 0 || pages <= 0 || page <= 0)
		return -1;
#ifdef __APPLE__
	*used = (uint64_t)u.ru_maxrss;
#else
	*used = (uint64_t)u.ru_maxrss << 10;
#endif
	*all = (uint64_t)pages * (uint64_t)page;
	return 0;
}

static void *toolhost_thread(void *arg)
{
	(void)arg;
	toolhost_run();
	return NULL;
}

static int tool_thread(void (*run)(void))
{
	toolhost_run = run;
	return pthread_create(&toolhost_id, NULL, toolhost_thread, NULL) == 0 ? 0 : -1;
}

static void tool_join(void) { pthread_join(toolhost_id, NULL); }
static void tool_say(const char *line) { fputs(line, stderr); }
