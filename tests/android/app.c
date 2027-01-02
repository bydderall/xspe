/* app.c - an Android app's activity and its window (tools/ctil/resolute/android/app.c, window/winand.c), on the
 * building system: this file is the system (ndkfake.h) and the kit's main (kit_main, what app.c's main is built as).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * app again: the main closes its window and opens it again while the activity goes on, as a menu does around its
 *   game: no callback comes, and the window, its size and its focus are there again.
 * app turn: the phone is turned: the window, still the same one, has its new size at the next pump.
 * app tool: the main is a tool's, which computes and draws nothing: its screen does (common/toolscr.c), a picture each
 *   second; and when the activity goes, that ends the process, with status 70, for the main looks for nothing.
 * app back, app quit: the process ends, with the main's status, once both the activity and the main have ended; back:
 *   the activity first, quit: the main first. The system keeps an app's process for its next start, which would find
 *   DESTROYED as this one left it.
 */
#define _GNU_SOURCE
#include "app.h"
#include "state.h"
#include "toolscr.h"
#include "window.h"

#include <pthread.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

enum { WIDTH = 32, HEIGHT = 18, TOOL_WIDTH = 320, TOOL_HEIGHT = 180, STATUS = 7, STAYED = 99 };
struct ANativeWindow { int refs, shown; int32_t w, h; uint32_t px[TOOL_WIDTH * TOOL_HEIGHT]; };

static struct ANativeWindow the_window = { .w = WIDTH, .h = HEIGHT };
static const char *scene;
static atomic_int step, finished;

static void need(int ok, const char *what)
{
	printf("%s: %s\n", ok ? "ok" : "not so", what);
	fflush(stdout);
	if (!ok)
		_exit(1);
}

static void reach(int n)
{
	atomic_store(&step, n);
}

/* until the other thread has come to N: ten seconds at most */
static void await(int n)
{
	struct timespec ms = { 0, 1000000 };
	int k;
	for (k = 0; k < 10000 && atomic_load(&step) < n; k++)
		nanosleep(&ms, NULL);
	need(atomic_load(&step) >= n, "the other thread went on");
}

/* ---- the system: an intent with no arguments, a window and its outermost view, which keeps what is asked of the bars ---- */
static int bars;
static jclass j_class(JNIEnv *e, jobject o) { (void)e; return o; }
static jmethodID j_method(JNIEnv *e, jclass c, const char *n, const char *s) { (void)e, (void)c, (void)s; return n; }
static jobject j_object(JNIEnv *e, jobject o, jmethodID m, ...)
{
	(void)e, (void)o;
	return !strcmp(m, "getWindow") || !strcmp(m, "getDecorView") ? &bars : NULL;
}
static void j_void(JNIEnv *e, jobject o, jmethodID m, ...)
{
	va_list ap;
	(void)e;
	va_start(ap, m);
	if (o == &bars && !strcmp(m, "setSystemUiVisibility"))
		bars = va_arg(ap, jint);
	va_end(ap);
}
static void j_clear(JNIEnv *e) { (void)e; }
static jstring j_string(JNIEnv *e, const char *s) { (void)e, (void)s; return NULL; }
static unsigned char j_check(JNIEnv *e) { (void)e; return 0; }
static const struct JNINativeInterface jni = { .GetObjectClass = j_class, .GetMethodID = j_method,
	.CallObjectMethod = j_object, .CallVoidMethod = j_void, .NewStringUTF = j_string, .ExceptionCheck = j_check,
	.ExceptionClear = j_clear };

int __android_log_print(int prio, const char *tag, const char *fmt, ...)
{
	va_list ap;
	(void)prio;
	va_start(ap, fmt);
	printf("%s: ", tag);
	vprintf(fmt, ap);
	printf("\n");
	va_end(ap);
	fflush(stdout);
	return 0;
}

AConfiguration *AConfiguration_new(void) { return NULL; }
void AConfiguration_delete(AConfiguration *c) { (void)c; }
void AConfiguration_fromAssetManager(AConfiguration *c, AAssetManager *m) { (void)c, (void)m; }
int32_t AConfiguration_getSdkVersion(AConfiguration *c) { (void)c; return 21; }
int32_t AConfiguration_getUiModeNight(AConfiguration *c) { (void)c; return 0; }
ALooper *ALooper_prepare(int opts) { (void)opts; return NULL; }
int ALooper_pollOnce(int ms, int *fd, int *ev, void **data) { (void)ms, (void)fd, (void)ev, (void)data; return ALOOPER_POLL_TIMEOUT; }

void ANativeWindow_acquire(ANativeWindow *w) { w->refs++; }
void ANativeWindow_release(ANativeWindow *w) { w->refs--; }
int32_t ANativeWindow_getWidth(ANativeWindow *w) { return w->w; }
int32_t ANativeWindow_getHeight(ANativeWindow *w) { return w->h; }
int32_t ANativeWindow_setBuffersGeometry(ANativeWindow *w, int32_t x, int32_t y, int32_t f)
{
	(void)f;
	return x == w->w && y == w->h ? 0 : -1;
}
int32_t ANativeWindow_lock(ANativeWindow *w, ANativeWindow_Buffer *b, ARect *r)
{
	(void)r;
	*b = (ANativeWindow_Buffer){ .width = w->w, .height = w->h, .stride = w->w, .bits = w->px };
	return 0;
}
static int others; /* pictures shown that were not the one before */
int32_t ANativeWindow_unlockAndPost(ANativeWindow *w)
{
	static uint32_t last[TOOL_WIDTH * TOOL_HEIGHT];
	w->shown++;
	others += memcmp(last, w->px, sizeof last) != 0;
	memcpy(last, w->px, sizeof last);
	return 0;
}
void ANativeActivity_finish(ANativeActivity *a) { (void)a; atomic_store(&finished, 1); }

/* ---- the rest of an app build ---- */
void ctil_unix_set_ui_prefs(uint32_t v) { (void)v; }
void state_set_android(const char *in, const char *ex) { (void)in, (void)ex; }
int state_base(enum state_kind kind, char *out, size_t cap) { (void)kind, (void)out, (void)cap; return -1; }
int state_enter_android(void) { return 0; }

/* ---- the kit's main, on its own thread ---- */
static void window_works(const char *what, uint32_t w, uint32_t h)
{
	int shown = the_window.shown;
	uint32_t *px;
	CTIL_N(win_pump)();
	printf("%s: flags %u, %ux%u\n", what, CTIL_N(host_win_get)(0, CTIL_WIN_GET_FLAGS),
		CTIL_N(host_win_get)(0, CTIL_WIN_GET_PIXELS) & 0xFFFF, CTIL_N(host_win_get)(0, CTIL_WIN_GET_PIXELS) >> 16);
	need((CTIL_N(host_win_get)(0, CTIL_WIN_GET_FLAGS) & (CTIL_WIN_OPEN | CTIL_WIN_FOCUS | CTIL_WIN_MINIMISED)) ==
		(CTIL_WIN_OPEN | CTIL_WIN_FOCUS), "the window is open, focused and not minimised");
	need(CTIL_N(host_win_get)(0, CTIL_WIN_GET_PIXELS) == (w | h << 16), "its size is the activity's");
	px = CTIL_N(win_pic_begin)(0, w, h);
	need(px != NULL, "a picture can be drawn");
	px[0] = 0xFF123456u;
	need(CTIL_N(win_pic_show)(0, w, h) == 0 && the_window.shown == shown + 1, "and is shown");
}

int kit_main(int argc, char **argv);
int kit_main(int argc, char **argv)
{
	(void)argc, (void)argv;
	await(1);                       /* the activity has its window and its focus */
	if (!strcmp(scene, "tool")) {
		struct timespec work = { 2, 500000000 };
		CTIL_N(tool_screen)();
		nanosleep(&work, NULL);
		need(the_window.shown == 3 && others == 3, "the tool's screen was drawn anew each second");
		reach(2);
		work.tv_sec = 10;
		nanosleep(&work, NULL);
		need(0, "the process ended with the activity");
	}
	need(CTIL_N(win_open)(0, WIDTH, HEIGHT, CTIL_WIN_OPEN_PICTURE) == 0, "the window opens");
	window_works("first", WIDTH, HEIGHT);
	need(bars == 0x1706, "the system's bars are hidden");
	if (!strcmp(scene, "turn")) {
		reach(2);
		await(3);
		window_works("turned", HEIGHT, WIDTH);
		_exit(0);
	}
	if (!strcmp(scene, "again")) {
		CTIL_N(win_close)(0);
		need(the_window.refs == 0, "closed, the activity's window is let go");
		need(CTIL_N(win_open)(0, WIDTH, HEIGHT, CTIL_WIN_OPEN_PICTURE) == 0, "it opens again");
		window_works("again", WIDTH, HEIGHT);
		_exit(0);
	}
	reach(2);
	if (!strcmp(scene, "back"))
		await(3);
	CTIL_N(win_close)(0);
	return STATUS;
}

/* ---- the activity's thread ---- */
int main(int argc, char **argv)
{
	static ANativeActivityCallbacks cb;
	static JNIEnv env = &jni;
	static ANativeActivity act = { .callbacks = &cb, .env = &env };
	struct timespec ms = { 0, 1000000 };
	int k;
	scene = argc > 1 ? argv[1] : "";
	if (strcmp(scene, "again") && strcmp(scene, "turn") && strcmp(scene, "back") && strcmp(scene, "quit") &&
	    strcmp(scene, "tool")) {
		fprintf(stderr, "app: scene \"%s\": again, turn, back, quit or tool\n", scene);
		return 2;
	}
	if (!strcmp(scene, "tool"))
		the_window.w = TOOL_WIDTH, the_window.h = TOOL_HEIGHT;
	ANativeActivity_onCreate(&act, NULL, 0);
	cb.onResume(&act);
	cb.onNativeWindowCreated(&act, &the_window);
	cb.onWindowFocusChanged(&act, 1);
	reach(1);
	await(2);
	if (!strcmp(scene, "quit"))
		for (k = 0; k < 10000 && !atomic_load(&finished); k++)
			nanosleep(&ms, NULL);
	if (!strcmp(scene, "turn")) {
		the_window.w = HEIGHT, the_window.h = WIDTH;
		if (cb.onNativeWindowResized)
			cb.onNativeWindowResized(&act, &the_window);
	} else {
		cb.onDestroy(&act);
	}
	reach(3);
	/* the process ends by itself; ten seconds, and it has stayed */
	for (k = 0; k < 10000; k++)
		nanosleep(&ms, NULL);
	return STAYED;
}
