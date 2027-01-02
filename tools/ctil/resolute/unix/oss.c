/* oss.c - the unix resolute's OSS audio device: the audio state's ring is the
 * device's own buffer (docs/audio.md, "Hosts").
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Open Sound System, as FreeBSD's sound(4) gives it [OSS4-PG] [FBSD-SOUND]
 * [FBSD-SOUNDCARD-H]: the device is opened write-only, then its fragments
 * (SNDCTL_DSP_SETFRAGMENT: the ring's period and periods, a power of two of
 * bytes each), format, channels and rate are asked for and what the driver
 * granted is read back (GETOSPACE). The buffer is then mapped (mmap,
 * PROT_WRITE and MAP_SHARED) over the ring's pages in guest memory, so the
 * mixer writes its frames into the buffer the driver reads: no copy of ours.
 * The device starts with SETTRIGGER (off, then PCM_ENABLE_OUTPUT) when the
 * ring is full (the writer's first wait, or a whole ring given), and its
 * place is GETOPTR's ptr, the byte it reads next, with the whole rings that
 * went past a late look counted by the clock. A device that refuses the map is
 * written whole periods (write(2), blocking: the kernel's copy).
 *
 * A mapped device never stops: it plays its buffer round and round. When it
 * reads past the last period given to it (an underrun: the machine was
 * slower than the device), what it reads is a ring old. The count of what it
 * took then skips whole rings, so it stays behind the writer, and the bytes
 * between it and the writer are made silence: the device plays silence until
 * it reaches the new frames. The latency after that is up to a ring more.
 *
 * Built only with CTIL_HAVE_OSS (cmake: <sys/soundcard.h> is there).
 */
#if defined(__FreeBSD__)
/* FreeBSD: _XOPEN_SOURCE leaves __BSD_VISIBLE 0, which hides the u_int and u_long that
 * <sys/soundcard.h>'s ioctl numbers are made of */
#define __BSD_VISIBLE 1
#endif
#define _XOPEN_SOURCE 700 /* O_CLOEXEC, clock_gettime and nanosleep under -std=c23 */
#define _DEFAULT_SOURCE   /* glibc: the mmap flags under -std=c23 */
#include "oss.h"

#ifdef CTIL_HAVE_OSS

#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <sys/soundcard.h>
#include <time.h>
#include <unistd.h>
#ifdef __FreeBSD__
#include <sys/sysctl.h>
#include <sys/types.h>
#endif

/* the older OSS 3 headers (Linux's <sys/soundcard.h>) name the map's capability DSP_CAP_MMAP and have no GETERROR */
#ifndef PCM_CAP_MMAP
#define PCM_CAP_MMAP DSP_CAP_MMAP
#endif

static const int oss_afmt[4] = { AFMT_S16_LE, AFMT_S16_BE, AFMT_S8, AFMT_U8 };
static const char *const oss_fmt_name[4] = { "s16le", "s16be", "s8", "u8" };

static int oss_fail(struct oss_out *o, const char *what)
{
	snprintf(o->why, sizeof o->why, "%s: %s", what, strerror(errno));
	return -1;
}

/* the pcm unit DEV names (FreeBSD: /dev/dspN, /dev/dspN.M; /dev/dsp the default unit), -1 */
static int oss_unit(const char *dev)
{
#ifdef __FreeBSD__
	const char *p = strrchr(dev, '/');
	int unit;
	size_t n = sizeof unit;
	p = p ? p + 1 : dev;
	if (strncmp(p, "dsp", 3) == 0 && p[3] >= '0' && p[3] <= '9')
		return (int)strtol(p + 3, NULL, 10);
	if (strcmp(p, "dsp") == 0 && sysctlbyname("hw.snd.default_unit", &unit, &n, NULL, 0) == 0)
		return unit;
#else
	(void)dev;
#endif
	return -1;
}

/* the rate the unit mixes at: FreeBSD's vchans mix every stream at dev.pcm.N.play.vchanrate, and a stream at
   another rate goes through the feeder's rate converter first [FBSD-SOUND] (read only: the settings are the
   user's) -> 0 when unknown */
static unsigned oss_native_rate(int unit)
{
#ifdef __FreeBSD__
	char name[64];
	int v = 0;
	size_t n = sizeof v;
	if (unit < 0)
		return 0;
	snprintf(name, sizeof name, "dev.pcm.%d.play.vchans", unit);
	if (sysctlbyname(name, &v, &n, NULL, 0) != 0 || v == 0)
		return 0;
	snprintf(name, sizeof name, "dev.pcm.%d.play.vchanrate", unit);
	n = sizeof v;
	if (sysctlbyname(name, &v, &n, NULL, 0) == 0 && v > 0)
		return (unsigned)v;
#else
	(void)unit;
#endif
	return 0;
}

/* the fragments granted, read back. A driver that converts the rate itself (virtual_oss) may grant fragments that are
   not whole frames (1026 bytes): the ring's period is then the whole frames in one, and the ring is written, not
   mapped (oss_map), for the device's buffer is not frag * frags bytes */
static int oss_space(struct oss_out *o)
{
	audio_buf_info bi;
	if (ioctl(o->fd, SNDCTL_DSP_GETOSPACE, &bi) != 0)
		return oss_fail(o, "SNDCTL_DSP_GETOSPACE");
	if (bi.fragsize < (int)o->bpf || bi.fragstotal < 2) {
		snprintf(o->why, sizeof o->why, "the driver granted %d fragments of %d bytes: no ring of two periods",
			 bi.fragstotal, bi.fragsize);
		return -1;
	}
	o->granted = (unsigned)bi.fragsize;
	o->frag = o->granted - o->granted % o->bpf;
	o->frags = (unsigned)bi.fragstotal;
	o->bytes = o->frag * o->frags;
	return 0;
}

static int oss_fragments(struct oss_out *o, unsigned bytes, unsigned count)
{
	int arg, ln = 4;
	while ((1u << ln) < bytes && ln < 16)
		ln++;
	arg = (int)((count & 0x7FFFu) << 16) | ln;
	if (ioctl(o->fd, SNDCTL_DSP_SETFRAGMENT, &arg) != 0)
		return oss_fail(o, "SNDCTL_DSP_SETFRAGMENT");
	return 0;
}

int oss_open(struct oss_out *o, const char *dev, unsigned fmt, unsigned rate, unsigned period, unsigned periods)
{
	int v;
	memset(o, 0, sizeof *o);
	o->fd = -1;
	if (!dev || !*dev)
		dev = "/dev/dsp";
	if (fmt > OSS_FMT_U8)
		fmt = OSS_FMT_S16LE;
	o->unit = oss_unit(dev);
	o->native_rate = oss_native_rate(o->unit);
	o->fd = open(dev, O_WRONLY | O_CLOEXEC);
	if (o->fd < 0)
		return oss_fail(o, dev);
	if (ioctl(o->fd, SNDCTL_DSP_GETCAPS, &v) != 0) {
		oss_fail(o, "SNDCTL_DSP_GETCAPS (not an OSS device)");
		oss_close(o);
		return -1;
	}
	o->caps = (unsigned)v;
	o->bpf = (fmt >= OSS_FMT_S8 ? 1 : 2) * 2;
	/* the fragments first: the OSS 4 guide asks for them before the format and the rate [OSS4-PG] */
	if (oss_fragments(o, period * o->bpf, periods) != 0)
		goto fail;
	v = oss_afmt[fmt];
	if (ioctl(o->fd, SNDCTL_DSP_SETFMT, &v) != 0) {
		oss_fail(o, "SNDCTL_DSP_SETFMT");
		goto fail;
	}
	for (o->fmt = 0; o->fmt < 4 && oss_afmt[o->fmt] != v; o->fmt++)
		;
	if (o->fmt == 4) {
		snprintf(o->why, sizeof o->why, "the driver granted the format %#x, which the mixer does not write", v);
		goto fail;
	}
	o->bpf = (o->fmt >= OSS_FMT_S8 ? 1 : 2) * 2;
	v = 2;
	if (ioctl(o->fd, SNDCTL_DSP_CHANNELS, &v) != 0 || v != 2) {
		if (v != 2)
			snprintf(o->why, sizeof o->why, "the driver granted %d channels, not 2", v);
		else
			oss_fail(o, "SNDCTL_DSP_CHANNELS");
		goto fail;
	}
	o->channels = 2;
	v = (int)(rate ? rate : o->native_rate ? o->native_rate : 48000);
	if (ioctl(o->fd, SNDCTL_DSP_SPEED, &v) != 0 || v <= 0) {
		oss_fail(o, "SNDCTL_DSP_SPEED");
		goto fail;
	}
	o->rate = (unsigned)v;
	if (oss_space(o) != 0)
		goto fail;
	return 0;
fail:
	oss_close(o);
	return -1;
}

int oss_set_rate(struct oss_out *o, unsigned rate)
{
	unsigned frag = o->frag, frags = o->frags, was = o->rate;
	int v = (int)rate;
	if (rate == o->rate)
		return 0;
	if (ioctl(o->fd, SNDCTL_DSP_SPEED, &v) != 0 || v <= 0)
		return oss_fail(o, "SNDCTL_DSP_SPEED");
	o->rate = (unsigned)v;
	if (oss_space(o) != 0)
		return -1;
	if (o->frag != frag || o->frags != frags) {
		if (oss_fragments(o, frag, frags) != 0 || oss_space(o) != 0)
			return -1;
	}
	return o->frag != frag || o->frags != frags || o->rate != was;
}

int oss_map(struct oss_out *o, void *at)
{
	long page = sysconf(_SC_PAGESIZE);
	void *m;
	if (!(o->caps & PCM_CAP_MMAP)) {
		snprintf(o->why, sizeof o->why, "the device does not say it maps (no PCM_CAP_MMAP)");
		return -1;
	}
	if (o->granted != o->frag) {
		snprintf(o->why, sizeof o->why, "the device's fragments of %u bytes are not whole frames of %u",
			 o->granted, o->bpf);
		return -1;
	}
	if (at && (((uintptr_t)at | o->bytes) & (uintptr_t)(page - 1))) {
		snprintf(o->why, sizeof o->why, "the ring (%u bytes at %p) is not whole pages of %ld", o->bytes, at, page);
		return -1;
	}
	m = mmap(at, o->bytes, PROT_WRITE, MAP_SHARED | (at ? MAP_FIXED : 0), o->fd, 0);
	if (m == MAP_FAILED) {
		oss_fail(o, "mmap of the device's buffer");
		if (at) {
			/* MAP_FIXED took the caller's pages away when it failed: give them back */
			if (mmap(at, o->bytes, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_FIXED, -1, 0) == MAP_FAILED)
				snprintf(o->why, sizeof o->why, "mmap failed, and the ring's pages could not be mapped again");
		}
		return -1;
	}
	o->buf = m;
	o->mapped = 1;
	memset(o->buf, o->fmt == OSS_FMT_U8 ? 0x80 : 0, o->bytes);
	return 0;
}

int oss_remap(struct oss_out *o, void *at)
{
	if (!o->mapped)
		return 0;
	if (mmap(at, o->bytes, PROT_WRITE, MAP_SHARED | MAP_FIXED, o->fd, 0) != MAP_FAILED)
		return 0;
	oss_fail(o, "mmap of the device's buffer again");
	mmap(at, o->bytes, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_FIXED, -1, 0);
	o->mapped = 0;
	o->buf = NULL;   /* guest memory's now: never unmapped by oss_close */
	o->stalled = 1;
	return -1;
}

static uint64_t oss_now_us(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000u + (uint64_t)ts.tv_nsec / 1000u;
}

int oss_start(struct oss_out *o)
{
	int v = 0;
	count_info ci;
	if (ioctl(o->fd, SNDCTL_DSP_SETTRIGGER, &v) != 0)
		return oss_fail(o, "SNDCTL_DSP_SETTRIGGER 0");
	v = PCM_ENABLE_OUTPUT;
	if (ioctl(o->fd, SNDCTL_DSP_SETTRIGGER, &v) != 0)
		return oss_fail(o, "SNDCTL_DSP_SETTRIGGER PCM_ENABLE_OUTPUT");
	if (ioctl(o->fd, SNDCTL_DSP_GETOPTR, &ci) != 0)
		return oss_fail(o, "SNDCTL_DSP_GETOPTR");
	o->last_ptr = (unsigned)ci.ptr % o->bytes;
	o->last_us = oss_now_us();
	o->taken = 0;
	o->started = 1;
	return 0;
}

/* the bytes the device took since the trigger, by GETOPTR's ptr. Whole rings that went past between two looks (a
   look late by more than a ring) are counted by the time between the looks at the rate: GETOPTR's blocks and bytes
   would say it too, but FreeBSD counts them on the writer's side, a ring ahead in a mapped buffer (dsp.c's
   SNDCTL_DSP_GETOPTR, buffer.c's sndbuf_acquire [FBSD-SRC]) */
static uint64_t oss_look(struct oss_out *o)
{
	count_info ci;
	uint64_t d, now, expect;
	if (!o->started || ioctl(o->fd, SNDCTL_DSP_GETOPTR, &ci) != 0)
		return o->taken;
	now = oss_now_us();
	d = ((unsigned)ci.ptr % o->bytes + o->bytes - o->last_ptr) % o->bytes;
	expect = (now - o->last_us) * o->rate / 1000000u * o->bpf;
	if (expect > d + o->bytes / 2)
		d += (expect - d + o->bytes / 2) / o->bytes * o->bytes;
	o->last_ptr = (unsigned)ci.ptr % o->bytes;
	o->last_us = now;
	o->taken += d;
	return o->taken;
}

uint64_t oss_taken(struct oss_out *o, uint64_t committed)
{
	int64_t ring = (int64_t)o->bytes, w = (int64_t)committed, at = (int64_t)oss_look(o) + o->shift;
	uint8_t fill = o->fmt == OSS_FMT_U8 ? 0x80 : 0;
	if (at < w - ring) {
		/* the writer is more than a ring ahead of the device: its count moved on without it (a state load) */
		o->shift += (w - ring - at + ring - 1) / ring * ring;
		at = (int64_t)o->taken + o->shift;
	}
	if (at > w) {
		/* an underrun: the device read past the writer */
		int64_t from, to;
		o->underruns++;
		o->shift -= (at - w + ring - 1) / ring * ring;
		at = (int64_t)o->taken + o->shift;
		/* silence from where the device reads to the writer's next byte */
		from = at % ring;
		to = w % ring;
		if (from < to)
			memset(o->buf + from, fill, (size_t)(to - from));
		else if (at < w) {
			memset(o->buf + from, fill, (size_t)(ring - from));
			memset(o->buf, fill, (size_t)to);
		}
	}
	return at < 0 ? 0 : (uint64_t)at;
}

uint64_t oss_wait(struct oss_out *o, uint64_t want, uint64_t committed, unsigned timeout_ms)
{
	uint64_t at, last, since = oss_now_us() / 1000u;
	if (!o->started && oss_start(o) != 0) {
		o->stalled = 1;
		return committed;
	}
	at = last = oss_taken(o, committed);
	while (at < want && !o->stalled) {
		/* asleep for the bytes still to go, by the rate: at least 1 ms, at most a fragment's time */
		uint64_t us = (want - at) / o->bpf * 1000000u / o->rate, frag_us = (uint64_t)o->frag / o->bpf * 1000000u / o->rate;
		struct timespec ts;
		if (us > frag_us)
			us = frag_us;
		if (us < 1000)
			us = 1000;
		ts.tv_sec = (time_t)(us / 1000000u);
		ts.tv_nsec = (long)(us % 1000000u) * 1000;
		nanosleep(&ts, NULL);
		at = oss_taken(o, committed);
		if (at != last) {
			last = at;
			since = oss_now_us() / 1000u;
		} else if (oss_now_us() / 1000u - since > timeout_ms) {
			o->stalled = 1;
			snprintf(o->why, sizeof o->why, "the device took nothing for %u ms", timeout_ms);
			return committed;
		}
	}
	return o->stalled ? committed : at;
}

int oss_write(struct oss_out *o, const void *p, size_t n)
{
	const uint8_t *b = p;
	while (n > 0) {
		ssize_t w = write(o->fd, b, n);
		if (w < 0) {
			if (errno == EINTR)
				continue;
			o->stalled = 1;
			return oss_fail(o, "write to the device");
		}
		b += w;
		n -= (size_t)w;
	}
	return 0;
}

int oss_delay(struct oss_out *o)
{
	int v;
	return o->fd >= 0 && ioctl(o->fd, SNDCTL_DSP_GETODELAY, &v) == 0 ? v : -1;
}

/* written: the device's descriptor, POLLOUT (room for a fragment: what write(2) blocks on); mapped: none, the wait
   is a timer (oss_wait's nanosleep, GETOPTR after it) */
int oss_wait_fds(struct oss_out *o, struct pollfd *p, int max)
{
	if (o->fd < 0 || o->mapped || o->stalled || max <= 0)
		return 0;
	p[0].fd = o->fd;
	p[0].events = POLLOUT;
	p[0].revents = 0;
	return 1;
}

int oss_driver_underruns(struct oss_out *o)
{
#ifdef SNDCTL_DSP_GETERROR
	audio_errinfo e;
	return o->fd >= 0 && ioctl(o->fd, SNDCTL_DSP_GETERROR, &e) == 0 ? e.play_underruns : -1;
#else
	(void)o;
	return -1;
#endif
}

void oss_describe(const struct oss_out *o, char *s, size_t n)
{
	char cut[64] = "";
	if (o->granted != o->frag)
		snprintf(cut, sizeof cut, " (whole frames of the driver's %u)", o->granted);
	snprintf(s, n, "pcm%d: %s stereo at %u Hz%s, %u fragments of %u bytes%s (%u frames: %.1f ms), %s", o->unit,
		 oss_fmt_name[o->fmt], o->rate,
		 o->native_rate && o->native_rate != o->rate ? " (the driver converts it to the device's rate)" : "",
		 o->frags, o->frag, cut, o->bytes / o->bpf, 1000.0 * (o->bytes / o->bpf) / o->rate,
		 o->mapped ? "the buffer mapped" : "written");
}

void oss_close(struct oss_out *o)
{
	if (o->buf)
		munmap(o->buf, o->bytes);
	o->buf = NULL;
	o->mapped = 0;
	if (o->fd >= 0)
		close(o->fd);
	o->fd = -1;
}

#else /* !CTIL_HAVE_OSS */

#include <stdio.h>
#include <string.h>

int oss_open(struct oss_out *o, const char *dev, unsigned fmt, unsigned rate, unsigned period, unsigned periods)
{
	(void)dev, (void)fmt, (void)rate, (void)period, (void)periods;
	memset(o, 0, sizeof *o);
	o->fd = -1;
	snprintf(o->why, sizeof o->why, "this build has no OSS (no <sys/soundcard.h>)");
	return -1;
}
int oss_set_rate(struct oss_out *o, unsigned rate) { (void)o, (void)rate; return -1; }
int oss_map(struct oss_out *o, void *at) { (void)o, (void)at; return -1; }
int oss_remap(struct oss_out *o, void *at) { (void)o, (void)at; return 0; }
int oss_start(struct oss_out *o) { (void)o; return -1; }
uint64_t oss_taken(struct oss_out *o, uint64_t committed) { (void)o; return committed; }
uint64_t oss_wait(struct oss_out *o, uint64_t want, uint64_t committed, unsigned timeout_ms)
{
	(void)o, (void)want, (void)timeout_ms;
	return committed;
}
int oss_write(struct oss_out *o, const void *p, size_t n) { (void)o, (void)p, (void)n; return -1; }
int oss_delay(struct oss_out *o) { (void)o; return -1; }
int oss_wait_fds(struct oss_out *o, struct pollfd *p, int max) { (void)o, (void)p, (void)max; return 0; }
int oss_driver_underruns(struct oss_out *o) { (void)o; return -1; }
void oss_describe(const struct oss_out *o, char *s, size_t n) { (void)o; snprintf(s, n, "no OSS"); }
void oss_close(struct oss_out *o) { (void)o; }

#endif
