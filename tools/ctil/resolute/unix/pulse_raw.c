/* pulse_raw.c - the unix resolute's audio device on a PulseAudio server, with no library: a playback stream of the
 * native protocol [PA-NATIVE], which PulseAudio and PipeWire's pipewire-pulse both speak, over the server's own socket
 * (docs/audio.md, "Hosts").
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The protocol: both sides send frames, a descriptor of five big-endian words (the length, the channel, an offset of
 * two words, flags) and the bytes. On channel ~0 they are a message: tagged values, the first two a command and the
 * request's tag, which the answer repeats. On a stream's channel they are its samples. This client says that it speaks
 * version 14 (2008) and no shared memory, so a message has the fields of that version and samples go by the socket: a
 * copy into it, a period at a time.
 *
 * The server: PULSE_SERVER (unix:PATH or a path), PULSE_RUNTIME_PATH, or pulse/native in the user's runtime folder;
 * a server on the network is refused, by name. It knows us by the socket's user, or by the cookie. Then the stream, as
 * pulse.c asks for it: the sink KIT_AUDIO_DEV (looked up first: PipeWire's server plays an unknown one on the default)
 * in the ring's format, 2 channels, a target length of the ring's period x periods that is the whole latency, a minimum
 * request of a period and the default prebuffer, the target.
 *
 * The frames: the server asks for bytes (REQUEST), and what it asked for less what it was given is the stream's room. At
 * each period's start, with room for it, the mixer has the host begin it: memory of ours behind a frame's descriptor,
 * where it stores each frame (HOST-AUDIO-STORE, inline: pcmput.h); the commit sends the two with one call. The frames
 * given back are those committed less those the stream holds (the target less the room). With it full the mixer waits
 * here, on the socket: the server's next request wakes it. There is no thread: what the server said is read at each of
 * these calls.
 *
 * Built only with XSPE_AUDIO_HOST=pulse_raw (CTIL_AUDIO_PULSE_RAW).
 */
#define _XOPEN_SOURCE 700 /* clock_gettime under -std=c23 */
#define _DEFAULT_SOURCE
#if defined(__FreeBSD__)
#define __BSD_VISIBLE 1
#endif
#include "pulse_raw.h"

#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/un.h>
#include <time.h>
#include <unistd.h>

#ifndef MSG_NOSIGNAL
#define MSG_NOSIGNAL 0
#endif

/* the commands that are sent or heard */
enum {
	PAR_ERROR = 0, PAR_REPLY = 2, PAR_CREATE_PLAYBACK_STREAM = 3, PAR_DELETE_PLAYBACK_STREAM = 4, PAR_AUTH = 8,
	PAR_SET_CLIENT_NAME = 9, PAR_LOOKUP_SINK = 10, PAR_GET_PLAYBACK_LATENCY = 14, PAR_REQUEST = 61,
	PAR_UNDERFLOW = 63, PAR_PLAYBACK_STREAM_KILLED = 64, PAR_PLAYBACK_STREAM_MOVED = 78
};
#define PAR_VERSION 14u
#define PAR_COOKIE 256
#define PAR_NONE 0xFFFFFFFFu
#define PAR_TIMEOUT_MS 10000    /* a server that answers nothing for so long is none */

static const uint8_t par_format[4] = { 3, 4, 3, 0 };    /* s16le, s16be, s8 (none: s16le), u8 */
static const char *const par_fmt_name[4] = { "s16le", "s16be", "s8", "u8" };

static uint64_t par_now_us(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000u + (uint64_t)ts.tv_nsec / 1000u;
}

static const char *par_error_name(uint32_t e)
{
	static const char *const names[] = { "no error", "access denied", "unknown command", "invalid argument",
		"it exists already", "no such entity", "connection refused", "protocol error", "timeout",
		"no authentication key", "internal error", "connection terminated", "killed", "invalid server",
		"a module did not start", "bad state", "no data", "incompatible protocol version", "too large",
		"not supported" };
	return e < sizeof names / sizeof names[0] ? names[e] : "an unknown error";
}

/* the stream is lost -> -1 */
static int par_lost(struct pulse_raw_out *o, const char *what, const char *why)
{
	if (!o->stalled)
		snprintf(o->why, sizeof o->why, "%s: %s", what, why);
	o->stalled = 1;
	return -1;
}

static uint32_t par_be32(const uint8_t *p)
{
	return (uint32_t)p[0] << 24 | (uint32_t)p[1] << 16 | (uint32_t)p[2] << 8 | p[3];
}

static void par_put32(uint8_t *p, uint32_t v)
{
	p[0] = (uint8_t)(v >> 24);
	p[1] = (uint8_t)(v >> 16);
	p[2] = (uint8_t)(v >> 8);
	p[3] = (uint8_t)v;
}

/* a message being read: each value has its tag first; a value of another kind, or past the end, sets BAD */
struct par_get {
	const uint8_t *p, *end;
	int bad;
};

static const uint8_t *par_take(struct par_get *g, uint8_t tag, size_t n)
{
	const uint8_t *p = g->p;
	if (g->bad || (size_t)(g->end - p) < n + 1 || p[0] != tag) {
		g->bad = 1;
		return NULL;
	}
	g->p = p + 1 + n;
	return p + 1;
}

static uint32_t par_u32(struct par_get *g)
{
	const uint8_t *p = par_take(g, 'L', 4);
	return p ? par_be32(p) : 0;
}

static uint64_t par_u64(struct par_get *g, uint8_t tag)
{
	const uint8_t *p = par_take(g, tag, 8);
	return p ? (uint64_t)par_be32(p) << 32 | par_be32(p + 4) : 0;
}

static int par_bool(struct par_get *g)
{
	if (!g->bad && g->p < g->end && (g->p[0] == '0' || g->p[0] == '1'))
		return *g->p++ == '1';
	g->bad = 1;
	return 0;
}

static const char *par_str(struct par_get *g)
{
	const uint8_t *s = g->p, *z;
	if (!g->bad && s < g->end && s[0] == 'N') {
		g->p++;
		return "";
	}
	if (!g->bad && s < g->end && s[0] == 't' && (z = memchr(s, 0, (size_t)(g->end - s)))) {
		g->p = z + 1;
		return (const char *)s + 1;
	}
	g->bad = 1;
	return "";
}

/* a message being written, its frame's descriptor first */
struct par_msg {
	uint8_t b[1024];
	unsigned n;
};

static void par_add(struct par_msg *m, uint8_t tag, const void *p, unsigned n)
{
	m->b[m->n++] = tag;
	if (n)
		memcpy(m->b + m->n, p, n);
	m->n += n;
}

static void par_add32(struct par_msg *m, uint32_t v)
{
	uint8_t b[4];
	par_put32(b, v);
	par_add(m, 'L', b, 4);
}

static void par_add_str(struct par_msg *m, const char *s)
{
	if (s)
		par_add(m, 't', s, (unsigned)strlen(s) + 1);
	else
		par_add(m, 'N', NULL, 0);
}

static void par_add_bytes(struct par_msg *m, const void *p, unsigned n)
{
	uint8_t b[4];
	par_put32(b, n);
	par_add(m, 'x', b, 4);
	memcpy(m->b + m->n, p, n);
	m->n += n;
}

/* a list of one property and its end */
static void par_add_prop(struct par_msg *m, const char *name, const char *value)
{
	unsigned n = (unsigned)strlen(value) + 1;
	par_add(m, 'P', NULL, 0);
	par_add_str(m, name);
	par_add32(m, n);
	par_add_bytes(m, value, n);
	par_add_str(m, NULL);
}

static uint32_t par_new(struct pulse_raw_out *o, struct par_msg *m, uint32_t command)
{
	m->n = PAR_HEAD;
	par_add32(m, command);
	par_add32(m, ++o->tag);
	return o->tag;
}

/* all of it sent -> 0, or -1 (the stream lost, said). The socket takes more than a stream holds, so this does not wait
   in practice; a server that reads nothing for PAR_TIMEOUT_MS is lost */
static int par_send(struct pulse_raw_out *o, const uint8_t *p, size_t n)
{
	uint64_t end = par_now_us() + PAR_TIMEOUT_MS * 1000ull;
	while (n) {
		ssize_t r = send(o->fd, p, n, MSG_DONTWAIT | MSG_NOSIGNAL);
		if (r > 0) {
			p += r;
			n -= (size_t)r;
		} else if (r < 0 && errno == EINTR) {
			continue;
		} else if (r < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) {
			struct pollfd f = { o->fd, POLLOUT, 0 };
			uint64_t now = par_now_us();
			int pr;
			if (now >= end)
				return par_lost(o, "the server", "it reads nothing");
			pr = poll(&f, 1, (int)((end - now) / 1000u) + 1);
			if (pr == 0)
				return par_lost(o, "the server", "it reads nothing");
			if (pr < 0 && errno != EINTR)
				return par_lost(o, "the server", strerror(errno));
		} else {
			return par_lost(o, "the server", strerror(errno));
		}
	}
	return 0;
}

static int par_send_msg(struct pulse_raw_out *o, struct par_msg *m)
{
	par_put32(m->b, m->n - PAR_HEAD);
	par_put32(m->b + 4, PAR_NONE);
	memset(m->b + 8, 0, 12);
	return par_send(o, m->b, m->n);
}

static void par_latency_told(struct pulse_raw_out *o, struct par_get *g)
{
	uint64_t sink = par_u64(g, 'U');
	int playing;
	int64_t rd;
	par_u64(g, 'U');
	playing = par_bool(g);
	par_u64(g, 'T');
	par_u64(g, 'T');
	par_u64(g, 'r');
	rd = (int64_t)par_u64(g, 'r');
	if (g->bad)
		return;
	o->lat_known = 1;
	o->lat_playing = playing;
	o->lat_sink_us = sink;
	o->lat_read = rd;
	o->lat_at = par_now_us();
}

/* a message of the server */
static void par_message(struct pulse_raw_out *o, const uint8_t *p, unsigned n)
{
	struct par_get g = { p, p + n, 0 };
	uint32_t command = par_u32(&g), tag = par_u32(&g), of;
	if (g.bad)
		return;
	if (command == PAR_REPLY || command == PAR_ERROR) {
		if (tag == o->lat_tag) {
			o->lat_tag = 0;
			if (command == PAR_REPLY)
				par_latency_told(o, &g);
		} else if (o->await && tag == o->await) {
			o->await = 0;
			o->answered = command == PAR_REPLY ? 1 : -1;
			if (command == PAR_ERROR)
				o->err = par_u32(&g);
			o->answer_n = (unsigned)(g.end - g.p);
			memcpy(o->answer, g.p, o->answer_n);
		}
		return;
	}
	if (command != PAR_REQUEST && command != PAR_UNDERFLOW && command != PAR_PLAYBACK_STREAM_KILLED &&
	    command != PAR_PLAYBACK_STREAM_MOVED)
		return;
	of = par_u32(&g);
	if (g.bad || o->stream == PAR_NONE || of != o->stream)
		return;
	if (command == PAR_REQUEST) {
		uint32_t more = par_u32(&g);
		if (!g.bad)
			o->room += more;
	} else if (command == PAR_UNDERFLOW) {
		if (o->started)
			o->underruns++;
	} else if (command == PAR_PLAYBACK_STREAM_KILLED) {
		par_lost(o, "the stream", "the server ended it");
	} else {
		/* to another sink, with its own buffer (buffer attributes arrived in protocol v15) */
		const char *sink;
		uint32_t a[4], i;
		par_u32(&g);
		sink = par_str(&g);
		par_bool(&g);
		if (g.bad)
			return;
		snprintf(o->sink, sizeof o->sink, "%s", sink);
		for (i = 0; i < 4; i++)
			a[i] = par_u32(&g);
		if (!g.bad) {
			o->maxlength = a[0];
			o->tlength = a[1];
			o->prebuf = a[2];
			o->minreq = a[3];
		}
	}
}

/* what the server has said so far -> 0, or -1 (lost, said). Never waits */
static int par_hear(struct pulse_raw_out *o)
{
	while (!o->stalled) {
		ssize_t r;
		while (o->have >= PAR_HEAD) {
			uint32_t n = par_be32(o->in);
			if (n > PAR_IN) {
				o->skip = (uint64_t)PAR_HEAD + n - o->have;
				o->have = 0;
				break;
			}
			if (o->have < PAR_HEAD + n)
				break;
			if (par_be32(o->in + 4) == PAR_NONE)
				par_message(o, o->in + PAR_HEAD, n);
			o->have -= PAR_HEAD + n;
			memmove(o->in, o->in + PAR_HEAD + n, o->have);
		}
		if (o->stalled)
			break;
		r = recv(o->fd, o->in + o->have, o->skip && o->skip < sizeof o->in ? (size_t)o->skip
			 : sizeof o->in - o->have, MSG_DONTWAIT);
		if (r == 0)
			return par_lost(o, "the server", "it closed the connection");
		if (r < 0) {
			if (errno == EINTR)
				continue;
			if (errno == EAGAIN || errno == EWOULDBLOCK)
				return 0;
			return par_lost(o, "the server", strerror(errno));
		}
		if (o->skip)
			o->skip -= (uint64_t)r;
		else
			o->have += (unsigned)r;
	}
	return -1;
}

/* the request M (par_new's TAG) and its answer in G -> 0, or -1 with the reason in why: WHAT and the server's error */
static int par_ask(struct pulse_raw_out *o, struct par_msg *m, uint32_t tag, struct par_get *g, const char *what)
{
	uint64_t end = par_now_us() + PAR_TIMEOUT_MS * 1000ull;
	o->await = tag;
	o->answered = 0;
	if (par_send_msg(o, m) != 0)
		return -1;
	while (par_hear(o) == 0 && !o->answered) {
		struct pollfd f = { o->fd, POLLIN, 0 };
		uint64_t now = par_now_us();
		if (now >= end) {
			o->await = 0;
			return par_lost(o, what, "the server does not answer");
		}
		poll(&f, 1, (int)((end - now) / 1000u) + 1);
	}
	if (!o->answered)
		return -1;
	if (o->answered < 0) {
		snprintf(o->why, sizeof o->why, "%s: %s (%u)", what, par_error_name(o->err), (unsigned)o->err);
		return -1;
	}
	g->p = o->answer;
	g->end = o->answer + o->answer_n;
	g->bad = 0;
	return 0;
}

static int par_cookie_file(const char *dir, const char *name, uint8_t *c)
{
	char path[512];
	int fd, got = 0;
	if (!dir || !*dir || snprintf(path, sizeof path, "%s%s", dir, name) >= (int)sizeof path ||
	    (fd = open(path, O_RDONLY)) < 0)
		return 0;
	while (got < PAR_COOKIE) {
		ssize_t r = read(fd, c + got, (size_t)(PAR_COOKIE - got));
		if (r <= 0)
			break;
		got += (int)r;
	}
	close(fd);
	return got == PAR_COOKIE;
}

/* the user's cookie, or zeros: the server then knows us by the socket alone */
static void par_cookie(uint8_t *c)
{
	if (par_cookie_file(getenv("PULSE_COOKIE"), "", c) ||
	    par_cookie_file(getenv("XDG_CONFIG_HOME"), "/pulse/cookie", c) ||
	    par_cookie_file(getenv("HOME"), "/.config/pulse/cookie", c) ||
	    par_cookie_file(getenv("HOME"), "/.pulse-cookie", c))
		return;
	memset(c, 0, PAR_COOKIE);
}

/* the server's socket, connected -> 0, or -1 (said) */
static int par_connect(struct pulse_raw_out *o)
{
	struct sockaddr_un a;
	const char *s = getenv("PULSE_SERVER"), *dir;
	char path[sizeof a.sun_path];
	int n;
	if (s && *s) {
		/* "{the machine's id}unix:PATH", "unix:PATH", a path; the first of a list */
		if (*s == '{' && strchr(s, '}'))
			s = strchr(s, '}') + 1;
		if (!strncmp(s, "unix:", 5))
			s += 5;
		if (*s != '/') {
			snprintf(o->why, sizeof o->why, "PULSE_SERVER=%s: no socket of this machine (unix:PATH); "
				 "pulse_raw speaks to no other", s);
			return -1;
		}
		n = snprintf(path, sizeof path, "%.*s", (int)strcspn(s, " \t"), s);
	} else if ((dir = getenv("PULSE_RUNTIME_PATH")) && *dir) {
		n = snprintf(path, sizeof path, "%s/native", dir);
	} else if ((dir = getenv("XDG_RUNTIME_DIR")) && *dir) {
		n = snprintf(path, sizeof path, "%s/pulse/native", dir);
	} else {
		n = snprintf(path, sizeof path, "/run/user/%u/pulse/native", (unsigned)getuid());
	}
	if (n < 0 || n >= (int)sizeof path) {
		snprintf(o->why, sizeof o->why, "no server: its socket's path has %d bytes, more than %zu", n, sizeof path - 1);
		return -1;
	}
	memset(&a, 0, sizeof a);
	a.sun_family = AF_UNIX;
	memcpy(a.sun_path, path, (size_t)n + 1);
	o->fd = socket(AF_UNIX, SOCK_STREAM, 0);
	if (o->fd < 0 || fcntl(o->fd, F_SETFD, FD_CLOEXEC) < 0 || connect(o->fd, (struct sockaddr *)&a, sizeof a) != 0) {
		snprintf(o->why, sizeof o->why, "no server: %s: %s", path, strerror(errno));
		if (o->fd >= 0)
			close(o->fd);
		o->fd = -1;
		return -1;
	}
	return 0;
}

/* who we are -> 0, or -1 (said) */
static int par_login(struct pulse_raw_out *o)
{
	struct par_msg m;
	struct par_get g;
	uint8_t cookie[PAR_COOKIE];
	uint32_t tag;
	par_cookie(cookie);
	tag = par_new(o, &m, PAR_AUTH);
	par_add32(&m, PAR_VERSION);
	par_add_bytes(&m, cookie, PAR_COOKIE);
	if (par_ask(o, &m, tag, &g, "the login") != 0)
		return -1;
	o->version = par_u32(&g) & 0xFFFFu;
	if (g.bad || o->version < PAR_VERSION) {
		snprintf(o->why, sizeof o->why, "the server speaks version %u of the protocol, older than %u",
			 (unsigned)o->version, PAR_VERSION);
		return -1;
	}
	tag = par_new(o, &m, PAR_SET_CLIENT_NAME);
	par_add_prop(&m, "application.name", "xspe");
	return par_ask(o, &m, tag, &g, "the client's name");
}

/* the stream at RATE, PERIOD frames x PERIODS -> 0, or -1 (said) */
static int par_stream(struct pulse_raw_out *o, unsigned rate, unsigned period, unsigned periods)
{
	static const uint8_t map[3] = { 2, 1, 2 };                      /* front left, front right */
	static const uint8_t volume[9] = { 2, 0, 1, 0, 0, 0, 1, 0, 0 }; /* both as they are; not set (below) */
	struct par_msg m;
	struct par_get g;
	uint8_t spec[6];
	const uint8_t *got;
	uint8_t *block;
	uint32_t tag, missing, stream, i;
	const char *sink;
	if (o->name[0]) {
		tag = par_new(o, &m, PAR_LOOKUP_SINK);
		par_add_str(&m, o->name);
		if (par_ask(o, &m, tag, &g, "the sink") != 0)
			return -1;
	}
	spec[0] = par_format[o->fmt];
	spec[1] = 2;
	par_put32(spec + 2, rate);
	tag = par_new(o, &m, PAR_CREATE_PLAYBACK_STREAM);
	par_add(&m, 'a', spec, 6);
	par_add(&m, 'm', map, 3);
	par_add32(&m, PAR_NONE);                        /* the sink, by its name */
	par_add_str(&m, o->name[0] ? o->name : NULL);
	par_add32(&m, PAR_NONE);                        /* the longest length: the server's */
	par_add(&m, '0', NULL, 0);                      /* not held back */
	par_add32(&m, period * periods * o->bpf);
	par_add32(&m, PAR_NONE);                        /* the prebuffer: the target */
	par_add32(&m, period * o->bpf);
	par_add32(&m, 0);                               /* in step with no other stream */
	par_add(&m, 'v', volume, 9);
	for (i = 0; i < 7; i++)                         /* neither remapped nor fixed to the sink, and it may move */
		par_add(&m, '0', NULL, 0);
	par_add(&m, '0', NULL, 0);                      /* not muted */
	par_add(&m, '1', NULL, 0);                      /* the target is the whole latency */
	par_add_prop(&m, "media.name", "xspe");
	par_add(&m, '0', NULL, 0);                      /* the volume that the user left, not ours */
	par_add(&m, '0', NULL, 0);                      /* no request before its time */
	if (par_ask(o, &m, tag, &g, "the stream") != 0)
		return -1;
	stream = par_u32(&g);
	par_u32(&g);
	missing = par_u32(&g);
	o->maxlength = par_u32(&g);
	o->tlength = par_u32(&g);
	o->prebuf = par_u32(&g);
	o->minreq = par_u32(&g);
	got = par_take(&g, 'a', 6);
	par_take(&g, 'm', 3);
	par_u32(&g);
	sink = par_str(&g);
	if (g.bad || !got || par_be32(got + 2) == 0) {
		snprintf(o->why, sizeof o->why, "the stream: an answer of %u bytes that is no stream's", o->answer_n);
		return -1;
	}
	o->rate = par_be32(got + 2);
	snprintf(o->sink, sizeof o->sink, "%s", sink);
	o->stream = stream;
	o->room = missing;
	o->sent = 0;
	o->lat_known = 0;
	o->lat_tag = 0;
	o->cur = NULL;
	o->frag = period * o->bpf;
	/* the ring is the stream's buffer, whole periods of it; a period at least */
	o->frags = o->tlength / o->frag ? o->tlength / o->frag : 1;
	o->bytes = o->frag * o->frags;
	if (!(block = realloc(o->block, PAR_HEAD + o->frag))) {
		snprintf(o->why, sizeof o->why, "no memory for a period of %u bytes", o->frag);
		return -1;
	}
	o->block = block;
	return 0;
}

int pulse_raw_open(struct pulse_raw_out *o, const char *dev, unsigned fmt, unsigned rate, unsigned period,
		   unsigned periods)
{
	memset(o, 0, sizeof *o);
	o->fd = -1;
	o->stream = PAR_NONE;
	snprintf(o->name, sizeof o->name, "%s", dev ? dev : "");
	o->fmt = fmt > 3 || fmt == 2 ? 0 : fmt;
	o->bpf = o->fmt == 3 ? 2 : 4;
	o->channels = 2;
	if (par_connect(o) != 0)
		return -1;
	if (par_login(o) == 0 && par_stream(o, rate ? rate : 48000, period, periods < 2 ? 2 : periods) == 0)
		return 0;
	pulse_raw_close(o);
	return -1;
}

int pulse_raw_set_rate(struct pulse_raw_out *o, unsigned rate)
{
	unsigned period, periods;
	struct par_msg m;
	struct par_get g;
	uint32_t tag;
	if (o->fd < 0 || o->stalled || o->stream == PAR_NONE)
		return -1;
	if (rate == o->rate)
		return 0;
	period = o->frag / o->bpf;
	periods = o->tlength / o->frag;
	tag = par_new(o, &m, PAR_DELETE_PLAYBACK_STREAM);
	par_add32(&m, o->stream);
	o->stream = PAR_NONE;
	if (par_ask(o, &m, tag, &g, "the stream's end") != 0)
		return -1;
	return par_stream(o, rate, period, periods < 2 ? 2 : periods);
}

/* never blocks: the wait for room is pulse_raw_wait's */
void *pulse_raw_begin(struct pulse_raw_out *o, unsigned bytes)
{
	o->cur = NULL;
	if (o->fd < 0 || par_hear(o) != 0 || o->room < (int64_t)bytes)
		return NULL;
	if (bytes > o->frag) {
		snprintf(o->why, sizeof o->why, "%u bytes asked, more than a period of %u", bytes, o->frag);
		return NULL;
	}
	return o->cur = o->block + PAR_HEAD;
}

int pulse_raw_commit(struct pulse_raw_out *o, unsigned bytes)
{
	if (!o->cur || bytes > o->frag)
		return -1;
	o->cur = NULL;
	par_put32(o->block, bytes);
	par_put32(o->block + 4, o->stream);
	memset(o->block + 8, 0, 12);                    /* after what was given before */
	if (par_send(o, o->block, PAR_HEAD + (size_t)bytes) != 0)
		return -1;
	o->room -= bytes;
	o->sent += bytes;
	return 0;
}

int pulse_raw_start(struct pulse_raw_out *o)
{
	o->started = 1;         /* the server starts the stream itself at its prebuffer, the target */
	return 0;
}

uint64_t pulse_raw_taken(struct pulse_raw_out *o, uint64_t committed)
{
	uint64_t held;
	if (o->fd < 0 || par_hear(o) != 0)
		return committed;
	held = o->room >= (int64_t)o->tlength ? 0 : (uint64_t)((int64_t)o->tlength - o->room);
	return held > committed ? 0 : committed - held;
}

uint64_t pulse_raw_wait(struct pulse_raw_out *o, uint64_t want, uint64_t committed, unsigned timeout_ms)
{
	uint64_t at, last = 0, since = par_now_us();
	/* a sink may take nothing for a second while it lowers its latency for a new stream (pulse.c) */
	if (timeout_ms < PAR_TIMEOUT_MS)
		timeout_ms = PAR_TIMEOUT_MS;
	while ((at = pulse_raw_taken(o, committed)) < want && !o->stalled) {
		struct pollfd f = { o->fd, POLLIN, 0 };
		uint64_t now = par_now_us();
		if (!o->started)
			pulse_raw_start(o);
		if (at != last) {
			last = at;
			since = now;
		} else if ((now - since) / 1000u >= timeout_ms) {
			char why[64];
			snprintf(why, sizeof why, "it took nothing for %u ms", timeout_ms);
			par_lost(o, "the server", why);
			break;
		}
		poll(&f, 1, (int)(timeout_ms - (now - since) / 1000u) + 1);
	}
	return o->stalled ? committed : at;
}

int pulse_raw_write(struct pulse_raw_out *o, const void *p, size_t n)
{
	const uint8_t *b = p;
	while (n > 0 && !o->stalled) {
		size_t c = n < o->frag ? n : o->frag;
		void *d;
		c -= c % o->bpf;
		if (!c)
			break;
		/* blocks here: until the stream holds a target less this part */
		if (!(d = pulse_raw_begin(o, (unsigned)c))) {
			pulse_raw_wait(o, o->sent + c > o->tlength ? o->sent + c - o->tlength : 1, o->sent, 0);
			continue;
		}
		memcpy(d, b, c);
		if (pulse_raw_commit(o, (unsigned)c) != 0)
			break;
		b += c;
		n -= c;
	}
	return o->stalled ? -1 : 0;
}

int pulse_raw_delay(struct pulse_raw_out *o)
{
	uint64_t now = par_now_us(), end, us;
	int64_t held;
	if (o->fd < 0 || par_hear(o) != 0)
		return -1;
	/* asked ten times a second, the time between counted here; only the first is waited for */
	if (!o->lat_tag && (!o->lat_known || now - o->lat_at > 100000u)) {
		struct par_msg m;
		static const uint8_t when[8];
		o->lat_tag = par_new(o, &m, PAR_GET_PLAYBACK_LATENCY);
		par_add32(&m, o->stream);
		par_add(&m, 'T', when, 8);
		if (par_send_msg(o, &m) != 0)
			return -1;
	}
	end = now + PAR_TIMEOUT_MS * 1000ull;
	while (!o->lat_known && o->lat_tag && par_hear(o) == 0) {
		struct pollfd f = { o->fd, POLLIN, 0 };
		uint64_t cur;
		if (o->lat_known || !o->lat_tag)
			break;
		cur = par_now_us();
		if (cur >= end) {
			par_lost(o, "the latency", "the server does not answer");
			break;
		}
		poll(&f, 1, (int)((end - cur) / 1000u) + 1);
	}
	if (!o->lat_known || o->stalled)
		return -1;
	now = par_now_us();
	held = (int64_t)o->sent - o->lat_read;
	us = o->lat_sink_us + (held > 0 ? (uint64_t)held / o->bpf * 1000000u / o->rate : 0);
	if (o->lat_playing)
		us = us > now - o->lat_at ? us - (now - o->lat_at) : 0;
	return (int)(us * o->rate / 1000000u) * (int)o->bpf;
}

int pulse_raw_wait_fds(struct pulse_raw_out *o, struct pollfd *p, int max)
{
	if (o->fd < 0 || o->stalled || max < 1)
		return 0;
	p->fd = o->fd;
	p->events = POLLIN;
	p->revents = 0;
	return 1;
}

int pulse_raw_driver_underruns(struct pulse_raw_out *o)
{
	if (o->fd >= 0)
		par_hear(o);
	return (int)o->underruns;
}

void pulse_raw_describe(const struct pulse_raw_out *o, char *s, size_t n)
{
	snprintf(s, n, "sink %s: %s stereo at %u Hz, a target of %u bytes (%u frames: %.1f ms), requests of %u, "
		 "prebuffer %u, the ring its %u periods, each sent by the server's socket (protocol %u of its %u)",
		 o->sink, par_fmt_name[o->fmt], o->rate, o->tlength, o->tlength / o->bpf,
		 1000.0 * (double)(o->tlength / o->bpf) / o->rate, o->minreq, o->prebuf, o->frags, PAR_VERSION,
		 (unsigned)o->version);
}

void pulse_raw_close(struct pulse_raw_out *o)
{
	if (o->fd >= 0)
		close(o->fd);   /* the server ends the stream */
	free(o->block);
	o->fd = -1;
	o->block = NULL;
	o->cur = NULL;
	o->stream = PAR_NONE;
}
