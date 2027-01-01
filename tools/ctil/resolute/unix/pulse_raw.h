/* pulse_raw.h - the unix resolute's audio device on a PulseAudio server with no library (pulse_raw.c): a playback
 * stream of the native protocol over the server's socket. The calls keep pcmhost.h's contracts for a host that keeps
 * the ring.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * No kit header here: tests/audio/pcm.c builds pulse_raw.c alone.
 */
#ifndef XSPE_PULSE_RAW_H
#define XSPE_PULSE_RAW_H

#include <poll.h>
#include <stddef.h>
#include <stdint.h>

#define PAR_HEAD 20             /* a frame's descriptor: five words */
#define PAR_IN 4096             /* the longest message of the server that is read whole; a longer one is passed over */

struct pulse_raw_out {
	int fd;                 /* the server's socket; -1: closed */
	char name[96];          /* the sink asked (KIT_AUDIO_DEV), or "" the default */
	char sink[96];          /* the sink the stream went to */
	unsigned rate, channels, fmt, bpf;
	unsigned frag;          /* the ring's period, bytes */
	unsigned frags;         /* the ring's periods: the stream's buffer (its target length) in whole periods */
	unsigned bytes;         /* frag * frags */
	unsigned tlength, minreq, prebuf, maxlength; /* the server's buffer, granted (bytes) */
	int started, stalled;
	uint8_t *block;         /* a frame for the server: its descriptor, then the period begun */
	void *cur;              /* the period begun (in the block), NULL: none */
	uint64_t underruns;     /* the server's underflows */
	uint32_t version;       /* the server's protocol */
	uint32_t stream;        /* the stream's number, both its channel; ~0: none */
	uint32_t tag;           /* of the last request */
	int64_t room;           /* the bytes that the server asked for and has not been given */
	uint64_t sent;          /* the bytes given to this stream */
	/* the answer waited for: its tag (0: none), then 1 an answer, -1 an error (its code in err) */
	uint32_t await;
	int answered;
	uint32_t err;
	uint8_t answer[PAR_IN];
	unsigned answer_n;
	/* the last latency told, and when (microseconds) */
	uint32_t lat_tag;
	int lat_known, lat_playing;
	uint64_t lat_sink_us, lat_at;
	int64_t lat_read;       /* the stream's bytes that the sink had taken */
	uint8_t in[PAR_HEAD + PAR_IN];
	unsigned have;          /* the bytes of IN */
	uint64_t skip;          /* the bytes still to come of a message passed over */
	char why[160];
};

int pulse_raw_open(struct pulse_raw_out *o, const char *dev, unsigned fmt, unsigned rate, unsigned period,
		   unsigned periods);
int pulse_raw_set_rate(struct pulse_raw_out *o, unsigned rate);
void *pulse_raw_begin(struct pulse_raw_out *o, unsigned bytes);
int pulse_raw_commit(struct pulse_raw_out *o, unsigned bytes);
int pulse_raw_start(struct pulse_raw_out *o);
uint64_t pulse_raw_taken(struct pulse_raw_out *o, uint64_t committed);
uint64_t pulse_raw_wait(struct pulse_raw_out *o, uint64_t want, uint64_t committed, unsigned timeout_ms);
int pulse_raw_write(struct pulse_raw_out *o, const void *p, size_t n);
int pulse_raw_delay(struct pulse_raw_out *o);
/* the socket: readable when the server asks for more */
int pulse_raw_wait_fds(struct pulse_raw_out *o, struct pollfd *p, int max);
int pulse_raw_driver_underruns(struct pulse_raw_out *o);
void pulse_raw_describe(const struct pulse_raw_out *o, char *s, size_t n);
void pulse_raw_close(struct pulse_raw_out *o);

#endif
