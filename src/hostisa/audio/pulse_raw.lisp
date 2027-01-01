;;;; pulse_raw.lisp - the playback commands of tools/ctil/resolute/unix/pulse_raw.c, a PulseAudio server's socket.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; The wait uses wait/poll.lisp's FreeBSD poll(2) deadline measurements.
;;;; The costs of the send and of the read await device calibration.

(in-package :isel)

(defhostisa audio-pulse-raw
  :row ("XSPE_AUDIO_HOST" "pulse_raw")
  :clock :monotonic
  :resources ((stream :slots 1))
  :sources ((request :kind :periodic)))

;; a period behind its frame's header
(defhostcmd audio-pulse-raw send
  :kind :issue :writes (stream)
  :gives (played :source request))

;; the server's requests, which give the stream room
(defhostcmd audio-pulse-raw recv
  :kind :poll :reads (stream) :takes played)

(defhostcmd audio-pulse-raw poll
  :kind :wait :on :kernel :fd t :takes played
  :late 1900 :p99 1190000)
