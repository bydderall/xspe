;;;; vnet_err_noallow.lisp - DEFVNET must reject an uplink without an allow node before it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test.vnet.err.noallow
  (:use :cl :core :lib))
(in-package :test.vnet.err.noallow)

(defvnet bad-noallow
  (card :mac (#x02 #x58 #x53 0 0 1))
  (stack :net (10 0 2 0 24) :gateway 2 :lease 15 :dns nil)
  (uplink))
