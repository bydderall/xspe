;;;; vnet_err_pubrule.lisp - DEFVNET must reject an allow rule leaving local/loopback networks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test.vnet.err.pubrule
  (:use :cl :core :lib))
(in-package :test.vnet.err.pubrule)

(defvnet bad-pubrule
  (card :mac (#x02 #x58 #x53 0 0 1))
  (allow (tcp (0 0 0 0 0) any))
  (stack :net (10 0 2 0 24) :gateway 2 :lease 15 :dns nil)
  (uplink))
