;;;; vnet_err_maxfwd.lisp - DEFVNET must reject more than +STACK-MAX-FWD+ (8) static forwards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test.vnet.err.maxfwd
  (:use :cl :core :lib))
(in-package :test.vnet.err.maxfwd)

(defvnet bad-maxfwd
  (card :mac (#x02 #x58 #x53 0 0 1))
  (allow)
  (stack :net (10 0 2 0 24) :gateway 2 :lease 15 :dns nil
         :forward ((tcp 19001 8001) (tcp 19002 8002) (tcp 19003 8003) (tcp 19004 8004)
                   (tcp 19005 8005) (tcp 19006 8006) (tcp 19007 8007) (tcp 19008 8008)
                   (tcp 19009 8009)))
  (uplink))
