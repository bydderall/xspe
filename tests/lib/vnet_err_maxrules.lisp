;;;; vnet_err_maxrules.lisp - DEFVNET must reject more than +ALLOW-MAX-RULES+ (32) allow rules.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test.vnet.err.maxrules
  (:use :cl :core :lib))
(in-package :test.vnet.err.maxrules)

(defvnet bad-maxrules
  (card :mac (#x02 #x58 #x53 0 0 1))
  (allow
    (tcp (127 0 0 1 32) 1001) (tcp (127 0 0 1 32) 1002) (tcp (127 0 0 1 32) 1003) (tcp (127 0 0 1 32) 1004)
    (tcp (127 0 0 1 32) 1005) (tcp (127 0 0 1 32) 1006) (tcp (127 0 0 1 32) 1007) (tcp (127 0 0 1 32) 1008)
    (tcp (127 0 0 1 32) 1009) (tcp (127 0 0 1 32) 1010) (tcp (127 0 0 1 32) 1011) (tcp (127 0 0 1 32) 1012)
    (tcp (127 0 0 1 32) 1013) (tcp (127 0 0 1 32) 1014) (tcp (127 0 0 1 32) 1015) (tcp (127 0 0 1 32) 1016)
    (tcp (127 0 0 1 32) 1017) (tcp (127 0 0 1 32) 1018) (tcp (127 0 0 1 32) 1019) (tcp (127 0 0 1 32) 1020)
    (tcp (127 0 0 1 32) 1021) (tcp (127 0 0 1 32) 1022) (tcp (127 0 0 1 32) 1023) (tcp (127 0 0 1 32) 1024)
    (tcp (127 0 0 1 32) 1025) (tcp (127 0 0 1 32) 1026) (tcp (127 0 0 1 32) 1027) (tcp (127 0 0 1 32) 1028)
    (tcp (127 0 0 1 32) 1029) (tcp (127 0 0 1 32) 1030) (tcp (127 0 0 1 32) 1031) (tcp (127 0 0 1 32) 1032)
    (tcp (127 0 0 1 32) 1033))
  (stack :net (10 0 2 0 24) :gateway 2 :lease 15 :dns nil)
  (uplink))
