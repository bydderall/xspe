;;;; vnet_err_dupport.lisp - DEFNET-PORT must reject two ports bound to the same card type.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test.vnet.err.dupport
  (:use :cl :core :lib :dev :dev.net.rtl8139))
(in-package :test.vnet.err.dupport)

(declaim (type rtl8139 *nic1* *nic2*))
(defparameter *nic1* (make-rtl8139))
(defparameter *nic2* (make-rtl8139))

(defvnet dup-net
  (card :mac (#x02 #x58 #x53 0 0 1))
  (allow)
  (stack :net (10 0 2 0 24) :gateway 2 :lease 15 :dns nil)
  (uplink))

(defnet-port port-a :card rtl8139 :of *nic1* :vnet dup-net)
(defnet-port port-b :card rtl8139 :of *nic2* :vnet dup-net)
