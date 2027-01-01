;;;; sc7_entry.lisp - tests of T210 SC7 entry registers: FLOW_CTLR ENABLE_EXT rail powergate, PMC SET_SW_CLAMP and IO_DPD3/4.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+   #xFFFFFFFF)
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +tzram+ #x7C010000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun both-cores-gated ()
  "core 1 (ENABLE_EXT 0), then core 0 (ENABLE_EXT 1) wait in WFI without power: CE1, CE0 and C0NC are off, CRAIL is on"
  (soc-reset)
  (ccplex-reset)
  (setq *soc-ns* 0 *soc-cpu* 0)
  (w32 +tzram+ #xD503207F)                              ; wfi
  (w32 (+ +tzram+ 4) #xD503201F)                        ; nop
  (w32 (+ +tzram+ 8) #xD503207F)                        ; wfi
  ;; Power on CRAIL (0), C0NC (15), CE0 (14), CE1 (9)
  (dolist (p '(0 15 14 9)) (w32 (+ +pmc+ #x030) (logior #x100 p)))
  (w32 (+ +flow+ #x040) 1)                              ; RAM_REPAIR
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  ;; Core 1: ENABLE_EXT = 0 (POWERGATE_CPU_ONLY), WAIT_WFI_BITMAP = bit 1, ENABLE = 1
  (w32 (+ +flow+ #x018) (logior (ash 0 12) (ash 2 8) 1))
  ;; Core 0: ENABLE_EXT = 1 (POWERGATE_BOTH_CPU_NONCPU), WAIT_WFI_BITMAP = bit 0, ENABLE = 1
  (w32 (+ +flow+ #x008) (logior (ash 1 12) (ash 1 8) 1))
  ;; Release core 1 first: WFI powers off CE1 only; CRAIL, C0NC and CE0 stay on
  (w32 (+ +car+ #x454) (logior 2 (ash 2 16) (ash 1 29)))
  (ccplex-step)
  (check "core 1 CPU_OFF clears CE1 while keeping CRAIL, C0NC, CE0 on"
         (list (ldb (byte 1 9) (r32 (+ +pmc+ #x038)))
               (ldb (byte 1 14) (r32 (+ +pmc+ #x038)))
               (ldb (byte 1 15) (r32 (+ +pmc+ #x038)))
               (ldb (byte 1 0) (r32 (+ +pmc+ #x038))))
         '(0 1 1 1))
  ;; Release core 0: WFI with ENABLE_EXT=1 (last core) powers off CE0 and C0NC, keeping CRAIL on
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16)))
  (ccplex-step)
  (check "core 0 WFI with ENABLE_EXT=1 clears CE0 and C0NC while keeping CRAIL on"
         (list (ldb (byte 1 14) (r32 (+ +pmc+ #x038)))
               (ldb (byte 1 15) (r32 (+ +pmc+ #x038)))
               (ldb (byte 1 0) (r32 (+ +pmc+ #x038))))
         '(0 0 1)))

(defun sgi-5 (n)
  "SGI 5 enabled at core N's interface and sent to it"
  (setq *soc-cpu* n)
  (w32 (+ +gicd+ #x000) 1)
  (w32 (+ +gicc+ #x00) 1)
  (w32 (+ +gicc+ #x04) #xF0)
  (w32 (+ +gicd+ #x100) (ash 1 5))
  (setq *soc-cpu* 0)
  (w32 (+ +gicd+ #xF00) (logior (ash 1 (+ 16 n)) 5)))

(defun test-sc7-flow-and-pmc ()
  (both-cores-gated)
  ;; Wake core 0 with GIC SGI 5: restores CE0 and C0NC at the updated reset vector (nop -> wfi)
  (w32 (+ +sb+ #x230) (+ +tzram+ 4))
  (sgi-5 0)
  (ccplex-step)
  (check "waking core 0 from ENABLE_EXT=1 restores CE0 and C0NC"
         (list (ldb (byte 1 14) (r32 (+ +pmc+ #x038)))
               (ldb (byte 1 15) (r32 (+ +pmc+ #x038)))
               (ldb (byte 1 0) (r32 (+ +pmc+ #x038))))
         '(1 1 1))
  ;; Acknowledge SGI 5, clear INTR_FLAG, then switch core 0 to ENABLE_EXT = 2 and step into WFI
  (let ((iar (r32 (+ +gicc+ #x0C))))
    (w32 (+ +gicc+ #x10) iar))
  (w32 (+ +flow+ #x008) (logior #x8000 (ash 2 12) (ash 1 8) 1))
  (ccplex-step)
  (check "core 0 SC7 WFI with ENABLE_EXT=2 clears CE0, C0NC and CRAIL"
         (list (ldb (byte 1 14) (r32 (+ +pmc+ #x038)))
               (ldb (byte 1 15) (r32 (+ +pmc+ #x038)))
               (ldb (byte 1 0) (r32 (+ +pmc+ #x038))))
         '(0 0 0))
  ;; an interrupt that comes now wakes nobody: the rail is off, and only the warm boot gives it back
  (sgi-5 0)
  (ccplex-step)
  (check "without CRAIL a pending interrupt powers nothing on" (logand (r32 (+ +pmc+ #x038)) #xCE01) 0)
  ;; sc7fw DisableCrail: write PMC_SET_SW_CLAMP (47Ch) bit 0 -> PMC_CLAMP_STATUS (02Ch) bit 0 set
  (w32 (+ +pmc+ #x47C) 1)
  (check "PMC_SET_SW_CLAMP sets CRAIL in PMC_CLAMP_STATUS"
         (ldb (byte 1 0) (r32 (+ +pmc+ #x02C))) 1)
  ;; Remove CRAIL clamp via PMC_REMOVE_CLAMPING_CMD (034h)
  (w32 (+ +pmc+ #x034) 1)
  (check "PMC_REMOVE_CLAMPING_CMD clears CRAIL clamp"
         (ldb (byte 1 0) (r32 (+ +pmc+ #x02C))) 0)
  ;; sc7fw EnableDdrDeepPowerDown: IO_DPD3_REQ (45Ch) -> 0FFFFFFFh, IO_DPD4_REQ (464h) -> 0FFF1FFFh
  (w32 (+ +pmc+ #x460) #xFFFFFFFF)
  (w32 (+ +pmc+ #x468) #xFFFFFFFF)
  (check "IO_DPD3_STATUS and IO_DPD4_STATUS are RO and 0 at reset"
         (list (r32 (+ +pmc+ #x460)) (r32 (+ +pmc+ #x468)))
         '(0 0))
  (w32 (+ +pmc+ #x45C) (logior (ash 2 30) #x0FFFFFFF))
  (w32 (+ +pmc+ #x464) (logior (ash 2 30) #x0FFFFFFF))
  (check "IO_DPD3_REQ and IO_DPD4_REQ DPD_ON set Erista pad masks and clear code"
         (list (r32 (+ +pmc+ #x460)) (r32 (+ +pmc+ #x45C))
               (r32 (+ +pmc+ #x468)) (r32 (+ +pmc+ #x464)))
         '(#x0FFFFFFF #x0FFFFFFF #x0FFF1FFF #x0FFFFFFF))
  (w32 (+ +pmc+ #x45C) (logior (ash 1 30) #x0000000F))
  (w32 (+ +pmc+ #x464) (logior (ash 1 30) #x0000000F))
  (check "IO_DPD3_REQ and IO_DPD4_REQ DPD_OFF clear requested pads"
         (list (r32 (+ +pmc+ #x460)) (r32 (+ +pmc+ #x468)))
         '(#x0FFFFFF0 #x0FFF1FF0))
  (check "SC7 entry test has zero unmapped accesses" *soc-unmapped* 0))

(defun test-other-core-first ()
  "the cluster's part that core 0 took away comes back with core 1, whose own ENABLE_EXT is 0"
  (both-cores-gated)
  (w32 (+ +sb+ #x230) (+ +tzram+ 4))
  (sgi-5 1)
  (ccplex-step)
  (check "waking core 1 first restores CE1 and C0NC, and core 0 stays off"
         (logand (r32 (+ +pmc+ #x038)) #xCE01) #x8201))

(test-sc7-flow-and-pmc)
(test-other-core-first)
(format t "nx_sc7_entry: all passed~%")
