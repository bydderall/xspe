;;;; dev.lisp - unit tests for Xbox 360 Xenon state, 512 MiB unified memory, kernel HLE and XEX2 checks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.x360)

(defparameter *fail* 0)
(defun chk (name got want)
  (when (/= got want)
    (setq *fail* (+ *fail* 1))
    (format t "FAIL ~A: got ~8,'0X want ~8,'0X~%" name got want)))

(defun run-dev-tests ()
  (x360-reset)
  ;; 1. Six Xenon hardware threads and per-thread KPCR (r13)
  (chk "hw-thr-default" *hw-thread* 0)
  (chk "thr0-kpcr" (wrap 32 (aref (ppu-gpr *thr0*) 13)) #x80000000)
  (chk "thr5-kpcr" (wrap 32 (aref (ppu-gpr *thr5*) 13)) #x80005000)
  (chk "thr5-tid" (x360-read32 #x80005100) 5)

  ;; 2. 512 MiB physical/virtual allocators and physical address translation
  (let ((pa (x360-phys-alloc #x4000 #x1000))
        (va (x360-virt-alloc #x8000 #x10000)))
    (chk "phys-alloc" pa #x01000000)
    (chk "phys-size" (x360-alloc-size pa) #x4000)
    (chk "phys-xlate-uncached" (x360-phys-translate #xA1234560) #x01234560)
    (chk "phys-xlate-cached" (x360-phys-translate #xC1234560) #x01234560)
    (chk "virt-alloc" va #x40000000)
    (chk "virt-size" (x360-alloc-size va) #x8000)
    (chk "phys-free" (x360-phys-free pa) 1)
    (chk "virt-free" (x360-virt-free va) 1))

  ;; 3. Exported kernel data (XboxKrnlVersion, XboxHardwareInfo)
  (let ((vaddr (krnl-export-data-addr +lib-xboxkrnl+ 342))
        (haddr (krnl-export-data-addr +lib-xboxkrnl+ 344)))
    (chk "krnl-ver-major" (x360-read16 vaddr) 2)
    (chk "krnl-ver-build" (x360-read16 (+ vaddr 4)) 17559)
    (chk "hw-num-cpus" (x360-read8 (+ haddr 4)) 6))

  ;; 4. Ordinal thunk installation and HLE dispatch (KeQueryPerformanceFrequency, TLS, DbgPrint)
  (let ((taddr (krnl-thunk-addr +lib-xboxkrnl+ 114)))
    (chk "thunk-hletrap" (ldb (byte 6 26) (x360-read32 taddr)) 1)
    (chk "thunk-blr" (x360-read32 (+ taddr 4)) #x4E800020))
  (krnl-dispatch (cur-cpu) +lib-xboxkrnl+ 114)
  (chk "perf-freq" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) +tb-hz+)

  ;; TLS alloc / set / get / free
  (krnl-dispatch (cur-cpu) +lib-xboxkrnl+ 154)
  (let ((slot (wrap 32 (aref (ppu-gpr (cur-cpu)) 3))))
    (chk "tls-slot" slot 0)
    (setf (aref (ppu-gpr (cur-cpu)) 3) slot
          (aref (ppu-gpr (cur-cpu)) 4) #x1234ABCD)
    (krnl-dispatch (cur-cpu) +lib-xboxkrnl+ 157)
    (setf (aref (ppu-gpr (cur-cpu)) 3) slot)
    (krnl-dispatch (cur-cpu) +lib-xboxkrnl+ 156)
    (chk "tls-val" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #x1234ABCD)
    (setf (aref (ppu-gpr (cur-cpu)) 3) slot)
    (krnl-dispatch (cur-cpu) +lib-xboxkrnl+ 155)
    (chk "tls-free" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1))

  ;; DbgPrint capture
  (let ((saddr #x00100000))
    (x360-write8 (+ saddr 0) 88) ; 'X'
    (x360-write8 (+ saddr 1) 51) ; '3'
    (x360-write8 (+ saddr 2) 54) ; '6'
    (x360-write8 (+ saddr 3) 48) ; '0'
    (x360-write8 (+ saddr 4) 0)
    (setf (aref (ppu-gpr (cur-cpu)) 3) saddr)
    (krnl-dispatch (cur-cpu) +lib-xboxkrnl+ 3)
    (chk "dbg-len" *dbg-len* 4)
    (chk "dbg-ch0" (aref *dbg-buf* 0) 88))

  ;; Display mode + VdSwap + XRGB8888 / RGB565 pixel scan-out
  (setf (aref (ppu-gpr (cur-cpu)) 3) 16
        (aref (ppu-gpr (cur-cpu)) 4) 8
        (aref (ppu-gpr (cur-cpu)) 5) 16
        (aref (ppu-gpr (cur-cpu)) 6) +fb-fmt-xrgb8888+)
  (krnl-dispatch (cur-cpu) +lib-xboxkrnl+ 456)
  (x360-write32 #x00200000 #xFF123456)
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x00200000)
  (krnl-dispatch (cur-cpu) +lib-xboxkrnl+ 461)
  (chk "vd-swap-cnt" *vd-swap-count* 1)
  (chk "fb-xrgb-px" (x360-pixel 0 0) #x123456)
  (setq *fb-fmt* +fb-fmt-rgb565+)
  (x360-write16 #x00200000 #xF800)
  (chk "fb-rgb565-px" (x360-pixel 0 0) #xFF0000)

  ;; XAM input state
  (setq *pad-buttons* #x1000)
  (setf (aref (ppu-gpr (cur-cpu)) 3) 0
        (aref (ppu-gpr (cur-cpu)) 4) 0
        (aref (ppu-gpr (cur-cpu)) 5) #x00100100)
  (krnl-dispatch (cur-cpu) +lib-xam+ 401)
  (chk "xam-input-ok" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
  (chk "xam-input-btn" (x360-read16 #x00100104) #x1000)

  ;; 5. XEX2 loader refuses encrypted (enc=1) and LZX-compressed (comp=2) cleanly
  (let ((b #xE8000000))
    ;; Minimal 48-byte XEX2 with 1 optional header (file format info at +32)
    (mem-write 32 (+ b 0) #x58455832)  ; "XEX2"
    (mem-write 32 (+ b 4) 1)           ; flags
    (mem-write 32 (+ b 8) 40)          ; pe_data_offset
    (mem-write 32 (+ b 12) 0)
    (mem-write 32 (+ b 16) 0)
    (mem-write 32 (+ b 20) 1)          ; header_count = 1
    (mem-write 32 (+ b 24) #x000003FF) ; XEX_HEADER_FILE_FORMAT_INFO
    (mem-write 32 (+ b 28) 32)         ; offset = 32
    (mem-write 32 (+ b 32) 8)          ; info_size = 8
    (mem-write 16 (+ b 36) 1)          ; encryption_type = 1 (AES-128-CBC)
    (mem-write 16 (+ b 38) 0)          ; compression_type = 0
    (chk "xex-refuse-enc" (if (/= (x360-load-bytes b 48) 0) 1 0) 1)
    (chk "xex-err-enc" *x360-last-error* 1)
    ;; Now unencrypted but LZX compressed (comp=2)
    (mem-write 16 (+ b 36) 0)          ; encryption_type = 0
    (mem-write 16 (+ b 38) 2)          ; compression_type = 2 (LZX)
    (chk "xex-refuse-lzx" (if (/= (x360-load-bytes b 48) 0) 1 0) 1)
    (chk "xex-err-lzx" *x360-last-error* 2))

  ;; 6. XEX2 loader reads ExecutionInfo title_id (#256) and clears it on raw loads
  (let ((b #xE8000000))
    (mem-write 32 (+ b 0) #x58455832)  ; "XEX2"
    (mem-write 32 (+ b 4) 1)           ; flags
    (mem-write 32 (+ b 8) 48)          ; pe_data_offset
    (mem-write 32 (+ b 12) 0)
    (mem-write 32 (+ b 16) 0)
    (mem-write 32 (+ b 20) 1)          ; header_count = 1
    (mem-write 32 (+ b 24) #x00040006) ; XEX_HEADER_EXECUTION_INFO
    (mem-write 32 (+ b 28) 32)         ; offset = 32
    (mem-write 32 (+ b 32) 0)          ; media_id
    (mem-write 32 (+ b 36) 0)          ; version
    (mem-write 32 (+ b 40) 0)          ; base_version
    (mem-write 32 (+ b 44) #x4D414B45) ; made-up title_id ("MAKE")
    (mem-write 32 (+ b 48) #x60000000) ; nop
    (chk "xex-load-ok" (x360-load-bytes b 52) 0)
    (chk "xex-title-id" *x360-title-id* #x4D414B45)
    (mem-write 32 (+ b 0) #x60000000)  ; raw PPC nop
    (chk "raw-load-ok" (x360-load-bytes b 4) 0)
    (chk "raw-clears-title-id" *x360-title-id* 0))

  (format t "x360_dev: ~D failures~%" *fail*))

(run-dev-tests)
