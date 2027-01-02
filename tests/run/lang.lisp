;;;; lang.lisp - unit test for --language parsing, validation, and per-console mapping tables (src/run/lang.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :run)

(define-machine-options "IMAGE: test")

(defun assert-eq (label got want)
  (unless (= got want)
    (error "FAIL ~A: got ~D, want ~D" label got want)))

(defun check-lang-cli (code want)
  (setq lib::*ref-host-args* (list "--language" code "test.img")
        *opt-image* arg-none
        *opt-language* arg-none
        *opt-console-language* arg-none
        *ref-host-language* nil)
  (assert-eq (format nil "parse-args ~A" code) (parse-args) 0)
  (unless (lang-given-p)
    (error "FAIL lang-given-p ~A: expected T" code))
  (assert-eq (format nil "lang-check ~A" code) (lang-check) 0)
  (assert-eq (format nil "lang-id ~A" code) (lang-id) want))

(defun check-console-lang-cli (name want)
  (setq lib::*ref-host-args* (list "--console-language" name "test.img")
        *opt-image* arg-none
        *opt-language* arg-none
        *opt-console-language* arg-none
        *ref-host-language* nil)
  (assert-eq (format nil "parse-args --console-language ~A" name) (parse-args) 0)
  (unless (lang-explicit-p)
    (error "FAIL lang-explicit-p --console-language ~A: expected T" name))
  (assert-eq (format nil "lang-check --console-language ~A" name) (lang-check) 0)
  (assert-eq (format nil "lang-id --console-language ~A" name) (lang-id) want))

(defun check-lang-bad (code)
  (setq lib::*ref-host-args* (list "--language" code "test.img")
        *opt-image* arg-none
        *opt-language* arg-none
        *opt-console-language* arg-none
        *ref-host-language* nil)
  (assert-eq (format nil "parse-args bad ~A" code) (parse-args) 0)
  (assert-eq (format nil "lang-parse-arg bad ~A" code) (lang-parse-arg *opt-language*) -1)
  (let ((err (with-output-to-string (*standard-output*)
               (assert-eq (format nil "lang-check bad ~A" code) (lang-check) -1))))
    (unless (search "--language: unknown language code" err)
      (error "FAIL bad ~A: unexpected error ~S" code err))))

(defun check-console-lang-bad (name)
  (setq lib::*ref-host-args* (list "--console-language" name "test.img")
        *opt-image* arg-none
        *opt-language* arg-none
        *opt-console-language* arg-none
        *ref-host-language* nil)
  (assert-eq (format nil "parse-args bad --console-language ~A" name) (parse-args) 0)
  (assert-eq (format nil "lang-parse-arg bad --console-language ~A" name) (lang-parse-arg *opt-console-language*) -1)
  (let ((err (with-output-to-string (*standard-output*)
               (assert-eq (format nil "lang-check bad --console-language ~A" name) (lang-check) -1))))
    (unless (search "--console-language: unknown language" err)
      (error "FAIL bad --console-language ~A: unexpected error ~S" name err))))

(defun check-summary (label jp-p want-substr)
  (let ((out (with-output-to-string (*standard-output*)
               (say-console-language jp-p))))
    (unless (search want-substr out)
      (error "FAIL summary ~A: expected ~S in ~S" label want-substr out))))

(defun test-lang-main ()
  ;; Default when --language is omitted
  (setq lib::*ref-host-args* (list "test.img")
        *opt-image* arg-none
        *opt-language* arg-none)
  (assert-eq "default parse-args" (parse-args) 0)
  (when (lang-given-p)
    (error "FAIL default lang-given-p: expected NIL"))
  (assert-eq "default lang-check" (lang-check) 0)
  (assert-eq "default lang-id" (lang-id) +lang-en-us+)

  ;; Canonical codes, aliases, case-insensitivity, and '_' == '-'
  (dolist (pair '(("ja" 0) ("JP" 0) ("ja-JP" 0) ("ja_jp" 0) ("Japanese" 0)
                  ("en-US" 1) ("en" 1) ("EN_US" 1) ("us" 1) ("english" 1)
                  ("fr" 2) ("FR-FR" 2) ("french" 2)
                  ("de" 3) ("de_DE" 3) ("german" 3)
                  ("it" 4) ("IT" 4) ("italian" 4)
                  ("es" 5) ("es-ES" 5) ("spanish" 5)
                  ("zh-CN" 6) ("zh" 6) ("zh_cn" 6)
                  ("ko" 7) ("KR" 7) ("ko-KR" 7) ("korean" 7)
                  ("nl" 8) ("nl-NL" 8) ("dutch" 8)
                  ("pt" 9) ("pt-PT" 9) ("portuguese" 9)
                  ("ru" 10) ("ru-RU" 10) ("russian" 10)
                  ("zh-TW" 11) ("ZH_TW" 11)
                  ("en-GB" 12) ("uk" 12) ("EN_GB" 12)
                  ("fr-CA" 13) ("fr_ca" 13)
                  ("es-419" 14) ("es-MX" 14) ("es_la" 14)
                  ("zh-Hans" 15) ("ZH_HANS" 15)
                  ("zh-Hant" 16) ("zh_hant" 16)
                  ("pt-BR" 17) ("PT_BR" 17)))
    (check-lang-cli (first pair) (second pair)))

  ;; Unknown language codes are cleanly refused
  (dolist (bad '("zz" "en-XX" "klingon" "" "fr-"))
    (check-lang-bad bad))

  ;; Per-console mapping tables: spot-check key languages + out-of-range fallback to EN-US
  ;; 3DS & Wii U (0=JA, 1=EN, 2=FR, 3=DE, 4=IT, 5=ES, 6=ZH-CN, 7=KO, 8=NL, 9=PT, 10=RU, 11=ZH-TW)
  (assert-eq "ctr ja" (lang-ctr +lang-ja+) 0)
  (assert-eq "ctr en-US" (lang-ctr +lang-en-us+) 1)
  (assert-eq "ctr zh-TW" (lang-ctr +lang-zh-tw+) 11)
  (assert-eq "ctr zh-Hant" (lang-ctr +lang-zh-hant+) 11)
  (assert-eq "ctr pt-BR" (lang-ctr +lang-pt-br+) 9)
  (assert-eq "ctr oob" (lang-ctr 99) 1)
  (assert-eq "wiiu ja" (lang-wiiu +lang-ja+) 0)
  (assert-eq "wiiu ko" (lang-wiiu +lang-ko+) 7)

  ;; GameCube SRAM (0=EN, 1=DE, 2=FR, 3=ES, 4=IT, 5=NL)
  (assert-eq "gc en-US" (lang-gc +lang-en-us+) 0)
  (assert-eq "gc de" (lang-gc +lang-de+) 1)
  (assert-eq "gc fr" (lang-gc +lang-fr+) 2)
  (assert-eq "gc es" (lang-gc +lang-es+) 3)
  (assert-eq "gc it" (lang-gc +lang-it+) 4)
  (assert-eq "gc nl" (lang-gc +lang-nl+) 5)
  (assert-eq "gc ja->en" (lang-gc +lang-ja+) 0)

  ;; Wii SYSCONF IPL.LNG (0=JA, 1=EN, 2=DE, 3=FR, 4=ES, 5=IT, 6=NL, 7=ZH-CN, 8=ZH-TW, 9=KO)
  (assert-eq "wii ja" (lang-wii +lang-ja+) 0)
  (assert-eq "wii en-US" (lang-wii +lang-en-us+) 1)
  (assert-eq "wii de" (lang-wii +lang-de+) 2)
  (assert-eq "wii fr" (lang-wii +lang-fr+) 3)
  (assert-eq "wii zh-CN" (lang-wii +lang-zh-cn+) 7)
  (assert-eq "wii zh-TW" (lang-wii +lang-zh-tw+) 8)
  (assert-eq "wii ko" (lang-wii +lang-ko+) 9)

  ;; NDS firmware (0=JA, 1=EN, 2=FR, 3=DE, 4=IT, 5=ES, 6=ZH, 7=KO)
  (assert-eq "nds ja" (lang-nds +lang-ja+) 0)
  (assert-eq "nds zh-CN" (lang-nds +lang-zh-cn+) 6)
  (assert-eq "nds ko" (lang-nds +lang-ko+) 7)

  ;; PS2 1-indexed (1=JA, 2=EN, 3=FR, 4=ES, 5=DE, 6=IT, 7=NL, 8=PT)
  (assert-eq "ps2 ja" (lang-ps2 +lang-ja+) 1)
  (assert-eq "ps2 en-US" (lang-ps2 +lang-en-us+) 2)
  (assert-eq "ps2 es" (lang-ps2 +lang-es+) 4)
  (assert-eq "ps2 de" (lang-ps2 +lang-de+) 5)
  (assert-eq "ps2 pt-BR" (lang-ps2 +lang-pt-br+) 8)

  ;; PS3 & Vita (0=JA, 1=EN-US, 2=FR, 3=ES, 4=DE, 5=IT, 6=NL, 7=PT-PT, 8=RU, 9=KO, 10=ZH-T, 11=ZH-S, 17=PT-BR, 18=EN-GB)
  (assert-eq "ps3 ja" (lang-ps3 +lang-ja+) 0)
  (assert-eq "ps3 zh-CN" (lang-ps3 +lang-zh-cn+) 11)
  (assert-eq "ps3 zh-TW" (lang-ps3 +lang-zh-tw+) 10)
  (assert-eq "ps3 en-GB" (lang-ps3 +lang-en-gb+) 18)
  (assert-eq "ps3 pt-BR" (lang-ps3 +lang-pt-br+) 17)

  ;; PS4/PS5 Orbis (adds 20=ES-419, 22=FR-CA)
  (assert-eq "orbis fr-CA" (lang-orbis +lang-fr-ca+) 22)
  (assert-eq "orbis es-419" (lang-orbis +lang-es-419+) 20)
  (assert-eq "orbis pt-BR" (lang-orbis +lang-pt-br+) 17)

  ;; PSP (0=JA, 1=EN, 2=FR, 3=ES, 4=DE, 5=IT, 6=NL, 7=PT, 8=RU, 9=KO, 10=ZH-TW, 11=ZH-CN)
  (assert-eq "psp ja" (lang-psp +lang-ja+) 0)
  (assert-eq "psp zh-CN" (lang-psp +lang-zh-cn+) 11)
  (assert-eq "psp zh-TW" (lang-psp +lang-zh-tw+) 10)
  (assert-eq "psp pt-BR" (lang-psp +lang-pt-br+) 7)

  ;; Dreamcast (0=JA, 1=EN, 2=DE, 3=FR, 4=ES, 5=IT)
  (assert-eq "dc ja" (lang-dreamcast +lang-ja+) 0)
  (assert-eq "dc de" (lang-dreamcast +lang-de+) 2)
  (assert-eq "dc fr" (lang-dreamcast +lang-fr+) 3)
  (assert-eq "dc it" (lang-dreamcast +lang-it+) 5)

  ;; Xbox (1=EN, 2=JA, 3=DE, 4=FR, 5=ES, 6=IT, 7=KO, 8=ZH, 9=PT)
  (assert-eq "xbox en-US" (lang-xbox +lang-en-us+) 1)
  (assert-eq "xbox ja" (lang-xbox +lang-ja+) 2)
  (assert-eq "xbox de" (lang-xbox +lang-de+) 3)
  (assert-eq "xbox ko" (lang-xbox +lang-ko+) 7)
  (assert-eq "xbox zh-CN" (lang-xbox +lang-zh-cn+) 8)
  (assert-eq "xbox pt-BR" (lang-xbox +lang-pt-br+) 9)

  ;; --console-language with PS2-style names and additional languages
  (dolist (pair '(("japanese" 0) ("english" 1) ("french" 2) ("german" 3)
                  ("italian" 4) ("spanish" 5) ("chinese" 6) ("korean" 7)
                  ("dutch" 8) ("portuguese" 9) ("russian" 10) ("pt-BR" 17)))
    (check-console-lang-cli (first pair) (second pair)))
  (check-console-lang-bad "latin")

  ;; --console-language auto asks the host's language first, then falls back to region
  (setq lib::*ref-host-args* (list "--console-language" "auto" "test.img")
        *opt-image* arg-none *opt-language* arg-none *opt-console-language* arg-none
        *ref-host-language* "fr_FR.UTF-8")
  (assert-eq "auto parse-args" (parse-args) 0)
  (assert-eq "auto lang-check" (lang-check) 0)
  (when (lang-explicit-p) (error "FAIL auto lang-explicit-p: expected NIL"))
  (assert-eq "auto host fr_FR.UTF-8" (lang-id-with-region 1) +lang-fr+)
  (check-summary "auto host fr" 1 "run: console language french (auto: host language)")

  ;; Host locale parsing: encoding/modifier stripping, regional variants, primary subtag fallback, C/POSIX ignored
  (dolist (pair '(("ja_JP.UTF-8" 0) ("en-GB" 12) ("fr-CA" 13) ("es_MX.UTF-8" 14)
                  ("zh_TW.UTF-8" 11) ("zh-Hans-CN" 15) ("zh-Hant-TW" 16) ("pt_BR" 17)
                  ("de_AT@euro" 3) ("en-AU" 1) ("C" -1) ("POSIX" -1) ("" -1)))
    (setq *ref-host-language* (first pair))
    (assert-eq (format nil "host ~A" (first pair)) (lang-host-id) (second pair)))

  ;; Fallback to region when host locale is unset/C/POSIX
  (setq *ref-host-language* "C")
  (assert-eq "auto fallback jp disc" (lang-id-with-region 1) +lang-ja+)
  (assert-eq "auto fallback non-jp disc" (lang-id-with-region 0) +lang-en-us+)
  (check-summary "auto jp disc" 1 "run: console language japanese (auto: the disc is Japanese)")
  (check-summary "auto default" 0 "run: console language english (auto: default english)")

  ;; Explicit --console-language overrides host language and disc region
  (setq lib::*ref-host-args* (list "--console-language" "spanish" "test.img")
        *opt-image* arg-none *opt-language* arg-none *opt-console-language* arg-none
        *ref-host-language* "ja_JP.UTF-8")
  (assert-eq "explicit override parse" (parse-args) 0)
  (assert-eq "explicit override id" (lang-id-with-region 1) +lang-es+)
  (check-summary "explicit --console-language" 1 "run: console language spanish (--console-language)")

  ;; Explicit --language summary reason
  (setq lib::*ref-host-args* (list "--language" "de" "test.img")
        *opt-image* arg-none *opt-language* arg-none *opt-console-language* arg-none
        *ref-host-language* "ja_JP.UTF-8")
  (assert-eq "explicit --language parse" (parse-args) 0)
  (check-summary "explicit --language" 0 "run: console language german (--language)")

  ;; --deterministic skips host language in auto mode so runs stay reproducible across hosts
  (setq lib::*ref-host-args* (list "--console-language" "auto" "--deterministic" "test.img")
        *opt-image* arg-none *opt-language* arg-none *opt-console-language* arg-none
        *opt-deterministic* 0 *ref-host-language* "fr_FR.UTF-8")
  (assert-eq "det auto parse" (parse-args) 0)
  (assert-eq "det auto skips host (jp disc)" (lang-id-with-region 1) +lang-ja+)
  (assert-eq "det auto skips host (default)" (lang-id-with-region 0) +lang-en-us+)
  (check-summary "det auto summary" 0 "run: console language english (auto: default english)")
  (setq *opt-deterministic* 0)

  (host-write-string "ok: --language parsing and console mappings")
  (host-newline)
  nil)

(test-lang-main)
