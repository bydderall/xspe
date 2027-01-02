;;;; lang.lisp - shared --language option, canonical language IDs, and per-console mapping tables.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A single shared CLI option (--language CODE) parsed from the host's
;;;; command-line bytes via host-arg-byte (case-insensitive; '_' treated as
;;;; '-'). Canonical language IDs 0..17 follow Horizon's nn::settings::Language
;;;; order; each console maps the canonical ID through a declarative 18-entry
;;;; lookup table in its own boot/apply-options hook.

(in-package :run)

(defconstant +lang-ja+      0)
(defconstant +lang-en-us+   1)
(defconstant +lang-fr+      2)
(defconstant +lang-de+      3)
(defconstant +lang-it+      4)
(defconstant +lang-es+      5)
(defconstant +lang-zh-cn+   6)
(defconstant +lang-ko+      7)
(defconstant +lang-nl+      8)
(defconstant +lang-pt+      9)
(defconstant +lang-ru+      10)
(defconstant +lang-zh-tw+   11)
(defconstant +lang-en-gb+   12)
(defconstant +lang-fr-ca+   13)
(defconstant +lang-es-419+  14)
(defconstant +lang-zh-hans+ 15)
(defconstant +lang-zh-hant+ 16)
(defconstant +lang-pt-br+   17)
(defconstant +lang-count+   18)
(defconstant +lang-auto+    18)

(defconstant +lang-src-default+          0)
(defconstant +lang-src-console-language+ 1)
(defconstant +lang-src-language+         2)
(defconstant +lang-src-host+             3)
(defconstant +lang-src-region-jp+        4)

(declaim (type u32 *opt-language* *opt-console-language*))
(defparameter *opt-language* arg-none)
(defparameter *opt-console-language* arg-none)

(defun lang-norm-byte (b)
  "normalize an ASCII byte for case-insensitive language matching: A..Z -> a..z, '_' -> '-'"
  (declare (type s32 b))
  (cond ((and (>= b 65) (<= b 90)) (+ b 32))
        ((= b 95) 45)
        (t b)))

(defmacro arg-lang-is (i literal)
  "T when command-line argument I matches lowercase LITERAL case-insensitively ('_' == '-')"
  (let ((v (gensym "I")))
    `(let ((,v ,i))
       (and ,@(loop for c across literal for k from 0
                    collect `(= (lang-norm-byte (host-arg-byte ,v ,k)) ,(char-code c)))
            (= (host-arg-byte ,v ,(length literal)) -1)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *lang-aliases*
    '((+lang-ja+      "ja" "jp" "ja-jp" "japanese")
      (+lang-en-us+   "en-us" "en" "us" "english")
      (+lang-fr+      "fr" "fr-fr" "french")
      (+lang-de+      "de" "de-de" "german")
      (+lang-it+      "it" "it-it" "italian")
      (+lang-es+      "es" "es-es" "spanish")
      (+lang-zh-cn+   "zh-cn" "zh" "chinese")
      (+lang-ko+      "ko" "kr" "ko-kr" "korean")
      (+lang-nl+      "nl" "nl-nl" "dutch")
      (+lang-pt+      "pt" "pt-pt" "portuguese")
      (+lang-ru+      "ru" "ru-ru" "russian")
      (+lang-zh-tw+   "zh-tw" "zh-hk" "zh-mo" "traditional-chinese")
      (+lang-en-gb+   "en-gb" "uk")
      (+lang-fr-ca+   "fr-ca")
      (+lang-es-419+  "es-419" "es-mx" "es-la")
      (+lang-zh-hans+ "zh-hans" "zh-hans-cn" "zh-sg" "simplified-chinese")
      (+lang-zh-hant+ "zh-hant" "zh-hant-tw" "zh-hant-hk")
      (+lang-pt-br+   "pt-br"))
    "declarative mapping from canonical language IDs to accepted CLI code aliases"))

(defmacro define-lang-parser ()
  `(defun lang-parse-arg (i)
     "parse command-line argument I as a canonical language ID (0..17), +LANG-AUTO+ (18) for auto, or -1 if unknown"
     (declare (type u32 i))
     (cond
       ((arg-lang-is i "auto") +lang-auto+)
       ,@(loop for (id . names) in *lang-aliases*
               collect `((or ,@(loop for s in names collect `(arg-lang-is i ,s))) ,id))
       (t -1))))

(define-lang-parser)

(defun host-lang-norm-byte (k)
  "normalized ASCII byte K of the host locale tag, or -1 at end / '.' / '@'"
  (declare (type u32 k))
  (let ((b (host-language-byte k)))
    (declare (type s32 b))
    (if (or (< b 0) (= b 46) (= b 64))
        -1
        (lang-norm-byte b))))

(defmacro host-lang-is (literal)
  "T when the host locale tag matches lowercase LITERAL case-insensitively ('_' == '-', stopping at '.'/'@')"
  `(and ,@(loop for c across literal for k from 0
                collect `(= (host-lang-norm-byte ,k) ,(char-code c)))
        (= (host-lang-norm-byte ,(length literal)) -1)))

(defmacro host-lang-prefix-is (literal)
  "T when the host locale tag starts with LITERAL followed by end or '-'"
  `(and ,@(loop for c across literal for k from 0
                collect `(= (host-lang-norm-byte ,k) ,(char-code c)))
        (let ((tail (host-lang-norm-byte ,(length literal))))
          (declare (type s32 tail))
          (or (= tail -1) (= tail 45)))))

(defmacro define-host-lang-parser ()
  `(defun lang-host-id ()
     "canonical language ID 0..17 from the host's locale (HOST-LANGUAGE-BYTE), or -1 if unset or unknown"
     (cond
       ,@(loop for (id . names) in *lang-aliases*
               collect `((or ,@(loop for s in names collect `(host-lang-is ,s))) ,id))
       ((host-lang-prefix-is "ja") +lang-ja+)
       ((host-lang-prefix-is "en") +lang-en-us+)
       ((host-lang-prefix-is "fr") +lang-fr+)
       ((host-lang-prefix-is "de") +lang-de+)
       ((host-lang-prefix-is "it") +lang-it+)
       ((host-lang-prefix-is "es") +lang-es+)
       ((host-lang-prefix-is "zh") +lang-zh-cn+)
       ((host-lang-prefix-is "ko") +lang-ko+)
       ((host-lang-prefix-is "nl") +lang-nl+)
       ((host-lang-prefix-is "pt") +lang-pt+)
       ((host-lang-prefix-is "ru") +lang-ru+)
       (t -1))))

(define-host-lang-parser)

(defun lang-explicit-p ()
  "T when --console-language or --language was explicitly given with a concrete (non-auto) language"
  (or (and (/= *opt-console-language* arg-none)
           (let ((id (lang-parse-arg *opt-console-language*)))
             (declare (type s32 id))
             (and (>= id 0) (< id +lang-count+))))
      (and (/= *opt-language* arg-none)
           (let ((id (lang-parse-arg *opt-language*)))
             (declare (type s32 id))
             (and (>= id 0) (< id +lang-count+))))))

(defun lang-given-p ()
  "T when --console-language or --language was explicitly given with a concrete language"
  (lang-explicit-p))

(defun lang-check ()
  "validate --console-language and --language if given -> 0, or -1 after saying what was refused"
  (cond
    ((and (/= *opt-console-language* arg-none) (< (lang-parse-arg *opt-console-language*) 0))
     (option-error
       (host-write-string "--console-language: unknown language '")
       (say-arg *opt-console-language*)
       (host-write-string "' (expected auto, japanese, english, french, spanish, german, italian, dutch, portuguese, russian, korean, chinese, or a language code)"))
     -1)
    ((and (/= *opt-language* arg-none) (< (lang-parse-arg *opt-language*) 0))
     (option-error
       (host-write-string "--language: unknown language code '")
       (say-arg *opt-language*)
       (host-write-string "' (expected e.g. auto, ja, en-US, fr, de, it, es, zh-CN, ko, nl, pt, ru, zh-TW, en-GB, fr-CA, es-419, zh-Hans, zh-Hant, pt-BR)"))
     -1)
    (t 0)))

(defun lang-source (jp-p)
  "how the effective console language was chosen (+LANG-SRC-*+)"
  (declare (type u8 jp-p))
  (cond
    ((and (/= *opt-console-language* arg-none)
          (let ((id (lang-parse-arg *opt-console-language*)))
            (declare (type s32 id))
            (and (>= id 0) (< id +lang-count+))))
     +lang-src-console-language+)
    ((and (/= *opt-language* arg-none)
          (let ((id (lang-parse-arg *opt-language*)))
            (declare (type s32 id))
            (and (>= id 0) (< id +lang-count+))))
     +lang-src-language+)
    ((and (= *opt-deterministic* 0) (>= (lang-host-id) 0)) +lang-src-host+)
    ((/= jp-p 0) +lang-src-region-jp+)
    (t +lang-src-default+)))

(defun lang-id-with-region (jp-p)
  "canonical language ID 0..17: explicit option, else host locale, else Japanese if JP-P /= 0, else English"
  (declare (type u8 jp-p))
  (let ((c (if (/= *opt-console-language* arg-none) (lang-parse-arg *opt-console-language*) -1)))
    (declare (type s32 c))
    (if (and (>= c 0) (< c +lang-count+))
        (wrap 8 c)
        (let ((l (if (/= *opt-language* arg-none) (lang-parse-arg *opt-language*) -1)))
          (declare (type s32 l))
          (if (and (>= l 0) (< l +lang-count+))
              (wrap 8 l)
              (let ((h (if (= *opt-deterministic* 0) (lang-host-id) -1)))
                (declare (type s32 h))
                (cond ((>= h 0) (wrap 8 h))
                      ((/= jp-p 0) +lang-ja+)
                      (t +lang-en-us+))))))))

(defun lang-id ()
  "canonical language ID 0..17 from --console-language/--language, host locale, or default +LANG-EN-US+"
  (lang-id-with-region 0))

(defun say-lang-name (id)
  "write the lowercase name of canonical language ID 0..17"
  (declare (type u8 id))
  (host-write-string
    (case id
      (0 "japanese") (1 "english") (2 "french") (3 "german") (4 "italian") (5 "spanish")
      (6 "chinese") (7 "korean") (8 "dutch") (9 "portuguese") (10 "russian")
      (11 "traditional-chinese") (12 "english-gb") (13 "french-ca") (14 "spanish-419")
      (15 "simplified-chinese") (16 "traditional-chinese") (17 "portuguese-br")
      (t "english")))
  nil)

(defun say-console-language (jp-p)
  "write the summary line naming the console language and why it was chosen"
  (declare (type u8 jp-p))
  (host-write-string "run: console language ")
  (say-lang-name (lang-id-with-region jp-p))
  (case (lang-source jp-p)
    (1 (host-write-string " (--console-language)"))
    (2 (host-write-string " (--language)"))
    (3 (host-write-string " (auto: host language)"))
    (4 (host-write-string " (auto: the disc is Japanese)"))
    (t (host-write-string " (auto: default english)")))
  (host-newline)
  nil)

;;; ---- per-console declarative language mapping tables -------------------------------------------
;;; Canonical index order (0..17):
;;;   0:ja 1:en-US 2:fr 3:de 4:it 5:es 6:zh-CN 7:ko 8:nl 9:pt 10:ru 11:zh-TW
;;;   12:en-GB 13:fr-CA 14:es-419 15:zh-Hans 16:zh-Hant 17:pt-BR

(defmacro define-lang-map (fn-name var-name doc values)
  (unless (= (length values) 18)
    (error "define-lang-map ~A: expected 18 entries, got ~D" fn-name (length values)))
  `(progn
     (declaim (type (simple-array u8 (18)) ,var-name))
     (defparameter ,var-name (make-array 18 :element-type 'u8 :initial-contents ',values))
     (defun ,fn-name (id)
       ,doc
       (declare (type u8 id))
       (aref ,var-name (if (< id +lang-count+) id +lang-en-us+)))))

;; 3DS (CFG_Language) & Wii U (SCI_LANGUAGE): 0=JA 1=EN 2=FR 3=DE 4=IT 5=ES 6=ZH-CN 7=KO 8=NL 9=PT 10=RU 11=ZH-TW
(define-lang-map lang-ctr *lang-ctr-map*
  "map canonical language ID to 3DS CFG_Language (0..11)"
  (0 1 2 3 4 5 6 7 8 9 10 11 1 2 5 6 11 9))

(define-lang-map lang-wiiu *lang-wiiu-map*
  "map canonical language ID to Wii U SCI_LANGUAGE / cafe.language (0..11)"
  (0 1 2 3 4 5 6 7 8 9 10 11 1 2 5 6 11 9))

;; GameCube SRAM language byte: 0=EN 1=DE 2=FR 3=ES 4=IT 5=NL
(define-lang-map lang-gc *lang-gc-map*
  "map canonical language ID to GameCube SRAM language byte (0..5)"
  (0 0 2 1 4 3 0 0 5 0 0 0 0 2 3 0 0 0))

;; Wii SYSCONF IPL.LNG: 0=JA 1=EN 2=DE 3=FR 4=ES 5=IT 6=NL 7=ZH-CN 8=ZH-TW 9=KO
(define-lang-map lang-wii *lang-wii-map*
  "map canonical language ID to Wii SYSCONF IPL.LNG (0..9)"
  (0 1 3 2 5 4 7 9 6 1 1 8 1 3 4 7 8 1))

;; NDS firmware user settings language (0..7): 0=JA 1=EN 2=FR 3=DE 4=IT 5=ES 6=ZH 7=KO
(define-lang-map lang-nds *lang-nds-map*
  "map canonical language ID to NDS firmware language (0..7)"
  (0 1 2 3 4 5 6 7 1 1 1 6 1 2 5 6 6 1))

;; PS2 *console-language* (1-indexed; 0 is auto): 1=JA 2=EN 3=FR 4=ES 5=DE 6=IT 7=NL 8=PT
(define-lang-map lang-ps2 *lang-ps2-map*
  "map canonical language ID to PS2 *console-language* (1..8)"
  (1 2 3 5 6 4 2 2 7 8 2 2 2 3 4 2 2 8))

;; PS3 CELL_SYSUTIL_LANG_* & Vita SCE_SYSTEM_PARAM_LANG_*:
;; 0=JA 1=EN-US 2=FR 3=ES 4=DE 5=IT 6=NL 7=PT-PT 8=RU 9=KO 10=ZH-T 11=ZH-S 17=PT-BR 18=EN-GB
(define-lang-map lang-ps3 *lang-ps3-map*
  "map canonical language ID to PS3/Vita SCE_SYSTEM_PARAM_LANG_* (0..18)"
  (0 1 2 4 5 3 11 9 6 7 8 10 18 2 3 11 10 17))

;; PS4/PS5 Orbis SCE_SYSTEM_PARAM_LANG_*:
;; adds 20=ES-419/ES-MX, 22=FR-CA over PS3
(define-lang-map lang-orbis *lang-orbis-map*
  "map canonical language ID to PS4/PS5 Orbis SCE_SYSTEM_PARAM_LANG_* (0..22)"
  (0 1 2 4 5 3 11 9 6 7 8 10 18 22 20 11 10 17))

;; PSP PSP_SYSTEMPARAM_LANGUAGE_*: 0=JA 1=EN 2=FR 3=ES 4=DE 5=IT 6=NL 7=PT 8=RU 9=KO 10=ZH-TW 11=ZH-CN
(define-lang-map lang-psp *lang-psp-map*
  "map canonical language ID to PSP PSP_SYSTEMPARAM_LANGUAGE_* (0..11)"
  (0 1 2 4 5 3 11 9 6 7 8 10 1 2 3 11 10 7))

;; Dreamcast SYSCFG / metadata language: 0=JA 1=EN 2=DE 3=FR 4=ES 5=IT
(define-lang-map lang-dreamcast *lang-dreamcast-map*
  "map canonical language ID to Dreamcast language (0..5)"
  (0 1 3 2 5 4 1 1 1 1 1 1 1 3 4 1 1 1))

;; Xbox XC_LANGUAGE: 1=EN 2=JA 3=DE 4=FR 5=ES 6=IT 7=KO 8=ZH 9=PT
(define-lang-map lang-xbox *lang-xbox-map*
  "map canonical language ID to Xbox XC_LANGUAGE (1..9)"
  (2 1 4 3 6 5 8 7 1 9 1 8 1 4 5 8 8 9))
