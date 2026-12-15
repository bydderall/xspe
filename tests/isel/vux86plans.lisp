;; isel_vux86's search (tests/isel/vux86.lisp): the plans of each group of *VU-X86-REC-GROUPS*
;; (src/isel/vux86.lisp), searched once in the fixture isel_vux86_search's workers and kept in the build's
;; search cache (PAIR-SEARCH), each group under the key the kit's plans use; the test reads them back here,
;; under the digest of the same files
(in-package :isel)
(setq *vu-x86-tilings* (vu-x86-tilings))
