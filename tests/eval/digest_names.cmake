# SPDX-License-Identifier: GPL-3.0-or-later
# eval_digest_names: how many names looked up in packages ctil's digests hold (tools/ctil/src/passdigest.lisp, +dig-pkg-cap+,
# +dig-pkg-undo+). A kit has more than 131,070 (the nx kit's stopped there): 200,000 are held, one more changes the digest, one
# looked up again does not, and under a mark as many go again. Past the table's end ctil stops and says the number and the limit.
# cmake -DCTIL=<ctil> -DOUT=<dir> -P digest_names.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
# a file of nothing but DEFPACKAGE: lookups in the package are inputs of what makes them
file(WRITE ${OUT}/pkg.lisp "(defpackage :noted (:use :common-lisp))\n")
set(defs "(defun look (from to) (loop for i from from below to do (find-symbol (format nil \"N~D\" i) :noted)))
(defun digest () (%input-digest \"test\"))
")
function(run rc out err text)
    file(WRITE ${OUT}/names.lisp "${defs}${text}\n")
    execute_process(COMMAND ${CTIL} --eval ${OUT}/pkg.lisp ${OUT}/names.lisp
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE r OUTPUT_STRIP_TRAILING_WHITESPACE)
    set(${rc} ${r} PARENT_SCOPE)
    set(${out} "${o}" PARENT_SCOPE)
    set(${err} "${e}" PARENT_SCOPE)
endfunction()

run(rc out err "(look 0 199999)
(let* ((a (digest)) (b (progn (look 199999 200000) (digest))) (c (progn (look 0 200000) (digest))))
  (format t \"one name more ~:[is not there~;changes it~], the same again ~:[changes it~;is nothing~]~%\" (string/= a b) (string= b c)))")
if(NOT rc EQUAL 0 OR NOT out STREQUAL "one name more changes it, the same again is nothing")
    message(FATAL_ERROR "200000 names: ctil ended with ${rc}, output '${out}', errors '${err}'")
endif()
run(rc out err "(look 0 10)
(let ((a (digest)))
  (%notes-mark) (look 5 200000) (%notes-reset)
  (format t \"after the mark ~:[another~;the same~]~%\" (string= a (digest))))")
if(NOT rc EQUAL 0 OR NOT out STREQUAL "after the mark the same")
    message(FATAL_ERROR "200000 names under a mark: ctil ended with ${rc}, output '${out}', errors '${err}'")
endif()
run(rc out err "(look 0 300000)")
if(rc EQUAL 0 OR NOT err MATCHES "pkg lookup table full \\([0-9]+, limit [0-9]+\\)")
    message(FATAL_ERROR "300000 names, more than the table holds: ctil ended with ${rc} and said '${err}', no number and limit")
endif()
message("200000 names are held, and go with their mark; of 300000: ${CMAKE_MATCH_0}")
