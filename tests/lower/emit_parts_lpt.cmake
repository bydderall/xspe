# SPDX-License-Identifier: GPL-3.0-or-later
# Multi-part neighbour-run LPT balanced bin-packing (--emit-parts):
#   1. Giant outlier functions (>= total_bytes / (8 * parts)) become 1-function runs
#      and spread evenly across distinct parts rather than clumping or overloading part 0.
#   2. Adjacent small non-inline neighbour helpers stay in the same contiguous run and
#      land side-by-side in the same .c translation unit (keeping intra-run helpers
#      partition-local static and keeping _shared.h compact).
#   3. Compiled multi-part output matches single-TU emission identically.
cmake_minimum_required(VERSION 3.28)
foreach(v CTIL CC RT CORE OUT)
    if(NOT DEFINED ${v})
        message(FATAL_ERROR "emit_parts_lpt.cmake: -D${v}=... is required")
    endif()
endforeach()

include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)

set(ctil_cmd "${CTIL}")
if(CTIL_OPTS)
    list(APPEND ctil_cmd "${CTIL_OPTS}")
endif()

file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")

# Build 4 heavy outlier functions (~12 KiB C each) interleaved with 4 pairs of small
# loop-containing neighbour helpers (nbr-c<k>-h0 calling nbr-c<k>-h1, ~650 B C each).
# Total ~55 KiB -> run_budget = total / (8 * 4) ~ 1.7 KiB:
#   - Each outlier (~12 KiB >> 1.7 KiB) becomes an isolated 1-function run -> 4 distinct parts.
#   - Each neighbour pair (~1.3 KiB <= 1.7 KiB) stays in one contiguous run -> same .c part,
#     and private callee nbr_c<k>_h1 stays partition-local (no extern in lpt_shared.h).
set(prog "(in-package :core)\n(defvar *big-tab* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 7))\n")
foreach(c RANGE 0 3)
    math(EXPR out_reps "84 + ${c} * 4")
    string(APPEND prog "(defun outlier-fn-${c} (x)\n  (declare (type (unsigned-byte 32) x))\n  (let ((acc x))\n    (declare (type (unsigned-byte 32) acc))\n")
    foreach(st RANGE 1 ${out_reps})
        math(EXPR sh "(${st} % 7) + 1")
        math(EXPR idx "(${c} * 37 + ${st}) % 256")
        string(APPEND prog "    (setq acc (wrap 32 (logxor (+ acc ${st} (aref *big-tab* ${idx})) (ash acc -${sh}))))\n")
    endforeach()
    string(APPEND prog "    (dotimes (k 4) (setf (aref *big-tab* (+ k ${c})) (wrap 32 (+ acc k))))\n    acc))\n")

    math(EXPR base1 "${c} * 16 + 1")
    math(EXPR base2 "${c} * 16 + 9")
    string(APPEND prog "(defun nbr-c${c}-h1 (x)\n  (declare (type (unsigned-byte 32) x))\n  (let ((acc (wrap 32 (logxor (+ x ${base1}) (ash x -3)))))\n    (declare (type (unsigned-byte 32) acc))\n    (dotimes (k 4)\n      (setq acc (wrap 32 (+ acc (aref *big-tab* (+ k ${base1}))))))\n    acc))\n")
    string(APPEND prog "(defun nbr-c${c}-h0 (x)\n  (declare (type (unsigned-byte 32) x))\n  (let ((acc (nbr-c${c}-h1 x)))\n    (declare (type (unsigned-byte 32) acc))\n    (dotimes (k 4)\n      (setq acc (wrap 32 (logxor acc (+ (aref *big-tab* (+ k ${base2})) k)))))\n    acc))\n")
endforeach()

string(APPEND prog "(define-entry main \"main\" ()\n  (let ((acc 1))\n    (declare (type (unsigned-byte 32) acc))\n")
foreach(c RANGE 0 3)
    string(APPEND prog "    (setq acc (outlier-fn-${c} acc))\n    (setq acc (nbr-c${c}-h0 acc))\n")
endforeach()
string(APPEND prog "    (host-write-udec acc)\n    (host-newline))\n  nil)\n")
file(WRITE "${OUT}/lpt.lisp" "${prog}")

execute_process(
    COMMAND ${ctil_cmd} --emit "${OUT}/lpt_p0.c" --emit-parts 4 ${ctil_cache_args}
        -R ${host_res} ${ctil_prefix} ${CORE} "${OUT}/lpt.lisp"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "--emit-parts 4 failed (rc=${rc}):\n${out}\n${err}")
endif()

file(READ "${OUT}/lpt_shared.h" sh_txt)

set(min_sz 999999999)
set(max_sz 0)
set(part_srcs)
foreach(p RANGE 0 3)
    set(pf "${OUT}/lpt_p${p}.c")
    if(NOT EXISTS "${pf}")
        message(FATAL_ERROR "missing expected part file: ${pf}")
    endif()
    list(APPEND part_srcs "${pf}")
    file(READ "${pf}" ptxt_${p})
    if(ptxt_${p} MATCHES "ctil_empty_part_")
        message(FATAL_ERROR "LPT left part ${p} empty when 13 functions exist across 4 parts")
    endif()
    file(SIZE "${pf}" psz)
    if(psz LESS min_sz)
        set(min_sz "${psz}")
    endif()
    if(psz GREATER max_sz)
        set(max_sz "${psz}")
    endif()
endforeach()

# 1. Every part should carry a balanced share (max < 3 * min)
math(EXPR three_min "${min_sz} * 3")
if(max_sz GREATER three_min)
    message(FATAL_ERROR "LPT parts unbalanced: min=${min_sz} bytes, max=${max_sz} bytes")
endif()

# 2. Giant outlier isolation: all 4 heavy outliers must land in 4 distinct parts
set(outlier_parts)
foreach(c RANGE 0 3)
    set(found_p -1)
    foreach(p RANGE 0 3)
        if(ptxt_${p} MATCHES "outlier_fn_${c}[^\n]*\n\\{")
            if(NOT found_p EQUAL -1)
                message(FATAL_ERROR "outlier_fn_${c} defined in multiple parts (${found_p} and ${p})")
            endif()
            set(found_p "${p}")
        endif()
    endforeach()
    if(found_p EQUAL -1)
        message(FATAL_ERROR "outlier_fn_${c} definition not found in any part")
    endif()
    list(APPEND outlier_parts "${found_p}")
endforeach()
list(REMOVE_DUPLICATES outlier_parts)
list(LENGTH outlier_parts n_unique_outlier_parts)
if(NOT n_unique_outlier_parts EQUAL 4)
    message(FATAL_ERROR "4 heavy outliers were not isolated into 4 distinct parts (unique=${n_unique_outlier_parts})")
endif()

# 3. Neighbour-run locality: each adjacent caller/callee pair (nbr_c<c>_h0, nbr_c<c>_h1)
#    must stay co-located in the exact same .c part, keeping private callee nbr_c<c>_h1
#    out of lpt_shared.h's extern prototype table.
foreach(c RANGE 0 3)
    set(p_h0 -1)
    set(p_h1 -1)
    foreach(p RANGE 0 3)
        if(ptxt_${p} MATCHES "nbr_c${c}_h0[^\n]*\n\\{")
            set(p_h0 "${p}")
        endif()
        if(ptxt_${p} MATCHES "nbr_c${c}_h1[^\n]*\n\\{")
            set(p_h1 "${p}")
        endif()
    endforeach()
    if(p_h0 EQUAL -1 OR p_h1 EQUAL -1 OR NOT p_h0 EQUAL p_h1)
        message(FATAL_ERROR "neighbour helpers nbr_c${c}_h0 (part ${p_h0}) and nbr_c${c}_h1 (part ${p_h1}) were split across parts")
    endif()
    if(sh_txt MATCHES "extern CTIL_PART_VIS [^\n]*nbr_c${c}_h1[^\n]*;")
        message(FATAL_ERROR "co-located private neighbour nbr_c${c}_h1 leaked an extern declaration into lpt_shared.h")
    endif()
endforeach()

# 4. Single-TU reference build vs 4-part neighbour-run LPT build must print identical output
execute_process(
    COMMAND ${ctil_cmd} --emit "${OUT}/lpt_single.c" ${ctil_cache_args}
        -R ${host_res} ${ctil_prefix} ${CORE} "${OUT}/lpt.lisp"
    OUTPUT_VARIABLE sout ERROR_VARIABLE serr RESULT_VARIABLE src_rc)
if(NOT src_rc EQUAL 0)
    message(FATAL_ERROR "single-TU emit failed (rc=${src_rc}):\n${sout}\n${serr}")
endif()

xspe_cc_build("${OUT}/lpt_parts${host_exe}"
    FLAGS -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror
          -Wno-unused-variable -Wno-unused-label -Wno-unused-parameter
          -Wno-unused-function -Wno-unused-but-set-variable
          "-I${OUT}" ${cc_prefix} ${host_inc}
    SOURCES ${part_srcs} ${host_src}
    LINK ${host_libs})
xspe_cc_build("${OUT}/lpt_one${host_exe}"
    FLAGS -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror
          -Wno-unused-variable -Wno-unused-label -Wno-unused-parameter
          -Wno-unused-function -Wno-unused-but-set-variable
          "-I${OUT}" ${cc_prefix} ${host_inc}
    SOURCES "${OUT}/lpt_single.c" ${host_src}
    LINK ${host_libs})

execute_process(COMMAND "${OUT}/lpt_parts${host_exe}" OUTPUT_VARIABLE out_parts RESULT_VARIABLE rc_p)
execute_process(COMMAND "${OUT}/lpt_one${host_exe}" OUTPUT_VARIABLE out_one RESULT_VARIABLE rc_o)
if(NOT rc_p EQUAL 0 OR NOT rc_o EQUAL 0 OR NOT "${out_parts}" STREQUAL "${out_one}")
    message(FATAL_ERROR "LPT multi-part output '${out_parts}' (rc=${rc_p}) != single-TU '${out_one}' (rc=${rc_o})")
endif()
