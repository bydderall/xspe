# SPDX-License-Identifier: GPL-3.0-or-later
# grvlisp.cmake: XSPE_GRV_LISP, the files that prove grv's rules and plans before ctil itself is made, in load order, with the
# rules that the build finds (XSPE_GRV_FOUND) before grv.lisp. One list for every step there: the found rules' own
# (cmake/grvfound.cmake) and the kernel planner's (tools/ctil/CMakeLists.txt). A proof reaches what it calls only when no cache has
# its answer, so a list that lacks a file fails in the first tree that starts empty, not in the author's.
set(grvlisp
    core/package core/types core/bits core/rules core/float core/fmode core/decflt core/fwide core/vec core/dag core/fflagform
    core/fnearest core/fsticky core/fcopy core/flagbits core/flagform core/modekey core/lanebits core/bytecontrol core/fpsingle core/crypto/aes
    core/crypto/crc core/undef core/refusal core/host core/native core/console core/worker core/par core/mem core/isa core/model
    core/abi core/regs core/regplace core/lock
    core/exc core/flow core/call core/analysis core/rtti core/hook core/sigmatch core/gfx/gfx core/callplan core/audio/audio
    core/audio/adpcm core/audio/audmix core/texfmt core/shade core/cost core/cost/generic core/cost/gpuderive core/passplan
    core/gfx/gpustate core/bus core/wait core/pt core/kmd isa/spirv/package isa/spirv/grammar isa/spirv/gen/kinds
    isa/spirv/gen/insts isa/spirv/gen/glsl450 isa/spirv/sem isa/spirv/int isa/spirv/flt isa/spirv/comp isa/spirv/mem
    isa/spirv/ext450 isa/spirv/math isa/spirv/env isa/spirv/glsl isa/spirv/module isa/spirv/group isa/spirv/image
    isa/spirv/device isa/spirv/coop isa/spirv/ray isa/spirv/vendor isa/spirv/avc isa/spirv/emit isa/spirv/opt isa/spirv/shade
    isa/spirv/cost/generic isa/spirv/cost isa/spirv/costk isel/package core/fmodelexact isel/egcore core/satfraig isel/satcore
    isel/fegcore isel/fusecore isel/regcore isel/holecore isel/stokecore isel/mcacore core/matchcore core/coverbatch
    isel/match isel/mca isel/placesat core/intdiv core/laneplan core/truthtable core/veccover core/unalign isel/tile
    isel/ranged isel/subadd isel/flagarith isel/fclass isel/symexec isel/guest isel/host isel/joincover isel/zeroreg isel/poly
    isel/fexact isel/fnan isel/ffnan isel/hostmode isel/fpflags core/floatprove isel/prove isel/lanes isel/permute
    isel/opmatch isel/feg isel/fuse isel/region isel/rules isel/holes isel/bytefn isel/gf2 isel/veccover isel/stoke
    isel/verify isel/port isel/egraph isel/synth isel/branchsel isel/search isel/pair isel/flagview isel/front isel/frontflow
    isel/frontmem isel/seeds isel/writeplan isel/carrysh isel/split isel/frontwide isel/glue isel/autopair isel/handles
    isel/host-gpu isel/spv
    @found
    core/grv core/grvexp core/grvpass core/grvwalk core/grvalloc core/grvenc core/grvdecl)
list(TRANSFORM grvlisp REPLACE "^[^@].*" "${PROJECT_SOURCE_DIR}/src/\\0.lisp")
string(REPLACE "@found" "${XSPE_GRV_FOUND}" XSPE_GRV_LISP "${grvlisp}")
# what finds those rules reads the same, without them, and the search
set(XSPE_GRV_FOUND_IN ${XSPE_GRV_LISP})
list(REMOVE_ITEM XSPE_GRV_FOUND_IN ${XSPE_GRV_FOUND})
list(APPEND XSPE_GRV_FOUND_IN ${PROJECT_SOURCE_DIR}/src/isel/grvrules.lisp ${PROJECT_SOURCE_DIR}/src/core/sleg.lisp
    ${PROJECT_SOURCE_DIR}/src/core/grvfind.lisp)
