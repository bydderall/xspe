# SPDX-License-Identifier: GPL-3.0-or-later
# btil (tools/btil/src, the bootstrap in C99) lowers ctil's engines (src/); ctil is btil's reader, primitives and plain
# lowering, ctil's own C (c/), its engines, its Lisp files (lisp/) and its resolutes, until ctil in Lisp passes the tests.
# serialize bulk ctil plan invocations under Ninja so parallel build steps never contend on CPU/GPU: here, for the
# build and for a project that is ctil alone (host/), whose steps name the pool too
set_property(GLOBAL APPEND PROPERTY JOB_POOLS isel_plan=1)
# XSPE_CTIL_GPU_BACKENDS: the back ends by which this build's ctil may open a GPU, in ctil itself (gpudisp.c), so that each
# of its runs has them: the build's steps, the tests, one by hand. ctil --gpu-backends LIST is one run's own
set(XSPE_CTIL_GPU_BACKENDS all CACHE STRING
    "the back ends ctil may open a GPU by: all, none, or a list with commas of vk,amdgpu,amdgpu_gfx9,d3dkmt_nv")
if(NOT XSPE_CTIL_GPU_BACKENDS MATCHES "^(all|none|(vk|amdgpu|amdgpu_gfx9|d3dkmt_nv)(,(vk|amdgpu|amdgpu_gfx9|d3dkmt_nv))*)$")
    message(FATAL_ERROR "XSPE_CTIL_GPU_BACKENDS=${XSPE_CTIL_GPU_BACKENDS} is none of all, none, or a list with commas of "
        "vk,amdgpu,amdgpu_gfx9,d3dkmt_nv")
endif()
# XSPE_CTIL_GPU_DEVICES: optional PCI vendor:device hex allowlist (comma-separated, up to 32 entries,
# e.g. 8086:9bc8,1002:73df); empty (default) allows all GPUs. Unlisted cards are never opened or enumerated.
set(XSPE_CTIL_GPU_DEVICES "" CACHE STRING
    "optional comma-separated PCI vendor:device hex allowlist for ctil GPUs (empty = all)")
if(NOT XSPE_CTIL_GPU_DEVICES STREQUAL "")
    string(REPEAT "[0-9a-fA-F]" 4 _pci_hex)
    if(NOT XSPE_CTIL_GPU_DEVICES MATCHES "^${_pci_hex}:${_pci_hex}(,${_pci_hex}:${_pci_hex})*$")
        message(FATAL_ERROR "XSPE_CTIL_GPU_DEVICES=${XSPE_CTIL_GPU_DEVICES} is not empty or a comma-separated list of "
            "4-hex-digit vendor:device PCI IDs (e.g. 8086:9bc8,1002:73df)")
    endif()
    string(TOLOWER "${XSPE_CTIL_GPU_DEVICES}" _xspe_gpu_dev_lower)
    string(REPLACE "," ";" _xspe_gpu_dev_list "${_xspe_gpu_dev_lower}")
    list(REMOVE_DUPLICATES _xspe_gpu_dev_list)
    list(LENGTH _xspe_gpu_dev_list _xspe_gpu_dev_n)
    if(_xspe_gpu_dev_n GREATER 32)
        message(FATAL_ERROR "XSPE_CTIL_GPU_DEVICES=${XSPE_CTIL_GPU_DEVICES} has ${_xspe_gpu_dev_n} entries; "
            "at most 32 distinct vendor:device IDs are supported")
    endif()
endif()
if(CMAKE_CROSSCOMPILING)
    # a cross build runs a ctil of the building machine (host.cmake) and makes none for the target
    include(${CMAKE_CURRENT_SOURCE_DIR}/host.cmake)
    return()
endif()
set(btil_src ${PROJECT_SOURCE_DIR}/tools/btil/src)
if(CMAKE_C_COMPILER_ID STREQUAL "XCC" AND NOT WIN32 AND NOT CMAKE_SYSTEM_NAME STREQUAL "Linux")
    # On hosts without a sliding cbcaot runtime, xcc links ctil with cbcaot's runtime at fixed 0x70000000
    # (tools/cbcaot/CMakeLists.txt), which the default count of conses (tools/btil/src/config.h) reaches: keep half
    # of it there, as xcc_ctil_aot has (tests/xcc/tests.cmake). Linux cbcaot_exe is a static PIE and Windows PE32+
    # cbcaot_exe slides above the image via its base relocation table.
    add_compile_definitions(CTIL_MAX_CONS=25165824)
endif()
# btil and ctil are three sets of C, each compiled once:
#   btil_core  what both have: the objects, the reader, the printer, the primitives, the plain lowering (tools/btil/src)
#   btil       its driver, its evaluator, and none.c, which says what it does without: the program that lowers the first
#              engines (below), and nothing else
#   ctil_objs  the rest of ctil's C (c/README.md: the passes, the caches, the workers, the GPUs)
# A program has its paths.c too, which says where the tree's Lisp files are: ctil_moved is the same ctil with those
# somewhere else, as another tree's ctil is (eval_digest, eval_runcache: a cache serves both)
set(btil_core_src)
foreach(f obj names ival reader print builtin file engfile lower)
    list(APPEND btil_core_src ${btil_src}/${f}.c)
endforeach()
set(ctil_c ${CMAKE_CURRENT_SOURCE_DIR}/c)
# the passes of the lowering (tools/btil/src/pass.h) that are C as yet
set(ctil_c_passes)
foreach(f passes passhost arrays facts floats forms hostcalls hostprims indep kern kit locks loops paged seqviews text)
    list(APPEND ctil_c_passes ${ctil_c}/${f}.c)
endforeach()
set(ctil_c_src ${ctil_c_passes})
foreach(f main mux eval natives builtin_env builtin_file builtin_gpu timing lower_cbc engine worker pool gpudisp prof digest
        pack runcache)
    list(APPEND ctil_c_src ${ctil_c}/${f}.c)
endforeach()
# ctil's C but its engines and paths.c, for who builds a ctil of their own (tests/xcc, the package for Android)
set_property(GLOBAL PROPERTY xspe_ctil_sources ${btil_core_src} ${ctil_c_src})
add_library(btil_core OBJECT ${btil_core_src})
target_compile_options(btil_core PRIVATE -Wall -Wextra -Wno-unused-parameter)
target_include_directories(btil_core PRIVATE ${ctil_c})
add_library(ctil_objs OBJECT ${ctil_c_src})
if(WIN32)
    include(${PROJECT_SOURCE_DIR}/cmake/nvrmsm.cmake)
    xspe_nvrm_qmd3_devices(${PROJECT_SOURCE_DIR} ${CMAKE_CURRENT_BINARY_DIR}/nvpci.h C)
    target_include_directories(ctil_objs PRIVATE ${CMAKE_CURRENT_BINARY_DIR})
    target_compile_definitions(ctil_objs PRIVATE CTIL_NV_PCI_TABLE=1)
endif()
target_include_directories(ctil_objs PRIVATE ${ctil_c} ${btil_src})
target_compile_options(ctil_objs PRIVATE -Wall -Wextra -Wno-unused-parameter)
set_property(SOURCE ${ctil_c}/gpudisp.c APPEND PROPERTY COMPILE_DEFINITIONS "CTIL_GPU_BACKENDS=\"${XSPE_CTIL_GPU_BACKENDS}\"")
set_property(SOURCE ${ctil_c}/gpudisp.c APPEND PROPERTY COMPILE_DEFINITIONS "CTIL_GPU_DEVICES=\"${XSPE_CTIL_GPU_DEVICES}\"")
# pool.c: the pool of the resolutes' common ctilpool.h, on POSIX threads, and on Windows' own threads
target_include_directories(ctil_objs PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}/resolute/common
    ${CMAKE_CURRENT_SOURCE_DIR}/resolute/vulkan)
if(NOT XSPE_TOOLS_CC STREQUAL "xcc" AND NOT CMAKE_C_COMPILER_ID STREQUAL "XCC")
    # ctil runs on the building system and takes its headers; not by xcc, whose C library opens no shared library. In
    # a build for Android XSPE_VULKAN_INCLUDE is the kit's, the NDK's sysroot (cmake/android.cmake), in the cache from
    # the second configure on: its libc headers refuse the building system's compiler
    set(ctil_vk XSPE_VULKAN_INCLUDE)
    if(XSPE_PLATFORM STREQUAL "android")
        set(ctil_vk XSPE_CTIL_VULKAN_INCLUDE)
    endif()
    find_path(${ctil_vk} vulkan/vulkan.h HINTS "$ENV{VULKAN_SDK}/Include")
    if(${ctil_vk} AND (NOT DEFINED CACHE{XSPE_WITH_VULKAN} OR XSPE_WITH_VULKAN))
        target_include_directories(ctil_objs PRIVATE ${${ctil_vk}})
        target_compile_definitions(ctil_objs PRIVATE CTIL_HAVE_VULKAN_H=1)
    endif()
endif()
if(UNIX)
    set(THREADS_PREFER_PTHREAD_FLAG ON)
    find_package(Threads REQUIRED)
endif()
include(${CMAKE_CURRENT_LIST_DIR}/winstack.cmake)
# ctil_program(name dir engines): the ctil that loads DIR's prelude.lisp and clsyms.lisp first, with the
# engines of the object library ENGINES
function(ctil_program name dir engines)
    add_executable(${name} $<TARGET_OBJECTS:btil_core> $<TARGET_OBJECTS:ctil_objs> $<TARGET_OBJECTS:${engines}> ${btil_src}/paths.c)
    ctil_program_options(${name} ${dir})
endfunction()
function(ctil_program_options name dir)
    target_compile_options(${name} PRIVATE -Wall -Wextra)
    target_compile_definitions(${name} PRIVATE CTIL_PRELUDE="${dir}/prelude.lisp" CTIL_CLSYMS="${dir}/clsyms.lisp" CTIL_HAVE_ID)
    target_include_directories(${name} PRIVATE ${CMAKE_CURRENT_BINARY_DIR})
    if(WIN32)
        ctil_win_stack(${name})
        if(CMAKE_C_COMPILER_ID STREQUAL "XCC")
            include("${PROJECT_SOURCE_DIR}/cmake/xcc-win.cmake")
            target_link_libraries(${name} PRIVATE ${xspe_win_tools})
        elseif(NOT MSVC)
            # --strip-debug: ctil's static arrays take nearly 2 GiB of address space, the most a PE image may
            # span, and debug sections are mapped too: with them Windows refuses ctil3 as no valid program
            target_link_options(${name} PRIVATE -Wl,--strip-debug)
        endif()
    elseif(CMAKE_C_COMPILER_ID STREQUAL "XCC")
        target_link_libraries(${name} PRIVATE m Threads::Threads)
    else()
        target_link_libraries(${name} PRIVATE m Threads::Threads ${CMAKE_DL_LIBS})
    endif()
endfunction()

# The engines (docs/ctil.md, "Engines"): ctil's own parts written in the static subset, which ctil lowers into
# itself. btil has none and lowers them into ctil2; ctil2 lowers them into ctil, the one every other step runs
# (an unoptimised ctil is molasses to run, so ctil gives itself its own optimisations). Each engine: its
# name, the C prefix of its lowered code and the Lisp files it is lowered from, in load order.
set(ctil_engines egcore satcore fegcore fusecore regcore holecore stokecore mcacore matchcore covercore plancore passcore digestcore ctilcore)
# XSPE_CTIL_GPU_CAL: a calibration of this machine's GPUs (ctil --gpu-calibrate FILE, or the target ctil_gpucal: its
# tools/ctil/gpucal.txt); the engines are lowered with GPU plans from it (below). Empty, the default: none
set(XSPE_CTIL_GPU_CAL "" CACHE FILEPATH "a calibration (ctil --gpu-calibrate) the engines' GPU plans come from; empty: none")
if(XSPE_CTIL_GPU_CAL AND XSPE_TOOLS_CC STREQUAL "xcc")
    message(FATAL_ERROR "XSPE_CTIL_GPU_CAL=${XSPE_CTIL_GPU_CAL} with XSPE_TOOLS_CC=xcc: an xcc ctil has no GPU plans")
endif()
set(ctil_engine_prefix_egcore egc)
set(ctil_engine_prefix_satcore satc)
set(ctil_engine_prefix_fegcore fegc)
set(ctil_engine_prefix_fusecore fusc)
set(ctil_engine_prefix_regcore regc)
set(ctil_engine_prefix_holecore hlc)
set(ctil_engine_prefix_stokecore stk)
set(ctil_engine_prefix_mcacore mcac)
set(ctil_engine_prefix_matchcore mtcc)
set(ctil_engine_prefix_covercore cvrc)
set(ctil_engine_prefix_plancore plnc)
set(ctil_engine_prefix_passcore pasc)
set(ctil_engine_prefix_digestcore digc)
set(ctil_engine_prefix_ctilcore ctc)
set(ctil_engine_lisp_egcore
    ${PROJECT_SOURCE_DIR}/src/core/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/types.lisp
    ${PROJECT_SOURCE_DIR}/src/core/host.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/egcore.lisp)
set(ctil_engine_lisp_satcore
    ${PROJECT_SOURCE_DIR}/src/core/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/types.lisp
    ${PROJECT_SOURCE_DIR}/src/core/host.lisp
    ${PROJECT_SOURCE_DIR}/src/core/par.lisp
    ${PROJECT_SOURCE_DIR}/src/core/satfraig.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/satcore.lisp)
set(ctil_engine_lisp_fegcore
    ${PROJECT_SOURCE_DIR}/src/core/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/types.lisp
    ${PROJECT_SOURCE_DIR}/src/core/host.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/fegcore.lisp)
set(ctil_engine_lisp_fusecore
    ${PROJECT_SOURCE_DIR}/src/core/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/types.lisp
    ${PROJECT_SOURCE_DIR}/src/core/host.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/fusecore.lisp)
set(ctil_engine_lisp_regcore
    ${PROJECT_SOURCE_DIR}/src/core/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/types.lisp
    ${PROJECT_SOURCE_DIR}/src/core/host.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/regcore.lisp)
set(ctil_engine_lisp_holecore
    ${PROJECT_SOURCE_DIR}/src/core/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/types.lisp
    ${PROJECT_SOURCE_DIR}/src/core/host.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/holecore.lisp)
set(ctil_engine_lisp_stokecore
    ${PROJECT_SOURCE_DIR}/src/core/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/types.lisp
    ${PROJECT_SOURCE_DIR}/src/core/bits.lisp
    ${PROJECT_SOURCE_DIR}/src/core/host.lisp
    ${PROJECT_SOURCE_DIR}/src/core/par.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/stokecore.lisp)
set(ctil_engine_lisp_mcacore
    ${PROJECT_SOURCE_DIR}/src/core/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/types.lisp
    ${PROJECT_SOURCE_DIR}/src/core/host.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/mcacore.lisp)
# a block has a few dozen instructions and a search prices thousands of blocks: a loop of mcacore is over before the
# pool's threads are awake, so none goes there, also where the BUILD CPU has no pool costs and the plan is the fixed rule
set(ctil_engine_opts_mcacore --independent serial)
set(ctil_engine_lisp_matchcore
    ${PROJECT_SOURCE_DIR}/src/core/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/types.lisp
    ${PROJECT_SOURCE_DIR}/src/core/host.lisp
    ${PROJECT_SOURCE_DIR}/src/core/par.lisp
    ${PROJECT_SOURCE_DIR}/src/core/matchcore.lisp)
set(ctil_engine_lisp_covercore
    ${PROJECT_SOURCE_DIR}/src/core/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/types.lisp
    ${PROJECT_SOURCE_DIR}/src/core/host.lisp
    ${PROJECT_SOURCE_DIR}/src/core/covercore.lisp)
# plancore, the plan of an independent loop (tools/ctil/c/indep.c asks it), prices with the cost model
# of the BUILD CPU, the one that runs ctil: cmake/hostcpu.cmake's XSPE_BUILD_COST_CPU (not XSPE_COST_CPU,
# the model of the kit's host, which another build can set to another CPU), the model file as it is,
# with what it needs of core, and the pool's measured costs (src/core/cost/pool.lisp); its domains are a
# passplan table (src/core/passplan.lisp)
if(XSPE_BUILD_COST_CPU STREQUAL "generic" OR NOT XSPE_BUILD_COST_CPU)
    set(ctil_plan_model ${PROJECT_SOURCE_DIR}/src/core/cost/generic.lisp)
else()
    set(ctil_plan_model ${PROJECT_SOURCE_DIR}/src/isa/x86/package.lisp
        ${PROJECT_SOURCE_DIR}/src/isa/x86/cost/${XSPE_BUILD_COST_CPU}.lisp)
endif()
cmake_host_system_information(RESULT ctil_host_threads QUERY NUMBER_OF_LOGICAL_CORES)
if(NOT ctil_host_threads GREATER 0)
    set(ctil_host_threads 1)
endif()
set(ctil_engine_sets_plancore --set plnk-host-threads=${ctil_host_threads})
set(ctil_engine_lisp_plancore
    ${PROJECT_SOURCE_DIR}/src/core/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/types.lisp
    ${PROJECT_SOURCE_DIR}/src/core/host.lisp
    ${PROJECT_SOURCE_DIR}/src/core/model.lisp
    ${PROJECT_SOURCE_DIR}/src/core/regs.lisp
    ${PROJECT_SOURCE_DIR}/src/core/regplace.lisp
    ${PROJECT_SOURCE_DIR}/src/core/cost.lisp
    ${ctil_plan_model}
    ${PROJECT_SOURCE_DIR}/src/core/cost/pool.lisp
    ${PROJECT_SOURCE_DIR}/src/core/passplan.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/package.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/plancore.lisp)
# the passes of the lowering in Lisp, which the lowering calls (tools/ctil/c/passhost.c)
set(ctil_engine_lisp_passcore
    ${PROJECT_SOURCE_DIR}/src/core/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/types.lisp
    ${PROJECT_SOURCE_DIR}/src/core/host.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/package.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/passheap.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/passpure.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/passloop.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/passvmap.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/passpromo.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/passpaged.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/passpart.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/passfloat.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/passwait.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/passseq.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/passrecog.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/passtext.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/passlock.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/passcore.lisp)
# input, form and cache digests in Lisp, which tools/ctil/c/digest.c calls
set(ctil_engine_lisp_digestcore
    ${PROJECT_SOURCE_DIR}/src/core/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/types.lisp
    ${PROJECT_SOURCE_DIR}/src/core/host.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/package.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/passdigest.lisp)
# ctil in Lisp (tools/ctil/src): its heap, its reader into it and its printer
set(ctil_engine_lisp_ctilcore
    ${PROJECT_SOURCE_DIR}/src/core/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/types.lisp
    ${PROJECT_SOURCE_DIR}/src/core/host.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/package.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/heap.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/ival.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/read.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/rdnum.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/print.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/eval.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/evprim.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/evseq.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/evfmt.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/ltype.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/lower.lisp)
# ctil's identity in the names of its caches (cmake/ctilid.cmake, docs/ctil.md "The input digest"): its evaluator C,
# the Lisp it loads first, and the containers' bounds that a flag gives. Eval engines enter through their stage-2 C
# digests (CTIL_ENGINES_ID below) so adding unused exports in package.lisp or changing lowerer-only C does not rename
# searches whose engines' C stays the same. The run cache (runcache.c) still hashes the whole binary (ctil_self_digest).
file(GLOB ctil_id_files CONFIGURE_DEPENDS ${btil_src}/*.c ${btil_src}/*.h ${btil_src}/*.def ${ctil_c}/*.c ${ctil_c}/*.h ${ctil_c}/*.inc)
list(REMOVE_ITEM ctil_id_files
    ${btil_src}/lower.c ${btil_src}/lower.h ${btil_src}/lowint.h ${btil_src}/pass.h ${btil_src}/main.c ${btil_src}/none.c
    ${ctil_c_passes} ${ctil_c}/passes.h ${ctil_c}/lower_cbc.c ${ctil_c}/runcache.c
    ${ctil_c}/gpudisp.c ${ctil_c}/gpudisp.h ${ctil_c}/gpuback.h)
list(APPEND ctil_id_files ${CMAKE_CURRENT_SOURCE_DIR}/resolute/common/ctilrt.h ${CMAKE_CURRENT_SOURCE_DIR}/resolute/common/ctilpool.h
    ${CMAKE_CURRENT_SOURCE_DIR}/lisp/prelude.lisp ${CMAKE_CURRENT_SOURCE_DIR}/lisp/clsyms.lisp)
list(REMOVE_DUPLICATES ctil_id_files)
set_property(GLOBAL PROPERTY xspe_ctil_id_files "${ctil_id_files}") # for eval_digest
string(TOUPPER "${CMAKE_BUILD_TYPE}" ctil_id_type)
string(REGEX MATCHALL "-DCTIL_[^ ;]+" ctil_id_options "${CMAKE_C_FLAGS} ${CMAKE_C_FLAGS_${ctil_id_type}}")
set(ctil_id ${CMAKE_CURRENT_BINARY_DIR}/ctilid.h)
add_custom_command(OUTPUT ${ctil_id}
    COMMAND ${CMAKE_COMMAND} "-DFILES=${ctil_id_files}" "-DOPTIONS=${ctil_id_options}" -DOUT=${ctil_id}
        -P ${PROJECT_SOURCE_DIR}/cmake/ctilid.cmake
    DEPENDS ${ctil_id_files} ${PROJECT_SOURCE_DIR}/cmake/ctilid.cmake
    COMMENT "ctil: its identity, from its sources"
    VERBATIM)
set_property(SOURCE ${btil_src}/paths.c APPEND PROPERTY OBJECT_DEPENDS ${ctil_id})
add_executable(btil $<TARGET_OBJECTS:btil_core> ${btil_src}/main.c ${btil_src}/eval.c ${btil_src}/none.c ${btil_src}/paths.c)
target_include_directories(btil PRIVATE ${ctil_c})
ctil_program_options(btil ${CMAKE_CURRENT_SOURCE_DIR}/lisp)
set(ctil_engines2_list "")
set(ctil_engines2_decl "")
foreach(engine ${ctil_engines})
    string(APPEND ctil_engines2_decl "extern const struct ctil_engine ctil_engine_${engine};\n")
    string(APPEND ctil_engines2_list "&ctil_engine_${engine}, ")
endforeach()
# the solver's identity in the names of its kept answers: its C with each loop serial, as the first stage lowers it, so
# with no plan of a loop, which the build's CPU prices
set(ctil_solver_c ${CMAKE_CURRENT_BINARY_DIR}/satcore-serial.c)
set(ctil_solver_id ${CMAKE_CURRENT_BINARY_DIR}/solverid.h)
add_custom_command(OUTPUT ${ctil_solver_id}
    COMMAND btil --emit ${ctil_solver_c} --engine satcore --prefix satc ${ctil_engine_lisp_satcore}
    COMMAND ${CMAKE_COMMAND} -DENGINE=${ctil_solver_c} -DOUT=${ctil_solver_id} -P ${PROJECT_SOURCE_DIR}/cmake/ctilid.cmake
    DEPENDS btil ${ctil_engine_lisp_satcore} ${CMAKE_CURRENT_SOURCE_DIR}/lisp/prelude.lisp
        ${CMAKE_CURRENT_SOURCE_DIR}/lisp/clsyms.lisp ${PROJECT_SOURCE_DIR}/cmake/ctilid.cmake
    COMMENT "ctil: the solver's identity, from its serial C"
    VERBATIM)
set(ctil_engines_id ${CMAKE_CURRENT_BINARY_DIR}/enginesid.h)
set(ctil_solver_line "#include \"solverid.h\"\n#include \"enginesid.h\"\nconst char ctil_solver_id[] = CTIL_SOLVER_ID;\nconst char ctil_engines_id[] = CTIL_ENGINES_ID;\n")
set_property(SOURCE ${CMAKE_CURRENT_BINARY_DIR}/engines2.c ${CMAKE_CURRENT_BINARY_DIR}/engines3.c APPEND PROPERTY
    OBJECT_DEPENDS ${ctil_solver_id} ${ctil_engines_id})
file(CONFIGURE OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/engines2.c CONTENT
    "/* Generated by tools/ctil/CMakeLists.txt: the engines of ctil's second stage. */\n#include \"engine.h\"\n\n${ctil_engines2_decl}\nconst struct ctil_engine *const ctil_engines[] = {${ctil_engines2_list}0};\n${ctil_solver_line}")
set(ctil_engines3_decl "${ctil_engines2_decl}extern const struct ctil_engine ctil_engine_kernplan;\nextern const struct ctil_engine ctil_engine_kerngfx9;\n")
set(ctil_engines3_list "${ctil_engines2_list}&ctil_engine_kernplan, &ctil_engine_kerngfx9, ")
file(CONFIGURE OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/engines3.c CONTENT
    "/* Generated by tools/ctil/CMakeLists.txt: the engines of ctil's third stage (including kernplan and kerngfx9). */\n#include \"engine.h\"\n\n${ctil_engines3_decl}\nconst struct ctil_engine *const ctil_engines[] = {${ctil_engines3_list}0};\n${ctil_solver_line}")
# CTIL_ENGINE_BUILD (engine.h): what turns an engine's C into code, for the names of answers kept past this ctil
# (%ENGINE-DIGEST): the compiler, the system, every flag, and the headers of the runtime. The tree's own folders are
# not in it, so that two trees built the same name an answer the same
set(ctil_engine_headers ${ctil_c}/engine.h ${ctil_c}/gpudisp.h ${CMAKE_CURRENT_SOURCE_DIR}/resolute/common/ctilrt.h)
get_directory_property(ctil_engine_flags COMPILE_OPTIONS)
get_directory_property(ctil_engine_defs COMPILE_DEFINITIONS)
string(TOUPPER "${CMAKE_BUILD_TYPE}" ctil_engine_config)
set(ctil_engine_build "${CMAKE_C_COMPILER_ID} ${CMAKE_C_COMPILER_VERSION} ${CMAKE_C_COMPILER_TARGET}
${CMAKE_SYSTEM_NAME} ${CMAKE_SYSTEM_PROCESSOR} ${CMAKE_SIZEOF_VOID_P} C${CMAKE_C_STANDARD} ${CMAKE_C_EXTENSIONS}
${CMAKE_C_FLAGS} ${CMAKE_C_FLAGS_${ctil_engine_config}} ${ctil_engine_flags} ${ctil_engine_defs} ${CMAKE_INTERPROCEDURAL_OPTIMIZATION}")
string(REPLACE "${PROJECT_BINARY_DIR}" "<build>" ctil_engine_build "${ctil_engine_build}")
string(REPLACE "${PROJECT_SOURCE_DIR}" "<source>" ctil_engine_build "${ctil_engine_build}")
foreach(header ${ctil_engine_headers})
    set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS ${header})
    file(SHA256 ${header} digest)
    string(APPEND ctil_engine_build "\n${digest}")
endforeach()
string(SHA256 ctil_engine_build "${ctil_engine_build}")
# ctil_stage(n lowerer table [extra...] [OPTS options... DEPS files...]): the engines' C as LOWERER lowers them (with
# OPTS, which read DEPS), the object library ctil_engines<n>. btil has no option but an engine's settings
function(ctil_stage n lowerer table)
    cmake_parse_arguments(PARSE_ARGV 3 st "" "" "OPTS;DEPS")
    set(sources ${CMAKE_CURRENT_BINARY_DIR}/${table} ${st_UNPARSED_ARGUMENTS})
    foreach(engine ${ctil_engines})
        set(c ${CMAKE_CURRENT_BINARY_DIR}/engine-${engine}-${n}.c)
        set(opts ${xspe_ctil_cache_args} --recognise ${st_OPTS} ${ctil_engine_opts_${engine}})
        if(lowerer STREQUAL "btil")
            set(opts)
        endif()
        add_custom_command(OUTPUT ${c}
            COMMAND $<TARGET_FILE:${lowerer}> --emit ${c} --engine ${engine} --prefix ${ctil_engine_prefix_${engine}}
                ${opts} ${ctil_engine_sets_${engine}} ${ctil_engine_lisp_${engine}}
            DEPENDS ${lowerer} ${ctil_engine_lisp_${engine}} ${CMAKE_CURRENT_SOURCE_DIR}/lisp/prelude.lisp
                ${CMAKE_CURRENT_SOURCE_DIR}/lisp/clsyms.lisp ${st_DEPS}
            COMMENT "ctil: engine ${engine} lowered by ${lowerer}, for stage ${n}"
            VERBATIM)
        # the lowered code's unused labels and the like, as a kit's (cmake/kit.cmake)
        set_source_files_properties(${c} PROPERTIES COMPILE_OPTIONS
            "-Wno-unused-variable;-Wno-unused-label;-Wno-unused-parameter;-Wno-unused-function;-Wno-unused-but-set-variable")
        list(APPEND sources ${c})
    endforeach()
    add_library(ctil_engines${n} OBJECT ${sources})
    target_compile_definitions(ctil_engines${n} PRIVATE "CTIL_ENGINE_BUILD=\"${ctil_engine_build}\"")
    target_include_directories(ctil_engines${n} PRIVATE ${ctil_c} ${CMAKE_CURRENT_BINARY_DIR}
        ${CMAKE_CURRENT_SOURCE_DIR}/resolute/common)
endfunction()
ctil_stage(2 btil engines2.c)
set(ctil_eval_engine_c)
foreach(engine ${ctil_engines})
    if(NOT engine MATCHES "^(plancore|passcore)$") # they change how code is lowered, not what it answers
        list(APPEND ctil_eval_engine_c ${CMAKE_CURRENT_BINARY_DIR}/engine-${engine}-2.c)
    endif()
endforeach()
add_custom_command(OUTPUT ${ctil_engines_id}
    COMMAND ${CMAKE_COMMAND} "-DENGINES=${ctil_eval_engine_c}" -DOUT=${ctil_engines_id} -P ${PROJECT_SOURCE_DIR}/cmake/ctilid.cmake
    DEPENDS ${ctil_eval_engine_c} ${PROJECT_SOURCE_DIR}/cmake/ctilid.cmake
    COMMENT "ctil: its eval engines' identity, from their stage-2 C"
    VERBATIM)
ctil_program(ctil2 ${CMAKE_CURRENT_SOURCE_DIR}/lisp ctil_engines2)

# the rules of grv's switch that the build finds: the kernel planner below, the kits and the tests load them
include(${PROJECT_SOURCE_DIR}/cmake/grvfound.cmake)

# kernplan (stage 2->3 only): ctil2 proves each compute target's core:grv plans once (cmake/grv*.lisp, cached via
# xspe_isplans_cache) and lowers tools/ctil/src/kernplan.lisp into engine-kernplan-3.c for ctil (leaving btil /
# engines0.c and ctil2 untouched).
set(kernplan_spv_plans ${CMAKE_CURRENT_BINARY_DIR}/grvspvpl.lisp)
set(kernplan_isplans_args)
if(DEFINED xspe_isplans_cache)
    list(APPEND kernplan_isplans_args ${xspe_isplans_cache})
endif()
if(DEFINED XSPE_CTIL_WORKERS)
    list(APPEND kernplan_isplans_args -DWORKERS=${XSPE_CTIL_WORKERS})
endif()
set(kernplan_rdna_rt
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/model/gfx1036.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/state.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/defrdna.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/gen/fmt-rdna2.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/formats.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/gen/rdna2.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/encode.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/gfx.lisp
    # what rdnaforms.lisp reads the forms' classes and operands from
    ${PROJECT_SOURCE_DIR}/src/lib/amdsrc.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/decode.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/sem.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/gen/sem-rdna2.lisp)
set(kernplan_rdna_plans ${CMAKE_CURRENT_BINARY_DIR}/grvrdnapl.lisp)
set(kernplan_rdna_extra
    ${kernplan_rdna_rt}
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/gen/unread-rdna2.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/cost.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/cost/amd/rdna2/navi22.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/rdnaforms.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/rdna.lisp)
set(kernplan_sm89_rt
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/model/sm89.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sass128-state.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sass128-defsm.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/gen/sm89-enc.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sm89-enc64.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sasssch.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sm89-emit.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sassseq.lisp)
set(kernplan_adreno_rt
    ${PROJECT_SOURCE_DIR}/src/isa/adreno/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/adreno/model/a610.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/adreno/defregs.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/adreno/defir3.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/adreno/gen/ir3.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/adreno/ir3.lisp
    # what ir3forms.lisp reads the forms from
    ${PROJECT_SOURCE_DIR}/src/isa/adreno/alu.lisp)
set(kernplan_adreno_plans ${CMAKE_CURRENT_BINARY_DIR}/grvadrenopl.lisp)
set(kernplan_adreno_extra
    ${kernplan_adreno_rt}
    ${PROJECT_SOURCE_DIR}/src/isa/adreno/ir3sem.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/ir3forms.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/ir3.lisp)
set(kernplan_i915_rt
    ${PROJECT_SOURCE_DIR}/src/isa/i915/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/i915/devinfo.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/i915/model/cfl.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/i915/genxml.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/i915/defeu.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/i915/gen/eu.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/i915/euenc.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/i915/eusem.lisp)
set(kernplan_i915_plans ${CMAKE_CURRENT_BINARY_DIR}/grvi915pl.lisp)
set(kernplan_i915_extra
    ${kernplan_i915_rt}
    ${PROJECT_SOURCE_DIR}/src/isel/i915.lisp)
# Use the proved SM89 tiles for both models. Only the runtime encoders and
# the probe are retargeted. Bind one ABI to d3dkmt_nv per compiler build.
set(kernplan_nv_rt ${kernplan_sm89_rt})
if(WIN32)
    set(nv_model sm89)
    if(XSPE_CTIL_GPU_DEVICES MATCHES "^10[dD][eE]:([0-9a-fA-F]+)$")
        math(EXPR nv_device "0x${CMAKE_MATCH_1}")
        xspe_nvrm_sm_for(nv_sm nv_why 4318 ${nv_device} ${PROJECT_SOURCE_DIR})
        if(nv_sm STREQUAL "86")
            set(nv_model sm86)
        endif()
    elseif(XSPE_GPU STREQUAL "d3dkmt_nv" AND XSPE_NVSASS_MODEL STREQUAL "sm86")
        set(nv_model sm86)
    endif()
    if(nv_model STREQUAL "sm86")
        set(nv_dir ${PROJECT_SOURCE_DIR}/src/isa/nvsass)
        list(TRANSFORM kernplan_nv_rt REPLACE "/model/sm89[.]lisp$" "/model/sm86.lisp")
        list(FIND kernplan_nv_rt ${nv_dir}/sm89-enc64.lisp enc)
        list(INSERT kernplan_nv_rt ${enc} ${nv_dir}/sidl.lisp ${nv_dir}/gen/sidl-sm86.lisp
            ${nv_dir}/gen/sidl-sm89.lisp ${nv_dir}/retarget.lisp)
    endif()
    # btil is available before CTIL's GPU runtime. The probe uses the same
    # encoder as the kernels it prices, without depending on CTIL's plans.
    set(nv_probe_src ${XSPE_GRV_LISP})
    list(FILTER nv_probe_src INCLUDE REGEX "/src/core/")
    list(FIND nv_probe_src ${PROJECT_SOURCE_DIR}/src/core/kmd.lisp end_core)
    math(EXPR core_count "${end_core} + 1")
    list(SUBLIST nv_probe_src 0 ${core_count} nv_probe_src)
    list(APPEND nv_probe_src ${kernplan_nv_rt} ${CMAKE_CURRENT_SOURCE_DIR}/src/nvprobe.lisp)
    set(nv_probe ${CMAKE_CURRENT_BINARY_DIR}/nvprobe.h)
    add_custom_command(OUTPUT ${nv_probe}
        COMMAND ${CMAKE_COMMAND} -DBTIL=$<TARGET_FILE:btil> "-DSOURCES=${nv_probe_src}" -DOUT=${nv_probe}
            -P ${CMAKE_CURRENT_SOURCE_DIR}/nvprobe.cmake
        DEPENDS btil ${nv_probe_src} ${CMAKE_CURRENT_SOURCE_DIR}/nvprobe.cmake
        COMMENT "ctil: ${nv_model} calibration probe" VERBATIM)
    set_property(SOURCE ${ctil_c}/gpudisp.c APPEND PROPERTY OBJECT_DEPENDS ${nv_probe})
endif()
set(kernplan_nv_plans ${CMAKE_CURRENT_BINARY_DIR}/grvnvpl.lisp)
set(kernplan_nv_extra
    ${kernplan_sm89_rt}
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sass128-int.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sass128-pred.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sass128-io.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sass128-fpu.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sass128-fp64.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sass128-fp16.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sass128-ldst.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sass128-tex.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sass128-flow.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sass128-warp.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/sass128-tensor.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/cost/sm89.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/nvsass/cost.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/sm89.lisp)
# Generate all four kernplan grv back-end plan files in a single bulk ctil2 invocation:
# exact-float targets (SPIR-V, i915) first, then switch *grv-float-model* to :unsafe for RDNA and Adreno.
set(kernplan_bulk_base ${XSPE_GRV_LISP} ${PROJECT_SOURCE_DIR}/src/isel/grvrules.lisp)
set(kernplan_bulk_manifest ${CMAKE_CURRENT_BINARY_DIR}/kernplan-plans.bulk)
set(_kp_m "")
string(APPEND _kp_m "OUT|${kernplan_spv_plans}\n")
string(APPEND _kp_m "LOAD|${PROJECT_SOURCE_DIR}/src/isel/grvspv.lisp\n")
string(APPEND _kp_m "SCRIPT|${PROJECT_SOURCE_DIR}/cmake/grvspv.lisp\n")
string(APPEND _kp_m "END\n")
string(APPEND _kp_m "OUT|${kernplan_i915_plans}\n")
foreach(_f IN LISTS kernplan_i915_extra)
    string(APPEND _kp_m "LOAD|${_f}\n")
endforeach()
string(APPEND _kp_m "SCRIPT|${PROJECT_SOURCE_DIR}/cmake/grvi915.lisp\n")
string(APPEND _kp_m "END\n")
string(APPEND _kp_m "OUT|${kernplan_nv_plans}\n")
foreach(_f IN LISTS kernplan_nv_extra)
    string(APPEND _kp_m "LOAD|${_f}\n")
endforeach()
string(APPEND _kp_m "SCRIPT|${PROJECT_SOURCE_DIR}/cmake/grvnv.lisp\n")
string(APPEND _kp_m "END\n")
string(APPEND _kp_m "OUT|${kernplan_rdna_plans}\n")
string(APPEND _kp_m "RELOAD|${PROJECT_SOURCE_DIR}/src/core/fmodelunsafe.lisp\n")
foreach(_f IN LISTS kernplan_rdna_extra)
    string(APPEND _kp_m "LOAD|${_f}\n")
endforeach()
string(APPEND _kp_m "SCRIPT|${PROJECT_SOURCE_DIR}/cmake/grvrdna.lisp\n")
string(APPEND _kp_m "END\n")
string(APPEND _kp_m "OUT|${kernplan_adreno_plans}\n")
foreach(_f IN LISTS kernplan_adreno_extra)
    string(APPEND _kp_m "LOAD|${_f}\n")
endforeach()
string(APPEND _kp_m "SCRIPT|${PROJECT_SOURCE_DIR}/cmake/grvadreno.lisp\n")
string(APPEND _kp_m "END\n")
set(_kp_prev "")
if(EXISTS "${kernplan_bulk_manifest}")
    file(READ "${kernplan_bulk_manifest}" _kp_prev)
endif()
if(NOT _kp_prev STREQUAL "${_kp_m}")
    file(WRITE "${kernplan_bulk_manifest}" "${_kp_m}")
endif()
add_custom_command(
    OUTPUT ${kernplan_spv_plans} ${kernplan_i915_plans} ${kernplan_nv_plans} ${kernplan_rdna_plans} ${kernplan_adreno_plans}
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil2> "-DBASE=${kernplan_bulk_base}"
        -DBULK=${kernplan_bulk_manifest} ${kernplan_isplans_args}
        -P ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
    DEPENDS ctil2 ${kernplan_bulk_base}
        ${PROJECT_SOURCE_DIR}/src/isel/grvspv.lisp
        ${kernplan_i915_extra} ${kernplan_nv_extra} ${kernplan_rdna_extra} ${kernplan_adreno_extra}
        ${PROJECT_SOURCE_DIR}/src/core/fmodelunsafe.lisp
        ${PROJECT_SOURCE_DIR}/cmake/grvspv.lisp ${PROJECT_SOURCE_DIR}/cmake/grvi915.lisp
        ${PROJECT_SOURCE_DIR}/cmake/grvnv.lisp
        ${PROJECT_SOURCE_DIR}/cmake/grvrdna.lisp ${PROJECT_SOURCE_DIR}/cmake/grvadreno.lisp
        ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake ${CMAKE_CURRENT_SOURCE_DIR}/lisp/prelude.lisp
        ${kernplan_bulk_manifest}
    COMMENT "ctil: grv plans for kernplan (spv, i915, rdna, adreno; bulk ctil2)"
    JOB_POOL isel_plan
    VERBATIM)
set(ctil_engine_lisp_kernplan
    ${XSPE_GRV_LISP}
    ${PROJECT_SOURCE_DIR}/src/isel/grvspv.lisp
    ${kernplan_spv_plans}
    ${kernplan_rdna_rt}
    ${PROJECT_SOURCE_DIR}/src/isel/rdnaforms.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/grvrdna.lisp
    ${kernplan_rdna_plans}
    ${kernplan_nv_rt}
    ${PROJECT_SOURCE_DIR}/src/isel/grvnv.lisp
    ${kernplan_nv_plans}
    ${kernplan_adreno_rt}
    ${PROJECT_SOURCE_DIR}/src/isel/ir3forms.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/grvadreno.lisp
    ${kernplan_adreno_plans}
    ${kernplan_i915_rt}
    ${PROJECT_SOURCE_DIR}/src/isel/grvi915.lisp
    ${kernplan_i915_plans}
    ${CMAKE_CURRENT_SOURCE_DIR}/src/kernbase.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/kernplan.lisp)
include(${PROJECT_SOURCE_DIR}/cmake/rsp.cmake)
set(kernplan_rsp ${CMAKE_CURRENT_BINARY_DIR}/kernplan.rsp)
xspe_write_rsp(${kernplan_rsp} ${ctil_engine_lisp_kernplan})
set(kernplan_c ${CMAKE_CURRENT_BINARY_DIR}/engine-kernplan-3.c)
add_custom_command(OUTPUT ${kernplan_c}
    COMMAND $<TARGET_FILE:ctil2> --emit ${kernplan_c} ${xspe_ctil_cache_args} --engine kernplan --prefix krnp @${kernplan_rsp}
    DEPENDS ctil2 ${kernplan_rsp} ${ctil_engine_lisp_kernplan}
        ${CMAKE_CURRENT_SOURCE_DIR}/lisp/prelude.lisp ${CMAKE_CURRENT_SOURCE_DIR}/lisp/clsyms.lisp
    COMMENT "ctil: engine kernplan lowered by ctil2, for stage 3"
    VERBATIM)
set_source_files_properties(${kernplan_c} PROPERTIES COMPILE_OPTIONS
    "-Wno-unused-variable;-Wno-unused-label;-Wno-unused-parameter;-Wno-unused-function;-Wno-unused-but-set-variable")

# kerngfx9 (stage 2->3 only): shares kernbase.lisp and ${kernplan_rdna_plans} with kernplan, compiled under
# src/isa/rdna/model/gfx90c.lisp (wave64) with prefix krng9 to avoid C symbol collision with kernplan.
set(kernplan_gfx9_rt
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/model/gfx90c.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/state.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/defrdna.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/gen/fmt-gfx9.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/formats.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/gen/gfx9.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/encode.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/gfx.lisp
    ${PROJECT_SOURCE_DIR}/src/lib/amdsrc.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/decode.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/sem.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rdna/gen/sem-gfx9.lisp)
set(ctil_engine_lisp_kerngfx9
    ${XSPE_GRV_LISP}
    ${kernplan_gfx9_rt}
    ${PROJECT_SOURCE_DIR}/src/isel/rdnaforms.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/grvrdna.lisp
    ${kernplan_rdna_plans}
    ${CMAKE_CURRENT_SOURCE_DIR}/src/kernbase.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/kerngfx9.lisp)
set(kerngfx9_rsp ${CMAKE_CURRENT_BINARY_DIR}/kerngfx9.rsp)
xspe_write_rsp(${kerngfx9_rsp} ${ctil_engine_lisp_kerngfx9})
set(kerngfx9_c ${CMAKE_CURRENT_BINARY_DIR}/engine-kerngfx9-3.c)
add_custom_command(OUTPUT ${kerngfx9_c}
    COMMAND $<TARGET_FILE:ctil2> --emit ${kerngfx9_c} ${xspe_ctil_cache_args} --engine kerngfx9 --prefix krng9 @${kerngfx9_rsp}
    DEPENDS ctil2 ${kerngfx9_rsp} ${ctil_engine_lisp_kerngfx9}
        ${CMAKE_CURRENT_SOURCE_DIR}/lisp/prelude.lisp ${CMAKE_CURRENT_SOURCE_DIR}/lisp/clsyms.lisp
    COMMENT "ctil: engine kerngfx9 lowered by ctil2, for stage 3"
    VERBATIM)
set_source_files_properties(${kerngfx9_c} PROPERTIES COMPILE_OPTIONS
    "-Wno-unused-variable;-Wno-unused-label;-Wno-unused-parameter;-Wno-unused-function;-Wno-unused-but-set-variable")

ctil_stage(3 ctil2 engines3.c ${kernplan_c} ${kerngfx9_c})
configure_file(lisp/prelude.lisp moved/prelude.lisp COPYONLY)
configure_file(lisp/clsyms.lisp moved/clsyms.lisp COPYONLY)
if(XSPE_TOOLS_CC STREQUAL "xcc")
    # XSPE_TOOLS_CC=xcc (cmake/kitcc.cmake): ctil and ctil_moved are the third stage's C made by xcc
    # (cmake/toolscc.cmake); ctil2, the same program by the build's C compiler, lowers what they are made with
    # (tools/cbcaot)
    include(${PROJECT_SOURCE_DIR}/cmake/toolscc.cmake)
    get_property(srcs GLOBAL PROPERTY xspe_ctil_sources)
    get_target_property(engines ctil_engines3 SOURCES)
    set(ctil_srcs)
    foreach(f ${srcs} ${engines} ${btil_src}/paths.c)
        if(f MATCHES "\\.c$")
            cmake_path(ABSOLUTE_PATH f BASE_DIRECTORY ${CMAKE_CURRENT_SOURCE_DIR})
            list(APPEND ctil_srcs ${f})
        endif()
    endforeach()
    set(ctil_incs ${btil_src} ${ctil_c} ${CMAKE_CURRENT_SOURCE_DIR}/resolute/common ${CMAKE_CURRENT_BINARY_DIR})
    add_custom_target(ctil_ids DEPENDS ${ctil_id} ${ctil_solver_id} ${ctil_engines_id})
    # what the build's C compiler defines on a unix host, xcc does not: ctil's worker processes and run cache,
    # and on Linux the workers' end with ctil
    set(ctil_unix)
    if(UNIX)
        list(APPEND ctil_unix __unix__)
    endif()
    if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
        list(APPEND ctil_unix __linux__)
    endif()
    foreach(name ctil ctil_moved)
        if(name STREQUAL "ctil")
            set(dir ${CMAKE_CURRENT_SOURCE_DIR}/lisp)
        else()
            set(dir ${CMAKE_CURRENT_BINARY_DIR}/moved)
        endif()
        xspe_tools_cc_program(${name} xcc SRCS ${ctil_srcs} INCS ${ctil_incs}
            DEFS "CTIL_PRELUDE=\"${dir}/prelude.lisp\"" "CTIL_CLSYMS=\"${dir}/clsyms.lisp\"" CTIL_NO_POOL CTIL_NO_GPU CTIL_HAVE_ID ${ctil_unix})
        add_dependencies(${name} ctil_ids)
    endforeach()
elseif(XSPE_CTIL_GPU_CAL)
    # the engines with build-time calibrated GPU plans, from XSPE_CTIL_GPU_CAL (ctil --gpu-calibrate, ctil_gpucal)
    ctil_program(ctil3 ${CMAKE_CURRENT_SOURCE_DIR}/lisp ctil_engines3)
    ctil_stage(4 ctil3 engines3.c ${kernplan_c} ${kerngfx9_c} OPTS --gpu-cal ${XSPE_CTIL_GPU_CAL} DEPS ${XSPE_CTIL_GPU_CAL})
    ctil_program(ctil ${CMAKE_CURRENT_SOURCE_DIR}/lisp ctil_engines4)
    ctil_program(ctil_moved ${CMAKE_CURRENT_BINARY_DIR}/moved ctil_engines4)
else()
    # Machine-independent multi-target engines (Phase 1.5 ruling 2(b)): ctil3 (which has kernplan and kerngfx9)
    # lowers the engines with --multi-target (no GPU probe at build time) into stage 4 so engine C is
    # bit-reproducible across machines while carrying CPU + multi-target GPU kernel blobs and loop facts for
    # dynamic runtime passplan.
    ctil_program(ctil3 ${CMAKE_CURRENT_SOURCE_DIR}/lisp ctil_engines3)
    ctil_stage(4 ctil3 engines3.c ${kernplan_c} ${kerngfx9_c} OPTS --multi-target)
    ctil_program(ctil ${CMAKE_CURRENT_SOURCE_DIR}/lisp ctil_engines4)
    ctil_program(ctil_moved ${CMAKE_CURRENT_BINARY_DIR}/moved ctil_engines4)
endif()

# Let the APK cross-compile the same transpiler and generated engines as the build.
if(XSPE_XCC_A64_CC AND TARGET ctil_engines4)
    get_property(android_ctil_sources GLOBAL PROPERTY xspe_ctil_sources)
    get_target_property(android_ctil_engines ctil_engines4 SOURCES)
    set(android_ctil_rsp "")
    foreach(src IN LISTS android_ctil_sources android_ctil_engines)
        string(APPEND android_ctil_rsp "\"${src}\"\n")
    endforeach()
    file(WRITE ${CMAKE_CURRENT_BINARY_DIR}/android.rsp "${android_ctil_rsp}")
endif()

# Standalone zero-btil self-hosted ctil (Option 1C): all 12 ctilcore Lisp files lowered by
# tools/ctil/src/lower.lisp and linked solely with tools/ctil/src/selfhost_cli.c (zero tools/btil/).
set(ctil_selfhost_sources
    ${CMAKE_CURRENT_SOURCE_DIR}/src/package.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/heap.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/ival.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/read.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/rdnum.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/print.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/eval.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/evprim.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/evseq.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/evfmt.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/ltype.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/src/lower.lisp)
string(REPLACE ";" "|" ctil_selfhost_sources_pipe "${ctil_selfhost_sources}")
set(ctil_selfhost_stage1_c ${CMAKE_CURRENT_BINARY_DIR}/ctil_selfhost_stage1.c)
add_custom_command(
    OUTPUT ${ctil_selfhost_stage1_c}
    COMMAND ${CMAKE_COMMAND}
        -DCTIL=$<TARGET_FILE:ctil>
        "-DENGINE=${ctil_engine_lisp_ctilcore}"
        "-DSTART=${CMAKE_CURRENT_SOURCE_DIR}/lisp/prelude.lisp|${CMAKE_CURRENT_SOURCE_DIR}/lisp/clsyms.lisp"
        -DCORE_STUB=${CMAKE_CURRENT_SOURCE_DIR}/src/core_stub.lisp
        "-DSOURCES=${ctil_selfhost_sources_pipe}"
        -DDRIVER=${PROJECT_SOURCE_DIR}/tests/ctil/selfhost.lisp
        -DOUT_C=${ctil_selfhost_stage1_c}
        -P ${CMAKE_CURRENT_SOURCE_DIR}/selfhost_gen.cmake
    DEPENDS ctil ${ctil_selfhost_sources} ${CMAKE_CURRENT_SOURCE_DIR}/src/core_stub.lisp
            ${CMAKE_CURRENT_SOURCE_DIR}/lisp/prelude.lisp
            ${CMAKE_CURRENT_SOURCE_DIR}/lisp/clsyms.lisp ${PROJECT_SOURCE_DIR}/tests/ctil/selfhost.lisp
            ${CMAKE_CURRENT_SOURCE_DIR}/selfhost_gen.cmake
    VERBATIM
    COMMENT "ctil_selfhost: lowering 12 ctilcore Lisp files with lower.lisp (stage 1)")
add_executable(ctil_selfhost EXCLUDE_FROM_ALL ${ctil_selfhost_stage1_c} ${CMAKE_CURRENT_SOURCE_DIR}/src/selfhost_cli.c)
if(MSVC)
    target_compile_options(ctil_selfhost PRIVATE /W4)
else()
    target_compile_options(ctil_selfhost PRIVATE -std=c99 -Wall -Wextra -Werror)
endif()
set_source_files_properties(${CMAKE_CURRENT_SOURCE_DIR}/src/selfhost_cli.c PROPERTIES
    COMPILE_DEFINITIONS
    "CTIL_PRELUDE=\"${CMAKE_CURRENT_SOURCE_DIR}/lisp/prelude.lisp\";CTIL_CLSYMS=\"${CMAKE_CURRENT_SOURCE_DIR}/lisp/clsyms.lisp\";CTIL_CORE_STUB=\"${CMAKE_CURRENT_SOURCE_DIR}/src/core_stub.lisp\"")
if(WIN32)
    ctil_win_stack(ctil_selfhost)
endif()

if(XSPE_ENABLE_TESTING)
    # the engines as the penultimate and final ctil stages lower them: the same C, the fixed point of a compiler
    # that compiles itself (ctil2 vs ctil on xcc; ctil3 vs ctil stage 4 under --multi-target or --gpu-cal).
    if(XSPE_TOOLS_CC STREQUAL "xcc")
        set(stages_ref 3)
        set(stages_opts)
    elseif(XSPE_CTIL_GPU_CAL)
        set(stages_ref 4)
        set(stages_opts --gpu-cal ${XSPE_CTIL_GPU_CAL})
    else()
        set(stages_ref 4)
        set(stages_opts --multi-target)
    endif()
    # (no run cache: the fixed point is a lowering that runs, not one kept from an earlier ctil's run)
    foreach(engine ${ctil_engines})
        # the stage's options and the engine's own (plancore's thread count), as ctil_stage gives them
        set(opts ${stages_opts} ${ctil_engine_opts_${engine}} ${ctil_engine_sets_${engine}})
        add_test(NAME ctil_stages_${engine}
            COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DRUN_CACHE=OFF -DENGINE=${engine}
                -DPREFIX=${ctil_engine_prefix_${engine}}
                "-DINPUT=${ctil_engine_lisp_${engine}}" -DREF=${CMAKE_CURRENT_BINARY_DIR}/engine-${engine}-${stages_ref}.c
                "-DOPTS=${opts}" -DOUT=${CMAKE_CURRENT_BINARY_DIR}/stages/engine-${engine}-next.c
                -P ${CMAKE_CURRENT_SOURCE_DIR}/stages.cmake)
    endforeach()
    # a ctil with no engine, against the one xcc makes for Windows (tests/xcc/ctil_win64.cmake)
    if(WIN32)
        add_library(ctil_engines0 OBJECT ${ctil_c}/engines0.c)
        ctil_program(ctil0 ${CMAKE_CURRENT_SOURCE_DIR}/lisp ctil_engines0)
    endif()
    # the price of a block (mcacore) wakes no thread: its C, with the options the build gives it, calls no pool
    add_test(NAME ctil_mcacore_nopool
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DRUN_CACHE=OFF -DOUT=${CMAKE_CURRENT_BINARY_DIR}/stages
            -DNAME=mcacore_nopool
            "-DINPUT=--engine;mcacore;--prefix;mcac;--recognise;${stages_opts};${ctil_engine_opts_mcacore};${ctil_engine_lisp_mcacore}"
            "-DMATCH=mcak_live" "-DNOMATCH=CTIL_PAR_FOR\\(f_;CTIL_GPU_FOR[A-Z_]*\\(f_"
            -P ${PROJECT_SOURCE_DIR}/tests/cmatch.cmake)

    # lazy virtual-memory arena allocator (tools/btil/src/obj.c's ctil_valloc): 0-byte, zero-init,
    # 4096-byte alignment, multi-64 KiB-chunk demand touch, and Win32 VEH commit / pass-through
    add_executable(ctil_valloc_test tests/valloc_test.c)
    target_include_directories(ctil_valloc_test PRIVATE ${btil_src})
    if(CMAKE_C_COMPILER_ID MATCHES "Clang|GNU")
        target_compile_options(ctil_valloc_test PRIVATE -std=c99 -Wall -Wextra -Werror -Wno-unused-parameter)
    endif()
    add_test(NAME ctil_valloc COMMAND ctil_valloc_test)

    # the value word's encoding (tools/btil/src/value.h, config.h): each range's ends and a stride both ways
    add_executable(ctil_value_test tests/value_test.c)
    target_include_directories(ctil_value_test PRIVATE ${btil_src})
    add_test(NAME ctil_value COMMAND ctil_value_test)

    # the back ends that may open a GPU (ctil --gpu-backends): gpudisp.c against a machine of the test's own (open, ioctl
    # and dlopen are the test's), so it needs no GPU and touches none; and an unknown name is refused, named
    if(CMAKE_SYSTEM_NAME STREQUAL "Linux" AND NOT XSPE_TOOLS_CC STREQUAL "xcc" AND NOT CMAKE_C_COMPILER_ID STREQUAL "XCC")
        add_executable(ctil_gpubackends_test tests/gpubackends_test.c)
        target_include_directories(ctil_gpubackends_test PRIVATE ${btil_src} $<TARGET_PROPERTY:ctil_objs,INCLUDE_DIRECTORIES>)
        target_compile_definitions(ctil_gpubackends_test PRIVATE $<TARGET_PROPERTY:ctil_objs,COMPILE_DEFINITIONS>)
        target_link_libraries(ctil_gpubackends_test PRIVATE m Threads::Threads ${CMAKE_DL_LIBS})
        add_test(NAME ctil_gpubackends COMMAND ctil_gpubackends_test)
    endif()
    # (no mode after it: the option is refused before one is read, and a mode would want the run cache)
    add_test(NAME ctil_gpubackends_unknown COMMAND $<TARGET_FILE:ctil> --gpu-backends vk,glide)
    set_tests_properties(ctil_gpubackends_unknown PROPERTIES PASS_REGULAR_EXPRESSION
        "--gpu-backends vk,glide: 'glide' is none of all, none, or a list of vk,amdgpu,amdgpu_gfx9,d3dkmt_nv")

    # optional PCI vendor:device allowlist (ctil --gpu-devices): zero-DRM PCI pre-check, render-node filtering,
    # Vulkan ICD vendor restriction, 0 opens on excluded GPUs, and malformed-list rejection
    if(CMAKE_SYSTEM_NAME STREQUAL "Linux" AND NOT XSPE_TOOLS_CC STREQUAL "xcc" AND NOT CMAKE_C_COMPILER_ID STREQUAL "XCC")
        add_executable(ctil_gpudevices_test tests/gpudevices_test.c)
        target_include_directories(ctil_gpudevices_test PRIVATE ${btil_src} $<TARGET_PROPERTY:ctil_objs,INCLUDE_DIRECTORIES>)
        target_compile_definitions(ctil_gpudevices_test PRIVATE $<TARGET_PROPERTY:ctil_objs,COMPILE_DEFINITIONS>)
        target_link_libraries(ctil_gpudevices_test PRIVATE m Threads::Threads ${CMAKE_DL_LIBS})
        add_test(NAME ctil_gpudevices COMMAND ctil_gpudevices_test)
    endif()
    add_test(NAME ctil_gpudevices_exclude COMMAND $<TARGET_FILE:ctil> --gpu-devices 0000:0000 --eval
        ${CMAKE_CURRENT_SOURCE_DIR}/tests/gpudevices_exclude.lisp)
    set_tests_properties(ctil_gpudevices_exclude PROPERTIES PASS_REGULAR_EXPRESSION "slots=0")
    add_test(NAME ctil_gpudevices_malformed COMMAND $<TARGET_FILE:ctil> --gpu-devices 8086:xyz)
    set_tests_properties(ctil_gpudevices_malformed PROPERTIES PASS_REGULAR_EXPRESSION
        "--gpu-devices 8086:xyz: '8086:xyz' is not empty or a comma-separated list of 4-hex-digit vendor:device IDs")

    # a frame's hand-over to the display's thread (resolute/vulkan/handover.h): a put never waits for the display,
    # and the frames put while one is shown are one show
    find_package(Threads)
    if(Threads_FOUND)
        add_executable(present_handover_test ${PROJECT_SOURCE_DIR}/tests/present/handover_test.c)
        target_include_directories(present_handover_test PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}/resolute/vulkan)
        target_link_libraries(present_handover_test PRIVATE Threads::Threads)
        add_test(NAME present_handover COMMAND present_handover_test)
    endif()
endif()
