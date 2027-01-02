/* gpuback.h - which back ends may open a GPU (tools/ctil/c/gpudisp.c).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Not in gpudisp.h: that header is part of what names the solver's kept answers (tools/ctil/CMakeLists.txt,
 * CTIL_ENGINE_BUILD), and no engine's C reads this. */
#ifndef CTIL_GPUBACK_H
#define CTIL_GPUBACK_H

#include <stddef.h>
#include <stdint.h>

/* The back ends ctil may open a device by (ctil --gpu-backends LIST, docs/ctil.md "GPU kernels"): LIST is "all", "none"
 * or names with commas between them, of "vk", "amdgpu", "amdgpu_gfx9" and "d3dkmt_nv". One that is left out opens no
 * device, loads no library and has no slot, for a discovery, a probe or a dispatch. Until it is called, the build's
 * list stands (CTIL_GPU_BACKENDS, CMake's XSPE_CTIL_GPU_BACKENDS; "all" with none). Call it before the first discovery.
 * Returns 1; or 0, nothing changed, with LIST's unknown name in BAD (NBAD bytes). */
#define CTIL_GPU_BACKENDS_KNOWN "all, none, or a list of vk,amdgpu,amdgpu_gfx9,d3dkmt_nv"
int ctil_gpu_backends_valid(const char *list, char *bad, size_t nbad);
int ctil_gpu_backends(const char *list, char *bad, size_t nbad);

/* Optional PCI vendor:device allowlist (ctil --gpu-devices LIST, CMake XSPE_CTIL_GPU_DEVICES): LIST is "" (all GPUs,
 * the default) or a comma-separated list of 4-hex-digit vendor:device pairs (case-insensitive, e.g. "8086:9bc8,1002:73df").
 * Unlisted devices are never opened or enumerated. Returns 1; or 0, nothing changed, with the malformed entry in BAD. */
#define CTIL_GPU_DEVICES_FORMAT "empty or a comma-separated list of 4-hex-digit vendor:device IDs (e.g. 8086:9bc8)"
int ctil_gpu_devices_valid(const char *list, char *bad, size_t nbad);
int ctil_gpu_devices(const char *list, char *bad, size_t nbad);
uint64_t ctil_gpu_open_attempts(void);
void ctil_gpu_open_attempts_reset(void);
/* Non-zero when a GPU fence timed out or a GPU driver call crashed with a fatal signal:
 * no Vulkan/GPU teardown or loader/ICD atexit destructor should run on process exit. */
int ctil_gpu_is_stuck(void);
int ctil_gpu_finish_exit(int rc, void (*abort_cache)(void));
/* Allocate cross-fork shared GPU stuck-device state before fork() so a timeout or crash in one
 * worker is immediately visible to the parent, sibling workers, and future forked workers. */
void ctil_gpu_prepare_fork(void);

#endif
