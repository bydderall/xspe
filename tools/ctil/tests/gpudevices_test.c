/* gpudevices_test.c - unit tests for ctil --gpu-devices / XSPE_CTIL_GPU_DEVICES allowlist.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Verifies:
 *   1. Zero-DRM PCI pre-discovery skips unlisted GPUs BEFORE open("/dev/dri/renderD*") and BEFORE
 *      dlopen/vkCreateInstance (0 opens, 0 library loads, 0 ctil_gpu_open_attempts).
 *   2. Diagnostic message on 0 matches lists both requested vendor:device ID(s) and seen host PCI ID(s).
 *   3. Per-render-node sysfs filtering skips unlisted renderD nodes without calling open().
 *   4. Vulkan VK_DRIVER_FILES restriction selects only ICD JSONs matching the allowed vendor(s)
 *      (unless VK_DRIVER_FILES/VK_ICD_FILENAMES is already set) and cleans up afterward.
 *   5. Parser accepts empty (all GPUs) and case-insensitive vendor:device lists, and rejects malformed IDs.
 *   6. Real host /sys scan with --gpu-devices 0000:0000 guarantees 0 opens and logs real host PCI IDs.
 */
#define _POSIX_C_SOURCE 200809L
#define CTIL_TEST_PCICONF_PARSE 1
#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <sys/wait.h>
#include <unistd.h>

static unsigned drm_opens, drm_ioctls, vk_libs;
static char captured_vk_driver_files[1024];

static int test_open(const char *path, int flags, ...);
static int test_close(int fd);
static int test_ioctl(int fd, unsigned long req, ...);
#ifdef CTIL_HAVE_VULKAN_H
static void *test_dlopen(const char *path, int flags);
#endif
#define open test_open
#define ioctl test_ioctl
#define dlopen test_dlopen
#define close test_close
#include "gpudisp.c"
#undef open
#undef ioctl
#undef dlopen
#undef close

#define FAKE_FD 1001

void ctil_engine_par_for(void (*fn)(void *, uint32_t), void *ctx, uint32_t n)
{
	uint32_t i;
	for (i = 0; i < n; i++)
		fn(ctx, i);
}

static int test_open(const char *path, int flags, ...)
{
	(void)flags;
	drm_opens++;
	if (!strcmp(path, "/dev/dri/renderD128"))
		return FAKE_FD;
	errno = ENOENT;
	return -1;
}

static int test_close(int fd)
{
	return fd == FAKE_FD ? 0 : close(fd);
}

#ifdef CTIL_HAVE_VULKAN_H
static void *test_dlopen(const char *path, int flags)
{
	const char *env_drv = getenv("VK_DRIVER_FILES");
	(void)path;
	(void)flags;
	vk_libs++;
	if (env_drv)
		snprintf(captured_vk_driver_files, sizeof captured_vk_driver_files, "%s", env_drv);
	else
		captured_vk_driver_files[0] = '\0';
	return NULL;
}
#endif

static int test_ioctl(int fd, unsigned long req, ...)
{
	va_list ap;
	void *arg;
	va_start(ap, req);
	arg = va_arg(ap, void *);
	va_end(ap);
	drm_ioctls++;
	errno = EINVAL;
	if (fd != FAKE_FD)
		return -1;
#ifdef CTIL_HAVE_AMDGPU_DRM
	if (req == DRM_IOCTL_VERSION) {
		struct drm_version *v = arg;
		memcpy(v->name, "amdgpu", 6);
		return 0;
	}
	if (req == DRM_IOCTL_AMDGPU_INFO) {
		const struct drm_amdgpu_info *q = arg;
		void *out = (void *)(uintptr_t)q->return_pointer;
		if (q->query == AMDGPU_INFO_DEV_INFO) {
			struct drm_amdgpu_info_device *d = out;
			d->device_id = 0x73df;
			d->family = 143u;
			d->external_rev = 0x32u;
			return 0;
		}
		if (q->query == AMDGPU_INFO_HW_IP_INFO) {
			struct drm_amdgpu_info_hw_ip *h = out;
			h->hw_ip_version_major = 10u;
			h->hw_ip_version_minor = 3u;
			h->available_rings = 0xffu;
			return 0;
		}
		return q->query == AMDGPU_INFO_MEMORY ? 0 : -1;
	}
#else
	(void)arg;
	(void)req;
#endif
	return -1;
}

static int failed;

static void check(const char *tag, const char *what, unsigned got, unsigned want)
{
	if (got == want)
		return;
	printf("FAIL [%s] %s: got %u, want %u\n", tag, what, got, want);
	failed++;
}

static void write_text(const char *path, const char *text)
{
	FILE *f = fopen(path, "w");
	if (!f) {
		printf("FAIL write_text(%s)\n", path);
		failed++;
		return;
	}
	fputs(text, f);
	fclose(f);
}

static void mkdir_p(const char *path)
{
	char tmp[512];
	char *p;
	snprintf(tmp, sizeof tmp, "%s", path);
	for (p = tmp + 1; *p; p++) {
		if (*p == '/') {
			*p = '\0';
			(void)mkdir(tmp, 0700);
			*p = '/';
		}
	}
	(void)mkdir(tmp, 0700);
}

static void capture_discover_stderr(char *errbuf, size_t errcap, uint32_t *slots_out)
{
	struct ctil_gpu_slot slots[CTIL_GPU_SLOTS_MAX];
	int pipefd[2];
	int saved_stderr;
	ssize_t r;
	errbuf[0] = '\0';
	if (pipe(pipefd) != 0) {
		*slots_out = ctil_gpu_discover(slots, CTIL_GPU_SLOTS_MAX);
		return;
	}
	fflush(stderr);
	saved_stderr = dup(STDERR_FILENO);
	dup2(pipefd[1], STDERR_FILENO);
	close(pipefd[1]);
	*slots_out = ctil_gpu_discover(slots, CTIL_GPU_SLOTS_MAX);
	fflush(stderr);
	dup2(saved_stderr, STDERR_FILENO);
	close(saved_stderr);
	r = read(pipefd[0], errbuf, errcap - 1);
	if (r > 0)
		errbuf[r] = '\0';
	close(pipefd[0]);
}

static void test_parser(void)
{
	static const char *const bad_cases[] = {
		"8086", "8086:", ":9bc8", "0x8086:0x9bc8", "808g:9bc8", "8086:9bc8,", ",8086:9bc8", "8086:9bc89",
		"8086:9bc8,bad", " 8086:9bc8"
	};
	char bad[64];
	size_t i;

	check("parse", "empty valid", (unsigned)ctil_gpu_devices("", bad, sizeof bad), 1);
#ifdef CTIL_HAVE_GPU_DEV_FILTER
	check("parse", "empty sets n=0", (unsigned)g_gpu_dev_n, 0);
#endif
	check("parse", "single valid", (unsigned)ctil_gpu_devices("8086:9bc8", bad, sizeof bad), 1);
#ifdef CTIL_HAVE_GPU_DEV_FILTER
	check("parse", "single n=1", (unsigned)g_gpu_dev_n, 1);
#endif
	check("parse", "multi uppercase valid", (unsigned)ctil_gpu_devices("8086:9BC8,1002:73df", bad, sizeof bad), 1);
#ifdef CTIL_HAVE_GPU_DEV_FILTER
	check("parse", "multi n=2", (unsigned)g_gpu_dev_n, 2);
#endif
	check("parse", "dedup valid", (unsigned)ctil_gpu_devices("8086:9bc8,8086:9BC8", bad, sizeof bad), 1);
#ifdef CTIL_HAVE_GPU_DEV_FILTER
	check("parse", "dedup n=1", (unsigned)g_gpu_dev_n, 1);
#endif

	for (i = 0; i < sizeof(bad_cases) / sizeof(bad_cases[0]); i++) {
#ifdef CTIL_HAVE_GPU_DEV_FILTER
		uint32_t prev_n = g_gpu_dev_n;
#endif
		bad[0] = '\0';
		check(bad_cases[i], "rejected", (unsigned)ctil_gpu_devices(bad_cases[i], bad, sizeof bad), 0);
#ifdef CTIL_HAVE_GPU_DEV_FILTER
		check(bad_cases[i], "previous list kept", (unsigned)g_gpu_dev_n, (unsigned)prev_n);
#endif
	}
}

static void test_mock_sysfs_and_icd(void)
{
	char root[] = "/tmp/ctil-gpudevices.XXXXXX";
	char p[512], icd_dir[512], errbuf[1024];
	char bad[64];
	uint32_t n = 0;

	if (!mkdtemp(root)) {
		printf("FAIL mkdtemp\n");
		failed++;
		return;
	}

	/* Mock PCI devices: 8086:9bc8 (GPU), 1002:73df (GPU), 8086:0685 (ISA bridge, class 0x060100 - ignored) */
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:00:02.0", root);
	mkdir_p(p);
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:00:02.0/class", root);
	write_text(p, "0x030000\n");
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:00:02.0/vendor", root);
	write_text(p, "0x8086\n");
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:00:02.0/device", root);
	write_text(p, "0x9bc8\n");

	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:03:00.0", root);
	mkdir_p(p);
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:03:00.0/class", root);
	write_text(p, "0x030000\n");
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:03:00.0/vendor", root);
	write_text(p, "0x1002\n");
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:03:00.0/device", root);
	write_text(p, "0x73df\n");

	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:00:1f.0", root);
	mkdir_p(p);
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:00:1f.0/class", root);
	write_text(p, "0x060100\n");
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:00:1f.0/vendor", root);
	write_text(p, "0x8086\n");
	snprintf(p, sizeof p, "%s/sys/bus/pci/devices/0000:00:1f.0/device", root);
	write_text(p, "0x0685\n");

	/* Mock render nodes: renderD128 = 1002:73df, renderD129 = 8086:9bc8 */
	snprintf(p, sizeof p, "%s/sys/class/drm/renderD128/device", root);
	mkdir_p(p);
	snprintf(p, sizeof p, "%s/sys/class/drm/renderD128/device/vendor", root);
	write_text(p, "0x1002\n");
	snprintf(p, sizeof p, "%s/sys/class/drm/renderD128/device/device", root);
	write_text(p, "0x73df\n");

	snprintf(p, sizeof p, "%s/sys/class/drm/renderD129/device", root);
	mkdir_p(p);
	snprintf(p, sizeof p, "%s/sys/class/drm/renderD129/device/vendor", root);
	write_text(p, "0x8086\n");
	snprintf(p, sizeof p, "%s/sys/class/drm/renderD129/device/device", root);
	write_text(p, "0x9bc8\n");

	/* Mock Vulkan ICD JSONs */
	snprintf(icd_dir, sizeof icd_dir, "%s/icd.d", root);
	mkdir_p(icd_dir);
	snprintf(p, sizeof p, "%s/intel_icd.x86_64.json", icd_dir);
	write_text(p, "{\"ICD\":{\"library_path\":\"/usr/lib/libvulkan_intel.so\"}}\n");
	snprintf(p, sizeof p, "%s/radeon_icd.x86_64.json", icd_dir);
	write_text(p, "{\"ICD\":{\"library_path\":\"/usr/lib/libvulkan_radeon.so\"}}\n");
	snprintf(p, sizeof p, "%s/nvidia_icd.amd64.json", icd_dir);
	write_text(p, "{\"ICD\":{\"library_path\":\"/usr/local/lib/amd64/libGLX_nvidia.so.0\"}}\n");
	snprintf(p, sizeof p, "%s/lvp_icd.x86_64.json", icd_dir);
	write_text(p, "{\"ICD\":{\"library_path\":\"/usr/lib/libvulkan_lvp.so\"}}\n");

	snprintf(p, sizeof p, "%s/sys", root);
#if defined(__linux__) && !defined(CTIL_NO_GPU) && !defined(__xspe_cc__) && \
    (defined(CTIL_HAVE_AMDGPU_DRM) || defined(CTIL_HAVE_VULKAN_H))
	g_gpu_sysfs_root = p;
#endif
#ifdef CTIL_HAVE_VK_ICD_FILTER
	g_gpu_icd_dirs[0] = icd_dir;
	g_gpu_icd_dirs[1] = "";
	g_gpu_icd_dirs[2] = "";
	g_gpu_icd_dirs[3] = "";
	g_gpu_icd_use_xdg = 0;
#endif
	unsetenv("VK_DRIVER_FILES");
	unsetenv("VK_ICD_FILENAMES");
	check("mock", "backends all", (unsigned)ctil_gpu_backends("all", bad, sizeof bad), 1);

	/* Case 1: 0000:0000 matches 0 GPUs -> 0 DRM opens, 0 Vulkan dlopen, 0 open attempts, diagnostic printed */
	drm_opens = drm_ioctls = vk_libs = 0;
	ctil_gpu_open_attempts_reset();
	check("zero-match", "set 0000:0000", (unsigned)ctil_gpu_devices("0000:0000", bad, sizeof bad), 1);
	capture_discover_stderr(errbuf, sizeof errbuf, &n);
	check("zero-match", "slots == 0", n, 0);
	check("zero-match", "drm_opens == 0", drm_opens, 0);
	check("zero-match", "vk_libs == 0", vk_libs, 0);
	check("zero-match", "open_attempts == 0", (unsigned)ctil_gpu_open_attempts(), 0);
#if !defined(CTIL_NO_GPU) && !defined(__xspe_cc__) && \
    (defined(CTIL_HAVE_AMDGPU_DRM) || defined(CTIL_HAVE_VULKAN_H))
	check("zero-match", "diag names requested 0000:0000", strstr(errbuf, "0000:0000") != NULL, 1);
	check("zero-match", "diag names seen 8086:9bc8", strstr(errbuf, "8086:9bc8") != NULL, 1);
	check("zero-match", "diag names seen 1002:73df", strstr(errbuf, "1002:73df") != NULL, 1);
	check("zero-match", "diag ignores non-GPU 8086:0685", strstr(errbuf, "8086:0685") == NULL, 1);
#endif

	/* Case 2: 8086:9bc8 only -> amdgpu opens 0 render nodes (neither renderD128 nor renderD129);
	 * VK_DRIVER_FILES has intel only */
	drm_opens = drm_ioctls = vk_libs = 0;
	captured_vk_driver_files[0] = '\0';
	ctil_gpu_open_attempts_reset();
	check("intel-only", "set 8086:9bc8", (unsigned)ctil_gpu_devices("8086:9bc8", bad, sizeof bad), 1);
	capture_discover_stderr(errbuf, sizeof errbuf, &n);
	check("intel-only", "amdgpu drm_opens == 0", drm_opens, 0);
	check("intel-only", "amdgpu drm_ioctls == 0", drm_ioctls, 0);
	check("intel-only", "open_attempts == 0", (unsigned)ctil_gpu_open_attempts(), 0);
#ifdef CTIL_HAVE_VK_ICD_FILTER
	check("intel-only", "vk_libs > 0", vk_libs > 0, 1);
	check("intel-only", "VK_DRIVER_FILES contains intel_icd", strstr(captured_vk_driver_files, "intel_icd") != NULL, 1);
	check("intel-only", "VK_DRIVER_FILES excludes radeon_icd", strstr(captured_vk_driver_files, "radeon_icd") == NULL, 1);
	check("intel-only", "VK_DRIVER_FILES excludes nvidia_icd", strstr(captured_vk_driver_files, "nvidia_icd") == NULL, 1);
	check("intel-only", "VK_DRIVER_FILES excludes lvp_icd", strstr(captured_vk_driver_files, "lvp_icd") == NULL, 1);
	check("intel-only", "VK_DRIVER_FILES restored unset", getenv("VK_DRIVER_FILES") == NULL, 1);

	/* Case 2b: caller's pre-existing non-empty VK_DRIVER_FILES is respected and not clobbered */
	setenv("VK_DRIVER_FILES", "/custom/explicit.json", 1);
	captured_vk_driver_files[0] = '\0';
	capture_discover_stderr(errbuf, sizeof errbuf, &n);
	check("preset-icd", "VK_DRIVER_FILES preserved", !strcmp(captured_vk_driver_files, "/custom/explicit.json"), 1);
	check("preset-icd", "VK_DRIVER_FILES still set", getenv("VK_DRIVER_FILES") != NULL, 1);
	unsetenv("VK_DRIVER_FILES");

	/* Case 2c: empty VK_DRIVER_FILES="" is treated as unset (overwritten with restricted ICDs) and restored to "" */
	setenv("VK_DRIVER_FILES", "", 1);
	captured_vk_driver_files[0] = '\0';
	capture_discover_stderr(errbuf, sizeof errbuf, &n);
	check("empty-env-icd", "VK_DRIVER_FILES overwritten with intel_icd",
	      strstr(captured_vk_driver_files, "intel_icd") != NULL, 1);
	check("empty-env-icd", "VK_DRIVER_FILES restored to empty string",
	      getenv("VK_DRIVER_FILES") != NULL && getenv("VK_DRIVER_FILES")[0] == '\0', 1);
	unsetenv("VK_DRIVER_FILES");

	/* Case 2d: XDG_DATA_DIRS/vulkan/icd.d is discovered when standard dirs have no match */
	{
		char xdg_base[512], xdg_icd[560], xdg_file[640];
		const char *orig_xdg = getenv("XDG_DATA_DIRS");
		char saved_xdg[1024];
		int had_xdg = orig_xdg != NULL;
		if (had_xdg)
			snprintf(saved_xdg, sizeof saved_xdg, "%s", orig_xdg);
		snprintf(xdg_base, sizeof xdg_base, "%s/xdg_share", root);
		snprintf(xdg_icd, sizeof xdg_icd, "%s/vulkan/icd.d", xdg_base);
		mkdir_p(xdg_icd);
		snprintf(xdg_file, sizeof xdg_file, "%s/intel_xdg.json", xdg_icd);
		write_text(xdg_file, "{\"ICD\":{\"library_path\":\"/nix/store/libvulkan_intel.so\"}}\n");
		g_gpu_icd_dirs[0] = "";
		g_gpu_icd_use_xdg = 1;
		setenv("XDG_DATA_DIRS", xdg_base, 1);
		captured_vk_driver_files[0] = '\0';
		capture_discover_stderr(errbuf, sizeof errbuf, &n);
		check("xdg-icd", "VK_DRIVER_FILES contains intel_xdg.json",
		      strstr(captured_vk_driver_files, "intel_xdg.json") != NULL, 1);
		if (had_xdg)
			setenv("XDG_DATA_DIRS", saved_xdg, 1);
		else
			unsetenv("XDG_DATA_DIRS");
		g_gpu_icd_dirs[0] = icd_dir;
		g_gpu_icd_use_xdg = 0;
	}
#endif

	/* Case 3: 1002:73DF (uppercase) -> renderD128 opened, VK_DRIVER_FILES has radeon only */
	drm_opens = drm_ioctls = vk_libs = 0;
	captured_vk_driver_files[0] = '\0';
	ctil_gpu_open_attempts_reset();
	check("amd-only", "set 1002:73DF", (unsigned)ctil_gpu_devices("1002:73DF", bad, sizeof bad), 1);
	capture_discover_stderr(errbuf, sizeof errbuf, &n);
#ifdef CTIL_HAVE_AMDGPU_DRM
	check("amd-only", "amdgpu slot discovered", n, 1);
	check("amd-only", "renderD128 opened exactly once", drm_opens, 1);
	check("amd-only", "open_attempts == 1", (unsigned)ctil_gpu_open_attempts(), 1);
#endif
#ifdef CTIL_HAVE_VK_ICD_FILTER
	check("amd-only", "VK_DRIVER_FILES contains radeon_icd", strstr(captured_vk_driver_files, "radeon_icd") != NULL, 1);
	check("amd-only", "VK_DRIVER_FILES excludes intel_icd", strstr(captured_vk_driver_files, "intel_icd") == NULL, 1);
	check("amd-only", "VK_DRIVER_FILES excludes nvidia_icd.amd64 (amd64 != AMD)",
	      strstr(captured_vk_driver_files, "nvidia_icd") == NULL, 1);

	/* Case 3b: fail-closed when 0 ICD manifests match allowed vendor (no fallback to unscoped vkCreateInstance!) */
	{
		char empty_icd[512];
		snprintf(empty_icd, sizeof empty_icd, "%s/empty_icd.d", root);
		mkdir_p(empty_icd);
		g_gpu_icd_dirs[0] = empty_icd;
		g_gpu_icd_dirs[1] = "";
		g_gpu_icd_dirs[2] = "";
		g_gpu_icd_dirs[3] = "";
		g_gpu_icd_use_xdg = 0;
		vk_libs = 0;
		ctil_gpu_open_attempts_reset();
		check("icd-fail-closed", "set 8086:9bc8", (unsigned)ctil_gpu_devices("8086:9bc8", bad, sizeof bad), 1);
		capture_discover_stderr(errbuf, sizeof errbuf, &n);
		check("icd-fail-closed", "vk_libs == 0 (never called vkCreateInstance)", vk_libs, 0);
		check("icd-fail-closed", "open_attempts == 0", (unsigned)ctil_gpu_open_attempts(), 0);
		check("icd-fail-closed", "logged 0 Vulkan ICD manifests",
		      strstr(errbuf, "matched 0 Vulkan ICD manifests") != NULL, 1);
		g_gpu_icd_dirs[0] = icd_dir;
	}
#endif

	/* Case 4: empty "" preserves existing behavior (no ICD override, opens all) */
	drm_opens = drm_ioctls = vk_libs = 0;
	captured_vk_driver_files[0] = '\0';
	ctil_gpu_open_attempts_reset();
	check("empty", "set empty", (unsigned)ctil_gpu_devices("", bad, sizeof bad), 1);
	capture_discover_stderr(errbuf, sizeof errbuf, &n);
#ifdef CTIL_HAVE_AMDGPU_DRM
	check("empty", "amdgpu slot discovered", n, 1);
	check("empty", "probed all render nodes", drm_opens, 8);
#endif
#ifdef CTIL_HAVE_VK_ICD_FILTER
	check("empty", "VK_DRIVER_FILES untouched", captured_vk_driver_files[0] == '\0', 1);
#endif

	/* Restore real /sys and verify real host zero-DRM pre-check with 0000:0000 */
#if defined(__linux__) && !defined(CTIL_NO_GPU) && !defined(__xspe_cc__) && \
    (defined(CTIL_HAVE_AMDGPU_DRM) || defined(CTIL_HAVE_VULKAN_H))
	g_gpu_sysfs_root = "/sys";
#endif
	drm_opens = drm_ioctls = vk_libs = 0;
	ctil_gpu_open_attempts_reset();
	check("real-host", "set 0000:0000", (unsigned)ctil_gpu_devices("0000:0000", bad, sizeof bad), 1);
	capture_discover_stderr(errbuf, sizeof errbuf, &n);
	check("real-host", "slots == 0", n, 0);
	check("real-host", "drm_opens == 0", drm_opens, 0);
	check("real-host", "vk_libs == 0", vk_libs, 0);
	check("real-host", "open_attempts == 0", (unsigned)ctil_gpu_open_attempts(), 0);
#if !defined(CTIL_NO_GPU) && !defined(__xspe_cc__) && \
    (defined(CTIL_HAVE_AMDGPU_DRM) || defined(CTIL_HAVE_VULKAN_H))
	if (access("/sys/bus/pci/devices", R_OK) == 0) {
		check("real-host", "diag names requested 0000:0000", strstr(errbuf, "0000:0000") != NULL, 1);
		check("real-host", "diag prints seen PCI GPUs", strstr(errbuf, "seen PCI GPUs:") != NULL, 1);
	}
#endif

	/* FreeBSD pciconf -l line parser: subvendor=/subdevice= must never match vendor=/device= */
#if !defined(CTIL_NO_GPU) && !defined(__xspe_cc__) && \
    (defined(CTIL_HAVE_AMDGPU_DRM) || defined(CTIL_HAVE_VULKAN_H))
	{
		uint32_t ven = 0, dev = 0;
		check("pciconf", "subvendor before vendor",
		      (unsigned)gpu_pciconf_parse_line(
		          "vgapci0@pci0:0:2:0: class=0x030000 subvendor=0x1234 subdevice=0x5678 vendor=0x8086 device=0x9bc8",
		          &ven, &dev),
		      1);
		check("pciconf", "vendor == 0x8086", ven, 0x8086u);
		check("pciconf", "device == 0x9bc8", dev, 0x9bc8u);
		ven = dev = 0;
		check("pciconf", "chip fallback",
		      (unsigned)gpu_pciconf_parse_line("vgapci1@pci0:3:0:0: class=0x030000 chip=0x73df1002 rev=0xc1",
		                                       &ven, &dev),
		      1);
		check("pciconf", "chip vendor == 0x1002", ven, 0x1002u);
		check("pciconf", "chip device == 0x73df", dev, 0x73dfu);
		check("pciconf", "non-GPU class ignored",
		      (unsigned)gpu_pciconf_parse_line("isab0@pci0:0:31:0: class=0x060100 vendor=0x8086 device=0x0685",
		                                       &ven, &dev),
		      0);
	}
#endif

	/* Cleanup temp files */
	{
		char cmd[600];
		snprintf(cmd, sizeof cmd, "rm -rf '%s'", root);
		(void)system(cmd);
	}
}

static unsigned crash_mock_launches;

static int crash_mock_upload(void **handle, const struct ctil_gpu_launch_req *req)
{
	(void)req;
	*handle = (void *)1;
	return 1;
}

static int crash_mock_launch(void *handle, const struct ctil_gpu_launch_req *req)
{
	(void)handle;
	(void)req;
	crash_mock_launches++;
	/* Hold gpu_lock() across the crash to verify gpu_crash_recover() unwinds g_gpu_mu cleanly. */
	gpu_lock();
	raise(SIGSEGV);
	gpu_unlock();
	return 0;
}

static void crash_cpu_fn(void *ctx, uint32_t i)
{
	uint32_t *out = (uint32_t *)ctx;
	out[i] = i * 3u + 7u;
}

#if defined(CTIL_HAVE_GPU_CRASH_GUARD) && !defined(CTIL_NO_GPU) && !defined(__xspe_cc__) && defined(CTIL_HAVE_VULKAN_H)
static unsigned stuck_vk_teardown_calls;
static int stuck_atexit_pipe_w = -1;
static VkResult VKAPI_CALL stuck_trap_idle(VkDevice d)
{
	(void)d;
	stuck_vk_teardown_calls++;
	return VK_SUCCESS;
}

static void VKAPI_CALL stuck_trap_destroy_dev(VkDevice d, const VkAllocationCallbacks *a)
{
	(void)d;
	(void)a;
	stuck_vk_teardown_calls++;
}

static void VKAPI_CALL stuck_trap_destroy_inst(VkInstance inst, const VkAllocationCallbacks *a)
{
	(void)inst;
	(void)a;
	stuck_vk_teardown_calls++;
}

static void stuck_atexit_canary(void)
{
	if (stuck_atexit_pipe_w >= 0) {
		char b = 'X';
		ssize_t wr = write(stuck_atexit_pipe_w, &b, 1);
		(void)wr;
	}
}
#endif

/* Verify that a fatal signal (SIGSEGV) inside GPU dispatch is caught, logs a clear message,
 * falls back that exact batch to CPU, disables GPU for subsequent batches, and does NOT swallow
 * non-GPU crashes after GPU dispatch returns. */
static void test_gpu_crash_fallback(void)
{
#if defined(CTIL_HAVE_GPU_CRASH_GUARD) && !defined(CTIL_NO_GPU) && !defined(__xspe_cc__) && defined(CTIL_HAVE_VULKAN_H)
	static const uint32_t dummy_code[4] = {1u, 2u, 3u, 4u};
	static const struct ctil_gpu_backend_ops crash_ops = {
		"mock_crash",
		crash_mock_upload,
		crash_mock_launch,
		NULL,
		NULL,
		NULL
	};
	struct ctil_gpu_kernel_blob blob;
	struct ctil_gpu_kernel_desc kd;
	uint32_t out[64];
	char errbuf[1024];
	int pipefd[2], saved_stderr, st = 0;
	uint32_t i;
	pid_t pid;
	ssize_t r;

	memset(&blob, 0, sizeof blob);
	blob.backend = "mock_crash";
	blob.code = dummy_code;
	blob.code_bytes = sizeof dummy_code;

	memset(&kd, 0, sizeof kd);
	kd.blobs = &blob;
	kd.nblobs = 1u;
	kd.ops_per_item = 1000u;

	ctil_gpu_register_backend(&crash_ops);
	gpu_lock();
	gpu_stuck_reset();
	g_gpu_fallback_logged = 0;
	g_vk.probed = 1;
	g_vk.nslots = 1;
	g_vk.nprobes = 1;
	memset(&g_vk.slots[0], 0, sizeof g_vk.slots[0]);
	memset(&g_vk.probes[0], 0, sizeof g_vk.probes[0]);
	g_vk.slots[0].index = 0;
	g_vk.slots[0].backend = "mock_crash";
	g_vk.slots[0].compute_queues = 1;
	g_vk.slots[0].wg_size = 64;
	g_vk.probes[0].index = 0;
	g_vk.probes[0].ok = 1;
	g_vk.probes[0].wg_size = 64;
	g_vk.probes[0].launch_fs = 1;
	g_vk.probes[0].op_fs = 1;
	g_vk.probes[0].lane_fs = 1;
	gpu_unlock();

	ctil_gpu_force_gpu(1);
	crash_mock_launches = 0;
	memset(out, 0, sizeof out);
	errbuf[0] = '\0';

	if (pipe(pipefd) == 0) {
		fflush(stderr);
		saved_stderr = dup(STDERR_FILENO);
		dup2(pipefd[1], STDERR_FILENO);
		close(pipefd[1]);
		ctil_gpu_for(crash_cpu_fn, out, 64u, &kd, 0, 0, 0);
		fflush(stderr);
		dup2(saved_stderr, STDERR_FILENO);
		close(saved_stderr);
		r = read(pipefd[0], errbuf, sizeof(errbuf) - 1);
		if (r > 0)
			errbuf[r] = '\0';
		close(pipefd[0]);
	} else {
		ctil_gpu_for(crash_cpu_fn, out, 64u, &kd, 0, 0, 0);
	}

	check("crash-fb", "mock launched once", crash_mock_launches, 1);
	check("crash-fb", "g_vk_stuck set", (unsigned)ctil_gpu_is_stuck(), 1);
#if (defined(__unix__) || defined(__APPLE__)) && !defined(__DJGPP__) && !defined(__MSDOS__) && !defined(CTIL_NO_POOL)
	check("crash-fb", "gpu_lock depth unwound to 0", (unsigned)g_gpu_lock_depth, 0);
#endif
	/* Verify g_gpu_mu was actually unlocked by acquiring and releasing it without deadlock */
	gpu_lock();
	gpu_unlock();
	check("crash-fb", "stderr names SIGSEGV", strstr(errbuf, "SIGSEGV") != NULL, 1);
	check("crash-fb", "stderr names falling back to CPU", strstr(errbuf, "falling back to CPU") != NULL, 1);
	for (i = 0; i < 64u; i++) {
		if (out[i] != i * 3u + 7u) {
			check("crash-fb", "cpu fallback output intact", out[i], i * 3u + 7u);
			break;
		}
	}

	/* The first crash can precede the shared table. Mapping it must preserve the failure. */
	check("crash-fb", "signal blocks all slots", (unsigned)gpu_all_stuck(), 1);
	ctil_gpu_prepare_fork();
	check("crash-fb", "still blocked after mapping", (unsigned)gpu_all_stuck(), 1);
	/* Second batch must go straight to CPU without re-invoking crashed GPU backend */
	memset(out, 0, sizeof out);
	ctil_gpu_for(crash_cpu_fn, out, 64u, &kd, 0, 0, 0);
	check("crash-fb", "second batch did not re-invoke crashed GPU", crash_mock_launches, 1);
	check("crash-fb", "second batch ran on CPU", out[63], 63u * 3u + 7u);

	/* Non-GPU crash after ctil_gpu_for returns must NOT be caught (handlers restored!) */
	pid = fork();
	if (pid == 0) {
		raise(SIGSEGV);
		_exit(0);
	}
	if (pid > 0 && waitpid(pid, &st, 0) == pid)
		check("crash-fb", "non-GPU SIGSEGV still terminates child",
		      (unsigned)(WIFSIGNALED(st) && WTERMSIG(st) == SIGSEGV), 1);
	else
		check("crash-fb", "forked crash check ran", 0, 1);

	/* Stuck teardown & exit safety: when g_vk_stuck == 1, vk_devs_close_locked() makes 0 Vulkan
	 * teardown calls and _Exit(0) skips registered atexit handlers (no loader/ICD destructors). */
	check("crash-fb", "ctil_gpu_is_stuck() == 1", (unsigned)ctil_gpu_is_stuck(), 1);
	stuck_vk_teardown_calls = 0;
	gpu_lock();
	g_vk.vs_open = 1;
	g_vk.vs.inst = (VkInstance)(uintptr_t)1;
	g_vk.vs.destroy = stuck_trap_destroy_inst;
	g_vk.devs[0].dev = (VkDevice)(uintptr_t)1;
	g_vk.devs[0].d_idle = stuck_trap_idle;
	g_vk.devs[0].d_destroy = stuck_trap_destroy_dev;
	vk_devs_close_locked();
	gpu_unlock();
	check("crash-fb", "vk_devs_close_locked skips all Vulkan calls when stuck", stuck_vk_teardown_calls, 0);
	check("crash-fb", "vk_devs_close_locked cleared vs_open", (unsigned)g_vk.vs_open, 0);
	check("crash-fb", "vk_devs_close_locked cleared dev handle", g_vk.devs[0].dev == VK_NULL_HANDLE, 1);

	{
		int apipe[2];
		if (pipe(apipe) == 0) {
			pid = fork();
			if (pid == 0) {
				close(apipe[0]);
				stuck_atexit_pipe_w = apipe[1];
				atexit(stuck_atexit_canary);
				if (ctil_gpu_is_stuck()) {
					fflush(NULL);
					_Exit(0);
				}
				exit(1);
			}
			close(apipe[1]);
			if (pid > 0 && waitpid(pid, &st, 0) == pid) {
				char canary = 0;
				ssize_t got = read(apipe[0], &canary, 1);
				check("crash-fb", "stuck _Exit child exited 0",
				      (unsigned)(WIFEXITED(st) && WEXITSTATUS(st) == 0), 1);
				check("crash-fb", "stuck _Exit skipped atexit handler", (unsigned)(got == 0), 1);
			} else {
				check("crash-fb", "stuck _Exit child ran", 0, 1);
			}
			close(apipe[0]);
		}
	}

	ctil_gpu_force_gpu(0);
	{
		char bad[64];
		(void)ctil_gpu_backends("all", bad, sizeof bad);
	}
	gpu_lock();
	gpu_stuck_reset();
	g_gpu_fallback_logged = 0;
	g_vk.probed = 0;
	g_vk.nslots = g_vk.nprobes = 0;
	gpu_unlock();
#endif
}

#ifdef CTIL_HAVE_GPU_STUCK_SHM
#if !defined(CTIL_NO_GPU) && !defined(__xspe_cc__) && defined(CTIL_HAVE_VULKAN_H)
static VkResult VKAPI_CALL mock_vk_wait_timeout(VkDevice dev, uint32_t n, const VkFence *fences, VkBool32 all,
                                                uint64_t timeout)
{
	(void)dev;
	(void)n;
	(void)fences;
	(void)all;
	(void)timeout;
	return VK_TIMEOUT;
}
#endif

static unsigned count_substr(const char *hay, const char *needle)
{
	unsigned n = 0;
	size_t nlen = strlen(needle);
	const char *p = hay;
	if (nlen == 0)
		return 0;
	while ((p = strstr(p, needle)) != NULL) {
		n++;
		p += nlen;
	}
	return n;
}
#endif

static void test_gpu_stuck_shm_cross_fork(void)
{
#ifdef CTIL_HAVE_GPU_STUCK_SHM
	int go_c2[2], err_pipe[2], fb_pipe[2], st1 = 0, st2 = 0, st3 = 0, st4 = 0;
	pid_t p1, p2, p3, p4;
	char errbuf[2048], fbbuf[1024];
	ssize_t nr;
#if !defined(CTIL_NO_GPU) && !defined(__xspe_cc__) && defined(CTIL_HAVE_VULKAN_H)
	struct ctil_gpu_slot sl;
	struct ctil_gpu_probe pr;
	struct ctil_cpu_probe cp;
#endif

	ctil_gpu_prepare_fork();
	gpu_lock();
	gpu_stuck_reset();
	g_gpu_fallback_logged = 0;
#if !defined(CTIL_NO_GPU) && !defined(__xspe_cc__) && defined(CTIL_HAVE_VULKAN_H)
	g_vk.probed = 1;
	g_vk.nslots = 2;
	g_vk.nprobes = 2;
	memset(g_vk.slots, 0, sizeof g_vk.slots);
	memset(g_vk.probes, 0, sizeof g_vk.probes);
	g_vk.slots[0].index = 0;
	g_vk.slots[0].backend = "vk";
	g_vk.slots[0].vendor_id = 0x8086u;
	g_vk.slots[0].device_id = 0x3e98u;
	g_vk.slots[0].compute_queues = 1;
	g_vk.slots[0].wg_size = 64;
	g_vk.probes[0].index = 0;
	g_vk.probes[0].ok = 1;
	g_vk.probes[0].wg_size = 64;
	g_vk.probes[0].launch_fs = 1;
	g_vk.probes[0].op_fs = 1;
	g_vk.probes[0].lane_fs = 1;

	g_vk.slots[1].index = 1;
	g_vk.slots[1].backend = "vk";
	g_vk.slots[1].vendor_id = 0x1002u;
	g_vk.slots[1].device_id = 0x73ffu;
	g_vk.slots[1].compute_queues = 1;
	g_vk.slots[1].wg_size = 64;
	g_vk.probes[1].index = 1;
	g_vk.probes[1].ok = 1;
	g_vk.probes[1].wg_size = 64;
	g_vk.probes[1].launch_fs = 2;
	g_vk.probes[1].op_fs = 2;
	g_vk.probes[1].lane_fs = 2;
#endif
	gpu_unlock();

	gpu_vk_note_known(0x8086u, 0x3e98u);
	gpu_vk_note_known(0x1002u, 0x73ffu);
	check("stuck-shm", "8086:3e98 initially healthy", (unsigned)gpu_dev_is_stuck(0x8086u, 0x3e98u), 0);
	check("stuck-shm", "1002:73ff initially healthy", (unsigned)gpu_dev_is_stuck(0x1002u, 0x73ffu), 0);
	check("stuck-shm", "not all vk stuck initially", (unsigned)gpu_all_vk_stuck(), 0);
#if !defined(CTIL_NO_GPU) && !defined(__xspe_cc__) && defined(CTIL_HAVE_VULKAN_H)
	if (gpudisp_get_cached_slot(NULL, 64u, 100u, 256u, &sl, &pr, &cp))
		check("stuck-shm", "initially picks cheaper slot 0 (8086:3e98)", sl.index, 0);
#endif

	if (pipe(go_c2) != 0 || pipe(err_pipe) != 0) {
		check("stuck-shm", "pipes created", 0, 1);
		return;
	}

	/* Fork child #1 and sibling child #2 BEFORE any timeout occurs. */
	p1 = fork();
	if (p1 == 0) {
		close(go_c2[0]);
		close(err_pipe[0]);
		dup2(err_pipe[1], STDERR_FILENO);
		close(err_pipe[1]);
#if !defined(CTIL_NO_GPU) && !defined(__xspe_cc__) && defined(CTIL_HAVE_VULKAN_H)
		{
			VkFence fake_fence = VK_NULL_HANDLE;
			VkResult vr = vk_wait(mock_vk_wait_timeout, VK_NULL_HANDLE, &fake_fence, 0x8086u, 0x3e98u);
			if (vr != VK_TIMEOUT)
				_exit(10);
		}
#else
		{
			int other = 0;
			if (gpu_stuck_mark_dev(0x8086u, 0x3e98u, &other))
				fprintf(stderr, "ctil: GPU 8086:3e98 did not answer within 5.0 s: skipping it\n");
		}
#endif
		fflush(stderr);
		{
			char okb = '1';
			ssize_t w = write(go_c2[1], &okb, 1);
			(void)w;
		}
		close(go_c2[1]);
		if (!gpu_dev_is_stuck(0x8086u, 0x3e98u) || gpu_dev_is_stuck(0x1002u, 0x73ffu) ||
		    !ctil_gpu_is_stuck())
			_exit(11);
		_exit(0);
	}

	p2 = fork();
	if (p2 == 0) {
		char b = 0;
		ssize_t r;
		close(go_c2[1]);
		close(err_pipe[0]);
		dup2(err_pipe[1], STDERR_FILENO);
		close(err_pipe[1]);
		r = read(go_c2[0], &b, 1);
		close(go_c2[0]);
		if (r != 1 || b != '1')
			_exit(20);
		if (!gpu_dev_is_stuck(0x8086u, 0x3e98u))
			_exit(21);
		if (gpu_dev_is_stuck(0x1002u, 0x73ffu))
			_exit(22);
		if (gpu_all_vk_stuck())
			_exit(23);
		if (ctil_gpu_is_stuck())
			_exit(24);
#if !defined(CTIL_NO_GPU) && !defined(__xspe_cc__) && defined(CTIL_HAVE_VULKAN_H)
		if (!gpudisp_get_cached_slot(NULL, 64u, 100u, 256u, &sl, &pr, &cp) || sl.index != 1 ||
		    sl.vendor_id != 0x1002u || sl.device_id != 0x73ffu)
			_exit(25);
		{
			VkFence fake_fence = VK_NULL_HANDLE;
			(void)vk_wait(mock_vk_wait_timeout, VK_NULL_HANDLE, &fake_fence, 0x8086u, 0x3e98u);
		}
#else
		{
			int other = 0;
			if (gpu_stuck_mark_dev(0x8086u, 0x3e98u, &other))
				_exit(26);
		}
#endif
		fflush(stderr);
		_exit(0);
	}

	close(go_c2[0]);
	close(go_c2[1]);
	close(err_pipe[1]);
	(void)waitpid(p1, &st1, 0);
	(void)waitpid(p2, &st2, 0);
	memset(errbuf, 0, sizeof errbuf);
	nr = read(err_pipe[0], errbuf, sizeof(errbuf) - 1);
	if (nr > 0)
		errbuf[nr] = '\0';
	close(err_pipe[0]);

	check("stuck-shm", "child #1 exited 0", (unsigned)(WIFEXITED(st1) && WEXITSTATUS(st1) == 0), 1);
	check("stuck-shm", "sibling child #2 exited 0 (saw stuck 8086:3e98, picked healthy 1002:73ff)",
	      (unsigned)(WIFEXITED(st2) && WEXITSTATUS(st2) == 0), 1);
	check("stuck-shm", "parent sees 8086:3e98 stuck", (unsigned)gpu_dev_is_stuck(0x8086u, 0x3e98u), 1);
	check("stuck-shm", "parent sees 1002:73ff healthy", (unsigned)gpu_dev_is_stuck(0x1002u, 0x73ffu), 0);
	check("stuck-shm", "parent sees not all vk stuck", (unsigned)gpu_all_vk_stuck(), 0);
	check("stuck-shm", "timeout logged exactly once across child #1 + sibling #2",
	      count_substr(errbuf, "did not answer within"), 1);

	/* Newly forked child #3 (subsequent bulk section) sees 8086:3e98 stuck immediately,
	 * then marks 1002:73ff stuck too so all known Vulkan GPUs are poisoned. */
	p3 = fork();
	if (p3 == 0) {
		int other = 0;
		if (!gpu_dev_is_stuck(0x8086u, 0x3e98u) || gpu_dev_is_stuck(0x1002u, 0x73ffu))
			_exit(30);
#if !defined(CTIL_NO_GPU) && !defined(__xspe_cc__) && defined(CTIL_HAVE_VULKAN_H)
		if (!gpudisp_get_cached_slot(NULL, 64u, 100u, 256u, &sl, &pr, &cp) || sl.index != 1)
			_exit(31);
#endif
		if (!gpu_stuck_mark_dev(0x1002u, 0x73ffu, &other) || other != 0)
			_exit(32);
		_exit(0);
	}
	(void)waitpid(p3, &st3, 0);
	check("stuck-shm", "child #3 exited 0 (inherited stuck table + poisoned 1002:73ff)",
	      (unsigned)(WIFEXITED(st3) && WEXITSTATUS(st3) == 0), 1);
	check("stuck-shm", "parent sees all known vk GPUs stuck", (unsigned)gpu_all_vk_stuck(), 1);
#if !defined(CTIL_NO_GPU) && !defined(__xspe_cc__) && defined(CTIL_HAVE_VULKAN_H)
	check("stuck-shm", "parent gpudisp_get_cached_slot returns 0 when all GPUs stuck",
	      (unsigned)gpudisp_get_cached_slot(NULL, 64u, 100u, 256u, &sl, &pr, &cp), 0);
#endif

	/* Cross-fork fallback log deduplication: parent + newly forked child #4 log at most once. */
	if (pipe(fb_pipe) == 0) {
		int saved_err;
		fflush(stderr);
		saved_err = dup(STDERR_FILENO);
		dup2(fb_pipe[1], STDERR_FILENO);
		close(fb_pipe[1]);
		gpu_log_fallback_once("GPU backend dispatch failed");
		fflush(stderr);
		p4 = fork();
		if (p4 == 0) {
			close(fb_pipe[0]);
			g_gpu_fallback_logged = 0; /* simulate fresh child that hasn't logged locally */
			gpu_log_fallback_once("GPU backend dispatch failed");
			fflush(stderr);
			_exit(0);
		}
		(void)waitpid(p4, &st4, 0);
		dup2(saved_err, STDERR_FILENO);
		close(saved_err);
		memset(fbbuf, 0, sizeof fbbuf);
		nr = read(fb_pipe[0], fbbuf, sizeof(fbbuf) - 1);
		if (nr > 0)
			fbbuf[nr] = '\0';
		close(fb_pipe[0]);
		check("stuck-shm", "fallback logged exactly once across parent + child #4",
		      count_substr(fbbuf, "GPU dispatch fallback to CPU"), 1);
	}

	/* Simultaneous race: 4 forked children mark same (0x8086, 0x3e98) at once; exactly 1 wins log. */
	{
		int barrier[2], res_pipe[2], k, winners = 0;
		pid_t kids[4];
		gpu_stuck_reset();
		gpu_vk_note_known(0x8086u, 0x3e98u);
		if (pipe(barrier) == 0 && pipe(res_pipe) == 0) {
			for (k = 0; k < 4; k++) {
				kids[k] = fork();
				if (kids[k] == 0) {
					char b = 0;
					int other = 0, won;
					close(barrier[1]);
					close(res_pipe[0]);
					ssize_t rr = read(barrier[0], &b, 1);
					ssize_t ww;
					(void)rr;
					close(barrier[0]);
					won = gpu_stuck_mark_dev(0x8086u, 0x3e98u, &other);
					b = won ? '1' : '0';
					ww = write(res_pipe[1], &b, 1);
					(void)ww;
					close(res_pipe[1]);
					_exit(0);
				}
			}
			close(barrier[0]);
			close(barrier[1]); /* release all 4 children simultaneously */
			close(res_pipe[1]);
			for (k = 0; k < 4; k++) {
				char b = 0;
				if (read(res_pipe[0], &b, 1) == 1 && b == '1')
					winners++;
			}
			close(res_pipe[0]);
			for (k = 0; k < 4; k++)
				(void)waitpid(kids[k], NULL, 0);
			check("stuck-shm", "4-way concurrent hang yields exactly 1 log winner", (unsigned)winners, 1);
			check("stuck-shm", "parent sees 8086:3e98 stuck after 4-way race",
			      (unsigned)gpu_dev_is_stuck(0x8086u, 0x3e98u), 1);
		}
	}

	gpu_lock();
	gpu_stuck_reset();
	g_gpu_fallback_logged = 0;
#if !defined(CTIL_NO_GPU) && !defined(__xspe_cc__) && defined(CTIL_HAVE_VULKAN_H)
	g_vk.probed = 0;
	g_vk.nslots = g_vk.nprobes = 0;
#endif
	gpu_unlock();
#endif
}

static void test_batch(void)
{
	ctil_gpu_limits(0, 1000);
	check("batch", "no proposals", ctil_gpu_batch(0, 0), 0);
	check("batch", "CPU takes the tail", ctil_gpu_batch(1, 4000), 4000);
	g_batch_ns = 2000;
	check("batch", "slow submission", ctil_gpu_batch(100, 4000), 50);
	check("batch", "time consumed once", ctil_gpu_batch(50, 4000), 4000);
	g_batch_ns = 500;
	check("batch", "fast submission", ctil_gpu_batch(100, 4000), 200);
	g_batch_ns = 1;
	check("batch", "bounded growth", ctil_gpu_batch(10, 4000), 40);
	g_batch_ns = 500;
	check("batch", "last part", ctil_gpu_batch(100, 17), 17);
	g_batch_ns = UINT64_MAX;
	check("batch", "always advance", ctil_gpu_batch(1, 2), 1);
	ctil_gpu_limits(0, 0);
}

#if defined(CTIL_HAVE_GPU_CRASH_GUARD) && defined(CTIL_HAVE_VULKAN_H)
static void fake_cache_abort(void) {}
static volatile int compiler_entered;
static VkResult VKAPI_CALL fake_module(VkDevice d, const VkShaderModuleCreateInfo *ci,
                                       const VkAllocationCallbacks *a, VkShaderModule *sm)
{
	(void)d; (void)ci; (void)a;
	*sm = (VkShaderModule)(uintptr_t)1;
	return VK_SUCCESS;
}

static VkResult VKAPI_CALL stuck_compiler(VkDevice d, VkPipelineCache cache, uint32_t n,
                                          const VkComputePipelineCreateInfo *ci,
                                          const VkAllocationCallbacks *a, VkPipeline *result)
{
	(void)d; (void)cache; (void)n; (void)ci; (void)a; (void)result;
	gpu_atomic_store_i(&compiler_entered, 1);
	for (;;)
		pause();
}

static VkResult VKAPI_CALL fast_compiler(VkDevice d, VkPipelineCache cache, uint32_t n,
                                         const VkComputePipelineCreateInfo *ci,
                                         const VkAllocationCallbacks *a, VkPipeline *result)
{
	(void)d; (void)cache; (void)a;
	if (n != 1 || !ci->stage.pSpecializationInfo ||
	    *(const uint32_t *)ci->stage.pSpecializationInfo->pData != 64)
		return VK_ERROR_INITIALIZATION_FAILED;
	*result = (VkPipeline)(uintptr_t)2;
	return VK_SUCCESS;
}

/* A different kernel can finish even with the first compiler stuck. */
static int other_kernel(struct vk_slot_dev *sd)
{
	const uint32_t words[] = {1, 2, 3, 4, 6};
	VkPipeline pipe;
	int lost = 0;
	sd->d_ccp = fast_compiler;
	ctil_gpu_limits(0, 0);
	do {
		vk_compiling = 0;
		pipe = vk_get_pipeline_locked(sd, words, 5, 64, &lost);
		if (!pipe && !vk_compiling)
			return 0;
		sched_yield();
	} while (!pipe);
	if (lost || !vk_compile_ns || pipe != (VkPipeline)(uintptr_t)2)
		return 0;
	vk_compile_ns = 0;
	return vk_get_pipeline_locked(sd, words, 5, 64, &lost) == pipe && !vk_compile_ns;
}

/* The child owns the never-returning driver. A synchronous call or a join
 * before exit trips its alarm. No Vulkan loader or physical GPU is involved. */
static void test_pipeline_pending(void)
{
	int fds[2], st;
	char log[2048] = {0};
	if (pipe(fds))
		abort();
	pid_t pid = fork();
	if (!pid) {
		struct vk_slot_dev *sd = &g_vk.devs[0];
		static const uint32_t code[] = {1, 2, 3, 4, 5};
		struct ctil_gpu_kernel_blob blob = {0};
		struct ctil_gpu_kernel_desc kd = {0};
		uint32_t out[64] = {0}, expected[64] = {0};
		close(fds[0]);
		dup2(fds[1], STDERR_FILENO);
		close(fds[1]);
		alarm(5);
		gpu_stuck_reset();
		g_vk.probed = g_vk.nslots = g_vk.nprobes = 1;
		g_vk.slots[0] = (struct ctil_gpu_slot){.backend = "vk", .compute_queues = 1, .wg_size = 64};
		g_vk.probes[0] = (struct ctil_gpu_probe){.ok = 1, .wg_size = 64, .launch_fs = 1, .op_fs = 1, .lane_fs = 1};
		sd->ready = 1;
		sd->vendor_id = 0xabcd;
		sd->device_id = 0x1234;
		sd->d_csm = fake_module;
		sd->d_ccp = stuck_compiler;
		blob.backend = "vk";
		blob.code = code;
		blob.code_bytes = sizeof code;
		kd.blobs = &blob;
		kd.nblobs = 1;
		kd.ops_per_item = 1000;
		ctil_gpu_force_gpu(1);
		ctil_gpu_limits(1, 0);
		ctil_engine_par_for(crash_cpu_fn, expected, 64);
		ctil_gpu_for(crash_cpu_fn, out, 64, &kd, 0, 0, 0);
		if (vk_budget_ns != g_gpu_wait_ns || memcmp(expected, out, sizeof out) || !sd->pipes[0].job)
			_exit(2);
		while (!gpu_atomic_load_i(&compiler_entered))
			sched_yield();
		memset(out, 0, sizeof out);
		ctil_gpu_for(crash_cpu_fn, out, 64, &kd, 0, 0, 0);
		if (memcmp(expected, out, sizeof out) || sd->pipe_next != 1 || ctil_gpu_is_stuck())
			_exit(3);
		if (!other_kernel(sd))
			_exit(5);
#ifdef GPU_FORKS
		/* The parent still has a driver thread. Its child has none. */
		if (!gpu_fork_guard_locked())
			_exit(6);
		sd->dev = (VkDevice)(uintptr_t)1;
		g_vk.vs_open = 1;
		pid_t child = fork();
		if (!child)
			_exit(ctil_gpu_compile_pending() || sd->ready);
		int status;
		if (child < 0 || waitpid(child, &status, 0) != child || !WIFEXITED(status) || WEXITSTATUS(status))
			_exit(7);
#endif
		ctil_gpu_finish_exit(0, fake_cache_abort);
		_exit(4);
	}
	close(fds[1]);
	if (pid < 0 || waitpid(pid, &st, 0) != pid)
		abort();
	ssize_t got = read(fds[0], log, sizeof log - 1);
	close(fds[0]);
	check("pipeline", "two CPU-identical batches and prompt exit", WIFEXITED(st) ? WEXITSTATUS(st) : 255, 0);
	check("pipeline", "one slow kernel warning", got > 0 ? count_substr(log, "Vulkan pipeline kernel") : 0, 1);
	check("pipeline", "device named", strstr(log, "abcd:1234") != NULL, 1);
}
#endif

int main(void)
{
#if defined(CTIL_HAVE_GPU_CRASH_GUARD) && defined(CTIL_HAVE_VULKAN_H)
	test_pipeline_pending();
#endif
	test_batch();
	test_parser();
	test_mock_sysfs_and_icd();
	test_gpu_crash_fallback();
	test_gpu_stuck_shm_cross_fork();
	if (failed)
		return 1;
	puts("ok");
	return 0;
}
