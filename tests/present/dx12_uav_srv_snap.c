/* dx12_uav_srv_snap.c - live D3D12 debug-layer test for SRV+UAV snapshot geom query & full-subresource copy.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifndef COBJMACROS
#define COBJMACROS
#endif
#include <windows.h>
#include <d3dcommon.h>

#include "dx12.h"
#include "setting.h"

typedef HRESULT(WINAPI *pfn_d3d_compile)(LPCVOID, SIZE_T, LPCSTR, const D3D_SHADER_MACRO *, ID3DInclude *, LPCSTR,
	LPCSTR, UINT, UINT, ID3DBlob **, ID3DBlob **);

/* Use the detile root signature and 256-byte row pitch for one 4x4 RGBA8 tile. */
static uint64_t make_copy_pso(void)
{
	static const char cs_src[] =
		"cbuffer C : register(b0) { uint4 val; };\n"
		"RWByteAddressBuffer detile : register(u1);\n"
		"[numthreads(4, 4, 1)]\n"
		"void main(uint3 pos : SV_DispatchThreadID) {\n"
		"  detile.Store(512 + pos.y * 256 + pos.x * 4, val.x + pos.y * 4 + pos.x);\n"
		"}\n";
	HMODULE d3dcomp;
	pfn_d3d_compile compile_fn;
	ID3DBlob *cs_blob = NULL, *err_blob = NULL;
	uint64_t pso = 0;

	d3dcomp = LoadLibraryExW(L"d3dcompiler_47.dll", NULL, LOAD_LIBRARY_SEARCH_SYSTEM32);
	if (!d3dcomp)
		return 0;
	compile_fn = (pfn_d3d_compile)(uintptr_t)GetProcAddress(d3dcomp, "D3DCompile");
	if (!compile_fn) {
		FreeLibrary(d3dcomp);
		return 0;
	}
	if (FAILED(compile_fn(cs_src, sizeof(cs_src) - 1u, "detile_copy.hlsl", NULL, NULL, "main", "cs_5_0", 0u, 0u,
			      &cs_blob, &err_blob))) {
		if (err_blob) {
			fprintf(stderr, "%s\n", (const char *)ID3D10Blob_GetBufferPointer(err_blob));
			ID3D10Blob_Release(err_blob);
		}
		FreeLibrary(d3dcomp);
		return 0;
	}
	if (err_blob)
		ID3D10Blob_Release(err_blob);
	pso = CTIL_N(host_dx12p_detile_pso)((uint64_t)(uintptr_t)ID3D10Blob_GetBufferPointer(cs_blob),
					    (uint32_t)ID3D10Blob_GetBufferSize(cs_blob));
	ID3D10Blob_Release(cs_blob);
	FreeLibrary(d3dcomp);
	return pso;
}

const struct ctil_state_var CTIL_N(state)[] = { { NULL, NULL, 0 } };

#define CHECK(cond) do { \
	if (!(cond)) { \
		fprintf(stderr, "FAIL %s:%d: %s\n", __FILE__, __LINE__, #cond); \
		CTIL_N(host_dx12p_close)(); \
		exit(1); \
	} \
} while (0)

void CTIL_N(main)(void)
{
	Dx12ClearValue cv;
	uint32_t img_r, snap_img, src_m, dst_m, src_3d, dst_3d;
	uint32_t geom[7];
	uint32_t px;
	uint64_t cl, rtv;
	float rgba[4] = { 1.0f, 0.0f, 0.0f, 1.0f };
	int32_t rc, errs;

	CHECK(CTIL_N(setting_put)("DX12_DEBUG", NULL, "1") == 0);
	rc = CTIL_N(host_dx12p_open)(64u, 64u, 2u);
	if (rc != 0) {
		printf("SKIP: no D3D12 adapter (rc=%d)\n", (int)rc);
		return;
	}

	CHECK(CTIL_N(host_dx12_debug_active)() != 0u);

	/* 1) 2D render target -> snapshot copy + readback parity + 0 D3D12 debug errors. */
	cv.format = DX12_FORMAT_R8G8B8A8_UNORM;
	cv.color[0] = 1.0f; cv.color[1] = 0.0f; cv.color[2] = 0.0f; cv.color[3] = 1.0f;
	img_r = CTIL_N(host_dx12p_image_clear)(64u, 64u, DX12_FORMAT_R8G8B8A8_UNORM, &cv);
	CHECK(img_r != 0u);
	cl = CTIL_N(host_dx12p_frame_begin)();
	CHECK(cl != 0u);
	rtv = CTIL_N(host_dx12p_image_view)(img_r);
	CHECK(rtv != 0u);
	CTIL_N(host_dx12p_image_use)(img_r, 0u);
	CTIL_N(host_dx12_cmd_clear_render_target_view)(cl, rtv, (uint64_t)(uintptr_t)rgba, 0u, 0u);

	CHECK(CTIL_N(host_dx12p_image_geom)(img_r, geom) == 1u);
	CHECK(geom[0] == 64u && geom[1] == 64u && geom[2] == 1u &&
	      geom[3] == 1u && geom[4] == 1u && geom[5] == DX12_FORMAT_R8G8B8A8_UNORM);

	snap_img = CTIL_N(host_dx12p_texture)(geom[0], geom[1], geom[2], geom[3], geom[4], geom[5], geom[6]);
	CHECK(snap_img != 0u);
	CHECK(CTIL_N(host_dx12p_copy_image_all)(snap_img, img_r) == 1u);
	CHECK(CTIL_N(host_dx12p_read_image)(snap_img, 64u, 64u, 0u, 4u) == 0);
	CTIL_N(host_dx12p_frame_end)(0u);
	CTIL_N(host_dx12p_wait)();
	px = CTIL_N(host_dx12p_get)(0u, 4u);
	CHECK(px == 0xFF0000FFu);

	/* 2) Multi-mip, multi-layer 2D array full-subresource copy. */
	src_m = CTIL_N(host_dx12p_texture)(32u, 32u, 1u, 2u, 2u, DX12_FORMAT_R8G8B8A8_UNORM, 0u);
	dst_m = CTIL_N(host_dx12p_texture)(32u, 32u, 1u, 2u, 2u, DX12_FORMAT_R8G8B8A8_UNORM, 0u);
	CHECK(src_m != 0u && dst_m != 0u);
	CHECK(CTIL_N(host_dx12p_image_geom)(src_m, geom) == 1u);
	CHECK(geom[0] == 32u && geom[1] == 32u && geom[2] == 1u && geom[3] == 2u && geom[4] == 2u);
	CHECK(CTIL_N(host_dx12p_copy_image_all)(dst_m, src_m) == 1u);

	/* 3) 3D texture full-subresource copy. */
	src_3d = CTIL_N(host_dx12p_texture)(8u, 8u, 4u, 1u, 1u, DX12_FORMAT_R8G8B8A8_UNORM, 2u);
	dst_3d = CTIL_N(host_dx12p_texture)(8u, 8u, 4u, 1u, 1u, DX12_FORMAT_R8G8B8A8_UNORM, 2u);
	CHECK(src_3d != 0u && dst_3d != 0u);
	CHECK(CTIL_N(host_dx12p_image_geom)(src_3d, geom) == 1u);
	CHECK(geom[0] == 8u && geom[1] == 8u && geom[2] == 4u && geom[3] == 1u && geom[4] == 1u && (geom[6] & 2u));
	CHECK(CTIL_N(host_dx12p_copy_image_all)(dst_3d, src_3d) == 1u);

	/* 4) Mismatched geometry & non-UAV source must be refused cleanly. */
	CHECK(CTIL_N(host_dx12p_copy_image_all)(snap_img, src_m) == 0u);
	CHECK(CTIL_N(host_dx12p_copy_image_all)(snap_img, snap_img) == 0u);
	{
		uint32_t src_nu = CTIL_N(host_dx12p_texture)(16u, 16u, 1u, 6u, 1u, DX12_FORMAT_R8G8B8A8_UNORM, 4u);
		uint32_t dst_nu = CTIL_N(host_dx12p_texture)(16u, 16u, 1u, 6u, 1u, DX12_FORMAT_R8G8B8A8_UNORM, 4u);
		CHECK(src_nu != 0u && dst_nu != 0u);
		CHECK(CTIL_N(host_dx12p_copy_image_all)(dst_nu, src_nu) == 0u);
		CTIL_N(host_dx12p_image_free)(dst_nu);
		CTIL_N(host_dx12p_image_free)(src_nu);
	}

	/* 5) Packed mip-range SRV creation (base_level << 8 | view_levels) across view dimensions + clamping. */
	{
		uint32_t tex2d = CTIL_N(host_dx12p_texture)(16u, 16u, 1u, 1u, 4u, DX12_FORMAT_R8G8B8A8_UNORM, 0u);
		uint32_t tex2da = CTIL_N(host_dx12p_texture)(16u, 16u, 1u, 2u, 4u, DX12_FORMAT_R8G8B8A8_UNORM, 0u);
		uint32_t tex3d = CTIL_N(host_dx12p_texture)(8u, 8u, 8u, 1u, 4u, DX12_FORMAT_R8G8B8A8_UNORM, 2u);
		uint32_t texcube = CTIL_N(host_dx12p_texture)(16u, 16u, 1u, 6u, 4u, DX12_FORMAT_R8G8B8A8_UNORM, 4u);
		uint32_t texcubea = CTIL_N(host_dx12p_texture)(16u, 16u, 1u, 12u, 4u, DX12_FORMAT_R8G8B8A8_UNORM, 4u);
		uint32_t s0, s1, s2, s3, s4, s5, s6, s7;
		CHECK(tex2d != 0u && tex2da != 0u && tex3d != 0u && texcube != 0u && texcubea != 0u);
		/* 2D: sub-range (base=1, count=2), clamped count (base=2, count=8), clamped base (base=9, count=2) */
		s0 = CTIL_N(host_dx12p_srv_make)(tex2d, DX12_FORMAT_R8G8B8A8_UNORM, 0u, 0u, (1u << 8) | 2u);
		s1 = CTIL_N(host_dx12p_srv_make)(tex2d, DX12_FORMAT_R8G8B8A8_UNORM, 0u, 0u, (2u << 8) | 8u);
		s2 = CTIL_N(host_dx12p_srv_make)(tex2d, DX12_FORMAT_R8G8B8A8_UNORM, 0u, 0u, (9u << 8) | 2u);
		/* 2DArray, 3D, Cube, CubeArray sub-ranges */
		s3 = CTIL_N(host_dx12p_srv_make)(tex2da, DX12_FORMAT_R8G8B8A8_UNORM, 4u, 0u, (1u << 8) | 2u);
		s4 = CTIL_N(host_dx12p_srv_make)(tex3d, DX12_FORMAT_R8G8B8A8_UNORM, 1u, 0u, (1u << 8) | 2u);
		s5 = CTIL_N(host_dx12p_srv_make)(texcube, DX12_FORMAT_R8G8B8A8_UNORM, 2u, 0u, (1u << 8) | 2u);
		s6 = CTIL_N(host_dx12p_srv_make)(texcubea, DX12_FORMAT_R8G8B8A8_UNORM, 5u, 0u, (1u << 8) | 2u);
		/* 1-level RT with out-of-range base=2, count=4 must clamp cleanly to base=0, count=1 */
		s7 = CTIL_N(host_dx12p_srv_make)(img_r, DX12_FORMAT_R8G8B8A8_UNORM, 0u, 0u, (2u << 8) | 4u);
		CHECK(s0 != 0u && s1 != 0u && s2 != 0u && s3 != 0u && s4 != 0u && s5 != 0u && s6 != 0u && s7 != 0u);
		CTIL_N(host_dx12p_srv_free)(s7);
		CTIL_N(host_dx12p_srv_free)(s6);
		CTIL_N(host_dx12p_srv_free)(s5);
		CTIL_N(host_dx12p_srv_free)(s4);
		CTIL_N(host_dx12p_srv_free)(s3);
		CTIL_N(host_dx12p_srv_free)(s2);
		CTIL_N(host_dx12p_srv_free)(s1);
		CTIL_N(host_dx12p_srv_free)(s0);
		CTIL_N(host_dx12p_image_free)(texcubea);
		CTIL_N(host_dx12p_image_free)(texcube);
		CTIL_N(host_dx12p_image_free)(tex3d);
		CTIL_N(host_dx12p_image_free)(tex2da);
		CTIL_N(host_dx12p_image_free)(tex2d);
	}

	/* 6) 1D texture creation (DX12P_FLAG_1D=32), 1D SRV, and 1D UAV binding with 0 debug errors. */
	{
		uint32_t tex1d = CTIL_N(host_dx12p_texture)(16u, 1u, 1u, 1u, 2u, DX12_FORMAT_R8G8B8A8_UNORM, 32u);
		uint32_t tex1d_bad = CTIL_N(host_dx12p_texture)(16u, 4u, 1u, 1u, 1u, DX12_FORMAT_R8G8B8A8_UNORM, 32u);
		uint32_t tex2d_u = CTIL_N(host_dx12p_texture)(16u, 1u, 1u, 1u, 1u, DX12_FORMAT_R8G8B8A8_UNORM, 0u);
		uint32_t srv1d;
		uint32_t uav_imgs[8] = { 0 };
		uint32_t uav_dims[8] = { 0 };
		Dx12DescriptorRangeDesc rng;
		Dx12RootParamDesc rp[11];
		Dx12RootSignatureDesc rsd;
		uint64_t rs, pso;
		uint32_t i;
		const struct { uint32_t image, level, layer, z; } copies[] = {
			{ src_m,  0u, 0u, 0u }, { src_m,  0u, 1u, 0u },
			{ src_3d, 0u, 0u, 0u }, { src_3d, 0u, 0u, 3u },
			{ src_m,  1u, 1u, 0u }
		};
		CHECK(tex1d != 0u && tex1d_bad == 0u && tex2d_u != 0u);
		CHECK(CTIL_N(host_dx12p_image_geom)(tex1d, geom) == 1u);
		CHECK(geom[0] == 16u && geom[1] == 1u && geom[2] == 1u && geom[3] == 1u && geom[4] == 2u &&
		      (geom[6] & 32u) != 0u);
		srv1d = CTIL_N(host_dx12p_srv_make)(tex1d, DX12_FORMAT_R8G8B8A8_UNORM, 3u, 0u, (0u << 8) | 2u);
		CHECK(srv1d != 0u);
		memset(&rng, 0, sizeof rng);
		rng.range_type = 1u; /* UAV */
		rng.num_descriptors = 16u;
		rng.base_shader_register = 0u;
		memset(rp, 0, sizeof rp);
		for (i = 0; i < 10u; i++) {
			rp[i].parameter_type = 2u; /* CBV */
			rp[i].shader_register = i;
		}
		rp[10].parameter_type = 0u; /* DESCRIPTOR_TABLE */
		rp[10].ranges = &rng;
		rp[10].num_ranges = 1u;
		memset(&rsd, 0, sizeof rsd);
		rsd.parameters = rp;
		rsd.num_parameters = 11u;
		rs = CTIL_N(host_dx12_create_root_signature)(CTIL_N(host_dx12p_device)(), (uint64_t)(uintptr_t)&rsd);
		CHECK(rs != 0u);
		cl = CTIL_N(host_dx12p_frame_begin)();
		CHECK(cl != 0u);
		CTIL_N(host_dx12_cmd_set_compute_root_signature)(cl, rs);
		/* 1D UAV on 1D texture succeeds; mismatched dims (2D on 1D, 1D on 2D) are rejected. */
		uav_imgs[0] = tex1d;
		uav_dims[0] = 1u;
		CHECK(CTIL_N(host_dx12p_cs_bind_uavs)(1u, uav_imgs, uav_dims) == 1);
		uav_dims[0] = 3u;
		CHECK(CTIL_N(host_dx12p_cs_bind_uavs)(1u, uav_imgs, uav_dims) == 0);
		uav_imgs[0] = tex2d_u;
		uav_dims[0] = 1u;
		CHECK(CTIL_N(host_dx12p_cs_bind_uavs)(1u, uav_imgs, uav_dims) == 0);
		uav_dims[0] = 3u;
		CHECK(CTIL_N(host_dx12p_cs_bind_uavs)(1u, uav_imgs, uav_dims) == 1);
		/* 7) Use a real PSO so missing scratch resources cannot mask all five bounds checks. */
		pso = make_copy_pso();
		CHECK(pso != 0u);
		CHECK(CTIL_N(host_dx12p_detile_dispatch_to_tex)(pso, 0u, 64u, 0u, 512u, 1u, 1u,
			src_m, 9u, 0u, 0u, 0u, 0u, 16u, 16u, 1u) == 0u);
		CHECK(CTIL_N(host_dx12p_detile_dispatch_to_tex)(pso, 0u, 64u, 0u, 512u, 1u, 1u,
			src_m, 0u, 2u, 0u, 0u, 0u, 16u, 16u, 1u) == 0u);
		CHECK(CTIL_N(host_dx12p_detile_dispatch_to_tex)(pso, 0u, 64u, 0u, 512u, 1u, 1u,
			src_m, 0u, 0u, 0u, 0u, 0u, 16u, 16u, 2u) == 0u);
		CHECK(CTIL_N(host_dx12p_detile_dispatch_to_tex)(pso, 0u, 64u, 0u, 512u, 1u, 1u,
			src_3d, 0u, 1u, 0u, 0u, 0u, 8u, 8u, 1u) == 0u);
		CHECK(CTIL_N(host_dx12p_detile_dispatch_to_tex)(pso, 0u, 64u, 0u, 512u, 1u, 1u,
			src_3d, 0u, 0u, 0u, 0u, 3u, 8u, 8u, 2u) == 0u);
		/* 8) Write both array layers and the first and last depth slices. A write
		   to mip one must leave mip zero intact. Give each dispatch its own CBV. */
		for (i = 0; i < sizeof copies / sizeof copies[0]; i++) {
			uint32_t cbv = 2048u + i * 256u;
			CTIL_N(host_dx12p_put32)(cbv, 0xff123400u + 16u * i);
			CHECK(CTIL_N(host_dx12p_detile_dispatch_to_tex)(pso, 0u, 64u, cbv, 512u, 1u, 1u,
				copies[i].image, copies[i].level, copies[i].layer, 0u, 0u, copies[i].z, 4u, 4u, 1u) == 1u);
		}
		/* The readback API uses the plane for the array layer or the volume slice at mip zero. */
		for (i = 0; i < 4u; i++) {
			uint32_t plane = copies[i].image == src_3d ? copies[i].z : copies[i].layer;
			CHECK(CTIL_N(host_dx12p_read_image_rect)(copies[i].image, 0u, 0u, 4u, 4u, i * 64u, 4u, plane) == 0);
		}
		/* texdec_init_pool cleanly ends any active render pass before copying LUT pool. */
		CHECK(CTIL_N(host_dx12p_texdec_init_pool)(0u, 256u) == 256u);
		CTIL_N(host_dx12p_frame_end)(0u);
		CTIL_N(host_dx12p_wait)();
		for (i = 0; i < 64u; i++)
			CHECK(CTIL_N(host_dx12p_get)(i * 4u, 4u) == 0xff123400u + i);
		printf("DETILE 5 refused, 5 accepted, 64 distinct pixels matched across 2 layers and 2 slices\n");
		CTIL_N(host_dx12_release)(rs);
		CTIL_N(host_dx12p_srv_free)(srv1d);
		CTIL_N(host_dx12p_image_free)(tex2d_u);
		CTIL_N(host_dx12p_image_free)(tex1d);
	}

	CTIL_N(host_dx12p_frame_end)(0u);
	CTIL_N(host_dx12p_wait)();

	CTIL_N(host_dx12p_image_free)(dst_3d);
	CTIL_N(host_dx12p_image_free)(src_3d);
	CTIL_N(host_dx12p_image_free)(dst_m);
	CTIL_N(host_dx12p_image_free)(src_m);
	CTIL_N(host_dx12p_image_free)(snap_img);
	CTIL_N(host_dx12p_image_free)(img_r);

	errs = CTIL_N(host_dx12p_debug_errors)();
	CTIL_N(host_dx12p_close)();
	if (errs != 0) {
		fprintf(stderr, "FAIL: dx12_uav_srv_snap debug_errors=%d\n", (int)errs);
		exit(1);
	}
	printf("dx12_uav_srv_snap ok (0 debug errors)\n");
}
