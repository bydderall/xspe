/* indep.c - independent loops: workers, lanes and the GPU (docs/ctil.md)
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>

static const char *const plan_name[] = {"serial", "lanes", "workers", "split", "gpu"};

/* the entry NAME of the plan engine, or NULL in a ctil built without it (ctil1) */
const struct ctil_engine_entry *plan_entry(const char *name) { return engine_entry("PLANCORE", name); }

static uint64_t plan_call(const char *name, const uint64_t *a)
{
	const struct ctil_engine_entry *e = plan_entry(name);
	if (!e)
		ctil_error(ABSENT, "the plan engine has no entry %s", name);
	return e->call(a);
}

uint32_t gpu_cal_wg_size = 0u;

/* ---- a calibration: this machine's slots as the probes measured them, and kernels as they ran -----------------
 *
 * ctil --gpu-calibrate FILE writes the CPU's probe and each usable slot's (a slot shadowed by a better tier of the
 * same device, with no compute queue, or with no lane price is none); ctil --gpu-cal FILE plans from them instead of
 * probing, so that two runs (ctil's two stages, docs/ctil.md "Engines") plan alike. A per-kernel calibration
 * (tests/isel/gpucal.cmake) appends a "kernel" line for each kernel it ran: on slot INDEX, the kernel of key KEY
 * (ctil_gpu_kernel_key) took LAT_FS for an iteration alone and PER_FS an iteration at its largest count. Lines:
 *   # comment
 *   cpu OP_FS
 *   slot INDEX LAUNCH_FS OP_FS LANE_FS MBPS INT64 WG WARM RUNS VENDOR DEVICE DRIVER DRIVER_VERSION : NAME
 *   kernel INDEX KEY LAT_FS PER_FS ITEMS : NAME
 *   step FS (an effort step's price: core's EFFORT-CHECK, in a reference search) */

#define GPU_CAL_SLOTS CTIL_GPU_SLOTS_MAX
#define GPU_CAL_KERNELS 64

typedef struct {
	uint32_t index, int64_ok, wg;
	char backend[24];
	uint64_t launch_fs, op_fs, lane_fs, mbps;
} gpu_cal_slot;

typedef struct {
	uint32_t index;
	uint64_t key, lat_fs, per_fs;
} gpu_cal_kernel;

static uint64_t gpu_cal_cpu_cycle_fs;
static uint64_t gpu_cal_step_fs; /* an effort step's price (tests/isel/gpucal.cmake's "step" line), 0: none */
static gpu_cal_slot gpu_cal_slots[GPU_CAL_SLOTS];
uint32_t gpu_cal_nslots;
static gpu_cal_kernel gpu_cal_kernels[GPU_CAL_KERNELS];
uint32_t gpu_cal_nkernels;

/* the copies' rate of probe P as the dispatch takes it (gpudisp.c): the slower of the device copy and the staging */
static uint64_t gpu_cal_mbps(const struct ctil_gpu_probe *p)
{
	uint64_t mbps = p->copy_mbps;
	if (p->stage_mbps > 0 && (mbps == 0 || p->stage_mbps < mbps))
		mbps = p->stage_mbps;
	return mbps;
}

/* this machine's probes into gpu_cal_*: the CPU's and every usable slot's (the cheapest's workgroup size the
 * kernels' default); the slots' discovery into GS (NS of them) */
static void gpu_cal_probe(struct ctil_gpu_slot *gs, uint32_t *ns, struct ctil_gpu_probe *gp, uint32_t *ngp)
{
	struct ctil_cpu_probe cp;
	uint32_t i, j;
	const struct ctil_gpu_probe *best = NULL;
	ctil_cpu_probe(&cp);
	gpu_cal_cpu_cycle_fs = cp.ok ? (cp.cycle_fs ? cp.cycle_fs : cp.op_fs) : 0;
	gpu_cal_nslots = 0;
	*ns = ctil_gpu_discover(gs, CTIL_GPU_SLOTS_MAX);
	*ngp = ctil_gpu_probe(UINT32_MAX, gp, CTIL_GPU_SLOTS_MAX);
	for (i = 0; i < *ngp; i++) {
		const struct ctil_gpu_slot *sl = NULL;
		gpu_cal_slot *c;
		if (!gp[i].ok || gp[i].op_fs == 0 || gp[i].lane_fs == 0 || gpu_cal_nslots >= GPU_CAL_SLOTS)
			continue;
		for (j = 0; j < *ns; j++)
			if (gs[j].index == gp[i].index) {
				sl = &gs[j];
				break;
			}
		if (sl && (sl->shadowed || sl->compute_queues == 0))
			continue;
		c = &gpu_cal_slots[gpu_cal_nslots++];
		c->index = gp[i].index;
		c->launch_fs = gp[i].launch_fs;
		c->op_fs = gp[i].op_fs;
		c->lane_fs = gp[i].lane_fs;
		c->mbps = gpu_cal_mbps(&gp[i]);
		c->int64_ok = sl ? sl->int64_ok : 1u;
		c->wg = gp[i].wg_size ? gp[i].wg_size : (sl ? (sl->wg_size ? sl->wg_size : sl->subgroup_size) : 0u);
		snprintf(c->backend, sizeof c->backend, "%s", (sl && sl->backend && *sl->backend) ? sl->backend : "vk");
		if (!best || gp[i].cost_fs < best->cost_fs) {
			best = &gp[i];
			gpu_cal_wg_size = c->wg;
		}
	}
}

/* ctil --gpu-calibrate FILE: this machine's probes into FILE -> 0, or 1 when FILE cannot be written */
int ctil_gpu_calibrate(const char *path)
{
	struct ctil_gpu_slot gs[CTIL_GPU_SLOTS_MAX];
	struct ctil_gpu_probe gp[CTIL_GPU_SLOTS_MAX];
	uint32_t ns, ngp, i, j, k;
	FILE *f;
	gpu_cal_probe(gs, &ns, gp, &ngp);
	f = fopen(path, "w");
	if (!f) {
		fprintf(stderr, "ctil: --gpu-calibrate %s: cannot write it\n", path);
		return 1;
	}
	fprintf(f, "# ctil --gpu-calibrate: this machine's GPU slots as tools/ctil/c/gpudisp.c's probes measured them\n"
		   "# (femtoseconds, MB/s), for ctil --gpu-cal. Measured as they are: run it on a quiet machine (lock.sh measure).\n"
		   "# slot INDEX LAUNCH_FS OP_FS LANE_FS MBPS INT64 WG WARM RUNS VENDOR DEVICE DRIVER DRIVER_VERSION : NAME\n"
		   "# kernel INDEX KEY LAT_FS PER_FS ITEMS : NAME (tests/isel/gpucal.cmake)\n");
	for (i = 0; i < ns; i++)
		fprintf(f, "# discovered slot %u: %s, vendor 0x%04x device 0x%04x driver %u version %u, tier %u%s%s\n",
			gs[i].index, gs[i].name, gs[i].vendor_id, gs[i].device_id, gs[i].driver_id, gs[i].driver_version,
			gs[i].tier, gs[i].shadowed ? ", shadowed" : "", gs[i].compute_queues ? "" : ", no compute queue");
	fprintf(f, "# cpu CYCLE_FS (femtoseconds per CPU core cycle)\ncpu %llu\n# the kernels' default workgroup size: the slot of least probe cost's\nwg %u\n",
		(unsigned long long)gpu_cal_cpu_cycle_fs, gpu_cal_wg_size);
	for (k = 0; k < gpu_cal_nslots; k++) {
		const gpu_cal_slot *c = &gpu_cal_slots[k];
		const struct ctil_gpu_slot *sl = NULL;
		const struct ctil_gpu_probe *p = NULL;
		for (j = 0; j < ns; j++)
			if (gs[j].index == c->index)
				sl = &gs[j];
		for (j = 0; j < ngp; j++)
			if (gp[j].index == c->index)
				p = &gp[j];
		fprintf(f, "slot %u %llu %llu %llu %llu %u %u %u %u %u %u %u %u : %s [backend=%s]\n", c->index,
			(unsigned long long)c->launch_fs, (unsigned long long)c->op_fs, (unsigned long long)c->lane_fs,
			(unsigned long long)c->mbps, c->int64_ok, c->wg, p ? p->warm_dispatches : 0u, p ? p->launch_runs : 0u,
			sl ? sl->vendor_id : 0u, sl ? sl->device_id : 0u, sl ? sl->driver_id : 0u, sl ? sl->driver_version : 0u,
			sl ? sl->name : "?", c->backend[0] ? c->backend : "vk");
	}
	if (fclose(f) != 0) {
		fprintf(stderr, "ctil: --gpu-calibrate %s: cannot write it\n", path);
		return 1;
	}
	return 0;
}

/* --gpu-cal FILE into gpu_cal_*: a line it cannot read is an error that names it */
static void gpu_cal_read(const char *path)
{
	char line[1024];
	unsigned n = 0;
	FILE *f = fopen(path, "r");
	if (!f)
		ctil_error(ABSENT, "--gpu-cal %s: cannot read it", path);
	gpu_cal_cpu_cycle_fs = 0;
	gpu_cal_step_fs = 0;
	gpu_cal_nslots = gpu_cal_nkernels = 0;
	gpu_cal_wg_size = 0;
	while (fgets(line, sizeof line, f)) {
		unsigned long long a[13];
		unsigned idx;
		n++;
		if (line[0] == '#' || line[0] == '\n')
			continue;
		if (sscanf(line, "cpu %llu", &a[0]) == 1)
			gpu_cal_cpu_cycle_fs = a[0];
		else if (sscanf(line, "slot %u %llu %llu %llu %llu %llu %llu", &idx, &a[0], &a[1], &a[2], &a[3], &a[4],
				&a[5]) == 7) {
			gpu_cal_slot *c;
			if (gpu_cal_nslots >= GPU_CAL_SLOTS)
				ctil_error(ABSENT, "--gpu-cal %s:%u: more than %d slots", path, n, GPU_CAL_SLOTS);
			c = &gpu_cal_slots[gpu_cal_nslots++];
			c->index = idx, c->launch_fs = a[0], c->op_fs = a[1], c->lane_fs = a[2], c->mbps = a[3];
			c->int64_ok = a[4] != 0, c->wg = (uint32_t)a[5];
			{
				const char *bp = strstr(line, "[backend=");
				if (bp) {
					size_t bl = 0;
					bp += 9;
					while (bp[bl] && bp[bl] != ']' && bp[bl] != '\n' && bp[bl] != '\r' &&
					       bl + 1u < sizeof c->backend)
						bl++;
					memcpy(c->backend, bp, bl);
					c->backend[bl] = '\0';
				} else {
					snprintf(c->backend, sizeof c->backend, "%s", "vk");
				}
			}
		} else if (sscanf(line, "wg %llu", &a[0]) == 1)
			gpu_cal_wg_size = (uint32_t)a[0];
		else if (sscanf(line, "step %llu", &a[0]) == 1)
			gpu_cal_step_fs = a[0];
		else if (sscanf(line, "kernel %u %llx %llu %llu", &idx, &a[0], &a[1], &a[2]) == 4) {
			gpu_cal_kernel *kk;
			if (gpu_cal_nkernels >= GPU_CAL_KERNELS)
				ctil_error(ABSENT, "--gpu-cal %s:%u: more than %d kernels", path, n, GPU_CAL_KERNELS);
			kk = &gpu_cal_kernels[gpu_cal_nkernels++];
			kk->index = idx, kk->key = a[0], kk->lat_fs = a[1], kk->per_fs = a[2];
		} else
			ctil_error(ABSENT, "--gpu-cal %s:%u: not a line of a calibration: %s", path, n, line);
	}
	fclose(f);
}

/* --gpu-plan: this run's probes (or --gpu-cal's file) to plancore: the CPU's, then each slot a domain of its table
 * (PLNG-GPU-SLOT), with the measures as they are */
void plan_calibrate_gpu(void)
{
	struct ctil_gpu_slot gs[CTIL_GPU_SLOTS_MAX];
	struct ctil_gpu_probe gp[CTIL_GPU_SLOTS_MAX];
	uint32_t ns, ngp, k;
	uint64_t a[8];

	if (!plan_entry("PLNG-GPU-CAL") || !plan_entry("PLNG-GPU-SLOT"))
		return;
	if (ctil_opt.gpu_cal)
		gpu_cal_read(ctil_opt.gpu_cal);
	else
		gpu_cal_probe(gs, &ns, gp, &ngp);
	memset(a, 0, sizeof a);
	a[0] = gpu_cal_cpu_cycle_fs > 0;
	a[1] = gpu_cal_cpu_cycle_fs;
	if (!plan_call("PLNG-GPU-CAL", a))
		return;
	for (k = 0; k < gpu_cal_nslots; k++) {
		const gpu_cal_slot *c = &gpu_cal_slots[k];
		memset(a, 0, sizeof a);
		a[0] = c->index, a[1] = c->launch_fs, a[2] = c->op_fs, a[3] = c->lane_fs, a[4] = c->mbps, a[5] = c->int64_ok;
		plan_call("PLNG-GPU-SLOT", a);
	}
}

/* 1 when plancore has a GPU's prices (--gpu-plan, or PLNG-GPU-CAL from Lisp): it may plan +PLNK-GPU+, and the
 * bodies' kernels are worth lowering to price them (kern.inc) */
int plan_gpu_ok(void)
{
	uint64_t a[8] = {0};
	return plan_entry("PLNG-GPU-OK") && plan_call("PLNG-GPU-OK", a) == 1;
}

/* plancore's +PLNK-GPU-...+ (PLNG-GPU-REFUSE) */
enum { PLNK_GPU_OK, PLNK_GPU_UNCAL, PLNK_GPU_PRICE = 13 };

static const char *const gpu_refuse_reasons[] = {
	"ok",
	"uncalibrated",
	"nested independent loop",
	"non-leaf body",
	"calls a Lisp function",
	"calls a host function",
	"integer wider than 64 bits",
	"uses f64 (64-bit float)",
	"uses struct/string aggregate",
	"writes global scalar state",
	"uses indirect array/pointer access",
	"uses 64-bit integer without device Int64 support",
	"the kernel lowering refused the body",
	"CPU is cheaper than GPU"
};

/* the plan of a loop of facts F; *THR and *SMALL the split's threshold and plan of one thread */
/* 1 when the last plan_decide's GPU prices are its kernel's measures (a calibration's), 0 when the lane probe's */
static int plan_gpu_measured;

/* the engine being lowered (--engine), and its loops' tables when the calibration (--gpu-cal) has an effort step's
 * price: plancore's table of each independent loop, for the Lisp to pick a count with (engine.h, %LOOP-PRICES) */
/* lowering_engine is declared near structs_out */
static sbuf loop_prices_c;
static int loop_prices_n;

/* the last plan_decide's table into loop_prices_c, as a struct ctil_loop_prices: the loop's of function FN */
static void plan_keep_prices(const char *fn, uint64_t ops_per_item, const gpu_loop_info *gi)
{
	/* the struct's rows of the domains, in its order, and plancore's PLNG-DOM-ROW of each */
	static const char *const row[] = {"avail", "mem", "kind", "slot", "launch", "per", "lat"};
	static const uint64_t row_k[] = {0, 1, 5, 6, 2, 3, 4};
	uint64_t a[8], nd, d, k, m, step_mc = 0;
	int gpu_elig = gi && (gi->flags & PLNK_FLAG_KERNEL) && !(gi->flags & PLNK_FLAG_GLOBAL) ? 1 : 0;
	int need_i64 = gi && (gi->flags & PLNK_FLAG_INT64) ? 1 : 0;
	uint64_t kkey = gi ? gi->key : 0;
	if (!lowering_engine || !plan_entry("PLNG-DOMS") || !plan_entry("PLNG-DOM-ROW"))
		return;
	memset(a, 0, sizeof a);
	nd = plan_call("PLNG-DOMS", a);
	if (nd > 8)
		nd = 8;
	if (gpu_cal_step_fs && plan_entry("PLNG-FS-TO-MC")) {
		memset(a, 0, sizeof a);
		a[0] = gpu_cal_step_fs;
		step_mc = plan_call("PLNG-FS-TO-MC", a);
	}
	sb_printf(&loop_prices_c, "\t{\"%s\", %s", fn, u_dec_lit(step_mc));
	for (k = 0; k < 3; k++) {
		memset(a, 0, sizeof a);
		a[0] = k;
		sb_printf(&loop_prices_c, ", %s",
			  u_dec_lit(plan_entry("PLNG-LOOP-ROW") ? plan_call("PLNG-LOOP-ROW", a) : 0));
	}
	sb_printf(&loop_prices_c, ", %lluu", (unsigned long long)nd);
	for (k = 0; k < 7; k++) {
		sb_printf(&loop_prices_c, ",\n\t /* %s */ {", row[k]);
		for (d = 0; d < 8; d++) {
			uint64_t r = 0;
			if (d < nd) {
				memset(a, 0, sizeof a);
				a[0] = d, a[1] = row_k[k];
				r = plan_call("PLNG-DOM-ROW", a);
			}
			sb_printf(&loop_prices_c, "%s%s", d ? ", " : "", u_dec_lit(r));
		}
		sb_add(&loop_prices_c, "}");
	}
	sb_add(&loop_prices_c, ",\n\t /* xfer_kib */ {");
	for (m = 0; m < 8; m++) {
		uint64_t r = 0;
		if (m && plan_entry("PLNG-XFER-KIB")) {
			memset(a, 0, sizeof a);
			a[0] = m;
			r = plan_call("PLNG-XFER-KIB", a);
		}
		sb_printf(&loop_prices_c, "%s%s", m ? ", " : "", u_dec_lit(r));
	}
	sb_printf(&loop_prices_c, "}, %s, %s, %du, %du},\n",
		  u_dec_lit(ops_per_item), u_lit(kkey), gpu_elig, need_i64);
	loop_prices_n++;
}

/* a loop's plan as plancore's segments (PLNG-SEGS): from count FROM[I] (the first 1), plan PLAN[I], on the GPU slot
 * SLOT[I] (a GPU one's) */
#define PLAN_SEGS_MAX 80
typedef struct {
	int n;
	uint32_t from[PLAN_SEGS_MAX];
	int plan[PLAN_SEGS_MAX];
	uint32_t slot[PLAN_SEGS_MAX];
} plan_segs;

/* SG with one more segment, or the last one lengthened when it is of PLAN */
static void plan_segs_add(plan_segs *sg, uint32_t from, int plan, uint32_t slot)
{
	if (sg->n > 0 && sg->plan[sg->n - 1] == plan)
		return;
	if (sg->n >= PLAN_SEGS_MAX)
		ctil_error(ABSENT, "a loop's plan has more than %d segments", PLAN_SEGS_MAX);
	sg->from[sg->n] = sg->n == 0 ? 1u : from;
	sg->plan[sg->n] = plan;
	sg->slot[sg->n] = slot;
	sg->n++;
}

static int plan_decide(const pfacts *f, int leaf, int nest, int has_const, uint32_t count, int cbits, uint32_t ctx,
		       const gpu_loop_info *gi, plan_segs *sg, uint32_t *thr, int *small, uint64_t *item,
		       uint64_t *gpu_launch, uint64_t *gpu_per, uint64_t *gpu_lat, uint64_t *cpu_per, uint32_t *gpu_refuse)
{
	uint64_t a[8];
	int k, d, plan, i, ns;
	sg->n = 0;
	plan_gpu_measured = 0;
	*thr = 0;
	*small = leaf ? PLAN_LANES : PLAN_SERIAL;
	*item = 0;
	*gpu_launch = 0;
	*gpu_per = 0;
	*gpu_lat = 0;
	*cpu_per = 0;
	if (gpu_refuse)
		*gpu_refuse = 1;
	if (!plan_entry("PLNG-BEGIN")) {
		plan = leaf ? PLAN_LANES : nest == 0 ? PLAN_WORKERS : PLAN_SERIAL;
		plan_segs_add(sg, 1u, plan, 0u);
		return plan;
	}
	a[0] = (uint64_t)leaf, a[1] = (uint64_t)nest, a[2] = (uint64_t)has_const, a[3] = count, a[4] = (uint64_t)cbits;
	a[5] = ctx, a[6] = f->wmax;
	plan_call("PLNG-BEGIN", a);
	for (k = 0; k < PF_CLASSES; k++)
		for (d = 0; d < PF_DEPTHS; d++)
			if (f->n[k][d]) {
				a[0] = (uint64_t)k, a[1] = (uint64_t)d, a[2] = f->n[k][d];
				plan_call("PLNG-FACT", a);
			}
	if (plan_entry("PLNG-GPU-FLAGS")) {
		memset(a, 0, sizeof a);
		a[0] = gi ? gi->flags : 0u;
		plan_call("PLNG-GPU-FLAGS", a);
	}
	if (gi && plan_entry("PLNG-GPU-ARR")) {
		int has_fixed = plan_entry("PLNG-GPU-FIXED") != NULL;
		for (i = 0; i < gi->nbufs; i++) {
			uint64_t eb = gi->bufs[i].elem_bytes ? gi->bufs[i].elem_bytes : 4u;
			uint64_t wr = gi->bufs[i].write ? 1u : 0u;
			memset(a, 0, sizeof a);
			if (gi->bufs[i].slice_n || !has_fixed) {
				/* sliced to min(n, len): transfer scales linearly with n */
				a[0] = eb;
				a[1] = eb * UINT64_C(8);
				a[2] = wr;
				plan_call("PLNG-GPU-ARR", a);
			} else {
				/* non-sliced: ctil_gpu_for uploads (and reads back if writable) the full array once */
				a[0] = (uint64_t)gi->bufs[i].arr_t->n * eb;
				a[1] = eb * UINT64_C(8);
				a[2] = wr;
				plan_call("PLNG-GPU-FIXED", a);
			}
		}
	}
	/* the kernel's own measures on a slot, a calibration's (--gpu-cal): they take the place of the probes' lane */
	if (gi && plan_entry("PLNG-GPU-KERNEL")) {
		uint32_t s;
		int t;
		for (s = 0; s < gpu_cal_nslots; s++) {
			const char *bname = gpu_cal_slots[s].backend[0] ? gpu_cal_slots[s].backend : "vk";
			int ok = 0;
			for (t = 0; t < gi->ntargets; t++)
				if (!strcmp(gi->target_name[t], bname)) {
					ok = gi->target_ok[t] != 0;
					break;
				}
			if (gi->ntargets > 0 && !ok) {
				memset(a, 0, sizeof a);
				a[0] = gpu_cal_slots[s].index;
				plan_call("PLNG-GPU-KERNEL", a);
			}
		}
		for (i = 0; i < (int)gpu_cal_nkernels; i++) {
			int matched = (gi->key && gpu_cal_kernels[i].key == gi->key);
			for (t = 0; !matched && t < gi->ntargets; t++)
				if (gi->target_ok[t] && gi->target_key[t] && gpu_cal_kernels[i].key == gi->target_key[t])
					matched = 1;
			if (matched) {
				memset(a, 0, sizeof a);
				a[0] = gpu_cal_kernels[i].index;
				a[1] = gpu_cal_kernels[i].lat_fs;
				a[2] = gpu_cal_kernels[i].per_fs;
				plan_call("PLNG-GPU-KERNEL", a);
			}
		}
	}
	plan = (int)plan_call("PLNG-DECIDE", a);
	*thr = (uint32_t)plan_call("PLNG-THRESHOLD", a);
	*small = (int)plan_call("PLNG-SMALL", a);
	*item = plan_call("PLNG-ITEM", a);
	if (gpu_refuse && plan_entry("PLNG-GPU-REFUSE"))
		*gpu_refuse = (uint32_t)plan_call("PLNG-GPU-REFUSE", a);
	/* the GPU's prices: of the plan, or of the refusal by price (--plan-debug says them, --independent gpu plans
	 * the loop there with them) */
	if ((gpu_refuse && (*gpu_refuse == PLNK_GPU_OK || *gpu_refuse == PLNK_GPU_PRICE))) {
		*gpu_launch = plan_entry("PLNG-GPU-LAUNCH") ? plan_call("PLNG-GPU-LAUNCH", a) : 0;
		*gpu_per = plan_entry("PLNG-GPU-PER") ? plan_call("PLNG-GPU-PER", a) : 0;
		*gpu_lat = plan_entry("PLNG-GPU-LAT") ? plan_call("PLNG-GPU-LAT", a) : 0;
		*cpu_per = plan_entry("PLNG-CPU-PER") ? plan_call("PLNG-CPU-PER", a) : 0;
		plan_gpu_measured = plan_entry("PLNG-GPU-MEASURED") ? (int)plan_call("PLNG-GPU-MEASURED", a) : 0;
	}
	if (plan < PLAN_SERIAL || plan > PLAN_GPU || *small < PLAN_SERIAL || *small > PLAN_LANES)
		ctil_error(ABSENT, "the plan engine gave the plan %d (small %d): no such plan", plan, *small);
	ns = (int)plan_call("PLNG-SEGS", a);
	for (i = 0; i < ns; i++) {
		int p;
		memset(a, 0, sizeof a);
		a[0] = (uint64_t)i;
		p = (int)plan_call("PLNG-SEG-PLAN", a);
		if (p < PLAN_SERIAL || p > PLAN_GPU || p == PLAN_SPLIT)
			ctil_error(ABSENT, "the plan engine gave segment %d the plan %d: no such plan", i, p);
		plan_segs_add(sg, (uint32_t)plan_call("PLNG-SEG-FROM", a), p, (uint32_t)plan_call("PLNG-SEG-SLOT", a));
	}
	if (sg->n == 0)
		ctil_error(ABSENT, "the plan engine gave no segment");
	return plan;
}

/* the bytes of a value of type T in a worker's context (its C type's size) */
uint32_t lt_bytes(lt *t)
{
	if (t->k == LT_INT)
		return t->bits <= 8 ? 1 : t->bits <= 16 ? 2 : t->bits <= 32 ? 4 : t->bits <= 64 ? 8 : t->bits <= 128 ? 16 : t->bits <= 256 ? 32 : 64;
	if (t->k == LT_F32 || t->k == LT_KW)
		return 4;
	if (t->k == LT_BOOL)
		return 1;
	return 8;
}

/* SRC into DST, each line DEPTH tabs deeper */
void sb_add_depth(sbuf *dst, const char *src, int depth)
{
	int bol = 1, k;
	for (; src && *src; src++) {
		if (bol && *src != '\n')
			for (k = 0; k < depth; k++)
				sb_add(dst, "\t");
		sb_addn(dst, src, 1);
		bol = *src == '\n';
	}
}

/* indep_depth (above lw_mod): independent loops around the form being lowered, in this function */
L indep_reds = NIL;   /* local reductions of the independent loop being lowered: ((sym . op) ...), recog.inc */
L indep_greds = NIL;  /* global scalar reductions of the independent loop: ((sym . op) ...), recog.inc */
sbuf *par_out;        /* the outlined functions of the spec being lowered */
int par_count;        /* outlined functions of the spec being lowered */

/* 1 for (declare (independent)), 2 for (declare (independent :lanes)), a loop too short for workers whatever its body costs */
int indep_decl(L body)
{
	L decls = NIL, d, s;
	parse_body(body, &decls, NULL);
	for (d = decls; CONSP(d); d = CDR(d))
		for (s = CDR(CAR(d)); CONSP(s); s = CDR(s))
			if (CONSP(CAR(s)) && sym_is(CAR(CAR(s)), NV(INDEPENDENT))) {
				L a = CDR(CAR(s));
				return CONSP(a) && kw_is(CAR(a), NV(k_LANES)) ? 2 : 1;
			}
	return 0;
}

static int indep_allows(const char *plan)
{
	const char *e = ctil_opt.independent;
	if (!e || !strcmp(e, "all"))
		return 1;
	return !strcmp(e, plan);
}

/* 1 when FORM has no loop and calls no Lisp function and no host function (a lanes body) */
int indep_leaf(L form, L fenv, int depth)
{
	L op, a, m, p;
	nview nv = NV_NONE;
	if (!CONSP(form))
		return 1;
	if (depth > 4000)
		return 0;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return 0;
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE)
		return 1;
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (NV_EQ(nv, NV(TAGBODY)) || NV_EQ(nv, NV(GO)))
			return 0;
		if (NV_EQ(nv, NV(MACROLET))) {
			fenv = fenv_add_macrolet(car(a), fenv);
			a = cdr(a);
		} else if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
			for (p = car(a); CONSP(p); p = CDR(p))
				if (CONSP(CAR(p)) && !indep_leaf(car(CDR(CAR(p))), fenv, depth + 1))
					return 0;
			a = cdr(a);
		} else if (NV_EQ(nv, NV(BLOCK)) || NV_EQ(nv, NV(RETURN_FROM)))
			a = cdr(a);
		for (p = a; CONSP(p); p = CDR(p))
			if (!indep_leaf(CAR(p), fenv, depth + 1))
				return 0;
		return 1;
	}
	m = mexpand(form, fenv);
	if (m != form)
		return indep_leaf(m, fenv, depth + 1);
	if (host_entry(op) != ABSENT)
		return 0;
	/* the CL functions the prelude defines (AREF, LOGAND...) are lowered in place */
	if ((SYM_FLAGS(op) & SF_FBOUND) && KIND(SYM_FN(op)) == K_FN && SYM_HOME(op) != pkg_cl) {
		if (ctil_opt.indep_debug)
			fprintf(stderr, "ctil: not a leaf: calls %s\n", SYM_NAME(op));
		return 0;
	}
	for (p = a; CONSP(p); p = CDR(p))
		if (!indep_leaf(CAR(p), fenv, depth + 1))
			return 0;
	return 1;
}

/* every symbol in FORM and in the expansions of the macros it calls, once, into *SYMS: a macro's
 * expansion may name a variable of the function around the loop that FORM does not (a WITH-... macro
 * binds it, the body's accessor macros read it), and the workers' context must carry it too */
static void indep_syms(L form, L fenv, L *syms, int depth)
{
	if (depth > 4000)
		return;
	if (SYMBOLP(form) && form != NIL && form != T) {
		if (!vf_memq(form, *syms))
			*syms = cons(form, *syms);
		return;
	}
	if (!CONSP(form) || CAR(form) == S_QUOTE)
		return;
	if (SYMBOLP(CAR(form)) && sym_is(CAR(form), NV(MACROLET))) {
		fenv = fenv_add_macrolet(car(CDR(form)), fenv);
	} else if (SYMBOLP(CAR(form)) && (SYM_FLAGS(CAR(form)) & SF_MACRO)) {
		L m = mexpand1(form, fenv);
		if (m != form) {
			indep_syms(m, fenv, syms, depth + 1);
			return;
		}
	}
	for (; CONSP(form); form = CDR(form))
		indep_syms(CAR(form), fenv, syms, depth + 1);
}

/* the first outer variable that FORM assigns (SETQ, SETF, INCF, DECF, PUSH, POP of a symbol in CAPT), or NIL */
static L indep_assigns(L form, L capt, int depth)
{
	L op, p, r;
	if (!CONSP(form) || depth > 4000)
		return NIL;
	op = CAR(form);
	if (op == S_QUOTE)
		return NIL;
	if (SYMBOLP(op) &&
	    (sym_is(op, NV(SETQ)) || sym_is(op, NV(SETF)) || sym_is(op, NV(PSETQ)) || sym_is(op, NV(PSETF)))) {
		for (p = CDR(form); CONSP(p); p = cdr(CDR(p)))
			if (SYMBOLP(CAR(p)) && vf_memq(CAR(p), capt))
				return CAR(p);
	} else if (SYMBOLP(op) && (sym_is(op, NV(INCF)) || sym_is(op, NV(DECF)) || sym_is(op, NV(POP)))) {
		if (SYMBOLP(car(CDR(form))) && vf_memq(car(CDR(form)), capt))
			return car(CDR(form));
	} else if (SYMBOLP(op) && sym_is(op, NV(PUSH))) {
		if (SYMBOLP(car(CDR(CDR(form)))) && vf_memq(car(CDR(CDR(form))), capt))
			return car(CDR(CDR(form)));
	}
	for (p = form; CONSP(p); p = CDR(p))
		if ((r = indep_assigns(CAR(p), capt, depth + 1)) != NIL)
			return r;
	return NIL;
}

/* the reduction op of SYM in the loop being lowered (1 +, 2 LOGIOR, 3 LOGXOR, 4 LOGAND, 5 MIN, 6 MAX), or 0 */
static int indep_red_op(L sym)
{
	L p;
	for (p = indep_reds; CONSP(p); p = CDR(p))
		if (CAR(CAR(p)) == sym)
			return (int)iv_to_i64(INT_IV(CDR(CAR(p))));
	return 0;
}

/* the identity of reduction op OP in type T, as a C literal */
static const char *indep_red_identity_op(int op, lt *t)
{
	int64_t lo = 0, hi = 0;
	if (t->sgn)
		lo = t->bits >= 64 ? INT64_MIN : -((int64_t)1 << (t->bits - 1)),
		hi = t->bits >= 64 ? INT64_MAX : ((int64_t)1 << (t->bits - 1)) - 1;
	switch (op) {
	case 4: /* LOGAND: every bit */
		return t->sgn ? "-1" : mask_lit(t->bits);
	case 5: /* MIN: the type's largest */
		return t->sgn ? s_lit(hi) : mask_lit(t->bits);
	case 6: /* MAX: the type's least */
		return t->sgn ? s_lit(lo) : "0";
	default: /* +, LOGIOR, LOGXOR */
		return "0";
	}
}

/* the identity of SYM's reduction op in type T, as a C literal */
static const char *indep_red_identity(L sym, lt *t) { return indep_red_identity_op(indep_red_op(sym), t); }

/* outline the loop's body into a worker/kernel callback FN(ctx, i) */
void indep_outline(fctx *c, L form, L lvar, L body, L capt, lt *it,
			  char **out_fname, char **out_ctx, char **out_sname)
{
	var *v, *iv2;
	fctx c2;
	sbuf fb = {0, 0, 0}, sb = {0, 0, 0}, *save_par = par_out;
	char *sname, *fname, *ctx;
	int k = ++par_count;
	sname = fmt("%s_par%d", c->sp->cname, k);
	fname = fmt("%s_parfn%d", c->sp->cname, k);
	ctx = newtmp(c, "pc");
	sb_printf(&sb, "struct %s {", sname);
	emit(c, "struct %s %s;", sname, ctx);
	memset(&c2, 0, sizeof c2);
	c2.out = &fb;
	c2.ind = 1;
	c2.sp = c->sp;
	c2.fenv = c->fenv;
	c2.vars = c->vars;
	c2.tmp = c->tmp;
	for (v = c->vars; v; v = v->next) {
		var *w;
		int shadowed = 0;
		for (w = c->vars; w != v; w = w->next)
			if (w->sym == v->sym)
				shadowed = 1;
		if (shadowed || !vf_memq(v->sym, capt) || !strcmp(lt_ctype(v->t), "void"))
			continue;
		if (indep_red_op(v->sym)) {
			/* a reduction: a part for each worker, from the op's identity; the iteration accumulates
			 * into its worker's (indep_workers merges them) */
			sb_printf(&sb, " %s %s_red[32];", lt_ctype(v->t), v->c);
			emit(c, "for (uint32_t w_ = 0; w_ < 32u; w_++) %s.%s_red[w_] = (%s)(%s);", ctx, v->c, lt_ctype(v->t),
			     indep_red_identity(v->sym, v->t));
			emit(&c2, "%s %s = x_->%s_red[CTIL_PAR_WORKER()];", lt_ctype(v->t), v->c, v->c);
			continue;
		}
		sb_printf(&sb, " %s %s;", lt_ctype(v->t), v->c);
		emit(c, "%s.%s = %s;", ctx, v->c, v->c);
		emit(&c2, "%s %s = x_->%s;", lt_ctype(v->t), v->c, v->c);
	}
	/* global scalar reductions (e.g. effort counters): per-worker part in ctx, shadowed locally in c2 */
	{
		L gp;
		for (gp = indep_greds; CONSP(gp); gp = CDR(gp)) {
			L gs = CAR(CAR(gp));
			int op = (int)iv_to_i64(INT_IV(CDR(CAR(gp))));
			gvar *gv = get_gvar(gs, form);
			var *sv = ctil_step_alloc(sizeof *sv);
			sv->sym = gs;
			sv->c = fmt("%s_gr_%d", mangle_var("v_", gs), ++c2.tmp);
			sv->t = gv->t;
			sv->declared = 1;
			sv->key = ABSENT;
			sv->next = c2.vars;
			c2.vars = sv;
			sb_printf(&sb, " %s %s_gred[32];", lt_ctype(gv->t), gv->cname);
			emit(c, "for (uint32_t w_ = 0; w_ < 32u; w_++) %s.%s_gred[w_] = (%s)(%s);", ctx, gv->cname,
			     lt_ctype(gv->t), indep_red_identity_op(op, gv->t));
			emit(&c2, "%s %s = x_->%s_gred[CTIL_PAR_WORKER()];", lt_ctype(gv->t), sv->c, gv->cname);
		}
	}
	sb_printf(&sb, " int unused_; };\n");
	iv2 = bind_local(&c2, lvar, it, 1, form);
	emit(&c2, "%s %s = (%s)i_;", lt_ctype(it), iv2->c, lt_ctype(it));
	indep_depth++;
	{
		L save_reds = indep_reds, save_greds = indep_greds;
		int save_iw = indep_in_worker;
		indep_reds = NIL; /* an independent loop inside has its own */
		indep_greds = NIL;
		indep_in_worker = 1;
		(void)lw_progn(&c2, body, 0);
		indep_in_worker = save_iw;
		indep_reds = save_reds;
		indep_greds = save_greds;
	}
	indep_depth--;
	for (v = c->vars; v; v = v->next) {
		var *w;
		int shadowed = 0;
		for (w = c->vars; w != v; w = w->next)
			if (w->sym == v->sym)
				shadowed = 1;
		if (!shadowed && vf_memq(v->sym, capt) && indep_red_op(v->sym))
			emit(&c2, "x_->%s_red[CTIL_PAR_WORKER()] = %s;", v->c, v->c);
	}
	for (L gp = indep_greds; CONSP(gp); gp = CDR(gp)) {
		L gs = CAR(CAR(gp));
		gvar *gv = get_gvar(gs, form);
		var *sv = find_var(&c2, gs);
		if (sv)
			emit(&c2, "x_->%s_gred[CTIL_PAR_WORKER()] = %s;", gv->cname, sv->c);
	}
	c->tmp = c2.tmp;
	c->changed |= c2.changed;
	par_out = save_par;
	if (par_out) {
		sb_add(par_out, sb.p);
		sb_printf(par_out, "CTIL_HOT_SECTION static void %s(void *p_, uint32_t i_)\n{\n\tstruct %s *x_ = p_;\n", fname, sname);
		if (lowering_engine)
			sb_add(par_out, "\tCTIL_EA_BIND\n");
		sb_add(par_out, fb.p ? fb.p : "");
		sb_add(par_out, "\t(void)x_;\n}\n\n");
	}
	free(fb.p);
	free(sb.p);
	*out_fname = fname;
	*out_ctx = ctx;
	if (out_sname)
		*out_sname = sname;
}

/* the CTIL_PAR_FOR that runs an outlined body (the workers plan), then each reduction's parts merged
 * into its variable in the workers' order: (setq s (op s part)), lowered as the body's own */
static void indep_workers(fctx *c, L form, L lvar, L body, L capt, lt *it, const char *nv)
{
	char *fname, *ctx;
	var *v;
	indep_outline(c, form, lvar, body, capt, it, &fname, &ctx, NULL);
	emit(c, "CTIL_PAR_FOR(%s, &%s, %s);", fname, ctx, nv);
	for (v = c->vars; v; v = v->next) {
		static const char *const opn[] = {"", "+", "LOGIOR", "LOGXOR", "LOGAND", "MIN", "MAX"};
		var *w, *gv, *saved;
		int shadowed = 0, op;
		L g;
		for (w = c->vars; w != v; w = w->next)
			if (w->sym == v->sym)
				shadowed = 1;
		if (shadowed || !vf_memq(v->sym, capt) || !(op = indep_red_op(v->sym)))
			continue;
		emit(c, "for (uint32_t w_ = 0; w_ < 32u; w_++) {");
		c->ind++;
		saved = c->vars;
		g = make_symbol("PART");
		gv = bind_local(c, g, v->t, 1, form);
		emit(c, "%s %s = %s.%s_red[w_];", lt_ctype(v->t), gv->c, ctx, v->c);
		(void)lw(c, list3(cl_sym("SETQ"), v->sym, list3(cl_sym(opn[op]), v->sym, g)), 0);
		c->vars = saved;
		c->ind--;
		emit(c, "}");
	}
	for (L gp = indep_greds; CONSP(gp); gp = CDR(gp)) {
		static const char *const opn[] = {"", "+", "LOGIOR", "LOGXOR", "LOGAND", "MIN", "MAX"};
		L gs = CAR(CAR(gp)), g;
		int op = (int)iv_to_i64(INT_IV(CDR(CAR(gp))));
		gvar *gv = get_gvar(gs, form);
		var *lv, *saved;
		emit(c, "for (uint32_t w_ = 0; w_ < 32u; w_++) {");
		c->ind++;
		saved = c->vars;
		g = make_symbol("PART");
		lv = bind_local(c, g, gv->t, 1, form);
		emit(c, "%s %s = %s.%s_gred[w_];", lt_ctype(gv->t), lv->c, ctx, gv->cname);
		(void)lw(c, list3(cl_sym("SETQ"), gs, list3(cl_sym(opn[op]), gs, g)), 0);
		c->vars = saved;
		c->ind--;
		emit(c, "}");
	}
}

uint64_t pf_sum_ops(const pfacts *f)
{
	static const uint64_t w[PF_CLASSES] = {
		1, 1, 4, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 4, 0, 0, 0, 0
	};
	uint64_t tot = 0;
	int k;
	for (k = 0; k < PF_CLASSES; k++) {
		uint64_t n = (uint64_t)f->n[k][0] + UINT64_C(16) * f->n[k][1] + UINT64_C(256) * f->n[k][2];
		tot += n * w[k];
	}
	return tot ? tot : 1u;
}


cv lw_independent(fctx *c, L form, int want)
{
	L spec = car(CDR(form)), lvar = car(spec), count = car(CDR(spec)), result = car(cdr(CDR(spec)));
	L body = parse_body(CDR(CDR(form)), NULL, NULL);
	int leaf = indep_leaf(cons(intern("PROGN"), body), c->fenv, 0);
	int plan, small, has_const = 0, cbits = 32, base_ind = c->ind;
	uint32_t thr, kount = 0, ctxb = 0, gpu_refuse = 1;
	plan_segs segs;
	uint64_t item, gpu_launch = 0, gpu_per = 0, gpu_lat = 0, cpu_per = 0;
	gpu_loop_info gi;
	lt *it = lt_int(0, 32);
	L capt = NIL;
	cv n;
	char *nv, *ivn;
	pfacts f, *save_pf = pf_cur;
	int save_pfd = pf_depth;
	uint32_t save_pfm = pf_mult;
	sbuf lb = {0, 0, 0}, *save_out;
	L save_reds = indep_reds;   /* an independent loop in this one's body has its own */
	L save_greds = indep_greds;
	L save_memos = indep_memos;
	if (!SYMBOLP(lvar) || lvar == NIL)
		ctil_error(form, "an independent DOTIMES needs a variable");
	if (pass_exits(c, cons(intern("PROGN"), body)))
		ctil_error(form, "an independent loop's body leaves it (RETURN-FROM or GO out of it): its iterations are "
				 "not independent (docs/ctil.md, \"Independent loops\")");
	{
		/* the outer variables the body names; it may assign none, in any plan (a copy in a worker, a
		 * carried value in lanes) */
		L syms = NIL, bad;
		var *v;
		indep_syms(body, c->fenv, &syms, 0);
		for (v = c->vars; v; v = v->next) {
			var *w;
			int shadowed = 0;
			for (w = c->vars; w != v; w = w->next)
				if (w->sym == v->sym)
					shadowed = 1;
			if (!shadowed && vf_memq(v->sym, syms) && v->sym != lvar) {
				capt = cons(v->sym, capt);
				if (strcmp(lt_ctype(v->t), "void"))
					ctxb += lt_bytes(v->t);
			}
		}
		{
			/* a reduction or pure-function memo the recognition found: each worker has its part */
			L reds = memo_get(form, RG_MEMO + 2), greds = memo_get(form, RG_MEMO + 3);
			L memos = memo_get(form, RG_MEMO + 4), plain = NIL, p;
			indep_reds = reds == ABSENT ? NIL : reds;
			indep_greds = greds == ABSENT ? NIL : greds;
			indep_memos = memos == ABSENT ? NIL : memos;
			if (indep_memos != NIL)
				indep_record_memos(indep_memos);
			if (indep_greds != NIL || indep_memos != NIL)
				leaf = 0; /* no SIMD lanes pragma across global reductions or shared memo slots */
			for (p = capt; CONSP(p); p = CDR(p))
				if (indep_red_op(CAR(p)))
					ctxb += 31 * 8;
				else
					plain = cons(CAR(p), plain);
			for (p = indep_greds; CONSP(p); p = CDR(p))
				ctxb += 32 * 8;
			if ((bad = indep_assigns(cons(intern("PROGN"), body), plain, 0)) != NIL)
				ctil_error(form, "an independent loop assigns the outer variable %s: each worker would "
						 "change a copy (docs/ctil.md, \"Independent loops\")", SYM_NAME(bad));
		}
	}
	n = lw(c, count, 1);
	if (!is_int(n))
		ctil_error(form, "the count of an independent DOTIMES is not an integer");
	nv = newtmp(c, "pn");
	emit(c, "uint32_t %s = (uint32_t)(%s);", nv, conv(c, n, it, form));
	{
		/* the variable as wide as the count (the prelude's (%below n)), so that ctil proves what it can */
		iv kk;
		int b = 32;
		if (const_int(c, count, &kk) && !iv_negp(kk)) {
			b = iv_length(kk) ? (int)iv_length(kk) : 1;
			has_const = 1;
			kount = iv_fits_u64(kk) && iv_lo(kk) <= 0xFFFFFFFFu ? (uint32_t)iv_lo(kk) : 0xFFFFFFFFu;
		} else if (n.t->k == LT_INT)
			b = n.t->sgn ? (n.t->bits > 1 ? n.t->bits - 1 : 1) : n.t->bits;
		if (b < 32)
			it = lt_int(0, b);
		cbits = b < 32 ? b : 32;
	}
	/* the ordinary loop, into LB, while the body's facts are counted */
	memset(&f, 0, sizeof f);
	pf_cur = &f;
	pf_depth = 0;
	pf_mult = 1;
	save_out = c->out;
	c->out = &lb;
	{
		var *saved = c->vars, *lv;
		ivn = newtmp(c, "pi");
		emit(c, "for (uint32_t %s = 0; %s < %s; %s++) {", ivn, ivn, nv, ivn);
		c->ind++;
		lv = bind_local(c, lvar, it, 1, form);
		emit(c, "%s %s = (%s)%s;", lt_ctype(it), lv->c, lt_ctype(it), ivn);
		indep_depth++;
		(void)lw_progn(c, body, 0);
		indep_depth--;
		c->ind--;
		c->vars = saved;
		emit(c, "}");
	}
	c->out = save_out;
	pf_cur = save_pf;
	pf_depth = save_pfd;
	pf_mult = save_pfm;
	/* the loop's facts are the enclosing body's too: of its constant count, or one loop deeper */
	if (pf_cur) {
		uint32_t m = pf_mult;
		pf_add(PF_LOOP, 1);
		if (has_const && kount) {
			pf_mult = pf_sat((uint64_t)pf_mult * kount);
			pf_merge(&f, 0);
		} else
			pf_merge(&f, 1);
		pf_mult = m;
	}
	kn_inspect(c, form, lvar, it, body, &gi);
	if (indep_reds != NIL || indep_greds != NIL || indep_memos != NIL)
		gi.flags |= PLNK_FLAG_GLOBAL; /* reductions and pure memo tables run on CPU workers */
	plan = plan_decide(&f, leaf, indep_depth, has_const, kount, cbits, ctxb, &gi, &segs, &thr, &small, &item,
			   &gpu_launch, &gpu_per, &gpu_lat, &cpu_per, &gpu_refuse);
	if (indep_depth == 0)
		plan_keep_prices(lowering_fn ? lowering_fn : "?", pf_sum_ops(&f), &gi);
	if (gpu_refuse > PLNK_GPU_UNCAL && gpu_refuse < PLNK_GPU_PRICE) {
		fprintf(stderr, "ctil: GPU refused: %s", gpu_refuse_reasons[gpu_refuse]);
		if (gi.why)
			fprintf(stderr, " (%s, %s)", gi.why, where(gi.why_form));
		fprintf(stderr, "\n");
	} else if ((gpu_refuse == PLNK_GPU_PRICE || gpu_refuse == PLNK_GPU_OK) && ctil_opt.independent &&
		   !strcmp(ctil_opt.independent, "gpu")) {
		/* ctil --independent gpu: the loop on the GPU for every count, whatever the price */
		segs.n = 0;
		plan_segs_add(&segs, 1u, PLAN_GPU, 0u);
		plan = PLAN_GPU;
		thr = 0;
	}
	if (ctil_opt.plan_debug) {
		int k, d;
		fprintf(stderr, "ctil: plan %s:%ld %s: %s", lowering_fn ? lowering_fn : "?", (long)OBJ_LINE(form),
			c->sp ? c->sp->cname : "", plan_name[plan]);
		if (segs.n > 1) {
			fprintf(stderr, " (");
			for (k = 0; k < segs.n; k++)
				fprintf(stderr, "%sn >= %u: %s", k ? ", " : "", segs.from[k], plan_name[segs.plan[k]]);
			fprintf(stderr, ")");
		}
		if (gpu_refuse == PLNK_GPU_OK || gpu_refuse == PLNK_GPU_PRICE)
			fprintf(stderr, " (gpu%s: launch=%llu per=%llu lane=%llu cpu_per=%llu fs, %s)",
				gpu_refuse == PLNK_GPU_PRICE ? " by price" : "", (unsigned long long)gpu_launch,
				(unsigned long long)gpu_per, (unsigned long long)gpu_lat, (unsigned long long)cpu_per,
				plan_gpu_measured ? "the kernel's measures" : "the lane probe's: a lower bound");
		fprintf(stderr, "; leaf %d nest %d count %s%u bits %d ctx %u wmax %u item %.1f cycles; facts", leaf,
			indep_depth, has_const ? "" : "max ", has_const ? kount : (cbits >= 32 ? 0xFFFFFFFFu : (1u << cbits) - 1),
			cbits, ctxb, f.wmax, (double)item / 1000.0);
		for (k = 0; k < PF_CLASSES; k++)
			for (d = 0; d < PF_DEPTHS; d++)
				if (f.n[k][d])
					fprintf(stderr, " %d.%d:%u", k, d, f.n[k][d]);
		fprintf(stderr, "\n");
	}
	/* ctil --independent: a plan it does not allow is the workers (the GPU's), the plan of one thread (the
	 * workers'), or serial; one that the loop does not want is the plan of one thread */
	{
		plan_segs all = segs;
		int i, lanes = indep_decl(CDR(CDR(form))) == 2;
		segs.n = 0;
		for (i = 0; i < all.n; i++) {
			int p = all.plan[i];
			if (lanes && (p == PLAN_GPU || p == PLAN_WORKERS))
				p = small;
			if (p == PLAN_GPU && !indep_allows("gpu"))
				p = indep_allows("workers") ? PLAN_WORKERS : small;
			if (p == PLAN_WORKERS && !indep_allows("workers"))
				p = small;
			if ((p == PLAN_SERIAL || p == PLAN_LANES) && !indep_allows(plan_name[p]))
				p = PLAN_SERIAL;
			plan_segs_add(&segs, all.from[i], p, all.slot[i]);
		}
	}
	/* Machine-independent multi-target dispatch (--multi-target without build-time --gpu-plan/--gpu-cal):
	 * emit CPU 1-thread, CPU workers, and embedded SPIR-V blob selected dynamically at runtime by
	 * CTIL_PASSPLAN_PICK across all runtime-probed/calibrated devices (Phase 1.5 ruling 2(b)). */
	{
		int emit_mt = 0;
		uint64_t cpu_small_mc = item, cpu_wrk_start_mc = 0, cpu_wrk_per_mc = item;
		uint32_t wrk_avail = 0;
		if (ctil_opt.multi_target && !plan_gpu_ok() && indep_depth == 0 && (gi.flags & PLNK_FLAG_KERNEL) &&
		    !(gi.flags & PLNK_FLAG_GLOBAL) && indep_reds == NIL && indep_greds == NIL && indep_memos == NIL &&
		    indep_allows("gpu") && indep_allows("workers") && plan_entry("PLNG-DOM-ROW")) {
			uint64_t a[8] = {0};
			uint64_t max_n = has_const ? (uint64_t)kount
						   : (cbits >= 32 ? UINT64_C(0xFFFFFFFF) : ((UINT64_C(1) << cbits) - 1u));
			a[0] = 0, a[1] = 3;
			cpu_small_mc = plan_call("PLNG-DOM-ROW", a);
			a[0] = 1, a[1] = 0;
			wrk_avail = (uint32_t)plan_call("PLNG-DOM-ROW", a);
			a[0] = 1, a[1] = 2;
			cpu_wrk_start_mc = plan_call("PLNG-DOM-ROW", a);
			a[0] = 1, a[1] = 3;
			cpu_wrk_per_mc = plan_call("PLNG-DOM-ROW", a);
			/* Skip emitting dead GPU blobs for tiny constant/bounded loops below any GPU dispatch floor. */
			if (cpu_small_mc > 0 && (max_n >= UINT64_C(50000000) / cpu_small_mc))
				emit_mt = 1;
		}
		pf_cur = NULL; /* counted already */
		if (emit_mt) {
			kn_emit_core(c, form, lvar, body, capt, it, nv, &gi, &f, 0, 0, 0, 0, 1, lb.p, base_ind, small,
				     cpu_small_mc, cpu_wrk_start_mc, cpu_wrk_per_mc, wrk_avail);
		} else {
			/* the cascade: the segments in order, each but the last under a test of the count against the
			 * next one's first; one segment, its plan alone */
			int i;
			for (i = 0; i < segs.n; i++) {
				int p = segs.plan[i], last = i == segs.n - 1;
				if (!last) {
					emit(c, "if (%s < UINT32_C(%u)) {", nv, segs.from[i + 1]);
					c->ind++;
				}
				if (p == PLAN_SERIAL || p == PLAN_LANES) {
					if (p == PLAN_LANES)
						emit(c, "CTIL_LANES");
					sb_add_depth(c->out, lb.p ? lb.p : "", c->ind - base_ind);
				} else if (p == PLAN_GPU)
					kn_emit(c, form, lvar, body, capt, it, nv, &gi, &f, gpu_launch, gpu_per,
						gpu_lat, cpu_per);
				else
					indep_workers(c, form, lvar, body, capt, it, nv);
				if (!last) {
					c->ind--;
					emit(c, "} else {");
					c->ind++;
				}
			}
			for (i = 0; i + 1 < segs.n; i++) {
				c->ind--;
				emit(c, "}");
			}
		}
		pf_cur = save_pf;
	}
	free(lb.p);
	indep_reds = save_reds;
	indep_greds = save_greds;
	indep_memos = save_memos;
	if (result != NIL)
		return lw_tail(c, result, want);
	return CV("0", lt_k(LT_NIL));
}

/* the loops' tables, with a calibration that prices an effort step (plan_keep_prices); none, no field */
int pass_engine_loops(FILE *out)
{
	if (loop_prices_n)
		fprintf(out, "static const struct ctil_loop_prices ctil_engine_loops[] = {\n%s};\n\n", loop_prices_c.p);
	return loop_prices_n;
}
