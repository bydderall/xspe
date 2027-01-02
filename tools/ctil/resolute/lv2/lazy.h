/* lazy.h - memory on demand on LV2, for lv2.c: addresses that take memory where they are touched, as every other host's have.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * LV2 gives a program addresses without memory (sys_mmapper_allocate_address), and it stops a thread that touches one and
 * says so in an event (lv2.c, MEM_WATCH). That thread puts zeroed memory there and lets the other one go on. So a table
 * costs what is used of it, and its bound can be the same as on a PC.
 *
 * A piece is one page of 64 KiB at first, and two after memory that is there already: a program has hundreds of tables,
 * and what the last piece of each has too much is lost. (What an event costs on a console is not measured yet.)
 *
 * What is given back (lazy_trim, lazy_free) is LV2's again in whole pieces, for that is how it unmaps.
 *
 * One thread touches it, MEM_WATCH aside: a second one could write to a piece between its mapping and its zeros, or to one
 * that is being given back. So the two never change the bits below at once: this thread stands still at a fault. */
#ifndef CTIL_ONE_THREAD
#error "memory on demand is for a program of one thread"
#endif
#define LAZY_PAGE 0x10000u
enum { LAZY = 1, LAZY_MOST = 2 /* pages of a piece */, LAZY_HOLES = 64, LAZY_AREAS = 9 /* all of LV2's addresses for it, of 256 MiB each */ };

static struct lazy_area {
	uint32_t at, bytes, used;
} lazy_areas[LAZY_AREAS];
static uint32_t lazy_n;
static uint32_t lazy_pages;      /* with memory */
static uint32_t lazy_most;       /* and the most there were */
static uint32_t lazy_pieces;     /* and how many pieces they are */
static uint8_t lazy_has[0x2000];   /* a bit for each page of LV2's 4 GiB: it has memory */
static uint8_t lazy_first[0x2000]; /* and: a piece begins there */
static struct lazy_hole {
	uint32_t at, bytes;
} lazy_holes[LAZY_HOLES]; /* addresses given back, for who asks for as much or less */
static uint32_t lazy_holes_n;

static int lazy_page_has(uint32_t page) { return lazy_has[page >> 3] >> (page & 7) & 1; }
static int lazy_page_first(uint32_t page) { return lazy_first[page >> 3] >> (page & 7) & 1; }

/* the area that holds address AT, or NULL */
static const struct lazy_area *lazy_area_of(uint32_t at)
{
	uint32_t i;
	for (i = 0; i < lazy_n; i++)
		if (at - lazy_areas[i].at < lazy_areas[i].used)
			return &lazy_areas[i];
	return NULL;
}

static void lazy_say(void)
{
	lv2_puts(CTIL_NAME ": memory on demand took ");
	put_num((uint64_t)lazy_most * LAZY_PAGE >> 10, 10, 1);
	lv2_puts(" KiB in ");
	put_num(lazy_pieces, 10, 1);
	lv2_puts(" pieces\n");
}

/* memory behind N pages from PAGE on -> 0 when LV2 has none left */
static int lazy_piece(uint32_t page, uint32_t n)
{
	uint32_t id = 0, at = page * LAZY_PAGE;
	if (LV2_SC(sys_mmapper_allocate_shared_memory, NO_SHM_KEY, (uint64_t)n * LAZY_PAGE, PAGE_64K, lv2_ptr(&id)))
		return 0;
	if (LV2_CALL(0, "memory on demand", sys_mmapper_map_shared_memory, at, id, PROT_RW)) {
		LV2_CALL(0, "memory on demand", sys_mmapper_free_shared_memory, id);
		return 0;
	}
	memset((void *)(uintptr_t)at, 0, (size_t)n * LAZY_PAGE);
	lazy_pieces++;
	lazy_first[page >> 3] |= (uint8_t)(1u << (page & 7));
	for (lazy_pages += n; n; n--, page++)
		lazy_has[page >> 3] |= (uint8_t)(1u << (page & 7));
	if (lazy_pages > lazy_most)
		lazy_most = lazy_pages;
	return 1;
}

/* the piece of N pages at PAGE is LV2's again -> 0 when it takes it not, and then it stays as it is */
static int lazy_piece_back(uint32_t page, uint32_t n)
{
	uint32_t id = 0;
	if (LV2_CALL(0, "memory given back", sys_mmapper_unmap_shared_memory, page * LAZY_PAGE, lv2_ptr(&id)))
		return 0;
	LV2_CALL(0, "memory given back", sys_mmapper_free_shared_memory, id);
	lazy_first[page >> 3] &= (uint8_t)~(1u << (page & 7));
	for (lazy_pages -= n; n; n--, page++)
		lazy_has[page >> 3] &= (uint8_t)~(1u << (page & 7));
	return 1;
}

/* the whole pages among BYTES at AT read as zeros again, and the pieces that are all among them are LV2's. The addresses
 * stay the program's */
static void lazy_trim(uint32_t at, uint64_t bytes)
{
	uint32_t page = (uint32_t)(((uint64_t)at + LAZY_PAGE - 1) / LAZY_PAGE), end = (uint32_t)((at + bytes) / LAZY_PAGE), e;
	for (; page < end; page = e) {
		e = page + 1;
		if (!lazy_page_has(page))
			continue;
		while (lazy_page_has(e) && !lazy_page_first(e))
			e++;
		if (lazy_page_first(page) && e <= end && lazy_piece_back(page, e - page))
			continue;
		if (e > end)
			e = end;
		memset((void *)(uintptr_t)(page * LAZY_PAGE), 0, (size_t)(e - page) * LAZY_PAGE);
	}
}

/* memory behind the address AT, which a thread touched: 1, or 0 where no area is or no memory is left. MEM_WATCH's alone */
static int lazy_fault(uint32_t at)
{
	const struct lazy_area *a = lazy_area_of(at);
	uint32_t page = at / LAZY_PAGE, first, end, n;
	if (!a)
		return 0;
	if (lazy_page_has(page))
		return 1; /* two threads touched it */
	first = a->at / LAZY_PAGE;
	end = first + (a->used + LAZY_PAGE - 1) / LAZY_PAGE;
	for (n = 0; n < LAZY_MOST && page - n > first && lazy_page_has(page - n - 1); n++)
		;
	if (!n)
		n = 1;
	if (n > end - page)
		n = end - page;
	if (n > AREA_UNIT / LAZY_PAGE - page % (AREA_UNIT / LAZY_PAGE)) /* LV2 maps within one area of its own */
		n = AREA_UNIT / LAZY_PAGE - page % (AREA_UNIT / LAZY_PAGE);
	for (first = 1; first < n && !lazy_page_has(page + first); first++)
		;
	n = first;
	if (lazy_piece(page, n) || (n > 1 && lazy_piece(page, 1)))
		return 1;
	lv2_puts(CTIL_NAME ": LV2 has no more memory\n");
	lazy_say();
	say_free();
	return 0;
}

/* LV2 itself reads or writes N bytes at P, and no event comes of what it touches */
static void lazy_touch(const void *p, uint64_t n)
{
	uint32_t at = lv2_ptr(p), page, last;
	if (!n || !lazy_area_of(at))
		return;
	last = (uint32_t)((at + n - 1) / LAZY_PAGE);
	for (page = at / LAZY_PAGE; page <= last; page++)
		if (!lazy_page_has(page))
			(void)*(const volatile uint8_t *)(uintptr_t)(page * LAZY_PAGE);
}

/* the bytes of addresses that LV2 has given */
static uint64_t lazy_addresses(void)
{
	uint64_t n = 0;
	uint32_t i;
	for (i = 0; i < lazy_n; i++)
		n += lazy_areas[i].bytes;
	return n;
}

/* addresses from LV2 for BYTES more: onto the last area, where they follow it, or an area of their own -> its place in I;
 * 0 where LV2 has none left */
static int lazy_more(uint32_t *i, uint64_t bytes)
{
	struct lazy_area *last = lazy_n ? &lazy_areas[lazy_n - 1] : NULL;
	uint32_t at = 0, tail = last ? last->bytes - last->used : 0;
	uint64_t size = (bytes - tail + AREA_UNIT - 1) / AREA_UNIT * AREA_UNIT;
	uint64_t whole = (bytes + AREA_UNIT - 1) / AREA_UNIT * AREA_UNIT;
	if (whole > 0x80000000u)
		return 0;
	if (last && !LV2_SC(sys_mmapper_allocate_address, size, PAGE_64K | ACCESS_ANY | FAULTS_SPU, AREA_UNIT, lv2_ptr(&at))) {
		if (at == last->at + last->bytes) {
			watch_area(at);
			last->bytes += (uint32_t)size;
			*i = lazy_n - 1;
			return 1;
		}
		LV2_CALL(0, "addresses for memory on demand", sys_mmapper_free_address, at);
	}
	if (lazy_n == LAZY_AREAS || LV2_CALL(0, "addresses for memory on demand", sys_mmapper_allocate_address, whole,
	                                     PAGE_64K | ACCESS_ANY | FAULTS_SPU, AREA_UNIT, lv2_ptr(&at))) {
		lv2_puts(CTIL_NAME ": memory on demand has addresses for ");
		put_num(lazy_addresses() >> 20, 10, 1);
		lv2_puts(" MiB, and not for ");
		put_num(bytes >> 20, 10, 1);
		lv2_puts(" MiB more\n");
		return 0;
	}
	lazy_areas[lazy_n] = (struct lazy_area){ .at = at, .bytes = (uint32_t)whole, .used = 0 };
	*i = lazy_n;
	__atomic_store_n(&lazy_n, lazy_n + 1, __ATOMIC_RELEASE);
	watch_area(at);
	return 1;
}

/* BYTES of LAZY_TAKE's at AT are given back, memory and addresses, once: twice would make one place two tables' */
static void lazy_free(uint32_t at, uint64_t bytes)
{
	const struct lazy_area *a = lazy_area_of(at);
	const char *why = NULL;
	uint32_t i;
	bytes = (bytes + LAZY_PAGE - 1) / LAZY_PAGE * LAZY_PAGE;
	if (at % LAZY_PAGE || !a || bytes > a->at + a->used - at)
		why = ": not of memory on demand: ";
	for (i = 0; i < lazy_holes_n && !why; i++)
		if (at - lazy_holes[i].at < lazy_holes[i].bytes || lazy_holes[i].at - at < bytes)
			why = ": given back already: ";
	if (why) {
		lv2_puts(CTIL_NAME);
		lv2_puts(why);
		put_num(bytes, 10, 1);
		lv2_puts(" bytes at ");
		put_num(at, 16, 8);
		lv2_putc('\n');
		lv2_fatal("memory given back is not the program's", "vfree");
	}
	lazy_trim(at, bytes);
	for (i = 0; i < lazy_holes_n; i++) /* one next to it grows */
		if (lazy_area_of(lazy_holes[i].at) == a &&
		    (lazy_holes[i].at + lazy_holes[i].bytes == at || at + bytes == lazy_holes[i].at)) {
			at = at < lazy_holes[i].at ? at : lazy_holes[i].at;
			bytes += lazy_holes[i].bytes;
			lazy_holes[i] = lazy_holes[--lazy_holes_n];
			i = UINT32_MAX;
		}
	if (lazy_holes_n == LAZY_HOLES) {
		lv2_puts(CTIL_NAME ": memory on demand keeps ");
		put_num(LAZY_HOLES, 10, 1);
		lv2_puts(" holes, and loses the addresses of one more\n");
		return;
	}
	lazy_holes[lazy_holes_n++] = (struct lazy_hole){ .at = at, .bytes = (uint32_t)bytes };
}

/* BYTES of zeroed memory on demand, or NULL: no addresses left. This, LAZY_TRIM and LAZY_FREE are the main thread's alone */
static void *lazy_take(uint64_t bytes)
{
	struct lazy_area *a;
	uint32_t i, at = 0;
	bytes = (bytes + LAZY_PAGE - 1) / LAZY_PAGE * LAZY_PAGE;
	for (i = 0; i < lazy_holes_n; i++)
		if (lazy_holes[i].bytes >= bytes) {
			at = lazy_holes[i].at;
			lazy_holes[i].at += (uint32_t)bytes;
			lazy_holes[i].bytes -= (uint32_t)bytes;
			if (!lazy_holes[i].bytes)
				lazy_holes[i] = lazy_holes[--lazy_holes_n];
			return (void *)(uintptr_t)at;
		}
	for (i = 0; i < lazy_n && lazy_areas[i].bytes - lazy_areas[i].used < bytes; i++)
		;
	if (i == lazy_n && !lazy_more(&i, bytes))
		return NULL;
	a = &lazy_areas[i];
	at = a->at + a->used;
	__atomic_store_n(&a->used, a->used + (uint32_t)bytes, __ATOMIC_RELEASE);
	return (void *)(uintptr_t)at;
}
