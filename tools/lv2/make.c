/* make.c - the steps of something that is made on the console, one program after the other: make.self, a signed program of
 * the package.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * LV2 gives a program no child: one program runs, and the next takes its place (sys_game_process_exitspawn2), with all the
 * memory that LV2 has. So each step is a program of its own, and this one runs between them. It is started by the menu,
 * and again by each step at its end (lv2.c, --back). All that it knows is in files beside it:
 *
 *   make.txt     the recipe, written by who starts it. "step NAME MIB PROGRAM" opens a step, and the lines below it are
 *                PROGRAM's file of options as they stand (lv2.c, NAME.txt). MIB is the memory that the step takes.
 *   make.state   "at N": step N was started, and its log says how it ended. "go N": begin with step N; without the file,
 *                with the first. A recipe that failed leaves "go N" of the step that failed. The recipe's length and sum
 *                stand behind N: with another recipe the file says nothing, and that one begins with its first step.
 *                Is there no word of step N's end, then the console was switched off in the middle of it, or LV2 ended it:
 *                nothing but a person starts this program then, and step N is done anew.
 *   make.log     a line "[N/ALL] NAME ..." for each step, which is how the menu's builder says it on a PC
 *                (tools/gui/build.c), and at last "make: done" or why not.
 *   make.N.log   what step N said.
 *
 * A step is started only when LV2 has the memory for it; if not, both numbers are said. One that fails ends the recipe. The
 * menu comes back in every case. */
#include "lv2sc.h"
#include "lv2prx.h"

LV2_PRX(void, sys_game_process_exitspawn2, uint32_t path, uint32_t argv, uint32_t envp, uint32_t data, uint32_t size, int32_t priority, uint64_t flags);

enum {
	PATH_BYTES = 1024, RECIPE_BYTES = 0x10000,
	TAIL_BYTES = 4096, /* of a step's log: lv2.c says a few lines more after the word of the end */
	READ = 0, NEW = 01101, MORE = 02101 /* sys_fs_open's flags: write, create, and truncate or append */
};
static const char menu[] = "bar.self", own[] = "make.self", over[] = "the run is over, status ";

struct step {
	const char *name, *program, *options;
	uint32_t name_n, program_n, options_n, mib;
};

static char dir[PATH_BYTES], recipe[RECIPE_BYTES], tail[TAIL_BYTES], said[4096];
static uint32_t dir_n, recipe_n, recipe_sum, said_n;

static uint32_t length(const char *s)
{
	uint32_t n = 0;
	while (s[n])
		n++;
	return n;
}

static void say_n(const char *s, uint32_t n)
{
	while (n-- && said_n < sizeof said)
		said[said_n++] = *s++;
}
static void say(const char *s) { say_n(s, length(s)); }
static void say_number(uint32_t v)
{
	char d[10];
	uint32_t n = sizeof d;
	do
		d[--n] = (char)('0' + v % 10);
	while (v /= 10);
	say_n(d + n, sizeof d - n);
}

/* the file NAME, N letters of it, with END behind it, beside this program */
static const char *beside(const char *name, uint32_t n, const char *end)
{
	static char path[2][PATH_BYTES];
	static uint32_t turn;
	char *to = path[turn ^= 1];
	uint32_t i, k = 0;
	for (i = 0; i < dir_n && k < PATH_BYTES - 1; i++)
		to[k++] = dir[i];
	for (i = 0; i < n && k < PATH_BYTES - 1; i++)
		to[k++] = name[i];
	for (i = 0; end[i] && k < PATH_BYTES - 1; i++)
		to[k++] = end[i];
	to[k] = 0;
	return to;
}
static const char *file(const char *name) { return beside(name, length(name), ""); }
/* make.N.log */
static const char *step_log(uint32_t n)
{
	char name[24] = "make.";
	uint32_t from = said_n, k = 5, i;
	say_number(n); /* (its digits, borrowed from what is said) */
	for (i = from; i < said_n && k < sizeof name; i++)
		name[k++] = said[i];
	said_n = from;
	return beside(name, k, ".log");
}

/* at most MAX bytes of a file, with LAST its last ones -> how many, or -1 when there is no such file */
static int32_t get(const char *path, char *to, uint32_t max, int last)
{
	uint32_t fd = 0, n = 0;
	uint64_t pos = 0, got = 1;
	if (LV2_SC(sys_fs_open, lv2_ptr(path), READ, lv2_ptr(&fd), 0, 0, 0))
		return -1;
	if (last && !LV2_SC(sys_fs_lseek, fd, 0, 2, lv2_ptr(&pos)))
		LV2_SC(sys_fs_lseek, fd, pos > max ? pos - max : 0, 0, lv2_ptr(&pos));
	while (n < max && got && !LV2_SC(sys_fs_read, fd, lv2_ptr(to + n), max - n, lv2_ptr(&got)))
		n += (uint32_t)got;
	LV2_SC(sys_fs_close, fd);
	return (int32_t)n;
}

static int put(const char *path, uint32_t how, const char *s, uint32_t n)
{
	uint32_t fd = 0;
	uint64_t done = 0;
	int64_t r;
	if (LV2_SC(sys_fs_open, lv2_ptr(path), how, lv2_ptr(&fd), 0666, 0, 0))
		return -1;
	r = n ? LV2_SC(sys_fs_write, fd, lv2_ptr(s), n, lv2_ptr(&done)) : 0;
	return LV2_SC(sys_fs_close, fd) || r || done != n ? -1 : 0;
}

/* what was said, into the log and LV2's TTY */
static void tell(void)
{
	uint32_t n = 0;
	LV2_SC(sys_tty_write, 0, lv2_ptr(said), said_n, lv2_ptr(&n));
	put(file("make.log"), MORE, said, said_n);
	said_n = 0;
}

static void start(const char *path)
{
	/* (the priority and the stack of 1 MiB: lv2.c) */
	sys_game_process_exitspawn2(lv2_ptr(path), 0, 0, 0, 0, 1001, 0x70);
}

/* make.state's line: WHAT ("go " or "at "), N and which recipe it is of */
static void say_state(const char *what, uint32_t n)
{
	say(what);
	say_number(n);
	say(" ");
	say_number(recipe_n);
	say(" ");
	say_number(recipe_sum);
	say("\n");
}
static int state(const char *what, uint32_t n)
{
	uint32_t from = said_n;
	int r;
	say_state(what, n);
	r = put(file("make.state"), NEW, said + from, said_n - from);
	said_n = from;
	return r;
}

/* the recipe ends here, and the menu comes back. AGAIN: the step to begin with the next time, 0 with the first */
static int end(uint32_t again)
{
	said_n = said_n < sizeof said ? said_n : sizeof said - 1;
	say("\n");
	tell();
	if (!again || state("go ", again))
		LV2_SC(sys_fs_unlink, lv2_ptr(file("make.state")));
	/* (what LV2 does for a program that is not there is not measured: it may not come back, so the menu is looked for first) */
	if (get(file(menu), tail, 0, 0) >= 0)
		start(file(menu));
	return 1; /* no menu, or LV2 came back: the system's menu */
}

/* the number at S, before END -> how many digits it has */
static uint32_t number(const char *s, const char *stop, uint32_t *v)
{
	uint32_t n = 0;
	for (*v = 0; s + n < stop && s[n] >= '0' && s[n] <= '9' && *v < 100000000u; n++)
		*v = *v * 10 + (uint32_t)(s[n] - '0');
	return n;
}

static int begins(const char *s, const char *stop, const char *with)
{
	while (*with && s < stop && *s == *with)
		s++, with++;
	return !*with;
}

/* make.state -> the step that it names, with *AT whether that one was started; 0 when it is of another recipe or there is
 * none */
static uint32_t stood(int *at)
{
	int32_t got = get(file("make.state"), tail, sizeof tail, 0);
	uint32_t n = 0, i;
	*at = got > 0 && begins(tail, tail + got, "at ");
	if (got > 3)
		number(tail + 3, tail + got, &n);
	say_state(*at ? "at " : "go ", n);
	for (i = 0; i < said_n && (int32_t)i < got && said[i] == tail[i]; i++)
		;
	n = i == said_n && (int32_t)i == got ? n : 0;
	*at = *at && n;
	said_n = 0;
	return n;
}

/* the recipe's step WANT in *S -> how many there are; 0 and a word of it when a line is none */
static uint32_t steps(uint32_t want, struct step *s)
{
	const char *p = recipe, *stop = recipe + recipe_n, *q;
	struct step at = { 0, 0, 0, 0, 0, 0, 0 };
	uint32_t n = 0, line = 0, k;
	for (; p < stop; p = q + 1) {
		for (q = p; q < stop && *q != '\n'; q++)
			;
		line++;
		if (begins(p, q, "step ")) {
			n++;
			at.name = p += 5;
			while (p < q && *p != ' ')
				p++;
			at.name_n = (uint32_t)(p - at.name);
			p += p < q;
			k = number(p, q, &at.mib);
			p += k;
			at.program = p + 1;
			at.program_n = p < q ? (uint32_t)(q - at.program) : 0;
			at.options = q < stop ? q + 1 : q;
			at.options_n = 0;
			if (!at.name_n || !k || !at.program_n || *p != ' ') {
				say("make: line ");
				say_number(line);
				say(" of make.txt is no \"step NAME MIB PROGRAM\"");
				return 0;
			}
		} else if (!n && q > p) {
			say("make: line ");
			say_number(line);
			say(" of make.txt stands before the first step");
			return 0;
		} else {
			at.options_n = (uint32_t)((q < stop ? q + 1 : q) - at.options);
		}
		if (n == want)
			*s = at;
	}
	if (!n)
		say("make: make.txt has no step");
	return n;
}

/* the letters of a program's name without its .self, as lv2.c calls its files */
static uint32_t stem(const struct step *s)
{
	uint32_t n = s->program_n;
	return n > 5 && begins(s->program + n - 5, s->program + n, ".self") ? n - 5 : n;
}

/* how step N ended -> 1: it was right; 0: it failed; -1: there is no word of its end. The last two are said */
static int ended(uint32_t n, const struct step *s)
{
	const char *log = beside(s->program, stem(s), ".log"), *to = step_log(n), *p;
	int32_t got = get(log, tail, sizeof tail, 1);
	uint32_t status = 0, found = 0;
	for (p = tail; got > 0 && p < tail + got; p++)
		if (begins(p, tail + got, over) && number(p + sizeof over - 1, tail + got, &status))
			found = 1;
	if (got >= 0) {
		LV2_SC(sys_fs_unlink, lv2_ptr(to));
		LV2_SC(sys_fs_rename, lv2_ptr(log), lv2_ptr(to));
	}
	if (found && !status)
		return 1;
	say("make: ");
	say_n(s->name, s->name_n);
	if (found) {
		say(" ended with status ");
		say_number(status);
	} else {
		say(got < 0 ? " said nothing: it did not start" : " did not come to its end");
	}
	if (got >= 0) {
		say(": make.");
		say_number(n);
		say(".log");
	}
	return found ? 0 : -1;
}

int main(int argc, char **argv, char **envp)
{
	struct {
		uint32_t total, free;
	} memory = { 0, 0 };
	struct step s = { 0, 0, 0, 0, 0, 0, 0 };
	uint32_t i, n, all, fd = 0;
	int32_t got;
	int at;
	const char *path;
	(void)envp;
	for (i = 0; argc > 0 && argv[0][i] && i < sizeof dir; i++) {
		dir[i] = argv[0][i];
		if (dir[i] == '/')
			dir_n = i + 1;
	}
	got = get(file("make.txt"), recipe, sizeof recipe, 0);
	recipe_n = got < 0 ? 0 : (uint32_t)got;
	for (i = 0, recipe_sum = 2166136261u; i < recipe_n; i++) /* (FNV-1a) */
		recipe_sum = (recipe_sum ^ (uint8_t)recipe[i]) * 16777619u;
	n = stood(&at);
	if (!at) /* a start by the menu, not by a step's end */
		LV2_SC(sys_fs_unlink, lv2_ptr(file("make.log")));
	n = n ? n : 1;
	if (got < 0 || recipe_n == sizeof recipe) {
		say(got < 0 ? "make: there is no make.txt" : "make: make.txt has 65536 bytes or more, and 65535 fit");
		return end(0);
	}
	all = steps(n, &s);
	if (!all)
		return end(0);
	if (n > all) {
		say("make: make.state names step ");
		say_number(n);
		say(" of ");
		say_number(all);
		return end(0);
	}
	if (at) {
		int how = ended(n, &s);
		if (!how)
			return end(n);
		if (how < 0)
			say("\n");
		else if (++n <= all)
			steps(n, &s);
	}
	if (n > all) {
		say("make: done");
		return end(0);
	}
	/* the system may still be taking back what the step before had: 2 s at most, as lv2.c waits */
	for (i = 0; i < 20 && !LV2_SC(sys_memory_get_user_memory_size, lv2_ptr(&memory)) && s.mib > memory.free >> 20; i++)
		LV2_SC(sys_timer_usleep, 100000);
	say("[");
	say_number(n);
	say("/");
	say_number(all);
	say("] ");
	say_n(s.name, s.name_n);
	say(": needs ");
	say_number(s.mib);
	say(" MiB, ");
	say_number(memory.free >> 20);
	say(" of ");
	say_number(memory.total >> 20);
	say(" are free\n");
	if (s.mib > memory.free >> 20) {
		say("make: no room for ");
		say_n(s.name, s.name_n);
		say(": not started");
		return end(n);
	}
	path = beside(s.program, s.program_n, "");
	if (LV2_SC(sys_fs_open, lv2_ptr(path), READ, lv2_ptr(&fd), 0, 0, 0)) {
		say("make: there is no ");
		say(path);
		return end(n);
	}
	LV2_SC(sys_fs_close, fd);
	tell();
	/* its options, and who is next. A log of an earlier run would be taken for this one's */
	LV2_SC(sys_fs_unlink, lv2_ptr(beside(s.program, stem(&s), ".log")));
	path = beside(s.program, stem(&s), ".txt");
	say("--back ");
	say(own);
	say("\n");
	got = put(path, NEW, said, said_n);
	said_n = 0;
	if (got || put(path, MORE, s.options, s.options_n) || state("at ", n)) {
		say("make: cannot write beside this program: ");
		say(path);
		return end(n);
	}
	start(beside(s.program, s.program_n, ""));
	say("make: LV2 did not start ");
	say_n(s.program, s.program_n);
	return end(n);
}
