/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * fnmatch.c: <fnmatch.h>, a name against a shell's pattern ([POSIX] fnmatch,
 * and 2.13 of its shell). A character is a byte, as in the C locale.
 */
#include <ctype.h>
#include <fnmatch.h>
#include <stddef.h>
#include <string.h>

static const struct {
	const char *name;
	int (*has)(int);
} classes[] = {
	{"alnum", isalnum}, {"alpha", isalpha}, {"blank", isblank}, {"cntrl", iscntrl}, {"digit", isdigit}, {"graph", isgraph},
	{"lower", islower}, {"print", isprint}, {"punct", ispunct}, {"space", isspace}, {"upper", isupper}, {"xdigit", isxdigit},
};

/* C against the bracket expression whose first byte after the [ is at *PP: 1 or 0, with *PP past the ], or -1 where no ]
 * ends it, and the [ is a [ */
static int
bracket(const char **pp, unsigned char c, int flags)
{
	const char *p = *pp, *first, *end;
	int not = *p == '!' || *p == '^', hit = 0;
	size_t i;

	p += not;
	for (first = p; *p != ']' || p == first;) {
		unsigned char lo, hi;

		if (p[0] == '[' && p[1] == ':' && (end = strstr(p + 2, ":]")) != NULL) {
			for (i = 0; i < sizeof classes / sizeof classes[0]; i++)
				if (strlen(classes[i].name) == (size_t)(end - p - 2) &&
				    memcmp(classes[i].name, p + 2, (size_t)(end - p - 2)) == 0 && classes[i].has(c))
					hit = 1;
			p = end + 2;
			continue;
		}
		if (*p == '\\' && !(flags & FNM_NOESCAPE))
			p++;
		if (*p == 0)
			return -1;
		lo = hi = (unsigned char)*p++;
		if (p[0] == '-' && p[1] != ']' && p[1] != 0) {
			p++;
			if (*p == '\\' && !(flags & FNM_NOESCAPE))
				p++;
			if (*p == 0)
				return -1;
			hi = (unsigned char)*p++;
		}
		if (lo <= c && c <= hi)
			hit = 1;
	}
	*pp = p + 1;
	return hit != not;
}

int
fnmatch(const char *p, const char *s, int flags)
{
	const char *start = s, *after = NULL, *from = NULL; /* past the last *, and where its rest began */

	for (;;) {
		const int slash = (flags & FNM_PATHNAME) && *s == '/';
		const int dot = (flags & FNM_PERIOD) && *s == '.' && (s == start || ((flags & FNM_PATHNAME) && s[-1] == '/'));
		const char *next = p + 1;
		int ok, in;

		if (*p == '*' && !dot) {
			after = p = next;
			from = s;
			continue;
		}
		if (*s == 0)
			return *p == 0 ? 0 : FNM_NOMATCH;
		if (*p == '?') {
			ok = !slash && !dot;
		} else if (*p == '[' && (in = bracket(&next, (unsigned char)*s, flags)) >= 0) {
			ok = in && !slash && !dot;
		} else {
			if (*p == '\\' && !(flags & FNM_NOESCAPE)) /* a last \ matches nothing */
				next = ++p + 1;
			ok = *p == *s && *p != 0;
		}
		if (ok) {
			p = next;
			s++;
			continue;
		}
		/* the last * takes one byte more */
		if (after == NULL || ((flags & FNM_PATHNAME) && *from == '/'))
			return FNM_NOMATCH;
		s = ++from;
		p = after;
	}
}
