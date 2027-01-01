/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * glob.c: <glob.h>, the files whose paths a pattern names ([POSIX] glob),
 * by opendir() and fnmatch() of each of its parts.
 */
#include <dirent.h>
#include <errno.h>
#include <fnmatch.h>
#include <glob.h>
#include <limits.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>

struct walk {
	glob_t *g;
	int flags;
	int (*err)(const char *path, int e);
	char path[PATH_MAX]; /* what stands before the part at hand; a longer path is no file's */
};

static int
glob_push(struct walk *w, const char *path)
{
	glob_t *g = w->g;
	size_t at = g->gl_offs + g->gl_pathc;
	char **v = realloc(g->gl_pathv, (at + 2) * sizeof *v);
	size_t i;

	if (v == NULL)
		return GLOB_NOSPACE;
	if (g->gl_pathv == NULL)
		for (i = 0; i < g->gl_offs; i++)
			v[i] = NULL;
	g->gl_pathv = v;
	v[at] = strdup(path);
	if (v[at] == NULL)
		return GLOB_NOSPACE;
	v[at + 1] = NULL;
	g->gl_pathc++;
	return 0;
}

/* the N bytes at P hold a wildcard that no \ keeps from being one */
static int
glob_magic(const char *p, size_t n, int flags)
{
	size_t i;

	for (i = 0; i < n; i++) {
		if (p[i] == '\\' && !(flags & GLOB_NOESCAPE))
			i++;
		else if (p[i] == '*' || p[i] == '?' || p[i] == '[')
			return 1;
	}
	return 0;
}

static int glob_from(struct walk *w, size_t len, const char *p);

/* the path of LEN bytes is a file's that matches so far: on with the rest of the pattern at P, or it is one */
static int
glob_found(struct walk *w, size_t len, const char *p)
{
	struct stat st;

	if (*p == '/')
		return stat(w->path, &st) == 0 && S_ISDIR(st.st_mode) ? glob_from(w, len, p) : 0;
	if (lstat(w->path, &st) != 0)
		return 0;
	if ((w->flags & GLOB_MARK) && len + 1 < sizeof w->path && w->path[len - 1] != '/' && stat(w->path, &st) == 0 &&
	    S_ISDIR(st.st_mode))
		strcpy(w->path + len, "/");
	return glob_push(w, w->path);
}

static int
glob_from(struct walk *w, size_t len, const char *p)
{
	char part[NAME_MAX + 1];
	const struct dirent *e;
	size_t n, i, k;
	int rc = 0;
	DIR *d;

	for (; *p == '/'; p++) {
		if (len + 1 >= sizeof w->path)
			return 0;
		w->path[len++] = '/';
	}
	w->path[len] = 0;
	n = strcspn(p, "/");
	if (n == 0)
		return len == 0 ? 0 : glob_found(w, len, p);
	if (!glob_magic(p, n, w->flags)) {
		for (i = 0, k = len; i < n; i++) {
			if (p[i] == '\\' && !(w->flags & GLOB_NOESCAPE) && i + 1 < n)
				i++;
			if (k + 1 >= sizeof w->path)
				return 0;
			w->path[k++] = p[i];
		}
		w->path[k] = 0;
		return glob_found(w, k, p + n);
	}
	if (n >= sizeof part)
		return 0;
	memcpy(part, p, n);
	part[n] = 0;
	d = opendir(len == 0 ? "." : w->path);
	if (d == NULL)
		return (w->err != NULL && w->err(w->path, errno) != 0) || (w->flags & GLOB_ERR) ? GLOB_ABORTED : 0;
	while (rc == 0 && (e = readdir(d)) != NULL) {
		k = strlen(e->d_name);
		if (len + k >= sizeof w->path ||
		    fnmatch(part, e->d_name, FNM_PERIOD | (w->flags & GLOB_NOESCAPE ? FNM_NOESCAPE : 0)) != 0)
			continue;
		memcpy(w->path + len, e->d_name, k + 1);
		rc = glob_found(w, len + k, p + n);
	}
	closedir(d);
	return rc;
}

static int
glob_order(const void *a, const void *b)
{
	return strcmp(*(char *const *)a, *(char *const *)b);
}

int
glob(const char *restrict p, int flags, int (*err)(const char *path, int e), glob_t *restrict g)
{
	struct walk w;
	size_t had;
	int rc;

	if (!(flags & GLOB_APPEND)) {
		g->gl_pathc = 0;
		g->gl_pathv = NULL;
		if (!(flags & GLOB_DOOFFS))
			g->gl_offs = 0;
	}
	had = g->gl_pathc;
	w.g = g;
	w.flags = flags;
	w.err = err;
	rc = glob_from(&w, 0, p);
	if (rc == 0 && g->gl_pathc == had)
		rc = flags & GLOB_NOCHECK ? glob_push(&w, p) : GLOB_NOMATCH;
	if (!(flags & GLOB_NOSORT) && g->gl_pathc > had)
		qsort(g->gl_pathv + g->gl_offs + had, g->gl_pathc - had, sizeof *g->gl_pathv, glob_order);
	return rc;
}

void
globfree(glob_t *g)
{
	size_t i;

	for (i = 0; i < g->gl_pathc; i++)
		free(g->gl_pathv[g->gl_offs + i]);
	free(g->gl_pathv);
	g->gl_pathc = 0;
	g->gl_pathv = NULL;
}
