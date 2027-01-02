/* SPDX-License-Identifier: GPL-3.0-or-later */
/* C11 6.5.2.4 and 6.5.3.1. Check the expression result separately from the stored value. */
#include <stdio.h>

struct bits {
	unsigned left : 3;
	_Bool b : 1;
	unsigned right : 4;
};

#define CHECK(x, expr, value, stored) do { \
	(x) = start; \
	int result = (expr); \
	if (result != (value) || (x) != (stored)) return __LINE__; \
	printf("%d%d", result, (int)(x)); \
} while (0)
#define BOTH(x) do { \
	CHECK(x, ++(x), 1, 1); \
	CHECK(x, (x)++, start, 1); \
	CHECK(x, --(x), !start, !start); \
	CHECK(x, (x)--, start, !start); \
} while (0)

int main(void)
{
	for (int start = 0; start <= 1; start++) {
		_Bool local;
		volatile _Bool cells[2] = {0, 1};
		struct bits pair = {5, 0, 11};
		BOTH(local);
		BOTH(cells[0]);
		BOTH(pair.b);
		if (pair.left != 5 || pair.right != 11) return 1;
		int i = 0;
		cells[0] = start;
		int old = cells[i++]--;
		if (i != 1 || old != start || cells[0] != !start || cells[1] != 1) return 2;
	}
	return 0;
}
