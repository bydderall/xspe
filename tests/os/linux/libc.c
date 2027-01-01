/* SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdio.h>
#include <stdlib.h>

int main(int argc, char **argv)
{
    volatile int *p = malloc(2 * sizeof *p);
    if (!p || argc != 1 || !argv[0] || !argv[0][0])
        return 1;
    p[0] = 19;
    p[1] = 23;
    printf("Linux malloc %d\n", p[0] + p[1]);
    free((void *)p);
    return 7;
}
