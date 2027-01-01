/* unix-shared.c - unix.c for libcbcaot_lib_a64.so and libcbcaot_lib_x64.so (CBCAOT_SHARED): builds the unix resolute with
 * CTIL_NO_MAIN so the shared runtime exports no main(), and provides aot_resolute_main(argc, argv)
 * which sets the resolute's static argc/argv and invokes CTIL_N(main)().
 * SPDX-License-Identifier: GPL-3.0-or-later */
#define CTIL_NO_MAIN
#include "unix.c"

int aot_resolute_main(int argc, char **argv)
{
	if (!CTIL_N(mem) && mem_map(0) != 0) {
		perror(CTIL_NAME ": mmap of guest memory");
		return 1;
	}
	CTIL_N(argc) = argc;
	CTIL_N(argv) = argv;
	exit_status = 0;
#if defined(__linux__)
	prctl(PR_SET_TIMERSLACK, 1UL, 0UL, 0UL, 0UL);
#endif
	CTIL_N(main)();
	fflush(stdout);
	return exit_status;
}
