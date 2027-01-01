/* SPDX-License-Identifier: GPL-3.0-or-later */
#include <xcc/sys.h>

void __xcc_start(void)
{
    static const char line[] = "Linux user mode\n";
    static const char err[] = "stderr\n";
    __xcc_sys(XCC_SYS_WRITE, 1, (unsigned long)line, sizeof(line) - 1, 0, 0, 0);
    __xcc_sys(XCC_SYS_WRITE, 2, (unsigned long)err, sizeof(err) - 1, 0, 0, 0);
    __xcc_sys(XCC_SYS_EXIT, 7, 0, 0, 0, 0, 0);
}
