/* Regression test for Windows PE/COFF 4 KiB stack guard-page probing (#6407).
 * Functions with frames >= 4 KiB on PE targets must probe each 4 KiB page in descending order
 * so they never skip the Windows guard page and fault with STATUS_ACCESS_VIOLATION (0xC0000005). */

int smallframe(int n)
{
	volatile char buf[128];
	buf[0] = (char)n;
	buf[127] = (char)(n + 1);
	return (int)buf[0] + (int)buf[127];
}

int bigframe(int n)
{
	volatile char buf[32768];
	buf[0] = (char)n;
	buf[16384] = (char)(n + 2);
	buf[32767] = (char)(n + 1);
	return (int)buf[0] + (int)buf[16384] + (int)buf[32767];
}

int bigrec(int n)
{
	volatile char buf[16384];
	buf[0] = (char)n;
	buf[16383] = (char)(n + 1);
	if (n <= 0)
		return (int)buf[0] + (int)buf[16383];
	return bigrec(n - 1) + (int)buf[0];
}
