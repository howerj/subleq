/* 32-bit SUBLEQ VM, Richard James Howe, Public Domain */
#include <stdint.h>
#include <stdio.h>

typedef int32_t i32; /* avoid C signed overflow */
static const i32 n = -1; /* -1, special I/O addr */
static i32 m[1<<20], pc = 0;

int main(int argc, char **argv) {
	if (setvbuf(stdout, NULL, _IONBF, 0) < 0)
		return 1;
	if (argc < 2)
		return 2;
	FILE *f = fopen(argv[1], "rb");
		if (!f)
			return 3;
	for (int i = 0;;) {
		int ch = fgetc(f);
		if (ch < 0)
			break;
		m[i++] = (long)ch;
	}
	if (fclose(f) < 0)
		return 4;
	for (pc = 0; pc < (1ul << 19);) { /* halt if PC out of bounds */
		i32 a = m[pc], b = m[pc+1], c = m[pc+2];
		i32 da = 0;
		int jump = 0;
		if (a == n)
			da = getchar();
		else
			da = m[a];

		if (b == n) {
			putchar(da);
			fflush(stdout);
			jump = 1;
		} else {
			i32 db = m[b];
			i32 r = db - da;
			m[b] = r;
			jump = r <= 0;
		}
		if (jump)
			pc = c;
		else
			pc += 3;
	}
	return 0;
}
