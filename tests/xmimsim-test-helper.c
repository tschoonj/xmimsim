/*
 * Stand-in for the xmimsim executable in the job and batch tests: it does what
 * its options say and ignores everything else (the job passes the usual
 * xmimsim options and the name of the input file).
 *
 *   --lines=N      print N lines to stdout
 *   --errlines=N   print N lines to stderr
 *   --sleep=S      wait S seconds before exiting (until killed, in practice)
 *   --exit=C       exit code
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef _WIN32
#include <windows.h>
#else
#include <unistd.h>
#endif

int main(int argc, char *argv[]) {
	int lines = 0, errlines = 0, seconds = 0, code = 0;
	int i;

	for (i = 1 ; i < argc ; i++) {
		if (strncmp(argv[i], "--lines=", 8) == 0)
			lines = atoi(argv[i] + 8);
		else if (strncmp(argv[i], "--errlines=", 11) == 0)
			errlines = atoi(argv[i] + 11);
		else if (strncmp(argv[i], "--sleep=", 8) == 0)
			seconds = atoi(argv[i] + 8);
		else if (strncmp(argv[i], "--exit=", 7) == 0)
			code = atoi(argv[i] + 7);
	}

	for (i = 0 ; i < lines ; i++)
		fprintf(stdout, "line %d\n", i);
	fflush(stdout);
	for (i = 0 ; i < errlines ; i++)
		fprintf(stderr, "error line %d\n", i);
	fflush(stderr);

	if (seconds > 0) {
#ifdef _WIN32
		Sleep((DWORD) seconds * 1000);
#else
		sleep((unsigned int) seconds);
#endif
	}

	return code;
}
