/*
 * Stand-in for the xmimsim executable in the job and batch tests: it does what
 * its options say and ignores everything else (the job passes the usual
 * xmimsim options and the name of the input file).
 *
 *   --lines=N      print N lines to stdout
 *   --errlines=N   print N lines to stderr
 *   --sleep=S      wait S seconds before exiting (until killed, in practice)
 *   --exit=C       exit code
 *   --hold=S       (not on Windows) leave a background process that keeps the
 *                  output pipes open for S seconds after this one has exited
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef _WIN32
#include <windows.h>
#else
#include <unistd.h>
#include <signal.h>
#include <errno.h>
#endif

/* waits, but not for a test that has gone: owner is the process that started us */
#ifdef _WIN32
static void wait_seconds(int seconds, int owner) {
	Sleep((DWORD) seconds * 1000);
}
#else
static void wait_seconds(int seconds, pid_t owner) {
	int i;
	for (i = 0 ; i < seconds ; i++) {
		sleep(1);
		if (kill(owner, 0) != 0 && errno == ESRCH)
			return;
	}
}
#endif

int main(int argc, char *argv[]) {
	int lines = 0, errlines = 0, seconds = 0, code = 0, hold = 0;
	int i;
#ifdef _WIN32
	int owner = 0;
#else
	/* read before anything else: later, if we are done first, it is init */
	pid_t owner = getppid();
#endif

	for (i = 1 ; i < argc ; i++) {
		if (strncmp(argv[i], "--lines=", 8) == 0)
			lines = atoi(argv[i] + 8);
		else if (strncmp(argv[i], "--errlines=", 11) == 0)
			errlines = atoi(argv[i] + 11);
		else if (strncmp(argv[i], "--sleep=", 8) == 0)
			seconds = atoi(argv[i] + 8);
		else if (strncmp(argv[i], "--exit=", 7) == 0)
			code = atoi(argv[i] + 7);
		else if (strncmp(argv[i], "--hold=", 7) == 0)
			hold = atoi(argv[i] + 7);
	}

	for (i = 0 ; i < lines ; i++)
		fprintf(stdout, "line %d\n", i);
	fflush(stdout);
	for (i = 0 ; i < errlines ; i++)
		fprintf(stderr, "error line %d\n", i);
	fflush(stderr);

#ifndef _WIN32
	if (hold > 0 && fork() == 0) {
		/* the child keeps the inherited stdout and stderr open */
		wait_seconds(hold, owner);
		_exit(0);
	}
#endif

	if (seconds > 0)
		wait_seconds(seconds, owner);

	return code;
}
