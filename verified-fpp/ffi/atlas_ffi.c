/*
  The one foreign function of the FPP checker: ffiatlas.

  It forwards one line of text to an atlas process and returns the first
  output line that starts with '@' (without the '@' and the newline).

  The atlas process is started on first use with the shell command in the
  environment variable FPP_ATLAS_CMD, for example

    FPP_ATLAS_CMD='cd /project && ./atlas --path=atlas-scripts \
                   --path=verified-fpp/atlas all.at fpp_F4.at'

  CakeML calling convention: c/clen is the query, a/alen the reply buffer.
  On return a[0],a[1] hold the reply length (big endian) and the reply
  follows; length 65535 signals failure.

  This file is trusted, not verified.  The verified program treats what it
  returns as the value of a pure function of the query.
*/
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <signal.h>
#include <sys/types.h>

static FILE *to_atlas = NULL, *from_atlas = NULL;
static unsigned long n_calls = 0;

static int start_atlas(void) {
  const char *cmd = getenv("FPP_ATLAS_CMD");
  int in[2], out[2];
  pid_t pid;
  if (cmd == NULL) {
    fprintf(stderr, "ffiatlas: FPP_ATLAS_CMD is not set\n");
    return 0;
  }
  if (pipe(in) != 0 || pipe(out) != 0) return 0;
  pid = fork();
  if (pid < 0) return 0;
  if (pid == 0) {
    dup2(in[0], 0);
    dup2(out[1], 1);
    close(in[0]); close(in[1]); close(out[0]); close(out[1]);
    execl("/bin/sh", "sh", "-c", cmd, (char *)NULL);
    _exit(127);
  }
  close(in[0]); close(out[1]);
  signal(SIGPIPE, SIG_IGN);
  to_atlas = fdopen(in[1], "w");
  from_atlas = fdopen(out[0], "r");
  return to_atlas != NULL && from_atlas != NULL;
}

static void fail(unsigned char *a, long alen) {
  if (alen >= 2) { a[0] = 0xff; a[1] = 0xff; }
}

void ffiatlas(unsigned char *c, long clen, unsigned char *a, long alen) {
  static char *line = NULL;
  static size_t cap = 0;
  ssize_t n;
  if (to_atlas == NULL && !start_atlas()) { fail(a, alen); return; }
  n_calls++;
  if (fwrite(c, 1, (size_t)clen, to_atlas) != (size_t)clen ||
      fputc('\n', to_atlas) == EOF || fflush(to_atlas) != 0) {
    fail(a, alen); return;
  }
  for (;;) {
    n = getline(&line, &cap, from_atlas);
    if (n <= 0) { fail(a, alen); return; }
    if (line[0] == '@') break;
  }
  while (n > 0 && (line[n-1] == '\n' || line[n-1] == '\r')) n--;
  n -= 1; /* drop the '@' */
  if (n < 0 || n >= 65535 || n + 2 > alen) { fail(a, alen); return; }
  a[0] = (unsigned char)((n >> 8) & 0xff);
  a[1] = (unsigned char)(n & 0xff);
  memcpy(a + 2, line + 1, (size_t)n);
}

/* Optional: report the number of oracle calls at exit (FPP_STATS=1). */
__attribute__((destructor)) static void report(void) {
  if (getenv("FPP_STATS") != NULL)
    fprintf(stderr, "ffiatlas: %lu calls\n", n_calls);
  if (to_atlas != NULL) { fputs("quit\n", to_atlas); fflush(to_atlas); }
}
