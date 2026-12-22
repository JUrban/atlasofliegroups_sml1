/*
  The one foreign function of the lazy FPP checker (fpp2): ffiatlas.

  It forwards one line of text to an atlas process and returns the output
  line that starts with '@' (without the '@' and the newline).

  The atlas process is started on first use with the shell command in the
  environment variable FPP_ATLAS_CMD, for example

    FPP_ATLAS_CMD='cd /project && ./atlas --path=atlas-scripts \
                   --path=verified-fpp/atlas all.at fpp_E7_s.at'

  CakeML calling convention: c/clen is the query, a/alen the reply buffer.
  On return a[0],a[1] hold the reply length (big endian) and the reply
  follows.

  Failures are fatal.  Every query is followed by a marker command; if atlas
  prints the marker without having answered, or closes its output, the whole
  program stops with exit status 3.  A failure is never turned into an
  answer.

  Answers of the unitarity test can be kept on disk.  If FPP_CACHE_DIR is
  set, every answer to a query containing "fpp_uni(" is appended as a line
  "query<TAB>answer" to the file FPP_CACHE_DIR/NAME.log, where NAME is
  FPP_CACHE_NAME or the process id, and the answers in all *.log files of
  that directory are used instead of asking atlas again.  The files of other
  running processes are read again every FPP_CACHE_REFRESH seconds (2 by
  default), so that processes working on different parts of the same group
  share their answers.  A run that was interrupted is resumed by starting it
  again.  The directory must be used for one group and one version of the
  atlas scripts only.

  FPP_STATS=1    report the numbers of calls and the time spent in atlas
  FPP_SLOW=secs  report every atlas call that takes longer than this

  FPP_ATLAS_MAXRSS=megabytes  atlas keeps what it has computed and can grow
  to many gigabytes in a long run.  With this variable set, the memory of
  the atlas process is looked at every 50 queries, and when it is above the
  limit the process is stopped and a new one is started for the next query.
  Nothing but atlas's own tables is lost.

  This file is trusted, not verified.  The verified program treats what it
  returns as the value of a pure function of the query.
*/
#define _GNU_SOURCE
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <signal.h>
#include <dirent.h>
#include <time.h>
#include <sys/types.h>
#include <sys/stat.h>
#include <sys/wait.h>

static FILE *to_atlas = NULL, *from_atlas = NULL;
static pid_t atlas_pid = 0;
static unsigned long n_calls = 0, n_hits = 0, n_atlas = 0, n_restarts = 0;
static double t_atlas = 0.0;

static void die(const char *msg, const char *detail) {
  fprintf(stderr, "ffiatlas: %s%s%s\n", msg, detail ? ": " : "",
          detail ? detail : "");
  _exit(3);
}

static double now(void) {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return (double)ts.tv_sec + 1e-9 * (double)ts.tv_nsec;
}

/* ----- the atlas process ------------------------------------------------ */

static void start_atlas(void) {
  const char *cmd = getenv("FPP_ATLAS_CMD");
  int in[2], out[2];
  pid_t pid;
  if (cmd == NULL) die("FPP_ATLAS_CMD is not set", NULL);
  if (pipe(in) != 0 || pipe(out) != 0) die("cannot create pipes", NULL);
  pid = fork();
  if (pid < 0) die("cannot fork", NULL);
  if (pid == 0) {
    dup2(in[0], 0);
    dup2(out[1], 1);
    close(in[0]); close(in[1]); close(out[0]); close(out[1]);
    execl("/bin/sh", "sh", "-c", cmd, (char *)NULL);
    _exit(127);
  }
  close(in[0]); close(out[1]);
  signal(SIGPIPE, SIG_IGN);
  atlas_pid = pid;
  to_atlas = fdopen(in[1], "w");
  from_atlas = fdopen(out[0], "r");
  if (to_atlas == NULL || from_atlas == NULL) die("cannot open pipes", NULL);
}

/* Resident memory in kB of process pid, 0 if it cannot be read. */
static long rss_of(pid_t pid) {
  char path[64];
  long size = 0, res = 0;
  FILE *f;
  snprintf(path, sizeof path, "/proc/%ld/statm", (long)pid);
  f = fopen(path, "r");
  if (f == NULL) return 0;
  if (fscanf(f, "%ld %ld", &size, &res) != 2) res = 0;
  fclose(f);
  return res * (sysconf(_SC_PAGESIZE) / 1024);
}

/* Resident memory in kB of the shell that was started and of its children
   (atlas is the shell itself or a child of it, depending on the command). */
static long atlas_rss(void) {
  char path[96];
  long total = rss_of(atlas_pid), child;
  FILE *f;
  snprintf(path, sizeof path, "/proc/%ld/task/%ld/children",
           (long)atlas_pid, (long)atlas_pid);
  f = fopen(path, "r");
  if (f != NULL) {
    while (fscanf(f, "%ld", &child) == 1) total += rss_of((pid_t)child);
    fclose(f);
  }
  return total;
}

/* Ends the atlas process, which is idle: it sees the end of its input and
   quits.  The next query starts a new one. */
static void stop_atlas(void) {
  int status;
  fclose(to_atlas);
  fclose(from_atlas);
  to_atlas = from_atlas = NULL;
  waitpid(atlas_pid, &status, 0);
  atlas_pid = 0;
  n_restarts++;
}

/* Sends the query and the marker; returns the answer (malloc'ed). */
static char *ask_atlas(const unsigned char *c, long clen) {
  static char *line = NULL;
  static size_t cap = 0;
  char *reply = NULL;
  ssize_t n;
  if (to_atlas != NULL && n_atlas % 50 == 0) {
    const char *lim = getenv("FPP_ATLAS_MAXRSS");
    if (lim != NULL && atof(lim) > 0 && (double)atlas_rss() > 1024.0 * atof(lim))
      stop_atlas();
  }
  if (to_atlas == NULL) start_atlas();
  if (fwrite(c, 1, (size_t)clen, to_atlas) != (size_t)clen ||
      fputs("\nprints(\"@@\")\n", to_atlas) == EOF || fflush(to_atlas) != 0)
    die("cannot write to atlas", NULL);
  for (;;) {
    n = getline(&line, &cap, from_atlas);
    if (n <= 0) die("atlas closed its output", NULL);
    if (line[0] != '@') continue;
    while (n > 0 && (line[n-1] == '\n' || line[n-1] == '\r')) n--;
    line[n] = 0;
    if (strcmp(line, "@@") == 0) break;
    if (reply != NULL) die("two answers to one query", line);
    reply = strdup(line + 1);
  }
  if (reply == NULL) {
    char *q = strndup((const char *)c, (size_t)clen);
    die("no answer from atlas to", q);
  }
  return reply;
}

/* ----- answers kept on disk --------------------------------------------- */

struct ent { char *q, *r; struct ent *next; };
static struct ent **tab = NULL;
static size_t tabsize = 0, tabcount = 0;

struct src { char *path; long off; struct src *next; };
static struct src *srcs = NULL;

static const char *cache_dir = NULL;
static FILE *own = NULL;
static double last_refresh = -1e30, refresh_every = 2.0;

static unsigned long hash(const char *s, size_t n) {
  unsigned long h = 1469598103934665603UL;
  size_t i;
  for (i = 0; i < n; i++) { h ^= (unsigned char)s[i]; h *= 1099511628211UL; }
  return h;
}

static struct ent *find(const char *q, size_t n) {
  struct ent *e;
  if (tabsize == 0) return NULL;
  for (e = tab[hash(q, n) % tabsize]; e != NULL; e = e->next)
    if (strlen(e->q) == n && memcmp(e->q, q, n) == 0) return e;
  return NULL;
}

static void grow(void) {
  size_t nsize = tabsize == 0 ? (1UL << 16) : tabsize * 4, i;
  struct ent **ntab = calloc(nsize, sizeof *ntab);
  if (ntab == NULL) die("out of memory", NULL);
  for (i = 0; i < tabsize; i++) {
    struct ent *e = tab[i], *nx;
    for (; e != NULL; e = nx) {
      size_t h = hash(e->q, strlen(e->q)) % nsize;
      nx = e->next; e->next = ntab[h]; ntab[h] = e;
    }
  }
  free(tab); tab = ntab; tabsize = nsize;
}

static void put(const char *q, size_t qn, const char *r, size_t rn) {
  struct ent *e;
  size_t h;
  if (find(q, qn) != NULL) return;
  if (tabcount >= tabsize) grow();
  e = malloc(sizeof *e);
  if (e == NULL) die("out of memory", NULL);
  e->q = strndup(q, qn); e->r = strndup(r, rn);
  if (e->q == NULL || e->r == NULL) die("out of memory", NULL);
  h = hash(q, qn) % tabsize;
  e->next = tab[h]; tab[h] = e; tabcount++;
}

/* Reads the complete lines that were added to one file. */
static void read_src(struct src *s) {
  FILE *f = fopen(s->path, "r");
  char *line = NULL;
  size_t cap = 0;
  ssize_t n;
  if (f == NULL) return;
  if (fseek(f, s->off, SEEK_SET) == 0) {
    while ((n = getline(&line, &cap, f)) > 0) {
      char *t;
      if (line[n-1] != '\n') break;            /* still being written */
      s->off += (long)n;
      t = memchr(line, '\t', (size_t)n);
      if (t == NULL) continue;
      put(line, (size_t)(t - line), t + 1, (size_t)(n - 1 - (t + 1 - line)));
    }
  }
  free(line);
  fclose(f);
}

static void refresh(void) {
  DIR *d = opendir(cache_dir);
  struct dirent *de;
  struct src *s;
  if (d == NULL) die("cannot read the directory FPP_CACHE_DIR", cache_dir);
  while ((de = readdir(d)) != NULL) {
    size_t n = strlen(de->d_name);
    char *path;
    if (n < 5 || strcmp(de->d_name + n - 4, ".log") != 0) continue;
    if (asprintf(&path, "%s/%s", cache_dir, de->d_name) < 0)
      die("out of memory", NULL);
    for (s = srcs; s != NULL; s = s->next)
      if (strcmp(s->path, path) == 0) break;
    if (s == NULL) {
      s = malloc(sizeof *s);
      if (s == NULL) die("out of memory", NULL);
      s->path = path; s->off = 0; s->next = srcs; srcs = s;
    } else free(path);
  }
  closedir(d);
  for (s = srcs; s != NULL; s = s->next) read_src(s);
  last_refresh = now();
}

static void open_cache(void) {
  const char *name = getenv("FPP_CACHE_NAME"), *ev = getenv("FPP_CACHE_REFRESH");
  char *path;
  cache_dir = getenv("FPP_CACHE_DIR");
  if (cache_dir == NULL || cache_dir[0] == 0) { cache_dir = NULL; return; }
  if (ev != NULL) refresh_every = atof(ev);
  if (name != NULL) {
    if (asprintf(&path, "%s/%s.log", cache_dir, name) < 0)
      die("out of memory", NULL);
  } else if (asprintf(&path, "%s/p%ld.log", cache_dir, (long)getpid()) < 0)
    die("out of memory", NULL);
  own = fopen(path, "a");
  if (own == NULL) die("cannot write", path);
  free(path);
  refresh();
}

/* ----- the foreign function ---------------------------------------------- */

void ffiatlas(unsigned char *c, long clen, unsigned char *a, long alen) {
  static int started = 0;
  const char *reply;
  char *fresh = NULL;
  size_t n;
  int cached;
  if (!started) { started = 1; open_cache(); }
  n_calls++;
  cached = cache_dir != NULL &&
           memmem(c, (size_t)clen, "fpp_uni(", 8) != NULL &&
           memchr(c, '\t', (size_t)clen) == NULL &&
           memchr(c, '\n', (size_t)clen) == NULL;
  reply = NULL;
  if (cached) {
    struct ent *e = find((const char *)c, (size_t)clen);
    if (e == NULL && now() - last_refresh >= refresh_every) {
      refresh();
      e = find((const char *)c, (size_t)clen);
    }
    if (e != NULL) { reply = e->r; n_hits++; }
  }
  if (reply == NULL) {
    const char *slow = getenv("FPP_SLOW");
    double t0 = now(), dt;
    fresh = ask_atlas(c, clen);
    dt = now() - t0;
    t_atlas += dt; n_atlas++;
    if (slow != NULL && dt > atof(slow))
      fprintf(stderr, "slow %.1f %.*s -> %s\n", dt, (int)clen, c, fresh);
    reply = fresh;
    if (cached) {
      put((const char *)c, (size_t)clen, fresh, strlen(fresh));
      if (fwrite(c, 1, (size_t)clen, own) != (size_t)clen ||
          fputc('\t', own) == EOF || fputs(fresh, own) == EOF ||
          fputc('\n', own) == EOF || fflush(own) != 0)
        die("cannot write to the cache file", NULL);
    }
  }
  n = strlen(reply);
  if (n >= 65535 || (long)n + 2 > alen) die("answer too long", reply);
  a[0] = (unsigned char)((n >> 8) & 0xff);
  a[1] = (unsigned char)(n & 0xff);
  memcpy(a + 2, reply, n);
  free(fresh);
}

__attribute__((destructor)) static void report(void) {
  if (getenv("FPP_STATS") != NULL)
    fprintf(stderr,
            "ffiatlas: %lu calls, %lu answered from disk, %lu by atlas in %.1f s\n",
            n_calls, n_hits, n_atlas, t_atlas);
  if (n_restarts > 0)
    fprintf(stderr, "ffiatlas: atlas was restarted %lu times\n", n_restarts);
  if (to_atlas != NULL) { fputs("quit\n", to_atlas); fflush(to_atlas); }
}
