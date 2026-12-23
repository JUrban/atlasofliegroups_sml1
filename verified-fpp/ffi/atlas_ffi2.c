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
  that directory are used instead of asking atlas again (in memory only a
  127-bit hash of each query and its answer, true or false, are kept; a
  query with two different answers on disk stops the program).  The files of other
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

  FPP_ATLAS_MAXSEC=seconds  the same after every query that took longer
  than this.  (After a large computation an atlas process answers later
  queries many times more slowly than a new process does.)

  FPP_ATLAS_SPLIT=1  two atlas processes are used.  Before an fpp_uni
  query the first process is asked the same query with fpp_big in place of
  fpp_uni (is the infinitesimal character integral?); if the answer is
  "true" the query goes to the second process, otherwise, like all other
  queries, to the first.  (The Hermitian form at an integral infinitesimal
  character makes atlas build its largest blocks, and it is these that
  slow down the other queries; the queries that need them are best
  answered by one process that keeps them.)  FPP_ATLAS_MAXSEC then applies
  to the first process only.  Which process answers has no part in the
  answer.

  This file is trusted, not verified.  The verified program treats what it
  returns as the value of a pure function of the query.
*/
#define _GNU_SOURCE
#include <stdio.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <signal.h>
#include <dirent.h>
#include <time.h>
#include <fcntl.h>
#include <sys/types.h>
#include <sys/stat.h>
#include <sys/wait.h>

/* The atlas process in use, and the other one when there are two. */
static FILE *to_atlas = NULL, *from_atlas = NULL;
static pid_t atlas_pid = 0;
static unsigned long n_sent = 0;            /* queries sent to this one */
static struct { FILE *to, *from; pid_t pid; unsigned long sent; } other =
  { NULL, NULL, 0, 0 };
static int cur = 0;                         /* 0: first, 1: second */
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
  /* close-on-exec: an atlas process must not hold the pipes of the other
     one, or that one would never see the end of its input */
  if (pipe2(in, O_CLOEXEC) != 0 || pipe2(out, O_CLOEXEC) != 0)
    die("cannot create pipes", NULL);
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

/* Makes process k (0 or 1) the one in use. */
static void use_atlas(int k) {
  if (k != cur) {
    FILE *t = to_atlas, *f = from_atlas;
    pid_t p = atlas_pid;
    unsigned long n = n_sent;
    to_atlas = other.to; from_atlas = other.from;
    atlas_pid = other.pid; n_sent = other.sent;
    other.to = t; other.from = f; other.pid = p; other.sent = n;
    cur = k;
  }
}

/* Sends the query and the marker to the process in use; returns the
   answer (malloc'ed). */
static char *exchange(const unsigned char *c, long clen) {
  static char *line = NULL;
  static size_t cap = 0;
  char *reply = NULL;
  ssize_t n;
  if (to_atlas != NULL && n_sent % 50 == 0) {
    const char *lim = getenv("FPP_ATLAS_MAXRSS");
    if (lim != NULL && atof(lim) > 0 && (double)atlas_rss() > 1024.0 * atof(lim))
      stop_atlas();
  }
  if (to_atlas == NULL) start_atlas();
  n_sent++;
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

/* The process for a query.  With FPP_ATLAS_SPLIT set, the first process is
   asked the same query with fpp_big in place of fpp_uni, and the query
   goes to the second process if the answer is "true".  This choice has no
   part in the answer to the query. */
static int atlas_for(const unsigned char *c, long clen) {
  const char *split = getenv("FPP_ATLAS_SPLIT");
  const unsigned char *u;
  unsigned char *q;
  char *r;
  int big;
  if (split == NULL || atoi(split) <= 0) return 0;
  u = memmem(c, (size_t)clen, "fpp_uni(", 8);
  if (u == NULL) return 0;
  q = malloc((size_t)clen);
  if (q == NULL) die("out of memory", NULL);
  memcpy(q, c, (size_t)clen);
  memcpy(q + (u - c), "fpp_big(", 8);
  use_atlas(0);
  r = exchange(q, clen);
  big = strcmp(r, "true") == 0;
  if (!big && strcmp(r, "false") != 0) die("fpp_big: neither true nor false", r);
  free(r);
  free(q);
  return big;
}

/* Answers the query (malloc'ed). */
static char *ask_atlas(const unsigned char *c, long clen) {
  use_atlas(atlas_for(c, clen));
  return exchange(c, clen);
}

/* ----- answers kept on disk --------------------------------------------- */

/* In memory an answer is 16 bytes: a 127-bit hash of the question and one
   bit for the answer, which must be "true" or "false".  (The text of the
   question would take about 190 bytes, and a large group has tens of
   millions of questions.)  Two different questions get the same hash with
   probability about 2^-127 a pair.  If a question turns up with two
   different answers the program stops. */
struct ent { uint64_t a, b; };              /* a == 0: empty slot */
static struct ent *tab = NULL;
static size_t tabsize = 0, tabcount = 0;    /* tabsize is a power of two */

struct src { char *path; long off; struct src *next; };
static struct src *srcs = NULL;

static const char *cache_dir = NULL;
static FILE *own = NULL;
static double last_refresh = -1e30, refresh_every = 2.0;

static void hash2(const char *q, size_t n, uint64_t *pa, uint64_t *pb) {
  const unsigned char *s = (const unsigned char *)q;
  uint64_t a = 1469598103934665603ULL, b = 0x9E3779B97F4A7C15ULL ^ (uint64_t)n;
  size_t i;
  for (i = 0; i < n; i++) {
    a = (a ^ s[i]) * 1099511628211ULL;
    b = (b + s[i] + 1) * 0xFF51AFD7ED558CCDULL; b ^= b >> 29;
  }
  a ^= a >> 30; a *= 0xBF58476D1CE4E5B9ULL; a ^= a >> 27;
  a *= 0x94D049BB133111EBULL; a ^= a >> 31;
  b ^= b >> 33; b *= 0xC4CEB9FE1A85EC53ULL; b ^= b >> 33;
  if (a == 0) a = 1;
  *pa = a; *pb = b & ~(uint64_t)1;
}

/* -1: not there, 0: "false", 1: "true" */
static int find(const char *q, size_t n) {
  uint64_t a, b;
  size_t i;
  if (tabsize == 0) return -1;
  hash2(q, n, &a, &b);
  for (i = (size_t)a & (tabsize - 1); tab[i].a != 0; i = (i + 1) & (tabsize - 1))
    if (tab[i].a == a && (tab[i].b & ~(uint64_t)1) == b) return (int)(tab[i].b & 1);
  return -1;
}

static void grow(void) {
  size_t nsize = tabsize == 0 ? (1UL << 16) : tabsize * 2, i, j;
  struct ent *ntab = calloc(nsize, sizeof *ntab);
  if (ntab == NULL) die("out of memory", NULL);
  for (i = 0; i < tabsize; i++)
    if (tab[i].a != 0) {
      for (j = (size_t)tab[i].a & (nsize - 1); ntab[j].a != 0; j = (j + 1) & (nsize - 1)) ;
      ntab[j] = tab[i];
    }
  free(tab); tab = ntab; tabsize = nsize;
}

static void put(const char *q, size_t qn, const char *r, size_t rn) {
  uint64_t a, b;
  size_t i;
  int v, old;
  if (rn == 4 && memcmp(r, "true", 4) == 0) v = 1;
  else if (rn == 5 && memcmp(r, "false", 5) == 0) v = 0;
  else { char *t = strndup(r, rn); die("an answer that is neither true nor false", t); return; }
  old = find(q, qn);
  if (old >= 0) {
    if (old != v) { char *t = strndup(q, qn); die("two different answers to", t); }
    return;
  }
  if (4 * (tabcount + 1) > 3 * tabsize) grow();
  hash2(q, qn, &a, &b);
  for (i = (size_t)a & (tabsize - 1); tab[i].a != 0; i = (i + 1) & (tabsize - 1)) ;
  tab[i].a = a; tab[i].b = b | (uint64_t)v; tabcount++;
}

/* Reads the complete lines that were added to one file. */
static void read_src(struct src *s) {
  FILE *f;
  char *line = NULL;
  size_t cap = 0;
  ssize_t n;
  struct stat st;
  if (stat(s->path, &st) != 0 || (long)st.st_size <= s->off) return;
  f = fopen(s->path, "r");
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

/* the names of the files already known, as a set of hashes */
static uint64_t *seen = NULL;
static size_t seensize = 0, seencount = 0;

static int seen_add(uint64_t h) {          /* 1 if h was not there yet */
  size_t i;
  if (2 * (seencount + 1) > seensize) {
    size_t nsize = seensize == 0 ? 1024 : seensize * 2, j;
    uint64_t *n = calloc(nsize, sizeof *n);
    if (n == NULL) die("out of memory", NULL);
    for (i = 0; i < seensize; i++)
      if (seen[i] != 0) {
        for (j = (size_t)seen[i] & (nsize - 1); n[j] != 0; j = (j + 1) & (nsize - 1)) ;
        n[j] = seen[i];
      }
    free(seen); seen = n; seensize = nsize;
  }
  for (i = (size_t)h & (seensize - 1); seen[i] != 0; i = (i + 1) & (seensize - 1))
    if (seen[i] == h) return 0;
  seen[i] = h; seencount++;
  return 1;
}

static void refresh(void) {
  DIR *d = opendir(cache_dir);
  struct dirent *de;
  struct src *s;
  if (d == NULL) die("cannot read the directory FPP_CACHE_DIR", cache_dir);
  while ((de = readdir(d)) != NULL) {
    size_t n = strlen(de->d_name);
    uint64_t a, b;
    if (n < 5 || strcmp(de->d_name + n - 4, ".log") != 0) continue;
    hash2(de->d_name, n, &a, &b);
    if (!seen_add(a ^ b)) continue;
    s = malloc(sizeof *s);
    if (s == NULL || asprintf(&s->path, "%s/%s", cache_dir, de->d_name) < 0)
      die("out of memory", NULL);
    s->off = 0; s->next = srcs; srcs = s;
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
    int v = find((const char *)c, (size_t)clen);
    if (v < 0 && now() - last_refresh >= refresh_every) {
      refresh();
      v = find((const char *)c, (size_t)clen);
    }
    if (v >= 0) { reply = v ? "true" : "false"; n_hits++; }
  }
  if (reply == NULL) {
    const char *slow = getenv("FPP_SLOW");
    double t0 = now(), dt;
    fresh = ask_atlas(c, clen);
    dt = now() - t0;
    t_atlas += dt; n_atlas++;
    if (slow != NULL && dt > atof(slow))
      fprintf(stderr, "slow %.1f %.*s -> %s\n", dt, (int)clen, c, fresh);
    {
      const char *lim = getenv("FPP_ATLAS_MAXSEC");
      if (lim != NULL && atof(lim) > 0 && dt > atof(lim) && cur == 0)
        stop_atlas();
    }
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
  if (other.to != NULL) { fputs("quit\n", other.to); fflush(other.to); }
}
