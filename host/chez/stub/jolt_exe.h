/* jolt_exe.h: what every jolt executable's C main shares. The three mains are
 * the launcher stub (launcher.c), the jolt binary's own (build-jolt.ss) and a
 * cc-linked app's (build.ss bld-write-exe-main!).
 *
 *   Sbuild_heap(0, jolt_exe_init);
 *   ...
 *   Sscheme_deinit();
 *   jolt_exe_end(status);
 *
 * A --library build has no main and never includes this: the process and its
 * end belong to the host there.
 *
 * THE END OF THE PROCESS is C's exit(), so what a native library left to do
 * there is done: its atexit functions and destructors run and C stdio is
 * flushed. A library's teardown frees state that a thread still inside the
 * library is using, though. OpenSSL's does, and an exit during a TLS handshake
 * died with SIGSEGV (#2481). The JVM ends through exit() too, and stops its
 * threads first; so does jolt_exe_end.
 *
 * Stopping them has three parts:
 *
 *   1. A collection is requested. A thread running Scheme waits for it at its
 *      next safe point, and one inside a C call does when the call returns. It
 *      never starts, as the exiting thread doesn't take part. (Without
 *      chez-patches/0019 a thread can make up to 1000 more C calls first.)
 *   2. The exiting thread waits until all the others sleep, for at most
 *      JOLT_EXE_SETTLE_MS. That lets a short C call finish: a thread stopped
 *      in the middle of one can hold a lock the teardown needs, malloc's say.
 *   3. A signal holds each one where it is. A thread that sleeps inside a
 *      library (a socket read) would otherwise wake up in the middle of the
 *      teardown.
 *
 * The hold ends after JOLT_EXE_HOLD_MS. A held thread can still have a lock the
 * teardown wants, or be the one a library's handler waits for, and the exit
 * would never finish. From then on this is a plain exit().
 *
 * Only threads jolt started are stopped, and the main thread. A library's own
 * threads are its handler's business: it may have to tell them to stop and join
 * them.
 */
#ifndef JOLT_EXE_H
#define JOLT_EXE_H

#include <stdio.h>
#include <stdlib.h>
#include "jolt_zlib.h"

#ifndef _WIN32
#include <errno.h>
#include <pthread.h>
#include <signal.h>
#include <string.h>
#include <time.h>
#include <unistd.h>
#ifdef __APPLE__
#include <mach/mach.h>
#endif
#ifdef __linux__
#include <fcntl.h>
#include <sys/syscall.h>
#endif
#ifdef __GLIBC__
#include <dlfcn.h>
#include <stdio_ext.h>
#endif

#define JOLT_EXE_SETTLE_MS 300
#define JOLT_EXE_HOLD_MS 5000
/* How long to wait for the held threads to say so. One that has the signal
   blocked never does. */
#define JOLT_EXE_ACK_MS 100
/* A signal jolt never blocks in a thread (concurrency.ss jolt-user-signals) and
   that nothing else sends one. */
#define JOLT_EXE_HOLD_SIGNAL SIGVTALRM

/* Chez's request for a collection, from c/schsig.c. scheme.h doesn't have it. */
extern void S_fire_collector(void);

struct jolt_exe_thread {
  struct jolt_exe_thread *next, **link;
  pthread_t self;
#ifdef __linux__
  long tid;
#endif
  long long rest;   /* jolt_exe_rest when last asked */
};

static struct jolt_exe_thread *jolt_exe_threads;
static pthread_mutex_t jolt_exe_threads_mu = PTHREAD_MUTEX_INITIALIZER;
static pthread_key_t jolt_exe_thread_key;
static int jolt_exe_ending;               /* set once, by the thread that exits */
static pthread_t jolt_exe_ender;
static struct timespec jolt_exe_hold_end; /* CLOCK_MONOTONIC */
static volatile int jolt_exe_held;

static void jolt_exe_thread_gone(void *p) {
  struct jolt_exe_thread *t = (struct jolt_exe_thread *)p;
  pthread_mutex_lock(&jolt_exe_threads_mu);
  *t->link = t->next;
  if (t->next != NULL) t->next->link = t->link;
  pthread_mutex_unlock(&jolt_exe_threads_mu);
  free(t);
}

/* The calling thread is one of jolt's, until it ends. Every thread jolt starts
   calls this first (rt.ss). */
static void jolt_exe_thread(void) {
  struct jolt_exe_thread *t;
  if (pthread_getspecific(jolt_exe_thread_key) != NULL) return;
  if ((t = (struct jolt_exe_thread *)malloc(sizeof *t)) == NULL) return;
  t->self = pthread_self();
#ifdef __linux__
  t->tid = syscall(SYS_gettid);
#endif
  t->rest = -1;
  if (pthread_setspecific(jolt_exe_thread_key, t) != 0) { free(t); return; }
  pthread_mutex_lock(&jolt_exe_threads_mu);
  t->next = jolt_exe_threads;
  t->link = &jolt_exe_threads;
  if (t->next != NULL) t->next->link = &t->next;
  jolt_exe_threads = t;
  pthread_mutex_unlock(&jolt_exe_threads_mu);
}

static long jolt_exe_ms_until(const struct timespec *end) {
  struct timespec now;
  clock_gettime(CLOCK_MONOTONIC, &now);
  return (long)(end->tv_sec - now.tv_sec) * 1000 + (end->tv_nsec - now.tv_nsec) / 1000000;
}

static struct timespec jolt_exe_ms_from_now(long ms) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  t.tv_sec += ms / 1000;
  t.tv_nsec += (ms % 1000) * 1000000;
  if (t.tv_nsec >= 1000000000) { t.tv_sec += 1; t.tv_nsec -= 1000000000; }
  return t;
}

static void jolt_exe_nap(long us) {
  struct timespec t;
  t.tv_sec = us / 1000000;
  t.tv_nsec = (us % 1000000) * 1000;
  nanosleep(&t, NULL);
}

/* JOLT_EXE_HOLD_SIGNAL's handler: hold a jolt thread until the hold ends. A
   stray one, from a program's own timer, passes. */
static void jolt_exe_hold(int sig) {
  int saved = errno;
  long ms;
  (void)sig;
  if (pthread_getspecific(jolt_exe_thread_key) != NULL
      && !pthread_equal(pthread_self(), jolt_exe_ender)) {
    __atomic_add_fetch(&jolt_exe_held, 1, __ATOMIC_SEQ_CST);
    while ((ms = jolt_exe_ms_until(&jolt_exe_hold_end)) > 0) jolt_exe_nap(ms * 1000);
  }
  errno = saved;
}

/* -1 for a thread that is running, or else a number that has changed once it has
   run again: how often it has gone to sleep on Linux, the CPU time it has used on
   macOS. 0 for one that can't be asked about. */
static long long jolt_exe_rest(const struct jolt_exe_thread *t) {
#if defined(__linux__)
  static char status[16384];   /* only the exiting thread asks */
  char path[64], *p;
  size_t n = 0;
  ssize_t r;
  int fd;
  snprintf(path, sizeof path, "/proc/self/task/%ld/status", t->tid);
  if ((fd = open(path, O_RDONLY | O_CLOEXEC)) < 0) return 0;
  while (n < sizeof status - 1 && (r = read(fd, status + n, sizeof status - 1 - n)) > 0) n += r;
  close(fd);
  status[n] = 0;
  if ((p = strstr(status, "\nState:\t")) != NULL && p[8] == 'R') return -1;
  if ((p = strstr(status, "\nvoluntary_ctxt_switches:\t")) == NULL) return 0;
  return atoll(p + 26);
#elif defined(__APPLE__)
  thread_basic_info_data_t info;
  mach_msg_type_number_t n = THREAD_BASIC_INFO_COUNT;
  if (thread_info(pthread_mach_thread_np(t->self), THREAD_BASIC_INFO,
                  (thread_info_t)&info, &n) != KERN_SUCCESS)
    return 0;
  if (info.run_state == TH_STATE_RUNNING) return -1;
  return ((long long)info.user_time.seconds + info.system_time.seconds) * 1000000
         + info.user_time.microseconds + info.system_time.microseconds;
#else
  (void)t;
  return 0;
#endif
}

/* Were all the others asleep at one moment? Each has to be asleep now and not to
   have run since it was last seen asleep; then all of them were when this call
   began. Seeing each one asleep in turn says less: a lock goes from a thread not
   yet looked at to one that was. */
static int jolt_exe_settled(void) {
  struct jolt_exe_thread *t;
  long long before;
  int settled = 1;
  for (t = jolt_exe_threads; t != NULL; t = t->next)
    if (!pthread_equal(t->self, jolt_exe_ender)) {
      before = t->rest;
      t->rest = jolt_exe_rest(t);
      if (t->rest < 0 || t->rest != before) settled = 0;
    }
  return settled;
}

/* What Scheme has under the name of a C function of the kernel's, or NULL. */
static void *jolt_exe_kernel_entry(const char *name) {
  ptr s = Sstring(name);
  if (Scall1(Stop_level_value(Sstring_to_symbol("foreign-entry?")), s) == Sfalse) return NULL;
  return (void *)Sunsigned_value(Scall1(Stop_level_value(Sstring_to_symbol("foreign-entry")), s));
}

static void jolt_exe_stop_threads(void) {
  void (*hurry)(void);
  struct jolt_exe_thread *t;
  struct sigaction act;
  struct timespec end;
  long nap = 50;
  int sent = 0;

  /* This thread takes part in no collection from here on. A C exit handler that
     calls back into jolt would wait in one for the threads stopped here. */
  Scall0(Stop_level_value(Sstring_to_symbol("disable-interrupts")));
  hurry = (void (*)(void))jolt_exe_kernel_entry("(cs)hurry_threads");
  S_fire_collector();
  if (hurry != NULL) hurry();

  /* The list is locked throughout, so no thread on it can end meanwhile. */
  pthread_mutex_lock(&jolt_exe_threads_mu);
  end = jolt_exe_ms_from_now(JOLT_EXE_SETTLE_MS);
  while (!jolt_exe_settled() && jolt_exe_ms_until(&end) > 0) {
    jolt_exe_nap(nap);
    if (nap < 1000) nap *= 2;
  }

  jolt_exe_hold_end = jolt_exe_ms_from_now(JOLT_EXE_HOLD_MS);
  memset(&act, 0, sizeof act);
  act.sa_handler = jolt_exe_hold;
  act.sa_flags = SA_RESTART | SA_ONSTACK;
  sigfillset(&act.sa_mask);
  sigaction(JOLT_EXE_HOLD_SIGNAL, &act, NULL);
  for (t = jolt_exe_threads; t != NULL; t = t->next)
    if (!pthread_equal(t->self, jolt_exe_ender)
        && pthread_kill(t->self, JOLT_EXE_HOLD_SIGNAL) == 0)
      sent += 1;
  end = jolt_exe_ms_from_now(JOLT_EXE_ACK_MS);
  while (__atomic_load_n(&jolt_exe_held, __ATOMIC_SEQ_CST) < sent
         && jolt_exe_ms_until(&end) > 0)
    jolt_exe_nap(50);
  pthread_mutex_unlock(&jolt_exe_threads_mu);
}

/* exit() flushes every stream, and takes each one's lock for it since glibc 2.38,
   and in older ones with that change, as POSIX has it. A thread waiting for input in
   fgets has its stream's, and the exit waited with it. The glibc before, macOS and
   bionic take none there; so a stream that a stopped thread has the lock of is told to
   do without. No other one is: a library's own threads still run, and one that is
   writing would leave the lock taken, with the next to write waiting for it for good.
   vdprintf's stream has no lock at all until glibc 2.37. The list is glibc's own,
   exported but in no header, as is its lock, which exit() takes too. The lock's owner
   is in no header either, and has been where it is since 2.17 at least. ftrylockfile,
   asked of the stopped threads, can't replace it: one gets the lock too when a
   library's thread has just let go. */
static void jolt_exe_unlock_streams(void) {
#ifdef __GLIBC__
  struct stream_lock { int lock, count; void *owner; } *l;   /* its _IO_lock_t */
  FILE **all = (FILE **)dlsym(NULL, "_IO_list_all"), *f;
  void (*lock)(void) = (void (*)(void))dlsym(NULL, "_IO_list_lock");
  void (*unlock)(void) = (void (*)(void))dlsym(NULL, "_IO_list_unlock");
  struct jolt_exe_thread *t;
  if (all == NULL || lock == NULL || unlock == NULL) return;
  pthread_mutex_lock(&jolt_exe_threads_mu);
  lock();
  for (f = *all; f != NULL; f = f->_chain)
    if ((l = (struct stream_lock *)f->_lock) != NULL)
      for (t = jolt_exe_threads; t != NULL; t = t->next)
        if (l->owner == (void *)t->self && !pthread_equal(t->self, jolt_exe_ender))
          __fsetlocking(f, FSETLOCKING_BYCALLER);
  unlock();
  pthread_mutex_unlock(&jolt_exe_threads_mu);
#endif
}

/* The thread that took the shutdown signals (concurrency.ss jolt-arm-shutdown!)
   is held with the rest, so they get their default action back, on this thread:
   a teardown that hangs can still be interrupted. An ignored one, nohup's
   SIGHUP, stays ignored. */
static void jolt_exe_default_signals(void) {
  static const int sigs[] = { SIGINT, SIGTERM, SIGHUP };
  struct sigaction act;
  sigset_t set;
  size_t i;
  sigemptyset(&set);
  for (i = 0; i < sizeof sigs / sizeof sigs[0]; i++) {
    sigaddset(&set, sigs[i]);
    if (sigaction(sigs[i], NULL, &act) == 0
        && ((act.sa_flags & SA_SIGINFO) || act.sa_handler != SIG_IGN))
      signal(sigs[i], SIG_DFL);
  }
  pthread_sigmask(SIG_UNBLOCK, &set, NULL);
}
#endif

/* End the process with STATUS, from any thread. */
static void jolt_exe_end(int status) {
#ifndef _WIN32
  if (__atomic_exchange_n(&jolt_exe_ending, 1, __ATOMIC_SEQ_CST)) {
    /* A second thread that exits waits for the first one's end. The first
       coming back is a C exit handler that exits: exit() goes on with the rest. */
    if (pthread_equal(pthread_self(), jolt_exe_ender)) exit(status);
    for (;;) pause();
  }
  jolt_exe_ender = pthread_self();

  /* Sscheme_deinit put back the disposition SIGPIPE had, and a reader that has
     gone away must not replace the status. */
  signal(SIGPIPE, SIG_IGN);
  /* These can take as long as their reader does, so before anything is held. */
  if (ftrylockfile(stdout) == 0) { fflush(stdout); funlockfile(stdout); }
  if (ftrylockfile(stderr) == 0) { fflush(stderr); funlockfile(stderr); }

  jolt_exe_stop_threads();
  jolt_exe_unlock_streams();
  jolt_exe_default_signals();
#endif
  exit(status);
}

/* Sbuild_heap's custom_init, on the main thread. jolt_exe_end is registered so
 * an exit that starts on another thread, a signal's or Runtime.halt's ends the
 * process the same way (rt.ss jolt-c-exit). Not on Windows, whose _exit already
 * runs each DLL's exit handlers, after ending the other threads. */
static void jolt_exe_init(void) {
  jolt_register_zlib();
#ifndef _WIN32
  if (pthread_key_create(&jolt_exe_thread_key, jolt_exe_thread_gone) == 0) {
    jolt_exe_thread();
    Sforeign_symbol("jolt_exe_thread", (void *)jolt_exe_thread);
  }
  Sforeign_symbol("jolt_exe_end", (void *)jolt_exe_end);
#endif
}

#endif
