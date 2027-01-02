/* jolt_exe.h: what every jolt executable's C main shares. The three mains are
 * the launcher stub (launcher.c), the jolt binary's own (build-jolt.ss) and a
 * cc-linked app's (build.ss bld-write-exe-main!).
 *
 *   Sbuild_heap(0, jolt_exe_init);
 *   ...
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
 * threads first; so does jolt_exe_end. No main calls Sscheme_deinit before it:
 * other threads still use the runtime, and so does stopping them.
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

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include "jolt_zlib.h"

/* Fast 32-bit FNV-1a over a bytevector for AOT cache keying (loader.ss
 * aot-bytes-hash). Hashing hundreds of .clj files in Scheme costs ~110-145 ms
 * per start; this does the same hash in <2 ms. */
static uint32_t jolt_fnv1a_bytes(const unsigned char *buf, size_t n) {
  uint32_t h = 2166136261u;
  for (size_t i = 0; i < n; i++) {
    h ^= (uint32_t)buf[i];
    h *= 16777619u;
  }
  return h;
}

#ifdef _WIN32
#include <windows.h>
#include <process.h>
#else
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
#endif /* _WIN32 */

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

#ifndef _WIN32
struct jolt_exe_thread {
  struct jolt_exe_thread *next, **link;
  pthread_t self;
#ifdef __linux__
  long tid;
#endif
  long long rest;   /* jolt_exe_rest when last asked */
};

static struct jolt_exe_thread *jolt_exe_threads;
static pthread_mutex_t exe_threads_mu = PTHREAD_MUTEX_INITIALIZER;
static pthread_key_t jolt_exe_thread_key;
static __thread struct jolt_exe_thread *jolt_exe_self;
static __thread int jolt_is_jolt_thread;
static __thread int jolt_is_ender;
static __thread int jolt_exe_deactivated;
static int jolt_exe_ending;               /* 1 once a thread is ending the process */
static struct timespec jolt_exe_hold_end; /* CLOCK_MONOTONIC */
static volatile int jolt_exe_holding;     /* signals park jolt threads only while 1 */
static volatile int jolt_exe_held;
static int jolt_exe_dirty_stream_held;
static void (*jolt_exe_hurry)(void);
static void (*jolt_exe_disable_interrupts)(void);
static void (*jolt_exe_fire_collector)(void);
#ifdef __GLIBC__
static FILE **jolt_exe_io_list_all;
static void (*jolt_exe_io_list_lock)(void);
static void (*jolt_exe_io_list_unlock)(void);
#endif

/* Deactivate a registered Jolt thread once, before parking it for the process
   end. Native threads jolt did not start, and already-deactivated threads, are
   never handed to Chez's deactivation. */
static void jolt_exe_deactivate(void) {
  if (!jolt_is_jolt_thread || jolt_exe_deactivated) return;
  jolt_exe_deactivated = 1;
  Sdeactivate_thread();
}

static void jolt_exe_thread_gone(void *p) {
  struct jolt_exe_thread *t = (struct jolt_exe_thread *)p;
  int ending;
  pthread_mutex_lock(&exe_threads_mu);
  ending = __atomic_load_n(&jolt_exe_ending, __ATOMIC_ACQUIRE);
  if (!ending) {
    *t->link = t->next;
    if (t->next != NULL) t->next->link = t->link;
  }
  pthread_mutex_unlock(&exe_threads_mu);
  /* A thread that ends while the process does stays here: free() and the
     destructors after this one would run beside exit(). The hold doesn't see to
     it, since the thread-locals its handler reads can be gone by now (macOS
     frees them in a destructor of its own). Its Scheme side is already gone, so
     there is nothing to deactivate. */
  if (ending) for (;;) pause();
  jolt_is_jolt_thread = 0;
  jolt_exe_self = NULL;
  free(t);
}

/* The calling thread is one of jolt's, until it ends. Every thread jolt starts
   calls this first (rt.ss). */
static void jolt_exe_thread(void) {
  struct jolt_exe_thread *t;
  if (jolt_is_jolt_thread) return;
  if ((t = (struct jolt_exe_thread *)malloc(sizeof *t)) == NULL) return;
  t->self = pthread_self();
#ifdef __linux__
  t->tid = syscall(SYS_gettid);
#endif
  t->rest = -1;
  if (pthread_setspecific(jolt_exe_thread_key, t) != 0) { free(t); return; }
  jolt_exe_self = t;
  jolt_is_jolt_thread = 1;
  pthread_mutex_lock(&exe_threads_mu);
  t->next = jolt_exe_threads;
  t->link = &jolt_exe_threads;
  if (t->next != NULL) t->next->link = &t->next;
  jolt_exe_threads = t;
  /* A thread forked while the process is ending must not return into user or
     Scheme code once the exiting thread lets go of the list. */
  int ending = __atomic_load_n(&jolt_exe_ending, __ATOMIC_ACQUIRE);
  pthread_mutex_unlock(&exe_threads_mu);
  if (ending) {
    jolt_exe_deactivate();
    for (;;) pause();
  }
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
   stray one, from a program's own timer, passes. Only async-signal-safe reads
   and calls here: the thread-local flags, atomics, clock_gettime, nanosleep. */
static void jolt_exe_hold(int sig) {
  int saved = errno;
  long ms;
  (void)sig;
  if (__atomic_load_n(&jolt_exe_holding, __ATOMIC_ACQUIRE)
      && jolt_is_jolt_thread && !jolt_is_ender) {
    __atomic_add_fetch(&jolt_exe_held, 1, __ATOMIC_SEQ_CST);
    while ((ms = jolt_exe_ms_until(&jolt_exe_hold_end)) > 0) jolt_exe_nap(ms * 1000);
  }
  errno = saved;
}

/* Wrap sigwait so the shutdown watcher wakes immediately when jolt_exe_stop_threads
   sends JOLT_EXE_HOLD_SIGNAL: on macOS, XNU's sigwait() masks every signal outside
   its wait set, so an async hold signal never delivers while the thread is parked
   there and every process exit waited the full JOLT_EXE_ACK_MS. Including the hold
   signal in the wait set wakes sigwait immediately and parks the thread in C while
   still deactivated (returning to Scheme would block in Sactivate_thread on
   S_fire_collector). */
static int jolt_exe_sigwait(const sigset_t *set, int *sig) {
  sigset_t w = *set, hold, old;
  sigemptyset(&hold);
  sigaddset(&hold, JOLT_EXE_HOLD_SIGNAL);
  sigaddset(&w, JOLT_EXE_HOLD_SIGNAL);
  pthread_sigmask(SIG_BLOCK, &hold, &old);
  for (;;) {
    int r;
    *sig = 0;
    r = sigwait(&w, sig);
    if (__atomic_load_n(&jolt_exe_holding, __ATOMIC_ACQUIRE)) {
      jolt_exe_hold(JOLT_EXE_HOLD_SIGNAL);
      continue;
    }
    if (r == 0 && (*sig == 0 || *sig == JOLT_EXE_HOLD_SIGNAL))
      continue;
    pthread_sigmask(SIG_SETMASK, &old, NULL);
    return r;
  }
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
    if (t != jolt_exe_self) {
      before = t->rest;
      t->rest = jolt_exe_rest(t);
      if (t->rest < 0 || t->rest != before) settled = 0;
    }
  return settled;
}

/* Cached once at runtime start by rt.ss (jolt-cache-kernel-entries!), so
   teardown makes no Scheme API call. A stock Chez without patch 0019 passes
   0 and the hurry/disable steps are skipped. */
static void jolt_exe_set_kernel_entries(uptr hurry, uptr disable) {
  jolt_exe_hurry = (void (*)(void))hurry;
  jolt_exe_disable_interrupts = (void (*)(void))disable;
}

static void jolt_exe_stop_threads(void) {
  struct jolt_exe_thread *t;
  struct sigaction act;
  struct timespec end;
  FILE *std[2];
  long nap = 50;
  int i, sent = 0;
  /* This thread takes part in no collection from here on, while staying active
     so the request keeps the other threads parked at their safe points. Then
     ask for one and hurry the others at their next trap check; no Scheme call.
     Without the disable entry (before the exit handler has run, or a stock
     Chez without patch 0019) do not fire a collection on a thread that could
     still take part in it. */
  if (jolt_exe_disable_interrupts) {
    jolt_exe_disable_interrupts();
    if (jolt_exe_fire_collector) jolt_exe_fire_collector();
    if (jolt_exe_hurry) jolt_exe_hurry();
  }

  /* The list is locked throughout, so no thread on it can end meanwhile. */
  pthread_mutex_lock(&exe_threads_mu);
  end = jolt_exe_ms_from_now(JOLT_EXE_SETTLE_MS);
  while (!jolt_exe_settled() && jolt_exe_ms_until(&end) > 0) {
    jolt_exe_nap(nap);
    if (nap < 1000) nap *= 2;
    /* again: only a thread that is inside C when asked is hurried */
    if (jolt_exe_disable_interrupts && jolt_exe_hurry) jolt_exe_hurry();
  }

#ifdef __GLIBC__
  /* exit() takes the stream list's lock, so no thread may be stopped with it.
     Only now: a thread in the middle of an fclose has had its time to finish. */
  if (jolt_exe_io_list_lock) jolt_exe_io_list_lock();
#endif
  /* Nor with stdout's or stderr's, which a library's handler that prints takes. A
     thread keeps one for as long as its reader makes it wait, so this gives up too. */
  std[0] = stdout; std[1] = stderr;
  end = jolt_exe_ms_from_now(JOLT_EXE_SETTLE_MS);
  for (i = 0; i < 2; i++)
    while (std[i] != NULL && ftrylockfile(std[i]) != 0)
      if (jolt_exe_ms_until(&end) > 0) jolt_exe_nap(50);
      else std[i] = NULL;

  jolt_exe_hold_end = jolt_exe_ms_from_now(JOLT_EXE_HOLD_MS);
  memset(&act, 0, sizeof act);
  act.sa_handler = jolt_exe_hold;
  act.sa_flags = SA_RESTART | SA_ONSTACK;
  sigfillset(&act.sa_mask);
  sigaction(JOLT_EXE_HOLD_SIGNAL, &act, NULL);
  __atomic_store_n(&jolt_exe_holding, 1, __ATOMIC_RELEASE);
  for (t = jolt_exe_threads; t != NULL; t = t->next)
    if (t != jolt_exe_self && pthread_kill(t->self, JOLT_EXE_HOLD_SIGNAL) == 0)
      sent += 1;
  end = jolt_exe_ms_from_now(JOLT_EXE_ACK_MS);
  while (__atomic_load_n(&jolt_exe_held, __ATOMIC_SEQ_CST) < sent
         && jolt_exe_ms_until(&end) > 0)
    jolt_exe_nap(50);
  /* back for the library's own threads, which a handler may join */
  for (i = 0; i < 2; i++)
    if (std[i] != NULL) funlockfile(std[i]);
  pthread_mutex_unlock(&exe_threads_mu);
}

/* exit() flushes every stream, and takes each one's lock for it since glibc 2.38,
   and in older ones with that change, as POSIX has it. A thread waiting for input in
   fgets has its stream's, and the exit waited with it. The glibc before, macOS and
   bionic take none there; so a clean stream that a stopped thread has the lock of is
   told to do without. A dirty write stream is left alone: disabling its lock while
   its buffer is mid-write risks corruption, so we abandon the flush with _exit()
   instead. vdprintf's stream has no lock at all until glibc 2.37. The list is
   glibc's own, exported but in no header, as is its lock, which exit() takes too.
   The lock's owner is in no header either, and has been where it is since 2.17 at
   least. The symbols are resolved once in jolt_exe_init, never after threads stop
   (dlsym takes _dl_load_lock, which a stopped thread may hold), and
   jolt_exe_stop_threads has taken the list lock. */
static void jolt_exe_unlock_streams(void) {
#ifdef __GLIBC__
  struct stream_lock { int lock, count; void *owner; } *l;   /* its _IO_lock_t */
  FILE *f;
  struct jolt_exe_thread *t;
  pthread_mutex_lock(&exe_threads_mu);
  for (f = jolt_exe_io_list_all ? *jolt_exe_io_list_all : NULL; f != NULL; f = f->_chain) {
    if ((l = (struct stream_lock *)f->_lock) == NULL) continue;
    for (t = jolt_exe_threads; t != NULL; t = t->next)
      if (t != jolt_exe_self && l->owner == (void *)t->self) {
        if (f->_IO_write_ptr == f->_IO_write_base)
          __fsetlocking(f, FSETLOCKING_BYCALLER);
        else
          jolt_exe_dirty_stream_held = 1;
        break;
      }
  }
  pthread_mutex_unlock(&exe_threads_mu);
  if (jolt_exe_io_list_unlock) jolt_exe_io_list_unlock();
#endif
}

/* stdout's and stderr's buffers, unless another thread has the lock. */
static void jolt_exe_flush(void) {
  if (ftrylockfile(stdout) == 0) { fflush(stdout); funlockfile(stdout); }
  if (ftrylockfile(stderr) == 0) { fflush(stderr); funlockfile(stderr); }
}

#if defined(__linux__) && !defined(__GLIBC__) && !defined(__BIONIC__)
/* musl's exit() takes the lock of every open stream and can't be told not to.
   Does another thread have one of the three that can be asked about? For a
   stream a library opened itself the exit waits, as any program's on musl does. */
static int jolt_exe_stream_taken(void) {
  FILE *std[3];
  int i, taken = 0;
  std[0] = stdin; std[1] = stdout; std[2] = stderr;
  for (i = 0; i < 3; i++)
    if (ftrylockfile(std[i]) == 0) funlockfile(std[i]);
    else taken = 1;
  return taken;
}
#endif

/* The thread that took the shutdown signals (concurrency.ss jolt-arm-shutdown!)
   is held with the rest, so they get their default action back, on this thread:
   a teardown that hangs can still be interrupted. An ignored one, nohup's
   SIGHUP, stays ignored. One that came while the shutdown hooks ran is pending,
   and at its default action it would end the process the moment it is unblocked,
   with its own status in place of the program's. Ignoring it first discards it. */
static void jolt_exe_default_signals(void) {
  static const int sigs[] = { SIGINT, SIGTERM, SIGHUP };
  struct sigaction act;
  sigset_t set;
  size_t i;
  sigemptyset(&set);
  for (i = 0; i < sizeof sigs / sizeof sigs[0]; i++) {
    sigaddset(&set, sigs[i]);
    if (sigaction(sigs[i], NULL, &act) == 0
        && ((act.sa_flags & SA_SIGINFO) || act.sa_handler != SIG_IGN)) {
      signal(sigs[i], SIG_IGN);
      signal(sigs[i], SIG_DFL);
    }
  }
  pthread_sigmask(SIG_UNBLOCK, &set, NULL);
}
#else /* _WIN32 */
/* How many threads jolt has started. One that has ended still counts. */
static volatile LONG jolt_exe_win_threads;
static void jolt_exe_thread(void) { InterlockedIncrement(&jolt_exe_win_threads); }
#endif

/* End the process with STATUS, from any thread. On Windows only the main one gets
   here, once: the others end the process through _exit (rt.ss jolt-c-exit). */
static void jolt_exe_end(int status) {
#ifdef _WIN32
  /* exit() runs this program's own exit handlers and then ExitProcess, which ends
     the other threads before it runs each DLL's. So the handlers that would run
     beside jolt's threads are the ones linked into the program, and _exit() leaves
     those out. */
  if (InterlockedCompareExchange(&jolt_exe_win_threads, 0, 0) > 0) {
    fflush(stdout);
    fflush(stderr);
    _exit(status);
  }
#else
  /* This thread again: a C exit handler has called back into jolt, which exits.
     A second exit() is undefined, and musl's waits for the first. */
  if (jolt_is_ender) { jolt_exe_flush(); _exit(status); }
  if (__atomic_exchange_n(&jolt_exe_ending, 1, __ATOMIC_ACQ_REL)) {
    /* A second thread that exits waits for the first one's end, inactive, so that
       a collection the first one still takes part in doesn't wait for it. */
    jolt_exe_deactivate();
    for (;;) pause();
  }
  jolt_is_ender = 1;

  /* A reader that has gone away must not replace the status. */
  signal(SIGPIPE, SIG_IGN);
  /* This can take as long as the reader does, so before anything is held. */
  jolt_exe_flush();
  jolt_exe_stop_threads();
  jolt_exe_unlock_streams();
  jolt_exe_default_signals();
#if defined(__linux__) && !defined(__GLIBC__) && !defined(__BIONIC__)
  if (jolt_exe_stream_taken()) _exit(status);
#endif
#ifdef __GLIBC__
  /* A dirty write stream was held by a stopped thread; its internal state may
     be mid-mutation, so abandon the flush rather than risk corrupting it. */
  if (jolt_exe_dirty_stream_held) _exit(status);
#endif
#endif
  exit(status);
}

/* Sbuild_heap's custom_init, on the main thread. jolt_exe_end is registered so
 * an exit that starts on another thread, a signal's or Runtime.halt's ends the
 * process the same way (rt.ss jolt-c-exit). On Windows jolt_exe_thread is
 * registered so the main-thread exit can tell whether jolt has started any. */
static void jolt_exe_init(void) {
  jolt_register_zlib();
  Sforeign_symbol("jolt_fnv1a_bytes", (void *)jolt_fnv1a_bytes);
#ifndef _WIN32
  if (pthread_key_create(&jolt_exe_thread_key, jolt_exe_thread_gone) == 0) {
    jolt_exe_thread();
    Sforeign_symbol("jolt_exe_thread", (void *)jolt_exe_thread);
  }
  Sforeign_symbol("jolt_exe_end", (void *)jolt_exe_end);
  Sforeign_symbol("jolt_exe_sigwait", (void *)jolt_exe_sigwait);
  Sforeign_symbol("jolt_exe_set_kernel_entries",
                  (void *)jolt_exe_set_kernel_entries);
  jolt_exe_fire_collector = S_fire_collector;
#ifdef __GLIBC__
  jolt_exe_io_list_all = (FILE **)dlsym(NULL, "_IO_list_all");
  jolt_exe_io_list_lock = (void (*)(void))dlsym(NULL, "_IO_list_lock");
  jolt_exe_io_list_unlock = (void (*)(void))dlsym(NULL, "_IO_list_unlock");
#endif
#else
  Sforeign_symbol("jolt_exe_thread", (void *)jolt_exe_thread);
#endif
}

#endif
