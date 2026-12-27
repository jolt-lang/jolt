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
 */
#ifndef JOLT_EXE_H
#define JOLT_EXE_H

#include <stdio.h>
#include <stdlib.h>
#ifndef _WIN32
#include <signal.h>
#include <sys/time.h>
#include <unistd.h>
#endif
#include "jolt_zlib.h"

/* How long the flush below may wait for a stream another thread holds. */
#define JOLT_EXE_FLUSH_MS 500

#ifndef _WIN32
static volatile sig_atomic_t jolt_exe_status;
static void jolt_exe_flush_expired(int sig) {
  (void)sig;
  _exit((int)jolt_exe_status);
}
#endif

/* End the process with STATUS, from any thread.
 *
 * _exit, not exit() or a return from main: exit() runs the C exit handlers, and
 * a native library's handler frees state a still-running thread is using
 * (OpenSSL's does, and an exit during a TLS handshake died with SIGSEGV). C
 * stdio is the one thing exit() did that a program can see, so it is flushed
 * here.
 *
 * fflush(NULL) takes each stream's lock, which glibc's and macOS's exit() do
 * not. A thread waiting for input in fgets or getline holds one for as long as
 * the input takes, and the flush would wait with it. So stdout and stderr are
 * flushed first, for as long as their reader needs, where no thread holds them;
 * the rest get JOLT_EXE_FLUSH_MS, and then SIGALRM ends the process with the
 * same status. Windows' exit() takes the locks too, so there the plain flush
 * waits no longer than it did.
 */
static void jolt_exe_end(int status) {
#ifndef _WIN32
  struct sigaction act;
  struct itimerval limit;
  sigset_t set;

  /* Sscheme_deinit put back the disposition SIGPIPE had, and a reader that has
     gone away must not replace the status. */
  signal(SIGPIPE, SIG_IGN);
  if (ftrylockfile(stdout) == 0) { fflush(stdout); funlockfile(stdout); }
  if (ftrylockfile(stderr) == 0) { fflush(stderr); funlockfile(stderr); }

  jolt_exe_status = status;
  act.sa_handler = jolt_exe_flush_expired;
  act.sa_flags = 0;
  sigemptyset(&act.sa_mask);
  sigaction(SIGALRM, &act, NULL);
  sigemptyset(&set);
  sigaddset(&set, SIGALRM);
  pthread_sigmask(SIG_UNBLOCK, &set, NULL);
  limit.it_value.tv_sec = JOLT_EXE_FLUSH_MS / 1000;
  limit.it_value.tv_usec = (JOLT_EXE_FLUSH_MS % 1000) * 1000;
  limit.it_interval.tv_sec = 0;
  limit.it_interval.tv_usec = 0;
  setitimer(ITIMER_REAL, &limit, NULL);
#endif
  fflush(NULL);
  _exit(status);
}

/* Sbuild_heap's custom_init. jolt_exe_end is registered so an exit that starts
 * on another thread, a signal's or Runtime.halt's ends the process the same way
 * (rt.ss jolt-c-exit). Not on Windows, where its flush has no time limit. */
static void jolt_exe_init(void) {
  jolt_register_zlib();
#ifndef _WIN32
  Sforeign_symbol("jolt_exe_end", (void *)jolt_exe_end);
#endif
}

#endif
