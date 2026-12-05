;; chez-patched-check.ss — fail fast when the Chez under test lacks jolt's
;; kernel patches (host/chez/chez-patches). The Makefile never picks such a Chez
;; itself, but an explicit CHEZ= is taken as given, and on one the gates do not
;; fail cleanly: without patch 0011 nothing can end a blocking read on a FIFO,
;; so the unit gate's interrupt rows hang (jolt-k6met). Patch 0011's entry point
;; stands for the set; it is POSIX-only, so Windows is not checked here.
;; Usage: $(CHEZ) --script host/chez/chez-patched-check.ss '$(CHEZ)'
(import (chezscheme))
(unless (or (memq (machine-type) '(ta6nt a6nt i3nt ti3nt tarm64nt arm64nt))
            (foreign-entry? "(cs)jolt_signal_interrupt_init"))
  (let ((p (current-error-port)))
    (fprintf p "~a has no (cs)jolt_signal_interrupt_init: it is a Chez without jolt's\n"
             (let ((a (command-line-arguments))) (if (pair? a) (car a) "This Chez")))
    (fprintf p "kernel patches (host/chez/chez-patches), which the gates need. Leave CHEZ\n")
    (fprintf p "unset so make builds the patched Chez, or pass one built with\n")
    (fprintf p "ci/apply-chez-patches.sh.\n"))
  (exit 1))
