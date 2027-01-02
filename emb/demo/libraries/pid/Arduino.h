// Minimal Arduino core header for the jolt-emb library test suite.
//
// PID_v1.cpp includes "Arduino.h" and touches exactly one core API:
// millis(). pid_shim.cpp implements it as a deterministic virtual clock
// (one sample period per Compute), so the same firmware computes the same
// PID output under simavr, QEMU, or on real hardware — which is what makes
// the rung assertable from serial output alone.
#pragma once

#include <stdint.h>

/* size_t must match the platform's pointer width: avr-libc (8-bit pointers)
   spells it unsigned int, host/generic 64-bit toolchains unsigned long. */
#if __SIZEOF_POINTER__ == 2
typedef unsigned int size_t;
#else
typedef unsigned long size_t;
#endif

#ifndef ARDUINO
#define ARDUINO 100
#endif

extern "C" {
unsigned long millis();
}
