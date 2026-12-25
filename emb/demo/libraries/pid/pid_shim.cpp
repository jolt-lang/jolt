#include "PID_v1.h"
#include "Arduino.h"
#include <string.h>

// Placement new is a core language feature; avr-g++ ships no <new> header, so
// declare the standard placement operator here. The definition returns the
// given pointer (placement new never allocates).
extern "C++" void *operator new(size_t, void *) noexcept;
extern "C++" void *operator new(size_t size, void *where) noexcept {
  (void)size;
  return where;
}

static unsigned long g_millis = 0;
extern "C" unsigned long millis() { return g_millis; }

static double s_input = 0, s_output = 0, s_setpoint = 0;
alignas(PID) static unsigned char s_pid_storage[sizeof(PID)];
static PID *s_pid = 0;

extern "C" void je_pid_configure(double kp, double ki, double kd) {
  g_millis = 0;
  s_input = 0; s_output = 0; s_setpoint = 0;
  memset(s_pid_storage, 0, sizeof(s_pid_storage));
  // Tunings go to the constructor (7-arg ctor defaults to proportional-on-
  // error, matching SetTunings' remembered pOn). Passing them here rather
  // than calling SetTunings after ::new avoids an avr-g++ 14 call-relaxation
  // stub bug on this MCU that turns the new+SetTunings sequence into a loop.
  s_pid = ::new (s_pid_storage) PID(&s_input, &s_output, &s_setpoint, kp, ki, kd, DIRECT);
  s_pid->SetSampleTime(100);
  s_pid->SetOutputLimits(-100000.0, 100000.0);
  s_pid->SetMode(AUTOMATIC);
}

extern "C" double je_pid_compute(double setpoint, double input) {
  s_setpoint = setpoint;
  s_input = input;
  g_millis += 100;
  s_pid->Compute();
  return s_output;
}
