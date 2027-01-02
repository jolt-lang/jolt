// jolt-emb Arduino library test suite — TinyGPSPlus rung.
//
// The vendored TinyGPSPlus (mikalhart, LGPL-2.1+) is the real NMEA parser under
// test. This shim is everything else it needs to link into jolt-emb firmware:
//
//   - millis(): a fixed stub. TinyGPS++ only uses it for data age / validity
//     timing, which parsing does not depend on. (The library's own std::chrono
//     millis() is compiled out on AVR, so this one is used.)
//   - je_gps_parse_sample(): feeds a documented sample fix through the real
//     parser — a GGA (position, altitude, satellites) and an RMC (position,
//     speed) — computing each sentence's NMEA checksum so they validate. The
//     sentences are test input; the parser is the library code under test. The
//     demo calls this once; it is not re-entrant.
//   - je_gps_* readers: the parsed values, the C surface jolt binds with
//     jolt.ffi/__cfn (see gps/ffi.jolt).
#include "TinyGPSPlus.h"
#include "Arduino.h"
#include <stdio.h>
#include <string.h>

static unsigned long g_millis = 0;
extern "C" unsigned long millis() { return g_millis; }

static TinyGPSPlus gps;   // default-constructed; the demo parses one fix

// Feed one NMEA sentence body (no $ or *XX), computing its checksum.
static void feed_sentence(const char* body) {
  unsigned cs = 0;
  for (const char* p = body; *p; p++) cs ^= (unsigned char)*p;
  char line[200];
  int n = snprintf(line, sizeof(line), "$%s*%02X\r\n", body, cs);
  for (int i = 0; i < n; i++) gps.encode(line[i]);
}

extern "C" void je_gps_parse_sample() {
  g_millis = 0;
  // GGA: position 4807.038N 01131.000E, altitude 545.4 m, 8 satellites.
  // RMC: same position + speed 22.4 knots.
  feed_sentence("GPGGA,123519,4807.038,N,01131.000,E,1,08,0.9,545.4,M,46.9,M,,");
  feed_sentence("GPRMC,123519,A,4807.038,N,01131.000,E,022.4,084.4,230394,003.1,W");
}

extern "C" double  je_gps_lat()   { return gps.location.lat(); }
extern "C" double  je_gps_lng()   { return gps.location.lng(); }
// In TinyGPSPlus v1.1.0 the GGA altitude is parsed as centimeters (value()
// returns 54540 for "545.4,M"), so meters() (value()/100) is the correct
// accessor — it yields 545.4 m for the sample fix.
extern "C" double  je_gps_alt()   { return gps.altitude.meters(); }
extern "C" int64_t je_gps_sats()  { return (int64_t)gps.satellites.value(); }
extern "C" double  je_gps_speed() { return gps.speed.knots(); }
