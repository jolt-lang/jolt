// Minimal Arduino core shim for the jolt-emb library test suite: the types and
// math helpers the vendored libraries touch, over the jolt-emb runtime. Not a
// full Arduino core — just enough to compile these libraries freestanding.
// TinyGPS++ includes "Arduino.h" unconditionally and uses byte, the math
// helpers, and millis().
//
// Math comes from the C <math.h>, NOT <cmath>: some toolchains (the xPack GCC
// cache jolt provisions, for one) ship an incomplete C++ standard library whose
// <cmath>/<math.h> chain pulls a missing debug/assertions.h, while the C
// <math.h> resolves to the system header and works. TinyGPS++ only uses C math
// functions (sin/cos/atan2/sqrt), so this is enough — and the Arduino radians/
// degrees helpers are defined here explicitly rather than leaning on <cmath>.
#pragma once
// Force the C <math.h> rather than libstdc++'s <cmath>: some toolchains ship an
// incomplete C++ standard library whose <cmath> chain pulls a missing
// debug/assertions.h, while the C header resolves to the system one and works.
// This define is inert on healthy toolchains and rescues broken ones.
#define _GLIBCXX_INCLUDE_NEXT_C_HEADERS 1
#include <math.h>

typedef unsigned char byte;

#define PI          3.1415926535897932384626433832795
#define HALF_PI     1.5707963267948966192313216916398
#define TWO_PI      6.283185307179586476925286766559
#define DEG_TO_RAD  0.017453292519943295769236907684886
#define RAD_TO_DEG  57.295779513082320876798154814105
#define sq(x)       ((x) * (x))
#ifndef radians
#define radians(x)  ((x) * DEG_TO_RAD)
#endif
#ifndef degrees
#define degrees(x)  ((x) * RAD_TO_DEG)
#endif
#define constrain(x, a, b) ((x) < (a) ? (a) : ((x) > (b) ? (b) : (x)))

extern "C" { unsigned long millis(); }
