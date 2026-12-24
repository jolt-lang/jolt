# jolt-emb Arduino library test suite

Real Arduino libraries, compiled into jolt-emb firmware and called from jolt
source, verified under emulation. Each rung proves the same seam end to end:

```
jolt source --(jolt.ffi/__cfn)--> backend_c dispatcher --(C call)--> real library code
```

## Try it in one command

```
make emb-libraries
```

That runs every library rung you have the tools for and prints a summary — how
many passed, failed, and skipped. The first rung, `ffi-host`, is the
zero-friction one: it needs nothing but a C compiler and jolt (no
microcontroller toolchain, no emulator), and it shows the whole foreign-function
seam working on your machine in a few seconds. The AVR rungs light up once you install the Arduino toolchain and an emulator,
and fetch the libraries they link against:

```
sudo apt install gcc-avr avr-libc simavr
make emb-vendor
```

`make emb-vendor` shallow-clones the third-party libraries into `vendor/`
(gitignored, never committed, not run in CI). A rung whose toolchain or library
is missing is **skipped with a note telling you what to do** — it is never
reported as a jolt failure. To see the rungs and their
prereqs, or the full help:

```
sh tools/emb-test-libraries.sh --list
sh tools/emb-test-libraries.sh --help
```

You can also run a single rung directly:

```
sh tools/emb-verify-ffi-host.sh      # the zero-friction proof
sh tools/emb-verify-pid-lib.sh       # the Arduino-PID-Library rung (needs avr + simavr)
sh tools/emb-verify-gps-lib.sh       # the TinyGPSPlus rung (needs avr + simavr)
```

## Methodology: how an Arduino library becomes a jolt rung

Microcontrollers have no runtime loading, so "load the library into
Arduino memory and call it from jolt" means **compile and link the library's
real source into the firmware image** alongside the jolt runtime, then bind
its C functions from jolt with `jolt.ffi/__cfn`. Three tiers, in order of
preference:

1. **Link the real library (this suite).** Vendor the library source, write a
   shim that provides whatever Arduino-core API it touches (`millis()`,
   `Arduino.h`, ...) against the jolt-emb runtime, expose the library through
   `extern "C"` functions, and bind those from jolt. The library's own code is
   what executes, which is what makes it a test of the jolt toolchain, not a
   reimplementation. Determinism comes from the shim (a virtual clock
   for `millis()`, zeroed static storage for object state).
2. **Port the logic to jolt source.** For libraries whose value is their
   math (not their hardware access), rewrite the logic in jolt against
   the `mmio-read`/`mmio-write` primitives — the pattern the ESP32 device
   rungs already use (e.g. `emb/demo/tmp105.jolt` drives the real I2C
   controller in pure jolt). No FFI needed; runs on every target.
3. **HAL-mock the hardware.** Where a library's behavior depends on a
   peripheral, drive it through the QEMU/simavr models the rungs already use
   (GPIO loopback, TMP105 over the ESP32 I2C controller, LEDC PWM), so the
   assertion is about what the firmware actually did to the bus.

### The build seam

`bin/jolt-emb` links external sources into any target via two env vars:

```
JOLT_EMB_LIB_SRC   space-separated source files (.c/.cpp/.cc/.S)
JOLT_EMB_LIB_INC   space-separated include directories
```

`.cpp` sources compile with the target's C++ compiler and switch the link to
the C++ driver; target arch flags (e.g. `-mmcu=atmega328p`) are passed to the
lib compilers — without them avr-g++ defaults to a generic AVR part whose call
range differs from the linked MCU, producing link-time stubs that corrupt call
targets (this bit us once; `build_libs` now threads the flags through).

### The jolt.ffi seam (backend_c)

`jolt.ffi/__cfn` (what `jolt.ffi/foreign-fn` expands to) lowers on the
embedded backend to a generated dispatcher closure with per-signature
`je_val`↔C conversions and an `extern` prototype for the symbol. Type
keywords: `:bool :int8 :uint8 :byte :int16 :ushort :uint16 :int :uint :int32
:uint32 :long :ulong :int64 :uint64 :size_t :double :float :pointer :void`.
By-value aggregates and `:pointer-call` (function-pointer calls) are not on
the embedded backend yet — they throw at emit time naming the gap.

## FFI binding sugar: publish the bindings, import them

A library's C functions are published once, in their own namespace, and a demo
simply imports them. The PID shim's bindings live in `pid/ffi.jolt`:

```clojure
(ns pid.ffi)
(def-ffi '{pid-configure {:c-symbol "je_pid_configure"
                          :argtypes  [:double :double :double]
                          :rettype   :void}
           pid-compute  {:c-symbol "je_pid_compute"
                          :argtypes  [:double :double]
                          :rettype   :double}})
(def-ffn pid-configure)
(def-ffn pid-compute)
```

The demo then carries no FFI machinery at all — it requires the namespace and
calls the names:

```clojure
(ns pid-demo
  (:require [pid.ffi]))

(pid-configure 2.0 0.5 0.1)
(def o1 (pid-compute 50.0 10.0))
(prn o1)
```

The emb front end (`tools/emb-compile.clj`) resolves `[pid.ffi]` to the sibling
`pid/ffi.jolt`, collects the `def-ffi` table, and rewrites each `def-ffn` into
the plain `(def name (jolt.ffi/__cfn ...))` form the analyzer understands. The
emitted C is identical to spelling `__cfn` out by hand. An unknown name in a
`def-ffn` fails at compile time with a list of the signatures you have.

This is front-end sugar, not a jolt macro: the embedded analyzer does not
macroexpand source-defined macros (that machinery lives in the full host
runtime), so the front end does the collection and rewriting instead. To debug
or change how a binding is lowered, the whole machinery is the `preprocess-ffi`
and require-resolution helpers at the top of `tools/emb-compile.clj`.

## Rungs

The hardware rungs link a real, vendored Arduino library. Those libraries are
fetched on demand with `make emb-vendor` (gitignored, never committed, not run in
CI), so a fresh clone only runs the zero-friction `ffi-host` rung until you ask
for the rest.

| rung | what it runs | target | prereqs | verified |
|------|-------------|--------|---------|----------|
| `ffi-host` | the jolt.ffi seam itself (a tiny C lib called from jolt) | host | jolt + a C compiler | native, 6 checks |
| `pid` | [Arduino-PID-Library](https://github.com/br3ttb/Arduino-PID-Library) (br3ttb, MIT), ~2.2k stars | arduino (ATmega328P) | avr-gcc, avr-g++, simavr, `make emb-vendor` | simavr, 8 checks |
| `gps` | [TinyGPSPlus](https://github.com/mikalhart/TinyGPSPlus) (mikalhart, LGPL-2.1+), ~1.3k stars | arduino (ATmega328P) | avr-gcc, avr-g++, simavr, `make emb-vendor` | simavr, 12 checks |

Run them all with `make emb-libraries`, or one at a time:

```
make emb-vendor                                  # fetch the libraries once
sh tools/emb-verify-ffi-host.sh                  # zero friction
sh tools/emb-verify-pid-lib.sh                   # needs the AVR toolchain + simavr
sh tools/emb-verify-gps-lib.sh                   # needs the AVR toolchain + simavr
```

Each script's header lists its prereqs and any overrides. Missing a toolchain (or
a vendored library) is a skip, not a failure. See `LIBRARIES.md` for the
popular-library list and port
status.
