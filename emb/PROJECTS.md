# jolt-emb project matrix

The project ladder (see ../JOLT-EMB-PROJECT-IDEAS-SUPPORT.md) treated as
platform validation gates: climb only when the previous gate passes cleanly
in QEMU (`qemu-system-xtensa -M esp32`). Each rung ships its jolt code, its
QEMU command line, and a host-side assertion script — the script *is* the
regression test. CI (`.github/workflows/jolt-emb.yml`) runs the gates on
every push.

Model-status legend: **native** = QEMU models it, **stub/mock** = host-side
substitute behind a HAL seam, **missing** = needs a QEMU device model.

| Project | QEMU machine | Peripherals needed | Model status | Gate status |
|---|---|---|---|---|
| Phase 0 — call0 platform gate | esp32 | UART0 (tx) | native | **PASS** (below) |
| Phase 1 — blink / button / PWM fade | esp32 | GPIO, LEDC timer | native (GPIO modeled, **with the repo's offsets patch** — see below) | blink **PASS**; button **PASS** (debounce, HAL-mock seam); PWM **PASS** (LEDC trace) |
| Phase 2 — UART echo + REPL | esp32 | UART0 rx+tx | native | **PASS** (below) |
| Phase 3 — web server / temp logger / DMA scope | esp32 | ETH (open_eth native), SPI flash, RTC | native — probe done (below) | temp logger **PASS**; DMA scope **PASS** (mock ADC + TIMG0 timestamps); Ethernet smoke **PASS** (open_eth TX->RX ARP round trip); web server **foundation PASS** (ARP responder / reachability; TCP/HTTP WIP — blocked on slirp rejecting a valid SYN-ACK, see below) |
| Phase 4 — DHT11 / HC-SR04 / MAX7219 / camera / AI | esp32 | I²C sensors, GPIO timing | I²C controller **native** + a real TMP105 on the bus (see below); the rest HAL mock | HC-SR04 distance logger + proximity alarm **PASS**; DHT11 temp+humidity logger + checksum validation **PASS**; MAX7219 8x8 display driver **PASS**; **TMP105 I²C sensor over the native hardware-I2C controller PASS** (real jolt I2C driver); camera / AI pending |
| Phase 5 — logic analyzer / balancing car | esp32 | DMA, timers, mock IMU | partial + host harness | pending |

## Phase 0 — platform gate (PASS, 2026-11-22, commit on jolt-emb)

All four checks pass on `bin/jolt-emb build esp32 emb/demo/hello.jolt` +
`qemu-system-xtensa -M esp32 -nographic -bios none -kernel prog.elf`:

| Step | Result |
|---|---|
| 0.1 call0 build, no windowed relocations | PASS — link uses `-nostdlib`; zero members of the toolchain windowed `libc.a`/`libnosys.a` in the map (they used to be pulled in via newlib's `errno` macro → windowed `__errno`/`__getreent`) |
| 0.2 `PS.WOE == 0` at main | PASS — reset vector clears PS.WOE (`rsr a2, PS` / `wsr a2, PS`, bit 18) and re-reads it, hanging on failure; QEMU resets esp32 with PS=0x1f (WOE already clear), silicon's bootloader does not, so the clear is what makes real hardware safe |
| 0.3 `objdump -d` scan: zero `entry`/`retw` | PASS — 0 matches in the final elf (was 4: windowed `__errno` + `__getreent`) |
| 0.4 `qemu -d int`: no `do_interrupt(10/12)`, no `ill` | PASS — 0 hits |

Earlier fixes still holding: DPORT IRAM0 cache enable in the reset vector
(`0x3ff00040 = 0x08`, `0x3ff00044 = 0x00`); firmware boots from the ELF's
load segments under `-kernel` (vectors at the head of the R+E segment).

Reproduce:

    bin/jolt-emb build esp32 emb/demo/hello.jolt /tmp/p0
    xtensa-esp32-elf-objdump -d /tmp/p0/prog.elf | grep -cE '\b(entry|retw)\b'   # 0
    timeout 8 qemu-system-xtensa -M esp32 -nographic -bios none -kernel /tmp/p0/prog.elf -d int 2>&1 | grep -c 'do_interrupt\|ill'  # 0

## Phase 1 — GPIO rung, blink (PASS, on jolt-emb)

`emb/demo/blink.jolt` is a real jolt program — `def`, `loop`/`recur`, `if`,
`str`, `println`, plus the new `mmio-read`/`mmio-write` primitives — that
enables GPIO2 as output and blinks it 10 times, printing the IN readback each
half-cycle. Under QEMU's GPIO model, output-enabled pins loop back into IN
reads, so `on N in=4` / `off N in=0` in the serial output *is* the pin state
the firmware wrote: the host script verifies the blink without any QEMU
instrumentation.

Platform gap found and fixed on the way: the espressif QEMU fork never sets
`out_off`/`enable_off`/`in_off` on the plain-esp32 GPIO device, so the GPIO
registers are inert (verified by raw-MMIO probe before the patch: writes
ignored, reads 0). `emb/patches/qemu-esp32-gpio-offsets.patch` sets the
esp-idf map (OUT=0x04, OUT_W1TS=0x08, OUT_W1TC=0x0C, ENABLE=0x20/24/28,
IN=0x3C; esp32/s2/s3/c3 share it, the c5/c61/h4/p4 subclasses set their own).
CI applies the patch after the QEMU checkout; the cache key carries it.

Seam added for it:
- `je_mmio_read`/`je_mmio_write` in emb/runtime (raw 32-bit volatile access,
  `je_as_long`-validated); `mmio-read`/`mmio-write` in jolt.backend-c's prims.
- `tools/emb-compile.clj` declares them in the compile ns — they are target
  primitives, not jolt.core, so they do not leak into the JVM language.

Gate: `bash tools/emb-verify-blink.sh` — 9 checks (windowed scan, blink
pattern + strict alternation from IN readback, clean finish, 10s soak alive at
timeout).

### Button rung (PASS, on jolt-emb)

`emb/demo/button.jolt` — debounce state machine over a scripted chatter
pattern: pressed window 10..19 with bounces at 12/15, released window 20..29
with bounces at 22/25; threshold 3 commits press @18 and release @28, the
bounces never cross. The LED toggle rides the real GPIO registers (W1TS/W1TC)
and the IN readback proves the pin state (4 while lit, 0 while dark). QEMU has
no GPIO input-injection seam, so the raw button is a HAL mock behind the
`raw-button` seam (strategy 2) — on silicon that seam is a GPIO IN read of an
input-enabled pull-up pin.

Front-end gap found on the way: the emb front end does not support user-fn
calls as `let*` binding inits (the class-hint path resolves the compile ns
against the host var table, which does not hold it) — the demo keeps every
call in invoke position and recomputes the pure predicates instead.

Gate: `bash tools/emb-verify-button.sh` — 10 checks (windowed scan, commit
lines @18/@28, exactly-2-commits count, final state, clean finish, 10s soak).

### PWM fade rung (PASS, on jolt-emb)

`emb/demo/pwm.jolt` — LEDC channel 0 at 10-bit resolution: HSTIMER0 CONF
(0x3FF59140) sets the duty resolution, HSCH0 CONF0 (0x3FF59000) binds the
channel, and the DUTY register (0x3FF59008, takes `duty << 4`) steps through
8 values of 128/1023 up then down. QEMU's LEDC model is native and needs no
patch: every duty write drives its `TYPE_LED` child through
`led_set_intensity`, and `-trace enable=led_set_intensity` prints the
resulting percentage — so the host script verifies the whole ramp (0, 12,
25, 37, 50, 62, 75, 87% up, back down) from the trace alone, alongside the
firmware's own serial lines.

Gate: `bash tools/emb-verify-pwm.sh` — 9 checks (windowed scan, exact ramp
order, 8+8 serial steps, peak duty line, clean finish, 10s soak).

Phase 1 is complete: blink, button and PWM fade all pass under QEMU with the
same mmio seam a developer would use on silicon.

## Phase 3 device-availability probe (2026-11-22, espressif/qemu @ 093b0c34)

`qemu-system-xtensa -M esp32` machine source (`hw/xtensa/esp32.c`) +
`-device help`. Model status for the Phase 3 table:

| Peripheral | Status | Evidence |
|---|---|---|
| UART0/1/2 | native | `TYPE_ESP32_UART` children, `-serial` works |
| GPIO | native **with patch** | `TYPE_ESP32_GPIO` + iomux (`hw/gpio/esp32_gpio.c`) — but the fork never sets `out_off`/`enable_off`/`in_off` on plain esp32 (registers inert, verified by probe: reads 0, writes ignored); `emb/patches/qemu-esp32-gpio-offsets.patch` sets the esp-idf map (esp32/s2/s3/c3 share it) |
| LEDC (PWM) | native | `TYPE_ESP32_LEDC` (`hw/misc/esp32_ledc.c`) |
| TIMG/FRC timers | native | `TYPE_ESP32_TIMG`, `TYPE_ESP32_FRC_TIMER` |
| SPI (controllers) | native | `TYPE_ESP32_SPI` children |
| SPI flash + PSRAM | native | `esp32_machine_init_spi_flash`, `TYPE_SSI_PSRAM` |
| I2C controller | native | `hw/i2c/esp32_i2c.c`; `esp32_machine_init_i2c` **attaches a real TMP105** (address 0x48, 25.0°C) to the bus |
| RTC / RTC_CNTL | native | `TYPE_ESP32_RTC_CNTL` |
| RNG / SHA / AES / RSA | native | crypto children realized |
| SDMMC | native | `TYPE_DWC_SDMMC` (+ optional SD card drive) |
| Ethernet | **native via open_eth** | `esp32_machine_init_openeth`: `open_eth` NIC at `DR_REG_EMAC_BASE`, descriptor region at +0x400, IRQ via intmatrix |
| WiFi | missing | no wlan model; use open_eth or a host-forwarded socket |
| ADC | missing | no model — synthetic sample source or host offload |
| DMA | missing | no model |
| I2C sensors | **TMP105 native**; DHT11 etc. missing | TMP105 attached by the machine; DHT11/other breakouts need a HAL mock or a QEMU device |

So the web-server rung can use **open_eth natively** (better than the stub the
plan assumed); the temp/humidity logger needs a mock I2C sensor (strategy 2:
HAL `sensor_read()` with mock/real backends); the DMA/ADC scope needs a
synthetic sample source.

### open_eth: root cause found and UNBLOCKED (2026-11-23)

The probe said open_eth is modeled, and it is — but the invocation matters.
The espressif QEMU fork's esp32 machine creates the NIC itself via
`qemu_create_nic_device("open_eth", true, NULL)`, which scans QEMU's
`nd_table` for a NIC entry — and `nd_table` is only populated by `-device`
(legacy `-nic`) options, NOT by a bare `-netdev`. `open_eth` is an internal
device (not pluggable — `-device open_eth` is rejected), so a bare
`-netdev user,id=net0` leaves `nd_table` empty: the machine silently skips
open_eth, and touching the EMAC addresses (0x3FF69000 regs / 0x3FF69400
desc) in that state double-faults the bare-metal image (`EXC_DOUBLE`,
`EXCCAUSE` 0x0f = `LOAD_STORE_PIF_ADDR_ERROR` from `do_transaction_failed`,
looping in the vector — the CPU boots with `PS.EXCM` set, so every exception
is a double exception).

**The fix is the invocation**: `-nic user` (the legacy option, which creates
the `nd_table` entry). Verified with `info mtree`: `open_eth.regs` at
0x3FF69000-0x3FF69053 and `open_eth.desc` at 0x3FF69400-0x3FF697ff appear,
and firmware probes now work — `MODER` reads 0xa000, writes stick (readback
0x1), desc ring reads 0. Local QEMU is built with slirp enabled
(`--enable-slirp`, gcc).

Model facts for the Ethernet rungs (`hw/net/opencores_eth.c`):
- regs: MODER=0x00 (RXEN=0x1, TXEN=0x2, BRO=0x8, IAM=0x10, PRO=0x20),
  INT_SOURCE=0x04, INT_MASK=0x08, PACKETLEN=0x18, TX_BD_NUM=0x20,
  MAC_ADDR0=0x40, MAC_ADDR1=0x44 (default MAC 52:54:00:12:34:56).
- desc ring at +0x400, 8-byte descriptors {len_flags, buf_ptr}:
  TX: len in bits 16-31, `TXD_RD`=0x8000 requests transmission; xmit is
  checked on MODER writes and desc writes. RX: descriptor must be
  pre-enabled with `RXD_E`=0x8000 or the packet is rejected; broadcast
  frames need MODER.BRO, others need the MAC match or MODER.PRO.
- Host-side frame capture: `-netdev dgram` (frame-per-datagram); the
  web-server rung can use slirp hostfwd for TCP once the IP stack exists.

The web-server rung is UNBLOCKED; next rung is the Ethernet TX/RX smoke
(frame out via dgram capture, frame in via broadcast desc).

### Temp logger rung (PASS, on jolt-emb)

`emb/demo/templog.jolt` — periodic sampling with real hardware timestamps:

- **Timestamps**: TIMG0 timer0 (`DR_REG_TIMERGROUP0_BASE` 0x3FF5F000),
  configured EN | INCREASE | divider 80 → 1µs ticks off the 80MHz APB clock.
  As on real silicon (and in QEMU's `esp_timg.c`), a write to T0UPDATE (0x0C)
  latches the running 54-bit counter into the read-only T0LO/T0HI pair — the
  demo does exactly that, so the timestamps are genuine peripheral counts,
  strictly increasing across samples.
- **Sensor**: HAL mock (strategy 2 — QEMU has no I2C sensor models).
  `sensor-read` returns a deterministic warming curve in 0.1°C steps
  (22.5..23.9°C); on silicon its body becomes an I2C transaction, the logging
  pipeline around it is identical.
- The T0CONFIG word is written as a decimal literal (3221880832) because jolt
  has no bitwise prims yet — worth adding (`logand/logior/shift`) before the
  web-server rung needs more register fiddling.

Gate: `bash tools/emb-verify-templog.sh` — 10 checks (windowed scan, exact
sensor curve, 8 sample lines, strictly increasing + non-zero timestamps,
clean finish, 10s soak).

### DMA scope rung (PASS, on jolt-emb)

`emb/demo/scope.jolt` — a sampled waveform capture, the second Phase 3 rung:

- **Timestamps**: TIMG0 timer0, same T0UPDATE-latch pattern as the temp
  logger — genuine peripheral counts, strictly increasing across 16 samples.
- **Waveform**: QEMU models neither DMA nor an ADC, so the sample source is a
  HAL mock (strategy 2). `sample-read` returns a deterministic triangle
  (0,24,...,168,168,...,24,0 in ADC counts); on silicon its body becomes a DMA
  burst from the ADC, the capture pipeline around it is identical.
- **Capture pipeline**: one accumulator loop computes sum/min/max in the same
  pass it prints each sample, then the summary line reports
  `n=16 sum=1344 min=0 max=168 mean=84` — the arithmetic the rung exists to
  prove. (No user-fn call inside `let*` binding inits — the front-end gap —
  so the pure `sample-read` is recomputed in each accumulator.)

Gate: `bash tools/emb-verify-scope.sh` — 11 checks (windowed scan, exact
triangle waveform, 16 sample lines, strictly increasing + non-zero timestamps,
summary stats, clean finish, 10s soak).

### Ethernet smoke rung (PASS, on jolt-emb)

`emb/demo/eth0.jolt` — a real open_eth **TX -> RX round trip** driven entirely
from jolt through the mmio seam (no C app code):

- The firmware arms the RX ring (four descriptors pre-enabled at index 0x40,
  byte offset 512 — the model sets `rx_desc = TX_BD_NUM` on the RXEN 0->1
  edge, and the default `TX_BD_NUM` is 0x40), writes a 42-byte ARP request for
  the slirp gateway (10.0.2.2) into a RAM frame buffer, and posts it as a TX
  descriptor. **Order matters**: the model checks start-xmit on every
  descriptor write, so `buf_ptr` goes first and the `len_flags` (TXD_RD) write
  goes last — that write is what kicks the send.
- MODER is then set to `RXEN | TXEN | PRO` (0x23); the RXEN edge lands on the
  prepared ring and the TXEN edge sends the ARP request. PROMISC accepts every
  frame slirp sends.
- The firmware polls the first RX descriptor; slirp's **ARP reply** lands
  (68 bytes). The script asserts the landed frame's EtherType
  (`0x0608` = 1544 = ARP) and opcode (`2` = reply) — only possible if the
  guest's request reached slirp and the reply came back through the descriptor
  ring. Deterministic across runs.

Frame buffers live high in the heap region (above `_end`, below the stack) so
they do not clobber the program's static data — the first attempt put them at
`0x3FFAE000`, inside `.data`/`.bss`, which corrupted globals.

Platform gap found and fixed on the way: the bare-metal image needs
`__ashrdi3` (arithmetic right shift of a signed 64-bit). gcc lowers a 64-bit
`>>` to the xtensa `sra` instruction, which returns **garbage** under this
QEMU/call0 config (the rotate `src` works, `sra` does not — verified by
disassembly + QEMU run). `emb/bsp/esp32_helpers.c` now implements `__ashrdi3`
via 32-bit halves only (the high half uses a 32-bit arithmetic shift, which
works), avoiding the 64-bit `sra` entirely. This also unblocks jolt's
`bit-shift-right` on the esp32 target.

Gate: `bash tools/emb-verify-eth0.sh` — 9 checks (windowed scan, RX ring
armed, TX armed, a frame landed, landed frame is ARP + a reply, clean finish,
20s soak). **Launch with `-nic user`** — a bare `-netdev` leaves QEMU's
`nd_table` empty, open_eth is never created, and EMAC access double-faults
(the root-cause section above).

### Web server, foundation rung — network reachability (PASS, on jolt-emb)

`emb/demo/web0.jolt` — the first increment of the web server. For slirp to
deliver ANY inbound packet to the guest it must first resolve the guest IP
(10.0.2.15) via ARP, so this rung runs a continuous RX loop that **answers ARP
requests**, making the guest genuinely reachable on the user-mode network:

- A host client connecting through `-nic user,hostfwd=tcp::PORT-:80` makes
  slirp ARP for the guest; the guest replies (serial: "ARP reply sent"), and
  slirp then delivers an IPv4 frame (serial: "frame eth=8" — ethertype 0x0800).
  Deterministic across runs.
- The RX ring uses a single descriptor with `RXD_WRAP` set, so the model wraps
  back to the ring start after each receive and the polling loop stays in sync;
  the loop re-arms the descriptor after every frame.
- Frame construction is byte-level: the ARP reply echoes the requester's MAC/IP
  from the request's words and uses the bitwise prims (`bit-and`,
  `bit-shift-right`) added in d02a6b73c.

This rung proves the guest can participate in IP networking at all. The next
increment adds a TCP stack (SYN-ACK handshake) and an HTTP responder.

Gate: `bash tools/emb-verify-web0.sh` — 5 checks (windowed scan, RX ring
armed, guest answered ARP, guest received an IP frame, no error markers).
**Launch with `-nic user,hostfwd=...`** (same nd_table caveat as above).

### Web server, TCP/HTTP increment — WIP, blocked on slirp (not a passing rung)

`emb/demo/web1.jolt` (uncommitted WIP) builds on web0 with a TCP SYN-ACK
responder and an HTTP responder. The guest now **transmits a byte-perfect
SYN-ACK** — verified by frame dump: correct echoed MAC/IP/port, seq=1000,
ack=request_seq+1, flags SYN|ACK, and both IP and TCP checksums verified
correct over the pseudo-header. Several real bugs were found and fixed along
the way (all confirmed by QEMU `-trace open_eth_*`):

- the TX frame was being clobbered by the stack (moved `txframe` to 0x3FFF8000,
  below the 0x3FFFF000 stack top);
- the IP/TCP checksum patches wrote into the src-IP field (fixed to the low 16
  bits + `bswap16` for big-endian);
- `csum-bytes`'s `n` counts 16-bit **words**, not bytes (IP=`(14 10)`, pseudo
  IP=`(26 4)`, TCP header=`(34 10)`, HTTP TCP+body=`(34 30)`);
- the 32-bit port write at `txframe+36` overshot into `seq[0:2]` (zeroed with a
  write at `txframe+38` before the seq write);
- `get?` matched 64-byte pure-SYN frames (added an ACK-flag requirement);
- `send-syn-ack` was missing its TX descriptor post entirely;
- the TX ring pointer advanced after the ARP send, so a later frame written to
  desc[0] was never seen — fixed with `TXD_WR` on every TX descriptor (this made
  the SYN-ACK actually transmit).

**Blocker:** despite the byte-perfect, transmitted SYN-ACK, slirp keeps
retransmitting the SYN and never completes the handshake (curl times out; the
guest never sees a GET). Frame padding to the 60/64-byte Ethernet minimum was
tested and does not help. This needs libslirp-side debugging (why slirp rejects
a valid SYN-ACK) — out of scope for a guest-side rung. The web-server rung is
therefore **not** complete; web0 (reachability) remains the committed, passing
foundation.

## Phase 4 — HC-SR04 ultrasonic distance logger (PASS, on jolt-emb)

`emb/demo/hcsr04.jolt` — the first Phase 4 rung. Phase 4 devices (ultrasonic
sensors, digital I²C sensors, LED displays) are not modelled in QEMU, so the
sensor is a HAL mock (strategy 2): `sensor-distance-cm` returns a deterministic
approach/recede curve in cm (200,145,90,35,30,80,130,180). On silicon its body
becomes an HC-SR04 trigger/echo GPIO-timing measurement (or an I²C read for a
digital ultrasonic part); the logging + alarm pipeline around it is identical.

The rung logs 8 distance samples with real hardware timestamps (TIMG0 timer0,
the same free-running 1µs counter the temp-logger/scope rungs use — a T0UPDATE
write latches the running counter into T0LO/T0HI) and raises an `ALARM` marker
whenever the distance drops below 50cm, then reports the total alarm count (2 —
the two closest samples).

Gate: `bash tools/emb-verify-hcsr04.sh` — 14 checks (windowed scan, exact
distance curve, exactly 2 ALARM markers on the sub-50cm samples and nowhere
else, total alarms=2, strictly increasing + non-zero TIMG0 timestamps, clean
finish, 10s soak).

## Phase 4 — DHT11 temperature+humidity logger (PASS, on jolt-emb)

`emb/demo/dht11.jolt` — the second Phase 4 rung. The DHT11 sends a 40-bit
packet (humidity integer, temperature integer, 8-bit checksum = the low byte
of the data sum), and a real driver recomputes the checksum and rejects the
packet when it mismatches, because the single-wire bus is noise-prone. QEMU
models no DHT11, so the sensor is a HAL mock (strategy 2): the mock returns
the packet fields and deliberately corrupts the checksum of sample 5, proving
the driver's integrity check catches a bad packet (1 CRC error among 8
samples, 7 valid).

The rung logs 8 samples (humidity 40..54 %RH, temperature 20..27°C) with real
hardware timestamps (TIMG0 timer0, T0UPDATE latch — the same free-running 1µs
counter the temp-logger/scope/hcsr04 rungs use).

Gate: `bash tools/emb-verify-dht11.sh` — 15 checks (windowed scan, exact
humidity + temperature curves, exactly 7 VALID and 1 CRC-ERR on the corrupted
sample 5 with no false CRC-ERR elsewhere, summary valid=7 crc-errors=1,
strictly increasing + non-zero TIMG0 timestamps, clean finish, 10s soak).

## Phase 4 — MAX7219 8x8 LED matrix display driver (PASS, on jolt-emb)

`emb/demo/max7219.jolt` — the third Phase 4 rung, and the first Phase 4
*actuator* (the earlier rungs were sensors). The MAX7219 is an SPI-led display
driver: after an init sequence (decode mode, scan limit, intensity,
display-on) the host writes one bit pattern per row to row registers 1..8 and
the driver scans them out to the matrix. QEMU models neither SPI nor the
MAX7219, so the display is a HAL mock (strategy 2): `max7219-row` is the frame
buffer as a pure function (on silicon its body becomes the SPI row-register
writes); the driver logic under test is real — it extracts each pixel with
bitwise ops (`bit-and`, `bit-shift-right`) and renders the frame, then counts
the lit pixels.

The frame is a smiley face (row masks 0x00,0x3C,0x42,0xA5,0x81,0xA5,0x42,0x3C,
bit 7 = leftmost pixel), rendered as 8 ASCII rows plus a pixels-lit total (22).

Gate: `bash tools/emb-verify-max7219.sh` — 15 checks (windowed scan, init
line, the exact 8x8 frame row by row, pixels-lit=22, clean finish, 10s soak).

## I2C bus expansion — TMP105 temperature sensor (PASS, on jolt-emb)

`emb/demo/tmp105.jolt` — **the I2C stack expansion**, and the first rung to
drive a *real QEMU peripheral device* (not a HAL mock). QEMU's esp32 machine
(`esp32_machine_init_i2c`) attaches a real **TMP105** I2C temperature sensor
(7-bit address 0x48, set to 25.0°C) to the ESP32's native hardware-I2C
controller (`DR_REG_I2C_EXT_BASE` = 0x3FF53000). This rung is a genuine jolt
I2C driver: it programs the controller's CMD registers, pushes bytes to the TX
FIFO, and triggers the transaction with the CTR `TRANS_START` bit, then reads
the result from the RX FIFO — exactly as a jolt I2C driver would on silicon.

The transaction is the standard I2C read of the TMP105 temperature register
(0x00):

```
CMD0  WRITE 2 bytes  0x90 (addr-write) + 0x00 (register pointer), ack check+expect
CMD1  RSTART
CMD2  WRITE 1 byte   0x91 (addr-read), ack check+expect
CMD3  READ 2 bytes
CMD4  STOP
CTR   MS_MODE | TRANS_START   -> controller runs the sequence synchronously
```

The ESP32 I2C CMD register fields: OPCODE bits 11-13, BYTE_NUM bits 0-7,
ACK_CHECK_EN bit 8, ACK_EXP bit 9; opcodes RSTART=0, WRITE=1, READ=2, STOP=3,
END=4. The TMP105 temperature is 8.8 fixed-point (high byte = integer °C), so
the 25.0°C sensor reads back 0x19, 0x00 → 25°C. The rung asserts the
temperature and that INT_RAW shows TRANS_COMPLETE with no ACK_ERR.

The TMP105 stands for the popular I2C temperature-sensor class (TMP102,
MCP9808, LM75, and the I2C variants of the usual breakouts); the same driver
talks to the real part over the same bus on hardware. This opens the whole
I²C-sensor family (SparkFun/Adafruit/Digikey) to a real jolt driver rather than
a mock.

Gate: `bash tools/emb-verify-tmp105.sh` — 6 checks (windowed scan, temperature
reads 25°C, transaction OK, clean finish, no error markers, 10s soak).

## Conventions for every rung

- One rung per PR: jolt code + QEMU command line + host assertion script.
- Never start a project whose gate precondition is red (e.g. a failing
  0.3 scan blocks all project work).
- Device-availability probe before any Phase 3 project:
  `qemu-system-xtensa -M esp32 -device help` + read the machine source for
  the peripheral; record native/stub/mock/missing here.
- QEMU esp32 UART0 register map (Espressif's model, `hw/char/esp32_uart.c`):
  FIFO at +0x00 (read = pop RX, write = push TX), STATUS at +0x1C with
  RXFIFO_CNT in bits 0..7 and TXFIFO_CNT in bits 16..23. Verify against
  `uart_types.h` before trusting these offsets on silicon.
