# NeLisp MCU on AVR

Stage A1 builds a D13 blink image for the Arduino Uno (ATmega328P, PB5) and
Arduino Mega (ATmega2560, PB7). GNU Emacs 31.1 builds both images from Lisp.
The LED changes state every 1,600,051 cycles, approximately 100.003 ms at
16 MHz, for a full period of approximately 200.006 ms.

## Build and test

Run from the repository root.

```sh
taskset -c 20,21 emacs -Q --batch -L packages/nelisp-mcu/src \
  -l nelisp-mcu-avr-blink -f nelisp-mcu-avr-build-blink
```

The build writes the Intel HEX images and their maps under `.lane-tmp/out/`.
The maps record image sizes, addresses, and SHA-256 digests of the flash bytes.

```sh
# Put simavr and avr-objdump (host checks only) on PATH first, e.g.:
export PATH=/path/to/avrtools/usr/bin:$PATH
taskset -c 20,21 emacs -Q --batch -L packages/nelisp-mcu/src \
  -l packages/nelisp-mcu/test/nelisp-mcu-avr-test.el \
  -l packages/nelisp-mcu/test/nelisp-mcu-simavr-test.el \
  -f ert-run-tests-batch-and-exit
```

The simulator tests use a small Lisp-generated ELF to configure simavr 1.6's
GPIO VCD trace. The `-ff` argument follows the ELF and loads the HEX at reset
address zero. The test traces PB7 with the wrong Mega mapping, then traces PB5
to confirm the same faulty image ran.

## Compile an A2 firmware program

`nelisp-mcu-aot-read-file` reads a closed program with the GNU Emacs reader.
Pass the forms, `uno` or `mega`, and an output prefix to
`nelisp-mcu-aot-compile`. It writes an Intel HEX image and a manifest with
the target profile and memory budget.

```sh
taskset -c 20,21 emacs -Q --batch -L packages/nelisp-mcu/src \
  -l nelisp-mcu-aot \
  --eval '(nelisp-mcu-aot-compile
            (nelisp-mcu-aot-read-file "packages/nelisp-mcu/corpus/12-fibonacci.el")
            (quote uno) "out/nelisp-mcu-fibonacci-uno")'
```

At 16 MHz the firmware uses polled UART0 at 9600 baud, 8N1.
`nelisp-mcu-print` prints one value followed by a newline and returns the
value. `nelisp-mcu-done` emits `MCU-DONE`. GNU Emacs runs the same corpus
sources with the print and completion functions in `test/nelisp-mcu-host-shim.el`.

MCU-16 uses little-endian 16-bit value words. The low two bits of a fixnum
are `10`, and its signed payload ranges from −8192 to 8191. An integer
literal outside this interval signals `nelisp-mcu-integer-range` at build
time. Runtime arithmetic overflow produces `MCU-ERROR nelisp-mcu-integer-range`
on UART. GNU Emacs computes the wider result in the overflow corpus case.

The managed profile uses four-byte cons cells with two traced value words
and a separate table with one state byte per cell. The default pool has 48
cells on Uno and 96 on Mega. At allocation safepoints, the collector walks
the generated Lisp value stack, marks reachable cells, and sweeps the pool.
An image can request a different pool size through the compiler's fourth
argument, for example `(:cons-cells 520)`. That capacity fixture builds on
Mega and signals `nelisp-mcu-capacity` on Uno.

Strings use immutable flash bytes and small tagged SRAM headers. Symbols
use stable image-local IDs with names in flash. The closure pool holds a
code ID and a traced environment per closure. Captured bindings share
mutable boxes, so separate closures can observe each other's assignments.

With `simavr` on `PATH`, run the A2 differential suite. It runs each source
in a fresh GNU Emacs and compares the full UART transcript on both devices.

```sh
timeout 110s taskset -c 20,21 emacs -Q --batch \
  -L packages/nelisp-mcu/src -L packages/nelisp-mcu/test \
  -l nelisp-mcu-corpus-test \
  -f ert-run-tests-batch-and-exit
```

Set `nelisp-mcu-corpus-artifact-directory` to an existing directory before
running ERT to retain the per-program manifests. They include the measured
CPU stack high-water mark, collection count, and maximum foreground GC
pause. The timer samples the pause in units of 64 CPU cycles.

## Flash over the Arduino bootloader

Replace `<port>` with the serial device path. Use the board's USB serial
bootloader and leave the fuse and lock bits untouched. Keep ISP disconnected.

```sh
cd .lane-tmp/out
avrdude -p m328p -c arduino -P <port> -b 115200 -D -U flash:w:blink-uno.hex:i
avrdude -p m2560 -c wiring -P <port> -b 115200 -D -U flash:w:blink-mega.hex:i
```
