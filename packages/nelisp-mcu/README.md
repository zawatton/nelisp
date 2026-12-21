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
taskset -c 20,21 emacs -Q --batch \
  -L packages/nelisp-mcu/src -L packages/nelisp-mcu/test \
  --eval "(dolist (feature '(nelisp-mcu-avr-test nelisp-mcu-simavr-test)) \
            (require feature))" \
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
  --eval "(dolist (feature '(nelisp-mcu-avr-test nelisp-mcu-simavr-test
                            nelisp-mcu-corpus-test nelisp-mcu-peripheral-test
                            nelisp-mcu-avr-adc-model-test nelisp-mcu-avr-uart-test
                            nelisp-mcu-avr-extint-test nelisp-mcu-avr-irq-safety-test
                            nelisp-mcu-hybrid-console-test))
            (require feature))" \
  -f ert-run-tests-batch-and-exit
```

Set `nelisp-mcu-corpus-artifact-directory` to an existing directory before
running ERT to retain the per-program manifests. They include the measured
CPU stack high-water mark, collection count, and maximum foreground GC
pause. The timer samples the pause in units of 64 CPU cycles.

## A3 peripherals and interrupts

Peripheral sources live in `peripheral-corpus/`, separate from the A2
differential corpus. Compile any source with `nelisp-mcu-aot-read-file` and
`nelisp-mcu-aot-compile` as above, replacing the corpus path and output prefix.
The examples cover deferred Timer0 blink and tick counting, OC0A PWM duty
sweep, UART0 echo, and polled plus interrupt driven ADC conversion.

Register forms take quoted register and bit symbols, for example
`(nelisp-mcu-reg-read 'TCCR0A)`, `(nelisp-mcu-reg-write 'OCR0A 63)`, and
`(nelisp-mcu-reg-bit-set 'TIMSK0 'TOIE0)`. Interrupt declarations have one
source and one named handler, as in
`(nelisp-mcu-defirq timer0-ovf timer-blink-handler)`. The ISR records events
for foreground `(nelisp-mcu-dispatch)` calls. The fixed ring has 16 slots,
with 15 usable events before its sticky overflow indicator is set.
`nelisp-mcu-atomic` preserves the prior interrupt state around a critical
section. Timer1 remains reserved by A2 for GC metrics. Hardware acknowledges
Timer0 overflow and compare, edge-triggered INT0, and PCINT0 on vector entry.
The UART RX ISR reads UDR0 into its byte ring for foreground reads. The TX
empty ISR disables its own interrupt when the ring drains. ADC conversion
starts use the ADIF write-one-to-clear bit explicitly.

The PWM sweep drives OC0A on Uno D6/PD6 and Mega D13/PB7, using Timer0 at a
prescale of 1 in the sweep corpus. The deterministic VCD fixture uses a
prescale of 8. Simulator checks measure timer blink edges, PWM duty and period,
default ADC conversion output, UART0 interrupt echo, external INT0, and PCINT0
VCD/runtime behavior on both devices. ADC sample injection uses a host register
model because analog input was not exercised through the tested simavr CLI
path. These checks use simulator models and do not cover physical boards.
Register and pin descriptions use the documented offline device subset.

Run the complete MCU package suite with host tools on `PATH`:

```sh
export TMPDIR="$PWD/.lane-tmp/tmp"
mkdir -p "$TMPDIR"
ulimit -v 8388608
# Ensure simavr and avr-objdump are already on PATH.
timeout 110s taskset -c 20,21 emacs -Q --batch \
  -L packages/nelisp-mcu/src -L packages/nelisp-mcu/test \
  --eval "(dolist (feature '(nelisp-mcu-avr-test nelisp-mcu-simavr-test
                            nelisp-mcu-corpus-test nelisp-mcu-peripheral-test
                            nelisp-mcu-avr-adc-model-test nelisp-mcu-avr-uart-test
                            nelisp-mcu-avr-extint-test nelisp-mcu-avr-irq-safety-test
                            nelisp-mcu-hybrid-console-test))
            (require feature))" \
  -f ert-run-tests-batch-and-exit
```

## A4 hybrid UART console

The console is linked when the application calls `(nelisp-mcu-console-run)`.
Declare fixed-arity compiled functions callable at the prompt with
`(nelisp-mcu-publish NAME ...)`. Published functions have frozen definitions.
`(nelisp-mcu-defglobal NAME INIT)` reserves a traced root for state shared by
compiled functions.

Compile the timer blink example for both supported profiles from the repository root:

```sh
export TMPDIR="$PWD/.lane-tmp/tmp"
mkdir -p "$TMPDIR" .lane-tmp/out
taskset -c 20,21 emacs -Q --batch -L packages/nelisp-mcu/src \
  -l nelisp-mcu-aot \
  --eval '(dolist (device (quote (uno mega)))
            (nelisp-mcu-aot-compile
             (nelisp-mcu-aot-read-file
              "packages/nelisp-mcu/peripheral-corpus/06-hybrid-console.el")
             device (format ".lane-tmp/out/console-%s" device)))'
```

Use UART0 at 9600 baud, 8N1. Send one form of at most 96 bytes followed by
LF and wait for the next `> ` prompt. The console prints the result in Lisp
syntax. Errors print `MCU-ERROR` followed by the condition symbol and return
to the prompt. An overlong line is discarded through LF.

The reader accepts MCU-16 fixnums, ASCII symbols and strings, lists, and
quote shorthand. The evaluator accepts `quote`, `if`, `progn`, `let`, `setq`,
and calls to the admitted primitives and published functions. A console
`setq` updates a lexical binding or stores a persistent console value. The
sample's `(set-blink-interval 2)` sets the compiled program's delay to two
Timer0 overflows. The initial delay is four overflows.

The console build uses a shared matched reader table for both profiles. The
current measured artifacts use 30,162 bytes of flash and 1,311 bytes of SRAM
on Uno, and 30,294 bytes of flash and 1,311 bytes of SRAM on Mega. The manifest
records resource totals, including the UART line buffer and reserved CPU
stack; per-function and section layout rows are additive. The linker signals
`nelisp-mcu-capacity` if an image exceeds the selected device's usable flash
or SRAM.

## Flash over the Arduino bootloader

Replace `<port>` with the serial device path. Use the board's USB serial
bootloader and leave the fuse and lock bits untouched. Keep ISP disconnected.

```sh
cd .lane-tmp/out
avrdude -p m328p -c arduino -P <port> -b 115200 -D -U flash:w:blink-uno.hex:i
avrdude -p m2560 -c wiring -P <port> -b 115200 -D -U flash:w:blink-mega.hex:i
```
