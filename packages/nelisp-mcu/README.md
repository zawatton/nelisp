# NeLisp MCU AVR blink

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

## Flash over the Arduino bootloader

Replace `<port>` with the serial device path. Use the board's USB serial
bootloader and leave the fuse and lock bits untouched. Keep ISP disconnected.

```sh
cd .lane-tmp/out
avrdude -p m328p -c arduino -P <port> -b 115200 -D -U flash:w:blink-uno.hex:i
avrdude -p m2560 -c wiring -P <port> -b 115200 -D -U flash:w:blink-mega.hex:i
```
