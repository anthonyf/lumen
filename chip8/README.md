# chip8

A CHIP-8 emulator with a debugger, built on lumen. It runs in a desktop window
and in a browser from the same code.

It lives in lumen's repository for now. It uses only lumen's public systems,
so it can move to a repository of its own.

## Run

From lumen's directory, after the setup in its README:

    sbcl --load chip8/run.lisp chip8/roms/3-corax+.ch8

The keypad is on `1234`, `QWER`, `ASDF` and `ZXCV`, and can be clicked or
tapped. Space pauses and continues, Enter runs one instruction, Backspace
starts the program again, and Esc quits.

Beside the screen are the registers, the top of the stack, the sprite that I
points at, and the program around PC. Each row of the program is two bytes,
shown also as two rows of pixels, so sprites stand out from instructions.

In a REPL, load `setup.lisp`, then `(asdf:load-system "chip8/desktop")` and
call `(chip8/desktop:run "chip8/roms/2-ibm-logo.ch8" :speed 15 :paused t)`.
`:speed` is in instructions per sixtieth of a second.

## In a browser

`tools/build-web.sh` builds this too, into `build/web/chip8/`. The page has a
menu of the test ROMs and can open a ROM file of your own, which stays in
your browser.

## Test

    (asdf:test-system "chip8")

This runs the test ROMs without a window and compares what they draw with the
pictures in `tests/expected/`. After a change that is meant to alter a
picture, call `(chip8/tests:record)` and look at the difference.

## Layout

- `src/machine.lisp`: the machine. No dependencies, and no lumen. The
  instructions are one table, `define-instructions`, from which the
  interpreter and the disassembler are both made.
- `src/game.lisp`: the machine as a lumen game. It decides where things go
  and what they say; lumen does the drawing, input and sound.
- `src/desktop.lisp`, `src/web.lisp`: the two ways to start it.
- `roms/`: test ROMs, with their own license. See `roms/README.md`.

## What it emulates

The original CHIP-8 of the COSMAC VIP, including the behaviour that later
interpreters changed: see the top of `src/machine.lisp`. SUPER-CHIP and
XO-CHIP are not supported yet.
