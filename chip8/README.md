# chip8

A CHIP-8 emulator with a debugger, built on lumen. It runs in a desktop window
and in a browser from the same code.

It lives in lumen's repository for now. It uses only lumen's public systems,
so it can move to a repository of its own.

## Run

From lumen's directory, after the setup in its README:

    sbcl --load chip8/run.lisp chip8/roms/3-corax+.ch8
    sbcl --load chip8/run.lisp chip8/roms/8-scrolling.ch8 xo-chip

The second word is the machine to be: `chip-8` if it's left out,
`super-chip` or `xo-chip`.

The keypad is on `1234`, `QWER`, `ASDF` and `ZXCV`, and can be clicked or
tapped. As in Octo, Space is the keypad's 6 as well, and the arrows are its 5,
7, 8 and 9, where W, A, S and D are: programs written with Octo say "press
space" and "use the arrows". P pauses and continues, Enter runs one
instruction, Backspace starts the program again, and Esc quits. L shows and
hides the debugger, and K the keypad: with neither, the game has the whole
window.

Beside the screen are the registers, the top of the stack, the sprite that I
points at, and the program around PC. Each row of the program is two bytes,
shown also as two rows of pixels, so sprites stand out from instructions.

The program listing stays still while PC moves down it, and moves only when PC
leaves it. Scrolling it pauses the program: with the wheel, by dragging it, or
with Page Up and Page Down. It goes back to PC, if PC is no longer on it, when
you continue, step or reset.

In a REPL, load `setup.lisp`, then `(asdf:load-system "chip8/desktop")` and
call `(chip8/desktop:run "chip8/roms/2-ibm-logo.ch8" :platform :xo-chip
:speed 15 :paused t)`. `:speed` is in instructions per sixtieth of a second;
without it, the program runs at a speed that suits the platform.

## In a browser

`tools/build-web.sh` builds this too, into `build/web/chip8/`. There are
three pages, all in `web/`:

- `index.html` is the gallery: a picture of each program and of each test
  ROM, to choose one from. It can also open a ROM file of your own, which
  stays in your browser.
- `play.html` is the emulator, with the program in its address. Its buttons
  show and hide the keypad and the debugger, and its settings are the machine
  and the speed. A game starts with only the game; a test ROM or a file of
  your own starts with the debugger.
- `edit.html` has a program in XO-Lisp on the left and the emulator on the
  right. The compiler is in the page, in `editor.wasm` with the emulator:
  the button compiles the program and runs it, or lists what is wrong and
  goes to where each problem is. Another downloads the ROM. The program
  stays in your browser. It is checked as it is written, and what is wrong
  is underlined. The editor is CodeMirror, in `web/vendor/codemirror/`,
  which colors the program; `web/xo-lisp-mode.js` indents it as Lisp is. The
  examples are there to choose, each kept apart as you change it, beside a
  program of your own; `edit.html?example=swarm` opens one and runs it, as
  the gallery's links do.

The gallery's pictures are in `web/shots/`. `sbcl --script tools/shots.lisp`
makes them again, by running each program for ten seconds with no window.

## XO-Lisp

`src/lisp/` is a compiler for XO-Lisp, a small Lisp that compiles to XO-CHIP
programs. `docs/lisp-design.md` is its design, and ends with what is built.
`examples/snake.lisp` is a game written in it:

    sbcl --load chip8/tools/xo-lisp.lisp chip8/examples/snake.lisp
    sbcl --load chip8/run.lisp chip8/examples/snake.ch8 xo-chip

In an editor, with `(asdf:load-system "chip8/lisp")` done, compiling
`snake.lisp` or one definition in it checks the program, and what is refused
is reported at the form that is wrong. Loading the file writes the ROM.

`(xo-lisp:check-text "...")` compiles a program that is a string, as an
editor holds it, and gives back what is wrong with it: each problem with
its message and the lines and columns it is at.

The compiler is written to run in Clysm as well as in SBCL, so that a page
can compile a program itself. `chip8/tools/check-clysm.sh` compiles it with
Clysm and checks that it makes the same ROMs of the examples there.

`examples/swarm.lisp` is another, built and run the same way: bugs come in
from the edges and make for a ship that shoots them, on the screen of 128
by 64 and in two colours. Its bugs and shots
are structures in lists on the heap, made as they come and freed as they
go.

In a REPL, `(asdf:load-system "chip8/lisp")`, then
`(xo-lisp:compile-program '((defun main () (+ 1 2))))` gives the ROM, and
`(xo-lisp:compile-rom "chip8/examples/snake.lisp")` writes one from a file.

## Test

    (asdf:test-system "chip8")

This runs the test ROMs without a window and compares what they draw with the
pictures in `tests/expected/`. After a change that is meant to alter a
picture, call `(chip8/tests:record)` and look at the difference.

## Write a program

`chip8:assemble` makes a ROM's bytes from a program written as a list:

    (chip8/desktop:run
     (chip8:assemble
      '((ld v0 10)              ; x
        (ld v1 12)              ; y
        (ld i ball)             ; a label, before it is there
        (ld v2 6)
        (drw v0 v1 4)           ; show the ball
        wait                    ; a symbol by itself is a label
        (sknp v2)               ; skip the next unless key 6 is down
        (jp move)
        (jp wait)
        move
        (drw v0 v1 4)           ; drawn again where it is, it is gone
        (add v0 1)
        (drw v0 v1 4)           ; and it is shown one to the right
        (jp wait)
        ball
        (bytes #b01100000 #b11110000 #b11110000 #b01100000))))

An instruction is written as the debugger shows it, without the commas: `LD
V0, #0A` is `(ld v0 10)`, `LD ST, V2` is `(ld st v2)`, and `DRW V0, V1, 4` is
`(drw v0 v1 4)`. Nothing in the assembler is about any one instruction: it
reads the same table as the interpreter and the disassembler, and finds which
instruction a form is by its shape. `(bytes ...)` puts bytes in as they are,
for sprites and sounds. XO-CHIP's four-byte load is `(ld i (long address))`.

Give `:platform` for a SUPER-CHIP or XO-CHIP program; an instruction that the
platform lacks is refused, and what is wrong with a program is said with the
form that it is wrong in. `chip8:instruction-form` goes the other way, from
an instruction's number to its form. A program is a list, so Lisp is its
macro language: build it with backquote and functions.

## Layout

- `src/machine.lisp`: the machine. No dependencies, and no lumen. The
  instructions are one table, `define-instructions`, from which the
  interpreter and the disassembler are both made.
- `src/assembler.lisp`: programs as lists of Lisp forms, assembled by the
  same table.
- `src/game.lisp`: the machine as a lumen game. It decides where things go
  and what they say; lumen does the drawing, input and sound.
- `src/desktop.lisp`, `src/web.lisp`: the two ways to start it.
- `docs/lisp-design.md`: the design of XO-Lisp, a Lisp that compiles to XO-CHIP
  programs through the assembler. Not built yet.
- `roms/`: programs to run, which other people wrote, with their own licenses.
  See `roms/README.md`. Everything else is under the MIT license, in `LICENSE`
  at the top of the repository.

## What it emulates

Three machines, chosen when a program is started:

- `chip-8`: the original of the COSMAC VIP, including the behaviour that
  later interpreters changed.
- `super-chip`: adds the 128 by 64 screen, scrolling, 16 by 16 sprites, a
  big font and saved flags. It behaves as modern SUPER-CHIP interpreters do,
  not as the HP 48 calculators did.
- `xo-chip`: adds 64 KB of memory, a second drawing plane, which makes four
  colors, scrolling up, and saving ranges of registers.

A program doesn't say which machine it was written for. If one uses an
instruction that only a later machine has, the emulator stops, says which
machine the program needs, and offers a button that switches to it and starts
the program again. A program too big for anything but XO-CHIP is run as
XO-CHIP. Neither can tell a program that uses nothing new but expects a later
machine's behaviour, so the choice is still yours to make.

Which instructions each has, and how the shared ones differ, is in
`src/machine.lisp`: see `*platforms*` and the `:on` entries of the table.

`roms/xo-chip/` has 22 games and demos written for XO-CHIP, from the CHIP-8
Community Archive. The page lists them and runs each at the speed, and with
the quirks, that it was written for. On a desktop, give `xo-chip` as the
machine; three of them (Skyward, Super NeatBoy and Super Octo Track XO) want
a quirk changed, which `programs.json` there says and `chip8:set-quirk` does.

Each has four colors of its own for its screen, which `programs.json` says
too: for a pixel that is dark, lit in the first plane, lit in the second, and
lit in both. The page draws the program in them, and the pictures on the
first page are in them. On a desktop, give them as `:colors`, a list of four
like `"#c7f0d8"`. A program that isn't in the list is drawn in the
emulator's green.

XO-CHIP programs can set a sound pattern and pitch, and are heard with them:
the pattern's 128 bits go round at 4000 a second, faster or slower by the
pitch. A program that sets none beeps. A new pattern is played from its
first bit, where Octo carries on from the bit it had reached, so a tune made
by changing the pattern can sound a little different here.
