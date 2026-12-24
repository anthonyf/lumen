# lumen

A small 2D game framework in Common Lisp. The core is portable; the desktop
backend uses GLFW and OpenGL 3.3, and the browser backend uses WebGL2 through
[Clysm](https://github.com/cxxxr/clysm).

## Setup

You need SBCL, [ocicl](https://github.com/ocicl/ocicl) for the Lisp libraries,
and the GLFW 3 library. Sound uses OpenAL, which macOS has already; without
it, games run silently.

- macOS: `brew install sbcl ocicl glfw`
- Debian/Ubuntu: `sudo apt install sbcl libglfw3 libopenal1`, and ocicl as its
  README describes
- Fedora: `sudo dnf install sbcl glfw openal-soft`, and ocicl likewise
- Windows: put `glfw3.dll` (and `soft_oal.dll` for sound) on your PATH

Then, once per computer, and once in this directory:

    ocicl setup       # no need to edit your startup file for this project
    ocicl install     # downloads the versions pinned in ocicl.csv

`ocicl.csv` belongs in Git; the `ocicl/` directory of downloads doesn't. To
move to newer versions, run `ocicl latest`, or run the "Desktop" workflow on
GitHub with "update" ticked, which tests them before it commits.

## Run

    sbcl --load run.lisp breakout   # a complete small game
    sbcl --load run.lisp quad       # one rotating textured quad
    sbcl --load run.lisp sprites    # 10,000 sprites; hold Up/Down to change

The title bar shows average and worst frame times. Esc quits.

In a REPL, load `setup.lisp`, then `(asdf:load-system "lumen/examples")`. To
measure without vsync, call `(lumen/examples:sprites :count 50000 :vsync nil)`.

## Run in a browser

You need SBCL, Node.js 22 or later, and a checkout of Clysm next to this one:

    git clone https://github.com/cxxxr/clysm ../clysm
    tools/build-web.sh
    python3 -m http.server -d build/web

Then open http://localhost:8000. Clysm is developed against Chrome; its own
demos ask for Chrome or Edge 137 or later.

`.github/workflows/pages.yml` does the same on every push to `main` and
publishes the result with GitHub Pages. It pins a Clysm commit; change
`CLYSM_COMMIT` there to upgrade.

## CHIP-8

`chip8/` is a CHIP-8 emulator with a debugger, built on lumen: a larger
example, and a project of its own that happens to live here. See
[chip8/README.md](chip8/README.md).

    sbcl --load chip8/run.lisp chip8/roms/3-corax+.ch8

The browser build puts it at `chip8/` beside the demos.

## Test

In a REPL, load `setup.lisp`, then run `(asdf:test-system "lumen")`. Those tests
don't open a window. `sbcl --non-interactive --load tests/desktop.lisp` does: it
plays each example briefly and checks what was drawn.

## Layout

- `src/`: portable core. No CFFI or OpenGL here.
  - `protocol.lisp`: what a backend must implement
  - `input.lisp`: keyboard, mouse and touch
  - `batch.lisp`: sprite batcher
  - `font.lisp`: pixel font and rectangles
  - `ui.lisp`: buttons, and what the pointer is over
  - `sound.lisp`: sounds made from samples computed in Lisp
  - `shaders.lisp`: one GLSL body, with GL 3.3 and WebGL2 headers
  - `loop.lisp`: fixed-step loop, plus `setup`, `update` and `render`
- `gl/`: desktop backend
- `web/`: browser backend and page
- `tools/build-web.sh`: browser build
- `examples/`, `tests/`
- `chip8/`: the CHIP-8 emulator, with its own system definition

## Live editing

`update` and `render` are generic functions, so you can redefine their methods
while a game runs. The window must stay on the main thread on macOS, so start
the game from a terminal and connect your editor to a Swank or Slynk server
running in another thread.

## License

MIT: see `LICENSE`. That covers everything here except the programs in
`chip8/roms/`, which other people wrote and which keep their own licenses, as
the READMEs there say.
