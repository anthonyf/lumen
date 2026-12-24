# lumen

A small 2D game framework in Common Lisp. The core is portable; the desktop
backend uses GLFW and OpenGL 3.3, and the browser backend uses WebGL2 through
[Clysm](https://github.com/cxxxr/clysm).

## Setup

You need SBCL, [Quicklisp](https://www.quicklisp.org/), and the GLFW 3 library.
Sound uses OpenAL, which macOS has already; without it, games run silently.

- Debian/Ubuntu: `sudo apt install libglfw3 libopenal1`
- Fedora: `sudo dnf install glfw openal-soft`
- Arch: `sudo pacman -S glfw openal`
- macOS: `brew install glfw`
- Windows: put `glfw3.dll` on your PATH

## Run

    sbcl --load run.lisp breakout   # a complete small game
    sbcl --load run.lisp quad       # one rotating textured quad
    sbcl --load run.lisp sprites    # 10,000 sprites; hold Up/Down to change

The title bar shows average and worst frame times. Esc quits.

To measure without vsync, load `lumen/examples` in a REPL and call
`(lumen/examples:sprites :count 50000 :vsync nil)`.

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

## Test

With the project somewhere ASDF can find it (such as
`~/quicklisp/local-projects/`), run `(asdf:test-system "lumen")`. The tests
don't open a window.

## Layout

- `src/`: portable core. No CFFI or OpenGL here.
  - `protocol.lisp`: what a backend must implement
  - `input.lisp`: keyboard, mouse and touch
  - `batch.lisp`: sprite batcher
  - `font.lisp`: pixel font and rectangles
  - `sound.lisp`: sounds made from samples computed in Lisp
  - `shaders.lisp`: one GLSL body, with GL 3.3 and WebGL2 headers
  - `loop.lisp`: fixed-step loop, plus `setup`, `update` and `render`
- `gl/`: desktop backend
- `web/`: browser backend and page
- `tools/build-web.sh`: browser build
- `examples/`, `tests/`

## Live editing

`update` and `render` are generic functions, so you can redefine their methods
while a game runs. The window must stay on the main thread on macOS, so start
the game from a terminal and connect your editor to a Swank or Slynk server
running in another thread.
