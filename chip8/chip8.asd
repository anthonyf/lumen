;;;; A CHIP-8 emulator built on lumen. It lives in lumen's repository for now,
;;;; but depends on nothing here except the "lumen" systems, so it can move.
(asdf:defsystem "chip8"
  :license "MIT"
  :description "The CHIP-8 machine, and a session that runs and debugs a
program on it. Portable, with no dependencies and nothing that draws."
  :version "0.1.0"
  :serial t
  :pathname "src/"
  :components ((:file "machine")
               (:file "assembler")
               (:file "session"))
  :in-order-to ((asdf:test-op (asdf:test-op "chip8/tests")
                              (asdf:test-op "chip8/lisp/tests"))))

(asdf:defsystem "chip8/lisp"
  :license "MIT"
  :description "XO-Lisp: a small Lisp that compiles to XO-CHIP programs
through the assembler. The design is in docs/lisp-design.md."
  :depends-on ("chip8")
  :serial t
  :pathname "src/lisp/"
  :components ((:file "package")
               (:file "refusals")
               (:file "types")
               (:file "tree")
               (:file "convert")
               (:file "macros")
               (:file "analyze")
               (:file "codegen")
               (:file "heap")
               (:file "ownership")
               (:file "asm")
               (:file "data")
               (:file "closures")
               (:file "compile")
               (:file "library")
               (:file "editor")
               (:file "text"))
  :in-order-to ((asdf:test-op (asdf:test-op "chip8/lisp/tests"))))

(asdf:defsystem "chip8/lisp/tests"
  :license "MIT"
  :description "Compiles XO-Lisp programs, runs them on the machine without
a window, and checks what they leave."
  :depends-on ("chip8/lisp")
  :pathname "tests/lisp/"
  :serial t
  :components ((:file "harness")
               (:file "language")
               (:file "globals")
               (:file "lists")
               (:file "ownership")
               (:file "data")
               (:file "machine")
               (:file "malformed")
               (:file "damage")
               (:file "functions")
               (:file "closures")
               (:file "programs")
               (:file "text")
               (:file "catalog")
               (:static-file "roms.sexp"))
  :perform (asdf:test-op (o c) (uiop:symbol-call :xo-lisp/tests :run-tests)))

(asdf:defsystem "chip8/lisp/fuzz"
  :license "MIT"
  :description "Makes XO-Lisp programs at random, by number, and checks
that those the compiler takes give what they give as Common Lisp, and leak
nothing. Slow: run when wanted, not with the tests."
  :depends-on ("chip8/lisp/tests")
  :pathname "tests/lisp/"
  :components ((:file "fuzz"))
  :perform (asdf:test-op (o c)
             (unless (uiop:symbol-call :xo-lisp/fuzz :fuzz)
               (error "Programs made at random failed."))))

(asdf:defsystem "chip8/game"
  :license "MIT"
  :description "A session drawn and played with lumen: screen, keypad, debugger, beeps."
  :depends-on ("chip8" "lumen")
  :pathname "src/"
  :components ((:file "game")))

(asdf:defsystem "chip8/desktop"
  :license "MIT"
  :description "The emulator in a desktop window."
  :depends-on ("chip8/game" "lumen/gl")
  :pathname "src/"
  :components ((:file "desktop")))

(asdf:defsystem "chip8/web"
  :license "MIT"
  :description "The emulator in a browser page. Build with chip8/build-web.sh."
  :depends-on ("chip8/game" "lumen/web")
  :pathname "src/"
  :components ((:file "web")))

(asdf:defsystem "chip8/web-editor"
  :license "MIT"
  :description "The emulator in a browser page that compiles XO-Lisp too.
Build with chip8/build-web.sh."
  :depends-on ("chip8/web" "chip8/lisp")
  :pathname "src/"
  :components ((:file "web-editor")))

(asdf:defsystem "chip8/tests"
  :license "MIT"
  :description "Runs the test ROMs without a window and checks the screen."
  :depends-on ("chip8/game")
  :pathname "tests/"
  :components ((:file "tests"))
  :perform (asdf:test-op (o c) (uiop:symbol-call :chip8/tests :run-tests)))
