# A Lisp for CHIP-8: design

A small Lisp that compiles to CHIP-8 programs. It has no garbage collector:
memory is managed by ownership and borrowing, checked when the program is
compiled. This document records what has been decided, what has only been
proposed, and what is still open. Nothing here is built yet.

Each item is marked:

- **Decided**: agreed.
- **Proposed**: suggested and not objected to, but not yet confirmed.
- **Open**: not settled.

## The pipeline

**Decided.** Three steps, each a plain function in the host Lisp:

    Lisp source --macroexpand--> core forms --compile--> assembler forms --assemble--> bytes

The last step exists: `chip8:assemble` in `src/assembler.lisp`. The compiler
produces the same forms a person would write by hand, such as `(ld v0 10)`
and labels, so its output can be read, tested and assembled like any other
program.

The compiler runs in the host Common Lisp, not on the CHIP-8. Only the
compiled program has to fit in the machine.

## A small core

**Decided.** The language is a short list of core forms. Everything else is
a macro that expands into them. Only the core forms are compiled to assembly,
and only the core forms are understood by the borrow checker. A new feature
is a new macro, with no change to the compiler.

Macros run in the host Lisp when the program is compiled, so `defmacro` costs
nothing in the ROM.

**Decided.** The ten core forms:

| Form | What it is for |
| --- | --- |
| `quote` | constant data, kept in the ROM |
| `if` | the one conditional |
| `lambda` | functions and closures |
| `let` | local variables; where ownership starts and ends |
| `setq` | changing a variable |
| `tagbody` and `go` | labels and jumps, from which all loops are made |
| function call | `(f x y)` |
| `the` | saying a type where it can't be worked out |
| `move` | giving up ownership of a variable; see below |
| `asm` | assembler forms written directly, as the way out |

`move` has to be in the core, because the borrow checker sees only core forms
and no macro could turn it into something the checker already understands. It
costs nothing in the ROM: `(move x)` is the value of `x`, and tells the
checker that `x` can't be used again.

**Decided.** What the checker and the compiler must be told about a variable
is said with `declare`, as in Common Lisp. `declare` is not a form of its own
and can't be evaluated: it is part of `lambda` and of `let`, allowed only at
the start of the body.

```lisp
(lambda (parameter ...)
  (declare declaration ...)     ; optional, and only here
  body-form ...)

(lambda (ys n)
  (declare (owned ys)
           (type (unsigned-byte 8) n))
  (setf *saved* ys)
  n)

(let ((total 0))
  (declare (type (unsigned-byte 16) total))
  ...)
```

Ownership and types are not written in the parameter list. That would put
them beside the parameter, but it isn't Common Lisp's lambda list, and it
would look like a CLOS specializer and mean something else. `declare` is the
one place for all that is declared: `owned`, types, and what comes later.
`defun`, a macro, passes its `declare` on to the `lambda`.

Built from those with macros: `progn`, `cond`, `when`, `unless`, `defun`,
`let*`, `block` and `return-from`, `loop`, `dotimes`, `dolist`, `and`, `or`.
`defun` names a `lambda`. `tagbody` tags become assembler labels and `go` is
a jump.

Functions can be defined inside functions and returned as values. Both follow
from closures.

Every form is an expression with a value, `if` included.

## Types

**Decided.** Types are static: the compiler knows the type of every value,
and values carry no tags at run time. Tags would cost memory that the machine
doesn't have.

**Decided.** Types are inferred. Most code is written without them:

```lisp
(defun add1 (x) (+ x 1))        ; x is a byte, and so is the result
(cons 1 (cons 2 nil))           ; a list of bytes
```

A type is written only where it can't be worked out, such as an empty array,
with Common Lisp's own `declare` and `the`.

**Open.** A function that works on several types, such as `length`, is
compiled once for each type it is used with. That costs ROM. Whether to limit
it, and how, is not settled.

### Numbers

**Decided.** Four integer types, built into the compiler, with Common Lisp's
names:

| Type | Size | Range |
| --- | --- | --- |
| `(unsigned-byte 8)` | one byte | 0 to 255 |
| `(signed-byte 8)` | one byte | -128 to 127 |
| `(unsigned-byte 16)` | two bytes | 0 to 65535 |
| `(signed-byte 16)` | two bytes | -32768 to 32767 |

`(+ a b)` picks the right code by the types of `a` and `b`. The 16-bit code is
emitted only where a 16-bit value is used, and a routine is put in the ROM
only if the program uses it.

This goes beyond Octo, where every value is an unsigned 8-bit register and
larger or signed arithmetic is written by hand.

They are built in, not a library of structures and functions written in the
language. A library would compile to the same code with more calls, and each
call costs a push to the stack in memory.

**Proposed.** Arithmetic wraps on overflow. There are no bignums.

**Open.** How signed comparison is compiled. The machine compares unsigned
only; flipping the top bit of both sides before comparing is one way.

### Nil and truth

**Decided.** As in Common Lisp:

- `nil` is the empty list and is false. It is a pointer of zero.
- Only `nil` is false. `(if 0 ...)` takes the true branch.
- A number is tested with `(zerop x)` or `(= x 0)`.

Because types are static, the compiler knows when the test of an `if` is a
number and so always true, and can warn.

### Data

**Decided.** Two kinds of structured data:

- **Cons cells**, for lists. **Proposed:** four bytes, two 16-bit values.
- **Arrays**, of a fixed size.

**Decided.** A string is an array of bytes. It may have its own type name, so
that the compiler knows which functions draw text, but it is laid out as a
byte array.

**Decided.** Constants live in the ROM and never touch the heap:

- quoted lists and other quoted data,
- string literals,
- sprites,
- symbols, each interned at one address.

They are read-only. A string that the program changes is a copy in an
ordinary array.

**Open.** The machine's own font has only the hexadecimal digits. Drawing
text needs a font of letters in the ROM, included only when text is drawn.

**Open.** Structures with named fields.

## Memory: ownership and borrowing

**Decided.** No garbage collector and no reference counts. Every value on the
heap has one owner, and is freed when its owner goes out of scope. The rules
are checked when the program is compiled, so they cost nothing in the ROM.

### The rules

**Decided.**

1. A value has one owner. `let` is where ownership starts and ends.
2. A value can be borrowed. A borrow can't outlive the owner.
3. While a value is borrowed, its owner can't change or free it.
4. Many read-only borrows, or one borrow that can change the value, never
   both at once.

The machine has one thread, but rule 3 still matters. The danger is freeing:
borrow the third cell of a list, cut the list short another way, and the cell
is freed while something still points at it.

**Open.** How a borrow that can change a value is written.

### Borrows are silent, moves are written

**Decided.** Passing a value to a function borrows it, with nothing written.
Giving up ownership is written `(move x)` where it happens, so that every
transfer of ownership can be seen at the call.

A function that keeps an argument declares it `owned`. Calling it without
`move` is an error.

```lisp
(defun sum (ys)                  ; only reads ys: callers borrow
  (reduce #'+ ys))

(defun remember-list (ys)
  (declare (owned ys))           ; keeps ys: callers must give it up
  (setf *saved* ys))

(let ((xs (list 1 2 3)))         ; xs owns the list
  (sum xs)                       ; a borrow, with nothing written
  (sum xs)                       ; still fine
  (remember-list (move xs))      ; xs is given away
  (sum xs))                      ; ERROR: xs was moved to REMEMBER-LIST
```

A borrow that is held, and what it forbids:

```lisp
(let ((xs (list 1 2 3)))
  (let ((tail (cdr xs)))         ; tail borrows part of xs
    (draw-number (car tail))     ; fine: reading
    (setf (cdr xs) nil))         ; ERROR: xs is borrowed by TAIL
  (setf (cdr xs) nil))           ; fine: the borrow has ended
```

### Closures

**Decided.** Closures capture variables. A capture is a borrow or a move,
by the same rules as a call. There are two cases.

**A closure passed down** lives only while the call it is passed to runs. It
borrows what it captures, and its environment can be on the stack.

```lisp
(let ((bonuses (list 10 20))
      (offset 4)
      (xs (list 1 2 3)))
  (mapcar (lambda (x) (+ x offset (car bonuses)))
          xs))
```

The lambda captures two variables. `bonuses` is a list, so the lambda borrows
it. `offset` is a number, so it is copied in, and nothing is borrowed. `xs`
is not captured at all: it is an argument to `mapcar`, which borrows it as
any call does.

**A closure that is returned or stored** outlives the scope that made it. It
must own what it captures. Its environment is on the heap, and is freed when
the closure's owner lets it go.

```lisp
(defun make-scorer (bonuses)
  (declare (owned bonuses))
  (lambda (n) (+ n (car bonuses))))         ; the closure now owns BONUSES

(let* ((bs (list 10 20))
       (score (make-scorer (move bs))))     ; BS is moved into the closure
  (funcall score 5)                         ; => 15
  (car bs))                                 ; ERROR: BS was moved
```

Numbers are copied into a closure, so they never need a borrow or a move.

## The machine

**Decided.** The first target is XO-CHIP. It has 64K of memory, and its
four-byte load, `(ld i (long address))`, makes 16-bit pointers to data
practical. Plain CHIP-8 has 4K, of which the first 512 bytes are taken, and
may be too small for a runtime and a heap. Whether to target it as well is
left until there are real programs, and their sizes are known.

**Open**, all of it:

- **Registers.** Sixteen 8-bit registers, with `VF` taken by the machine for
  carry and collision. Which hold what: one proposal is that every expression
  leaves its value in `V0`, with a second register for the high byte of a
  16-bit value.
- **The stack.** The machine's own stack holds return addresses only, and
  can't be read. Arguments and local variables need a stack in memory,
  reached through `I`, with registers set aside for its pointer.
- **Where code can be.** `JP` and `CALL` take a 12-bit address on every
  platform, XO-CHIP included. Only `(ld i (long address))` reaches the whole
  64K, and that reaches data, not code. So as things stand, everything that
  is jumped to or called has to be below `#x1000`: at most 3584 bytes of
  code, with the rest of memory for data, the heap and the stack. Whether
  that is enough, or a way to run code above it is needed, is open, and it
  decides much of the rest.
- **Calling a closure.** The machine has no call to an address held in a
  register. Two ways: write a `CALL` instruction into memory and jump to it,
  or jump through a table with `JP V0, addr`, one entry for each lambda.
  Both are bound by the 12-bit limit above.
- **The heap.** A free list of cons cells, and an area for arrays and for the
  environments of closures.
- **Built-in functions** for the machine: drawing sprites, reading keys, the
  two timers, and sound.
- **A name** for the language.

## What exists

- `chip8:assemble`, which this compiler will produce forms for.
- The emulator and its debugger, to run and step through what is compiled.
