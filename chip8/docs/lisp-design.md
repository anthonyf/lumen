# XO-Lisp: design

XO-Lisp is a small Lisp that compiles to programs for XO-CHIP, the largest
of the CHIP-8 family of machines. It has no garbage collector:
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

**Decided.** There is no bytecode, and no interpreter in the ROM. A program
is compiled all the way to the machine's own instructions.

## A small core

**Decided.** The language is a short list of core forms. Everything else is
a macro that expands into them. Only the core forms are compiled to assembly,
and only the core forms are understood by the borrow checker. A new feature
is a new macro, with no change to the compiler.

Macros run in the host Lisp when the program is compiled, so `defmacro` costs
nothing in the ROM.

**Decided.** The eleven core forms:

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
| `tail` | a call that must be a tail call; see "Tail calls" |
| `asm` | assembler forms written directly, as the way out |

`move` has to be in the core, because the borrow checker sees only core forms
and no macro could turn it into something the checker already understands. It
costs nothing in the ROM: `(move x)` is the value of `x`, and tells the
checker that `x` can't be used again.

`tail` is in the core for the same reason. It is not part of `lambda`,
because it marks one call and not a function. With `the`, these are the three
forms that produce no code of their own and only tell the compiler something.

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

### An `if` whose test is known

**Decided.** When the compiler can work the test of an `if` out to a
constant, it compiles the branch that is taken and nothing of the other.
No test is made as the program runs, and the branch not taken has no bytes
in the ROM. This is promised, as tail calls are, because inline functions
lean on it: `draw` chooses its instructions with an `if` on the kind of
sprite, and only the chosen ones are compiled.

There is no separate form for an `if` that must be settled when the program
is compiled. The ordinary `if` does it.

**Decided.** Macros don't see types. A macro runs before the types are
worked out, and is given the forms it was written with and nothing else. So
whatever depends on a type is an inline function and not a macro: it keeps
what a call means, with each argument worked out once and borrowed or moved
as in a call, and it can be passed as a value.

### Parameters

**Decided.** A function called by name can have `&optional` and `&key`
parameters, as in Common Lisp. Both are settled where the call is compiled
and cost nothing as the program runs.

```lisp
(defun draw-score (score &optional (x 0) (y 0)) ...)
(draw-score n)              ; compiled as (draw-score n 0 0)

(defun spawn (kind &key (x 0) (y 0) (speed 1)) ...)
(spawn bat :speed 3 :y 20)  ; compiled as (spawn bat 0 20 3)
```

- **`&optional`**: where an argument is left out, the compiler puts in the
  value the parameter names for that case.
- **`&key`**: the compiler matches each name to its parameter, puts the
  arguments in order, and fills in those left out. Nothing of the names is
  left in the ROM.

In the compiled program every function takes a fixed number of arguments,
all of them given.

**Decided.** A function held as a value takes plain arguments only, by
position, each one given. A call through a value knows the type of the
function it reaches and not which function, so there is nothing to look
names or left-out arguments up in.

**Decided.** There is no `&rest` in a function. Gathering arguments into a
list would make the list on the heap at each call and free it after.

A macro can take `&rest`, because a macro runs when the program is compiled
and is given the call as it was written. So what takes any number of
arguments is a macro that becomes calls with a fixed number, and nothing is
gathered as the program runs:

```lisp
(+ a b c)       ; becomes (+ (+ a b) c)
(list 1 2 3)    ; becomes (cons 1 (cons 2 (cons 3 nil)))
```

Two things follow. The arguments have to be written out in the call: a list
made as the program runs can't be handed over as arguments. And a macro is
not a value, so `+` of any number can't be passed to a function; a function
of two arguments is passed in its place.

**Decided.** There is no `apply`. `funcall` is there, as a call through a
value. What `apply` is mostly used for is done another way: a list is added
up with `reduce`, and a function that passes its arguments on to another is
a macro. `apply` to a list whose length the compiler can see could be added
later if it is wanted.

**Decided.** The value of a function that has `&optional` or `&key`
parameters can't be taken as it is. It is wrapped in a `lambda` that says
which arguments it passes:

```lisp
(mapcar (lambda (n) (draw-score n 8)) scores)
```

**Decided.** A parameter that names no value for when it is left out gets
`nil`, as in Common Lisp. `nil` is nought, so for a parameter that is a
number, an argument left out looks the same as 0.

**Decided.** A function can't tell whether an argument was left out or
given: there is no third part to a parameter, as Common Lisp's
`supplied-p` is. Where it matters, the parameter names a value that no
caller would give.

### Inline functions

**Decided.** Any function can be declared inline, one written in a program
as much as one that comes with the language. A call to an inline function
is replaced by the function's body, with the arguments in place of the
parameters, so there is no call, no slot, and nothing passed.

It needs no core form: a call to `(lambda (x) body)` with an argument is a
`let`, and the compiler makes that change before anything is compiled.

- **It changes nothing in what a program means.** An argument is still worked
  out once, and borrowed or moved as it would be in a call.
- **It costs room where a function is called from many places**, since the
  body is repeated at each, and saves room where the body is shorter than a
  call. That is why it is asked for and not done everywhere.
- **A recursive function** can't be wholly inline, and a function whose value
  is taken is still compiled once as a function, for the calls through the
  value.

**Decided.** It is written as in Common Lisp, before the function:

```lisp
(declaim (inline half))
(defun half (n) (ash n -1))
```

**Considered and set aside.** A defining form of its own, such as
`definline`, which every other definer would then need a twin of. A
declaration inside the function, which in Common Lisp means something else:
that calls made in the body are to be inline. And a form around one call, as
`tail` is, to make that call alone inline, which could be added later
beside `declaim` if the room a program takes calls for it.

**Decided.** The compiler may make a function inline unasked where that can
only save room, as for a function called from one place.

**Decided.** The functions for the machine, to draw, to read a key, to set a
timer and to play a sound, are not built into the compiler. They are inline
functions written in the language with `asm`, each an instruction or two, in
a library that comes with it. A call to one compiles to those instructions
and no more.

**Decided.** In `asm`, the name of a variable is written where a register
goes, and the compiler puts in the register that holds it, loading the
variable into one first if it lives in memory:

```lisp
(declaim (inline draw-at))
(defun draw-at (x y)
  (asm (drw x y 5)))
```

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

**Decided.** Arithmetic wraps within its type on overflow. There are no
bignums: anything larger than 16 bits can be a library, if it is ever needed.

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

**Decided.** Two kinds of structured data: cons cells and arrays.

#### Cons cells

**Decided.** A cons cell is four bytes: two slots of 16 bits, the car and the
cdr. A slot holds one of:

- an integer of 8 or 16 bits,
- a pointer, to something on the heap or to a constant in the ROM,
- `nil`, which is a pointer of zero.

Nothing else goes in a cons. Anything larger, such as a structure, is on the
heap, and the slot holds a pointer to it. A pointer is 16 bits, so it reaches
all of memory and fills the slot exactly.

There are no spare bits for a tag, and none are needed: the compiler knows
the type of each slot. It also knows whether a pointer is to the heap or to
the ROM, so a constant in the ROM is never freed.

An integer of 8 bits takes a slot of 16, so a list of bytes wastes a byte in
each cell. For a short list that doesn't matter. Bytes in bulk, such as the
rows of a sprite, belong in an array.

A list of structures holds a pointer to each in its cars. The list owns them,
and they are freed with it.

#### Arrays

**Decided.** An array has a fixed size, known when the program is compiled,
and one type of element, which is declared or inferred. `(make-array 16)` can
be written, and `(make-array n)`, with `n` worked out as the program runs,
can't. The heap depends on this: see "The heap". Its elements are laid out one after another in a single
piece of memory, with no pointers between them. The elements can be integers,
or structures, which are then stored in the array itself and not pointed to.

#### Structures

**Decided.** A structure is defined with `defstruct`, as in Common Lisp. Each
field has a name, the value it starts with, and its type, written the way
Common Lisp writes them. The type has to be given:

```lisp
(defstruct player
  (x 0 :type (unsigned-byte 8))
  (y 0 :type (unsigned-byte 8))
  (score 0 :type (unsigned-byte 16))
  (items nil :type list))
```

`defstruct` is a macro, and makes:

- **a type**, `player`;
- **a constructor**, `make-player`, which takes each field by name and uses
  the starting value for any left out. The names are settled where the call
  is compiled, as for any `&key`:

  ```lisp
  (make-player :x 10 :score 500)
  ```

- **a function to read each field**, `player-x`, `player-y` and so on, which
  `setf` can set through:

  ```lisp
  (player-x p)
  (setf (player-x p) 20)
  (incf (player-score p) 10)
  ```

**Decided.** The fields are laid out one after another in the order they
are written, with no gaps: a byte for a number of 8 bits, two for a number
of 16 bits or a pointer. `player` above is six bytes. The size is known
when the program is compiled, as the heap needs.

On its own a structure lives on the heap, and a cons holds a pointer to it.
In an array, structures are stored in place.

**Decided.**

- Reading and setting a field are inline, and compile to a load or a store
  at a fixed distance from the start of the structure.
- A structure owns what its fields point to, and that is freed with it.
- Setting a field needs the structure to be owned, or borrowed as `mutable`.
  Borrowing what a field points to borrows the whole structure, as with an
  element of an array.
- Every field says its type. It is not worked out from the starting value
  or from how the field is used. So the size of a structure and the place of
  each field are settled from the `defstruct` alone, before any function is
  looked at; types are worked out within one function at a time; and a
  mistake is reported where it is made.

**Decided.** There is no `:include`, to build one structure on another, for
now. It would need one type to count as another, which nothing else in the
language does. And there is no `player-p`: the type of every value is known
when the program is compiled, so there is nothing to ask.

**Decided.** There is no `copy-player` for now either. A copy of a structure
whose fields own something would give what they own two owners, so it would
have to copy those as well, or be kept to structures that own nothing.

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

#### Fonts and text

The machine's own font has only the sixteen hexadecimal digits, in two
sizes. Any other letter is a sprite that the program brings.

**Decided.** A font is defined with `deffont`: a map from characters to
sprites. It is not tied to ASCII or to any other numbering.

```lisp
(defsprite letter-a
  ".##....."
  "#..#...."
  "####...."
  "#..#...."
  "#..#....")

(deffont small (:advance 5)
  (#\A letter-a)
  (#\B letter-b)
  (#\Space blank))

(draw-string small "ABBA" 10 4)
```

- **The compiler numbers the characters itself**, from nought, in one
  numbering for the whole program, so that a string can be drawn in any of
  the program's fonts.
- **A string written in the program** is turned into those numbers when the
  program is compiled, and is kept in the ROM as bytes of them.
- **A font, as the program runs, is a table from those numbers to sprites.**
  It holds only the characters the program gave it, so no room goes on
  letters that are never drawn.
- **`draw-string`** takes a font, a string and a position, and draws the
  sprite for each byte of the string, moving across after each.
- **How far across** is given once for the font, as `:advance`, and is the
  same for every character of it.
- **A character that a font has no sprite for** is refused when the program
  is compiled, wherever the string and the font are both known then. Where
  they aren't, nothing is drawn for it and the place is left empty.
- **The sprites of one font are all of one kind**, as for any array of
  sprites.
- **The digits are numbered 0 to 9**, so that a digit worked out as the
  program runs, as `store-decimal` gives, is already its character.

XO-Lisp comes with no font of letters. Each program defines the one it
wants.

How a font is laid out in the ROM is the compiler's business and no part of
the language: a program can't tell. There are two ways, and the compiler can
take whichever is smaller for each font. One is a table of the addresses of
the sprites, two bytes for a character, which lets fonts share a sprite. The
other is the sprites themselves laid end to end in the order of their
numbers, with no table, where a character is found by multiplying.

#### Sprites

**Decided.** A sprite is defined with `defsprite`: a name, and the rows of
the sprite drawn as strings.

```lisp
(defsprite ball
  "..####.."
  ".######."
  "########"
  "########"
  ".######."
  "..####..")
```

`defsprite` is a macro, and does its work when the program is compiled. Each
row becomes a byte, and the bytes go in the ROM as a constant. A sprite takes
no time to make as the program runs and never touches the heap. Its name
stands for the address of its bytes, ready to be drawn.

**Decided.** All the kinds of sprite the machine has can be defined, and the
compiler tells which from the drawing:

| Drawing | Sprite |
| --- | --- |
| rows of 8, from 1 to 15 of them | the ordinary kind |
| 16 rows of 16 | the large kind |
| anything else | refused when the program is compiled |

**Decided.** A sprite is in one colour or in several, by the characters it is
drawn with:

| Character | Pixel |
| --- | --- |
| `.` | dark |
| `#` | lit, in a sprite of one colour |
| `1` | lit in the first plane |
| `2` | lit in the second plane |
| `3` | lit in both |

```lisp
(defsprite flag
  "11111111"
  "11333311"
  "22333322"
  "22222222")
```

A sprite drawn with `1`, `2` and `3` has two planes. Its bytes are laid out
as the machine reads them: all the rows of the first plane, then all the rows
of the second.

**Decided.** The kind of a sprite is part of its type: how many rows it has,
whether it is large, and whether it has one plane or two. `defsprite` works
the kind out from the drawing, and the compiler carries it with the type
wherever the sprite goes: a name, a variable, an argument, an array.

`draw` reads the kind from the type of the sprite it is given, and becomes
the instructions for that kind: the number of rows, a large draw or not, and
the planes. Nothing about the kind is passed or looked up as the program
runs.

**Decided.** The kind is known only to the compiler. As the program runs a
sprite is the address of its bytes and nothing more, and once `draw` has
become its instructions nothing of the kind is left in the program.

**Decided.** Every sprite type names one exact kind. There is no type that
means a sprite of any kind, so a parameter that takes a sprite takes one
kind, found by the ordinary working out of types, and giving it another is
an ordinary mismatch of types.

**Decided.** Three functions read the kind from the type of a sprite, and
the compiler works each out to a constant when the program is compiled:

| Function | Gives |
| --- | --- |
| `(sprite-rows sprite)` | how many rows it has |
| `(sprite-large-p sprite)` | whether it is the large kind |
| `(sprite-planes sprite)` | 1 or 2 |

They are what lets `draw` be an ordinary inline function and not something
built into the compiler, and they let a program have functions of its own
like it:

```lisp
(declaim (inline draw))
(defun draw (sprite x y)
  (the boolean
       (if (sprite-large-p sprite)
           (asm (ld i sprite)
                (drw x y 0)                      ; 0 rows means 16 by 16
                (ld v0 vf))
           (asm (ld i sprite)
                (drw x y (sprite-rows sprite))
                (ld v0 vf)))))
```

For `(draw ball 10 20)`, with `ball` of six rows, `(sprite-large-p ball)` is
false and `(sprite-rows ball)` is 6, both known when the program is
compiled. The `if` has a test that is a constant, so only one branch is
compiled, as "An `if` whose test is known" promises, and what is left is
three instructions:

```lisp
(ld i (long ball))
(drw v2 v3 6)
(ld v0 vf)
```

with whatever registers hold the position in place of `v2` and `v3`. The
planes are chosen the same way, from `sprite-planes`.

**Decided.** A sprite type is written as Common Lisp writes a type with
parts, such as `(unsigned-byte 8)`: the name, then what it is made of in
order, with the last left off when it is the usual one.

| Type | Sprite |
| --- | --- |
| `(sprite 6)` | six rows, one plane |
| `(sprite 6 2)` | six rows, two planes |
| `(sprite 16)` | the large kind, 16 by 16, one plane |
| `(sprite 16 2)` | the large kind, two planes |

The first part is the number of rows, from 1 to 16. An ordinary sprite has
15 at most, so 16 can only be the large kind and no other word is needed for
it. The second part is the number of planes, 1 if left off.

A type can be given a name with `deftype`, as in Common Lisp:

```lisp
(deftype ball-sprite () '(sprite 6))
```

A sprite type seldom has to be written at all. `defsprite` gives each sprite
its type, and the types of variables and parameters are worked out from
there.

**Decided.** The sprites that one variable or one array can hold are all of
one kind, and a program that mixes kinds in one is refused. The number of
rows is held in the draw instruction itself, so it can't come from a value
worked out as the program runs. The frames of an animation that differ in
height are made the same by adding dark rows.

#### Sounds

**Decided.** A sound is defined with `defsound`, as a sprite is with
`defsprite`: a macro that does its work when the program is compiled and
puts bytes in the ROM.

The machine plays a pattern of 128 samples of one bit each, sixteen bytes,
over and over at a pitch. A sound is drawn as its samples, `#` for high and
`.` for low, in strings that come to 128 in all, with its pitch:

```lisp
(defsound buzz (:pitch 64)
  "########........########........"
  "########........########........"
  "####....####....####....####...."
  "####....####....####....####....")
```

The pitch is part of the sound's type, as a sprite's kind is, so the function
that plays a sound sets it.

**Decided.** `defsound` can make the common waves itself, such as a square
wave or noise, from a name in place of the drawing.

**Open.**

- Rows narrower than 8.
- Making a sprite from a picture in a file, when the program is compiled.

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

**Decided.** Borrowing one element of an array borrows the whole array, so
the array can't be freed while the element is in use.

**Decided.** A borrow that can change a value is declared by the function
that takes it, with `mutable`, beside `owned` in `declare`. The call is
written like any other.

```lisp
(defun bump-all (xs)
  (declare (mutable xs))           ; may change what XS points to
  ...)

(let ((scores (list 1 2 3)))
  (bump-all scores)                ; a plain call; SCORES may change
  (sum scores))
```

A parameter with no declaration is borrowed to be read, and a function that
tries to change one is refused. A call that passes a value to a `mutable`
parameter is refused while anything else has the value borrowed.

Nothing is written at the call, as it is for `move`. After a `move` the
variable is dead, and whoever reads on has to know it. After a borrow that
changes the value, the variable is alive and can be used as before. That a
function changes its argument is said in its name, as Lisp does with
`nreverse` and `incf`.

**Considered and set aside.** A mark at the call as well, `(mut scores)`. It
would be a twelfth core form, written at many more calls than `move` is, and
the compiler finds the same mistakes without it.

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

**Decided.** The language is called XO-Lisp, after the machine it is for.

**Decided.** The target is XO-CHIP. It has 64K of memory, and its four-byte
load, `(ld i (long address))`, makes 16-bit pointers to data practical.

The design has come to lean on XO-CHIP in several places, which is why the
language carries its name:

- code kept above `#x1000` and copied down to run, which needs the memory
  above `#x1000` to keep it in;
- pointers of 16 bits, and a heap and a stack with room to grow;
- large sprites, sprites of two planes, sounds made from samples, scrolling,
  the larger screen, and the flags that outlast the program.

Most of the language itself would compile for plain CHIP-8: the types,
ownership and borrowing, closures and tail calls ask nothing of the machine
that it lacks. What would be lost is room. Plain CHIP-8 has 4K, of which
the first 512 bytes are taken, so the code, the constants, the heap and the
stack would share about 3.5K, and only a small program would fit. The
machine functions would be fewer as well.

**Open.** Whether to compile for plain CHIP-8 as well, as a smaller
language. It is left until there are real programs, and their sizes are
known.

## Where code runs

`JP` and `CALL` take a 12-bit address on every platform, XO-CHIP included,
and both are absolute. Only `(ld i (long address))` reaches the whole 64K,
and that reaches data, not code. So nothing above `#x0FFF` can be jumped to
or called.

That is a limit on where a jump or a call can aim, not on where the machine
can run. Its program counter is of 16 bits: it will run on past `#x0FFF` if
the code before leads there, and `RET` will go back to an address above it.
But a function has to be called, and a loop or an `if` has to jump, so this
design keeps all the code that runs below `#x1000`: 3584 bytes, about a
twentieth of memory. Everything above is for data, and for code that is kept
there until it is copied down.

**Decided.** Code can be kept above `#x1000` and copied down to be run. The
compiler arranges all of it, and a program is written with no thought for
it. The work is done in the compiler, on the host, to save room in the ROM.

**Decided.** How it is arranged:

- **Every function has one address** below `#x1000`, chosen by the compiler,
  and always runs there. Jumps are absolute, so a function that could be put
  anywhere would have to be patched each time it was loaded. With one address
  nothing is patched: the bytes kept in high memory are the bytes that run.
- **Functions that are never active together can have the same address**, or
  ones that overlap. A function is active while it is on the stack of calls,
  so two functions can be active together only if one can come to call the
  other, directly or through others. The compiler has the whole program and
  works this out from which function calls which. It is the allocation of
  registers, done for code.
- **A call makes sure of the function first.** If its bytes are in place the
  call goes straight on. If not, they are copied down from high memory, over
  whatever was there, and then called.
- **Some code is always in place**: the code that does the copying, and
  whatever the compiler finds no room to share.

A function that is called through a value, such as a closure, could be any
function of that type whose value is taken somewhere. The compiler takes all
of them to be possibly active at such a call, which is always safe and
shares less. It can narrow them by following which lambdas reach which calls,
and may, since that costs nothing in the ROM.

A closure that is kept does not keep its code in place. Its code is copied
down when it is called, as any function's is, so a closure can outlive the
time its code is loaded.

Nothing here fails when the program runs. A program whose code can't be
fitted is refused when it is compiled. What a program can meet as it runs is
the time a copy takes, and nothing worse.

### Knowing that a function is in place

**Decided.** Each function that shares its address has a slot: two bytes in
low memory, always in place, that hold a `JP`. Every call to the function is
a `CALL` to its slot.

- **When the function is in place**, its slot jumps to it. A jump pushes
  nothing, so the function returns to whoever called the slot.
- **When it isn't**, its slot jumps to the code that copies it down. That
  code copies the function, rewrites the slots, and jumps to the function,
  which returns to the caller as before.
- **Copying a function down** rewrites its own slot to jump to it, and the
  slot of every function it lies over, wholly or in part, to jump to the
  copying code again. The compiler knows which those are, so the list is
  fixed when the program is compiled and nothing is searched for as it runs.
- **A function that is always in place** has no slot, and is called with a
  plain `CALL` to itself.

The slot is needed because the start of a function can't be looked at to
tell whether it is there. If `b` is copied over the back half of `a`, the
first bytes of `a` are as they were and the rest is gone.

A call is two bytes, the same as a call to a function that is always in
place, and uses no register and not `I`. What it costs is one more jump at
each call, and two bytes for each function. The work is done when a function
is copied, which is seldom.

**Considered and set aside.** A flag in place of the slot: one byte for each
function, read at each call. It takes about eight bytes at every call, and a
register and `I` to read it.

### Calling a function held as a value

The machine has no call to an address held in a register: `CALL` takes a
fixed address. It does have `JP V0, addr`, which jumps to a fixed address
plus `V0`.

**Decided.** Every function whose value is taken, a lambda or a named
function passed as an argument, has an entry in one table in low memory.
An entry is two bytes that hold a `JP`, as a slot is: for a function that
shares its address the entry is its slot, and for one that is always in
place it jumps straight to the function.

- **A function value** holds the offset of its entry in the table, in one
  byte. A closure holds that byte and then what it captured.
- **To call one**, the offset is put in `V0`, a pointer to what the closure
  captured is passed as an argument that isn't written, and a `CALL` is made
  to two bytes shared by all such calls, which hold `JP V0, table`. The entry
  jumps to the function or to the code that copies it down, as for any call,
  and the function returns to the caller.

A function called by name is not in the table, and its slot can be anywhere
in low memory.

An offset of one byte reaches 128 entries, so a table holds 128 functions.
That is how many can have their value taken, not how many can be loaded at
once.

**Decided.** There is a table for each type of function, with its own two
bytes to call through. Types are static, so a call through a value knows the
type of the function it calls, and with it which table: the offset alone
never has to say. A function value of one type can't reach a call made for
another. The limit is then 128 functions of any one type whose value is
taken, and a program with more of one type is refused when it is compiled.

`V0` is taken at the moment of such a call, so it can't carry an argument to
a function called through a value. See "Arguments and results".

### The registers during a copy

**Decided.** Memory is moved through the registers, sixteen bytes at a time,
and a copy can come at any call, when the registers hold the caller's values
and the arguments. So the code that copies a function saves all sixteen
registers to a fixed place in memory first, and puts them back when it is
done. That is paid only when a function is copied. A call to a function that
is in place pays nothing, and no register is kept back from the program.

`I` can't be saved, because the machine has no instruction that reads it.
The compiler takes `I` to be lost across any call that might copy a function
down, and sets it again before it is next used.

**Decided.** Hints are optional, and change when code is copied, never what
a program means. A program without them is correct, and may pause to copy at
a bad moment. Three are foreseen:

- keep a function always in place, for one that runs every frame;
- copy a group of functions together, in one go;
- copy at a point the program chooses, such as the start of a level, so that
  nothing is copied in the middle of play.

They can be left out of the first compiler and added when a real program
shows the need.

**Decided.** How they are written:

```lisp
;; Keep a function always in place: for code that runs every frame.
(declaim (resident draw-score))

;; Copy these down together, in one go, whenever one of them is needed.
(declaim (together move-player play-level check-hits))

;; Copy now, at a moment the program chooses.
(defun start-level (n)
  (preload play-level)        ; brings in PLAY-LEVEL, and its group
  (play-level n))
```

- **`resident` and `together` are declarations**, written with `declaim` as
  `inline` is. They say something about functions and produce no code where
  they are written.
- **`preload` is a form that is called**, because it happens at a moment. It
  compiles to a call into the copying code for that function, and does
  nothing if the function is in place already.

None of them is a core form. A hint that can't be kept, such as a group too
big to fit, is refused when the program is compiled, and the compiler says
why.

**Decided.** The hints copy code down, so they count when addresses are
shared. Nothing may be copied over code that something is still to return
to, however the copying was asked for:

- **`(preload f)` counts as a call to `f`** where it is written. The function
  that preloads is still running, so `f` is not given an address that lies
  over it, or over anything waiting on it.
- **A call or a preload of one function of a `together` group counts as one
  of every function in the group**, since all of them are copied down. None
  of them is given an address that lies over anything that can be active
  when any of them is called or preloaded.

A group that can't be placed under these rules is refused, as above.

**Considered and set aside.** Overlays that the program declares: code
wrapped in a form that names its overlay, with one overlay loaded at a time.
That is simpler to compile, but it makes the program plan its own split and
keep overlays from calling each other. Allocation by the compiler does the
same work unasked, and a hint to group functions gives back the control.

**Open.**

- How the copying code is told what to copy, and from where to where, in the
  fewest bytes for each function.
- How much is always in place, and so how much room is left to share.
- Whether the first 512 bytes, below where a program starts, can hold code.

## Registers and variables

What the machine gives:

- Sixteen registers of 8 bits. `VF` is written by arithmetic, comparison and
  drawing, so it can't hold a value.
- Memory is read and written through the low registers: the plain load and
  store move `V0` up to some `Vx`. XO-CHIP adds a form for any run of
  registers.
- `I` can be set only to a constant, and have one register added to it.
  There is no instruction that sets `I` from registers. To follow a pointer
  held in registers, as every `car` and `cdr` does, its two bytes are written
  into a long load and the load is run: one routine, always in place, of
  about five instructions.
- The machine's own stack holds return addresses only and can't be read.

The last two make a stack in memory dear: a variable at the stack pointer
plus an offset needs arithmetic on `I` each time it is read. So variables are
kept off the stack wherever they can be.

**Decided.** Where a variable lives, in order of choice:

1. **In a register.** The compiler gives out registers over the whole
   program, as it gives out addresses for code. A function and the functions
   it calls get different registers, so nothing is saved around a call.
   Functions that are never active together can use the same ones. A
   function that calls nothing, and the short chains of calls that lead to
   one, can run without touching memory.
2. **At a fixed address in memory**, when the registers run out. The values
   used least go there first. Reading one is two instructions, with a
   constant address and no arithmetic. Functions that are never active
   together can share this memory as well.
3. **On a stack**, for recursive functions only. Each time one is entered
   anew, the values of the one before have to be put somewhere.

**Decided.** A function is recursive if it can be entered again while it is
still waiting for a call of its own to return. That is: it makes a call that
is not a tail call, and a path of calls leads from there back to it, however
long. `a` calls `b`, `b` calls `c`, `c` calls `a`. The compiler finds every
such function from which function calls which. A call through a value is
taken to reach any function of that type whose value is taken, so some
functions will be marked recursive that aren't, and none will be missed.

### Tail calls

**Decided.** A tail call takes no room, and that is promised, not left to
the compiler's choice. A function that calls itself as its last act can go
round for ever.

A call is a tail call when it is the last thing its function does, so that
its value is the function's value: the last form of a body, or of either
branch of an `if` that is itself last.

- **It is compiled as a jump.** A call by name is a `JP` to the function or
  its slot in place of a `CALL`, and a call through a value is `JP V0, table`
  itself. Nothing is pushed, and the function that is reached returns to
  whoever called the first.
- **A function that only calls itself in tail calls is not recursive.** Once
  it has made a tail call it is done, and what was in its registers and its
  memory is no longer needed, so the next time round can use them again. It
  needs no stack.
- **Its code is no longer needed either**, so the function it jumps to can be
  copied down over it.

A loop of calls counts as recursion unless the function is done each time it
is left. If `g` calls `f` and waits, and `f` makes a tail call to `g`, then
`g` is entered while it is still waiting: `g` is recursive, and `f` is not.

**Decided.** Freeing comes into it. A function frees what it owns when it is
done, and a call that has freeing after it is not the last thing the function
does.

```lisp
(defun total ()
  (let ((xs (list 1 2 3)))
    (sum xs)))               ; not a tail call: XS is freed after SUM returns

(defun total ()
  (let ((xs (list 1 2 3)))
    (sum-and-free (move xs))))   ; a tail call: nothing of TOTAL's is left
```

So a call is a tail call only if nothing the function owns is still alive
when it is made: all of it freed already, or moved into the call.

**Decided.** `(tail call)` says that a call must be a tail call. It is
written around the call, and is a core form.

```lisp
(defun count-down (n)
  (if (zerop n)
      0
      (tail (count-down (- n 1)))))
```

- **It is never needed.** Every call that is a tail call is compiled as a
  jump, marked or not.
- **It only checks.** If the call inside it is not a tail call, the program
  is refused, and the compiler says why: which value is still owned and
  would be freed after the call. Without it, a call that stops being a tail
  call after a change goes unnoticed until the stack fills.
- **It costs nothing** in the ROM.

A number is never owned, so passing one needs no `move`, and the call above
is a tail call as it stands. A list that the function owns has to be moved
into the call:

```lisp
(tail (walk (move rest)))
```

There is no declaration on a function that all its calls to itself must be
tail calls. The mark goes on the call.

**Open.**

- The arguments of a tail call to the same function are worked out from the
  variables they are about to replace, so the order in which they are put in
  place matters.

**Decided.** What the registers are for:

- **`V0` and `V1` are the working pair.** Memory moves through them and a
  result comes back in them. A value of 16 bits has its high byte in `V0` and
  its low byte in `V1`, the order it has in memory.
- **`VF`** never holds a value.
- **`V2` to `VE`** are given out to variables. A value that lives long goes
  in a high register, clear of the low ones that memory moves through.
- **`I`** is never taken to hold what it held before a call.

### Arguments and results

**Decided.**

- **A function called only by name** takes each argument where its parameter
  lives. The compiler has already chosen that place, so the caller works the
  argument out straight into it where that is safe, and most often nothing
  is moved. It is not safe where working out a later argument could write
  the same place: in `(f 1 (f 2 3))` the inner call puts 2 where the outer
  call's 1 would be. An argument at that risk is kept somewhere else until
  all the arguments are worked out, and put in its place last.
- **A function whose value is taken** takes its arguments in registers that
  are the same for all such functions, because a call through a value can't
  know which function it will reach. They begin at `V2`: `V0` holds the
  offset for the jump, and `V0` and `V1` are the working pair. The pointer
  to what a closure captured comes first, as an argument that isn't written,
  and the written arguments follow. Such a function is called the same way
  by name. It can leave its parameters where they came, unless it still
  needs them after a call that uses those registers: a call through a value,
  or a call by name to any function whose value is taken.
- **Arguments that don't fit in registers**, to a function called only by
  name, go to the fixed memory of that function, or onto the stack if it is
  recursive. A function whose value is taken can't have them: a call through
  a value doesn't know which function it reaches, so it can't know that
  function's memory. Such a function takes what fits in `V2` to `VE`,
  thirteen bytes with the pointer to what was captured, and one that needs
  more is refused when the program is compiled.
- **For a tail call** the arguments are put in the places of the function
  that is jumped to, before the jump.
- **A result** comes back in `V0`, or in `V0` and `V1` if it is of 16 bits.
  Every value is a number or a pointer, so every result fits.

### The stack

**Decided.** Only recursive functions use it.

- A recursive call pushes the values of the caller that are still needed,
  and pops them on return, through two routines that are always in place. A
  call spends only a few bytes on them.
- The stack pointer is kept in memory, as the address in the long load
  inside those routines. To push is to run that load, which points `I` at
  the top of the stack, store the registers there, and rewrite the address
  to move the pointer down. It takes no register, and is a full 16 bits.
- The stack is at the top of memory and grows down, towards the heap.

### Return addresses

The machine keeps the addresses to return to on a stack of its own, which a
program can't read and which is short: sixteen in the emulator here. The
seventeenth call inside another is a fault. Saving values on the stack in
memory does nothing for that, so recursion a few calls deep would fail with
memory to spare.

**Decided.** Which functions keep their return addresses in memory goes by
loops of calls, taken whole. A loop here is a set of functions each of which
can come to call every other, by calls of any kind, tail calls included.

- **A loop with a call in it that isn't a tail call** can go round while
  something waits, so it can nest without end. Every function in such a loop
  keeps its return address in memory, the ones that are not themselves
  recursive included. In the loop above where `g` calls `f` and waits, and
  `f` makes a tail call to `g`, both do, though only `g` has values to save.
- **A loop of tail calls alone** nests nothing. It is jumps, and its
  functions use the machine's stack like any other.
- **All the functions of one type whose value is taken go together.** A
  call through a value can reach any of them, so they have to be called and
  to return the same way. If one keeps its return address in memory, all do.

One rule can bring in a function that another rule then has to follow: a
function made to keep its address in memory by its type may be in a loop of
tail calls with others, which must then do the same, and those may be of a
type that brings in more. The compiler goes on applying the rules until
nothing changes. What is left is sets of functions, each all of one kind,
where no function of one set is in a loop with, or of a type with, a
function of another.

**Decided.** How a function that keeps its return address in memory is
called and returns:

- **To call it**, the address to come back to, which is known when the
  program is compiled, is pushed on the stack in memory, and the call is a
  jump. That is so for every call to it, from inside its loop or from
  outside, by name or through a value.
- **To return**, it pops that address and jumps to it, through two bytes in
  low memory that are rewritten as a `JP`.
- **A tail call between two such functions** is a jump, and the address
  already on the stack in memory serves for both.

So how deep such calls can nest is bounded by memory alone, and running out
is the halt described under "Running out of memory".

**Decided.** Where the two kinds meet, a few instructions make up the
difference, and nothing builds up on either stack:

- **A tail call from a function that uses the machine's stack to one that
  keeps its address in memory** pushes, as the address to come back to, the
  address of a `RET` that is always in place, and jumps. When the function
  returns it lands on that `RET`, which goes back to whoever called the
  first.
- **A tail call the other way** needs a `CALL`, so that the function called
  has something to return to, and then a return of the memory kind. Those
  can't be in the first function, whose code may be copied over once it has
  made a tail call. They are four bytes that are always in place, one set
  for each function that is called this way: a `CALL` to it, and a jump to
  the code that returns through memory. The first function jumps to them.
  One place on the machine's stack is held while the call lasts.

These instructions are only ever used between one set and another, never
within a set, and calls from set to set can't come back round: if they
could, the functions would be in one loop and so in one set. So nothing can
go through them again and again without returning.

**Decided.** The compiler counts the machine's stack. A `CALL` is now only
ever made from one loop to another, or between functions in no loop, never
round a loop, so the calls that use the machine's stack can't nest without
end. The longest chain of them is known when the program is compiled,
counting the calls into the routines that are always in place: to copy a
function down, to follow a pointer, to push and to pop. A program whose
longest chain is more than the machine holds is refused, and the compiler
shows the chain.

A call to a function that keeps its return address in memory costs several
instructions more than a `CALL`.

**Open.** How many return addresses to count on. Sixteen is what the
emulator here has.

## The heap

Types are static, so the compiler knows the size of everything a program
allocates: a cons is four bytes, and every structure, array and environment
of a closure has a size that is known.

**Decided.**

- **One free list for each size** that the program allocates. To allocate is
  to take the first block from the list for that size, and to free is to put
  the block back. Cons cells are the list for four bytes.
- **A block has no header.** Its size is known from its type wherever it is
  allocated and freed, so no bytes are spent on recording it.
- **The lists are threaded through the free blocks**: each free block holds
  the address of the next. All that is fixed is two bytes for the head of
  each list.
- **There are no areas set aside for each size.** All sizes come from one
  region. When a list is empty, a new block is taken from a pointer that
  moves up through the region, so blocks of different sizes lie mixed
  together.
- **Freeing a list walks it**, freeing each cell and whatever the cell owns.
  The compiler writes that code for each type.

A block that is freed fits the next allocation of its size exactly, so no
gaps are left that nothing fits. What it costs is that memory stays with its
size: cons cells that are freed can't become a structure of eight bytes.

A block has to hold an address while it is free, so the smallest is two
bytes.

**Decided.** The heap grows up, towards the stack.

**Decided.** It begins after the constants and the code kept in high memory.

### Running out of memory

The heap and the stack growing into each other can't be ruled out when the
program is compiled. It is the one thing in this design that can fail as a
program runs. The machine's own stack of return addresses can't overflow:
see "Return addresses".

**Decided.** When it happens the program halts, and says so.

- **It is checked in two places**: where a new block is taken from the
  pointer that moves up, and where the stack is pushed. Taking a block from
  a free list needs no check.
- **The program stops in a routine that is always in place**, which uses
  neither the heap nor the stack. It clears the screen, draws a code for
  what went wrong in the machine's own font, which takes no room in the ROM,
  and then jumps to itself for ever, so that what it drew stays on the
  screen.
- **The code says which ran out**: the heap, with the size of the block
  that was wanted, or the stack.

**Decided.** To find out why:

- The emulator's debugger can be set to stop when that routine is reached,
  with the program as it was at that moment.
- The compiler writes a map of the program: the address of every function
  and of every constant. With it, the return addresses on the machine's
  stack say which function was allocating, and what called it.

**Open.** The codes, and where on the screen they are drawn.

## The machine functions

**Decided**: the names, and what each takes and gives back. They are inline
functions written with `asm`, in a library, as "Inline functions" says. A
call to one compiles to the instructions shown and no more.

Between them they reach everything the machine can do that the language
doesn't do itself. Arithmetic, jumps, calls and the reading and writing of
memory are what the compiler makes of ordinary code.

### The screen

| Function | Gives back | Instructions |
| --- | --- | --- |
| `(clear-screen)` | | `PLANE` if need be, `CLS` |
| `(draw sprite x y)` | whether it hit something lit | `PLANE` if need be, `LD I`, `DRW` |
| `(draw-on planes sprite x y)` | the same | `PLANE`, `LD I`, `DRW`, once or twice |
| `(draw-pixel x y)` | whether the pixel was lit | as `draw` |
| `(draw-digit n x y)` | the same | `PLANE` if need be, `LD F`, `DRW` |
| `(draw-big-digit n x y)` | the same | `PLANE` if need be, `LD HF`, `DRW` |
| `(high-resolution)` | | `HIGH` |
| `(low-resolution)` | | `LOW` |
| `(scroll-down n)` `(scroll-up n)` | | `PLANE` if need be, `SCD`, `SCU` |
| `(scroll-left)` `(scroll-right)` | | `PLANE` if need be, `SCL`, `SCR` |

`draw` takes the number of rows, and whether the sprite is large, from the
sprite's type. A sprite of one colour is drawn in the first plane, and a
sprite of two planes in both.

`draw-on` draws a sprite of one colour in the planes given: 1, 2, or 3 for
both. With both planes selected the machine reads a drawing for each, one
after the other, and a sprite of one colour has only one. So for 3 the
sprite is drawn twice, once in each plane, with `I` set again between, and
what comes back is whether either hit something.

The machine draws only sprites. `draw-pixel` draws a sprite of one row with
one pixel lit, which comes with the library. Drawing turns over what is
there, so a pixel that was lit goes dark, and what comes back says that it
was lit.

**Decided.** Which planes are selected. The machine can't be asked, and
`CLS`, the scrolls and `DRW` all act only on the planes selected, so each
function selects the planes it needs with `PLANE` before it acts:

- `draw` and `draw-pixel` the first plane, or both for a sprite of two
  planes; `draw-on` the planes it is given;
- `draw-digit` and `draw-big-digit` the first plane, since the machine's
  fonts have one drawing for each digit;
- `clear-screen` and the scrolls both planes, since they are meant to act on
  the whole picture.

The compiler keeps track of what was selected last, and leaves the `PLANE`
out where it can tell that the planes wanted are selected already. Where it
can't tell, after a call or where two paths meet, it puts the `PLANE` in.
A program that only ever draws sprites of one colour with `draw` uses the
first plane alone throughout, the plane the machine starts with, and has no
`PLANE` instruction in it at all: there `clear-screen` is the one `CLS`.

`draw-digit` draws one of the sixteen hexadecimal digits from the machine's
own font, five rows tall, and `draw-big-digit` one of the ten of the big
font, ten rows tall.

### The keys

| Function | Gives back | Instructions |
| --- | --- | --- |
| `(key-down-p key)` | whether key 0 to 15 is down | `SKP` |
| `(wait-for-key)` | the key pressed, 0 to 15 | `LD Vx, K` |

### The timers

Both count down sixty times a second and stop at nought.

| Function | Gives back | Instructions |
| --- | --- | --- |
| `(delay-timer)` | what is left on the delay timer | `LD Vx, DT` |
| `(setf (delay-timer) n)` | | `LD DT, Vx` |
| `(wait n)` | | a loop on the delay timer |

`wait` is not inline. It is a small function that sets the delay timer to
`n` and goes round until it is nought, so `(wait 1)` waits for the next
sixtieth of a second. It is how a game keeps to a steady speed.

### Sound

| Function | Instructions |
| --- | --- |
| `(play sound n)` | `LD I`, `AUDIO`, `PITCH`, `LD ST, Vx` |
| `(buzz n)` | `LD ST, Vx` |
| `(setf (pitch) p)` | `PITCH` |
| `(stop-sound)` | `LD ST, Vx` with nought |

`play` plays a sound made with `defsound` for `n` sixtieths of a second, at
the pitch the sound was defined with. `buzz` sounds for `n` sixtieths with
whatever was last played, or with the machine's own tone if nothing has
been. `(setf (pitch) p)` changes the pitch of what is playing.

### The rest

| Function | Gives back | Instructions |
| --- | --- | --- |
| `(random-bits mask)` | a random byte, ANDed with `mask` | `RND` |
| `(random n)` | a random number from 0 up to but not `n` | `RND`, and a loop if need be |
| `(store-decimal n array)` | | `LD I`, `LD B, Vx` |
| `(save-flags array)` | | `LD R, Vx` |
| `(load-flags array)` | | `LD Vx, R` |
| `(exit)` | | `EXIT` |

`random` is Common Lisp's, and is the one a program would mostly use. The
machine can only give a random byte ANDed with a mask, which is even over a
range whose size is a power of two and no other. So:

- where `n` is a power of two, `(random 8)` is the one instruction, with a
  mask of 7;
- where it isn't, `(random 6)` takes a random number under the next power of
  two, here 0 to 7, and tries again whenever it gets one that is 6 or more.
  Every number from 0 to 5 is then as likely as any other, and fewer than
  two tries are needed on average.

Which of the two, and the mask, are settled when the program is compiled
wherever `n` is known then, by an `if` whose test is known. A program never
has to think about it.

`store-decimal` puts the hundreds, tens and units of `n` into an array of
three bytes, ready for `draw-digit`.

The machine keeps sixteen bytes, its flags, that outlast the program: what
is saved in them is there the next time the program is run, which is where
a high score can be kept. `save-flags` saves an array of up to sixteen bytes
in them, and `load-flags` fills the array from them. They go through the
registers, so like `wait` they are small functions and not inline.

### How they are written

```lisp
(declaim (inline clear-screen))
(defun clear-screen ()
  (asm (plane 3)               ; left out where both planes aren't used
       (cls)))

(declaim (inline delay-timer))
(defun delay-timer ()
  (the (unsigned-byte 8)
       (asm (ld v0 dt))))

(declaim (inline key-down-p))
(defun key-down-p (key)
  (the boolean
       (asm (ld v0 1)
            (skp key)            ; skips the next when the key is down
            (ld v0 0))))
```

**Decided.** What these lean on:

- **The value of `asm`** is what its instructions leave in `V0`, or in `V0`
  and `V1`, and `the` says what type that is. With no `the`, it has no value.
- **Inside `asm`**, `V0`, `V1` and `VF` can be used freely. Any other
  register is reached only by the name of a variable.
- **In `asm`, a form can be written where an instruction takes a number**,
  if the compiler can work it out to a constant, as `(sprite-rows sprite)`
  is in `draw`.
- **A number that an instruction holds in itself** has to be known when the
  program is compiled: the rows of `DRW`, the planes of `PLANE`, the mask of
  `RND`, and how far `SCD` and `SCU` scroll. The compiler refuses a call
  where one of these is worked out as the program runs.
- **A sprite or a sound where `I` is set**: if it is a constant, the compiler
  writes a long load of its address, and if it is a value worked out as the
  program runs, the routine that follows a pointer.

**Open.**

- `(if (key-down-p key) ...)` as written sets `V0` and then tests it. The
  compiler could make it the one skip.

## Testing

**Proposed**, all of this section.

Every part of the language is tested, and the tests both make the code and
run it: a program is compiled, assembled, loaded into the machine and run,
and what it leaves is checked. Nothing needs a window. The machine in
`src/machine.lisp` draws nothing and depends on nothing; the tests of the
emulator already run programs on it that way, and these join them under
`asdf:test-system`, on every push.

### What a test can check

| Kind | What it does | What it catches |
| --- | --- | --- |
| **Runs to a value** | runs a program to its end and reads its result | the meaning of every form |
| **Draws a screen** | runs a program and compares the screen, as text | sprites, planes, fonts, scrolling |
| **Is refused** | compiles a program that must not compile, and checks the reason | the borrow checker, types, `tail`, limits |
| **Makes this code** | looks at the assembler forms that come out | what is promised about the code itself |
| **Leaves memory as it was** | checks the heap and the stack after the run | leaks, and frees done twice |
| **Expands to** | checks what a macro turns a form into | macros, apart from the compiler |

**Runs to a value.** A test program ends by handing back a value, which is
left in `V0`, or `V0` and `V1`, and then stops with `EXIT`. The test reads
the registers. The machine reports why it stopped, and `EXIT` is reported
as "The program ended": a run that stopped for that reason passed, and one
that stopped for any other failed, such as an instruction the machine
doesn't know, a return with no call, or a seventeenth call inside another.
A run is also given a limit of instructions, and reaching it is a failure.

**Draws a screen.** The machine gives its screen as lines of text,
`screen-rows`, with a character for each of the four colours. A test
compares them with the lines expected, as the tests of the emulator do now.

**Is refused.** Half of what the borrow checker does is to refuse, so half
of its tests are programs that must not compile. Each checks which mistake
was reported and which variable it named, not only that something failed:
a use after a `move`, a change to what is borrowed, a `tail` that isn't one,
a sprite of the wrong kind.

**Makes this code.** Kept for what the design promises about the code and
not only its result: a tail call is a `JP`, an `if` whose test is known
leaves one branch, a call to an inline function has no `CALL`, `draw` of a
six-row sprite is three instructions, a program of one plane has no `PLANE`.
These check a property of the output, such as that no `CALL` is in it, and
not the output byte for byte, which would break at every improvement of the
compiler.

**Leaves memory as it was.** After a run, everything allocated should be
free again and the stack back at the top. Other tests of this kind: a
recursion a thousand deep that must finish, and a program that must run out
of memory and halt with the right code on the screen.

### How tests are written

As a table, with a macro that makes the tests from it, so that adding a
test is adding a line:

```lisp
(define-run-tests
  ("if takes the true branch"      (if 1 10 20)                        10)
  ("0 is true, as in Common Lisp"  (if 0 10 20)                        10)
  ("let binds"                     (let ((x 3)) (+ x 4))               7)
  ("a closure captures"            (funcall (let ((n 5))
                                              (lambda (x) (+ x n)))
                                            2)                         7)
  ("a 16-bit sum carries"          (+ 250 10)                          260))

(define-refusal-tests
  ("a moved variable can't be used"
   (let ((xs (list 1 2)))
     (keep (move xs))
     (car xs))
   :moved xs)
  ("a borrowed list can't be cut"
   (let ((xs (list 1 2 3)))
     (let ((tail (cdr xs)))
       (setf (cdr xs) nil)
       (car tail)))
   :borrowed xs))
```

### What is covered

- **Each of the eleven core forms**, alone and with the others.
- **Each rule of ownership**, by a program that keeps it and runs, and by
  one that breaks it and is refused.
- **Each type of number**, at its edges: wrapping, carrying from the low
  byte to the high, comparing signed numbers either side of nought.
- **Calls of every kind**: by name, through a value, tail calls, recursion,
  loops of calls of both kinds, and a function that is copied down.
- **Code beyond the reach of a jump**: a program too big for low memory,
  whose functions are copied down over one another and still give the right
  answer.
- **Each function for the machine**, with keys pressed and time passed by
  the test, which the machine allows without a window.
- **A few whole programs**, small games, run for some frames and compared
  by their screens.

### What it needs

- The machine as it is: `make-machine`, `load-rom`, `step-machine`,
  `run-frame`, `set-key`, `screen-rows`, the registers and `machine-fault`.
- A way for a test to read the heap and the stack of a program that has
  run, which the map the compiler writes gives the addresses for.

## What exists

- `chip8:assemble`, which this compiler will produce forms for.
- The emulator and its debugger, to run and step through what is compiled.
