# XO-Lisp: design

XO-Lisp is a small Lisp that compiles to programs for XO-CHIP, the largest
of the CHIP-8 family of machines. It has no garbage collector:
memory is managed by ownership and borrowing, checked when the program is
compiled. This document records what has been decided, what has only been
proposed, and what is still open. A first compiler is built, in `src/lisp/`:
"What exists", at the end, says what of this it does and what it doesn't
yet.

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

With `the`, it is one of the two forms that produce no code of their own
and only tell the compiler something.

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
`nil`, as in Common Lisp. `nil` is no number: a parameter that is used as
a number has to name the number it gets when it is left out, as
`(&optional (n 0))` does.

**Decided.** `nil` is no number. It is false, the empty list, and no
structure and no function; given where a number is wanted, it is refused.
It used to count as 0 there, and 0 is true, so a variable that held a
number and was given `nil` was true where Common Lisp has it false.

**Decided.** A place can hold a number or NIL, and what it is given says
whether it does. A variable, a parameter, what a function gives back,
what an `if` or a `block` gives: each is a place, and each is of the type
of all that is given to it. Given only numbers, it holds a number, as it
always did, and costs nothing more. Given a number one way and NIL
another, as `(when c 5)` is, or a `found` that starts as `nil`, or a
parameter that may be left out, it holds a number or NIL: a byte more,
that says which, so that 0 is not NIL.

A number or NIL is not a number. Used as one, as in `(+ at 1)`, it is
looked at as the program runs: if it is NIL the program stops, with a 6
for why, where Common Lisp signals an error. It is not refused, since
whether it is NIL there is often known only as the program runs.

Where it has been tested and found not to be NIL it is the number, and
nothing is looked at:

```lisp
(let ((at (position-of 7 xs)))      ; a number or NIL
  (if at (+ at 1) 0))               ; a number, where AT is true
```

So the test is what a careful program writes, and it costs nothing more
than the test. Without it each use costs three instructions.

`when`, `unless`, `cond`, `and`, `or`, `not` and `null` all say so, being
made of `if`: `(and at (> at 3))`, `(or at 0)`, and
`(when (or (null best) (> x best)) (setq best x))` are as they are in
Common Lisp. A type can be said: `(or null (unsigned-byte 8))`.

It does not matter which is written first: a function that gives a number
or NIL may be defined after the one that calls it, and a variable may be
given its NIL after its number. Whether a place may hold NIL is worked
out from the whole program, apart from the types.

A variable that is declared a number, as `(unsigned-byte 8)`, is never
NIL. Given NIL itself, it is refused. Given what may be NIL, that is
looked at where it is given, and the program stops if it is.

A number is never NIL, so an `if` whose test is a number always runs its
first arm, and what its second arm gives is nothing to it: `(and a b)`
of two numbers is a number, as is `(when a b)`, and `(or a b)`. Where the
test is a number or NIL, or true or false, the `and` may give NIL.

A test that leaves says so for what comes after it, up to the next tag
of a `tagbody`, which can be come to from elsewhere. The test is one of
the forms that are run in turn, or the last thing in a `let` or a
`progn` that is one:

```lisp
(let ((at (position-of 7 xs)))
  (when (null at) (return-from find 0))
  (+ at 1))                         ; a number from here on
```

**Decided.** What a test finds holds for good only if no `setq` in the
function gives the variable NIL, or what may be NIL: what it starts as
is then the only NIL it holds, and it is a number wherever the test has
come out that way, whatever else runs between. A variable that a `setq`
does give NIL is looked at again where it is used, test or no test,
since the compiler does not follow what runs between the two:

```lisp
(loop (setq x (pop queue))          ; X is given NIL by this SETQ
      (when (null x) (return total))
      (incf total x))               ; looked at here, as the program runs
```

That is right, and three instructions more than the same loop with the
`pop` in a `let` of its own, which is tested once and for all.

A variable known through another, as `x` is by `(let ((none (null x)))
(if none 0 (+ x 1)))`, is known only if the other is never given a new
value. If it is, `x` is looked at where it is used.

So far:

- Only a number of 8 bits or NIL is held. One of 16 is refused.
- Only a variable of the function's own is known not to be NIL by a
  test. A global variable is not, since any function may change it: it
  is looked at at each use, and costs nothing if it is put in a `let`
  first.
- A `lambda` that is kept can't capture a variable that is given NIL, or
  a number or NIL by what it is, as `(when c 5)`: a closure captures
  only numbers so far. One that is given only the first of a list, or a
  variable that holds one or that a `setq` has given NIL since it was
  tested, is a number, looked at where it is given.
- A list or an array holds numbers, or lists, and not a number or NIL. A
  variable, a parameter, a field of a structure, and what a function
  that is called by name gives can.
- A function that is kept as a value can't give a number or NIL, unless
  it is kept only where a function that gives nothing is wanted, nor
  take one: the type of a function can't say so. What it gives that is
  only the first of a list is a number, looked at where it gives it.
- `eq` takes two numbers, so a number or NIL compared with a number by
  it is looked at, and stops the program if it is NIL: `(eq x nil)`,
  `(null x)` and `(not x)` ask whether it is.
- A list or an array of numbers holds no NIL, nor does a field declared
  a number: a number or NIL put there is looked at, and the program
  stops if it is NIL, though Common Lisp would put it there. The key of
  a `case` is looked at too.
- The parts of an `or`, as the arms of an `if`, are of one type, though
  it is only tested: `(or n flag)`, with `n` a number or NIL and `flag`
  true or false, is refused. `(or (and n t) flag)` is not.
- An `asm` takes a variable that holds a number, and not one that is
  given NIL or `(when c 5)`, though it has been tested: bind the number
  to a variable of its own. One that is given only the first of a list,
  or a variable that holds one or that a `setq` has given NIL since it
  was tested, is a number, looked at where it is given.
- What a test finds is kept for 128 variables, and through 64 others at
  most; past that, a variable has to be tested again.
- An `and` whose last part is a number of 16 bits, and whose other parts
  are tests, is a number of 16 bits or NIL though the `and` is only
  tested, and so is refused: `(if (and ok score) 1 2)`.
- A function whose last form is a number down one path and NIL down
  another gives a number or NIL though no caller looks at it, which
  costs two instructions where it returns.

**Decided.** A function can't tell whether an argument was left out or
given: there is no third part to a parameter, as Common Lisp's
`supplied-p` is. Where it matters, the parameter names a value that no
caller would give.

### Names

**Decided.** Functions and variables are named apart, as in Common Lisp:
a parameter or a variable of a `let` may be called `list` or `count`, and
a function and a variable may have one name.

**Decided.** A program can't give a meaning of its own to a name that
Common Lisp has given one. Refused:

- **anything defined for the whole program** under a name of Common
  Lisp's, whatever that name is there: a function or a macro (`defun`,
  `defmacro`, a function that `setf` calls), a variable (`defvar`,
  `defparameter`, `defconstant`, `defsprite`), a type (`deftype`), and a
  structure, with what it defines there: `(defstruct make (array ...))`
  would define `make-array`, and `(defstruct tree ...)` `copy-tree`. So `car`, `when`, `if`, `pi`, `mod`, `declare`,
  and `gensym`, which the language does not have, can't be defined.
  Common Lisp does not let a program define these either.
- **a parameter, or a variable of a `let` or of a loop,** called by a
  constant or a variable of Common Lisp's: `t`, `pi`, `*package*`, `+`.
  A constant can't be bound in Common Lisp. One of its variables can,
  and is bound for all that is called meanwhile, which a variable here
  is not: so it is refused, and not taken to mean something else.

`(defun if (x) 5)` used to be taken. A package that shadows such a name
has a name of its own that is spelled the same, and that one is the
program's to define as a function, a variable or a structure. Some
types go by how they are spelled, in whatever package: `list` and
`boolean`, unless a structure of the program's defined before then is
so called, and those
written with what they take, as `(unsigned-byte 8)`,
`(or null (unsigned-byte 8))` and `(array ...)` are. A `deftype` of the
program's that is spelled as one of them, in a package that shadows the
word, is taken, and is not what is meant where the type is written in
one of those ways.

The compiler has words of its own, whose names begin with `%`: `%field`,
`%first`, `%set-car` and the like, which are what the words of the
language become. Some do less than the word that becomes them: `car`
gives NIL for an empty list, where `%first` reads whatever is there. A
program can't write them: one that does is refused, whether it writes
the word itself or a macro of its own writes it. The compiler's are the
symbols it wrote, in its own package, and a program's `%first` is
another symbol of the same name: so a program may call a function or a
variable of its own by such a name, as it may any other.

That is as far as it is closed. The compiler's own symbol is still
taken from a program that goes and gets it: written with the compiler's
package named, as `xo-lisp::%first`, or found by a macro of the
program's, whose body is Common Lisp and can ask for any symbol by name.
That is reaching into the compiler, and not writing in the language.
`asm` names the compiler's routines by their labels, which also begin
with `%`, and is not closed either: it is the way past everything.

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
- **A function that calls itself**, which it can only do in a tail call,
  can't be wholly inline, whether it calls itself directly or through
  other inline functions. Putting a body in place stops at a call to a
  function whose body is already being put in place there, and leaves that
  call as a call. The check for recursion then sees it like any other.
- **A function whose value is taken** is still compiled once as a function,
  for the calls through the value.

**Decided.** It is written as in Common Lisp, before the function:

```lisp
(declaim (inline half))
(defun half (n) (ash n -1))
```

**Considered and set aside.** A defining form of its own, such as
`definline`, which every other definer would then need a twin of. A
declaration inside the function, which in Common Lisp means something else:
that calls made in the body are to be inline. And a form around one call,
to make that call alone inline, which could be added later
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
call takes time, and one of the few places the machine has for the
addresses to return to.

**Decided.** A sum, a difference, a product or a shift up that its type
does not hold stops the program, and does not wrap: see "A number too big
for its type". There are no
bignums: anything larger than 16 bits can be a library, if it is ever needed.

**Decided.** A number written in a program has to be one that some type
holds, from -32768 to 65535, and one outside that is refused, in a form
and in a quoted list alike. So is a `defconstant` that comes to such a
number, though what it is worked out from may be more. It used to
be cut down to its low 16 bits, so that `(= k 65541)` held for a `k` of 5.
What the compiler works out ahead for a program is worked out as Common
Lisp does, with numbers of any size on the way: `(+ 12 (- x))` is 7 where
`x` is known to be 5. If what it comes to is more than its type holds, as
`(+ 65535 6)` is, the program stops there when it runs, and where it
meets another number that no type holds with it, which any number does
with 65541, it is refused. What a program writes is what it means.

**Decided.** Numbers that are met in one place have to be ones that one
type holds: two values of one variable, two items of one list, the two
sides of a comparison or of a sum, the keys of a `case`. -5 and 40000 are
not, and are refused: the 40000 used to be read as a number with a sign,
and so as less than nought. That refuses `(+ 40000 -1)`, which is right
as it stands; `(- 40000 1)` says the same.

**Decided.** What a `defconstant` is given is worked out when the program
is compiled, from numbers, the constants before it, and the arithmetic of
Common Lisp: `+ - * / floor ceiling truncate round mod rem ash logand
logior logxor lognot logandc1 logandc2 min max 1+ 1- abs signum expt gcd
lcm isqrt integer-length logcount`. It is not run as Common Lisp, which
could do anything, and take for ever doing it. On the way it may come to
a fraction, or to more than a number of the program can be, but nothing
on the way, a number written among them, may be past 128 bits, nor a
shift up be of more than 64, nor a power of more than 64 either way. What it comes to is a whole
number. The body of a `defmacro` is run as Common Lisp, since that is what
a macro is.

**Decided.** The compiler is to give a ROM or refuse, whatever it is
given, and not stop with an error of Lisp's own. Refused: a definition
that holds itself, or is of more than 30,000 conses; one nested thousands
deep, which is as deep as the stack of the Lisp it runs in goes; a
program in which macros, inline functions and types are put in place
more than 200,000 times, as one that makes two of itself is; a type
written with itself; a file that can't be read. All but the last two
stop the rest of the program being looked at, which can be what is
written before as well as after: a macro at the top, the types of
parameters, fields and variables, and what a variable starts as, are put
in place before any function is gone through. The tests hold the compiler to this by damaging programs that are
right: see `tests/lisp/damage.lisp`.

What it is not held to: the body of a `defmacro` is Common Lisp that the
program wrote, and can loop for ever or do anything else to the
compiler; a file of hundreds of megabytes, or a number of millions of
digits, is read by Lisp's reader before the compiler sees it; and a
program can be made that is inside every limit above and still takes
some seconds to refuse.

**Open.** How signed comparison is compiled. The machine compares unsigned
only; flipping the top bit of both sides before comparing is one way.

### Nil and truth

**Decided.** As in Common Lisp:

- `nil` is the empty list and is false. It is a pointer of zero.
- Only `nil` is false. `(if 0 ...)` takes the true branch.
- A number is tested with `(zerop x)` or `(= x 0)`.

Because types are static, the compiler knows when the test of an `if` is a
number and so always true, and can warn.

### The first of an empty list

**Decided.** It is NIL, as in Common Lisp: `(car nil)`, `(cdr nil)`, a
`pop` of an empty list, which leaves the list empty, and `first`,
`second`, `third` and `nth` past the end of a list. Nothing is read from
memory to find it.

For a list of lists, or of structures, that is all there is to say: NIL
is one of them. For a list of numbers NIL is no number, and whether the
list is empty is only known as the program runs. So:

- **Tested, it is false.** `(if (car xs) ...)`, `(when (pop xs) ...)`,
  `(null (nth 3 xs))`: an element is true whatever number it is, 0 too,
  and there being none is false.
- **A place that is given it holds a number or NIL.** A variable, a
  parameter, what a function gives back, what an `if` or a `block`
  gives: it is then as any such place is. It is a number where a test
  has found it so, and is looked at where it is used as one without:

  ```lisp
  (loop (let ((x (pop queue)))
          (unless x (return total))     ; the list was empty
          (incf total x)))              ; a number from here on

  (or (car xs) 30)                      ; 30, of an empty list

  (let ((x (car xs)))
    (if (null xs) 0 (+ x 1)))           ; X is NIL, and is never added to
  ```

- **Used as a number, it stops the program.** `(+ 1 (car xs))` of an
  empty list is an error in Common Lisp, and here the program stops as
  it does for an index outside its array, with a 5 for why: or a 6,
  where it was put in a variable first and used after.
- **Writing to the empty list stops the program** the same way:
  `(setf (car xs) 5)` and `(setf (cdr xs) ys)` where `xs` is empty, which
  are errors in Common Lisp.

The variable of a `dolist` is a number: the loop has seen that there is
an element.

A check is made for each of these as the program runs: three
instructions where the first of a list is read or written, and the test
that was wanted anyway where it is tested. A variable that is given the
first of a list takes a byte more, which says whether there was one.

So far, where NIL can't be carried the program stops where it is given
the first of an empty list, though Common Lisp would go on, and never
goes on with a number that was not there:

- A number of 16 bits or NIL is not held, so a variable given the first
  of a list of them is a number. Testing the `car` itself,
  `(if (car xs) ...)`, is right for any list.
- A variable declared a number is one.
- A variable that a `lambda` that is kept uses, or that an `asm` names,
  is a number: those take only numbers so far. So is what a function
  that is kept as a value gives or takes. Given a variable that holds
  the first of a list, as `(buzz x)` is, it is looked at there, and the
  program stops if there was none.
- `(car nil)` written out, with no list to be empty, in a variable.

A field read or written through NIL where a structure was wanted, as
`(s-f (car xs))` of an empty list of structures, stops the program too:
see "NIL where a structure is used".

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
parameter is refused while anything else has the value borrowed, unless
the function does no more than put numbers in it.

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

One move is not written. Where the value of a `let`, or of a function, is a
variable that ends there, what it owns is given on, as in Rust: `(let ((xs
(list 1 2))) xs)` gives the list to whoever takes the value. The variable is
gone when its scope ends, so nothing else could be meant. This holds for the
last form, for both sides of an `if` that is the last form, and for `(return
x)` where the variable ends with the block being left: it is bound inside
the block, or it is a parameter and the block is the function's own, or the
block is itself the last form of the variable's `let`, as a `loop` often is. A variable that something else still
borrows from is not given on: the borrower's `let` has to end first.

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
borrows what it captures, and its environment can be in the fixed memory of
the function that made it, with nothing allocated.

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

#### One type, and how wide a place is

**Decided.** The type of a function is written one way,
`(function (arguments) result)`, whether what is held captures anything or
not. A program never says which.

A function that captures nothing is a value of one byte, the offset of its
entry in the table of its type. A closure that is kept is a pointer of two
bytes to a block: that byte, and then what was captured. So a place that
holds a function, a variable, a parameter, a field of a structure, the cars
of a list, is one byte or two, and the compiler says which.

- Every such place starts as one byte.
- If a `lambda` that captures something can reach a place, that place is
  two bytes. So is every place the same value can go on to, and every
  place that a value from it can come from: two places that one value can
  be in are as wide as each other.
- This is worked out for the whole program, as whether a number is of 8
  bits or 16 is. A program with no closure that is kept compiles as it did
  before there were any, byte for byte.

No program is refused for putting a closure where a plain function was
meant: the place is made wide. What it costs is a byte in each such place
and a little at each call through it, and nothing in the source shows it,
so the compiler says which places it made wide to whoever asks.

How wide a place is says nothing of who owns what is in it. A closure is
owned and lent as a list is. A field or a variable that keeps one owns it,
and frees it; a parameter it is lent to does not.

The fields of a structure are laid out after the types are worked out, and
not when `defstruct` is read, since how wide a field that holds a function
is isn't known until then.

#### A plain function in a wide place

**Decided.** A function that captures nothing, put where a closure can
also be, is made a closure without being asked: a pointer to a block of
one byte, its entry's offset, which is in the program's data and is never
freed.

A closure's function is given the pointer to its block as an argument the
caller doesn't write, and a plain function takes no such argument. One
call has to serve both. The pointer is passed in a place of its own, which
no written parameter uses, so a plain function never reads it and needs no
second way in.

To be settled when it is built: that place, and how letting a closure go
tells a block in the data, which is left, from one on the heap, which is
freed.

#### Changing what is captured

**Decided, for now.** A number copied into a closure is the closure's own
from then on. `setq` on it inside the closure changes the closure's copy,
which it keeps from one call to the next, and changes nothing outside:

```lisp
(defun make-counter ()
  (let ((n 0))
    (lambda () (setq n (+ n 1)) n)))

(let ((next (make-counter)))
  (funcall next)                            ; => 1
  (funcall next))                           ; => 2
```

In Common Lisp the variable is one that the closure and the code round it
share. Here they would each have their own, and a program written for the
one would give another answer without a word. So it is refused. Here
`for-each` is a function of the program's own that calls what it is given
with each of a list, and is not inline:

```lisp
(let ((total 0))
  (for-each (lambda (x) (setq total (+ total x))) xs)
  total)                                    ; ERROR: the closure changed its
                                            ; own TOTAL, and this reads the
                                            ; other
```

The rule: a closure, kept or only lent to a call, may not change a number
it captured if the variable is read outside the closure afterwards. The
message says that the two would no longer agree, and what to do: give the
number back as the function's result, or keep it in a structure that the
closure is lent.

A `lambda` that an inline function only calls is no closure. It is put in
place of the call, nothing is captured, and it changes the variable
itself, as it always has. With `for-each` inline, the program above is
taken and gives the sum.

Not built, and to come back to: a variable that a closure and the code
round it both change, or that two closures share. That needs a block of
its own for the variable, with more than one owner, and so a count of who
holds it, which the language doesn't have.

#### What is built first

Closures are built in three steps, each a change of its own:

1. A `lambda` that is kept and captures only numbers. This brings the
   block on the heap, the wide place and how it is worked out, the call
   through a pointer, and the refusal above.
2. A `lambda` that is kept and captures a pointer, which is moved in. The
   closure then owns it, and letting the closure go frees it: a routine to
   free the environment for each `lambda` that needs one.
3. A plain function in a wide place.

A closure that is only lent to a call, and borrows what it captures, comes
with whichever of these it needs: its environment is in the fixed memory
of the function that made it.

## The machine

**Decided.** The language is called XO-Lisp, after the machine it is for.

**Decided.** The target is XO-CHIP. It has 64K of memory, and its four-byte
load, `(ld i (long address))`, makes 16-bit pointers to data practical.

The design has come to lean on XO-CHIP in several places, which is why the
language carries its name:

- code kept above `#x1000` and copied down to run, which needs the memory
  above `#x1000` to keep it in;
- pointers of 16 bits, and a heap with room to grow;
- large sprites, sprites of two planes, sounds made from samples, scrolling,
  the larger screen, and the flags that outlast the program.

Most of the language itself would compile for plain CHIP-8: the types,
ownership and borrowing, closures and tail calls ask nothing of the machine
that it lacks. What would be lost is room. Plain CHIP-8 has 4K, of which
the first 512 bytes are taken, so the code, the constants and the heap
would share about 3.5K, and only a small program would fit. The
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
  ones that overlap. A function is active from when it is called until
  it returns or makes a tail call, whichever is first: after a tail call
  nothing comes back to it, though whatever called it is still waiting. So
  two functions can be active together only if one can come to call the
  other and wait, directly or through others. The compiler has the whole program and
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
plus an offset needs arithmetic on `I` each time it is read, and the
addresses to return to would have to be kept there by hand as well. So the
language has no stack in memory at all, and what would need one, recursion,
is refused: see "No recursion" below.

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

Each variable has one place for the whole run of the program. That is enough
because no function is ever entered again while it is still waiting.

### No recursion

**Decided.** A function may not be entered again while it is still waiting
for a call of its own to return. A program in which that could happen is
refused when it is compiled.

That is: no function may make a call that is not a tail call from which a
path of calls, however long and of whatever kind, leads back to it. `a`
calls `b` and waits, `b` calls `c`, `c` calls `a`: refused, and the compiler
shows the loop and which call in it waits.

```lisp
(defun count-down (n)                  ; taken: the call is the last thing done
  (if (= n 0) 0 (count-down (- n 1))))

(defun sum-to (n)                      ; refused: the result is still to be added to
  (if (= n 0) 0 (+ n (sum-to (- n 1)))))

(defun sum-to (n &optional (total 0))  ; taken: the total is carried along
  (if (= n 0) total (sum-to (- n 1) (+ total n))))
```

- **Calls that return values are untouched.** `(+ (f x) (g y))` is two
  ordinary calls. Only a loop is refused, and only when something in it
  waits.
- **Tail calls can go round for ever**, alone or through other functions:
  see below. Every loop in a program is written with them, or with
  `tagbody` and `go`, or the macros made from those.
- **What needs to go down and come back**, such as walking a tree, a flood
  fill, or a search that backs up, keeps its own list of what is still to
  be done, and loops until the list is empty. The memory it uses is then
  in plain sight in the program.
- **A call through a value is taken to reach any function of that type
  whose value is taken.** So some programs are refused that would never in
  fact go round, and none is let through that would.
- **Inline functions are put in place first.** A function that takes a
  function and calls it, used inside the function given to another use of
  itself, as one loop over a list inside another, would be entered while
  it waits. Declared inline, or written as a macro, each use is its own
  code and it is not entered twice. A function written at the call, as a
  `lambda`, is then called directly and not through a value. One that is
  still called through a value after that is checked like any other such
  call, and the program is taken only if what is left passes.

What this buys:

- **No stack in memory**, and none of the code to push and pop.
- **Every variable in a register or at a fixed address**, with nothing
  saved around a call.
- **Every call a plain `CALL`, and every return a `RET`.**
- **How deep calls nest is known when the program is compiled**: see
  "Return addresses".
- **One thing fewer that can fail as a program runs.** There is no stack to
  overflow.

Compilers for other machines with a short stack of return addresses that
can't be read do the same: they work out which function calls which, and
don't allow recursion.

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
- **A function that calls itself in a tail call is not waiting.** Once it
  has made the call it is done, and what was in its registers and its
  memory is no longer needed, so the next time round can use them again.
- **Its code is no longer needed either**, so the function it jumps to can be
  copied down over it.

A loop of calls is recursion unless every call in it is a tail call. If
`g` calls `f` and waits, and `f` makes a tail call to `g`, then `g` is
entered while it is still waiting, and the program is refused.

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

**Decided.** What is lent to the call comes into it as well. A closure
passed down borrows its environment, which is in the memory of the function
that made it, and that memory is given up at a tail call: the next time
round would write its own closure over the one still in use. So a call that
is passed such a closure is not a tail call, even if nothing is freed after
it. The same holds for anything else lent to the call that lives in the
function's own registers or memory.

It is only the function's own memory that a tail call gives up. A closure
that the function was itself lent, by a caller that is still waiting, lives
in that caller's memory, and can be passed on in a tail call.

This is settled after inline functions are put in place, on the calls that
are left. A closure that an inline function calls and does no more with is
used up within the function that made it, and doesn't come into it. One
that the inline function hands on to a call that is left is lent to that
call, which is then not a tail call.

**Decided.** There is no form to mark a call as one that must be a tail
call. There was one, `tail`, which checked and compiled to nothing, and it
was dropped when recursion was refused:

- **In a loop, the check is made anyway.** A call that goes round and has
  stopped being a tail call after a change is recursion, and the program is
  refused.
- **Outside a loop, it does little harm.** The call becomes a `CALL`, which
  takes one place among the machine's return addresses, and the compiler
  counts those.

What the form gave was the reason, so the refusal has to give it. When a
loop is refused, the compiler says which call in it is not a tail call and
why: what is still to be done with its result, which value is still owned
and would be freed after it, or what is lent to it that lives in the
function's own memory, such as the closure and the variables it captured.
For a list the function owns, that is put right by moving it into the call:

```lisp
(walk (move rest))
```

**Decided.** The arguments of a tail call are often worked out from the
very places they are about to fill: always when a function calls itself,
and also when the function jumped to has been given the same registers or
memory, as it may be once the first is done. So for every tail call, no
place is written while a value in it is still wanted for another argument.
The compiler puts the arguments in place in an order that keeps to that,
and where they go round, as when two are swapped, one goes by way of `V0`
and `V1`.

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
  name, go to the fixed memory of that function. A function whose value is taken can't have them: a call through
  a value doesn't know which function it reaches, so it can't know that
  function's memory. Such a function takes what fits in `V2` to `VE`,
  thirteen bytes with the pointer to what was captured, and one that needs
  more is refused when the program is compiled.
- **For a tail call** the arguments are put in the places of the function
  that is jumped to, before the jump.
- **A result** comes back in `V0`, or in `V0` and `V1` if it is of 16 bits.
  Every value is a number or a pointer, so every result fits.

### Return addresses

The machine keeps the addresses to return to on a stack of its own, which a
program can't read and which is short: sixteen in the emulator here. The
seventeenth call inside another is a fault.

**Decided.** Every call that is not a tail call is a `CALL`, and every
return is a `RET`. Nothing else keeps a return address.

**Decided.** The compiler counts how deep the calls can nest. No loop has a
`CALL` in it, since that would be recursion, so the calls can't nest without
end, and the longest chain of them is known when the program is compiled.
A tail call adds nothing to the chain and doesn't end it either: if `a`
calls `b`, `b` makes a tail call to `c`, and `c` calls `d`, two addresses
are waiting while `d` runs. So the chain is followed through tail calls,
which are not counted.

It counts every `CALL` in the program, not only those a call in the source
becomes:

- **into the routines that are always in place**: to copy a function down,
  to follow a pointer, to allocate and to free;
- **in the code that frees**, which the compiler writes: see "The heap";
- **in `asm` forms**, which the compiler reads. A `CALL` there to a function
  or a routine is counted as a call to it, and comes into the check for
  recursion as well. A `JP` there goes to a label in the same `asm` form
  or to a function, and one to a function is a tail call, counted and
  checked as one. An `asm` form that calls or jumps to anything the
  compiler can't name, or changes where a `RET` will go, is refused.

A program whose longest chain is more than the machine holds is refused,
and the compiler shows the chain.

So the machine's stack can't overflow as a program runs, so long as its
`asm` forms do no more than their instructions show.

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

**Decided.** Freeing never calls itself, and how deep it nests doesn't go
by the data.

- **Along a list** it is a loop.
- **A type that owns another type** is freed by code that calls the code
  for the other. How deep that goes is set by the types, which are known:
  a list of lists of numbers is two. Those calls are counted with the rest
  under "Return addresses".
- **A type that can own itself**, such as a tree whose nodes own nodes,
  could be any depth when the program runs, so its freeing can't be done
  by calls. It is a loop that keeps its place in the blocks it is freeing,
  which are no longer wanted for anything else, so it takes no other
  memory and nests nothing.

**Open.** How that loop keeps its place: by turning the pointers round as
it goes down and back as it comes up, or by a list of blocks still to be
freed, threaded through the blocks.

A block that is freed fits the next allocation of its size exactly, so no
gaps are left that nothing fits. What it costs is that memory stays with its
size: cons cells that are freed can't become a structure of eight bytes.

A block has to hold an address while it is free, so the smallest is two
bytes.

**Decided.** The heap grows up, towards the top of memory, and stops one
byte short of it. The pointer that moves up is of 16 bits, and with the last
byte left out it never has to hold the address after the last, which would
wrap round to nought.

**Decided.** It begins after the constants and the code kept in high memory.

### Running out of memory

That the heap will not reach the top of memory can't be ruled out when the
program is compiled. It is one of three things in this design that can
fail as a program runs: an index outside its array and a division by
nought are the others, and come after. There is no stack in memory to run
out, and the machine's own
stack of return addresses can't overflow: see "Return addresses".

**Decided.** When it happens the program halts, and says so.

- **It is checked in one place**: where a new block is taken from the
  pointer that moves up. Taking a block from a free list needs no check.
  The check is made before the pointer is moved: the size wanted is compared
  with what is left between the pointer and the end, so no sum is made that
  could wrap round. A block that fits exactly is given, and leaves nothing,
  so the next is refused.
- **The program stops in a routine that is always in place**, which
  allocates nothing. It clears the screen, draws a code for what went wrong
  in the machine's own font, which takes no room in the ROM, and then jumps
  to itself for ever, so that what it drew stays on the screen.
- **The code says why, and a number that goes with it.** A 1, and the
  size of the block that was wanted. The same routine is where a program
  stops for any other reason the language gives: see "An index outside
  its array". Why is left in `VB` and the number in `VD` and `VE`, for the
  emulator and for a test to read. A 2 is an index outside its array and
  a 3 a division by nought.

### An index outside its array

**Decided.** It stops the program, as running out of memory does. An
`aref`, or a `setf` of one, with an index that is not less than the
number of elements the array has goes to the routine where a program
stops, which draws a 2 and the index. Nothing past the array is read or
written.

- **An index that is known when the program is compiled is not checked
  as it runs.** One inside the array needs no check. One outside it
  stops the program where it is come to, and is not refused: the form
  may be one that a test keeps the program from, as where a function
  that looks at its index first is put in place with an index written
  out, and the compiler can't always see that.
- **Nor is one of a type that can't pass the end**: a number of 8 bits
  into an array of 256 elements or more.
- **Any other index costs a comparison and a jump** each time it is used: four
  or five instructions for an index of 8 bits, and from six to twelve
  for one of 16. Leaving the check out where the
  compiler can see the index is inside, as in a `dotimes` up to the
  array's own length, is on the roadmap.

### Dividing by nought

**Decided.** It stops the program, as it signals an error in Common
Lisp. `floor`, `truncate`, `mod` and `rem` by a number that is nought go
to the routine where a program stops, which draws a 3 and the number
that was to be divided. It used to give 0 for numbers of 8 bits and
65535 for numbers of 16.

- **The check is in the routine that divides**, once for each width, and
  not at each division.
- **A division by a number known to be nought when the program is
  compiled stops the program** where it is come to, and is not refused,
  as an index known to be outside its array is not: a test may keep the
  program from it.
- **It is made wherever it is written**, whether or not what it gives is
  wanted, as reading an element of an array is.

### A number too big for its type

**Decided.** It stops the program. `+`, `-`, `*`, `ash` up, `incf`,
`decf`, `1+` and `1-` that come to a number their type does not hold go to
the routine where a program stops, which draws a 4. Arithmetic used to
wrap: 250 and 10 made 4 in a byte. Common Lisp gives 260, and a wrap is
seldom what was meant.

- **A wrap that is meant is written as Common Lisp writes it**, by
  keeping the low bits: `(logand (+ a b) 255)`, or
  `(ldb (byte 8 0) (+ a b))`, which is the same. Under a `logand` with
  a number known not to be below nought, `+`, `-`, `*`, `ash` up and the
  other `log` functions are the machine's own and are not checked,
  however they are nested: their low bits are the same whether or not
  they wrapped. The mask need not be the whole of the type:
  `(logand (+ x 1) 15)` goes round at 16. This costs nothing, and gives
  what the same form gives in Common Lisp.
- **Each step has to be a number of the type.** This is stricter than
  Common Lisp, which would give 7 for `(+ 12 (- x))` where `x` is 5 in a
  byte: here `(- x)` is below nought, and a byte holds no such number, so
  the program stops, unless `x` is known when the program is compiled,
  when the 7 is worked out then. Declaring `x` a `(signed-byte 8)` gives
  7 either way. The
  program stops where Common Lisp would have gone on, and never goes on
  with a number Common Lisp would not have had.
- **What it costs.** After a sum or a difference of bytes without a
  sign, two or three instructions, which look at the carry. Four or
  five for 16 bits. With a sign, about eight, which compare the signs.
  One more or one fewer in a register is two. A product is by a routine
  that looks as it goes, and one of numbers with a sign calls another,
  so it is one call deeper than it was. The routine where a program
  stops, about 100 bytes, is in any program with one such check. Snake
  grew from 1467 bytes to 1491; the tests' programs by an eighth.
- **It is made wherever it is written**, whether or not what it gives is
  wanted, as a division is. Under a mask it is not made, wanted or not.
- **So far**, and all on the side of stopping:
  - only what is directly under the mask wraps: a `let`, an `if` or a
    call between the mask and the sum ends it, and so does a mask that
    is not a number known when the program is compiled;
  - `(ldb (byte 4 4) n)`, which takes bits above the lowest, checks what
    `n` is made of;
  - a number with a sign can be kept to 7 bits or 15 and not to all 8 or
    16, since the mask would be a number its type does not hold.

**Open.** Leaving the check out where the compiler can see that the
number stays inside its type, as the counter of a `dotimes` does.
`coerce` to a narrower type still cuts the number down without a word,
and to one of the same size with or without a sign reads the same bits
the other way.

### NIL where a number is used

**Decided.** It stops the program, with a 6 for why. A place that holds
a number or NIL holds a byte that says which, and where it is used as a
number without a test having found it one, the byte is looked at first:
three instructions. Common Lisp signals an error there, so a program
that is right in Common Lisp does not stop for it, but for where only a
number can be held, and where it is compared by `eq` with a number or
looked for by `member`, which take numbers so far: see "A place can hold
a number or NIL". It is looked at where it is worked out, and not where
it is added: `(+ x (return-from f 7))` stops for an `x` that is NIL,
though Common Lisp leaves before it adds.

What is only given on is not looked at: put in another variable, given
to a function, given back, or tested.

It was refused where the program was compiled, until the refusals came
to turn away programs that were right: a variable that a loop gives what
it pops and then tests, and the first of a list in a variable that is
used only where the list was seen not to be empty.

### NIL where a structure is used

**Decided.** It stops the program, with a 7 for why. The first of an
empty list of structures is NIL, as is what `nth` gives past the end and
what `pop` gives of an empty list, and a global variable that is to hold
a structure starts as NIL. Reading a field of it, or writing one, is an
error in Common Lisp, and there is nothing at NIL to read: so wherever a
field is read or written the structure is looked at first, which is a
call and four instructions. A field that is read and not used is still
read, since the program is to stop there. A structure that a test has
found is one is read as any other:

```lisp
(if (car xs) (s-f (car xs)) 0)
```

### Finding out why a program stopped

**Decided.** To find out why:

- The emulator's debugger can be set to stop when that routine is reached,
  with the program as it was at that moment.
- The compiler writes a map of the program: the address of every function
  and of every constant. With it, the return addresses on the machine's
  stack say which function the program stopped in, and what called it.

**Open.** Where on the screen the codes are drawn.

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
- **A sprite or a sound where `I` is set**: if it is a constant, or a
  number that is known, the compiler writes a long load of its address. If
  it is a variable, its two bytes go straight to the routine that follows
  a pointer, and no register that the instructions round it use is
  changed: not `V0` and `V1`. Anything else, which would have to be worked
  out there, is refused: it can be given to a variable outside the `asm`.
- **An instruction that fills a run of registers**, `LOAD` and the loads
  from `[I]` and from the flags, can't end the run at a variable, or begin
  it at one: which registers lie between is not for a program to know,
  since the compiler keeps variables where it likes. `(load x x)` fills
  the one variable. `V0` and `V1` can be filled, and what is wanted taken
  from them.
- **A skip** goes over one instruction of the machine's. Where what is
  written after it comes to several, as pointing `I` from a variable does,
  or an instruction that a number has to be put in a register for, it is
  refused. So is a skip that ends an `asm`: what it would go over is not
  written there.

**Open.**

- `(if (key-down-p key) ...)` as written sets `V0` and then tests it. The
  compiler could make it the one skip.

## Errors

A program that is refused should be easy to put right: the message says
what is wrong in the program's own words, and the editor goes to the place.

**Decided.** Every refusal is a Common Lisp condition of the language's
own, and never an error from somewhere inside the compiler. A mistake in a
program that surfaces as anything else, such as a type error in the
compiler's own code, is a fault in the compiler.

**Decided.** What every such condition carries:

- **the form** that is wrong, as it was written, before macros;
- **the definition** it is in, by name;
- **the place**: the file, and where in it;
- **what it is about**: the variable, the type, the function, as fits the
  kind of mistake.

**Decided.** What every message says, in this order:

1. **What is wrong**, naming the variable or function as the program names
   it, never a register, a label or a step of the compiler.
2. **Why**, where there is a why: what moved the variable, what is still
   borrowing it, which call in the loop waits and what it waits to do.
3. **What would put it right**, where the compiler can tell: move it into
   the call, declare the function inline, give the field a type.

```
In TOTAL: XS is used after it was moved.
  It was moved here:  (keep (move xs))
  It is used here:    (car xs)
  Nothing can use XS after KEEP has taken it. Borrow it instead, by taking
  out the MOVE, if KEEP's parameter doesn't have to be owned.
```

**Decided.** The classes. All are under one, `xo-lisp-error`, which is a
Common Lisp `error`, so a program can be compiled with one handler for all
of them. This is the list as the design stands, and it grows with the
compiler:

| Class | Refused because | Carries as well |
| --- | --- | --- |
| `malformed-form` | a form is not written as the language has it | what was expected |
| `unknown-name` | a variable or function is not defined | the name |
| `type-mismatch` | a value is not of the type wanted | both types |
| `used-after-move` | a variable is used after it was moved | the variable, where it was moved |
| `borrow-conflict` | something is changed, moved or freed while it is borrowed | the variable, the borrow |
| `move-missing` | an owned parameter is given a value without `move` | the variable, the parameter |
| `borrow-outlives` | a borrow would outlast what it borrows | the variable |
| `recursion` | a function could be entered while it waits | the loop of calls, the call that waits, and why |
| `calls-too-deep` | the longest chain of calls is more than the machine holds | the chain |
| `not-constant` | a number that goes into an instruction is not known when compiled | the form |
| `too-many` | a limit of the design is passed: arguments to a function whose value is taken, functions of one type, sprites in a font | the limit, and the count |
| `too-big` | the program, or a group kept together, doesn't fit | the sizes |
| `missing-character` | a string has a character its font lacks | the character, the font |

Mistakes inside an `asm` form are found by the assembler, whose own
condition is not one of these. It is wrapped in one that is,
`bad-assembly`, which carries the assembler's condition as its cause along
with the form, the definition and the place, so that one handler still
serves for everything.

**Decided.** One mistake stops one definition, not the compiling of the
file. The others are still compiled and their mistakes reported, so that a
file can be put right in one go.

### Going to the place

**Decided.** The definitions of a program, `defun`, `defstruct`,
`defsprite` and the rest, are Common Lisp macros of the language's own, in
a package of its own, and a program is a Lisp file of them. Compiling that
file in the editor, or one definition in it, compiles the program, and what
is refused comes back as the notes of the Common Lisp compiler: in Slime the
place is marked in the file, and the list of notes goes to each.

- **A mistake found in one definition** is reported at the very form that
  is wrong, inside the definition: the `(car xs)`, and not only the `defun`
  around it. The host compiler knows where each form it read came from, and
  a macro can say which of them an error is about.
- **A mistake that takes the whole program to find**, such as recursion, a
  chain of calls too deep, or a type that doesn't agree between two
  functions, is looked for each time a definition is compiled, against
  everything defined so far. It is reported at the definition that brought
  it about, and names the others. So it turns up when the function that
  closes a loop is written, with the editor on it.
- **A name that is not defined yet is not a mistake yet.** Two functions
  that call each other can't both come first. A call to a function not yet
  defined is kept, and the definitions that made such calls are looked at
  again when the function is defined. If it never is, `unknown-name` is
  reported at the form that builds the ROM.
- **What can only be known at the end**, such as that the whole program
  doesn't fit, is reported at the form that builds the ROM, and the message
  gives the file and the place of each definition it names. Each definition
  records those when it is compiled.

Tried in SBCL, the host Lisp used here, when a file is compiled: an error
signalled by a macro is reported at a form inside the one being compiled
when the macro names it, and a macro can record the file and the place of
the form it is expanding. A form from earlier in the file can't be pointed
at later in that way, which is why what is found later carries the place
itself. Not yet tried in Slime.

**Open.** Going from a name in a program to its definition, as the editor
does for Common Lisp's own.

**Open.** Warnings, for what is allowed but likely a mistake.

## Testing

**Decided**, all of this section.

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
| **Is refused** | compiles a program that must not compile, and checks the reason | the borrow checker, types, recursion, limits |
| **Makes this code** | looks at the assembler forms that come out | what is promised about the code itself |
| **Leaves memory as it was** | checks the heap after the run | leaks, and frees done twice |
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
of its tests are programs that must not compile. Every class of condition
under "Errors" has at least one test that brings it about. Each checks the
class of the condition and what it carries, such as which variable it
named and which form it points at, not only that something failed:
a use after a `move`, a change to what is borrowed, a loop of calls in which one waits,
a sprite of the wrong kind.

**Makes this code.** Kept for what the design promises about the code and
not only its result: a tail call is a `JP`, an `if` whose test is known
leaves one branch, a call to an inline function has no `CALL`, `draw` of a
six-row sprite is three instructions, a program of one plane has no `PLANE`.
These check a property of the output, such as that no `CALL` is in it, and
not the output byte for byte, which would break at every improvement of the
compiler. (The record of what every test's program compiles to, in
`roms.sexp`, is another thing: it is there to show what a change altered,
and is written again when the output is meant to change.)

**Leaves memory as it was.** After a run, everything allocated should be
free again. Other tests of this kind: a tail call that goes round a
hundred thousand times and must finish, and a program that must run out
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

- **Each of the ten core forms**, alone and with the others.
- **Each rule of ownership**, by a program that keeps it and runs, and by
  one that breaks it and is refused.
- **Each type of number**, at its edges: stopping where it is passed,
  wrapping under a `logand`, carrying from the low byte to the high, comparing signed numbers either side of nought.
- **Calls of every kind**: by name, through a value, tail calls, a chain as
  deep as the machine holds and one deeper that is refused, recursion of
  each shape that is refused, loops of tail calls through several
  functions, and a function that is copied down.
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
- A way for a test to read the heap of a program that has
  run, which the map the compiler writes gives the addresses for.

## What exists

- `chip8:assemble`, which the compiler produces forms for.
- The emulator and its debugger, to run and step through what is compiled.
- A first compiler, the system `chip8/lisp`, in `src/lisp/`.
  `(xo-lisp:compile-program forms)` takes a list of definitions and gives
  the bytes of a ROM; `tools/xo-lisp.lisp` does it for a file. The program
  begins in `main`, and ends when `main` returns.
- Its tests, in `tests/lisp/`, which are tables: programs that are
  run with no window and must leave a value, a heap of a given size or a
  screen, and programs that must be refused with a given condition.
  Apart from those, every program a test compiles is compared byte for
  byte with what it compiled to when `tests/lisp/roms.sexp` was written, so
  that a change meant to leave the compiler's output alone can be seen to.
  After a change that is meant to alter it, or after a test that compiles
  a program is added, taken out or given another name, with the system
  `chip8/lisp/tests` loaded, `(xo-lisp/tests:record-roms)`
  writes the file again, and its diff shows which programs changed.
- `examples/snake.lisp`, a game written in it.
- `examples/swarm.lisp`, another, whose bugs and shots are structures in
  lists on the heap.

### What the compiler does

- The ten core forms and the macros on them, `&optional` and `&key`, inline
  functions, `defmacro`, `defconstant`, `defvar`.
- The four integers, worked out and checked; arithmetic that stops the
  program past its type, and wraps where it is asked to;
  multiplication, division of numbers without a sign, shifts by a constant.
- No recursion, with the loop shown; tail calls as jumps, with their
  arguments moved all at once; the count of calls against sixteen.
- Every variable in a register or at a fixed address.
- Functions with a name kept as values, `#'name`: in a variable, given to
  a function, or in a field of a structure, and called with `funcall`. A
  field of the type `(function (shape) (unsigned-byte 8))` in the structure
  `shape` holds a function to call with the structure itself.
- **Closures that capture numbers**, the first of the three steps under
  "Closures". A `lambda` that is kept, in a variable, a field, a global
  variable or a list, given to a function that is not inline, or given
  back, is a function of its own. If it uses a variable of where it was
  written, the number or boolean in that variable is copied into a block
  on the heap when the `lambda` is come to, and the value is a pointer to
  the block. It is owned, lent, moved and freed as a list is, and called
  with `funcall`. `setq` on what was captured changes the closure's copy,
  and is refused with `changed-capture` where the variable is used outside
  afterwards. So is the other way round: a variable a closure copied that
  is given a new value outside afterwards. A `lambda` that captures nothing is a plain function, as
  `#'name` is, and takes no memory. An inline function that passes on a
  `lambda` it was given makes a closure of it there.
- The heap: a free list for each size, the pointer that moves up, and the
  halt when memory runs out, which draws the size that was wanted. An
  index outside its array halts there too, and a division by nought.
- Cons cells and lists, structures, arrays of numbers, quoted lists of
  numbers as constants in the ROM.
- Ownership and borrowing: `move`, `owned`, `mutable`, the freeing put in
  where an owner's scope ends, and the refusals `used-after-move`,
  `move-missing`, `borrow-conflict` and `borrow-outlives`.
- `asm`, and the machine functions written with it: the screen, the keys,
  the timers, `buzz`, `random` and `exit`.
- `defsprite`, with the kind of a sprite in its type.
- **Every definition's mistakes in one go**: `xo-lisp:check-program` gives
  them all back, one mistake stopping one definition.
- **The editor**, as "Going to the place" has it. In the package
  `xo-lisp-user`, `defun`, `defvar`, `defstruct`, `defsprite` and the rest
  are macros, and a program is a Lisp file of them between `(defprogram
  name)` and `(build-rom "name.ch8")`. Compiling the file, or one
  definition, checks the program as it stands and reports what is refused
  as an error of the Common Lisp compiler at the form that is wrong; a
  function not yet defined waits; recursion is looked for at each
  definition; loading the file writes the ROM. Tried with SBCL's
  `compile-file`, whose notes name the inner form. Not yet tried in Slime.
- A function given to an inline function, as `#'name` or a `lambda`, is put
  in place where it is called. `mapc`, `reduce`, `mapcar` and the other list
  functions are inline functions in the library.

### What it doesn't do yet

- **Code kept in high memory and copied down.** A program whose code passes
  4K is refused. Data can lie anywhere.
- **The rest of closures.** Each of these is refused, and the message
  says so:
  - A closure that captures a list, a structure, an array or a function:
    the second step. Numbers, booleans and sprites are captured.
  - A plain function, `#'name` or a `lambda` that captures nothing, in a
    place that a closure can come to: the third step. It is found once the
    types of the whole program are worked out, so it is refused wherever
    the two meet: in a variable, a field, the two branches of an `if`, or
    two calls of one function.
  - A variable that two closures capture and one of them changes, and a
    closure that changes its copy in a loop that makes the closure again.
  - A closure that uses a variable of a `lambda` that is kept and is
    further out than the one it is written in. Binding the variable in the
    `lambda` between them is taken.
  - A closure that uses a function its inline function was given, a
    captured variable named in an `asm`, and a `return-from` or `go` out
    of a `lambda` that is kept.
  - A function kept as a value that takes `&optional` or `&key`, or that
    keeps what it is given with `owned`, as before.
- **A closure whose environment is in fixed memory.** A closure that is
  only lent to a call is made on the heap and freed after the call, like
  any other.
- **Saying which places were made wide**, for whoever asks.
- **A variable given a new value in a loop that makes a closure of it.**
  A new value given after the `lambda`, as the definition is read, is
  refused. One given earlier in a loop's body, the next time round, or
  anywhere else a `go` comes back to, is not: a closure kept from before
  goes on with the number it copied, where Common Lisp would see the new
  one.
- **Going from a refusal found later to its place.** A mistake in an
  earlier definition that only shows once a later one is written is reported
  at the later one, and names the earlier definition and its file, but not
  the line.
- **Strings, fonts and text; sounds made with `defsound`; `store-decimal`,
  `save-flags` and `load-flags`.**
- **Structures stored in an array**, and arrays of anything but numbers.
- **A type that can own itself**, such as a tree: it is refused.
- **Division of numbers with a sign.**

### Right programs that are refused

**Decided.** A program that would give another answer here than in Common
Lisp is refused, and never run to give the wrong one. But a refusal of a
program that is right is the compiler's shortcoming and not the
program's, and it is listed here until it is lifted, with what it is
refused for and what would lift it. A refusal that is added goes on this
list, or it is of a program that is wrong.

**Decided.** The situations the checkers of types and of ownership meet
are kept as a catalogue of small programs, `tests/lisp/catalog.lisp`:
each is accepted, or refused because it has to be, or refused by a rule
of the language, or refused though it need not be, with why; and one
that is accepted and wrong is kept there until it is put right. What an entry says Common Lisp gives is checked by
running it as Common Lisp. A situation that a review finds goes there.
`(xo-lisp/tests:catalog)` prints it.

A closure copies the numbers it captures, and a copy and the variable can
come apart. Every program refused with `changed-capture` is right in
Common Lisp. Where the closure can't outlast the function that made it,
there is no need of a copy: the closure can use the variable itself, which
has one place for the whole run, and nothing that is owned or freed
changes.

| What is refused | Is the copy needed | What lifts it |
|---|---|---|
| A closure given straight to a call, that changes a number used outside afterwards, or uses one given a new value afterwards | No | A closure that is lent uses the variable itself: the next thing to be built |
| The same of a closure kept in a variable that never leaves the function, a loop's included | No | A closure that stays in its function uses the variable itself: built after that |
| The same of a closure that leaves the function: given back, or put in a global variable or a structure that outlasts it | Yes | A place on the heap that the function and the closure both hold. One value has one owner, so this is put off; a global variable does in its place |
| A number that two closures capture and one changes, whatever the order they are made and used in | Only where one of them leaves the function | The two rows above lift most of it |

And these, which are steps not yet built and not a copy in the wrong
place:

- A closure that captures a list, a structure or an array, or a function.
- A plain function put where a closure can be.
- A `lambda` that uses a variable from two `lambda`s out.
- A `funcall` of what a call gives back, with no type written for it.
- An `incf` or `decf` of part of a list or a structure, where the amount
  or a later part of the place gives the variable that holds it another:
  what the variable held is kept for the place while the rest is worked
  out, and the variable can't be given a new value then. For a global
  variable in a place that a function of the program sets, that goes by
  what the functions called there could do, on any
  path through them, whether or not they do it: one that gives the
  variable a new value in a branch it doesn't take counts, and so does
  assembly, and a call through a value if any function kept of that type
  does it.
- An `incf` or `decf` of a place that a function of the program reads or
  sets, where the function keeps an argument (`owned`) and the argument
  is a list made there: it is made once, as Common Lisp makes it, and one
  list can't be kept by the setter and still read. Bind the list to a
  variable first.
- A value for a parameter that is left out, that uses a parameter before
  it: `(defun more (a &optional (b (+ a 1))) …)`. The value is worked out
  where the call is, and sees nothing of the caller. It used to see the
  caller's variables, and gave a wrong answer where one had the name.
- A `let`, a `let*`, a `dotimes`, a `dolist` or a `do` that binds a
  variable with the name of a global variable, one that `defvar` or
  `defparameter` defined, before it or after; and a parameter, of a
  function or of a `lambda`, with such a name. That holds for every form
  the compiler comes to, and so for every one that can run: a form that
  is dropped before then, such as a clause of a `cond` after one of `t`,
  or the value of a parameter that no call leaves out, is not looked at. In Common Lisp the global
  variable itself has the new value for as long as the forms run, in
  every function they call, and has its old one again afterwards. It
  used to be a variable of the function alone, which the functions it
  called did not see, and that gave another answer. What comes with the
  language has variables of its own, and is not held to this. What would
  lift it is on the roadmap, under "A global variable that is bound".
- A `case` with a key that is not a whole number: a symbol, a keyword,
  a character, or anything else that can be written. In Common Lisp the
  keys are what is written, not worked out, so such a clause is for that
  very thing and never for a number. Here a symbol used to be read as a
  variable and compared, which gave another answer, and `:otherwise` was
  taken for `otherwise`. It is refused, since it is most often a
  mistake: the name of a constant, which would not stand for its number
  in Common Lisp either. `(nil)` and `(t)` as keys, for a key that is a
  number or NIL or is true or false, are right and are refused too:
  they are not built, and `if` or `cond` does as well.
- A clause of a `case` for whatever is left, `t` or `otherwise`, that is
  not the last, and a clause of a `case` that is no list: Common Lisp
  warns of each and goes on.
- A number or NIL where more is needed than is built: see "A place can
  hold a number or NIL" above. A number of 16 bits or NIL; a number or
  NIL captured by a `lambda` that is kept, or given by a function that
  is kept as a value, or taken by one in a parameter it does not
  declare.

The first of an empty list of numbers, `(car nil)`, is NIL, and so is
what `pop` and `nth` give past the end: see "The first of an empty list".

### Where it differs from the design, or adds to it

These were settled in the building, and none has been agreed:

- **A constant in the ROM is told from the heap as the program runs**, by
  comparing the pointer with where the heap begins, where the design says
  the compiler knows. It lets a quoted list go wherever a list goes, and
  costs a few instructions in each routine that frees.
- **`(move x)` leaves `x` holding NIL**, so that freeing `x` afterwards is
  harmless. The compiler leaves the freeing out where it can see that the
  variable was moved.
- **A function may give back part of what it was lent**, as `(cdr xs)`. The
  value then borrows from the arguments of the call.
- **A borrow lasts as long as the variable that holds it is in scope**, not
  until its last use.
- **Putting a number where a number was is no change that a borrow
  forbids.** A field that is a number, the first of a cell of a list of
  numbers and an element of an array can be given a new value while
  something else borrows from the same list or structure: nothing is
  freed, so what was borrowed points at what is still there. So the
  structures of a list can be changed while the list is gone along:

  ```lisp
  (dolist (bug *bugs*) (incf (bug-x bug)))
  ```

  A function that takes one as `mutable` can be called there too, if it
  does no more than that, itself or in what it gives it on to: which is
  known once every function has been looked at, so it is then that the
  call is refused if the function frees or cuts something. Anything
  that frees is still refused while something borrows: giving a new
  list to a field that holds one, cutting a list short, popping it.
- **A function that may change a global variable can't be called while
  something borrows from that variable.** What each function gives a new
  value, changes, pops or moves among the global variables is noted, with
  what the functions it calls do, and a call is refused if what is lent to
  it, or held by a variable in scope where it is made, is part of one of
  those. So is giving part of a global variable to a function to change,
  if that function borrows from the variable by name while it changes what
  it was given. Putting a number where a number was frees nothing, and is
  no change in this sense, whether it is done to the variable by name or
  by a function it is given to: a score can be kept in the structure whose
  list is being gone through. It is worked out for whole functions, so a call is
  refused even if the function would only change the variable on a path it
  doesn't take, or after it is done with what it was lent; and adding to
  the front of a global list counts as changing it, though nothing is
  freed. A global variable is one thing in this: if a structure holds two
  lists, a function that empties one can't be called while the other is
  gone through. Two global variables can be.
- **A call moves what the function called moves.** A function that moves
  out of a global variable, itself or in something it calls, and may
  leave the variable empty when it returns, counts as a move of that
  variable where it is called: reading the variable after the call is
  refused as reading it after `(move *g*)` is, until something new is
  put in it. A function that reads a global variable before putting
  anything in it, itself or in something it calls, can't be called
  while the variable is moved. So a variable that was moved is not
  read, by the function that moved it or by any other, and a program
  gives what it gives as Common Lisp, where `(move x)` is only `x`. A
  function that puts something in a global variable on every way
  through it fills the variable: the variable can be read after the
  call, though it was moved before. It is worked out for whole
  functions, as what a function changes is, but in the order things
  are done in them: a function that fills the variable and then reads
  it needs nothing of its caller. A function kept as a value counts as
  every function it might be. A function that ends by calling itself
  can't have moved a global variable that it reads the next time
  round, as a loop can't; it fills what it fills on every way through
  it that ends without that call, unless it moves the variable on a
  way that goes round, when it is taken to leave it moved. Functions
  that end by calling each other leave moved what any of them does,
  and what they fill is not always known: it can depend on which of
  them is called first.
- **A variable moved in a loop has to be filled before it is read
  again.** It holds nothing the next time round. That is refused where
  something reads the variable, once the loop has gone round, before
  anything new is put in it: at the top of the loop, after the loop,
  or in a function that is called. A loop that fills the variable at
  the top and moves it after is taken. Moving the variable again,
  pushing on it, popping it and testing whether it is empty all read
  it: a loop that fills the variable only when it finds it empty is
  refused, since the variable would be empty every time, where Common
  Lisp still has the list. It is worked out by the order things are
  written in and not by what numbers are, so a variable filled on one
  side of an `if` is not known to be filled. A label that is only come
  to from below it, as the body of a loop that is entered at its test,
  is taken as a loop is: whatever is moved where the jump back is made
  may be empty there, and no global variable is known to have been
  filled. A `go` that comes back to a label by a way that does not
  pass the label, as a `tagbody` written by hand can, brings what it
  has with it: a variable that may be empty where the `go` is may be
  empty after the label, and unless the variable is one that is moved
  at or after the label, and so watched there, the `go` is refused,
  whatever follows the label. A global variable that such a `go`
  brings with nothing put in it counts as one the function uses. A
  loop that the program
  never comes to, as one after a `return-from`, is checked as if it
  did.
- **Nothing an argument borrows from may be changed by a later argument of
  the same call**, nor what a variable of a LET borrows by the value of a
  later variable of that LET.
- **`coerce` makes one kind of integer of another**, with the type quoted.
  Numbers of 8 and of 16 bits are never mixed without it.
- **A number of 8 bits in a cons is in the second byte of its slot.**
- **V2 to VB hold variables, and VC, VD and VE are for working in.**
  Variables that don't fit, and global variables, are in the 240 bytes below
  the program that the fonts leave free.
- **A function kept as a value is a number, and a call through one goes by
  a function the compiler writes**, where the design has a table of jumps
  for each type of function. For each type that is called through a value
  the compiler writes one function, which compares the number with that of
  each function of the type the program keeps and calls the one it is, as
  its last thing. So nothing else had to change: where the arguments go,
  what is lent and what may be changed, how deep calls nest, and that
  nothing is entered twice are all worked out as for calls by name. It
  costs a few instructions for each function of the type, where a table
  costs the same for any number. What follows from it:
  - The type of what is called has to be known where `funcall` is written,
    so a variable or parameter that holds a function has its type declared.
  - A call through a value may reach any function of its type that the
    program keeps anywhere. So a function kept as a value can't itself call
    through a value of its own type: that would be recursion. As its
    last thing it can, if what the type gives back is a number: not a
    pointer, and not nothing, for the value of a call through a type
    that gives nothing back can't be what a function gives.
  - The functions of one type have to agree on what they give back: all
    something new, or all part of what they were lent.
  - A type that gives nothing back holds a function that gives a value
    too, as a parameter declared so does: the value is never looked at,
    and if it is something the function made, it is freed. Such functions
    need not agree on what they give. The value of a call through that
    type can't be used. What is not built of it:
    - Which a function is kept as is settled where it is first put or
      called, so a variable that is called for its value can't then be
      put where nothing is given back; a variable that isn't can.
    - What a call through a value gives is settled by the call: a
      function that such a call gave back can't be put where nothing is
      given back, where one that a call by name gave back can.
    - A call of a function that gives something, through a type that
      gives nothing back, is not the last thing of the function that
      makes it, and takes a return address more than other calls through
      a value.
  - A program can keep 255 functions as values.
  - A function that calls through a value of a type the program keeps
    nothing of is refused only if the program can come to call it.
  - If any function of a type changes what it is given, with `mutable`,
    then a call through a value of that type may change it.
  - A variable that holds no function is NIL. Calling it is not checked: it
    calls the function of its type that was kept last.
- **How closures were built**, where the design left it open:
  - *The block.* One byte that says which function, with the number a
    plain function has as a value, and then what was captured, in the
    order the `lambda` first uses it: a byte for a number of 8 bits or a
    boolean, two for a number of 16 bits or a sprite.
  - *How wide a place is.* A type of function has a fourth part that the
    program never writes and no message shows, which says whether it is a
    pointer. Each time a type is written it starts unknown, two types that
    are unified share it, and a `lambda` that captures something makes
    its own wide. What is still unknown when the types are settled is
    narrow. So the fields of a structure are laid out when the ROM is
    made, not when `defstruct` is read. A program with no closure is
    compiled to the bytes it was.
  - *The call.* A call through a value is written to the function that
    picks among plain functions, as before. When every definition is
    converted, each call whose type turned out wide is turned to a second
    function for the type, which reads the byte from the block, and calls
    the `lambda` it names with the pointer as its first argument. A
    function that picks and that no call is left for is not written.
  - *Freeing.* The closures of one type are all as big as the biggest of
    them, as the arrays of one type are of one size, so that a closure is
    freed by its type alone and no size is kept in the block. A small
    closure of a type that has a big one wastes the difference.
  - *What is captured* is found as the body of the `lambda` is converted:
    a name that is no variable of the `lambda` and is one of where it was
    written. The body is converted where the `lambda` is come to, as a
    function of its own, so a `lambda` is kept wherever it is not put in
    place: as an argument of `funcall` or of an inline function that only
    calls it.
  - *The check of a captured number that is changed* looks, from the
    `lambda`, at what is worked out after it in the definition, to the end
    of the form that binds the variable: any use of the variable there, a
    reading or a new value, is refused. The two branches of an `if` are
    told apart. Where a loop comes back to the `lambda` and the variable
    was bound outside the loop, it is refused too.
  - *A captured number given a new value outside* after the `lambda` is
    refused in the same way, which the design did not ask for: without it
    a closure that only reads would quietly go on with the old number. The
    step of `dotimes` is not counted. Common Lisp leaves open whether each
    time round of a `dotimes` has a variable of its own, and here a closure
    made in the loop has the number of its own time round; where a Common
    Lisp has one variable for the whole loop, a closure kept past its time
    round gives another answer there. The variables of a `do` are bound
    once, so its steps are counted.
  - A closure given to a function where it is written is owned by a
    variable of the compiler's for the call, and freed after it.
  - A closure can be in a list. It can't be in an array, which holds
    numbers.
  - A variable that holds no closure is NIL, and calling it is not
    checked, as with a plain function.
- **What an inline function declares of a function it is given holds for
  each call of it.** The function is put in place of the `funcall`, so
  there is nothing to check but the call: its arguments are held to the
  types declared, and what it gives to the type declared, whether the
  function is a `lambda`, has a name, or is passed on by another inline
  function. What follows from it:
  - A macro or a form of the language, such as `push` or `and`, is no
    function and can't be given as one, as in Common Lisp: a `lambda` that
    uses it is given.
- **A form of the language is one that has to be.** `if`, `let`, `setq`,
  `block`, `tagbody`, `quote`, `function`, `lambda`, `declare`, `the`,
  `move`, `asm` and the like do what no function could. Everything else is
  a function: it works out each of its arguments, once, and can be given
  as one. Where the compiler writes a function as a macro, as it does
  `1+`, `first` and `list`, or converts it itself, the definition says
  that it is a function all the same. Three are converted by the compiler
  because something of the call has to be known when the program is
  compiled: `coerce` and `make-array` take a type, written out, and
  `make-array` a size; `funcall` puts a `lambda` or an inline function in
  place. What `defstruct` makes are functions too.
  - The value of a function declared to give none can't be used. It is
    refused wherever a value is wanted, which includes the last form of a
    function, the value of a `return`, and the first form of a `prog1`,
    even where that value is then dropped: a value is written after it.
  - A `lambda` takes only parameters that are always given.
- **The list functions are inline**, since that is how one definition
  serves lists of every type.
- **`array-length`** gives the size of an array, which is in its type. It
  is a function: its argument is worked out, for whatever that does, though
  the size is known when the program is compiled.
- **The value a parameter has when it is left out is worked out where the
  call is written**, so it can't be made from the parameters before it, as
  it can in Common Lisp: `(defun f (a &optional (b (+ a 1))) ...)` is
  refused.

An index outside its array stops the program: see "An index outside its
array".
