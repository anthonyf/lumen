# XO-Lisp: what is to come

What is wanted of the language and has not been started. What the compiler
does today, and what of the design it leaves out, is at the end of
[lisp-design.md](lisp-design.md), under "What exists".

## Nothing undefined when a program runs

The aim: a program the compiler takes can't go wrong as it runs except by
stopping, at a place the language names and for a reason it gives.
Running out of memory is one such, and an index outside its array and
a division by nought are the others. Everything else is either refused
when the program is compiled, or has one meaning that the language gives
it. No program can write over itself, read what was freed, or be left
running as something its source doesn't say.

Much of this holds already. What is freed can't be read again, which is
what the ownership check is for. Arithmetic that passes the end of its type stops the program. The
stack of return addresses can't overflow, since a function may call
itself only where that is a jump. What is left:

- **A check of an index left out where it isn't needed.** An index
  outside its array stops the program, and the check is left out for a
  constant index and for an index of a type too small to pass the end.
  It is still made in a `dotimes` up to the array's own length, and for
  any index the compiler could see to be inside by what it was compared
  with. A program written with care should pay little.
- **The empty list. Done, but for where NIL can't be carried.** `car`,
  `cdr`, `pop` and `nth` of an empty list give NIL, as in Common Lisp,
  and nothing is read; used as a number, or written to, the program
  stops. What is left: the first of a list of numbers of 16 bits, and
  one given to a variable that is declared a number, that an `asm`
  names or a kept `lambda` uses, or to a function that is kept as a
  value, can't be NIL yet, so those stop for an empty list where Common
  Lisp would go on.
- **NIL where a number is used. Done.** A number or NIL used as a number
  is looked at as the program runs, and stops it if it is NIL, as Common
  Lisp signals an error. It was refused before, which turned away right
  programs. A test still makes it a number at no cost.
- **A global variable read after a function moves out of it. Done.** The
  variable is empty then, where Common Lisp still has the list:
  `(car *g*)` gave NIL and not the element. A call now counts as a move
  of each global variable the function called may leave empty, and a
  function that reads a global variable can't be called while it is
  moved. A call that fills the variable again is seen too, which was
  refused before; and what such a call put in the variable was never
  freed when the caller gave it something new, which it is now. Left:
  it is worked out for whole functions, so a function that fills the
  variable on only one way through it is not known to have, though it
  read the variable only on that way; functions that end by
  calling each other are not always known to fill what they do; and a
  function that ends by calling itself, and moves the variable before
  it does, is taken to leave it moved though it fills it on every way
  out.
- **A variable moved in a loop. Done.** It had to be given something new
  before the loop went round, though it was filled at the top of the
  loop before anything read it. Now it is refused only if something
  reads it, once the loop has gone round, before it is filled: in the
  loop, after it, or in a function called. It goes by the order things
  are written in, so a variable filled on one side of an `if` is not
  known to be filled.
- **A label of a `tagbody` that is only come to from below it. Done.**
  What follows a label that nothing falls into, and that no `go` before
  it jumps to, was taken for what the program never comes to, though a
  `go` after it comes back to it. Nothing there was checked: a variable
  moved there was read after as NIL, and the compiler stopped with an
  error of its own if a variable was moved before. It is checked now,
  as the body of a loop is. Left: a loop the program never comes to,
  as one after a `return-from`, is checked too, and refused for what
  would be wrong in it.
- **Loops refused that are right.** The check of a loop goes by where
  things are written, and refuses some programs that Common Lisp runs
  as they are meant:
  - A variable of a `let` inside a loop, moved in a loop inside that,
    where the `let` is left by a `return-from` or a `go` forward: the
    outer loop is refused for a variable that is no longer there. The
    marks of such a variable have to be dropped where the jump leaves
    the `let`.
  - A `go` back to a label that does not pass the label, in a
    `tagbody` written by hand: the function counts as using each
    global variable the `go` brings unfilled, whether or not anything
    after the label reads it, and the `go` is refused for a variable
    that may be empty even if the label fills it at once.
  - A function that fills a global variable and then reads it in a
    loop entered at its test, called after the variable was moved out
    of.
  - A loop the program never comes to.
- **The time the check of loops takes.** A function with very many
  loops, each moving a variable of its own, takes long to check: 240
  of them take four seconds. No program that fits in a ROM is near
  that.
- **Changing the structures of a list while going along it.** A
  `dolist` over a list of structures can read each, and can't change
  one: `(dolist (bug *bugs*) (incf (bug-x bug)))` is refused, since the
  list is borrowed while it is gone along, and so is a function that
  takes each as `mutable`, a loop along the cells, and a `mapc`. Common
  Lisp takes them all. Changing a field that is a number frees nothing
  and moves nothing, so nothing that borrows from the list is left
  pointing at what is gone. `examples/swarm.lisp` moves its bugs by
  taking each out of the list and putting it in another, which frees a
  cell and takes one for every bug, every turn.
- **NIL where a structure is wanted. Done.** A field read or written
  through NIL, as `(s-f (car xs))` of an empty list of structures, read
  and wrote the machine's address 0. It stops the program now, as it
  signals an error in Common Lisp. Left: leaving the check out where
  the structure is known not to be NIL.
- **NIL in a field that is a structure.** A field whose type is a
  structure takes NIL, from `(make-o)` with no value for it or from
  `(setf (o-in x) nil)`, where Common Lisp signals an error: its type
  does not hold NIL. A test of the field then gives an answer where
  Common Lisp gives none. `(or null s)` is refused as the type of a
  field, so there is no way yet to say that NIL is meant.
- **A number that passes the end of its type. Done.** A sum, a
  difference, a product or a shift up that its type does not hold stops
  the program, as an index outside its array does. A wrap that is meant
  is written `(logand (+ a b) 255)` or `(ldb (byte 8 0) (+ a b))`, which
  give the same in Common Lisp and cost nothing here. Left: leaving the
  check out where the range of the operands is known, as it would be for
  an index; `coerce` to a narrower type; and that each step has to fit
  the type, where Common Lisp would carry a bigger number on to the next.
- **`asm`.** A form in assembly can do anything, and is outside the aim: a
  program that has none is what the promise is made to.
- **Tests** of each: `car` and `setf` of `car` of `nil`. Programs made at
  random, once there is a system that makes them, are the check on the
  whole: one that runs has to give what its forms give as Common Lisp,
  taken as a number of the type the program gives.

## Types that have others within them

**Begun.** Every type was its own: a number, a list of some type, a
structure, a function, true or false. NIL is let into several of them by
a rule of its own.

A hierarchy of types, as Common Lisp has: `nil` is a list, so that
`(typep nil 'list)` is true; a number is an integer of some width, and
all of them are numbers; a structure can include another (`:include`)
and be given where the other is wanted.

Done: a place can hold "a number or NIL", which is what `(when c 5)`, a
parameter left out, and a `dolist` that a `return` leaves all are in
Common Lisp. A place that is found to hold one is given a byte more,
which says which; a place that only ever holds a number costs nothing
more. See the design.

Still to do, of the number or NIL:

- a number of 16 bits or NIL, which is three bytes and more than a
  value takes anywhere so far;
- a variable that is given NIL by a `setq`, and a global variable, known
  not to be NIL from a test to the next `setq` of it: each is right now,
  and is looked at at every use, which the test could save;
- a number or NIL captured by a closure, held in a list or an array, and
  taken or given by a function that is kept as a value;
- an `if` whose test is `t` or `nil`, or a form that is known where the
  program is compiled, as `(> 2 1)`, which runs one arm only, and an
  `and` that is only tested, which holds nothing;
- a function that is only ever called for what it does, not made to give
  a number or NIL that nobody looks at.

After it: a structure that includes another, and `typep`.

## Maps

A map from keys to values, as a hash table is in Common Lisp. The language
has arrays, lists and structures to build one from, and no library that
does.

It has to be light. The machine has 64K of memory, and data and the heap
can lie anywhere in it, but code has to fit below 4K, and every routine a
map needs is code. The heap has free lists by size and never puts blocks
back together. What is to be thought through:

- **How it is kept.** The lightest is a table of a fixed size in one array,
  with the key hashed to a place and the next free place taken when that one
  is full. Nothing is allocated for an entry, and nothing is freed until the
  table is. A table that grows means allocating a larger array and putting
  every entry in again; the old array then goes on the free list of its
  size, where only another of that size can use it.
- **What a key can be.** Numbers of 8 and 16 bits to begin with, hashed with
  a shift and an exclusive-or. Strings wait for strings.
- **What an array can hold.** Arrays hold only numbers today, so a table of
  pointers needs arrays of pointers first, or two arrays side by side.
- **One definition for every type.** The list functions are inline so that
  one definition serves lists of any type. A map's functions would be the
  same, or a macro would write the functions for each type of map.
- **Ownership.** Looking a key up should give the value itself where it is
  a number. Where it is a pointer, what is given is lent, and the table
  can't be changed while it is held.
- **How it is written.** `gethash`, `(setf gethash)` and `remhash` as in
  Common Lisp, if they can mean the same.

## Association lists

A list of pairs, each a key and its value, with `acons` to add one and
`assoc` to find one. It is the lightest map there is, and enough for a
handful of entries: a first step before hashing.

It is to be built, and built so that it sits well with ownership, with
tests of each of these:

- **Who owns what.** The variable owns the list, the list its pairs, and a
  pair a value that is a pointer. Freeing the list frees all of it.
- **Adding.** `(setq table (acons key value (move table)))` moves the old
  list into the new one, as `cons` does today. A `push`-like form should
  say it shorter.
- **Finding.** `assoc` gives the pair, which is part of the list: it is
  lent, and the list can't be changed or given up while the pair is held.
  That is the shape the checker already refuses for a cursor into a list,
  so the tests are to show both that it is refused when the list is changed
  meanwhile, and that the ordinary uses are taken: look up, read, let go,
  then change.
- **Finding a number.** A form that gives the value itself, with one to
  give when the key isn't there, borrows nothing and needs no care.
- **Changing a value in place**, with `(setf (cdr (assoc ...)))` or a form
  of its own, where the list may be changed.
- **Taking one out**, which frees the pair and what it owns.
- **A pair needs a type.** A cons of a key and a value is not a list of one
  type of thing, which is what lists are today. A pair may want to be a
  structure of two fields, or the language a type for a cons of two types.

## Closures

A `lambda` that is kept: returned from a function, put in a variable or in
a field of a structure, and called later, with the variables it took from
where it was written.

**The first step is built**: a `lambda` that is kept and captures numbers.
What it does, what it refuses and how it was built are in
[lisp-design.md](lisp-design.md) under "What exists". The second step, a
closure that captures a pointer, and the third, a plain function in a wide
place, are not.

Two things come before the second step, since the first step refuses
right programs for want of them: a closure that is lent uses the variable
itself and copies nothing, and then so does a closure that stays in the
function that made it. The list of what is refused though it is right is
in [lisp-design.md](lisp-design.md) under "Right programs that are
refused".

The design is decided, in [lisp-design.md](lisp-design.md) under
"Closures": a closure passed down borrows what it captures and needs no
heap, and one that is returned or stored owns what it captures, in an
environment on the heap. What is marked decided below is written there in
full, with the order it is to be built in. What is to be thought through to
build it:

- **What a closure is in memory.** As the design has it, a block on the
  heap that holds the byte saying which function to call, and then what
  was captured. The value that is kept and passed about is a pointer to
  that block, of two bytes, so it comes back from a function as any
  pointer does.
- **One type, and the compiler says how wide. Decided.** There is one way
  to write the type, `(function (arguments) result)`, whether what is held
  captures anything or not: a program never says which. Each place that
  holds a function, a field, a global variable, the cars of a list, a
  parameter, starts as the one byte a function value is today. If a
  `lambda` that captures something can come to that place, it is two bytes
  there, a pointer to the closure's block. The compiler works that out for
  the whole program, as it works out whether a number is of 8 bits or 16.
  A program with no closures is compiled as it is today, byte for byte.

  What follows from it:
  - No program is refused for putting a closure where a plain function was
    meant: the place is made wide.
  - Two places that the same value can reach are as wide as each other.
  - How wide a place is says nothing of who owns what is in it. A closure
    is owned and lent as a list is: a field or a variable that keeps one
    owns it and frees it, and a parameter it is lent to does not. A place
    that is not wide holds no pointer, and has nothing to own.
  - The fields of a structure can't be laid out when `defstruct` is read,
    as they are now, since how wide a field that holds a function is isn't
    known until the types are worked out. Laying them out has to come
    after.
  - Nothing in the program shows that a place was made wide, and it costs
    a byte in every structure and a little at every call. So the compiler
    should say which places it made wide, for whoever asks.
- **A plain function in a wide place. Decided.** It is made a closure
  without being asked: a pointer to a block of one byte, in the data and
  never freed, with nothing captured. A closure is called with the pointer
  to its block as an argument the caller doesn't write, and a plain
  function takes no such argument. So that one call serves both, the
  pointer is passed in a place of its own that no written parameter uses:
  a plain function never reads it, and needs no second entry. If no such
  place can be kept, the compiler writes a few bytes for each plain
  function made a closure, which drop the pointer and jump to it.
  To be settled: which of those two it is, and how letting go of a closure
  tells a block in the data from one on the heap.
- **How it is called.** A call through a value picks among the functions
  of one type. A closure's function takes the pointer to its block as one
  more argument, which the caller doesn't write.
- **What goes in the environment.** Numbers are copied in. A pointer is
  moved in when the closure is kept, and the closure then owns it, so
  letting the closure go frees the environment and what it owns: one
  routine to free it for each `lambda`.
- **Changing what is captured. Decided, for now.** A number copied in is
  the closure's own from then on: `setq` on it inside the closure changes
  the closure's copy, which it keeps between calls, as a counter does, and
  changes nothing outside. So that no program gives a wrong answer without
  a word, one is refused where a closure, kept or only lent to a call,
  changes a number it captured and the variable is read outside
  afterwards: the two would no longer agree, and the message says so. A `lambda` that an inline
  function only calls, and neither keeps nor passes on, is no closure: it
  is put in place of the call, and changes the variable itself, as it
  does today. One that the inline function passes on to a function that
  is not put in place is a closure, though only lent to that call: it
  borrows what it captures, and needs no heap. One that is given back or
  stored is kept, and owns what it captures.

  Not built, and to come back to: a variable that a closure and what is
  outside it both see change, or that two closures share. That needs a
  block of its own for the variable with more than one owner, and so some
  count of who holds it, which the language doesn't have.
- **Ownership.** A kept closure is an owner like a list: it is moved,
  lent, and freed once. Calling it lends its environment for the call.
  A closure that borrows can't be kept, and the message has to say which
  variable it borrows and how to move it in.
- **Global variables.** A closure reaches a global by name, as a function
  does, and what it may change counts toward what its caller may change.
  A function that says which globals it changes, as a closure says what it
  captures, could make that check one of each function alone.
- **The cost.** Each call of a closure passes a pointer more, and each
  kept closure takes a block of the heap. Code is below 4K, so the routine
  to free an environment should be shared where the shapes are the same.
- **Tests** of each: a counter, a function that makes functions, a closure
  in a field of a structure called with that structure, one that owns a
  list and frees it, and each refusal with its message.

## A global variable that is bound

**Decided, for now.** A `let`, a loop or a parameter that binds the name
of a global variable is refused. Common Lisp gives the global variable
itself the new value for as long as the forms run, which every function
called from them sees, and the language can't do that yet. Refusing it
keeps what holds of every program that is accepted: it gives what it
gives in Common Lisp, so it can be checked against one. A program gives
the variable a value with `setq`, and puts the old one back, or has the
function that reads it take the value.

Two ways on from here were weighed, and neither is closed off, since no
program that is accepted comes to a form that binds a global variable:

- **Binding as Common Lisp does, perhaps later.** The `let` gives the
  global the value, runs its forms, and puts the old value back. This was
  built once, and is kept as a pull request that is not merged. It left
  refusals of its own that would have to go first: leaving such a `let`
  early; a global that holds a list, a structure, an array or a closure;
  a function that calls itself as the last form of the `let`; and a
  global given NIL anywhere, which is then a number or NIL in every
  `let` of it. It is not needed by a game of the size the machine holds.
- **The top level as one scope, set aside.** A `defvar` would be a
  variable of one scope round the whole program, and a `let` of its name
  only another variable that hides it. That is simple, and is how the
  variable is laid out already. But a program that binds one would then
  mean one thing here and another in Common Lisp, and the checks against
  Common Lisp would have to leave such programs out.

## Types as values

A type kept in a variable or given to a function, as it can be in Common
Lisp, where `(unsigned-byte 16)` is a list like any other:

```lisp
(declaim (inline widen))
(defun widen (x type)
  (coerce x type))

(defun main ()
  (let ((type '(unsigned-byte 16)))
    (make-array 4 :element-type type)
    (widen 200 type)))
```

Today the type that `coerce` and `make-array` take has to be written out
where the call is, because the compiler reads it to know what code to
write: `coerce` wants it quoted, and `make-array` takes it quoted or not.
Neither takes it from a variable. That is why the compiler converts those two itself, where
it would rather have them be functions like any other.

Common Lisp works a type out when the program runs. Here it would still
have to be known when the program is compiled: the size of everything is
fixed then, and nothing of a type is kept in the ROM. What is to be
thought through:

- **What can hold a type.** A constant, a variable that is given one
  quoted type and never another, and a parameter of an inline function,
  which is put in place where the type is known. A parameter of a
  function that is called has no one type to know.
- **What it is refused for.** A type that is worked out, chosen by an
  `if`, kept in a structure or a list, or given to a function that is
  not inline, with a message that says where the type stopped being
  known.
- **What it costs.** Nothing in the ROM: a variable that only holds a
  type takes no memory, and the code is what it is today.
- **What it frees.** With the type an argument like any other, `coerce`
  and `make-array` need no converting of their own for it. The size an
  array is made with is the same question, for a number.
- **Tests** of each: a type in a constant, in a variable and through an
  inline function, and each refusal.

## A game that shows the heap

Snake is the one example, and it does use the heap with no word of
freeing: a segment is made each move and the last is cut off. But it has
one list of one kind of thing, and nothing in it is handed from one owner
to another. A second example is wanted where that is the point: the ease
of making and letting go of things as a game runs, which is what other
languages for this machine leave to tables of a fixed size kept by hand.

It is to be a small game of surviving, of the kind where the player only
moves and everything else happens by itself:

- **The player** moves, and does nothing else.
- **Abilities** fire by themselves, each when its time has come round
  again. Which ones the player has is shown on or beside the player.
- **Enemies** come in from off the screen. Some run at the player and some
  shoot. A dot of a colour for each kind is enough.
- **Coins** are left where an enemy is killed, and are picked up by
  walking over them.
- **Levels.** At so many coins the game stops and offers three things to
  choose one of: a new ability, or one the player has made stronger.

What it should show of the language: enemies, shots and coins are each a
list of structures that grows and shrinks all the time; an enemy that is
killed is taken out of the middle of its list and a coin is made in its
place; a shot is made by one thing and ends in another; and none of it is
freed by hand. Where the checker refuses a first try at any of this, the
try and the message belong in the comments.

What is to be thought through:

- **Room.** Code has to fit below 4K. The game is to be built a piece at
  a time, moving and enemies and one ability first, with the size looked
  at after each, and the levels last if there is room.
- **How many things at once.** Every sprite is drawn by turning pixels
  over, so many things moving flicker and take time. The number of
  enemies and shots at once needs a limit, found by trying.
- **Taking one out of the middle of a list**, and going on along the
  list, is the shape the checker is strictest about. If it can't be
  written plainly, that is something to fix in the language first.
- **What the language lacks for it** is to be found by writing it, and
  each lack made a change of its own.

## A repository of its own

XO-Lisp and the emulator are in Lumen's repository, under `chip8/`, and
Lumen is a game engine: neither has to do with the other's purpose.
Everything under `chip8/` is to move to a repository of its own.

What the move has to settle:

- **How it reaches Lumen.** The machine, the assembler and the compiler
  (`chip8`, `chip8/lisp`) use nothing of Lumen. The window, the browser
  page and the gallery (`chip8/game`, `chip8/desktop`, `chip8/web`) are
  built on it, so the new repository needs Lumen from outside: as a git
  submodule, or fetched when it is built.
- **The history.** Whether the commits that touched `chip8/` go with it.
- **The checks and the page.** The tests run from Lumen's workflow, and the
  gallery is published from Lumen's Pages: both move, and the address of
  the page changes.
- **What stays.** Lumen's `setup.lisp` and its workflows stop naming
  `chip8`.

## Later

- **An editor in the browser** that compiles XO-Lisp and plays the ROM in
  the emulator.
