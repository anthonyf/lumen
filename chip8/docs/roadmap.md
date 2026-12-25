# XO-Lisp: what is to come

What is wanted of the language and has not been started. What the compiler
does today, and what of the design it leaves out, is at the end of
[lisp-design.md](lisp-design.md), under "What exists".

## Maps

A map from keys to values, as a hash table is in Common Lisp. The language
has arrays, lists and structures to build one from, and no library that
does.

It has to be light: a ROM has a few kilobytes for everything, and the heap
has free lists by size. What is to be thought through:

- **How it is kept.** The lightest is a table of a fixed size in one array,
  with the key hashed to a place and the next free place taken when that one
  is full. Nothing is allocated for an entry, and nothing is freed until the
  table is. A table that grows means allocating a larger array and putting
  every entry in again, and the heap has no room to waste on that.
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

## Later

- **An editor in the browser** that compiles XO-Lisp and plays the ROM in
  the emulator.
