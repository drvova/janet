# janetc

An ahead of time compiler for Janet, written in OCaml. It turns a program into an executable
that does not need Janet to be installed. The functions of the program and those of the core
library are machine code instead of bytecode.

    make janetc
    build/janetc program.janet -o program
    ./program some arguments

Building needs OCaml 4.13 or later with dune (`apt install ocaml-nox ocaml-dune`). Compiling a
program needs a C compiler, and the source and build directories of Janet.

The program needs a `main` function, which gets the name of the executable and the arguments. As
with jpm, the top level of the program runs while compiling: only `main` and what it uses end up
in the executable, with the values they have at that time.

Options: `-c` writes the C code instead of compiling it, `--cc` and `--cflags` choose the C
compiler and its flags, `--build` names a different build directory of Janet, and `--core` writes
the C code for the core library, which `make janetc` uses.

## How it works

1. `runtime/frontend.c` runs the top level with Janet itself, which expands all macros. It writes
   an image of `main`, and the bytecode of every function in the image.
2. `src/` is the compiler proper. `dump.ml` reads the bytecode, `bytecode.ml` decodes it to an
   OCaml type, `numbers.ml` finds the slots that certainly hold numbers, and `emit.ml` writes a C
   function for each Janet function.
3. The C compiler makes an executable from that, `runtime/runtime.c`, the core library in C, and
   `libjanet.a`.

A compiled function works on the same stack frame as the interpreter, and stores the position in
the bytecode whenever control leaves it. The two can therefore take over from each other: the
interpreter still runs the instructions that switch fibers or raise errors, and everything in
functions with a breakpoint. Stack traces, the garbage collector, tail calls and fibers do not
know the difference. `JanetNativeCode` in `janet.h` is the interface.

Numbers are the exception: they stay in C variables, and go to the stack frame when something else
can look at it. A function with a loop can get two versions. The first assumes that operands of
arithmetic are numbers, and goes on in the second, general one when one of them is not.

The output is C without anything specific to a processor, unlike the `-g` flag of Janet, which
only makes x86-64 code. That flag makes faster code because it sees how a program behaves.

## Limits

- Functions created while the program runs, by `eval`, `compile` or `unmarshal`, are
  interpreted. So are functions in threads other than the main one.
- Native modules cannot be linked into the executable yet.
- A debugger can see an old number in a slot whose value is not needed any more.
- The sign of NaN, which only shows in its text, can differ from the interpreter.

## Tests

`make test-janetc` compares programs in `test/programs` with what the interpreter does, and runs
the test suites of Janet with a core library that janetc compiled.
