# C functions

An `extern` declares a C function. The assembler makes a wrapper with the
System V AMD64 calling convention.

```stack
extern c.add (int, int) (int) "add"
```

- Arguments and the result of type `int`, `ptr`, `bool` or `float` are
  implemented. In C, `int` maps to `int64_t`, `ptr` to `void *`, `bool` to
  `int64_t` containing `0` or `1` (not C `_Bool`), and `float` to `double`.
  Other types are undefined behavior. The assembler does not reject them.
- An extern with no result or one result is implemented. More than one result
  is undefined behavior. The assembler does not reject it.
- The first argument is the deepest stack item. The first 6 non-float
  arguments go in `rdi`, `rsi`, `rdx`, `rcx`, `r8` and `r9`. The first 8
  float arguments go in `xmm0` to `xmm7`. Other arguments go on the machine
  stack in source order.
- A `float` result comes from `xmm0`. Other results come from `rax`.
- The wrapper aligns `rsp` to 16 bytes before the call.
- The symbol must be printable ASCII without spaces or quotes. Many externs can
  use the same symbol.
- The type checker accepts all types. The assembler rejects bad symbols before
  it writes output.

The program has no C runtime startup. Do not use libc, thread local storage
or the stack protector in the C code. Every declared extern must be linked,
also when the program does not call it.

```fish
printf '#include <stdint.h>\nint64_t add(int64_t a, int64_t b) { return a + b; }\n' > add.c
printf 'extern c.add (int, int) (int) "add"\nfunc main () (int) in 40 2 c.add end\n' > add.stack
cc -c -O2 -fno-stack-protector add.c -o add.o
ar rcs libadd.a add.o
out/slc build add.stack -o add -L. -ladd
./add; echo $status
```

The last command writes `42`.

## Linking

`slc build` and `slc run` give `-lNAME` and `-LDIR` to `cc` after the object
of the program, in the order of the command line. They take no other linker
arguments. Put objects into an archive with `ar`, as above.

```fish
out/slc build app.stack -o app -Llibs -lfoo
```

For other linker arguments, for example `-Wl,...`, link the object of `fasm`
yourself:

```fish
out/slc -a add.stack -o add.asm
fasm add.asm add-stack.o
ld -z noexecstack add-stack.o add.o -o add
```

`cc` links shared libraries and libc when a library needs them. The program
still has no C runtime startup, so code that uses libc can fail. The runtime
gets its memory with `mmap` and does not move the program break, so `malloc`,
`realloc` and `free` of libc can be used next to `ptr.alloc` when `cc` links
libc dynamically. The tests check only these functions, not other parts of
libc. Do not mix the allocators: `ptr.free` rejects memory from `malloc`, and
`free` must not get memory from `ptr.alloc`. `make examples` links the raylib
example, but the tests do not run it.
