# Development

```fish
nix develop --command bash scripts/checker.sh --all
```

Run one stage with `--lexer`, `--parser`, `--preprocessor`, `--typecheck`,
`--io`, `--import`, `--ffi`, `--driver`, `--alloc`, `--stdlib`, `--format`,
or `--runtime`. Add `--no-build` to use the existing `out/slc`. `--ffi`, `--driver` and `--alloc`
also need a C compiler (`CC`, default `cc`). `--driver` and `--alloc` also need
`cc` and `ar` in `PATH`.

Runtime tests check that generated assembly contains only printable ASCII.

```fish
nix develop --command bash scripts/checker.sh --preprocessor --no-build -v
nix develop --command make test-lsp
nix flake check
```

Run the tests of the Nixvim module. `eval` evaluates the module and builds
nothing. `headless` builds Neovim and checks filetype, syntax, LSP, hover and visual `K`.
`NIXVIM` selects the Nixvim flake. Use the revision of your configuration:

```fish
env NIXVIM=github:nix-community/nixvim/<rev> tests/nixvim/run.sh eval
env NIXVIM=github:nix-community/nixvim/<rev> tests/nixvim/run.sh headless
```

The tests use `path:` of the repository, so untracked files are included.
Set `STACK` to use another reference of this flake.

`syntax` checks only `syntax/stack.vim` with the `nvim` of `PATH` (or
`NVIM_BIN`). `range` checks visual `K` (`lua/stackls/range.lua`) and `ghost`
checks the ghost stack hints (`lua/stackls/ghost.lua`) with a mock `stackls`
in the same Neovim. They build nothing:

```fish
tests/nixvim/run.sh syntax
tests/nixvim/run.sh range
tests/nixvim/run.sh ghost
```

## Build programs

`slc build` compiles a program to an executable. `slc FILE ...` is the same
as `slc build FILE ...`. The default output is `a.out`. Without an input
file, `slc` reads the program from stdin.

Two flags stop the build early:

- `-S` (or `--assembler`) writes the assembly to stdout, or to the file of
  `-o`. It runs no tool.
- `-c` runs `fasm` and writes the ELF object file. It does not run or look
  for `cc`. The default output is the base name of the input without
  `.stack`, with `.o`, in the current directory: `src/main.stack` gives
  `main.o` and `prog` gives `prog.o`. A base name that is only `.stack`
  keeps it: `.stack` gives `.stack.o`. With stdin, `-c` needs `-o FILE`.

`-S` and `-c` cannot be used together.

```fish
out/slc build main.stack -o main
out/slc main.stack -o main
out/slc -S main.stack -o main.asm
out/slc -c main.stack
ld main.o -o main
```

`-a` is removed: use `-S`. `--assembler` stays, so build scripts that must
work with an older `slc` (for example the `Makefile` with the tracked
`bootstrap/stack.asm`) use `--assembler`.

The driver works only on Linux x86_64:

1. It makes a new directory with mode `0700` in `TMPDIR` (or `/tmp` when
   `TMPDIR` is not an absolute path) and writes the assembly into it.
2. It runs `fasm` on the assembly. The output of `fasm` on stdout is
   discarded. Its errors go to stderr.
   With `-c`, the object stays in the directory until `fasm` succeeds.
   Then `slc` opens `OUTPUT` without truncation, checks the open file,
   truncates it and copies the object into it. Step 3 is skipped. When
   `fasm` fails or writes no object, an old `OUTPUT` does not change.
3. It runs `cc -nostartfiles -no-pie OBJECT LINK... -o OUTPUT`. `LINK` has
   each `-lNAME` and `-LDIR`, in the order of the command line. A relative
   `OUTPUT` gets the prefix `./`, so `cc` does not read `-o @FILE` as a
   response file. The stdout of `cc` goes to stderr.
4. It removes its files and its directory, also when a step fails.

The driver writes nothing to stdout. It runs the tools with `fork` and
`execve`, not with a shell, so spaces and shell characters in arguments are
literal. It searches `fasm` and `cc` in `PATH` like `execvp`: an empty entry
is the current directory, and `/bin:/usr/bin` is used when `PATH` is not set.

The exit status is the status of the first tool that fails, `128 + N` when
signal `N` stops a tool, and `127` when a tool is not found or cannot run.
When an earlier phase fails, no tool runs.

`-lNAME` and `-LDIR` are only for the executable, so they cannot be used
with `-S` or `-c`. Other arguments that start with `-` are errors: `slc`
gives no other arguments to `cc`.

The output (the executable, the assembly file or the object file) must not be
a source file of the program (the main file or an import). For the assembly
file and the object file the check uses the open file before it is
truncated, so a file that changes while `fasm` runs is also checked. When a
write to the object file fails, `slc` exits with status `1` and the file can
be incomplete. The driver does not clean up when a signal stops `slc`.

## Run programs

```fish
out/slc run main.stack -lfoo -- first 'second arg'
```

`slc run FILE [-lNAME] [-LDIR] [-- PROG-ARGS...]` builds `a.out` in a new
directory `slc-run-XXXXXXXXXXXXXXXX` (mode `0700`) in `TMPDIR`, then runs it
with the arguments after `--`. The program gets the stdin, stdout, stderr and
environment of `slc`. The exit status of `slc` is the exit status of the
program, or `128 + N` when signal `N` stops it. After a successful build the
directory and the executable are kept. When the build fails, `slc` removes
them and exits with the status of the build. `run` needs an input file and
does not accept `-o`, `-S` or `-c`.

## Check programs and dump phases

```fish
out/slc check main.stack
out/slc dump lexer main.stack
out/slc dump parser - < main.stack
out/slc dump preprocessor main.stack
```

`slc check FILE` runs the lexer, the parser, the preprocessor and the type
checker. It writes no file and runs no tool. The exit status is `0` when the
program is correct, else `1` with the diagnostics on stderr.

`slc dump lexer|parser|preprocessor FILE` stops after the phase and writes
its result to stdout. Errors of the phase and of earlier phases go to stderr.

Both commands need one `FILE`. Use `-` for stdin. They accept no other
arguments: `-o`, `-S`, `-c`, `-lNAME`, `-LDIR` and `--` are errors. They replace
the removed flags `-l, --lexer`, `-p, --parser`, `-P, --preprocessor` and
`-t, --typecheck`.

## Format files

```fish
out/slc fmt main.stack other.stack
out/slc fmt --check main.stack
```

Run `./scripts/format.sh` to format the tracked compiler, LSP, libraries, and
examples using `out/slc`. Run `./scripts/format.sh --check` to check without
writing. Both skip test fixtures.

`slc fmt` formats each file in place, in the order of the command line. With
`--check` it writes no file and fails for a file that is not formatted. All
arguments are parsed before a file is read. `fmt` does not read stdin, so `-`
is an error. The errors go to stderr, one file does not stop the next files,
and the exit status is `1` when a file fails.

The formatter changes only the whitespace between tokens and comments. The
text of each token and comment stays the same. A file that does not lex or
parse is not changed. A carriage return between tokens is a lexical error,
so a file with CRLF line ends is not changed. Imports are not resolved. The
layout:

- Four spaces for each block level. `else`, `fi`, `loop`, `pool` and `end`
  align with the line that opens their block.
- The signature of a `func` and its `in` are on one line, unless a comment is
  between them.
- An `if` joins its condition. A `while` condition that is one line of
  ordinary tokens joins `while` and `loop`.
- A block that is on one line in the source, from its `in`, `if` or `while`
  to its `end`, `fi` or `pool`, stays on one line, for example
  `func one () (int) in 1 end` or `x 0 > if 1 else 2 fi +`. Code after it
  can stay on its line. Other blocks get one line for each part.
- An `else` that contains only `COND if ... fi`, where `COND` is one line of
  ordinary tokens, is an else-if chain. `else COND if` is one line at the
  level of the first `if`, and the `fi` keywords that close the chain are on
  one line. A comment after `else` or between the `fi` keywords keeps the
  nested layout.
- A multi-line `data` puts each comma at the start of its line. A comma
  stays at the end of a line when a comment follows it on that line.
- At most one blank line. A comment stays at the end of its line.

`fmt` writes the result to a new private file in the directory of the
source, gives it the owner, group and mode of the source, and renames it over
the source. Before the rename, it reads the source again and compares the
bytes and the metadata. If a step fails, the source is not changed and the
new file is removed. A file that is already formatted is not written.

The rename is atomic for readers, but the recheck and the rename are two
steps. A program that writes the source between them loses its change. A
crash can leave a `.slc-fmt-*` file in the directory. Run `fmt` when no
other program writes the files.

`fmt` refuses to change these files, because a rename would change them in
other ways. `fmt --check` reads all of them.

- A symbolic link: `fmt` would replace the link with a regular file. Format
  the target.
- A file with more than one hard link: the other names would keep the old
  text.
- A file with extended attributes, for example an ACL or a security label.
  `fmt` also refuses when the new file gets extended attributes from its
  directory, for example from a default ACL.
- A file of another owner when `fmt` cannot give the new file that owner.

`make examples` builds the examples with the driver. The Makefile gives the
`pkg-config` flags of raylib to the raylib example only.

## Packages

The default package has `bin/slc`, `bin/stackls` and the libraries in `lib`.
The packages `.#slc` and `.#stackls` have only one tool. `make` writes
`out/slc` and `out/stackls`. `make install` installs both tools and the
libraries into `PREFIX`.
