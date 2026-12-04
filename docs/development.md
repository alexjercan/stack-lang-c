# Development

```fish
nix develop --command bash scripts/checker.sh --all
```

Run one stage with `--lexer`, `--parser`, `--preprocessor`, `--typecheck`,
`--io`, `--import`, `--ffi`, `--driver`, `--alloc`, `--stdlib`, or
`--runtime`. Add `--no-build` to use the existing `out/slc`. `--ffi`, `--driver` and `--alloc`
also need a C compiler (`CC`, default `cc`). `--driver` and `--alloc` also need
`cc` and `ar` in `PATH`.

Runtime tests check that generated assembly contains only printable ASCII.

```fish
nix develop --command bash scripts/checker.sh --preprocessor --no-build -v
nix develop --command make test-lsp
nix flake check
```

Run the tests of the Nixvim module. `eval` evaluates the module and builds
nothing. `headless` builds Neovim and checks filetype, syntax, LSP and hover.
`NIXVIM` selects the Nixvim flake. Use the revision of your configuration:

```fish
env NIXVIM=github:nix-community/nixvim/<rev> tests/nixvim/run.sh eval
env NIXVIM=github:nix-community/nixvim/<rev> tests/nixvim/run.sh headless
```

The tests use `path:` of the repository, so untracked files are included.
Set `STACK` to use another reference of this flake.

`syntax` checks only `syntax/stack.vim` with the `nvim` of `PATH` (or
`NVIM_BIN`). It builds nothing:

```fish
tests/nixvim/run.sh syntax
```

## Build programs

`slc build` compiles a program to an executable. `slc FILE ...` is the same
as `slc build FILE ...`. The default output is `a.out`. `-a` writes the
assembly to stdout, or to the file of `-o`. Without an input file, `slc`
reads the program from stdin.

```fish
out/slc build main.stack -o main
out/slc main.stack -o main
out/slc -a main.stack -o main.asm
```

The driver works only on Linux x86_64:

1. It makes a new directory with mode `0700` in `TMPDIR` (or `/tmp` when
   `TMPDIR` is not an absolute path) and writes the assembly into it.
2. It runs `fasm` on the assembly. The output of `fasm` on stdout is
   discarded. Its errors go to stderr.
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
with `-a`. Other arguments that start with `-` are errors: `slc` gives no
other arguments to `cc`.

The output (the executable or the assembly file) must not be a source file
of the program (the main file or an import). For the assembly file the check
uses the open file before it is truncated. The driver does not clean up when
a signal stops `slc`.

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
does not accept `-o` or `-a`.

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
arguments: `-o`, `-a`, `-lNAME`, `-LDIR` and `--` are errors. They replace
the removed flags `-l, --lexer`, `-p, --parser`, `-P, --preprocessor` and
`-t, --typecheck`.

`make examples` builds the examples with the driver. The Makefile gives the
`pkg-config` flags of raylib to the raylib example only.

## Packages

The default package has `bin/slc`, `bin/stackls` and the libraries in `lib`.
The packages `.#slc` and `.#stackls` have only one tool. `make` writes
`out/slc` and `out/stackls`. `make install` installs both tools and the
libraries into `PREFIX`.
