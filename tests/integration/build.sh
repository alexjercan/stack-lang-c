#!/usr/bin/env bash
# The build driver, the output modes and `slc run`.
# Usage: build.sh <absolute-compiler-path>
# Needs fasm, cc, ld, od, ar and a C compiler (CC, default cc) in PATH.

# shellcheck source-path=SCRIPTDIR source=utils.sh
source "$(dirname -- "${BASH_SOURCE[0]}")/utils.sh" "$@"

STACK_HOME=$(cd -- "$here/../.." && pwd) || exit 1
export STACK_HOME
cc=${CC:-cc}
bash=$(command -v bash) || exit 1
real_fasm=$(command -v fasm) || exit 1
real_cc=$(command -v cc) || exit 1

# The driver makes its directory in TMPDIR. It must be empty after each build.
temp="$tmp/temp dir"
work="$tmp/work dir"
mkdir "$temp" || exit 1
cp -R "$here/fixtures/build" "$work" || exit 1
cd "$work" || exit 1

umask 022
rm=$(command -v rm) || exit 1
build() {
    local status left
    TMPDIR=$temp "$slc" "$@"
    status=$?
    shopt -s nullglob dotglob
    left=("$temp"/*)
    shopt -u nullglob dotglob
    [[ ${#left[@]} -eq 0 ]] || { echo "temporary files left: ${left[*]}" >&2; "$rm" -rf "${left[@]}"; return 99; }
    return "$status"
}
# with_path PATH CMD...: run CMD with PATH. CMD can be a function.
with_path() { local PATH=$1; export PATH; "${@:2}"; }
quiet() { "$@" 2> /dev/null; }
# expect TEXT...: write the lines into the file $tmp/expect.
expect() { printf '%s\n' "$@" > "$tmp/expect"; }
# tool DIR NAME BODY: make an executable script DIR/NAME.
tool() { mkdir -p "$1" && printf '#!%s\n%s\n' "$bash" "$3" > "$1/$2" && chmod +x "$1/$2"; }
absent() { [[ ! -e $1 ]]; }
run() { ./"$1"; }

# Normal builds. Nothing goes to stdout of slc.
expect hello
cp "$tmp/expect" "$tmp/expect-hello" || exit 1
check "check" 0 "$empty" "$empty" build check hello.stack
check "check no output" 0 "$empty" "$empty" absent a.out
check "build" 0 "$empty" "$empty" build hello.stack -o hello
check "build run" 0 "$tmp/expect-hello" "$empty" run hello
check "default output" 0 "$empty" "$empty" build hello.stack
check "default output run" 0 "$tmp/expect-hello" "$empty" run a.out
check "stdin" 0 "$empty" "$empty" build -o stdin < hello.stack
check "stdin run" 0 "$tmp/expect-hello" "$empty" run stdin
check "replace output" 0 "$empty" "$empty" build hello.stack -o hello
# `slc build ...` is the same as `slc ...`.
check "build command" 0 "$empty" "$empty" build build hello.stack -o hello-cmd
check "build command run" 0 "$tmp/expect-hello" "$empty" run hello-cmd
check "build command stdin" 0 "$empty" "$empty" build build -o stdin-cmd < hello.stack
check "build command stdin run" 0 "$tmp/expect-hello" "$empty" run stdin-cmd

# Assembly to stdout or to a file. It needs no tools.
mkdir "$tmp/none" || exit 1
"$slc" -S hello.stack > "$tmp/hello.asm" || exit 1
check "assembly stdout" 0 "$tmp/hello.asm" "$empty" with_path "$tmp/none" build --assembler hello.stack
check "assembly build command" 0 "$tmp/hello.asm" "$empty" with_path "$tmp/none" build build hello.stack -S
check "assembly file" 0 "$empty" "$empty" with_path "$tmp/none" build -S hello.stack -o 'h e.asm'
check "assembly file content" 0 "$empty" "$empty" cmp "$tmp/hello.asm" 'h e.asm'
cat "$tmp/hello.asm" "$tmp/hello.asm" > long.asm || exit 1
check "assembly file truncated" 0 "$empty" "$empty" build -o long.asm -S hello.stack
check "assembly file truncated content" 0 "$empty" "$empty" cmp "$tmp/hello.asm" long.asm
expect 'I/O error: cannot open output file "no dir/x.asm"'
check "assembly file missing directory" 1 "$empty" "$tmp/expect" build -S hello.stack -o 'no dir/x.asm'
expect 'I/O error: cannot write assembly output'
check "assembly file full" 1 "$empty" "$tmp/expect" build -S hello.stack -o /dev/full

# check and dump read FILE, or stdin for `-`. They write only the result of
# the phase to stdout, and they run no tool.
check "check no tools" 0 "$empty" "$empty" with_path "$tmp/none" build check hello.stack
check "check stdin" 0 "$empty" "$empty" with_path "$tmp/none" build check - < hello.stack
for phase in lexer parser preprocessor; do
    "$slc" dump "$phase" hello.stack > "$tmp/$phase.dump" || exit 1
    check "dump $phase not empty" 0 "$empty" "$empty" test -s "$tmp/$phase.dump"
    check "dump $phase no tools" 0 "$tmp/$phase.dump" "$empty" with_path "$tmp/none" build dump "$phase" hello.stack
    check "dump $phase stdin" 0 "$tmp/$phase.dump" "$empty" build dump "$phase" - < hello.stack
done

# Arguments are literal: no shell runs.
src='s p;$(touch pwned)`touch pwned`*.stack'
out='o u|t;$(touch pwned)*'
cp hello.stack "$src" || exit 1
check "metacharacters" 0 "$empty" "$empty" build "$src" -o "$out"
check "metacharacters run" 0 "$tmp/expect-hello" "$empty" run "$out"
check "metacharacters no shell" 0 "$empty" "$empty" absent pwned

# C libraries. Objects go into archives: slc gives cc only -lNAME and -LDIR.
"$cc" -c -O2 -fno-stack-protector add.c -o 'add obj.o' || exit 1
"$cc" -c -O2 -fno-stack-protector twice.c -o twice.o || exit 1
mkdir 'lib dir' && ar rcs 'lib dir/libtwice.a' twice.o && ar rcs 'lib dir/libadd.a' 'add obj.o' || exit 1
check "link" 0 "$empty" "$empty" build ffi.stack -o ffi '-Llib dir' -ltwice -ladd
check "link run" 42 "$empty" "$empty" run ffi
check "link build command" 0 "$empty" "$empty" build build ffi.stack -o ffi-cmd '-Llib dir' -ltwice -ladd
check "link build command run" 42 "$empty" "$empty" run ffi-cmd
check "missing library" 1 "$empty" "$empty" quiet build ffi.stack -o ffi2

# Object files. -c runs fasm and not cc. The default object is the base name
# of the input without ".stack", with ".o", in the current directory.
mkdir "$tmp/only-fasm" && ln -s "$real_fasm" "$tmp/only-fasm/fasm" || exit 1
fasm "$tmp/hello.asm" "$tmp/hello.o" > /dev/null || exit 1
# elf_object FILE: FILE is an ELF64 x86-64 relocatable object.
elf_object() {
    [[ $(od -An -tx1 -N5 "$1" | tr -d ' ') == 7f454c4602 &&
        $(od -An -tx1 -j16 -N4 "$1" | tr -d ' ') == 01003e00 ]]
}
in_dir() { (cd -- "$1" && "${@:2}"); }
check "object" 0 "$empty" "$empty" with_path "$tmp/only-fasm" build -c hello.stack
check "object ELF" 0 "$empty" "$empty" elf_object hello.o
check "object content" 0 "$empty" "$empty" cmp "$tmp/hello.o" hello.o
check "object ld" 0 "$empty" "$empty" ld hello.o -o hello-ld
check "object ld run" 0 "$tmp/expect-hello" "$empty" run hello-ld
check "object build command" 0 "$empty" "$empty" with_path "$tmp/only-fasm" build build hello.stack -c -o 'o b j.o'
check "object build command content" 0 "$empty" "$empty" cmp "$tmp/hello.o" 'o b j.o'
check "object stdin" 0 "$empty" "$empty" build -o stdin.o -c < hello.stack
check "object stdin content" 0 "$empty" "$empty" cmp "$tmp/hello.o" stdin.o
cat "$tmp/hello.o" "$tmp/hello.o" > long.o || exit 1
check "object replace" 0 "$empty" "$empty" build -c hello.stack -o long.o
check "object replace content" 0 "$empty" "$empty" cmp "$tmp/hello.o" long.o
mkdir -p 'sub dir/in' && cp hello.stack 'sub dir/in/x y.stack' || exit 1
cp hello.stack plain && cp hello.stack a.stack.stack && cp hello.stack .stack && cp hello.stack ./-dash.stack || exit 1
for pair in 'sub dir/in/x y.stack:x y.o' 'plain:plain.o' 'a.stack.stack:a.stack.o' '.stack:.stack.o' './-dash.stack:-dash.o'; do
    check "object default ${pair#*:}" 0 "$empty" "$empty" build -c "${pair%%:*}"
    check "object default ${pair#*:} content" 0 "$empty" "$empty" cmp "$tmp/hello.o" "./${pair#*:}"
done
check "object default current directory" 0 "$empty" "$empty" in_dir 'sub dir' build -c in/'x y.stack'
check "object default current directory content" 0 "$empty" "$empty" cmp "$tmp/hello.o" 'sub dir/x y.o'
check "object default not in input directory" 0 "$empty" "$empty" absent 'sub dir/in/x y.o'
check "object dash output" 0 "$empty" "$empty" build -c hello.stack -o -x.o
check "object dash output content" 0 "$empty" "$empty" cmp "$tmp/hello.o" ./-x.o
check "object response file output" 0 "$empty" "$empty" build -c hello.stack -o @foo.o
check "object response file output content" 0 "$empty" "$empty" cmp "$tmp/hello.o" @foo.o
# Link the object of a program with C libraries with a separate cc command.
check "object link" 0 "$empty" "$empty" with_path "$tmp/only-fasm" build -c ffi.stack -o 'ffi obj.o'
check "object link ELF" 0 "$empty" "$empty" elf_object 'ffi obj.o'
check "object link cc" 0 "$empty" "$empty" "$cc" -nostartfiles -no-pie 'ffi obj.o' '-Llib dir' -ltwice -ladd -o ffi-obj
check "object link run" 42 "$empty" "$empty" run ffi-obj
expect 'I/O error: output `hello.stack` is an input file'
check "object stdin output input" 1 "$empty" "$tmp/expect" build -c -o hello.stack < hello.stack
expect 'Build error: cannot find `fasm` in PATH'
check "object missing fasm" 127 "$empty" "$tmp/expect" with_path "$tmp/none" build -c hello.stack -o none.o
check "object missing fasm output" 0 "$empty" "$empty" absent none.o
expect 'Build error: cannot create a temporary directory'
check "object missing TMPDIR" 1 "$empty" "$tmp/expect" env TMPDIR="$tmp/missing" "$slc" -c hello.stack -o tmpdir.o
check "object missing TMPDIR output" 0 "$empty" "$empty" absent tmpdir.o
check "object mode" 0 "$empty" "$empty" test "$(stat -c %a hello.o)" = 644
expect 'I/O error: cannot open output file "no dir/x.o"'
check "object missing directory" 1 "$empty" "$tmp/expect" build -c hello.stack -o 'no dir/x.o'
expect 'I/O error: cannot write object output'
check "object full" 1 "$empty" "$tmp/expect" build -c hello.stack -o /dev/full
# fasm writes the object into the private directory. slc copies it to the
# output only when fasm succeeds, so a failed fasm keeps the old output.
printf 'old object\n' > keep.o && cp keep.o "$tmp/keep.o" || exit 1
tool "$tmp/fasm-partial" fasm 'printf partial > "$2"; exit 4'
expect 'Build error: `fasm` failed with exit status 4'
check "object partial fasm" 4 "$empty" "$tmp/expect" with_path "$tmp/fasm-partial:$PATH" build -c hello.stack -o keep.o
check "object partial fasm keeps output" 0 "$empty" "$empty" cmp "$tmp/keep.o" keep.o
# fasm exits with 0 but writes no object. The output does not change and a
# missing output is not made.
tool "$tmp/fasm-none" fasm 'exit 0'
expect 'Build error: cannot open the object of `fasm`'
check "object no fasm object" 1 "$empty" "$tmp/expect" with_path "$tmp/fasm-none:$PATH" build -c hello.stack -o keep.o
check "object no fasm object keeps output" 0 "$empty" "$empty" cmp "$tmp/keep.o" keep.o
check "object no fasm object new output" 1 "$empty" "$tmp/expect" with_path "$tmp/fasm-none:$PATH" build -c hello.stack -o none-new.o
check "object no fasm object no output" 0 "$empty" "$empty" absent none-new.o
# The output is checked again with the open file, after fasm. This fasm
# replaces the output with a link to the source before it returns. The
# output is opened without truncation, so the source does not change.
for link in -sf -f; do
    tool "$tmp/swap$link" fasm "'$real_fasm' \"\$@\" > /dev/null && ln $link hello.stack '$work/race$link.o'"
    printf 'old object\n' > "race$link.o" || exit 1
    expect "I/O error: output \`race$link.o\` is an input file"
    check "object swap ln $link" 1 "$empty" "$tmp/expect" with_path "$tmp/swap$link:$PATH" build -c hello.stack -o "race$link.o"
    check "object swap ln $link source" 0 "$empty" "$empty" cmp "$here/fixtures/build/hello.stack" hello.stack
done

# The exact arguments of the tools, and private temporary files.
fake=$tmp/fake
tool "$fake" fasm "printf '%s\n' \"\$@\" > '$tmp/fasm.args'; exec '$real_fasm' \"\$@\" > /dev/null"
tool "$fake" cc "printf '%s\n' \"\$@\" > '$tmp/cc.args'
d=\${3%/main.o}; stat -c '%a %F' \"\$d\" \"\$d/main.asm\" \"\$d/main.o\" >> '$tmp/cc.args'"
args() { sed "s|^$temp/slc-[0-9a-f]\{16\}/|TMP/|" "$tmp/$1.args"; }
links=(-lfoo -L/a -lbar '-L/b c' '-l;$x *' -L.)
check "fake tools" 0 "$empty" "$empty" with_path "$fake:$PATH" build -lfoo ffi.stack -L/a -o 'x y' "${links[@]:2}"
expect TMP/main.asm TMP/main.o
check "fasm arguments" 0 "$tmp/expect" "$empty" args fasm
expect -nostartfiles -no-pie TMP/main.o "${links[@]}" -o './x y' \
    '700 directory' '600 regular file' '644 regular file'
check "cc arguments" 0 "$tmp/expect" "$empty" args cc
check "fake tools build command" 0 "$empty" "$empty" with_path "$fake:$PATH" build build ffi.stack -o 'x y' "${links[@]}"
check "cc arguments build command" 0 "$tmp/expect" "$empty" args cc
check "fake output" 0 "$empty" "$empty" absent 'x y'
rm -f "$tmp/fasm.args" "$tmp/cc.args" || exit 1
check "object fake tools" 0 "$empty" "$empty" with_path "$fake:$PATH" build -c ffi.stack -o 'x y.o'
expect TMP/main.asm TMP/main.o
check "object fasm arguments" 0 "$tmp/expect" "$empty" args fasm
check "object cc not run" 0 "$empty" "$empty" absent "$tmp/cc.args"
check "object fake output" 0 "$empty" "$empty" elf_object 'x y.o'

# cc reads an argument `@FILE` as a response file. A relative output gets "./".
printf 'broken --no-such-cc-option\n' > foo || exit 1
check "response file output" 0 "$empty" "$empty" build hello.stack -o @foo
check "response file output run" 0 "$tmp/expect-hello" "$empty" run @foo
check "response file fake tools" 0 "$empty" "$empty" with_path "$fake:$PATH" build hello.stack -o @foo
expect -nostartfiles -no-pie TMP/main.o -o ./@foo '700 directory' '600 regular file' '644 regular file'
check "response file cc arguments" 0 "$tmp/expect" "$empty" args cc

# Tool failures stop the build and give the status.
tool "$tmp/fasm3" fasm 'echo fasm says >&2; exit 3'
tool "$tmp/fasm3" cc "touch '$tmp/cc-ran'"
expect 'fasm says' 'Build error: `fasm` failed with exit status 3'
check "fasm status" 3 "$empty" "$tmp/expect" with_path "$tmp/fasm3:$PATH" build hello.stack
check "cc not run" 0 "$empty" "$empty" absent "$tmp/cc-ran"
check "object fasm status" 3 "$empty" "$tmp/expect" with_path "$tmp/fasm3:$PATH" build -c hello.stack -o fail.o
check "object fasm status output" 0 "$empty" "$empty" absent fail.o
tool "$tmp/cc5" cc 'echo cc stdout; echo cc stderr >&2; exit 5'
expect 'cc stdout' 'cc stderr' 'Build error: `cc` failed with exit status 5'
check "cc status" 5 "$empty" "$tmp/expect" with_path "$tmp/cc5:$PATH" build hello.stack
tool "$tmp/fasm-term" fasm 'kill -TERM $$'
expect 'Build error: `fasm` was killed by signal 15'
check "fasm signal" 143 "$empty" "$tmp/expect" with_path "$tmp/fasm-term:$PATH" build hello.stack
check "object fasm signal" 143 "$empty" "$tmp/expect" with_path "$tmp/fasm-term:$PATH" build -c hello.stack -o fail.o
tool "$tmp/cc-kill" cc 'kill -KILL $$'
expect 'Build error: `cc` was killed by signal 9'
check "cc signal" 137 "$empty" "$tmp/expect" with_path "$tmp/cc-kill:$PATH" build hello.stack

# Missing tools. PATH search is like execvp: relative directories are relative
# to the current directory, an empty directory is the current directory, and
# entries that are not executable files are skipped.
expect 'Build error: cannot find `fasm` in PATH'
check "missing fasm" 127 "$empty" "$tmp/expect" with_path "$tmp/none" build hello.stack
expect 'Build error: cannot find `cc` in PATH'
check "missing cc" 127 "$empty" "$tmp/expect" with_path "$tmp/only-fasm" build hello.stack
touch=$(command -v touch) || exit 1
tool rel fasm "'$touch' '$tmp/rel-ran'; exec '$real_fasm' \"\$@\""
check "relative PATH entry" 0 "$empty" "$empty" with_path "rel:$PATH" build hello.stack -o rel-out
check "relative PATH entry run" 0 "$empty" "$empty" test -e "$tmp/rel-ran"
# This cc makes the file $tmp/dot-OUTPUT, without the "./" of the output.
tool . cc "o=\${@: -1}; '$touch' '$tmp/dot-'\"\${o#./}\""
check "leading empty PATH entry" 0 "$empty" "$empty" with_path ":$tmp/only-fasm" build hello.stack -o lead
check "leading empty PATH entry run" 0 "$empty" "$empty" test -e "$tmp/dot-lead"
check "trailing empty PATH entry" 0 "$empty" "$empty" with_path "$tmp/only-fasm:" build hello.stack -o trail
check "trailing empty PATH entry run" 0 "$empty" "$empty" test -e "$tmp/dot-trail"
expect 'Build error: cannot find `fasm` in PATH'
check "empty PATH" 127 "$empty" "$tmp/expect" with_path "" build hello.stack
rm cc || exit 1
mkdir "$tmp/noexec" && printf '#!%s\nexit 1\n' "$bash" > "$tmp/noexec/cc" || exit 1
check "not executable PATH entry" 0 "$empty" "$empty" with_path "$tmp/noexec:$PATH" build hello.stack -o skipped
check "not executable PATH entry run" 0 "$tmp/expect-hello" "$empty" run skipped
mkdir "$tmp/noexe" && printf 'not a program\n' > "$tmp/noexe/cc" && chmod +x "$tmp/noexe/cc" || exit 1
expect "cannot execute \`$tmp/noexe/cc\`" 'Build error: `cc` failed with exit status 127'
check "exec failure" 127 "$empty" "$tmp/expect" with_path "$tmp/noexe:$PATH" build hello.stack
closed_stderr() { build hello.stack -o closed 2>&-; }
check "redirect failure" 127 "$empty" "$empty" closed_stderr
check "redirect failure no output" 0 "$empty" "$empty" absent closed
expect 'Build error: cannot create a temporary directory'
cp "$tmp/expect" "$tmp/expect-tmpdir" || exit 1
check "missing TMPDIR" 1 "$empty" "$tmp/expect" env TMPDIR="$tmp/missing" "$slc" hello.stack

# Invalid command lines. They do not run tools or write files.
cli() { expect "CLI error: $1"; check "cli: ${*:2}" 1 "$empty" "$tmp/expect" build "${@:2}"; }
cli '`-o` needs a file name' hello.stack -o
cli '`-o` needs a file name' hello.stack -o ''
cli '`-o` is given more than once' -o a -o b hello.stack
cli '`-L` needs a directory: use -LDIR' -L lib hello.stack
cli '`-L` needs a directory: use -LDIR' build -L lib hello.stack
cli '`-lNAME` and `-LDIR` cannot be used with `-S, --assembler`' -S -lm hello.stack
cli '`-lNAME` and `-LDIR` cannot be used with `-S, --assembler`' -L. --assembler hello.stack -o x
cli '`-lNAME` and `-LDIR` cannot be used with `-c`' -c -lm hello.stack
cli '`-lNAME` and `-LDIR` cannot be used with `-c`' -L. hello.stack -c -o x
cli '`-lNAME` and `-LDIR` cannot be used with `-c`' build -c -lm hello.stack
cli '`-S, --assembler` and `-c` cannot be used together' -S -c hello.stack
cli '`-S, --assembler` and `-c` cannot be used together' -c --assembler hello.stack -o x
cli '`-S, --assembler` and `-c` cannot be used together' build hello.stack -c -S -lm
cli '`-S, --assembler` and `-c` cannot be used together' -S -c -o x < hello.stack
cli '`-c` with standard input needs `-o FILE`' -c < hello.stack
cli '`-c` with standard input needs `-o FILE`' build -c < hello.stack
# -a is removed. Use -S or --assembler.
cli '`slc build` does not support `-a`' -a hello.stack
cli '`slc build` does not support `-a`' build hello.stack -a -o x
# The old phase flags are removed. Use `slc check` and `slc dump`.
for flag in -l --lexer -p --parser -P --preprocessor -t --typecheck; do
    cli "\`slc build\` does not support \`$flag\`" hello.stack "$flag"
    cli "\`slc build\` does not support \`$flag\`" build "$flag" hello.stack
done
# check and dump need one FILE and accept no flags.
cli '`slc check` needs an input file' check
cli '`slc check` needs an input file' check ''
cli '`slc dump` needs a phase: lexer, parser or preprocessor' dump
cli '`slc dump lexer` needs an input file' dump lexer
cli '`slc dump parser` needs an input file' dump parser
cli '`slc dump preprocessor` needs an input file' dump preprocessor
cli 'unknown phase of `slc dump`: `typecheck`' dump typecheck hello.stack
cli 'unknown phase of `slc dump`: `hello.stack`' dump hello.stack
for flag in -o -a -S -c --assembler -lm -L. -l -L -- -x --check --typecheck; do
    cli "\`slc check\` does not support \`$flag\`" check hello.stack "$flag" x
    cli "\`slc check\` does not support \`$flag\`" check "$flag" hello.stack
    for phase in lexer parser preprocessor; do
        cli "\`slc dump $phase\` does not support \`$flag\`" dump "$phase" hello.stack "$flag" x
    done
done
"$slc" --help > "$tmp/usage" || exit 1
check "usage" 0 "$empty" "$empty" test -s "$tmp/usage"
extra() { expect "Got unexpected CLI argument: \`$1\`"; check "extra: ${*:2}" 1 "$tmp/usage" "$tmp/expect" build "${@:2}"; }
extra x check hello.stack x
extra - check - -
extra hello.stack check - hello.stack
for phase in lexer parser preprocessor; do
    extra x dump "$phase" hello.stack x
    extra - dump "$phase" hello.stack -
done
check "check help" 0 "$tmp/usage" "$empty" build check -h
check "dump help" 0 "$tmp/usage" "$empty" build dump --help
check "dump phase help" 0 "$tmp/usage" "$empty" build dump lexer -h
# Unknown flags are errors. There is no passthrough to cc.
for flag in -- --build -static -Wl,-z,now -x -; do
    cli "\`slc build\` does not support \`$flag\`" hello.stack -o x "$flag"
    cli "\`slc build\` does not support \`$flag\`" build "$flag" hello.stack -o x
done
cli '`slc build` does not support `--`' -S hello.stack -- x.o
cli '`slc build` does not support `--`' -c hello.stack -- x.o
cli '`slc run` needs an input file' run
cli '`slc run` needs an input file' run -lm -- hello.stack
for flag in -o -a -S -c --assembler -l --lexer -p --parser -P --preprocessor -t --typecheck -static -; do
    cli "\`slc run\` does not support \`$flag\`" run hello.stack "$flag" x
done
check "cli no output" 0 "$empty" "$empty" absent x
"$slc" check bad.stack 2> "$tmp/bad.err"
check "check compile error" 1 "$empty" "$tmp/bad.err" build check bad.stack
sed 's/^bad\.stack:/stdin:/' "$tmp/bad.err" > "$tmp/bad-stdin.err" || exit 1
check "check compile error stdin" 1 "$empty" "$tmp/bad-stdin.err" build check - < bad.stack
check "compile error" 1 "$empty" "$tmp/bad.err" build bad.stack -o bad
check "compile error output" 0 "$empty" "$empty" absent bad
check "object compile error" 1 "$empty" "$tmp/bad.err" build -c bad.stack
check "object compile error output" 0 "$empty" "$empty" absent bad.o

# Run builds into a new directory in TMPDIR and keeps it. The program gets
# the arguments after `--`, the standard streams and the environment, and its
# exit status is the status of slc.
runs="$tmp/run dir"
mkdir "$runs" || exit 1
slc_run() { TMPDIR=$runs "$slc" run "$@"; }
printf 'from stdin\n' > "$tmp/input"
expect done
cp "$tmp/expect" "$tmp/expect-done" || exit 1
expect 'from stdin'
check "run" 40 "$tmp/expect" "$tmp/expect-done" slc_run args.stack < "$tmp/input"
# The only entry of TMPDIR is the directory of the run, with only a.out.
kept() {
    local all exe
    shopt -s nullglob dotglob
    all=("$runs"/*)
    exe=("$runs"/slc-run-*/*)
    shopt -u nullglob dotglob
    [[ ${#all[@]} -eq 1 && ${#exe[@]} -eq 1 && ${exe[0]##*/} == a.out ]] && "${exe[0]}"
}
check "run keeps the executable" 40 "$empty" "$tmp/expect-done" kept < /dev/null
check "run empty arguments" 40 "$empty" "$tmp/expect-done" slc_run args.stack -- < /dev/null
expect '[a b]' '[]' '[--]' '[-lfoo]' '[-o]' '[$(touch pwned)]' '[-]' 'from stdin'
check "run arguments" 47 "$tmp/expect" "$tmp/expect-done" \
    slc_run args.stack -- 'a b' '' -- -lfoo -o '$(touch pwned)' - < "$tmp/input"
check "run no shell" 0 "$empty" "$empty" absent pwned
check "run link" 42 "$empty" "$empty" slc_run ffi.stack '-Llib dir' -ltwice -ladd
# The program gets the closed stdout of slc. args.stack writes nothing to
# stdout without arguments and input. With an argument its write fails.
closed_stdout() { slc_run args.stack "$@" < /dev/null >&-; }
check "run closed stdout" 40 "$empty" "$tmp/expect-done" closed_stdout
check "run closed stdout stays closed" 1 "$empty" "$empty" quiet closed_stdout -- x
mkdir "$tmp/run-error" || exit 1
check "run compile error" 1 "$empty" "$tmp/bad.err" env TMPDIR="$tmp/run-error" "$slc" run bad.stack
check "run compile error no directory" 0 "$empty" "$empty" ls -A "$tmp/run-error"
# A failed build removes the directory of the run, also when cc leaves a part
# of the executable.
mkdir "$tmp/run-fail" || exit 1
fail_run() { TMPDIR=$tmp/run-fail "$slc" run hello.stack; }
expect 'fasm says' 'Build error: `fasm` failed with exit status 3'
check "run build failure" 3 "$empty" "$tmp/expect" with_path "$tmp/fasm3:$PATH" fail_run
check "run build failure no directory" 0 "$empty" "$empty" ls -A "$tmp/run-fail"
tool "$tmp/cc-partial" cc 'printf partial > "${@: -1}"; exit 5'
expect 'Build error: `cc` failed with exit status 5'
check "run partial executable" 5 "$empty" "$tmp/expect" with_path "$tmp/cc-partial:$PATH" fail_run
check "run partial executable removed" 0 "$empty" "$empty" ls -A "$tmp/run-fail"
check "run missing TMPDIR" 1 "$empty" "$tmp/expect-tmpdir" env TMPDIR="$tmp/missing" "$slc" run hello.stack

# The output must not be an input file. Also for the assembly file, which is
# checked before it is truncated.
ln -s hello.stack link.stack && ln hello.stack hard.stack || exit 1
for name in hello.stack ./hello.stack link.stack hard.stack; do
    expect "I/O error: output \`$name\` is an input file"
    check "output $name" 1 "$empty" "$tmp/expect" build hello.stack -o "$name"
    check "assembly output $name" 1 "$empty" "$tmp/expect" build -S hello.stack -o "$name"
    check "object output $name" 1 "$empty" "$tmp/expect" build -c hello.stack -o "$name"
done
expect 'I/O error: output `mod.stack` is an input file'
check "output import" 1 "$empty" "$tmp/expect" build main.stack -o mod.stack
check "assembly output import" 1 "$empty" "$tmp/expect" build -S main.stack -o mod.stack
check "object output import" 1 "$empty" "$tmp/expect" build -c main.stack -o mod.stack
expect 'I/O error: output `hello.stack` is an input file'
check "output stdin" 1 "$empty" "$tmp/expect" build -o hello.stack < hello.stack
check "assembly output stdin" 1 "$empty" "$tmp/expect" build -S -o hello.stack < hello.stack
for file in "$here"/fixtures/build/*; do
    check "unchanged ${file##*/}" 0 "$empty" "$empty" cmp "$file" "${file##*/}"
done
