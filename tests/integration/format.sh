#!/usr/bin/env bash
# slc fmt: layout, check mode, multiple files and safe failure.
# Usage: format.sh <absolute-compiler-path>

# shellcheck source-path=SCRIPTDIR source=utils.sh
source "$(dirname -- "${BASH_SOURCE[0]}")/utils.sh" "$@"

fixture=$here/fixtures/format
mkdir "$tmp/work" || exit 1
cd "$tmp/work" || exit 1

fail() { echo "FAILED: $*" >&2; exit 1; }
# identity FILE: inode, size and modification time in nanoseconds.
identity() { stat -c '%i:%s:%y' -- "$1"; }
no_staged() {
    local f
    for f in .slc-fmt-* */.slc-fmt-*; do
        if [[ -e $f || -L $f ]]; then
            fail "$1: staged output was left"
        fi
    done
}
# run_status NAME STATUS CMD...: compare only the exit status. stdout must be
# empty and stderr must not be empty when STATUS is not 0.
run_status() {
    local name=$1 want=$2 got
    shift 2
    "$@" > "$tmp/out" 2> "$tmp/err"
    got=$?
    [[ $got -eq $want ]] || fail "$name (exit status $got, expected $want)"
    [[ ! -s $tmp/out ]] || fail "$name: unexpected stdout"
    [[ $want -eq 0 || -s $tmp/err ]] || fail "$name: no diagnostic"
}

# Command line. All arguments are parsed before a file is read.
printf 'CLI error: `slc fmt` needs an input file\n' > no-file.err
check "no input file" 1 "$empty" no-file.err "$slc" fmt
check "only --check" 1 "$empty" no-file.err "$slc" fmt --check
printf 'CLI error: `slc fmt` does not support `-`\n' > stdin.err
check "no standard input" 1 "$empty" stdin.err "$slc" fmt -
cp "$fixture/layout.input.stack" flag.stack || exit 1
before=$(identity flag.stack) || exit 1
printf 'CLI error: `slc fmt` does not support `-x`\n' > flag.err
check "unknown flag after a file" 1 "$empty" flag.err "$slc" fmt flag.stack -x
[[ $(identity flag.stack) == "$before" ]] || fail "unknown flag changed a file"
"$slc" fmt --help > help.out 2> help.err || fail "fmt --help"
grep -q 'slc fmt \[--check\] FILE\.\.\.' help.out && [[ ! -s help.err ]] || fail "fmt --help output"

# Check mode writes nothing: same bytes, inode and modification time.
cp "$fixture/layout.input.stack" layout.stack || exit 1
touch -d '2001-02-03 04:05:06.123456789' layout.stack || exit 1
before=$(identity layout.stack) || exit 1
printf 'layout.stack: not formatted\n' > unformatted.err
check "check reports unformatted input" 1 "$empty" unformatted.err "$slc" fmt --check layout.stack
cmp "$fixture/layout.input.stack" layout.stack || exit 1
[[ $(identity layout.stack) == "$before" ]] || fail "check changed the file"
no_staged "check"

# Format, then check that the result is a fixed point.
check "format layout" 0 "$empty" "$empty" "$slc" fmt layout.stack
diff -u "$fixture/layout.expected.stack" layout.stack || exit 1
no_staged "format"
check "check accepts formatted input" 0 "$empty" "$empty" "$slc" fmt --check layout.stack
before=$(identity layout.stack) || exit 1
check "format again" 0 "$empty" "$empty" "$slc" fmt layout.stack
[[ $(identity layout.stack) == "$before" ]] || fail "a no-op replaced the file"
cp "$fixture/layout.expected.stack" fixed.stack || exit 1
check "expected output is formatted" 0 "$empty" "$empty" "$slc" fmt --check fixed.stack

# One line blocks stay on one line, and else-if chains align with their
# first if. A comment or a condition on more than one line keeps the nesting.
cp "$fixture/compact.input.stack" compact.stack || exit 1
printf 'compact.stack: not formatted\n' > compact.err
check "check reports compact input" 1 "$empty" compact.err "$slc" fmt --check compact.stack
check "format compact blocks and chains" 0 "$empty" "$empty" "$slc" fmt compact.stack
diff -u "$fixture/compact.expected.stack" compact.stack || exit 1
before=$(identity compact.stack) || exit 1
check "format compact again" 0 "$empty" "$empty" "$slc" fmt compact.stack
[[ $(identity compact.stack) == "$before" ]] || fail "compact output is not a fixed point"
"$slc" dump parser "$fixture/compact.input.stack" > before.compact || exit 1
check "unchanged compact parser dump" 0 before.compact "$empty" "$slc" dump parser compact.stack

# The lexer and parser ignore comments and give the same tokens and syntax
# tree for both layouts. The import need not exist.
for stage in lexer parser; do
    "$slc" dump "$stage" "$fixture/layout.input.stack" > "before.$stage" || exit 1
    check "unchanged $stage dump" 0 "before.$stage" "$empty" "$slc" dump "$stage" layout.stack
done

# A file that does not lex or parse is not changed.
for input in syntax-error lexical-error; do
    cp "$fixture/$input.stack" "$input.stack" || exit 1
    before=$(identity "$input.stack") || exit 1
    run_status "reject $input" 1 "$slc" fmt "$input.stack"
    cmp "$fixture/$input.stack" "$input.stack" || exit 1
    [[ $(identity "$input.stack") == "$before" ]] || fail "$input was replaced"
    run_status "check $input" 1 "$slc" fmt --check "$input.stack"
done
no_staged "rejected input"

# The diagnostic gives the file, the line and the column of the first error.
printf 'lexical-error.stack:3:4, Lexical Error: String contains new line character\n' > lexical.err
check "lexical diagnostic" 1 "$empty" lexical.err "$slc" fmt --check lexical-error.stack
"$slc" fmt --check syntax-error.stack > syntax.out 2> syntax.actual
[[ $? -eq 1 && ! -s syntax.out ]] || fail "syntax diagnostic status"
grep -q '^syntax-error\.stack:5:4, Parser error: ' syntax.actual || fail "syntax diagnostic text"

# The lexer does not accept a carriage return in code. A file with CRLF line
# ends is a lexical error and is not changed.
sed 's/$/\r/' "$fixture/layout.expected.stack" > crlf.stack || exit 1
cp crlf.stack crlf.original || exit 1
before=$(identity crlf.stack) || exit 1
run_status "reject CRLF" 1 "$slc" fmt crlf.stack
cmp crlf.original crlf.stack || exit 1
[[ $(identity crlf.stack) == "$before" ]] || fail "CRLF file was replaced"
no_staged "CRLF input"

# Multiple files. Each file is reported in order, and a failure does not stop
# the next files. --check can come after the files.
cp "$fixture/layout.expected.stack" good.stack || exit 1
cp "$fixture/layout.input.stack" first.stack || exit 1
cp "$fixture/layout.input.stack" second.stack || exit 1
before=$(identity first.stack):$(identity second.stack) || exit 1
printf '%s\n' 'first.stack: not formatted' 'missing.stack: cannot open file for reading' \
    'second.stack: not formatted' > multiple.err
check "check multiple files" 1 "$empty" multiple.err \
    "$slc" fmt good.stack first.stack missing.stack second.stack --check
[[ $(identity first.stack):$(identity second.stack) == "$before" ]] || fail "check wrote a file"
check "check formatted files" 0 "$empty" "$empty" "$slc" fmt --check good.stack fixed.stack
run_status "format multiple files" 1 \
    "$slc" fmt first.stack syntax-error.stack missing.stack second.stack good.stack
cmp "$fixture/layout.expected.stack" first.stack || exit 1
cmp "$fixture/layout.expected.stack" second.stack || exit 1
cmp "$fixture/syntax-error.stack" syntax-error.stack || exit 1
cmp "$fixture/layout.expected.stack" good.stack || exit 1
[[ ! -e missing.stack ]] || fail "fmt created a missing file"
no_staged "multiple files"

# Whitespace only gives an empty file. A comment at EOF gets a newline.
printf ' \n\t \n' > blank.stack
check "format whitespace only" 0 "$empty" "$empty" "$slc" fmt blank.stack
cmp "$empty" blank.stack || exit 1
printf '\t-- comment at EOF' > comment.stack
printf '%s\n' '-- comment at EOF' > comment.expected
check "format comment at EOF" 0 "$empty" "$empty" "$slc" fmt comment.stack
cmp comment.expected comment.stack || exit 1
check "check comment at EOF" 0 "$empty" "$empty" "$slc" fmt --check comment.stack

printf 'missing.stack: cannot open file for reading\n' > missing.err
check "check reports unreadable file" 1 "$empty" missing.err "$slc" fmt --check missing.stack
mkdir directory.stack || exit 1
printf 'directory.stack: cannot read a non-regular file\n' > directory.err
check "refuse a directory" 1 "$empty" directory.err "$slc" fmt directory.stack

# Replacement uses a new inode in the source directory, with the old mode and
# ownership.
mkdir nested || exit 1
cp "$fixture/layout.input.stack" nested/source.stack || exit 1
chmod 0751 nested/source.stack || exit 1
original_inode=$(stat -c '%i' nested/source.stack) || exit 1
original_metadata=$(stat -c '%a:%u:%g' nested/source.stack) || exit 1
check "replace and preserve permissions" 0 "$empty" "$empty" "$slc" fmt nested/source.stack
[[ $(stat -c '%i' nested/source.stack) != "$original_inode" ]] || fail "no new inode"
[[ $(stat -c '%a:%u:%g' nested/source.stack) == "$original_metadata" ]] || fail "metadata changed"
cmp "$fixture/layout.expected.stack" nested/source.stack || exit 1

# Check follows links, but formatting must not overwrite their targets, turn
# a symlink into a regular file, or separate the names of a hard-linked file.
ln -s nested/source.stack linked.stack || exit 1
ln nested/source.stack hard.stack || exit 1
check "check through symbolic and hard links" 0 "$empty" "$empty" "$slc" fmt --check linked.stack hard.stack
cp "$fixture/layout.input.stack" nested/source.stack || exit 1
printf 'linked.stack: cannot format a symbolic link\n' > symlink.err
printf 'hard.stack: cannot format a file with multiple hard links\n' > hardlink.err
check "refuse symbolic link update" 1 "$empty" symlink.err "$slc" fmt linked.stack
check "refuse hard link update" 1 "$empty" hardlink.err "$slc" fmt hard.stack
[[ -L linked.stack && hard.stack -ef nested/source.stack ]] || fail "links changed"
cmp "$fixture/layout.input.stack" nested/source.stack || exit 1

# Ignore SIGXFSZ and force a short write followed by EFBIG. The partially
# written staging file must be removed and the original left untouched.
limit_output() ( trap '' XFSZ; ulimit -f 1 || exit 1; exec "$@"; )
{
    printf 'func   failure()()in\n'
    printf '0 pop\n%.0s' {1..1024}
    printf 'end\n'
} > nested/failure.stack
cp nested/failure.stack failure.original || exit 1
before=$(identity nested/failure.stack) || exit 1
printf 'nested/failure.stack: cannot write staged output\n' > stage.err
check "staged write failure is non-destructive" 1 "$empty" stage.err limit_output "$slc" fmt nested/failure.stack
cmp failure.original nested/failure.stack || exit 1
[[ $(identity nested/failure.stack) == "$before" ]] || fail "failed write replaced the file"
no_staged "staged write failure"

# A directory without write permission cannot hold the staged file. Root
# ignores the permission, so skip this case for root.
if [[ $EUID -ne 0 ]]; then
    mkdir locked || exit 1
    cp "$fixture/layout.input.stack" locked/source.stack || exit 1
    printf 'locked/source.stack: cannot create staged output\n' > locked.err
    # Restore the permission before a failure exits, so cleanup can remove it.
    chmod 0555 locked || exit 1
    "$slc" fmt locked/source.stack > locked.out 2> locked.actual
    status=$?
    chmod 0755 locked || exit 1
    [[ $status -eq 1 && ! -s locked.out ]] || fail "read-only directory (exit status $status)"
    cmp locked.err locked.actual || exit 1
    cmp "$fixture/layout.input.stack" locked/source.stack || exit 1
    no_staged "read-only directory"
fi

# Extended attributes, for example ACLs and security labels, do not move to
# the new inode. Refuse a source that has them, and a staged file that gets
# them from its directory. Skip a case when the file system or the tools do
# not support it.
mkdir xattr || exit 1
cp "$fixture/layout.input.stack" xattr/labeled.stack || exit 1
if command -v setfattr > /dev/null && setfattr -n user.slc -v 1 xattr/labeled.stack 2> /dev/null; then
    before=$(identity xattr/labeled.stack) || exit 1
    printf 'xattr/labeled.stack: cannot format a file with extended attributes\n' > labeled.err
    check "refuse a source with extended attributes" 1 "$empty" labeled.err "$slc" fmt xattr/labeled.stack
    [[ $(identity xattr/labeled.stack) == "$before" ]] || fail "labeled source was replaced"
    printf 'xattr/labeled.stack: not formatted\n' > labeled-check.err
    check "check reads a source with extended attributes" 1 "$empty" labeled-check.err \
        "$slc" fmt --check xattr/labeled.stack
    cp "$fixture/layout.expected.stack" xattr/formatted.stack || exit 1
    setfattr -n user.slc -v 1 xattr/formatted.stack || exit 1
    check "formatted source with extended attributes" 0 "$empty" "$empty" "$slc" fmt xattr/formatted.stack
    no_staged "labeled source"
fi
mkdir acl || exit 1
cp "$fixture/layout.input.stack" acl/source.stack || exit 1
if command -v setfacl > /dev/null && setfacl -d -m "u:$(id -u):rw" acl 2> /dev/null; then
    before=$(identity acl/source.stack) || exit 1
    printf 'acl/source.stack: staged output has extended attributes\n' > acl.err
    check "refuse a staged file with an inherited ACL" 1 "$empty" acl.err "$slc" fmt acl/source.stack
    cmp "$fixture/layout.input.stack" acl/source.stack || exit 1
    [[ $(identity acl/source.stack) == "$before" ]] || fail "source was replaced with an ACL"
    no_staged "inherited ACL"
fi
