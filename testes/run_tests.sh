#!/usr/bin/env bash
# Test harness for the cool-comp compiler.
#
#   testes/errors/<name>.cl      + <name>.errors (single integer: expected error count)
#   testes/valid/<name>.cl       + <name>.expected (golden stdout, from CoolToJS reference)
#                               + <name>.stdin (optional, fed when running the program)
#
# Valid tests are graded on three levels so progress is visible across codegen
# milestones:
#   codegen : cool-comp emits the .ll file
#   assemble: llvm-as + clang build a runnable binary
#   output  : program stdout matches the golden file
set -u

REPO="$(cd "$(dirname "$0")/.." && pwd)"
cd "$REPO"
TESTDIR="$REPO/testes"
TMPDIR="$(mktemp -d)"
trap 'rm -rf "$TMPDIR"' EXIT
FAILURES=0

# LLVM tools may only exist inside the nix dev shell.
llvm() {
    if command -v "$1" >/dev/null 2>&1; then
        "$@"
    else
        nix develop -c -- "$@"
    fi
}

command -v cabal >/dev/null 2>&1 || { echo "error: cabal not on PATH (run inside nix develop)"; exit 2; }
cabal build >/dev/null 2>&1 || { echo "error: cabal build failed"; exit 2; }
BIN="$(cabal list-bin cool-comp)"

# --- count the expected error lines in compiler output ----------------------
# Semantic error lines start with "-Linha" / "-Erro"; parser errors with
# "Erro em Linha". All-dash separator lines are excluded via ^-[^-].
count_errors() {
    awk '
        /^-[^\-]/ { n++ }
        /^Erro em Linha/ { n++ }
        END { print n+0 }
    '
}

test_error_case() {
    local name="${1}"
    local cl="$TESTDIR/errors/${name}.cl"
    local exp="$TESTDIR/errors/${name}.cl.errors"
    local out expected
    out="$("$BIN" "$cl" 2>&1)"
    actual="$(printf '%s\n' "$out" | count_errors)"
    expected="$(cat "$exp" 2>/dev/null)"
    if [ "$actual" = "$expected" ]; then
        printf 'PASS  %-20s (%s errors)\n' "$name" "$actual"
    else
        printf 'FAIL  %-20s expected %s errors, got %s\n' "$name" "$expected" "$actual"
        printf '%s\n' "$out" | sed 's/^/      | /'
        FAILURES=$((FAILURES + 1))
    fi
}

test_valid_case() {
    local name="$1"
    local cl="$TESTDIR/valid/$name.cl"
    local ll="$cl.ll"
    local expected="$TESTDIR/valid/$name.expected"
    local exe="$TMPDIR/$name.out"

    # level 1: codegen
    if ! "$BIN" "$cl" > /dev/null 2>&1; then
        printf 'FAIL  %-20s codegen\n' "$name"
        FAILURES=$((FAILURES + 1))
        return
    fi

    # level 2: assembles and links
    if ! llvm llvm-as "$ll" -o "$TMPDIR/$name.bc" 2>"$TMPDIR/$name.as.log" >/dev/null; then
        printf 'FAIL  %-20s llvm-as: %s\n' "$name" "$(head -2 "$TMPDIR/$name.as.log")"
        FAILURES=$((FAILURES + 1))
        return
    fi
    if ! llvm clang "$ll" -Wno-override-module -o "$exe" 2>"$TMPDIR/$name.cc.log"; then
        printf 'FAIL  %-20s clang: %s\n' "$name" "$(grep -m3 error "$TMPDIR/$name.cc.log" | head -3)"
        FAILURES=$((FAILURES + 1))
        return
    fi

    # level 3: output parity (only if a golden exists)
    if [ ! -f "$expected" ]; then
        printf 'TODO  %-20s assembles; no golden yet (%s)\n' "$name" "$expected"
        return
    fi

    local stdin_file="< /dev/null" input_ok=0
    [ -f "$TESTDIR/valid/$name.stdin" ] && stdin_file="< $TESTDIR/valid/$name.stdin"
    eval "\"$exe\" $stdin_file" > "$TMPDIR/$name.got" 2>&1
    if diff -u "$expected" "$TMPDIR/$name.got" > "$TMPDIR/$name.diff"; then
        printf 'PASS  %-20s\n' "$name"
    else
        printf 'FAIL  %-20s output diff (%d lines)\n' "$name" "$(wc -l < "$TMPDIR/$name.diff")"
        head -10 "$TMPDIR/$name.diff" | sed 's/^/      | /'
        FAILURES=$((FAILURES + 1))
    fi
}

# ---------------------------------------------------------------------------

echo "== error tests (expected error count) =="
for cl in "$TESTDIR"/errors/*.cl; do
    test_error_case "$(basename "$cl" .cl)"
done

echo
echo "== valid tests (golden output) =="
for cl in "$TESTDIR"/valid/*.cl; do
    test_valid_case "$(basename "$cl" .cl)"
done

if [ "$FAILURES" -gt 0 ]; then
    echo
    echo "FAILURES: $FAILURES"
    exit 1
fi
echo
echo "all green"
