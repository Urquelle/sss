#!/usr/bin/env bash
set -euo pipefail

# Build-Skript für SSS (C17 mit Clang, POSIX/Linux/macOS)
# Nutzung: bash s/c.sh [asan] [ohne-tests]

PP="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
E="$PP/e"
CC="${CC:-clang}"

USE_ASAN=0
RUN_TESTS=1
for arg in "$@"; do
    case "${arg,,}" in
        asan) USE_ASAN=1 ;;
        ohne-tests) RUN_TESTS=0 ;;
    esac
done

SANFLAGS=()
if [ "$USE_ASAN" -eq 1 ]; then
    SANFLAGS=(-fsanitize=address,undefined -fno-omit-frame-pointer)
fi

CCFLAGS=(
    -O0
    -fexec-charset=utf-8
    -DSSS_SYNTAX_ANALYSE
    -D_XOPEN_SOURCE=700
    -D_DEFAULT_SOURCE
    -std=c17
    -g
    "${SANFLAGS[@]}"
    -Werror
    -Wall
    -Wextra
    -Wno-unused-parameter
    -Wno-unused-variable
    -Wno-missing-field-initializers
    -Wno-constant-logical-operand
    -Wno-switch
    -Wno-sign-compare
    -Wno-unused-but-set-variable
    -I"$PP/q"
    -I"$PP/t"
)

rm -rf "$E"
mkdir -p "$E"

echo "[SSS] Erstelle sss (C17 / Clang)..."
"$CC" "${CCFLAGS[@]}" "$PP/b/sss.c" -o "$E/sss" -lm

echo "[SSS] Erstelle qs (C17 / Clang)..."
"$CC" "${CCFLAGS[@]}" "$PP/t/qs.c" -o "$E/qs" -lm

if [ "$RUN_TESTS" -eq 1 ]; then
    echo "[SSS] Fuehre Testsuite aus..."
    "$E/qs"
fi
