#!/usr/bin/env bash
set -euo pipefail

# Build-Skript für SSS (C17 mit Clang, POSIX/Linux/macOS)
# Nutzung: bash s/c.sh [asan] [optimiert] [ohne-tests] [nur-sss] [fuzz]
#   optimiert  mit -O1: baut länger, prüft zwei- bis dreimal so schnell (für die CI)
#   nur-sss    nur den Ersteller bauen

PP="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
E="$PP/e"
CC="${CC:-clang}"

USE_ASAN=0
RUN_TESTS=1
USE_FUZZ=0
BAU_QS=1
STUFE=-O0
for arg in "$@"; do
    case "${arg,,}" in
        asan) USE_ASAN=1 ;;
        ohne-tests) RUN_TESTS=0 ;;
        fuzz) USE_FUZZ=1 ;;
        optimiert) STUFE=-O1 ;;
        nur-sss) BAU_QS=0; RUN_TESTS=0 ;;
    esac
done

SANFLAGS=()
if [ "$USE_ASAN" -eq 1 ]; then
    SANFLAGS=(-fsanitize=address,undefined -fno-omit-frame-pointer)
fi

CCFLAGS=(
    "$STUFE"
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
    -I"$PP/q"
    -I"$PP/t"
)

rm -rf "$E"
mkdir -p "$E"

if [ "$USE_FUZZ" -eq 1 ]; then
    echo "[SSS] Erstelle LibFuzzer-Harness (e/fuzz_pipeline)..."
    "$CC" \
        -O1 \
        -fexec-charset=utf-8 \
        -DSSS_SYNTAX_ANALYSE \
        -D_XOPEN_SOURCE=700 \
        -D_DEFAULT_SOURCE \
        -std=c17 \
        -g \
        -fsanitize=fuzzer,address,undefined \
        -fno-omit-frame-pointer \
        -Werror \
        -Wall \
        -Wextra \
        -I"$PP/q" \
        -I"$PP/t" \
        "$PP/t/fuzz/fuzz_pipeline.c" \
        -o "$E/fuzz_pipeline" \
        -lm -ldl -pthread

    if [ "$RUN_TESTS" -eq 1 ]; then
        echo "[SSS] Fuehre LibFuzzer-Smoke-Test (10s) auf t/fuzz/corpus aus..."
        "$E/fuzz_pipeline" "$PP/t/fuzz/corpus" -max_total_time=10 -max_len=4096
    fi
    exit 0
fi

# Beide zugleich: jedes ist eine einzige Übersetzungseinheit
echo "[SSS] Erstelle sss (C17 / Clang)..."
"$CC" "${CCFLAGS[@]}" "$PP/b/sss.c" -o "$E/sss" -lm -ldl -pthread &
BAU_SSS=$!

if [ "$BAU_QS" -eq 1 ]; then
    echo "[SSS] Erstelle qs (C17 / Clang)..."
    "$CC" "${CCFLAGS[@]}" "$PP/t/qs.c" -o "$E/qs" -lm -ldl -pthread
fi
wait "$BAU_SSS"

if [ "$RUN_TESTS" -eq 1 ]; then
    echo "[SSS] Fuehre Testsuite aus..."
    "$E/qs"
fi
