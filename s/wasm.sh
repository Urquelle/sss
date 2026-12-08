#!/usr/bin/env bash
set -euo pipefail

# Baut den Ersteller als WebAssembly-Modul (wasm32-wasi) nach e/wasm/
# Nutzung: bash s/wasm.sh        (Zig 0.15 nötig; anderer Pfad über ZIG=…)

PP="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
ZIG="${ZIG:-zig}"
Z="$PP/e/wasm"

rm -rf "$Z"
mkdir -p "$Z/std"

cd "$PP"
echo "[SSS] Erstelle e/wasm/sss.wasm (C17 / zig cc)..."
"$ZIG" cc -target wasm32-wasi -std=c17 -O2 -s \
    -DSSS_SYNTAX_ANALYSE -D_XOPEN_SOURCE=700 -D_DEFAULT_SOURCE \
    -Werror -Wall -Wextra \
    -Wl,-z,stack-size=8388608 \
    -Iq b/sss.c -o e/wasm/sss.wasm

# Der Wirt blendet e/wasm als /sss ein; dort liegt die mitgelieferte Bibliothek
cp d/std/*.sss "$Z/std/"
