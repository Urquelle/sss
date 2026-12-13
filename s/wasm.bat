@echo off
setlocal

rem * Baut den Ersteller als WebAssembly-Modul (wasm32-wasi) nach e\wasm\ *
rem * Nutzung: s\wasm.bat   (Zig 0.15 nötig; anderer Pfad über die Variable ZIG) *

for %%I in ("%~dp0..") do set "PP=%%~fI"
if not defined ZIG set "ZIG=zig"
set "Z=%PP%\e\wasm"

if exist "%Z%" rmdir /Q /S "%Z%"
mkdir "%Z%\std"

pushd "%PP%"
echo [SSS] Erstelle e\wasm\sss.wasm (C17 / zig cc)...
"%ZIG%" cc -target wasm32-wasi -std=c17 -O2 -s -DSSS_SYNTAX_ANALYSE -D_XOPEN_SOURCE=700 -D_DEFAULT_SOURCE -Werror -Wall -Wextra -Wl,-z,stack-size=8388608 -Iq b\sss.c -o e\wasm\sss.wasm
if errorlevel 1 (
    popd
    echo [SSS] Fehler beim Erstellen von sss.wasm.
    exit /b 1
)

rem Der Wirt blendet e\wasm als /sss ein; dort liegt die mitgelieferte Bibliothek
copy /Y d\std\*.sss "%Z%\std\" >nul
mkdir "%Z%\std\sammlung"
copy /Y d\std\sammlung\*.sss "%Z%\std\sammlung\" >nul
mkdir "%Z%\std\grafik"
copy /Y d\std\grafik\*.sss "%Z%\std\grafik\" >nul
popd
exit /b 0
