@echo off
setlocal enabledelayedexpansion

rem * Build-Skript für SSS (C17 mit Clang, x64) *
rem * Nutzung: s\c.bat [asan] [ohne-tests] *

for %%I in ("%~dp0..") do set "PP=%%~fI"
set "E=%PP%\e"
set "CC=clang.exe"

set "USE_ASAN=0"
set "RUN_TESTS=1"
for %%A in (%*) do (
    if /I "%%A"=="asan" set "USE_ASAN=1"
    if /I "%%A"=="ohne-tests" set "RUN_TESTS=0"
)

if not defined INCLUDE (
    set "VSWHERE=%ProgramFiles(x86)%\Microsoft Visual Studio\Installer\vswhere.exe"
    if exist "!VSWHERE!" (
        for /f "usebackq tokens=*" %%I in (`"!VSWHERE!" -latest -prerelease -products * -requires Microsoft.VisualStudio.Component.VC.Tools.x86.x64 -property installationPath 2^>nul`) do (
            set "VSINSTALL=%%I"
        )
    )
    if not defined VSINSTALL (
        for %%R in ("%ProgramFiles%\Microsoft Visual Studio" "%ProgramFiles(x86)%\Microsoft Visual Studio") do (
            if exist "%%~R" (
                for /d %%V in ("%%~R\*") do (
                    for /d %%E in ("%%~V\*") do (
                        if exist "%%~E\VC\Auxiliary\Build\vcvars64.bat" set "VSINSTALL=%%~E"
                    )
                )
            )
        )
    )
    if defined VSINSTALL (
        call "!VSINSTALL!\VC\Auxiliary\Build\vcvars64.bat" >nul 2>&1
    )
)

rem * ASan braucht gut doppelt so viel Stapel; an SEM_MAX_GESAMTTIEFE reichen 8 MiB dann nicht mehr *
set "SANFLAGS="
set "STAPEL=8388608"
if "%USE_ASAN%"=="1" (
    set "SANFLAGS=-fsanitize=address,undefined"
    set "STAPEL=16777216"
)

set "CCFLAGS=-O0 -fexec-charset=utf-8 -DSSS_SYNTAX_ANALYSE -D_CRT_SECURE_NO_WARNINGS -std=c17 -g %SANFLAGS% -Werror -Wall -Wextra -Wl,/STACK:%STAPEL% -I"%PP%\q" -I"%PP%\t""

if exist "%E%" rmdir /Q /S "%E%"
mkdir "%E%"

if "%USE_ASAN%"=="1" (
    for /f "usebackq tokens=*" %%D in (`"%CC%" -print-resource-dir 2^>nul`) do (
        if exist "%%D\lib\windows\clang_rt.asan_dynamic-x86_64.dll" (
            copy /Y "%%D\lib\windows\clang_rt.asan_dynamic-x86_64.dll" "%E%\" >nul
        )
    )
)

echo [SSS] Erstelle sss.exe (C17 / Clang)...
"%CC%" %CCFLAGS% "%PP%\b\sss.c" -o "%E%\sss.exe"
if !errorlevel! neq 0 (
    echo [SSS] Fehler beim Erstellen von sss.exe.
    exit /b 1
)

echo [SSS] Erstelle qs.exe (C17 / Clang)...
"%CC%" %CCFLAGS% "%PP%\t\qs.c" -o "%E%\qs.exe"
if !errorlevel! neq 0 (
    echo [SSS] Fehler beim Erstellen von qs.exe.
    exit /b 1
)

if "%RUN_TESTS%"=="1" (
    echo [SSS] Fuehre Testsuite aus...
    "%E%\qs.exe"
    set "QS_CODE=!errorlevel!"
    if not "!QS_CODE!"=="0" (
        rem * -1073741819 ist 0xC0000005 Zugriffsverletzung, -1073740791 ist 0xC0000409 Stapelabbruch *
        echo [SSS] Testsuite fehlgeschlagen, Exit-Code !QS_CODE!.
        exit /b 1
    )
)

exit /b 0
