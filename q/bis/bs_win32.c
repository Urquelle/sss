#include "bis/bs.h"

#include <fcntl.h>
#include <io.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <windows.h>
#include <shellapi.h>
#pragma comment(lib, "shell32.lib")

#ifndef ENABLE_VIRTUAL_TERMINAL_PROCESSING
#define ENABLE_VIRTUAL_TERMINAL_PROCESSING 0x0004
#endif

BIS_BETRIEBSSYSTEM_SPEICHER_ANFORDERN(bis_betriebssystem_speicher_anfordern)
{
    if (größe <= 0)
    {
        return NULL;
    }

    void* erg = VirtualAlloc(NULL, (SIZE_T)größe, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE);
    return erg;
}

BIS_BETRIEBSSYSTEM_SPEICHER_FREIGEBEN(bis_betriebssystem_speicher_freigeben)
{
    if (zgr != NULL)
    {
        VirtualFree(zgr, 0, MEM_RELEASE);
    }
}

// Ein Pfad braucht ein paar hundert Bytes: von der Halde, denn VirtualAlloc holte dafür jedes Mal eigene Seiten.
// Wieder abgeben mit bis_win32_weit_freigeben
static WCHAR*
bis_win32_utf8_zu_weit(BIS_text_t text)
{
    if (text.daten == NULL || text.größe <= 0)
    {
        return NULL;
    }

    int weit_anzahl = MultiByteToWideChar(
        CP_UTF8,
        0,
        text.daten,
        (int)text.größe,
        NULL,
        0);
    if (weit_anzahl <= 0)
    {
        return NULL;
    }

    WCHAR* weit = (WCHAR*)malloc((size_t)(weit_anzahl + 1) * sizeof(WCHAR));
    if (weit == NULL)
    {
        return NULL;
    }

    if (MultiByteToWideChar(CP_UTF8, 0, text.daten, (int)text.größe, weit, weit_anzahl) <= 0)
    {
        free(weit);
        return NULL;
    }

    weit[weit_anzahl] = L'\0';
    return weit;
}

static void
bis_win32_weit_freigeben(WCHAR* weit)
{
    free(weit);
}

static w32
bis_win32_weit_zu_utf8(const WCHAR* weit, char* ziel, g64 ziel_größe)
{
    if (weit == NULL || ziel == NULL || ziel_größe <= 1)
    {
        return false;
    }

    int nötig = WideCharToMultiByte(CP_UTF8, 0, weit, -1, NULL, 0, NULL, NULL);
    if (nötig <= 0 || (g64)nötig > ziel_größe)
    {
        return false;
    }

    int geschrieben = WideCharToMultiByte(CP_UTF8, 0, weit, -1, ziel, (int)ziel_größe, NULL, NULL);
    return geschrieben > 0;
}

BIS_BETRIEBSSYSTEM_DATEI_EINLESEN(bis_betriebssystem_datei_einlesen)
{
    if (erg == NULL || dateiname.daten == NULL || dateiname.größe <= 0)
    {
        return false;
    }

    WCHAR* pfad_weit = bis_win32_utf8_zu_weit(dateiname);
    if (pfad_weit == NULL)
    {
        return false;
    }

    HANDLE datei = CreateFileW(
        pfad_weit,
        GENERIC_READ,
        FILE_SHARE_READ,
        NULL,
        OPEN_EXISTING,
        FILE_ATTRIBUTE_NORMAL,
        NULL);

    bis_win32_weit_freigeben(pfad_weit);

    if (datei == INVALID_HANDLE_VALUE)
    {
        return false;
    }

    LARGE_INTEGER größe;
    if (!GetFileSizeEx(datei, &größe) || größe.QuadPart < 0)
    {
        CloseHandle(datei);
        return false;
    }

    erg->größe = größe.QuadPart;

    SIZE_T inhalt_größe = (SIZE_T)erg->größe;
    char* inhalt = (char*)bis_betriebssystem_speicher_anfordern((g64)inhalt_größe + 1);
    if (!inhalt)
    {
        CloseHandle(datei);
        return false;
    }

    SIZE_T gesamt_gelesen = 0;
    while (gesamt_gelesen < inhalt_größe)
    {
        SIZE_T rest = inhalt_größe - gesamt_gelesen;
        DWORD stück = rest > 0x7FFFFFFF ? 0x7FFFFFFF : (DWORD)rest;
        DWORD gelesen = 0;
        if (!ReadFile(datei, inhalt + gesamt_gelesen, stück, &gelesen, NULL) || gelesen == 0)
        {
            bis_betriebssystem_speicher_freigeben(inhalt);
            CloseHandle(datei);
            return false;
        }
        gesamt_gelesen += gelesen;
    }

    inhalt[inhalt_größe] = '\0';
    CloseHandle(datei);

    erg->name = dateiname;
    erg->inhalt.daten = inhalt;
    erg->inhalt.größe = erg->größe;
    erg->inhalt.länge = bis_text_länge(erg->inhalt);
    erg->ist_besitzer = true;

    return true;
}

BIS_BETRIEBSSYSTEM_DATEI_SCHREIBEN(bis_betriebssystem_datei_schreiben)
{
    if (dateiname.daten == NULL || dateiname.größe <= 0 || inhalt.größe < 0)
    {
        return false;
    }
    if (inhalt.größe > 0 && inhalt.daten == NULL)
    {
        return false;
    }

    WCHAR* pfad_weit = bis_win32_utf8_zu_weit(dateiname);
    if (pfad_weit == NULL)
    {
        return false;
    }

    HANDLE datei = CreateFileW(
        pfad_weit,
        GENERIC_WRITE,
        0,
        NULL,
        CREATE_ALWAYS,
        FILE_ATTRIBUTE_NORMAL,
        NULL);

    bis_win32_weit_freigeben(pfad_weit);

    if (datei == INVALID_HANDLE_VALUE)
    {
        return false;
    }

    SIZE_T ziel_größe = (SIZE_T)inhalt.größe;
    SIZE_T gesamt_geschrieben = 0;
    while (gesamt_geschrieben < ziel_größe)
    {
        SIZE_T rest = ziel_größe - gesamt_geschrieben;
        DWORD stück = rest > 0x7FFFFFFF ? 0x7FFFFFFF : (DWORD)rest;
        DWORD geschrieben = 0;
        if (!WriteFile(datei, inhalt.daten + gesamt_geschrieben, stück, &geschrieben, NULL) || geschrieben == 0)
        {
            CloseHandle(datei);
            return false;
        }
        gesamt_geschrieben += geschrieben;
    }

    if (!CloseHandle(datei))
    {
        return false;
    }

    return true;
}

BIS_BETRIEBSSYSTEM_DATEI_EXISTIERT(bis_betriebssystem_datei_existiert)
{
    if (dateiname.daten == NULL || dateiname.größe <= 0)
    {
        return false;
    }

    WCHAR* pfad_weit = bis_win32_utf8_zu_weit(dateiname);
    if (pfad_weit == NULL)
    {
        return false;
    }

    DWORD attr = GetFileAttributesW(pfad_weit);
    bis_win32_weit_freigeben(pfad_weit);

    if (attr == INVALID_FILE_ATTRIBUTES)
    {
        return false;
    }

    return (attr & FILE_ATTRIBUTE_DIRECTORY) == 0;
}

w32
bis_bs_datei_größe(BIS_text_t dateiname, g64* größe_erg)
{
    if (dateiname.daten == NULL || dateiname.größe <= 0 || größe_erg == NULL)
    {
        return false;
    }

    WCHAR* pfad_weit = bis_win32_utf8_zu_weit(dateiname);
    if (pfad_weit == NULL)
    {
        return false;
    }

    WIN32_FILE_ATTRIBUTE_DATA daten;
    BOOL ok = GetFileAttributesExW(pfad_weit, GetFileExInfoStandard, &daten);
    bis_win32_weit_freigeben(pfad_weit);

    if (!ok || (daten.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) != 0)
    {
        return false;
    }

    ULARGE_INTEGER größe;
    größe.LowPart = daten.nFileSizeLow;
    größe.HighPart = daten.nFileSizeHigh;
    *größe_erg = (g64)größe.QuadPart;
    return true;
}

BIS_BETRIEBSSYSTEM_DATEI_LÖSCHEN(bis_betriebssystem_datei_löschen)
{
    if (dateiname.daten == NULL || dateiname.größe <= 0)
    {
        return false;
    }

    WCHAR* pfad_weit = bis_win32_utf8_zu_weit(dateiname);
    if (pfad_weit == NULL)
    {
        return false;
    }

    BOOL ok = DeleteFileW(pfad_weit);
    bis_win32_weit_freigeben(pfad_weit);

    return ok != 0;
}

w32
bis_bs_datei_umbenennen(const char* von, const char* nach)
{
    if (von == NULL || nach == NULL)
    {
        return false;
    }

    WCHAR* von_weit = bis_win32_utf8_zu_weit(bis_text((char*)von));
    WCHAR* nach_weit = bis_win32_utf8_zu_weit(bis_text((char*)nach));
    BOOL ok = von_weit != NULL && nach_weit != NULL && MoveFileExW(von_weit, nach_weit, MOVEFILE_REPLACE_EXISTING);
    bis_win32_weit_freigeben(von_weit);
    bis_win32_weit_freigeben(nach_weit);

    return ok != 0;
}

BIS_BETRIEBSSYSTEM_KONSOLE_INIT(bis_betriebssystem_konsole_init)
{
    SetConsoleOutputCP(CP_UTF8);
    SetConsoleCP(CP_UTF8);

    DWORD std_kanäle[2] = { STD_OUTPUT_HANDLE, STD_ERROR_HANDLE };
    for (int i = 0; i < 2; ++i)
    {
        HANDLE h = GetStdHandle(std_kanäle[i]);
        if (h != NULL && h != INVALID_HANDLE_VALUE)
        {
            DWORD modus = 0;
            if (GetConsoleMode(h, &modus))
            {
                SetConsoleMode(h, modus | ENABLE_VIRTUAL_TERMINAL_PROCESSING);
            }
        }
    }
}

BIS_BETRIEBSSYSTEM_KONSOLE_IST_TERMINAL(bis_betriebssystem_konsole_ist_terminal)
{
    DWORD std_id = 0;
    if (kanal == BIS_KONSOLE_EINGABE)
    {
        std_id = STD_INPUT_HANDLE;
    }
    else if (kanal == BIS_KONSOLE_AUSGABE)
    {
        std_id = STD_OUTPUT_HANDLE;
    }
    else if (kanal == BIS_KONSOLE_FEHLER)
    {
        std_id = STD_ERROR_HANDLE;
    }
    else
    {
        return false;
    }

    HANDLE h = GetStdHandle(std_id);
    if (h == NULL || h == INVALID_HANDLE_VALUE)
    {
        return false;
    }

    if (GetFileType(h) != FILE_TYPE_CHAR)
    {
        return false;
    }

    DWORD modus = 0;
    return GetConsoleMode(h, &modus) != 0;
}

BIS_BETRIEBSSYSTEM_KONSOLE_SCHREIBEN(bis_betriebssystem_konsole_schreiben)
{
    if (text.größe < 0 || (text.größe > 0 && text.daten == NULL))
    {
        return false;
    }

    FILE* ziel = NULL;
    if (kanal == BIS_KONSOLE_AUSGABE)
    {
        ziel = stdout;
    }
    else if (kanal == BIS_KONSOLE_FEHLER)
    {
        ziel = stderr;
    }
    else
    {
        return false;
    }

    if (text.größe == 0)
    {
        return true;
    }

    size_t geschrieben = fwrite(text.daten, 1, (size_t)text.größe, ziel);
    return geschrieben == (size_t)text.größe;
}

BIS_BETRIEBSSYSTEM_KONSOLE_ZEILE_LESEN(bis_betriebssystem_konsole_zeile_lesen)
{
    if (puffer == NULL || puffer_größe <= 1)
    {
        return false;
    }

    int max_zeichen = puffer_größe > 0x7FFFFFFF ? 0x7FFFFFFF : (int)puffer_größe;
    if (fgets(puffer, max_zeichen, stdin) == NULL)
    {
        puffer[0] = '\0';
        if (länge_erg != NULL)
        {
            *länge_erg = 0;
        }
        return false;
    }

    if (länge_erg != NULL)
    {
        *länge_erg = (g64)strlen(puffer);
    }
    return true;
}

BIS_BETRIEBSSYSTEM_ZEIT_NS(bis_betriebssystem_zeit_ns)
{
    LARGE_INTEGER zähler;
    LARGE_INTEGER frequenz;
    if (!QueryPerformanceCounter(&zähler) || !QueryPerformanceFrequency(&frequenz) || frequenz.QuadPart <= 0)
    {
        return 0;
    }

    n64 z = (n64)zähler.QuadPart;
    n64 f = (n64)frequenz.QuadPart;
    n64 sekunden = z / f;
    n64 rest = z % f;

    if (f <= 1000000000ULL)
    {
        return sekunden * 1000000000ULL + (rest * 1000000000ULL) / f;
    }

    // Fallback fuer sehr hohe Frequenzen (> 1 GHz) ohne 64-Bit-Ueberlauf
    d64 bruch = ((d64)rest * 1000000000.0) / (d64)f;
    return sekunden * 1000000000ULL + (n64)bruch;
}

w32
bis_bs_vollständiger_pfad(const char* dateiname, char* ziel, g64 ziel_größe)
{
    if (dateiname == NULL || dateiname[0] == '\0' || ziel == NULL || ziel_größe <= 1)
    {
        return false;
    }

    WCHAR* pfad_weit = bis_win32_utf8_zu_weit(bis_text((char*)dateiname));
    if (pfad_weit == NULL)
    {
        return false;
    }

    DWORD nötig = GetFullPathNameW(pfad_weit, 0, NULL, NULL);
    if (nötig == 0)
    {
        bis_win32_weit_freigeben(pfad_weit);
        return false;
    }

    WCHAR* voll_weit = (WCHAR*)malloc((size_t)(nötig + 1) * sizeof(WCHAR));
    if (voll_weit == NULL)
    {
        bis_win32_weit_freigeben(pfad_weit);
        return false;
    }

    DWORD geschrieben = GetFullPathNameW(pfad_weit, nötig, voll_weit, NULL);
    bis_win32_weit_freigeben(pfad_weit);

    if (geschrieben == 0 || geschrieben >= nötig)
    {
        bis_win32_weit_freigeben(voll_weit);
        return false;
    }

    w32 ok = bis_win32_weit_zu_utf8(voll_weit, ziel, ziel_größe);
    bis_win32_weit_freigeben(voll_weit);
    return ok;
}

w32
bis_bs_programm_verzeichnis(char* ziel, g64 ziel_größe)
{
    if (ziel == NULL || ziel_größe <= 1)
    {
        return false;
    }

    WCHAR pfad_weit[4096];
    DWORD n = GetModuleFileNameW(NULL, pfad_weit, 4096);
    if (n == 0 || n >= 4096)
    {
        return false;
    }
    while (n > 0 && pfad_weit[n - 1] != L'\\' && pfad_weit[n - 1] != L'/')
    {
        --n;
    }
    if (n == 0)
    {
        return false;
    }
    pfad_weit[n - 1] = L'\0';

    return WideCharToMultiByte(CP_UTF8, 0, pfad_weit, -1, ziel, (int)ziel_größe, NULL, NULL) > 0;
}

w32
bis_bs_programm_suchen(const char* name, char* ziel, g64 ziel_größe)
{
    if (name == NULL || name[0] == '\0' || ziel == NULL || ziel_größe <= 1)
    {
        return false;
    }

    WCHAR* name_weit = bis_win32_utf8_zu_weit(bis_text((char*)name));
    if (name_weit == NULL)
    {
        return false;
    }
    WCHAR pfad_weit[4096];
    DWORD n = SearchPathW(NULL, name_weit, L".exe", 4096, pfad_weit, NULL);
    bis_win32_weit_freigeben(name_weit);
    if (n == 0 || n >= 4096)
    {
        return false;
    }
    return WideCharToMultiByte(CP_UTF8, 0, pfad_weit, -1, ziel, (int)ziel_größe, NULL, NULL) > 0;
}

w32
bis_bs_zwischenspeicher_verzeichnis(char* ziel, g64 ziel_größe)
{
    if (ziel == NULL || ziel_größe <= 1)
    {
        return false;
    }

    static const WCHAR* const ordner[] = { L"\\sss", L"\\zwischenspeicher" };
    WCHAR pfad_weit[4096];
    DWORD n = GetEnvironmentVariableW(L"LOCALAPPDATA", pfad_weit, 4096);
    if (n == 0 || n >= 4096 - 32)
    {
        return false;
    }
    for (size_t i = 0; i < sizeof(ordner) / sizeof(ordner[0]); ++i)
    {
        wcscat(pfad_weit, ordner[i]);
        if (!CreateDirectoryW(pfad_weit, NULL) && GetLastError() != ERROR_ALREADY_EXISTS)
        {
            return false;
        }
    }
    return WideCharToMultiByte(CP_UTF8, 0, pfad_weit, -1, ziel, (int)ziel_größe, NULL, NULL) > 0;
}

w32
bis_bs_zustand_verzeichnis(char* ziel, g64 ziel_größe)
{
    WCHAR pfad_weit[4096];
    DWORD n = GetEnvironmentVariableW(L"LOCALAPPDATA", pfad_weit, 4096);
    if (ziel == NULL || ziel_größe <= 1 || n == 0 || n >= 4096 - 32)
    {
        return false;
    }
    wcscat(pfad_weit, L"\\sss");
    if (!CreateDirectoryW(pfad_weit, NULL) && GetLastError() != ERROR_ALREADY_EXISTS)
    {
        return false;
    }
    return WideCharToMultiByte(CP_UTF8, 0, pfad_weit, -1, ziel, (int)ziel_größe, NULL, NULL) > 0;
}

w32
bis_bs_datei_anhängen(const char* pfad, BIS_text_t text)
{
    WCHAR* weit = bis_win32_utf8_zu_weit(bis_text((char*)pfad));
    if (weit == NULL)
    {
        return false;
    }
    HANDLE h = CreateFileW(weit, FILE_APPEND_DATA, FILE_SHARE_READ | FILE_SHARE_WRITE, NULL, OPEN_ALWAYS,
        FILE_ATTRIBUTE_NORMAL, NULL);
    bis_win32_weit_freigeben(weit);
    if (h == INVALID_HANDLE_VALUE)
    {
        return false;
    }
    // Ein einziger Ruf: Zwei Sitzungen zugleich mischen ihre Zeilen dann nicht
    DWORD geschrieben = 0;
    BOOL ok = WriteFile(h, text.daten, (DWORD)text.größe, &geschrieben, NULL);
    CloseHandle(h);
    return ok && geschrieben == (DWORD)text.größe;
}

static DWORD bis_win32_konsole_vorher;
static w32 bis_win32_konsole_ist_roh;
static WCHAR bis_win32_konsole_halb; // erste Hälfte eines Zeichens aus zwei WCHAR

w32
bis_bs_konsole_roh(w32 ein)
{
    if (ein == bis_win32_konsole_ist_roh)
    {
        return true;
    }
    HANDLE eingabe = GetStdHandle(STD_INPUT_HANDLE);
    if (!ein)
    {
        bis_win32_konsole_ist_roh = false;
        return SetConsoleMode(eingabe, bis_win32_konsole_vorher) != 0;
    }

    DWORD ausgabe_modus = 0;
    if (!GetConsoleMode(GetStdHandle(STD_OUTPUT_HANDLE), &ausgabe_modus) ||
        (ausgabe_modus & ENABLE_VIRTUAL_TERMINAL_PROCESSING) == 0 ||
        !GetConsoleMode(eingabe, &bis_win32_konsole_vorher))
    {
        return false;
    }
    DWORD roh = bis_win32_konsole_vorher;
    roh &= ~(DWORD)(ENABLE_LINE_INPUT | ENABLE_ECHO_INPUT | ENABLE_PROCESSED_INPUT | ENABLE_MOUSE_INPUT);
    roh |= ENABLE_VIRTUAL_TERMINAL_INPUT | ENABLE_WINDOW_INPUT;
    if (!SetConsoleMode(eingabe, roh))
    {
        return false;
    }
    bis_win32_konsole_ist_roh = true;
    return true;
}

g64
bis_bs_konsole_tasten_lesen(char* puffer, g64 größe, g32 millisekunden)
{
    HANDLE eingabe = GetStdHandle(STD_INPUT_HANDLE);
    ULONGLONG ende = GetTickCount64() + (millisekunden > 0 ? (ULONGLONG)millisekunden : 0);
    for (;;)
    {
        DWORD rest = INFINITE;
        if (millisekunden >= 0)
        {
            ULONGLONG jetzt = GetTickCount64();
            rest = jetzt < ende ? (DWORD)(ende - jetzt) : 0;
        }
        DWORD stand = WaitForSingleObject(eingabe, rest);
        if (stand != WAIT_OBJECT_0)
        {
            return stand == WAIT_TIMEOUT ? 0 : -1;
        }

        // Ein Zeichen aus UTF-16 braucht höchstens drei Byte in UTF-8, ein Paar vier
        INPUT_RECORD ereignisse[64];
        DWORD platz = (DWORD)(größe / 4);
        DWORD anzahl = 0;
        if (platz == 0 || !ReadConsoleInputW(eingabe, ereignisse, platz < 64 ? platz : 64, &anzahl))
        {
            return -1;
        }

        g64 erg = 0;
        w32 neue_größe = false;
        for (DWORD i = 0; i < anzahl; ++i)
        {
            if (ereignisse[i].EventType == WINDOW_BUFFER_SIZE_EVENT)
            {
                neue_größe = true;
            }
            if (ereignisse[i].EventType != KEY_EVENT)
            {
                continue;
            }
            const KEY_EVENT_RECORD* t = &ereignisse[i].Event.KeyEvent;
            WCHAR z = t->uChar.UnicodeChar;
            // Mit Alt und dem Ziffernblock eingegebene Zeichen kommen beim Loslassen von Alt
            if (z == 0 || (!t->bKeyDown && t->wVirtualKeyCode != VK_MENU))
            {
                continue;
            }
            if (IS_HIGH_SURROGATE(z))
            {
                bis_win32_konsole_halb = z;
                continue;
            }
            WCHAR paar[2] = { bis_win32_konsole_halb, z };
            w32 ist_paar = IS_LOW_SURROGATE(z) && bis_win32_konsole_halb != 0;
            bis_win32_konsole_halb = 0;
            char utf8[4];
            int n = WideCharToMultiByte(CP_UTF8, 0, ist_paar ? paar : &z, ist_paar ? 2 : 1, utf8, 4, NULL, NULL);
            for (WORD k = 0; k < (t->wRepeatCount > 0 ? t->wRepeatCount : 1) && n > 0 && erg + n <= größe; ++k)
            {
                memcpy(puffer + erg, utf8, (size_t)n);
                erg += n;
            }
        }
        if (erg > 0 || neue_größe)
        {
            return erg;
        }
    }
}

w32
bis_bs_konsole_größe(g32* spalten, g32* zeilen)
{
    CONSOLE_SCREEN_BUFFER_INFO info;
    if (!GetConsoleScreenBufferInfo(GetStdHandle(STD_OUTPUT_HANDLE), &info))
    {
        return false;
    }
    *spalten = info.srWindow.Right - info.srWindow.Left + 1;
    *zeilen = info.srWindow.Bottom - info.srWindow.Top + 1;
    return true;
}

w32
bis_bs_erweiterungen_verzeichnis(char* ziel, g64 ziel_größe)
{
    WCHAR pfad_weit[4096];
    DWORD n = GetEnvironmentVariableW(L"LOCALAPPDATA", pfad_weit, 4096);
    if (ziel == NULL || ziel_größe <= 1 || n == 0 || n >= 4096 - 32)
    {
        return false;
    }
    wcscat(pfad_weit, L"\\sss\\erweiterungen");
    return WideCharToMultiByte(CP_UTF8, 0, pfad_weit, -1, ziel, (int)ziel_größe, NULL, NULL) > 0;
}

w32
bis_bs_arbeitsverzeichnis(char* ziel, g64 ziel_größe)
{
    if (ziel == NULL || ziel_größe <= 1)
    {
        return false;
    }

    DWORD nötig = GetCurrentDirectoryW(0, NULL);
    if (nötig == 0)
    {
        return false;
    }

    WCHAR* verz_weit = (WCHAR*)bis_betriebssystem_speicher_anfordern((g64)(nötig + 1) * (g64)sizeof(WCHAR));
    if (verz_weit == NULL)
    {
        return false;
    }

    DWORD geschrieben = GetCurrentDirectoryW(nötig, verz_weit);
    if (geschrieben == 0 || geschrieben >= nötig)
    {
        bis_betriebssystem_speicher_freigeben(verz_weit);
        return false;
    }

    w32 ok = bis_win32_weit_zu_utf8(verz_weit, ziel, ziel_größe);
    bis_betriebssystem_speicher_freigeben(verz_weit);
    return ok;
}

void
bis_bs_konsole_binär_modus(void)
{
    (void)_setmode(_fileno(stdin), _O_BINARY);
    (void)_setmode(_fileno(stdout), _O_BINARY);
}

w32
bis_bs_speicher_lesen(const void* quelle, void* ziel, g64 größe)
{
    SIZE_T gelesen = 0;
    return größe >= 0 && ReadProcessMemory(GetCurrentProcess(), quelle, ziel, (SIZE_T)größe, &gelesen) &&
        gelesen == (SIZE_T)größe;
}

w32
bis_bs_leitungen_trennen(FILE** ein, FILE** aus, FILE** programm, FILE** eingabe, FILE** einwurf)
{
    fflush(stdout);
    fflush(stderr);
    int enden[2];
    int ein_enden[2];
    int ein_fd = _dup(_fileno(stdin));
    int aus_fd = _dup(_fileno(stdout));
    if (ein_fd < 0 || aus_fd < 0 || _pipe(ein_enden, 65536, _O_BINARY | _O_NOINHERIT) != 0 ||
        _pipe(enden, 65536, _O_BINARY | _O_NOINHERIT) != 0)
    {
        return false;
    }
    // _dup2 setzt für 0 bis 2 auch die Kanäle, die GetStdHandle liefert
    if (_dup2(ein_enden[0], _fileno(stdin)) != 0 || _dup2(enden[1], _fileno(stdout)) != 0 ||
        _dup2(enden[1], _fileno(stderr)) != 0)
    {
        return false;
    }
    _close(ein_enden[0]);
    (void)_setmode(ein_fd, _O_BINARY);
    (void)_setmode(aus_fd, _O_BINARY);
    *ein = _fdopen(ein_fd, "rb");
    *aus = _fdopen(aus_fd, "wb");
    *programm = _fdopen(enden[0], "rb");
    *eingabe = _fdopen(ein_enden[1], "wb");
    *einwurf = _fdopen(enden[1], "wb");
    return *ein != NULL && *aus != NULL && *programm != NULL && *eingabe != NULL && *einwurf != NULL;
}

w32
bis_bs_eingabe_aus_datei(const char* pfad)
{
    WCHAR* pfad_weit = bis_win32_utf8_zu_weit(bis_text((char*)pfad));
    if (pfad_weit == NULL)
    {
        return false;
    }
    int datei = _wopen(pfad_weit, _O_RDONLY | _O_BINARY);
    bis_win32_weit_freigeben(pfad_weit);
    if (datei < 0)
    {
        return false;
    }
    w32 erg = _dup2(datei, _fileno(stdin)) == 0;
    _close(datei);
    return erg;
}

void
bis_bs_prozess_abbrechen(int code)
{
    TerminateProcess(GetCurrentProcess(), (UINT)code);
}

void
bis_bs_leitungen_programm_schließen(void)
{
    fflush(stdout);
    fflush(stderr);
    int leer = _open("NUL", _O_WRONLY | _O_BINARY);
    if (leer >= 0)
    {
        (void)_dup2(leer, _fileno(stdout));
        (void)_dup2(leer, _fileno(stderr));
        _close(leer);
    }
}

g64
bis_bs_leitung_lesen(FILE* leitung, char* puffer, g64 größe)
{
    int n = _read(_fileno(leitung), puffer, größe > 65536 ? 65536u : (unsigned)größe);
    return n > 0 ? n : 0;
}

w32
bis_bs_leitung_schreiben(FILE* leitung, const char* daten, g64 größe)
{
    while (größe > 0)
    {
        int n = _write(_fileno(leitung), daten, größe > 65536 ? 65536u : (unsigned)größe);
        if (n <= 0)
        {
            return false;
        }
        daten += n;
        größe -= n;
    }
    return true;
}

_Static_assert(sizeof(HANDLE) <= sizeof(((BIS_faden_t*)0)->roh), "BIS_faden_t roh zu klein");
_Static_assert(sizeof(SRWLOCK) <= sizeof(((BIS_sperre_t*)0)->roh), "BIS_sperre_t roh zu klein");
_Static_assert(sizeof(SRWLOCK) <= sizeof(((BIS_rw_sperre_t*)0)->roh), "BIS_rw_sperre_t roh zu klein");
_Static_assert(sizeof(CONDITION_VARIABLE) <= sizeof(((BIS_bedingung_t*)0)->roh), "BIS_bedingung_t roh zu klein");

static DWORD WINAPI
bis_win32_faden_einstieg(LPVOID parameter)
{
    BIS_faden_t* faden = (BIS_faden_t*)parameter;
    if (faden != NULL && faden->funktion != NULL)
    {
        faden->funktion(faden->kontext);
    }
    return 0;
}

void
bis_bs_schlafen_ms(n32 millisekunden)
{
    Sleep((DWORD)millisekunden);
}

#if !defined(CREATE_WAITABLE_TIMER_HIGH_RESOLUTION)
#define CREATE_WAITABLE_TIMER_HIGH_RESOLUTION 0x00000002 // ab Windows 10, Fassung 1803
#endif
#define BIS_WIN32_ZEITSCHRITTE_JE_US 10 // Windows zählt in Schritten von 100 ns

void
bis_bs_takt_init(BIS_takt_t* takt)
{
    takt->uhr = CreateWaitableTimerExW(NULL, NULL, CREATE_WAITABLE_TIMER_HIGH_RESOLUTION, TIMER_ALL_ACCESS);
}

void
bis_bs_takt_warten(BIS_takt_t* takt, n32 mikrosekunden)
{
    LARGE_INTEGER frist = { .QuadPart = -(LONGLONG)mikrosekunden * BIS_WIN32_ZEITSCHRITTE_JE_US };
    if (takt->uhr == NULL || !SetWaitableTimer(takt->uhr, &frist, 0, NULL, NULL, FALSE) ||
        WaitForSingleObject(takt->uhr, INFINITE) != WAIT_OBJECT_0)
    {
        Sleep((DWORD)(mikrosekunden / 1000U));
    }
}

void
bis_bs_takt_zerstören(BIS_takt_t* takt)
{
    if (takt->uhr != NULL)
    {
        CloseHandle(takt->uhr);
        takt->uhr = NULL;
    }
}

n32
bis_bs_cpu_kerne(void)
{
    // Ohne Einschränkung nennt Windows bei mehr als 64 Kernen nur die Maske einer Gruppe oder 0
    DWORD_PTR erlaubt = 0;
    DWORD_PTR alle = 0;
    if (GetProcessAffinityMask(GetCurrentProcess(), &erlaubt, &alle) && erlaubt != 0 && erlaubt != alle)
    {
        return (n32)__builtin_popcountll((n64)erlaubt);
    }
    DWORD n = GetActiveProcessorCount(ALL_PROCESSOR_GROUPS);
    return n > 0 ? (n32)n : 1U;
}

w32
bis_bs_faden_starten(BIS_faden_t* faden, BIS_faden_fn funktion, void* kontext)
{
    if (faden == NULL || funktion == NULL)
    {
        return false;
    }

    memset(faden, 0, sizeof(BIS_faden_t));
    faden->funktion = funktion;
    faden->kontext = kontext;

    HANDLE h = CreateThread(NULL, 0, bis_win32_faden_einstieg, faden, 0, NULL);
    if (h == NULL)
    {
        return false;
    }

    memcpy(faden->roh, &h, sizeof(HANDLE));
    faden->gültig = true;
    return true;
}

w32
bis_bs_faden_warten(BIS_faden_t* faden)
{
    if (faden == NULL || !faden->gültig)
    {
        return false;
    }

    HANDLE h = NULL;
    memcpy(&h, faden->roh, sizeof(HANDLE));
    DWORD erg = WaitForSingleObject(h, INFINITE);
    CloseHandle(h);
    faden->gültig = false;
    memset(faden->roh, 0, sizeof(faden->roh));
    return erg == WAIT_OBJECT_0;
}

void
bis_bs_sperre_init(BIS_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    InitializeSRWLock((SRWLOCK*)(void*)sperre->roh);
}

void
bis_bs_sperre_zerstören(BIS_sperre_t* sperre)
{
    (void)sperre;
}

void
bis_bs_sperre_sperren(BIS_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    AcquireSRWLockExclusive((SRWLOCK*)(void*)sperre->roh);
}

void
bis_bs_sperre_entsperren(BIS_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    ReleaseSRWLockExclusive((SRWLOCK*)(void*)sperre->roh);
}

void
bis_bs_rw_sperre_init(BIS_rw_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    InitializeSRWLock((SRWLOCK*)(void*)sperre->roh);
}

void
bis_bs_rw_sperre_zerstören(BIS_rw_sperre_t* sperre)
{
    (void)sperre;
}

void
bis_bs_rw_sperre_lesen_sperren(BIS_rw_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    AcquireSRWLockShared((SRWLOCK*)(void*)sperre->roh);
}

void
bis_bs_rw_sperre_lesen_entsperren(BIS_rw_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    ReleaseSRWLockShared((SRWLOCK*)(void*)sperre->roh);
}

void
bis_bs_rw_sperre_schreiben_sperren(BIS_rw_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    AcquireSRWLockExclusive((SRWLOCK*)(void*)sperre->roh);
}

void
bis_bs_rw_sperre_schreiben_entsperren(BIS_rw_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    ReleaseSRWLockExclusive((SRWLOCK*)(void*)sperre->roh);
}

void
bis_bs_bedingung_init(BIS_bedingung_t* bedingung)
{
    if (bedingung == NULL)
    {
        return;
    }
    InitializeConditionVariable((CONDITION_VARIABLE*)(void*)bedingung->roh);
}

void
bis_bs_bedingung_zerstören(BIS_bedingung_t* bedingung)
{
    (void)bedingung;
}

void
bis_bs_bedingung_warten(BIS_bedingung_t* bedingung, BIS_sperre_t* sperre)
{
    if (bedingung == NULL || sperre == NULL)
    {
        return;
    }
    SleepConditionVariableSRW(
        (CONDITION_VARIABLE*)(void*)bedingung->roh,
        (SRWLOCK*)(void*)sperre->roh,
        INFINITE,
        0);
}

void
bis_bs_bedingung_wecken_einen(BIS_bedingung_t* bedingung)
{
    if (bedingung == NULL)
    {
        return;
    }
    WakeConditionVariable((CONDITION_VARIABLE*)(void*)bedingung->roh);
}

void
bis_bs_bedingung_wecken_alle(BIS_bedingung_t* bedingung)
{
    if (bedingung == NULL)
    {
        return;
    }
    WakeAllConditionVariable((CONDITION_VARIABLE*)(void*)bedingung->roh);
}

static void
bis_win32_arg_anfügen(char* ziel, g64 kapazität, g64* pos, const char* arg)
{
    if (arg == NULL)
    {
        return;
    }

    w32 braucht_zitat = (arg[0] == '\0');
    for (const char* p = arg; *p != '\0'; ++p)
    {
        if (*p == ' ' || *p == '\t' || *p == '"' || *p == '\n')
        {
            braucht_zitat = true;
            break;
        }
    }

    if (!braucht_zitat)
    {
        for (const char* p = arg; *p != '\0' && *pos + 1 < kapazität; ++p)
        {
            ziel[(*pos)++] = *p;
        }
        return;
    }

    if (*pos + 1 < kapazität) ziel[(*pos)++] = '"';
    g32 rückstriche = 0;
    for (const char* p = arg; *p != '\0'; ++p)
    {
        if (*p == '\\')
        {
            rückstriche += 1;
        }
        else if (*p == '"')
        {
            for (g32 k = 0; k < rückstriche * 2 + 1 && *pos + 1 < kapazität; ++k)
            {
                ziel[(*pos)++] = '\\';
            }
            if (*pos + 1 < kapazität) ziel[(*pos)++] = '"';
            rückstriche = 0;
        }
        else
        {
            for (g32 k = 0; k < rückstriche && *pos + 1 < kapazität; ++k)
            {
                ziel[(*pos)++] = '\\';
            }
            rückstriche = 0;
            if (*pos + 1 < kapazität) ziel[(*pos)++] = *p;
        }
    }
    for (g32 k = 0; k < rückstriche * 2 && *pos + 1 < kapazität; ++k)
    {
        ziel[(*pos)++] = '\\';
    }
    if (*pos + 1 < kapazität) ziel[(*pos)++] = '"';
}

BIS_BETRIEBSSYSTEM_PROZESS_AUSFÜHREN(bis_betriebssystem_prozess_ausführen)
{
    if (argumente == NULL || anzahl <= 0 || argumente[0] == NULL || argumente[0][0] == '\0')
    {
        return false;
    }
    if (ausgabe_puffer != NULL && ausgabe_größe > 0)
    {
        ausgabe_puffer[0] = '\0';
    }
    if (ausgabe_länge_erg != NULL)
    {
        *ausgabe_länge_erg = 0;
    }

    g64 kap = 32768;
    char* befehl_utf8 = (char*)bis_betriebssystem_speicher_anfordern(kap);
    if (befehl_utf8 == NULL)
    {
        return false;
    }

    g64 pos = 0;
    for (g32 i = 0; i < anzahl; ++i)
    {
        if (i > 0 && pos + 1 < kap)
        {
            befehl_utf8[pos++] = ' ';
        }
        bis_win32_arg_anfügen(befehl_utf8, kap, &pos, argumente[i] != NULL ? argumente[i] : "");

        // INFO: CreateProcessW findet einen relativen Programmpfad mit '/' nicht ("e/x.exe").
        //       Nur den Programmnamen umschreiben, die Argumente bleiben unverändert.
        if (i == 0)
        {
            for (g64 k = 0; k < pos; ++k)
            {
                if (befehl_utf8[k] == '/')
                {
                    befehl_utf8[k] = '\\';
                }
            }
        }
    }
    befehl_utf8[pos] = '\0';

    BIS_text_t befehl_txt = { .daten = befehl_utf8, .größe = (g32)pos, .länge = 0 };
    WCHAR* befehl_weit = bis_win32_utf8_zu_weit(befehl_txt);
    bis_betriebssystem_speicher_freigeben(befehl_utf8);
    if (befehl_weit == NULL)
    {
        return false;
    }

    w32 erfassen = (ausgabe_puffer != NULL && ausgabe_größe > 0);
    HANDLE lese_rohr = NULL;
    HANDLE schreib_rohr = NULL;
    if (erfassen)
    {
        SECURITY_ATTRIBUTES sa = {
            .nLength = (DWORD)sizeof(SECURITY_ATTRIBUTES),
            .lpSecurityDescriptor = NULL,
            .bInheritHandle = TRUE,
        };
        if (!CreatePipe(&lese_rohr, &schreib_rohr, &sa, 0))
        {
            bis_win32_weit_freigeben(befehl_weit);
            return false;
        }
        SetHandleInformation(lese_rohr, HANDLE_FLAG_INHERIT, 0);
    }

    STARTUPINFOEXW si = {0};
    si.StartupInfo.cb = (DWORD)sizeof(STARTUPINFOW);
    DWORD merkmale = 0;
    HANDLE erben[2] = {0};
    if (erfassen)
    {
        si.StartupInfo.dwFlags = STARTF_USESTDHANDLES;
        si.StartupInfo.hStdOutput = schreib_rohr;
        si.StartupInfo.hStdError = schreib_rohr;
        si.StartupInfo.hStdInput = GetStdHandle(STD_INPUT_HANDLE);

        // Nur diese Kennungen vererben: sonst bekäme ein gleichzeitig aus einem anderen Faden gestarteter
        // Prozess auch dieses Rohr, und das Lesen unten endete erst mit ihm
        DWORD anzahl_erben = 0;
        DWORD eigenschaften = 0;
        erben[anzahl_erben++] = schreib_rohr;
        if (si.StartupInfo.hStdInput != NULL && si.StartupInfo.hStdInput != INVALID_HANDLE_VALUE &&
            GetHandleInformation(si.StartupInfo.hStdInput, &eigenschaften) &&
            (eigenschaften & HANDLE_FLAG_INHERIT) != 0)
        {
            erben[anzahl_erben++] = si.StartupInfo.hStdInput;
        }
        SIZE_T listen_größe = 0;
        InitializeProcThreadAttributeList(NULL, 1, 0, &listen_größe);
        LPPROC_THREAD_ATTRIBUTE_LIST liste =
            (LPPROC_THREAD_ATTRIBUTE_LIST)bis_betriebssystem_speicher_anfordern((g64)listen_größe);
        if (liste != NULL && InitializeProcThreadAttributeList(liste, 1, 0, &listen_größe))
        {
            if (UpdateProcThreadAttribute(liste, 0, PROC_THREAD_ATTRIBUTE_HANDLE_LIST,
                    erben, anzahl_erben * sizeof(HANDLE), NULL, NULL))
            {
                si.StartupInfo.cb = (DWORD)sizeof(STARTUPINFOEXW);
                si.lpAttributeList = liste;
                merkmale = EXTENDED_STARTUPINFO_PRESENT;
            }
            else
            {
                DeleteProcThreadAttributeList(liste);
            }
        }
        if (merkmale == 0 && liste != NULL)
        {
            bis_betriebssystem_speicher_freigeben(liste);
        }
    }

    PROCESS_INFORMATION pi = {0};
    BOOL gestartet = CreateProcessW(
        NULL,
        befehl_weit,
        NULL,
        NULL,
        erfassen ? TRUE : FALSE,
        merkmale,
        NULL,
        NULL,
        &si.StartupInfo,
        &pi);
    if (si.lpAttributeList != NULL)
    {
        DeleteProcThreadAttributeList(si.lpAttributeList);
        bis_betriebssystem_speicher_freigeben(si.lpAttributeList);
    }

    bis_win32_weit_freigeben(befehl_weit);

    if (schreib_rohr != NULL)
    {
        CloseHandle(schreib_rohr);
        schreib_rohr = NULL;
    }

    if (!gestartet)
    {
        if (lese_rohr != NULL)
        {
            CloseHandle(lese_rohr);
        }
        return false;
    }

    g64 gesamt_gelesen = 0;
    if (erfassen && lese_rohr != NULL)
    {
        char tmp[1024];
        DWORD gelesen = 0;
        while (ReadFile(lese_rohr, tmp, (DWORD)sizeof(tmp), &gelesen, NULL) && gelesen > 0)
        {
            g64 kopierbar = ausgabe_größe - 1 - gesamt_gelesen;
            if (kopierbar > 0)
            {
                g64 n = (g64)gelesen < kopierbar ? (g64)gelesen : kopierbar;
                memcpy(ausgabe_puffer + gesamt_gelesen, tmp, (size_t)n);
                gesamt_gelesen += n;
            }
        }
        ausgabe_puffer[gesamt_gelesen] = '\0';
        CloseHandle(lese_rohr);
        lese_rohr = NULL;
    }

    WaitForSingleObject(pi.hProcess, INFINITE);
    DWORD exit_code = 0;
    GetExitCodeProcess(pi.hProcess, &exit_code);
    CloseHandle(pi.hThread);
    CloseHandle(pi.hProcess);

    if (rückgabe_code_erg != NULL)
    {
        *rückgabe_code_erg = (g32)exit_code;
    }
    if (ausgabe_länge_erg != NULL)
    {
        *ausgabe_länge_erg = gesamt_gelesen;
    }
    return true;
}

void
bis_bs_argumente_utf8(int* argc, char*** argv)
{
    if (argc == NULL || argv == NULL)
    {
        return;
    }

    int anzahl = 0;
    LPWSTR* weit = CommandLineToArgvW(GetCommandLineW(), &anzahl);
    if (weit == NULL)
    {
        return; // Argumente bleiben wie von main() geliefert
    }

    // Ein Block für die Zeigerliste und alle Zeichenketten
    size_t größe = ((size_t)anzahl + 1) * sizeof(char*);
    for (int i = 0; i < anzahl; ++i)
    {
        größe += (size_t)WideCharToMultiByte(CP_UTF8, 0, weit[i], -1, NULL, 0, NULL, NULL);
    }

    char** liste = (char**)malloc(größe);
    if (liste != NULL)
    {
        char* ziel = (char*)(liste + anzahl + 1);
        char* ende = (char*)liste + größe;
        for (int i = 0; i < anzahl; ++i)
        {
            int länge = WideCharToMultiByte(CP_UTF8, 0, weit[i], -1, ziel, (int)(ende - ziel), NULL, NULL);
            liste[i] = ziel;
            ziel += länge;
        }
        liste[anzahl] = NULL;
        *argc = anzahl;
        *argv = liste;
    }

    LocalFree(weit);
}

static void*
bis_win32_bibliothek_laden(const char* pfad, DWORD merkmale)
{
    WCHAR* weit = bis_win32_utf8_zu_weit(bis_text((char*)pfad));
    if (weit == NULL)
    {
        return NULL;
    }
    for (WCHAR* z = weit; *z != L'\0'; ++z)
    {
        if (*z == L'/')
        {
            *z = L'\\';
        }
    }
    // Eine fehlende Abhängigkeit darf kein Meldungsfenster öffnen
    DWORD vorher = 0;
    SetThreadErrorMode(SEM_FAILCRITICALERRORS, &vorher);
    HMODULE erg = LoadLibraryExW(weit, NULL, merkmale);
    SetThreadErrorMode(vorher, NULL);
    bis_win32_weit_freigeben(weit);
    return (void*)erg;
}

void*
bis_bs_bibliothek_laden(const char* pfad)
{
    return bis_win32_bibliothek_laden(pfad, 0);
}

void*
bis_bs_bibliothek_laden_genau(const char* pfad)
{
    return bis_win32_bibliothek_laden(pfad, LOAD_LIBRARY_SEARCH_DLL_LOAD_DIR | LOAD_LIBRARY_SEARCH_DEFAULT_DIRS);
}

void*
bis_bs_bibliothek_symbol(void* bibliothek, const char* name)
{
    if (bibliothek == NULL)
    {
        return NULL;
    }
    FARPROC adresse = GetProcAddress((HMODULE)bibliothek, name);
    void* erg = NULL;
    memcpy(&erg, &adresse, sizeof(erg));
    return erg;
}

void
bis_bs_bibliothek_schließen(void* bibliothek)
{
    if (bibliothek != NULL)
    {
        FreeLibrary((HMODULE)bibliothek);
    }
}

void*
bis_bs_code_anlegen(const n8* code, g64 größe)
{
    void* erg = bis_betriebssystem_speicher_anfordern(größe);
    if (erg == NULL)
    {
        return NULL;
    }
    memcpy(erg, code, (size_t)größe);
    DWORD alt = 0;
    if (!VirtualProtect(erg, (SIZE_T)größe, PAGE_EXECUTE_READ, &alt))
    {
        bis_betriebssystem_speicher_freigeben(erg);
        return NULL;
    }
    FlushInstructionCache(GetCurrentProcess(), erg, (SIZE_T)größe);
    return erg;
}

void
bis_bs_code_freigeben(void* code, g64 größe)
{
    (void)größe;
    bis_betriebssystem_speicher_freigeben(code);
}

void*
bis_bs_code_bereich_anlegen(g64 größe)
{
    return VirtualAlloc(NULL, (SIZE_T)größe, MEM_RESERVE, PAGE_NOACCESS);
}

w32
bis_bs_code_bereich_schreiben(void* bereich, g64 versatz, const n8* code, g64 größe)
{
    n8* ziel = (n8*)bereich + versatz;
    DWORD alt = 0;
    // Belegen lässt schon belegte Seiten stehen, aber erst VirtualProtect macht auch sie beschreibbar
    if (VirtualAlloc(ziel, (SIZE_T)größe, MEM_COMMIT, PAGE_READWRITE) == NULL ||
        !VirtualProtect(ziel, (SIZE_T)größe, PAGE_READWRITE, &alt))
    {
        return false;
    }
    memcpy(ziel, code, (size_t)größe);
    if (!VirtualProtect(ziel, (SIZE_T)größe, PAGE_EXECUTE_READ, &alt))
    {
        return false;
    }
    FlushInstructionCache(GetCurrentProcess(), ziel, (SIZE_T)größe);
    return true;
}

void
bis_bs_code_bereich_freigeben(void* bereich, g64 größe)
{
    (void)größe;
    bis_betriebssystem_speicher_freigeben(bereich);
}

void*
bis_bs_bereich_reservieren(n64 größe)
{
    return VirtualAlloc(NULL, (SIZE_T)größe, MEM_RESERVE, PAGE_READWRITE);
}

w32
bis_bs_bereich_belegen(void* anfang, n64 größe)
{
    return VirtualAlloc(anfang, (SIZE_T)größe, MEM_COMMIT, PAGE_READWRITE) != NULL;
}

void
bis_bs_bereich_freigeben(void* bereich, n64 größe)
{
    (void)größe;
    bis_betriebssystem_speicher_freigeben(bereich);
}

w32
bis_bs_hat_fäden(void)
{
    return true;
}

w32
bis_bs_hat_verknüpfungen(void)
{
    return true;
}

w32
bis_bs_verzeichnis_anlegen(const char* pfad)
{
    WCHAR* weit = pfad != NULL ? bis_win32_utf8_zu_weit(bis_text((char*)pfad)) : NULL;
    if (weit == NULL)
    {
        return false;
    }
    w32 erg = CreateDirectoryW(weit, NULL) != 0;
    if (!erg && GetLastError() == ERROR_ALREADY_EXISTS)
    {
        DWORD art = GetFileAttributesW(weit);
        erg = art != INVALID_FILE_ATTRIBUTES && (art & FILE_ATTRIBUTE_DIRECTORY) != 0;
    }
    bis_win32_weit_freigeben(weit);
    return erg;
}

w32
bis_bs_verzeichnis_löschen(const char* pfad)
{
    WCHAR* weit = pfad != NULL ? bis_win32_utf8_zu_weit(bis_text((char*)pfad)) : NULL;
    w32 erg = weit != NULL && RemoveDirectoryW(weit) != 0;
    bis_win32_weit_freigeben(weit);
    return erg;
}

w32
bis_bs_verzeichnis_auflisten(const char* pfad, BIS_Verzeichnis_Besuch* besuchen, void* kontext)
{
    if (pfad == NULL || pfad[0] == '\0' || besuchen == NULL)
    {
        return false;
    }

    char muster[4096];
    int n = snprintf(muster, sizeof(muster), "%s\\*", pfad);
    if (n <= 0 || n >= (int)sizeof(muster))
    {
        return false;
    }
    WCHAR* muster_weit = bis_win32_utf8_zu_weit(bis_text(muster));
    if (muster_weit == NULL)
    {
        return false;
    }

    WIN32_FIND_DATAW eintrag;
    HANDLE suche = FindFirstFileW(muster_weit, &eintrag);
    bis_win32_weit_freigeben(muster_weit);
    if (suche == INVALID_HANDLE_VALUE)
    {
        return false;
    }

    do
    {
        char name[1024];
        if (!bis_win32_weit_zu_utf8(eintrag.cFileName, name, (g64)sizeof(name)) ||
            strcmp(name, ".") == 0 || strcmp(name, "..") == 0)
        {
            continue;
        }
        w32 ist_verzeichnis = (eintrag.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) != 0;
        if (ist_verzeichnis && (eintrag.dwFileAttributes & FILE_ATTRIBUTE_REPARSE_POINT) != 0)
        {
            continue;
        }
        besuchen(name, ist_verzeichnis, kontext);
    } while (FindNextFileW(suche, &eintrag));

    FindClose(suche);
    return true;
}
