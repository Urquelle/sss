#include "bis/bs.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <windows.h>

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

    WCHAR* weit = (WCHAR*)bis_betriebssystem_speicher_anfordern((g64)(weit_anzahl + 1) * (g64)sizeof(WCHAR));
    if (weit == NULL)
    {
        return NULL;
    }

    if (MultiByteToWideChar(CP_UTF8, 0, text.daten, (int)text.größe, weit, weit_anzahl) <= 0)
    {
        bis_betriebssystem_speicher_freigeben(weit);
        return NULL;
    }

    weit[weit_anzahl] = L'\0';
    return weit;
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

    bis_betriebssystem_speicher_freigeben(pfad_weit);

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

    bis_betriebssystem_speicher_freigeben(pfad_weit);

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
    bis_betriebssystem_speicher_freigeben(pfad_weit);

    if (attr == INVALID_FILE_ATTRIBUTES)
    {
        return false;
    }

    return (attr & FILE_ATTRIBUTE_DIRECTORY) == 0;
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
    bis_betriebssystem_speicher_freigeben(pfad_weit);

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
        bis_betriebssystem_speicher_freigeben(pfad_weit);
        return false;
    }

    WCHAR* voll_weit = (WCHAR*)bis_betriebssystem_speicher_anfordern((g64)(nötig + 1) * (g64)sizeof(WCHAR));
    if (voll_weit == NULL)
    {
        bis_betriebssystem_speicher_freigeben(pfad_weit);
        return false;
    }

    DWORD geschrieben = GetFullPathNameW(pfad_weit, nötig, voll_weit, NULL);
    bis_betriebssystem_speicher_freigeben(pfad_weit);

    if (geschrieben == 0 || geschrieben >= nötig)
    {
        bis_betriebssystem_speicher_freigeben(voll_weit);
        return false;
    }

    w32 ok = bis_win32_weit_zu_utf8(voll_weit, ziel, ziel_größe);
    bis_betriebssystem_speicher_freigeben(voll_weit);
    return ok;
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
