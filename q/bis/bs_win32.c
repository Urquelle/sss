#include "bis/bs.h"

#include <stdlib.h>
#include <windows.h>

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

BIS_BETRIEBSSYSTEM_DATEI_EINLESEN(bis_betriebssystem_datei_einlesen)
{
    if (erg == NULL || dateiname.daten == NULL || dateiname.größe <= 0)
    {
        return false;
    }

    int weit_anzahl = MultiByteToWideChar(
        CP_UTF8,
        0,
        dateiname.daten,
        (int)dateiname.größe,
        NULL,
        0);
    if (weit_anzahl <= 0)
    {
        return false;
    }

    WCHAR* pfad_weit = (WCHAR*)bis_betriebssystem_speicher_anfordern((g64)(weit_anzahl + 1) * (g64)sizeof(WCHAR));
    if (pfad_weit == NULL)
    {
        return false;
    }

    MultiByteToWideChar(CP_UTF8, 0, dateiname.daten, (int)dateiname.größe, pfad_weit, weit_anzahl);
    pfad_weit[weit_anzahl] = L'\0';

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

w32
bis_bs_vollständiger_pfad(const char* dateiname, char* ziel, g64 ziel_größe)
{
    if (dateiname == NULL || dateiname[0] == '\0' || ziel == NULL || ziel_größe <= 1)
    {
        return false;
    }

    if (_fullpath(ziel, dateiname, (size_t)ziel_größe) == NULL)
    {
        return false;
    }

    return true;
}
