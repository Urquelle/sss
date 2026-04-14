#include "bis/bs.h"

#include <windows.h>

BIS_BETRIEBISYSTEM_SPEICHER_ANFORDERN(bis_betriebisystem_speicher_anfordern)
{
    void* erg = VirtualAlloc(NULL, größe, MEM_RESERVE|MEM_COMMIT, PAGE_READWRITE);

    return erg;
}

BIS_BETRIEBISYSTEM_SPEICHER_FREIGEBEN(bis_betriebisystem_speicher_freigeben)
{
    VirtualFree(zgr, 0, MEM_RELEASE);
}

BIS_BETRIEBISYSTEM_DATEI_EINLESEN(bis_betriebisystem_datei_einlesen)
{
    HANDLE datei = CreateFileA(
        dateiname.daten,
        GENERIC_READ,
        FILE_SHARE_READ,
        NULL,
        OPEN_EXISTING,
        FILE_ATTRIBUTE_NORMAL,
        NULL);

    if (datei == INVALID_HANDLE_VALUE)
    {
        return false;
    }

    LARGE_INTEGER größe;
    if (!GetFileSizeEx(datei, &größe))
    {
        CloseHandle(datei);
        return false;
    }

    erg->größe = größe.QuadPart;

    SIZE_T inhalt_größe = (SIZE_T)erg->größe;
    char* inhalt = (char*)bis_betriebisystem_speicher_anfordern(inhalt_größe + 1);

    if (!inhalt)
    {
        CloseHandle(datei);
        return false;
    }

    DWORD gelesen;
    if (!ReadFile(datei, inhalt, inhalt_größe, &gelesen, NULL) ||
        gelesen != inhalt_größe)
    {
        bis_betriebisystem_speicher_freigeben(inhalt);
        CloseHandle(datei);
        return false;
    }

    inhalt[inhalt_größe] = '\0';

    CloseHandle(datei);

    erg->name = dateiname;
    erg->inhalt = bis_text(inhalt);

    return true;
}
