#include "bis/bs.h"

#if defined(WIN32) || defined(_WIN32)
#include "bis/bs_win32.c"
#else
#error Nur Win32 unterstützt.
#endif

BIS_datei_t bis_datei(BIS_text_t name, g64 größe, BIS_text_t inhalt)
{
    BIS_datei_t erg = {
        .name = name,
        .größe = größe,
        .inhalt = inhalt
    };

    return erg;
}

BIS_betriebssystem_t bis_bs()
{
    BIS_betriebssystem_t erg = {
        .Anfordern = bis_betriebssystem_speicher_anfordern,
        .Freigeben = bis_betriebssystem_speicher_freigeben,
        .DateiEinlesen = bis_betriebssystem_datei_einlesen,
    };

    return erg;
}
