#ifndef __BIS_BS_H__
#define __BIS_BS_H__

#include "bis/definitionen.h"
#include "bis/text.h"

typedef struct BIS_betriebssystem_t BIS_betriebssystem_t;
typedef struct BIS_datei_t BIS_datei_t;

#define BIS_BETRIEBSSYSTEM_SPEICHER_ANFORDERN(Name) void* (Name)(g64 größe)
typedef BIS_BETRIEBSSYSTEM_SPEICHER_ANFORDERN(BIS_Betriebssystem_Speicher_Anfordern);

#define BIS_BETRIEBSSYSTEM_SPEICHER_FREIGEBEN(Name) void (Name)(void* zgr)
typedef BIS_BETRIEBSSYSTEM_SPEICHER_FREIGEBEN(BIS_Betriebssystem_Speicher_Freigeben);

#define BIS_BETRIEBSSYSTEM_DATEI_EINLESEN(Name) w32 (Name)(BIS_text_t dateiname, BIS_datei_t* erg)
typedef BIS_BETRIEBSSYSTEM_DATEI_EINLESEN(BIS_Betriebssystem_Datei_Einlesen);

struct BIS_datei_t
{
    BIS_text_t name;
    g64 größe;
    BIS_text_t inhalt;
    w32 ist_besitzer;
};

struct BIS_betriebssystem_t
{
    BIS_Betriebssystem_Speicher_Anfordern* Anfordern;
    BIS_Betriebssystem_Speicher_Freigeben* Freigeben;
    BIS_Betriebssystem_Datei_Einlesen* DateiEinlesen;
};

BIS_betriebssystem_t bis_bs();
void bis_bs_datei_freigeben(BIS_betriebssystem_t* bs, BIS_datei_t* datei);
w32 bis_bs_vollständiger_pfad(const char* dateiname, char* ziel, g64 ziel_größe);

#endif

