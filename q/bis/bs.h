#ifndef __BIS_BS_H__
#define __BIS_BS_H__

#include "bis/definitionen.h"
#include "bis/text.h"

typedef struct BIS_betriebisystem_t BIS_betriebisystem_t;
typedef struct BIS_datei_t BIS_datei_t;

#define BIS_BETRIEBISYSTEM_SPEICHER_ANFORDERN(Name) void* (Name)(g64 größe)
typedef BIS_BETRIEBISYSTEM_SPEICHER_ANFORDERN(BIS_Betriebisystem_Speicher_Anfordern);

#define BIS_BETRIEBISYSTEM_SPEICHER_FREIGEBEN(Name) void (Name)(void* zgr)
typedef BIS_BETRIEBISYSTEM_SPEICHER_FREIGEBEN(BIS_Betriebisystem_Speicher_Freigeben);

#define BIS_BETRIEBISYSTEM_DATEI_EINLESEN(Name) w32 (Name)(BIS_text_t dateiname, BIS_datei_t* erg)
typedef BIS_BETRIEBISYSTEM_DATEI_EINLESEN(BIS_Betriebisystem_Datei_Einlesen);

struct BIS_datei_t
{
    BIS_text_t name;
    g64 größe;
    BIS_text_t inhalt;
};

struct BIS_betriebisystem_t
{
    BIS_Betriebisystem_Speicher_Anfordern* Anfordern;
    BIS_Betriebisystem_Speicher_Freigeben* Freigeben;
    BIS_Betriebisystem_Datei_Einlesen* DateiEinlesen;
};

BIS_betriebisystem_t bis_bs();

#endif

