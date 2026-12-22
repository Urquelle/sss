#ifndef __BIS_TABELLE_H__
#define __BIS_TABELLE_H__

#include "bis/definitionen.h"
#include "bis/speicher.h"
#include "bis/text.h"

typedef struct BIS_tabelle_eintrag_t BIS_tabelle_eintrag_t;
typedef struct BIS_tabelle_t         BIS_tabelle_t;

struct BIS_tabelle_eintrag_t
{
    BIS_text_t schlüssel;
    n64 hash;
    void* wert;
    w32 belegt;
};

struct BIS_tabelle_t
{
    BIS_tabelle_eintrag_t* einträge;
    g32 kapazität;
    g32 anzahl;
    g32 anfangs_kapazität; // für den ersten Eintrag; vorher belegt die Tabelle keinen Platz
};

BIS_tabelle_t* bis_tabelle_erstellen(BIS_speicher_t* speicher);
void bis_tabelle_init(BIS_speicher_t* speicher, BIS_tabelle_t* tabelle, g32 anfangs_kapazität);

n64 bis_tabelle_hash_bytes(const void* daten, g64 größe);
n64 bis_tabelle_hash_text(BIS_text_t schlüssel);

w32 bis_tabelle_setzen(BIS_speicher_t* speicher, BIS_tabelle_t* tabelle, BIS_text_t schlüssel, void* wert);
void* bis_tabelle_suchen(BIS_tabelle_t* tabelle, BIS_text_t schlüssel);
w32 bis_tabelle_enthält(BIS_tabelle_t* tabelle, BIS_text_t schlüssel);

#endif
