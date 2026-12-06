#ifndef __BIS_POOL_H__
#define __BIS_POOL_H__

#include "bis/bs.h"
#include "bis/definitionen.h"
#include "bis/speicher.h"

#define BIS_POOL_MAX_FÄDEN 64

typedef void (*BIS_pool_aufgabe_fn)(g32 aufgabe_index, g32 arbeiter_index, void* kontext);

typedef struct BIS_pool_t                 BIS_pool_t;
typedef struct BIS_pool_arbeiter_kontext_t BIS_pool_arbeiter_kontext_t;
typedef struct BIS_sperre_speicher_t      BIS_sperre_speicher_t;

struct BIS_pool_arbeiter_kontext_t
{
    BIS_pool_t* pool;
    g32 arbeiter_index;
};

struct BIS_pool_t
{
    BIS_sperre_t sperre;
    BIS_bedingung_t arbeit_bereit;
    BIS_bedingung_t runde_fertig;
    g32 fäden;
    g32 hintergrund_anzahl;
    BIS_faden_t* arbeiter_fäden;
    BIS_pool_arbeiter_kontext_t* arbeiter_kontexte;
    n64 runde;
    g32 aufgaben_anzahl;
    g32 nächster_index;
    g32 offene_arbeiter;
    BIS_pool_aufgabe_fn aufgabe;
    void* kontext;
    w32 beenden;
    w32 initialisiert;
};

// Thread-sichere Wrapper-Arena (serialisiert Allokationen auf eine gemeinsame Ziel-Arena)
struct BIS_sperre_speicher_t
{
    BIS_speicher_t speicher;
    BIS_speicher_t* ziel;
    BIS_sperre_t sperre;
};

BIS_pool_t* bis_pool_erstellen(BIS_speicher_t* speicher);
w32 bis_pool_init(BIS_speicher_t* speicher, BIS_pool_t* pool, g32 fäden);
void bis_pool_zerstören(BIS_pool_t* pool);

g32 bis_pool_fäden_anzahl(const BIS_pool_t* pool);
void bis_pool_parallel_für(
    BIS_pool_t* pool,
    g32 anzahl,
    BIS_pool_aufgabe_fn funktion,
    void* kontext);

void bis_sperre_speicher_init(BIS_sperre_speicher_t* hülle, BIS_speicher_t* ziel);
void bis_sperre_speicher_zerstören(BIS_sperre_speicher_t* hülle);

#endif
