#ifndef __BIS_SPEICHER_H__
#define __BIS_SPEICHER_H__

#include "bis/bs.h"
#include "bis/definitionen.h"

typedef struct BIS_speicher_t           BIS_speicher_t;
typedef struct BIS_speicher_block_t     BIS_speicher_block_t;
typedef struct BIS_speicher_marke_t     BIS_speicher_marke_t;
typedef struct BIS_speicher_statistik_t BIS_speicher_statistik_t;

#define BIS_SPEICHER_ANFORDERN_FN(Name) void* (Name)(BIS_speicher_t* speicher, g64 größe)
typedef BIS_SPEICHER_ANFORDERN_FN(BIS_Speicher_Anfordern);
#define BIS_SPEICHER_FREIGEBEN_FN(Name) void (Name)(BIS_speicher_t* speicher, void* zgr)
typedef BIS_SPEICHER_FREIGEBEN_FN(BIS_Speicher_Freigeben);
#define BIS_SPEICHER_ZURÜCKSETZEN_FN(Name) void (Name)(BIS_speicher_t* speicher)
typedef BIS_SPEICHER_ZURÜCKSETZEN_FN(BIS_Speicher_Zurücksetzen);

#define KB(G) ((g64)1024 * (g64)(G))
#define MB(G) ((g64)1024 * KB(G))
#define GB(G) ((g64)1024 * MB(G))

#define BIS_SPEICHER_BLOCK_START_GRÖSSE KB(64)
#define BIS_SPEICHER_BLOCK_GRÖSSE       MB(10)

enum
{
    BIS_SPEICHER_MERKMAL_0 = 0,
    BIS_SPEICHER_MERKMAL_FESTE_GRÖẞE = 1,
};

struct BIS_speicher_block_t
{
    g64 verfügbar;
    g64 verwendet;
    g64 benutzt_bis; // höchster Stand von `verwendet` seit dem Anlegen; dahinter ist der Block noch null
    void* daten;

    BIS_speicher_block_t* vorgänger;
    BIS_speicher_block_t* nachfolger;
};

struct BIS_speicher_marke_t
{
    BIS_speicher_block_t* block;
    g64 verwendet;
    n64 generation;
};

// Kopie einer Arena bis zur Marke, Block für Block
typedef struct BIS_speicher_abbild_t
{
    BIS_speicher_marke_t marke;
    g8* daten;
    g64 größe;
} BIS_speicher_abbild_t;

// Kopie von allem, was seit einer Marke angefordert wurde; sie liegt in derselben Arena dahinter
typedef struct BIS_speicher_stück_t BIS_speicher_stück_t;
struct BIS_speicher_stück_t
{
    BIS_speicher_stück_t* nächstes;
    void* ort;
    g64 größe;
};

typedef struct BIS_speicher_ausschnitt_t
{
    BIS_speicher_stück_t* stücke;
    g64 größe;
    n64 generation;
} BIS_speicher_ausschnitt_t;

struct BIS_speicher_statistik_t
{
    g64 gesamt_reserviert;
    g64 aktuell_verwendet;
    g64 spitze_verwendet;
    n64 anzahl_allokationen;
    n32 anzahl_blöcke;
    n64 anzahl_zurücksetzungen;
    n64 generation;
};

struct BIS_speicher_t
{
    BIS_betriebssystem_t bs;
    g64 merkmale;
    g64 nächste_block_größe;

    BIS_Speicher_Anfordern* Anfordern;
    BIS_Speicher_Freigeben* Freigeben;
    BIS_Speicher_Zurücksetzen* Zurücksetzen;

    BIS_speicher_block_t* anfang;
    BIS_speicher_block_t* ende;
    n32 anzahl_blöcke;

    g64 gesamt_reserviert;
    g64 aktuell_verwendet;
    g64 spitze_verwendet;
    n64 anzahl_allokationen;
    n64 anzahl_zurücksetzungen;
    n64 generation;
};

BIS_SPEICHER_FREIGEBEN_FN(BIS_speicher_freigeben_arena);
BIS_SPEICHER_ANFORDERN_FN(BIS_speicher_anfordern_arena);
BIS_SPEICHER_ZURÜCKSETZEN_FN(BIS_speicher_zurücksetzen_arena);

BIS_speicher_block_t* bis_speicher_block_arena(BIS_betriebssystem_t* bs, g64 größe);
void* bis_speicher_block_anfordern_arena(BIS_speicher_t* speicher, g64 größe);

BIS_speicher_t bis_speicher_arena(g64 merkmale);
BIS_speicher_t bis_speicher_arena_mit_größe(g64 merkmale, g64 block_größe);
void bis_speicher_arena_init(BIS_speicher_t* speicher, g64 merkmale);
void bis_speicher_arena_init_mit_größe(BIS_speicher_t* speicher, g64 merkmale, g64 block_größe);
void bis_speicher_arena_zerstören(BIS_speicher_t* speicher);

BIS_speicher_t bis_speicher_scratch_erstellen(g64 anfangs_größe);
void bis_speicher_scratch_zerstören(BIS_speicher_t* scratch);

BIS_speicher_marke_t bis_speicher_marke(BIS_speicher_t* speicher);
w32 bis_speicher_bis_marke_zurücksetzen(BIS_speicher_t* speicher, BIS_speicher_marke_t marke);

// Hält den Inhalt einer Arena fest und stellt ihn wieder her: Adressen bleiben, alles Spätere ist weg
w32 bis_speicher_abbild_erstellen(BIS_speicher_t* speicher, BIS_speicher_abbild_t* erg);
w32 bis_speicher_abbild_zurückspielen(BIS_speicher_t* speicher, const BIS_speicher_abbild_t* abbild);
void bis_speicher_abbild_freigeben(BIS_speicher_t* speicher, BIS_speicher_abbild_t* abbild);

// Wie das Abbild, aber nur für den Abschnitt ab `von`: Was danach angefordert wird, bleibt beim Zurückspielen stehen
g64 bis_speicher_größe_seit(const BIS_speicher_t* speicher, BIS_speicher_marke_t von);
w32 bis_speicher_ausschnitt_merken(BIS_speicher_t* speicher, BIS_speicher_marke_t von, BIS_speicher_ausschnitt_t* erg);
w32 bis_speicher_ausschnitt_zurückspielen(BIS_speicher_t* speicher, const BIS_speicher_ausschnitt_t* ausschnitt);

BIS_speicher_statistik_t bis_speicher_statistik(const BIS_speicher_t* speicher);
w32 bis_speicher_datei_einlesen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    BIS_text_t dateiname,
    BIS_datei_t* erg);

void* bis_speicher_kopieren(void* ziel_ptr, void* quelle_ptr, g32 anzahl_bytes);
g64 bis_speicher_größe_ausgerichtet(g64 größe);

#endif
