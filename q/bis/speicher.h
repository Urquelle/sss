#ifndef __BIS_SPEICHER_H__
#define __BIS_SPEICHER_H__

#include "bis/definitionen.h"
#include "bis/bs.h"

typedef n64 BIS_speicher_id;
typedef struct BIS_speicher_t BIS_speicher_t;
typedef struct BIS_speicher_block_t BIS_speicher_block_t;

#define BIS_SPEICHER_ANFORDERN_FN(Name) void* (Name)(BIS_speicher_t* speicher, g64 größe)
typedef BIS_SPEICHER_ANFORDERN_FN(BIS_Speicher_Anfordern);
#define BIS_SPEICHER_FREIGEBEN_FN(Name) void (Name)(BIS_speicher_t* speicher, void* zgr)
typedef BIS_SPEICHER_FREIGEBEN_FN(BIS_Speicher_Freigeben);
#define BIS_SPEICHER_ZURÜCKSETZEN_FN(Name) void (Name)(BIS_speicher_t* speicher)
typedef BIS_SPEICHER_ZURÜCKSETZEN_FN(BIS_Speicher_Zurücksetzen);
#define BIS_SPEICHER_ANFORDERN_ID_FN(Name) BIS_speicher_id (Name)(BIS_speicher_t* speicher, g64 größe)
typedef BIS_SPEICHER_ANFORDERN_ID_FN(BIS_Speicher_Anfordern_Id);
#define BIS_SPEICHER_ZU_ID_FN(Name) void* (Name)(BIS_speicher_t* speicher, BIS_speicher_id id)
typedef BIS_SPEICHER_ZU_ID_FN(BIS_Speicher_Zu_Id);

#define KB(G) (1024*G)
#define MB(G) (1024*KB(G))
#define GB(G) (1024*MB(G))

#define BIS_SPEICHER_BLOCK_GRÖSSE MB(10)

enum
{
    BIS_SPEICHER_MERKMAL_0 = 0,
    BIS_SPEICHER_MERKMAL_FESTE_GRÖẞE = 1,
};

struct BIS_speicher_block_t
{
    g32 verfügbar;
    g32 verwendet;
    void* daten;

    BIS_speicher_block_t* vorgänger;
    BIS_speicher_block_t* nachfolger;
};

struct BIS_speicher_t
{
    BIS_betriebisystem_t bs;
    g64 merkmale;

    BIS_Speicher_Anfordern* Anfordern;
    BIS_Speicher_Anfordern_Id* AnfordernId;
    BIS_Speicher_Freigeben* Freigeben;
    BIS_Speicher_Zurücksetzen* Zurücksetzen;
    BIS_Speicher_Zu_Id* SpeicherZuId;

    BIS_speicher_block_t* anfang;
    BIS_speicher_block_t* ende;
    n32 anzahl_blöcke;
};

BIS_SPEICHER_FREIGEBEN_FN(BIS_speicher_freigeben_arena);
BIS_SPEICHER_ANFORDERN_FN(BIS_speicher_anfordern_arena);
BIS_SPEICHER_ANFORDERN_ID_FN(BIS_speicher_anfordern_id_arena);
BIS_SPEICHER_ZURÜCKSETZEN_FN(BIS_speicher_zurücksetzen_arena);
BIS_SPEICHER_ZU_ID_FN(BIS_speicher_zu_id_arena);

BIS_speicher_block_t* bis_speicher_block_arena(BIS_betriebisystem_t* bs, g64 größe);
void* bis_speicher_block_anfordern_arena(BIS_speicher_t* speicher, g64 größe);

BIS_speicher_t bis_speicher_arena(g64 merkmale);
void bis_speicher_arena_init(BIS_speicher_t* speicher, g64 merkmale);
void* bis_speicher_kopieren(void* ziel_ptr, void* quelle_ptr, g32 anzahl_bytes);

g64 bis_speicher_größe_ausgerichtet(g64 größe);

#endif

