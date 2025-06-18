#ifndef __BSS_SPEICHER_H__
#define __BSS_SPEICHER_H__

#include "basis/definitionen.h"

typedef struct BSS_speicher_t BSS_speicher_t;
typedef struct BSS_speicher_block_t BSS_speicher_block_t;

typedef void* (BSS_Speicher_Anfordern)(BSS_speicher_t* speicher, g64 größe);
typedef void (BSS_Speicher_Freigeben)(BSS_speicher_t* speicher);
typedef void (BSS_Speicher_Zurücksetzen)(BSS_speicher_t* speicher);

#define KB(G) (1024*G)
#define MB(G) (1024*KB(G))
#define GB(G) (1024*MB(G))

#define BSS_SPEICHER_BLOCK_GRÖSSE MB(10)

struct BSS_speicher_block_t
{
    g32 verfügbar;
    g32 verwendet;
    void* daten;

    BSS_speicher_block_t* vorgänger;
    BSS_speicher_block_t* nachfolger;
};

struct BSS_speicher_t
{
    BSS_Speicher_Anfordern* anfordern;
    BSS_Speicher_Freigeben* freigeben;
    BSS_Speicher_Zurücksetzen* zurücksetzen;

    BSS_speicher_block_t* anfang;
    BSS_speicher_block_t* ende;
};

void* BSS_speicher_anfordern_arena(BSS_speicher_t* speicher, g64 größe);
void BSS_speicher_freigeben_arena(BSS_speicher_t* speicher);
void BSS_speicher_zurücksetzen_arena(BSS_speicher_t* speicher);

BSS_speicher_block_t* bss_speicher_block_arena(void);
void* bss_speicher_block_anfordern_arena(BSS_speicher_t* speicher, g64 größe);

BSS_speicher_t bss_speicher_arena(void);
void* bss_speicher_kopieren(void* ziel_ptr, void* quelle_ptr, g32 anzahl_bytes);

#endif

