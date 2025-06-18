#ifndef __BSS_FELD_H__
#define __BSS_FELD_H__

#include "basis/definitionen.h"
#include "basis/speicher.h"

#include <stdio.h>

#define BSS_Feld(T) BSS_feld_t

typedef struct BSS_feld_t BSS_feld_t;
typedef struct BSS_feld_block_t BSS_feld_block_t;
typedef void (Feld_Element_Ausgabe)(BSS_speicher_t* speicher, void* element);

#define BSS_FELD_BLOCK_MAX_ANZAHL 512

struct BSS_feld_block_t
{
    g32 element_größe;
    g32 anzahl;
    g32 max_anzahl;
    void* daten;

    BSS_feld_block_t* vorgänger;
    BSS_feld_block_t* nachfolger;
};

struct BSS_feld_t
{
    g32 anzahl;
    g32 anzahl_blöcke;
    BSS_feld_block_t* anfang;
    BSS_feld_block_t* ende;
};

BSS_feld_t bss_feld_zgr(BSS_speicher_t* speicher, g32 element_größe);
BSS_feld_t bss_feld_g32(BSS_speicher_t* speicher);
void bss_feld_zgr_hinzufügen(BSS_speicher_t* speicher, BSS_feld_t* feld, void* element);
void bss_feld_g32_hinzufügen(BSS_speicher_t* speicher, BSS_feld_t* feld, g32 element);
void* bss_feld_zgr_element(BSS_feld_t feld, g32 index);
g32 bss_feld_g32_element(BSS_feld_t feld, g32 index);
BSS_feld_block_t* bss_feld_anpassen_falls_nötig(BSS_speicher_t* speicher, BSS_feld_t* feld);
void bss_feld_leeren(BSS_feld_t* feld);
g32 bss_feld_anzahl(BSS_feld_t feld);
BSS_feld_block_t* bss_feld_block(BSS_speicher_t* speicher, g32 element_größe);
void bss_feld_block_zgr_hinzufügen(BSS_speicher_t* speicher, BSS_feld_block_t* block, void* element);
void bss_feld_block_g32_hinzufügen(BSS_speicher_t* speicher, BSS_feld_block_t* block, g32 element);
void bss_feld_ausgeben(BSS_speicher_t* speicher, BSS_feld_t* feld, FILE* ausgabe, Feld_Element_Ausgabe* element_ausgabe);

#endif

