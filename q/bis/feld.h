#ifndef __BIS_FELD_H__
#define __BIS_FELD_H__

#include "bis/definitionen.h"
#include "bis/speicher.h"

#include <stdio.h>

#define BIS_Feld(T) BIS_feld_t

typedef struct BIS_feld_t BIS_feld_t;
typedef struct BIS_feld_block_t BIS_feld_block_t;
typedef void (Feld_Element_Ausgabe)(BIS_speicher_t* speicher, void* element);

// Der erste Block eines Felds ist klein, jeder weitere doppelt so groß bis zum Höchstmaß. Die
// meisten Felder bleiben winzig oder leer: ein Block belegt seinen Platz erst mit dem ersten Element
// (bis dahin ist `daten` NULL). Blöcke werden nie verschoben, Zeiger auf Elemente bleiben gültig.
#define BIS_FELD_BLOCK_START_ANZAHL 2
#define BIS_FELD_BLOCK_MAX_ANZAHL   512

struct BIS_feld_block_t
{
    g32 element_größe;
    g32 anzahl;
    g32 max_anzahl;
    void* daten;

    BIS_feld_block_t* vorgänger;
    BIS_feld_block_t* nachfolger;
};

struct BIS_feld_t
{
    g32 anzahl;
    g32 anzahl_blöcke;
    BIS_feld_block_t* anfang;
    BIS_feld_block_t* ende;
};

BIS_feld_t bis_feld_zgr(BIS_speicher_t* speicher, g32 element_größe);
BIS_feld_t bis_feld_g32(BIS_speicher_t* speicher);
void* bis_feld_zgr_am_anfang_hinzufügen(BIS_speicher_t* speicher, BIS_feld_t* feld, void* element);
void* bis_feld_zgr_hinzufügen(BIS_speicher_t* speicher, BIS_feld_t* feld, void* element);
void bis_feld_g32_hinzufügen(BIS_speicher_t* speicher, BIS_feld_t* feld, g32 element);
void* bis_feld_zgr_element(BIS_feld_t feld, g32 index);
g32 bis_feld_g32_element(BIS_feld_t feld, g32 index);
BIS_feld_block_t* bis_feld_anpassen_falls_nötig(BIS_speicher_t* speicher, BIS_feld_t* feld);
void bis_feld_leeren(BIS_feld_t* feld);
// Entfernt Elemente vom Ende, bis nur `anzahl` bleiben
void bis_feld_kürzen(BIS_feld_t* feld, g32 anzahl);
g32 bis_feld_anzahl(BIS_feld_t feld);
BIS_feld_block_t* bis_feld_block(BIS_speicher_t* speicher, g32 element_größe);
void* bis_feld_block_zgr_hinzufügen(BIS_speicher_t* speicher, BIS_feld_block_t* block, void* element);
void bis_feld_block_g32_hinzufügen(BIS_speicher_t* speicher, BIS_feld_block_t* block, g32 element);
void bis_feld_ausgeben(BIS_speicher_t* speicher, BIS_feld_t* feld, FILE* ausgabe, Feld_Element_Ausgabe* element_ausgabe);

#endif

