#ifndef __BIS_SEGMENT_FELD_H__
#define __BIS_SEGMENT_FELD_H__

#include "bis/definitionen.h"
#include "bis/speicher.h"

/*
 * Arena-basiertes Segment-Array mit Compile-Time-Typpruefung (C17 / Clang):
 * - O(1)-Indexzugriff ueber Bit-Scan ohne Block-Traversierung
 * - Exponentiell wachsende Segmente (8, 16, 32, ... Elemente)
 * - 100 % Zeiger-Stabilitaet (Segmente werden niemals verschoben oder kopiert)
 * - Keine Arena-Loecher durch Reallokation; Recycling bei bis_sf_leeren
 * - Echte Compile-Time-Typpruefung durch Union-Wrapper (BIS_SegmentFeld(T))
 */

#define BIS_SEGMENT_FELD_BASIS_POTENZ 3u
#define BIS_SEGMENT_FELD_BASIS_GRÖSSE (1ULL << BIS_SEGMENT_FELD_BASIS_POTENZ)
#define BIS_SEGMENT_FELD_MAX_SEGMENTE 26u

typedef struct BIS_segment_feld_basis_t BIS_segment_feld_basis_t;
struct BIS_segment_feld_basis_t
{
    n64 anzahl;
    n64 kapazität;
    n32 element_größe;
    n32 anzahl_segmente;
    void* segmente[BIS_SEGMENT_FELD_MAX_SEGMENTE];
};

BIS_segment_feld_basis_t* bis_segment_feld_basis_erstellen(BIS_speicher_t* speicher);
void bis_segment_feld_basis_init(BIS_segment_feld_basis_t* feld, n32 element_größe);

void* bis_segment_feld_basis_anfügen(
    BIS_speicher_t* speicher,
    BIS_segment_feld_basis_t* feld,
    n32 element_größe);

void* bis_segment_feld_basis_hinzufügen(
    BIS_speicher_t* speicher,
    BIS_segment_feld_basis_t* feld,
    n32 element_größe,
    const void* element);

void* bis_segment_feld_basis_element(const BIS_segment_feld_basis_t* feld, n64 index);
w32 bis_segment_feld_basis_entfernen_ende(BIS_segment_feld_basis_t* feld);
w32 bis_segment_feld_basis_reservieren(
    BIS_speicher_t* speicher,
    BIS_segment_feld_basis_t* feld,
    n32 element_größe,
    n64 ziel_kapazität);
void bis_segment_feld_basis_leeren(BIS_segment_feld_basis_t* feld);
n64 bis_segment_feld_basis_anzahl(const BIS_segment_feld_basis_t* feld);

/* Typsicherer generischer Container-Wrapper nach Daniel Chase Hooper */
#define BIS_SegmentFeld(T)             \
    union                              \
    {                                  \
        BIS_segment_feld_basis_t basis;\
        T* _typ;                       \
    }

#define bis_sf_init(FeldZgr) \
    bis_segment_feld_basis_init(&(FeldZgr)->basis, (n32)sizeof(*(FeldZgr)->_typ))

#define bis_sf_anfügen(Speicher, FeldZgr)                                      \
    ((__typeof__((FeldZgr)->_typ))bis_segment_feld_basis_anfügen(              \
        (Speicher), &(FeldZgr)->basis, (n32)sizeof(*(FeldZgr)->_typ)))

#define bis_sf_hinzufügen(Speicher, FeldZgr, Wert)                             \
    ((__typeof__((FeldZgr)->_typ))bis_segment_feld_basis_hinzufügen(           \
        (Speicher),                                                            \
        &(FeldZgr)->basis,                                                     \
        (n32)sizeof(*(FeldZgr)->_typ),                                         \
        &((__typeof__(*(FeldZgr)->_typ)[1]){ (Wert) }[0])))

#define bis_sf_element(FeldZgr, Index)                                         \
    ((__typeof__((FeldZgr)->_typ))bis_segment_feld_basis_element(              \
        &(FeldZgr)->basis, (n64)(Index)))

#define bis_sf_wert(FeldZgr, Index) \
    (*bis_sf_element((FeldZgr), (Index)))

#define bis_sf_letztes(FeldZgr)                                                \
    ((FeldZgr)->basis.anzahl > 0                                               \
        ? bis_sf_element((FeldZgr), (FeldZgr)->basis.anzahl - 1)               \
        : (__typeof__((FeldZgr)->_typ))NULL)

#define bis_sf_anzahl(FeldZgr)    ((FeldZgr)->basis.anzahl)
#define bis_sf_kapazität(FeldZgr) ((FeldZgr)->basis.kapazität)
#define bis_sf_leer(FeldZgr)      ((FeldZgr)->basis.anzahl == 0)

#define bis_sf_leeren(FeldZgr) \
    bis_segment_feld_basis_leeren(&(FeldZgr)->basis)

#define bis_sf_entfernen_ende(FeldZgr) \
    bis_segment_feld_basis_entfernen_ende(&(FeldZgr)->basis)

#define bis_sf_reservieren(Speicher, FeldZgr, ZielKapazität)                   \
    bis_segment_feld_basis_reservieren(                                        \
        (Speicher), &(FeldZgr)->basis, (n32)sizeof(*(FeldZgr)->_typ), (n64)(ZielKapazität))

#endif
