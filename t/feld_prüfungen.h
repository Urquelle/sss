#ifndef __QS_FELD_PRÜFER_H__
#define __QS_FELD_PRÜFER_H__

#include "bis/speicher.h"
#include "makros.h"

#include <stdio.h>

typedef struct Feld_Prüfer Feld_Prüfer;
typedef Prüfung_Ergebnis (Feld_Prüfung)(BIS_speicher_t* speicher, Feld_Prüfer* prüfer);
typedef struct Test_Daten Test_Daten;

struct Feld_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

struct Test_Daten
{
    g32 art;
    BIS_text_t name;
    void* zgr;
};

Test_Daten test_daten(g32 art, BIS_text_t name, void* zgr);

Feld_Prüfer feld_prüfer(void);
void feld_prüfer_prüfung_ausführen(BIS_speicher_t* speicher, Feld_Prüfer* prüfer, BIS_text_t name, Feld_Prüfung* prüfung, FILE* ausgabe);

Prüfung_Ergebnis feld_prüfer_g32_element_hinzufügen_prüfen(BIS_speicher_t* speicher, Feld_Prüfer* prüfer);
Prüfung_Ergebnis feld_prüfer_zgr_element_hinzufügen_prüfen(BIS_speicher_t* speicher, Feld_Prüfer* prüfer);
Prüfung_Ergebnis feld_prüfer_g32_element_am_anfang_hinzufügen_prüfen(BIS_speicher_t* speicher, Feld_Prüfer* prüfer);
Prüfung_Ergebnis feld_prüfer_zgr_element_am_anfang_hinzufügen_prüfen(BIS_speicher_t* speicher, Feld_Prüfer* prüfer);
Prüfung_Ergebnis feld_prüfer_g32_am_anfang_block_überlauf_prüfen(BIS_speicher_t* speicher, Feld_Prüfer* prüfer);
Prüfung_Ergebnis feld_prüfer_mehrblock_zugriff_prüfen(BIS_speicher_t* speicher, Feld_Prüfer* prüfer);
Prüfung_Ergebnis feld_prüfer_leeren_prüfen(BIS_speicher_t* speicher, Feld_Prüfer* prüfer);

void feld_prüfer_alle_prüfungen_ausführen(BIS_speicher_t* speicher, Feld_Prüfer* prüfer, FILE* ausgabe);

#endif

