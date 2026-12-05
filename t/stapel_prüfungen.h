#ifndef __QS_STAPEL_PRÜFUNGEN_H__
#define __QS_STAPEL_PRÜFUNGEN_H__

#include "bis/speicher.h"
#include "bis/stapel.h"
#include "bis/kette.h"
#include "makros.h"

#include <stdio.h>

typedef struct Stapel_Prüfer Stapel_Prüfer;
typedef Prüfung_Ergebnis (Stapel_Prüfung)(BIS_speicher_t* speicher, Stapel_Prüfer* prüfer);

struct Stapel_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Stapel_Prüfer stapel_prüfer(void);
void stapel_prüfer_prüfung_ausführen(BIS_speicher_t* speicher, Stapel_Prüfer* prüfer, BIS_text_t name, Stapel_Prüfung* prüfung, FILE* ausgabe);
void stapel_prüfer_alle_prüfungen_ausführen(BIS_speicher_t* speicher, Stapel_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis stapel_prüfer_lifo_prüfen(BIS_speicher_t* speicher, Stapel_Prüfer* prüfer);
Prüfung_Ergebnis stapel_prüfer_wachstum_prüfen(BIS_speicher_t* speicher, Stapel_Prüfer* prüfer);
Prüfung_Ergebnis stapel_prüfer_kette_prüfen(BIS_speicher_t* speicher, Stapel_Prüfer* prüfer);

#endif
