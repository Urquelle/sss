#ifndef __QS_SPEICHER_H__
#define __QS_SPEICHER_H__

#include "bis/speicher.h"

#include "makros.h"

typedef struct Speicher_Prüfer Speicher_Prüfer;
typedef Prüfung_Ergebnis (Speicher_Prüfung)(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer);

struct Speicher_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Speicher_Prüfer speicher_prüfer(void);
void speicher_prüfer_prüfung_ausführen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer, BIS_text_t name, Speicher_Prüfung* prüfung, FILE* ausgabe);
void speicher_prüfer_alle_prüfungen_ausführen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis speicher_prüfer_initialisierung_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer);
Prüfung_Ergebnis speicher_prüfer_anfordern_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer);
Prüfung_Ergebnis speicher_prüfer_freigeben_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer);
Prüfung_Ergebnis speicher_prüfer_zurücksetzen_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer);
Prüfung_Ergebnis speicher_prüfer_wiederverwendung_genullt_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer);
Prüfung_Ergebnis speicher_prüfer_feste_größe_und_überlauf_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer);
Prüfung_Ergebnis speicher_prüfer_generation_und_statistik_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer);
Prüfung_Ergebnis speicher_prüfer_datei_einlesen_ohne_leak_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer);
Prüfung_Ergebnis speicher_prüfer_abbild_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer);
Prüfung_Ergebnis speicher_prüfer_ausschnitt_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer);
Prüfung_Ergebnis speicher_prüfer_asan_poisoning_aktiv_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer);

#endif

