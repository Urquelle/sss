#ifndef __QS_POLYMORPHIE_PRÜFUNGEN_H__
#define __QS_POLYMORPHIE_PRÜFUNGEN_H__

#include "spf/schöpfer.h"
#include "makros.h"

#include <stdio.h>

typedef struct Polymorphie_Prüfer Polymorphie_Prüfer;
typedef Prüfung_Ergebnis (Polymorphie_Prüfung)(SPF_schöpfer_t* schöpfer, Polymorphie_Prüfer* prüfer);

struct Polymorphie_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Polymorphie_Prüfer polymorphie_prüfer(void);
void polymorphie_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Polymorphie_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis polymorphie_prüfer_ausführung_prüfen(SPF_schöpfer_t* schöpfer, Polymorphie_Prüfer* prüfer);
Prüfung_Ergebnis polymorphie_prüfer_fehler_prüfen(SPF_schöpfer_t* schöpfer, Polymorphie_Prüfer* prüfer);
Prüfung_Ergebnis polymorphie_prüfer_methoden_fehler_prüfen(SPF_schöpfer_t* schöpfer, Polymorphie_Prüfer* prüfer);
Prüfung_Ergebnis polymorphie_prüfer_prägen_fehler_prüfen(SPF_schöpfer_t* schöpfer, Polymorphie_Prüfer* prüfer);
Prüfung_Ergebnis polymorphie_prüfer_anpassen_fehler_prüfen(SPF_schöpfer_t* schöpfer, Polymorphie_Prüfer* prüfer);
Prüfung_Ergebnis polymorphie_prüfer_modul_generik_prüfen(SPF_schöpfer_t* schöpfer, Polymorphie_Prüfer* prüfer);

#endif
