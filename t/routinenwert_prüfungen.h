#ifndef __QS_ROUTINENWERT_PRÜFUNGEN_H__
#define __QS_ROUTINENWERT_PRÜFUNGEN_H__

#include "spf/schöpfer.h"
#include "makros.h"

#include <stdio.h>

typedef struct Routinenwert_Prüfer Routinenwert_Prüfer;
typedef Prüfung_Ergebnis (Routinenwert_Prüfung)(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer);

struct Routinenwert_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Routinenwert_Prüfer routinenwert_prüfer(void);
void routinenwert_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis routinenwert_prüfer_ausführung_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer);
Prüfung_Ergebnis routinenwert_prüfer_arten_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer);
Prüfung_Ergebnis routinenwert_prüfer_fehler_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer);
Prüfung_Ergebnis routinenwert_prüfer_argumentzahl_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer);
Prüfung_Ergebnis routinenwert_prüfer_kein_wert_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer);
Prüfung_Ergebnis routinenwert_prüfer_aufrufziel_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer);
Prüfung_Ergebnis routinenwert_prüfer_panik_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer);
Prüfung_Ergebnis routinenwert_prüfer_stapelverlauf_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer);

#endif
