#ifndef __QS_INSPEKTION_H__
#define __QS_INSPEKTION_H__

#include "spf/schöpfer.h"

#include "makros.h"

typedef struct Inspektion_Prüfer Inspektion_Prüfer;
typedef Prüfung_Ergebnis (Inspektion_Prüfung)(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer);

struct Inspektion_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Inspektion_Prüfer inspektion_prüfer(void);
void inspektion_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis inspektion_prüfer_orte_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer);
Prüfung_Ergebnis inspektion_prüfer_variablen_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer);
Prüfung_Ergebnis inspektion_prüfer_optimierer_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer);
Prüfung_Ergebnis inspektion_prüfer_fehlerstelle_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer);
Prüfung_Ergebnis inspektion_prüfer_haltepunkte_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer);
Prüfung_Ergebnis inspektion_prüfer_schritte_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer);
Prüfung_Ergebnis inspektion_prüfer_werte_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer);
Prüfung_Ergebnis inspektion_prüfer_ausdrücke_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer);
Prüfung_Ergebnis inspektion_prüfer_aufrufe_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer);
Prüfung_Ergebnis inspektion_prüfer_ablauf_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer);
Prüfung_Ergebnis inspektion_prüfer_aufgegeben_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer);

#endif
