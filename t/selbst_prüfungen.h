#ifndef __QS_SELBST_PRÜFUNGEN_H__
#define __QS_SELBST_PRÜFUNGEN_H__

#include "spf/schöpfer.h"
#include "makros.h"

#include <stdio.h>

typedef struct Selbst_Prüfer Selbst_Prüfer;
typedef Prüfung_Ergebnis (Selbst_Prüfung)(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer);

struct Selbst_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Selbst_Prüfer selbst_prüfer(void);
void selbst_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis selbst_prüfer_ausführung_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer);
Prüfung_Ergebnis selbst_prüfer_fehler_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer);
Prüfung_Ergebnis selbst_prüfer_schalter_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer);
Prüfung_Ergebnis selbst_prüfer_bedingt_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer);
Prüfung_Ergebnis selbst_prüfer_beliebig_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer);
Prüfung_Ergebnis selbst_prüfer_abbruch_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer);
Prüfung_Ergebnis selbst_prüfer_marken_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer);
Prüfung_Ergebnis selbst_prüfer_selbstbezug_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer);
Prüfung_Ergebnis selbst_prüfer_schalen_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer);

#endif
