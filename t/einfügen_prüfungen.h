#ifndef __QS_EINFÜGEN_PRÜFUNGEN_H__
#define __QS_EINFÜGEN_PRÜFUNGEN_H__

#include "spf/schöpfer.h"
#include "makros.h"

#include <stdio.h>

typedef struct Einfügen_Prüfer Einfügen_Prüfer;
typedef Prüfung_Ergebnis (Einfügen_Prüfung)(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer);

struct Einfügen_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Einfügen_Prüfer einfügen_prüfer(void);
void einfügen_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis einfügen_prüfer_lauf_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer);
Prüfung_Ergebnis einfügen_prüfer_reihenfolge_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer);
Prüfung_Ergebnis einfügen_prüfer_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer);
Prüfung_Ergebnis einfügen_prüfer_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer);
Prüfung_Ergebnis einfügen_prüfer_code_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer);
Prüfung_Ergebnis einfügen_prüfer_code_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer);
Prüfung_Ergebnis einfügen_prüfer_knoten_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer);
Prüfung_Ergebnis einfügen_prüfer_knoten_code_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer);
Prüfung_Ergebnis einfügen_prüfer_knoten_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer);
Prüfung_Ergebnis einfügen_prüfer_code_laufzeit_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer);
Prüfung_Ergebnis einfügen_prüfer_rumpf_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer);
Prüfung_Ergebnis einfügen_prüfer_ablage_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer);
Prüfung_Ergebnis einfügen_prüfer_editor_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer);

#endif
