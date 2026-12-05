#ifndef __QS_TABELLE_PRÜFUNGEN_H__
#define __QS_TABELLE_PRÜFUNGEN_H__

#include "bis/speicher.h"
#include "bis/tabelle.h"
#include "bis/intern.h"
#include "spf/quelle.h"
#include "spf/diagnostik.h"
#include "spf/schöpfer.h"
#include "makros.h"

#include <stdio.h>

typedef struct Tabelle_Prüfer Tabelle_Prüfer;
typedef Prüfung_Ergebnis (Tabelle_Prüfung)(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer);

struct Tabelle_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Tabelle_Prüfer tabelle_prüfer(void);
void tabelle_prüfer_prüfung_ausführen(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer, BIS_text_t name, Tabelle_Prüfung* prüfung, FILE* ausgabe);
void tabelle_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis tabelle_prüfer_hashmap_grundlagen_prüfen(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer);
Prüfung_Ergebnis tabelle_prüfer_hashmap_rehash_prüfen(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer);
Prüfung_Ergebnis tabelle_prüfer_interning_prüfen(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer);
Prüfung_Ergebnis tabelle_prüfer_speicher_marke_prüfen(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer);
Prüfung_Ergebnis tabelle_prüfer_quelle_zeilenindex_prüfen(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer);
Prüfung_Ergebnis tabelle_prüfer_diagnostik_format_und_sortierung_prüfen(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer);

#endif
