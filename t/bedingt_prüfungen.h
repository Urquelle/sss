#ifndef __QS_BEDINGT_PRÜFUNGEN_H__
#define __QS_BEDINGT_PRÜFUNGEN_H__

#include "spf/schöpfer.h"
#include "makros.h"

#include <stdio.h>

typedef struct Bedingt_Prüfer Bedingt_Prüfer;
typedef Prüfung_Ergebnis (Bedingt_Prüfung)(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer);

struct Bedingt_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Bedingt_Prüfer bedingt_prüfer(void);
void bedingt_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis bedingt_prüfer_auswahl_prüfen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer);
Prüfung_Ergebnis bedingt_prüfer_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer);
Prüfung_Ergebnis bedingt_prüfer_lauf_prüfen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer);
Prüfung_Ergebnis bedingt_prüfer_mitglieder_prüfen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer);
Prüfung_Ergebnis bedingt_prüfer_konstanten_prüfen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer);
Prüfung_Ergebnis bedingt_prüfer_literale_prüfen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer);
Prüfung_Ergebnis bedingt_prüfer_lokale_namen_prüfen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer);
Prüfung_Ergebnis bedingt_prüfer_seitenwirt_prüfen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer);

#endif
