#ifndef __QS_ERSTELLUNGSZEIT_PRÜFUNGEN_H__
#define __QS_ERSTELLUNGSZEIT_PRÜFUNGEN_H__

#include "spf/schöpfer.h"
#include "makros.h"

#include <stdio.h>

typedef struct Erstellungszeit_Prüfer Erstellungszeit_Prüfer;
typedef Prüfung_Ergebnis (Erstellungszeit_Prüfung)(SPF_schöpfer_t* schöpfer, Erstellungszeit_Prüfer* prüfer);

struct Erstellungszeit_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Erstellungszeit_Prüfer erstellungszeit_prüfer(void);
void erstellungszeit_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Erstellungszeit_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis erstellungszeit_prüfer_werte_prüfen(SPF_schöpfer_t* schöpfer, Erstellungszeit_Prüfer* prüfer);
Prüfung_Ergebnis erstellungszeit_prüfer_fehler_prüfen(SPF_schöpfer_t* schöpfer, Erstellungszeit_Prüfer* prüfer);
Prüfung_Ergebnis erstellungszeit_prüfer_einbetten_prüfen(SPF_schöpfer_t* schöpfer, Erstellungszeit_Prüfer* prüfer);
Prüfung_Ergebnis erstellungszeit_prüfer_einbetten_fehler_prüfen(SPF_schöpfer_t* schöpfer, Erstellungszeit_Prüfer* prüfer);

#endif
