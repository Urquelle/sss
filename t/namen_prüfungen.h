#ifndef __QS_NAMEN_PRÜFUNGEN_H__
#define __QS_NAMEN_PRÜFUNGEN_H__

#include "spf/schöpfer.h"
#include "makros.h"

#include <stdio.h>

typedef struct Namen_Prüfer Namen_Prüfer;
typedef Prüfung_Ergebnis (Namen_Prüfung)(SPF_schöpfer_t* schöpfer, Namen_Prüfer* prüfer);

struct Namen_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Namen_Prüfer namen_prüfer(void);
void namen_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Namen_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis namen_prüfer_reserviert_prüfen(SPF_schöpfer_t* schöpfer, Namen_Prüfer* prüfer);
Prüfung_Ergebnis namen_prüfer_schlüsselwörter_prüfen(SPF_schöpfer_t* schöpfer, Namen_Prüfer* prüfer);
Prüfung_Ergebnis namen_prüfer_mit_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, Namen_Prüfer* prüfer);

#endif
