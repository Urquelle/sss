#ifndef __QS_ÜBERLADUNG_PRÜFUNGEN_H__
#define __QS_ÜBERLADUNG_PRÜFUNGEN_H__

#include "spf/schöpfer.h"
#include "makros.h"

#include <stdio.h>

typedef struct Überladung_Prüfer Überladung_Prüfer;
typedef Prüfung_Ergebnis (Überladung_Prüfung)(SPF_schöpfer_t* schöpfer, Überladung_Prüfer* prüfer);

struct Überladung_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Überladung_Prüfer überladung_prüfer(void);
void überladung_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Überladung_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis überladung_prüfer_ausführung_prüfen(SPF_schöpfer_t* schöpfer, Überladung_Prüfer* prüfer);
Prüfung_Ergebnis überladung_prüfer_operator_prüfen(SPF_schöpfer_t* schöpfer, Überladung_Prüfer* prüfer);
Prüfung_Ergebnis überladung_prüfer_fehler_prüfen(SPF_schöpfer_t* schöpfer, Überladung_Prüfer* prüfer);

#endif
