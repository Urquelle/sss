#ifndef __QS_BÜNDEL_PRÜFUNGEN_H__
#define __QS_BÜNDEL_PRÜFUNGEN_H__

#include "spf/schöpfer.h"
#include "makros.h"

#include <stdio.h>

typedef struct Bündel_Prüfer Bündel_Prüfer;
typedef Prüfung_Ergebnis (Bündel_Prüfung)(SPF_schöpfer_t* schöpfer, Bündel_Prüfer* prüfer);

struct Bündel_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Bündel_Prüfer bündel_prüfer(void);
void bündel_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Bündel_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis bündel_prüfer_fehler_prüfen(SPF_schöpfer_t* schöpfer, Bündel_Prüfer* prüfer);
Prüfung_Ergebnis bündel_prüfer_laufzeitfehler_prüfen(SPF_schöpfer_t* schöpfer, Bündel_Prüfer* prüfer);
Prüfung_Ergebnis bündel_prüfer_ausgabe_prüfen(SPF_schöpfer_t* schöpfer, Bündel_Prüfer* prüfer);
Prüfung_Ergebnis bündel_prüfer_prozessor_prüfen(SPF_schöpfer_t* schöpfer, Bündel_Prüfer* prüfer);
Prüfung_Ergebnis bündel_prüfer_breit_prüfen(SPF_schöpfer_t* schöpfer, Bündel_Prüfer* prüfer);

#endif
