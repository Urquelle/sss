#ifndef __QS_ATOMAR_PRÜFUNGEN_H__
#define __QS_ATOMAR_PRÜFUNGEN_H__

#include "spf/schöpfer.h"
#include "makros.h"

#include <stdio.h>

typedef struct Atomar_Prüfer Atomar_Prüfer;
typedef Prüfung_Ergebnis (Atomar_Prüfung)(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer);

struct Atomar_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Atomar_Prüfer atomar_prüfer(void);
void atomar_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis atomar_prüfer_ausführung_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer);
Prüfung_Ergebnis atomar_prüfer_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer);
Prüfung_Ergebnis atomar_prüfer_annahme_warnung_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer);
Prüfung_Ergebnis atomar_prüfer_modul_typen_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer);
Prüfung_Ergebnis atomar_prüfer_fäden_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer);
Prüfung_Ergebnis atomar_prüfer_kerne_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer);
Prüfung_Ergebnis atomar_prüfer_faden_fehler_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer);
Prüfung_Ergebnis atomar_prüfer_fasern_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer);
Prüfung_Ergebnis atomar_prüfer_unterbrechen_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer);
Prüfung_Ergebnis atomar_prüfer_vm_fäden_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer);
Prüfung_Ergebnis atomar_prüfer_loslösen_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer);
Prüfung_Ergebnis atomar_prüfer_datenrennen_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer);

#endif
