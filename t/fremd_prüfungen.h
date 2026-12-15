#ifndef __QS_FREMD_PRÜFUNGEN_H__
#define __QS_FREMD_PRÜFUNGEN_H__

#include "spf/repl.h"
#include "spf/comptime.h"
#include "spf/vm_fremd.h"
#include "spf/schöpfer.h"
#include "makros.h"

#include <stdio.h>

typedef struct Fremd_Prüfer Fremd_Prüfer;
typedef Prüfung_Ergebnis (Fremd_Prüfung)(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);

struct Fremd_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Fremd_Prüfer fremd_prüfer(void);
void fremd_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis fremd_prüfer_nativ_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_fehlerkennung_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_wert_vm_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_wert_nativ_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_rückruf_vm_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_zeiger_nativ_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_zeiger_vm_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_rückruf_nativ_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_variadisch_nativ_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_vm_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_repl_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_erstellungszeit_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_nische_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_erreichbarkeit_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_bibliotheken_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_umgebung_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_export_laufzeit_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_export_nativ_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_export_dekl_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);
Prüfung_Ergebnis fremd_prüfer_vereinigung_und_dekl_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer);

#endif
