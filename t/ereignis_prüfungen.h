#ifndef __QS_EREIGNIS_H__
#define __QS_EREIGNIS_H__

#include "spf/schöpfer.h"

#include "makros.h"

typedef struct Ereignis_Prüfer Ereignis_Prüfer;
typedef Prüfung_Ergebnis (Ereignis_Prüfung)(SPF_schöpfer_t* schöpfer, Ereignis_Prüfer* prüfer);

struct Ereignis_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Ereignis_Prüfer ereignis_prüfer(void);
void ereignis_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Ereignis_Prüfer* prüfer,
    BIS_text_t name,
    Ereignis_Prüfung* prüfung,
    FILE* ausgabe);
void ereignis_prüfer_alle_prüfungen_ausführen(
    SPF_schöpfer_t* schöpfer,
    Ereignis_Prüfer* prüfer,
    FILE* ausgabe);

Prüfung_Ergebnis ereignis_prüfer_stabile_ids_abmelden_und_null_warnung_prüfen(SPF_schöpfer_t* schöpfer, Ereignis_Prüfer* prüfer);
Prüfung_Ergebnis ereignis_prüfer_alle_pipeline_phasen_prüfen(SPF_schöpfer_t* schöpfer, Ereignis_Prüfer* prüfer);
Prüfung_Ergebnis ereignis_prüfer_abbruch_verbraucht_und_diagnose_filter_prüfen(SPF_schöpfer_t* schöpfer, Ereignis_Prüfer* prüfer);
Prüfung_Ergebnis ereignis_prüfer_quelltext_einspeisung_jai_stil_prüfen(SPF_schöpfer_t* schöpfer, Ereignis_Prüfer* prüfer);
Prüfung_Ergebnis ereignis_prüfer_puffer_deterministische_auslieferung_prüfen(SPF_schöpfer_t* schöpfer, Ereignis_Prüfer* prüfer);

#endif
