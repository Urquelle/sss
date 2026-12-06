#ifndef __QS_PARALLEL_H__
#define __QS_PARALLEL_H__

#include "bis/json.h"
#include "bis/pool.h"
#include "spf/parallel.h"
#include "spf/schöpfer.h"

#include "makros.h"

typedef struct Parallel_Prüfer Parallel_Prüfer;
typedef Prüfung_Ergebnis (Parallel_Prüfung)(SPF_schöpfer_t* schöpfer, Parallel_Prüfer* prüfer);

struct Parallel_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Parallel_Prüfer parallel_prüfer(void);
void parallel_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Parallel_Prüfer* prüfer,
    BIS_text_t name,
    Parallel_Prüfung* prüfung,
    FILE* ausgabe);
void parallel_prüfer_alle_prüfungen_ausführen(
    SPF_schöpfer_t* schöpfer,
    Parallel_Prüfer* prüfer,
    FILE* ausgabe);

Prüfung_Ergebnis parallel_prüfer_os_threading_und_pool_prüfen(SPF_schöpfer_t* schöpfer, Parallel_Prüfer* prüfer);
Prüfung_Ergebnis parallel_prüfer_stufe1_multi_datei_determinismus_prüfen(SPF_schöpfer_t* schöpfer, Parallel_Prüfer* prüfer);
Prüfung_Ergebnis parallel_prüfer_stufe2_ir_opt_determinismus_prüfen(SPF_schöpfer_t* schöpfer, Parallel_Prüfer* prüfer);
Prüfung_Ergebnis parallel_prüfer_json_parser_und_schreiber_prüfen(SPF_schöpfer_t* schöpfer, Parallel_Prüfer* prüfer);

#endif
