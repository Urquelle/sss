#ifndef __QS_OPT_H__
#define __QS_OPT_H__

#include "spf/opt.h"
#include "spf/schöpfer.h"

#include "makros.h"

typedef struct Opt_Prüfer Opt_Prüfer;
typedef Prüfung_Ergebnis (Opt_Prüfung)(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);

struct Opt_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Opt_Prüfer opt_prüfer(void);
void opt_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Opt_Prüfer* prüfer,
    BIS_text_t name,
    Opt_Prüfung* prüfung,
    FILE* ausgabe);
void opt_prüfer_alle_prüfungen_ausführen(
    SPF_schöpfer_t* schöpfer,
    Opt_Prüfer* prüfer,
    FILE* ausgabe);

Prüfung_Ergebnis opt_prüfer_block_parameter_und_parallel_kopie_prüfen(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);
Prüfung_Ergebnis opt_prüfer_mem2reg_schleifen_und_adressen_prüfen(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);
Prüfung_Ergebnis opt_prüfer_mem2reg_nullen_prüfen(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);
Prüfung_Ergebnis opt_prüfer_konstanten_falten_und_sicherheit_prüfen(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);
Prüfung_Ergebnis opt_prüfer_cfg_und_dce_prüfen(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);
Prüfung_Ergebnis opt_prüfer_inlining_o2_os_und_mehrfach_prüfen(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);
Prüfung_Ergebnis opt_prüfer_verbunde_zerlegen_prüfen(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);
Prüfung_Ergebnis opt_prüfer_gleiche_werte_prüfen(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);
Prüfung_Ergebnis opt_prüfer_einbetten_mit_plätzen_prüfen(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);
Prüfung_Ergebnis opt_prüfer_tote_ladebefehle_prüfen(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);
Prüfung_Ergebnis opt_prüfer_typregel_prüfen(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);
Prüfung_Ergebnis opt_prüfer_schleifen_prüfen(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);
Prüfung_Ergebnis opt_prüfer_grenzprüfungen_prüfen(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);
Prüfung_Ergebnis opt_prüfer_plätze_prüfen(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);
Prüfung_Ergebnis opt_prüfer_leere_plätze_prüfen(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);
Prüfung_Ergebnis opt_prüfer_e2e_parität_o0_bis_os_prüfen(SPF_schöpfer_t* schöpfer, Opt_Prüfer* prüfer);

#endif
