#ifndef __SPF_syn_H__
#define __SPF_syn_H__

#include "bis/feld.h"
#include "spf/fehler.h"
#include "spf/diagnostik.h"
#include "spf/glied.h"
#include "spf/asb.h"
#include "spf/schöpfer.h"

#define Spezifizierung_Gültig(Spez) ((Spez) != NULL && (Spez)->art != SPF_SYN_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG)
#define Ausdruck_Gültig(Ausdr)      ((Ausdr) != NULL && (Ausdr)->art != SPF_SYN_KNOTEN_AUSDRUCK_UNGÜLTIG)

typedef struct SPF_syntax_t SPF_syntax_t;

struct SPF_syntax_t
{
    SPF_diagnostik_t diagnostik;
    BIS_text_t quelle;
    SPF_schöpfer_t* schöpfer;
    BIS_Feld(SPF_glied_t*) glieder;
    g32 glied_index;
};

SPF_syntax_t* spf_syntax(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, BIS_Feld(SPF_glied_t*) glieder);
SPF_syn_asb_t spf_syn_starten(SPF_syntax_t* syntax, g32 index);

SPF_syn_knoten_t* spf_syn_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_reihe_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_bitschieben_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_vergleich_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_add_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_mult_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_aufruf_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_eigenschaft_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_index_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_basis_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);

SPF_syn_knoten_t* spf_syn_spezifizierung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);

SPF_syn_knoten_t* spf_syn_deklaration_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, w32 mit_abschluss /* = true */);
SPF_syn_knoten_t* spf_syn_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_block_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_wenn_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_für_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_solange_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_weiche_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_deklaration_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_final_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_res_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_weiter_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_sprung_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_raus_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SPF_syn_knoten_t* spf_syn_markierung_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);

BIS_Feld(SPF_syn_marke_t*) spf_syn_marken_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);

SPF_glied_t* spf_syn_glied(SPF_syntax_t* syntax, g32 versatz /* = 0 */);
SPF_glied_t* spf_syn_weiter(SPF_syntax_t* syntax, g32 anzahl /* = 1 */);
SPF_glied_t* spf_syn_erwarte(SPF_syntax_t* syntax, g32 art);
w32 spf_syn_passt(SPF_syntax_t* syntax, g32 art);
w32 spf_syn_ist(SPF_syntax_t* syntax, g32 art, g32 versatz /* = 0 */);
w32 spf_syn_dateiende(SPF_syntax_t* syntax);

g32 spf_syn_glied_zu_binär_op(SPF_glied_t* glied);
g32 spf_syn_glied_zu_unär_op(SPF_glied_t* glied);

#endif

