#ifndef __SPF_OPT_H__
#define __SPF_OPT_H__

#include "bis/definitionen.h"
#include "bis/speicher.h"
#include "spf/diagnostik.h"
#include "spf/ir.h"
#include "spf/schöpfer.h"

typedef enum SPF_opt_stufe_e
{
    SPF_OPT_STUFE_O0 = 0, // Debug: keine Optimierungen (nur Verifier)
    SPF_OPT_STUFE_O1 = 1, // Mem2Reg + Constant Folding + CFG-Simplify + DCE
    SPF_OPT_STUFE_O2 = 2, // dazu Inlining, Zerlegen von Verbunden, gleiche Werte + Nachbereinigung (sicher/schnell)
    SPF_OPT_STUFE_OS = 3, // wie O2 mit kleineren Grenzen beim Inlining (klein)
} SPF_opt_stufe_e;

typedef struct SPF_opt_statistik_t SPF_opt_statistik_t;
struct SPF_opt_statistik_t
{
    g64 mem2reg_variablen;
    g64 konstanten_gefaltet;
    g64 zweige_gefaltet;
    g64 blöcke_entfernt;
    g64 blöcke_verschmolzen;
    g64 tote_anweisungen_entfernt;
    g64 tote_block_parameter_entfernt;
    g64 aufrufe_eingebettet;
    g64 verbunde_zerlegt;
    g64 schleifen_umgestellt;
    g64 prüfungen_gestrichen;
    g64 kopien_gespart;
    g64 gleiche_werte;      // Berechnungen, Ladebefehle und Verzweigungen, deren Ergebnis schon bekannt war
    g64 pässe_ausgeführt;
};

SPF_opt_stufe_e spf_opt_stufe_von_modus(SPF_sicherheits_modus_e modus);

// Für das x64-Backend: macht aus kurzen Verzweigungen SPF_IR_OP_WÄHLEN. Liefert `routine`, wenn es nichts zu tun gibt,
// sonst eine Kopie
SPF_ir_routine_t* spf_opt_routine_sprünge_ersetzen(
    BIS_speicher_t* speicher, SPF_ir_routine_t* routine, SPF_sicherheits_modus_e modus);

// Einzelpässe. Hilfstabellen kommen aus `arbeit` und gelten nur bis zum Ende des Passes, alles andere aus `speicher`
w32 spf_opt_routine_cfg_vereinfachen(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* routine, SPF_opt_statistik_t* stat);
w32 spf_opt_routine_mem2reg(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* routine, SPF_opt_statistik_t* stat);
w32 spf_opt_routine_konstanten_falten(
    BIS_speicher_t* speicher,
    BIS_speicher_t* arbeit,
    SPF_ir_routine_t* routine,
    SPF_sicherheits_modus_e modus,
    SPF_opt_statistik_t* stat);
w32 spf_opt_routine_toter_code(
    BIS_speicher_t* speicher,
    BIS_speicher_t* arbeit,
    SPF_ir_routine_t* routine,
    SPF_sicherheits_modus_e modus,
    SPF_opt_statistik_t* stat);
w32 spf_opt_routine_zerlegen(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* routine, SPF_opt_statistik_t* stat);
// Bedingung ans Ende jeder Runde, Unveränderliches vor die Schleife. Setzt aktuelle Vorgänger und Nachfolger voraus
w32 spf_opt_routine_schleifen(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* routine, SPF_sicherheits_modus_e modus, SPF_opt_statistik_t* stat);
// Spart Kopien zwischen Plätzen und Schreiben in Plätze, die niemand liest. Setzt aktuelle Vorgänger und Nachfolger voraus
w32 spf_opt_routine_plätze(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* routine, SPF_sicherheits_modus_e modus, SPF_opt_statistik_t* stat);
// Streicht das Schreiben von 0 in Plätze, die schon leer sind
w32 spf_opt_routine_leere_plätze(BIS_speicher_t* arbeit, SPF_ir_routine_t* routine, SPF_opt_statistik_t* stat);
// Nur das Herausholen; die Schleifen müssen schon umgestellt sein
w32 spf_opt_routine_unveränderliches(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* routine, SPF_sicherheits_modus_e modus);
// Streicht Vergleiche und Überlaufprüfungen, deren Ergebnis feststeht
w32 spf_opt_routine_bedingungen(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* routine, SPF_sicherheits_modus_e modus, SPF_opt_statistik_t* stat);
w32 spf_opt_routine_gleiche_werte(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* routine, SPF_opt_statistik_t* stat);

// Variablen, deren Platz weggefallen ist, haben für den Inspektor keinen Ort mehr
void spf_opt_variablen_abgleichen(BIS_speicher_t* speicher, SPF_ir_modul_t* modul);

// Vollstaendige Optimierungs-Pipeline inkl. Verifier-Lauf nach jedem Pass & Event-Benachrichtigung
w32 spf_opt_modul_ausführen(
    BIS_speicher_t* speicher,
    SPF_schöpfer_t* schöpfer,
    SPF_ir_modul_t* modul,
    SPF_opt_stufe_e stufe,
    SPF_diagnostik_t* diagnostik,
    SPF_opt_statistik_t* stat_erg);

#endif
