#ifndef __SPF_X64_REGALLOC_H__
#define __SPF_X64_REGALLOC_H__

#include "bis/definitionen.h"
#include "bis/speicher.h"
#include "spf/ir.h"
#include "spf/x64_kodierer.h"

typedef enum SPF_x64_ort_art_e
{
    SPF_X64_ORT_UNBENUTZT = 0,
    SPF_X64_ORT_GPR       = 1,
    SPF_X64_ORT_XMM       = 2,
    SPF_X64_ORT_STAPEL    = 3,
    SPF_X64_ORT_PAAR      = 4, // 128-Bit-Wert in zwei GPRs
} SPF_x64_ort_art_e;

typedef struct SPF_x64_wert_ort_t SPF_x64_wert_ort_t;
struct SPF_x64_wert_ort_t
{
    SPF_x64_ort_art_e art;
    g32 reg;            // SPF_x64_reg_e oder SPF_x64_xmm_e (bei PAAR: untere Hälfte)
    g32 reg_hoch;       // bei PAAR: obere Hälfte
    g32 stapel_versatz; // Positiver Abstand unterhalb RBP ([rbp - stapel_versatz])
    w32 ist_dezimal;
    g32 start_punkt;
    g32 ende_punkt;
    w32 überlebt_aufruf;
};

typedef struct SPF_x64_regalloc_t SPF_x64_regalloc_t;
struct SPF_x64_regalloc_t
{
    g32 wert_anzahl;
    SPF_x64_wert_ort_t* orte;
    n32 genutzte_callee_gpr_maske; // Bit i => SPF_x64_reg_e i muss gesichert werden
    n32 genutzte_callee_xmm_maske; // Bit i => SPF_x64_xmm_e i muss gesichert werden (Win64 XMM6..15)
    g32 spill_anzahl;
    g32 gpr_zugewiesen;
    g32 xmm_zugewiesen;
};

SPF_x64_regalloc_t* spf_x64_regalloc_erstellen(BIS_speicher_t* speicher);
void spf_x64_regalloc_init(SPF_x64_regalloc_t* ra);

void spf_x64_regalloc_berechnen(
    BIS_speicher_t* speicher,
    SPF_x64_regalloc_t* ra,
    SPF_ir_routine_t* routine,
    SPF_x64_ziel_e ziel);

#endif
