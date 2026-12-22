#include "spf/x64.h"
#include "spf/x64_inspektion.h"

#define SPF_X64_MAX_BIBLIOTHEKEN 64
#define SPF_X64_UMGEBUNG         SPF_X64_R15 // reserviert, siehe x64_regalloc.c
#include "rt/sss_128.h"

#include "bis/bs.h"
#include "spf/fehler.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if defined(_WIN32) || defined(WIN32)
#include <windows.h>
#endif

typedef struct SPF_x64_daten_puffer_t SPF_x64_daten_puffer_t;
struct SPF_x64_daten_puffer_t
{
    BIS_speicher_t* speicher;
    BIS_SegmentFeld(n8) bytes;
    BIS_SegmentFeld(SPF_x64_relok_t) reloks;
};

typedef struct SPF_x64_modul_bau_t SPF_x64_modul_bau_t;
struct SPF_x64_modul_bau_t
{
    BIS_speicher_t* speicher;
    SPF_ir_modul_t* modul;
    SPF_x64_ziel_e ziel;
    SPF_x64_kodierer_t* kod;
    SPF_x64_daten_puffer_t rodata;
    SPF_x64_daten_puffer_t relro;
    n32 bss_größe;
    n32* global_versätze;
    n32* vtable_versätze;
    BIS_text_t* routine_symbole;
    BIS_SegmentFeld(SPF_x64_symbol_t) symbole;
    n32 texte_daten_relro_versatz;
    n32 texte_verbunde_relro_versatz; // je Text { daten; länge }
    n32 texte_längen_rodata_versatz;
    n32 texte_anzahl;
    n32 modul_info_relro_versatz;
    SPF_x64_statistik_t statistik;
    SPF_x64_inspektion_t insp;
};

// Rechenfalle mit eigener Quellstelle (umgebung/panik_steuerung, --inspektion)
typedef struct SPF_x64_panik_stelle_t
{
    g32 marke;
    g32 routine_id; // -1: gleich die Laufzeit rufen
    g32 grund; // 0: steht in RAX
    SPF_ir_ort_t ort;
} SPF_x64_panik_stelle_t;

typedef struct SPF_x64_routine_bau_t SPF_x64_routine_bau_t;
struct SPF_x64_routine_bau_t
{
    BIS_SegmentFeld(SPF_x64_panik_stelle_t) panik_stellen;
    SPF_x64_modul_bau_t* mb;
    SPF_ir_routine_t* routine;
    SPF_x64_regalloc_t* ra;
    g32* block_marken;
    g32 epilog_marke;
    g32 trap_überlauf_marke;
    g32 trap_div0_marke;
    g32 trap_mod0_marke;
    w32 braucht_trap_überlauf;
    w32 braucht_trap_div0;
    w32 braucht_trap_mod0;

    SPF_x64_reg_e gesicherte_gprs[8];
    g32 gesicherte_gpr_anzahl;
    SPF_x64_xmm_e gesicherte_xmms[16];
    g32 gesicherte_xmm_anzahl;

    g32 xmm_save_basis;  // [rbp - xmm_save_basis - i*8]
    g32 param_basis;     // [rbp - param_basis - i*8]
    g32 spill_basis;     // [rbp - spill_basis - slot*8]
    g32 par_basis;       // [rbp - par_basis - i*8]
    g32 marke_versatz;        // [rbp - marke_versatz]
    g32 umg_versatz;          // [rbp - umg_versatz]
    g32 ret_versatz;          // [rbp - ret_versatz]
    g32 letztes_erg0_versatz; // [rbp - letztes_erg0_versatz]
    g32 temp128_versatz;      // [rbp - temp128_versatz], 48 Bytes aufwärts
    w32 hat_alloka;
    w32 hat_umgebung_setzen;
    w32 hat_ergebnis;

    // Nur mit --inspektion: je SSA-Wert die Nummer seines Merkplatzes + 1, [rbp - merk_basis - nr*8]
    g32* merkplätze;
    g32 merkplatz_anzahl;
    g32 merk_basis;
};

static void
x64_dp_init(BIS_speicher_t* speicher, SPF_x64_daten_puffer_t* dp)
{
    dp->speicher = speicher;
    bis_sf_init(&dp->bytes);
    bis_sf_init(&dp->reloks);
}

static n32
x64_dp_ausrichten(SPF_x64_daten_puffer_t* dp, n32 ausrichtung)
{
    n32 pos = (n32)bis_sf_anzahl(&dp->bytes);
    if (ausrichtung > 1)
    {
        while ((pos % ausrichtung) != 0)
        {
            bis_sf_hinzufügen(dp->speicher, &dp->bytes, 0);
            pos += 1;
        }
    }
    return pos;
}

static void
x64_dp_bytes(SPF_x64_daten_puffer_t* dp, const void* zgr, n32 größe)
{
    const n8* p = (const n8*)zgr;
    for (n32 i = 0; i < größe; ++i)
    {
        bis_sf_hinzufügen(dp->speicher, &dp->bytes, p[i]);
    }
}

static void
x64_dp_u64(SPF_x64_daten_puffer_t* dp, n64 wert)
{
    for (g32 i = 0; i < 8; ++i)
    {
        bis_sf_hinzufügen(dp->speicher, &dp->bytes, (n8)((wert >> (i * 8)) & 0xFFULL));
    }
}

static n32
x64_rodata_d64_hinzufügen(SPF_x64_modul_bau_t* mb, d64 wert)
{
    n32 off = x64_dp_ausrichten(&mb->rodata, 8);
    n64 bits = 0;
    memcpy(&bits, &wert, sizeof(bits));
    x64_dp_u64(&mb->rodata, bits);
    return off;
}

static BIS_text_t
x64_text_kopieren(BIS_speicher_t* speicher, const char* str)
{
    size_t len = strlen(str);
    char* kop = (char*)speicher->Anfordern(speicher, (g64)len + 1);
    memcpy(kop, str, len + 1);
    return (BIS_text_t){ .daten = kop, .größe = (g32)len, .länge = (g32)len };
}

static g32
x64_typ_breite_bits(SPF_ir_typ_e typ)
{
    switch (typ)
    {
        case SPF_IR_TYP_BOOL:
        case SPF_IR_TYP_G8:
        case SPF_IR_TYP_N8:   return 8;
        case SPF_IR_TYP_G16:
        case SPF_IR_TYP_N16:  return 16;
        case SPF_IR_TYP_G32:
        case SPF_IR_TYP_N32:
        case SPF_IR_TYP_D32:  return 32;
        default:              return 64;
    }
}

static SPF_ir_typ_e
x64_wert_typ(SPF_ir_routine_t* routine, g32 wert_id)
{
    if (routine != NULL && wert_id >= 0 && (n64)wert_id < bis_sf_anzahl(&routine->wert_typen))
    {
        return bis_sf_wert(&routine->wert_typen, (n64)wert_id);
    }
    return SPF_IR_TYP_G64;
}

static g32
x64_spill_disp(const SPF_x64_routine_bau_t* rb, g32 stapel_versatz)
{
    // stapel_versatz ist 8, 16, 24, ... -> Slot-Index (stapel_versatz / 8 - 1)
    g32 slot = (stapel_versatz / 8) - 1;
    return -(rb->spill_basis + slot * 8);
}

// Position eines Parameters in der Argumentfolge (128-Bit-Werte belegen zwei)
static g32
x64_param_position(SPF_ir_routine_t* routine, g32 index)
{
    g32 pos = 0;
    for (g32 p = 0; p < index; ++p)
    {
        pos += (n64)p < bis_sf_anzahl(&routine->parameter_typen) &&
               spf_ir_typ_ist_128(bis_sf_wert(&routine->parameter_typen, (n64)p)) ? 2 : 1;
    }
    return pos;
}

static void
x64_wert_laden_gpr(SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_reg_e ziel_reg)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    if (wert_id < 0 || wert_id >= rb->ra->wert_anzahl)
    {
        spf_x64_xor_r32_r32(kod, ziel_reg, ziel_reg);
        return;
    }
    SPF_x64_wert_ort_t ort = rb->ra->orte[wert_id];
    switch (ort.art)
    {
        case SPF_X64_ORT_GPR:
        case SPF_X64_ORT_PAAR: // untere Hälfte
            spf_x64_mov_rr(kod, ziel_reg, (SPF_x64_reg_e)ort.reg);
            break;
        case SPF_X64_ORT_STAPEL:
            spf_x64_mov_rm64(kod, ziel_reg, SPF_X64_RBP, x64_spill_disp(rb, ort.stapel_versatz));
            break;
        case SPF_X64_ORT_XMM:
            spf_x64_movq_rx(kod, ziel_reg, (SPF_x64_xmm_e)ort.reg);
            break;
        default:
            spf_x64_xor_r32_r32(kod, ziel_reg, ziel_reg);
            break;
    }
}

static void
x64_wert_speichern_gpr(SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_reg_e quell_reg)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    if (wert_id < 0 || wert_id >= rb->ra->wert_anzahl)
    {
        return;
    }
    SPF_x64_wert_ort_t ort = rb->ra->orte[wert_id];
    switch (ort.art)
    {
        case SPF_X64_ORT_GPR:
            spf_x64_mov_rr(kod, (SPF_x64_reg_e)ort.reg, quell_reg);
            break;
        case SPF_X64_ORT_STAPEL:
            spf_x64_mov_mr64(kod, SPF_X64_RBP, x64_spill_disp(rb, ort.stapel_versatz), quell_reg);
            break;
        case SPF_X64_ORT_XMM:
            spf_x64_movq_xr(kod, (SPF_x64_xmm_e)ort.reg, quell_reg);
            break;
        default:
            break;
    }
}

static void
x64_wert_laden_xmm(SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_xmm_e ziel_xmm)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    if (wert_id < 0 || wert_id >= rb->ra->wert_anzahl)
    {
        spf_x64_xorpd(kod, ziel_xmm, ziel_xmm);
        return;
    }
    SPF_x64_wert_ort_t ort = rb->ra->orte[wert_id];
    switch (ort.art)
    {
        case SPF_X64_ORT_XMM:
            spf_x64_movsd_xx(kod, ziel_xmm, (SPF_x64_xmm_e)ort.reg);
            break;
        case SPF_X64_ORT_STAPEL:
            spf_x64_movsd_xm(kod, ziel_xmm, SPF_X64_RBP, x64_spill_disp(rb, ort.stapel_versatz));
            break;
        case SPF_X64_ORT_GPR:
            spf_x64_movq_xr(kod, ziel_xmm, (SPF_x64_reg_e)ort.reg);
            break;
        default:
            spf_x64_xorpd(kod, ziel_xmm, ziel_xmm);
            break;
    }
}

static void
x64_wert_speichern_xmm(SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_xmm_e quell_xmm)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    if (wert_id < 0 || wert_id >= rb->ra->wert_anzahl)
    {
        return;
    }
    SPF_x64_wert_ort_t ort = rb->ra->orte[wert_id];
    switch (ort.art)
    {
        case SPF_X64_ORT_XMM:
            spf_x64_movsd_xx(kod, (SPF_x64_xmm_e)ort.reg, quell_xmm);
            break;
        case SPF_X64_ORT_STAPEL:
            spf_x64_movsd_mx(kod, SPF_X64_RBP, x64_spill_disp(rb, ort.stapel_versatz), quell_xmm);
            break;
        case SPF_X64_ORT_GPR:
            spf_x64_movq_rx(kod, (SPF_x64_reg_e)ort.reg, quell_xmm);
            break;
        default:
            break;
    }
}

// Sprungziel einer Rechenfalle: an Stellen mit Ortsroutine eine eigene, sonst die gemeinsame der Routine
static g32
x64_falle(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, g32 grund)
{
    if (ia->panik_routine > 0 || rb->mb->insp.voll)
    {
        SPF_x64_panik_stelle_t stelle = {
            .marke = spf_x64_kod_marke_neu(rb->mb->kod),
            .routine_id = ia->panik_routine - 1,
            .grund = grund,
            .ort = ia->ort,
        };
        bis_sf_hinzufügen(rb->mb->speicher, &rb->panik_stellen, stelle);
        return stelle.marke;
    }
    if (grund == 1)
    {
        rb->braucht_trap_überlauf = true;
        return rb->trap_überlauf_marke;
    }
    if (grund == 2)
    {
        rb->braucht_trap_div0 = true;
        return rb->trap_div0_marke;
    }
    rb->braucht_trap_mod0 = true;
    return rb->trap_mod0_marke;
}

// --- Mitschreiben für x64_inspektion.c ---

static SPF_x64_insp_routine_t*
x64_insp_beginnen(SPF_x64_modul_bau_t* mb, BIS_text_t symbol, const SPF_ir_routine_t* routine)
{
    SPF_x64_insp_routine_t neu = { .ir = routine, .symbol = symbol, .von = spf_x64_kod_position(mb->kod) };
    bis_sf_init(&neu.sicherungen);
    bis_sf_init(&neu.zeilen);
    bis_sf_init(&neu.variablen);
    bis_sf_hinzufügen(mb->speicher, &mb->insp.routinen, neu);
    return bis_sf_letztes(&mb->insp.routinen);
}

// Gleich nach dem Befehl, der `reg` in [rbp - unter_rbp] ablegt
static void
x64_insp_gesichert(SPF_x64_modul_bau_t* mb, SPF_x64_insp_routine_t* ir, SPF_x64_reg_e reg, g32 unter_rbp)
{
    SPF_x64_insp_sicherung_t s = { .reg = reg, .unter_rbp = unter_rbp, .ab = spf_x64_kod_position(mb->kod) };
    bis_sf_hinzufügen(mb->speicher, &ir->sicherungen, s);
}

// Ab hier gehört der Code zu `ort`
static void
x64_insp_zeile(SPF_x64_modul_bau_t* mb, SPF_x64_insp_routine_t* ir, SPF_ir_ort_t ort)
{
    if (!mb->insp.voll || ort.quelle <= 0)
    {
        return;
    }
    n64 anzahl = bis_sf_anzahl(&ir->zeilen);
    const SPF_x64_insp_zeile_t* letzte = anzahl > 0 ? bis_sf_element(&ir->zeilen, anzahl - 1) : NULL;
    if (letzte == NULL || letzte->ort.quelle != ort.quelle || letzte->ort.versatz != ort.versatz)
    {
        SPF_x64_insp_zeile_t z = { .versatz = spf_x64_kod_position(mb->kod), .ort = ort };
        bis_sf_hinzufügen(mb->speicher, &ir->zeilen, z);
    }
}

// Kommt der Code nach den `final`-Aufrufen auf die Zeile von `ergo` zurück? Ein Haltepunkt dort hielte sonst zweimal
static w32
x64_insp_zeile_wiederholt(
    const SPF_x64_modul_bau_t* mb, const SPF_x64_insp_routine_t* ir, SPF_ir_ort_t ort, SPF_ir_ort_t ergo)
{
    g32 zeile = 0;
    g32 spalte = 0;
    if (ort.quelle != ergo.quelle || ort.versatz < ergo.versatz)
    {
        return false;
    }
    g32 ergo_zeile = 0;
    spf_ir_ort_auflösen(mb->modul, ergo, &ergo_zeile, &spalte);
    spf_ir_ort_auflösen(mb->modul, ort, &zeile, &spalte);
    if (zeile != ergo_zeile)
    {
        return false;
    }
    for (n64 i = bis_sf_anzahl(&ir->zeilen); i > 1; --i) // die erste ist der Kopf der Routine
    {
        SPF_ir_ort_t anderer = bis_sf_element(&ir->zeilen, i - 1)->ort;
        g64 abstand = (g64)anderer.versatz - (g64)ort.versatz;
        if (anderer.quelle == ort.quelle && abstand > -4096 && abstand < 4096)
        {
            g32 andere_zeile = 0;
            spf_ir_ort_auflösen(mb->modul, anderer, &andere_zeile, &spalte);
            if (andere_zeile == zeile)
            {
                return true;
            }
        }
    }
    return false;
}

// Eine Variable gilt im Code vom ersten bis zum letzten Befehl aus ihrem Bereich im Quelltext
static void
x64_insp_variablen(SPF_x64_routine_bau_t* rb, SPF_x64_insp_routine_t* ir)
{
    for (n64 i = 0; rb->mb->insp.voll && i < bis_sf_anzahl(&rb->routine->variablen); ++i)
    {
        const SPF_ir_variable_t* v = bis_sf_element(&rb->routine->variablen, i);
        if (v->adresse < 0 || v->adresse >= rb->ra->wert_anzahl || rb->merkplätze[v->adresse] == 0)
        {
            continue;
        }
        SPF_x64_insp_variable_t neu = { .ir = v, .von = ir->von, .bis = ir->bis,
            .unter_rbp = rb->merk_basis + (rb->merkplätze[v->adresse] - 1) * 8 };
        if (!v->ist_parameter)
        {
            neu.von = ir->bis;
            neu.bis = ir->von;
            for (n64 z = 0; z < bis_sf_anzahl(&ir->zeilen); ++z)
            {
                const SPF_x64_insp_zeile_t* zeile = bis_sf_element(&ir->zeilen, z);
                if (zeile->ort.quelle == v->quelle && zeile->ort.versatz >= v->von && zeile->ort.versatz < v->bis)
                {
                    n32 ende = z + 1 < bis_sf_anzahl(&ir->zeilen)
                        ? bis_sf_element(&ir->zeilen, z + 1)->versatz : ir->bis;
                    neu.von = zeile->versatz < neu.von ? zeile->versatz : neu.von;
                    neu.bis = ende > neu.bis ? ende : neu.bis;
                }
            }
        }
        if (neu.von < neu.bis)
        {
            bis_sf_hinzufügen(rb->mb->speicher, &ir->variablen, neu);
        }
    }
}

static void
x64_ganzzahl_kanonisieren(SPF_x64_kodierer_t* kod, SPF_ir_typ_e typ, SPF_x64_reg_e reg)
{
    switch (typ)
    {
        case SPF_IR_TYP_G8:  spf_x64_movsx_r64_r8(kod, reg, reg); break;
        case SPF_IR_TYP_G16: spf_x64_movsx_r64_r16(kod, reg, reg); break;
        case SPF_IR_TYP_G32: spf_x64_movsxd_r64_r32(kod, reg, reg); break;
        case SPF_IR_TYP_N8:  spf_x64_movzx_r64_r8(kod, reg, reg); break;
        case SPF_IR_TYP_N16: spf_x64_movzx_r64_r16(kod, reg, reg); break;
        case SPF_IR_TYP_N32: spf_x64_mov_r32_r32(kod, reg, reg); break;
        default: break;
    }
}

static SPF_x64_reg_e
x64_abi_int_arg_reg(SPF_x64_ziel_e ziel, g32 idx)
{
    if (ziel == SPF_X64_ZIEL_WIN64)
    {
        static const SPF_x64_reg_e regs[4] = { SPF_X64_RCX, SPF_X64_RDX, SPF_X64_R8, SPF_X64_R9 };
        return (idx >= 0 && idx < 4) ? regs[idx] : SPF_X64_REG_KEIN;
    }
    static const SPF_x64_reg_e regs[6] = {
        SPF_X64_RDI, SPF_X64_RSI, SPF_X64_RDX, SPF_X64_RCX, SPF_X64_R8, SPF_X64_R9
    };
    return (idx >= 0 && idx < 6) ? regs[idx] : SPF_X64_REG_KEIN;
}

static BIS_text_t x64_rückruf_symbol(SPF_x64_modul_bau_t* mb, g32 id);

static void
x64_rt_aufruf_0(SPF_x64_kodierer_t* kod, const char* sym)
{
    spf_x64_call_relok(kod, bis_text((char*)sym));
}

static void
x64_rt_aufruf_1_int(SPF_x64_kodierer_t* kod, SPF_x64_ziel_e ziel, const char* sym, SPF_x64_reg_e a0)
{
    SPF_x64_reg_e r0 = x64_abi_int_arg_reg(ziel, 0);
    spf_x64_mov_rr(kod, r0, a0);
    spf_x64_call_relok(kod, bis_text((char*)sym));
}

static void
x64_rt_aufruf_1_imm(SPF_x64_kodierer_t* kod, SPF_x64_ziel_e ziel, const char* sym, g64 imm0)
{
    SPF_x64_reg_e r0 = x64_abi_int_arg_reg(ziel, 0);
    spf_x64_mov_ri64(kod, r0, imm0);
    spf_x64_call_relok(kod, bis_text((char*)sym));
}

static void
x64_rt_aufruf_2_int(
    SPF_x64_kodierer_t* kod,
    SPF_x64_ziel_e ziel,
    const char* sym,
    SPF_x64_reg_e a0,
    SPF_x64_reg_e a1)
{
    // Achtung bei Zielkonflikten: a0/a1 sind typischerweise RAX/RCX/R10 -> sicher über R10/R11 falls nötig
    SPF_x64_reg_e r0 = x64_abi_int_arg_reg(ziel, 0);
    SPF_x64_reg_e r1 = x64_abi_int_arg_reg(ziel, 1);
    if (a1 == r0)
    {
        spf_x64_mov_rr(kod, SPF_X64_R10, a1);
        spf_x64_mov_rr(kod, r0, a0);
        spf_x64_mov_rr(kod, r1, SPF_X64_R10);
    }
    else
    {
        spf_x64_mov_rr(kod, r0, a0);
        spf_x64_mov_rr(kod, r1, a1);
    }
    spf_x64_call_relok(kod, bis_text((char*)sym));
}

static void
x64_rt_aufruf_3_int(
    SPF_x64_kodierer_t* kod,
    SPF_x64_ziel_e ziel,
    const char* sym,
    SPF_x64_reg_e a0,
    SPF_x64_reg_e a1,
    g64 imm2)
{
    SPF_x64_reg_e r0 = x64_abi_int_arg_reg(ziel, 0);
    SPF_x64_reg_e r1 = x64_abi_int_arg_reg(ziel, 1);
    SPF_x64_reg_e r2 = x64_abi_int_arg_reg(ziel, 2);
    if (a1 == r0)
    {
        spf_x64_mov_rr(kod, SPF_X64_R10, a1);
        spf_x64_mov_rr(kod, r0, a0);
        spf_x64_mov_rr(kod, r1, SPF_X64_R10);
    }
    else
    {
        spf_x64_mov_rr(kod, r0, a0);
        spf_x64_mov_rr(kod, r1, a1);
    }
    spf_x64_mov_ri64(kod, r2, imm2);
    spf_x64_call_relok(kod, bis_text((char*)sym));
}

/* 128-Bit-Ganzzahlen: in einem Registerpaar oder als Paar auf dem Stapel (unten die niederwertige Hälfte) {{{ */
static w32
x64_ist_128_art(SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_ort_art_e art)
{
    return wert_id >= 0 && wert_id < rb->ra->wert_anzahl &&
           spf_ir_typ_ist_128(x64_wert_typ(rb->routine, wert_id)) &&
           rb->ra->orte[wert_id].art == art;
}

static g32
x64_128_disp(SPF_x64_routine_bau_t* rb, g32 wert_id)
{
    return x64_spill_disp(rb, rb->ra->orte[wert_id].stapel_versatz);
}

// Zielregister sind immer Hilfsregister, die nie vergeben werden
static void
x64_128_laden(SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_reg_e unten, SPF_x64_reg_e oben)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    if (x64_ist_128_art(rb, wert_id, SPF_X64_ORT_PAAR))
    {
        spf_x64_mov_rr(kod, unten, (SPF_x64_reg_e)rb->ra->orte[wert_id].reg);
        spf_x64_mov_rr(kod, oben, (SPF_x64_reg_e)rb->ra->orte[wert_id].reg_hoch);
        return;
    }
    if (x64_ist_128_art(rb, wert_id, SPF_X64_ORT_STAPEL))
    {
        spf_x64_mov_rm64(kod, unten, SPF_X64_RBP, x64_128_disp(rb, wert_id));
        spf_x64_mov_rm64(kod, oben, SPF_X64_RBP, x64_128_disp(rb, wert_id) + 8);
        return;
    }
    x64_wert_laden_gpr(rb, wert_id, unten);
    spf_x64_xor_r32_r32(kod, oben, oben);
}

static void
x64_128_speichern(SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_reg_e unten, SPF_x64_reg_e oben)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    if (x64_ist_128_art(rb, wert_id, SPF_X64_ORT_PAAR))
    {
        spf_x64_mov_rr(kod, (SPF_x64_reg_e)rb->ra->orte[wert_id].reg, unten);
        spf_x64_mov_rr(kod, (SPF_x64_reg_e)rb->ra->orte[wert_id].reg_hoch, oben);
    }
    else if (x64_ist_128_art(rb, wert_id, SPF_X64_ORT_STAPEL))
    {
        spf_x64_mov_mr64(kod, SPF_X64_RBP, x64_128_disp(rb, wert_id), unten);
        spf_x64_mov_mr64(kod, SPF_X64_RBP, x64_128_disp(rb, wert_id) + 8, oben);
    }
}

// Ein Argument-Teil: 128-Bit-Werte werden als zwei 8-Byte-Argumente übergeben
static void
x64_teil_laden(SPF_x64_routine_bau_t* rb, g32 wert_id, g32 teil, SPF_x64_reg_e reg)
{
    if (teil == 0)
    {
        x64_wert_laden_gpr(rb, wert_id, reg);
    }
    else if (x64_ist_128_art(rb, wert_id, SPF_X64_ORT_PAAR))
    {
        spf_x64_mov_rr(rb->mb->kod, reg, (SPF_x64_reg_e)rb->ra->orte[wert_id].reg_hoch);
    }
    else if (x64_ist_128_art(rb, wert_id, SPF_X64_ORT_STAPEL))
    {
        spf_x64_mov_rm64(rb->mb->kod, reg, SPF_X64_RBP, x64_128_disp(rb, wert_id) + 8);
    }
    else
    {
        spf_x64_xor_r32_r32(rb->mb->kod, reg, reg);
    }
}

// Zwischenspeicher im Rahmen (0 und 1: Operanden, 2: Ergebnis)
static g32
x64_128_temp(const SPF_x64_routine_bau_t* rb, g32 nr)
{
    return -rb->temp128_versatz + nr * 16;
}

// Verschiebung eines 128-Bit-Operanden im Rahmen, für Aufrufe der Laufzeit mit Zeigern
static g32
x64_128_operand(SPF_x64_routine_bau_t* rb, g32 wert_id, g32 nr)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    if (x64_ist_128_art(rb, wert_id, SPF_X64_ORT_STAPEL))
    {
        return x64_128_disp(rb, wert_id);
    }
    x64_128_laden(rb, wert_id, SPF_X64_RAX, SPF_X64_RDX);
    spf_x64_mov_mr64(kod, SPF_X64_RBP, x64_128_temp(rb, nr), SPF_X64_RAX);
    spf_x64_mov_mr64(kod, SPF_X64_RBP, x64_128_temp(rb, nr) + 8, SPF_X64_RDX);
    return x64_128_temp(rb, nr);
}

// Wohin die Laufzeit schreibt; danach x64_128_ergebnis_übernehmen aufrufen
static g32
x64_128_ergebnis_disp(SPF_x64_routine_bau_t* rb, g32 wert_id)
{
    return x64_ist_128_art(rb, wert_id, SPF_X64_ORT_STAPEL) ? x64_128_disp(rb, wert_id) : x64_128_temp(rb, 2);
}

static void
x64_128_ergebnis_übernehmen(SPF_x64_routine_bau_t* rb, g32 wert_id)
{
    if (x64_ist_128_art(rb, wert_id, SPF_X64_ORT_PAAR))
    {
        spf_x64_mov_rm64(rb->mb->kod, SPF_X64_RAX, SPF_X64_RBP, x64_128_temp(rb, 2));
        spf_x64_mov_rm64(rb->mb->kod, SPF_X64_RDX, SPF_X64_RBP, x64_128_temp(rb, 2) + 8);
        x64_128_speichern(rb, wert_id, SPF_X64_RAX, SPF_X64_RDX);
    }
}

// Gerechnet wird in double; ein D32-Ergebnis in XMM0 wird auf float gerundet
static void
x64_d32_runden(SPF_x64_kodierer_t* kod, SPF_ir_typ_e typ)
{
    if (typ == SPF_IR_TYP_D32)
    {
        spf_x64_cvtsd2ss(kod, SPF_X64_XMM0, SPF_X64_XMM0);
        spf_x64_cvtss2sd(kod, SPF_X64_XMM0, SPF_X64_XMM0);
    }
}

// Liefert false, wenn die Anweisung keine 128-Bit-Behandlung braucht
static w32
x64_128_anweisung(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_x64_ziel_e ziel = rb->mb->ziel;
    w32 prüfung = (rb->mb->modul->sicherheits_modus == SPF_SICHERHEIT_DEBUG ||
                   rb->mb->modul->sicherheits_modus == SPF_SICHERHEIT_RELEASE_SICHER);
    SPF_ir_typ_e typ = ia->typ;
    if (ia->op >= SPF_IR_OP_GLEICH && ia->op <= SPF_IR_OP_GRÖSSER_GLEICH)
    {
        typ = x64_wert_typ(rb->routine, ia->op1);
    }
    if (ia->op == SPF_IR_OP_WANDELN && spf_ir_typ_ist_128((SPF_ir_typ_e)ia->ganz_wert) && !spf_ir_typ_ist_128(typ))
    {
        SPF_ir_typ_e von = (SPF_ir_typ_e)ia->ganz_wert;
        if (spf_ir_typ_ist_dezimal(typ))
        {
            g32 d = x64_128_operand(rb, ia->op1, 0);
            spf_x64_lea_rm(kod, x64_abi_int_arg_reg(ziel, 0), SPF_X64_RBP, d);
            spf_x64_mov_ri64(kod, x64_abi_int_arg_reg(ziel, 1), von == SPF_IR_TYP_G128 ? 1 : 0);
            x64_rt_aufruf_0(kod, "sss_rt_128_nach_d64");
            x64_d32_runden(kod, typ);
            x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
            return true;
        }
        if (typ == SPF_IR_TYP_BOOL)
        {
            x64_128_laden(rb, ia->op1, SPF_X64_RAX, SPF_X64_RDX);
            spf_x64_or_rr(kod, SPF_X64_RAX, SPF_X64_RDX);
            spf_x64_setcc_r8(kod, SPF_X64_BED_NE, SPF_X64_RAX);
            spf_x64_movzx_r64_r8(kod, SPF_X64_RAX, SPF_X64_RAX);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            return true;
        }
        return false; // schmaleres Ganzzahlziel: der allgemeine Weg liest die untere Hälfte
    }
    if (!spf_ir_typ_ist_128(typ))
    {
        return false;
    }
    w32 vorzeichen = typ == SPF_IR_TYP_G128;

    switch (ia->op)
    {
        case SPF_IR_OP_KONST_GANZ:
            spf_x64_mov_ri64(kod, SPF_X64_RAX, ia->ganz_wert);
            spf_x64_mov_ri64(kod, SPF_X64_RDX, ia->ganz_hoch);
            x64_128_speichern(rb, ia->ziel, SPF_X64_RAX, SPF_X64_RDX);
            return true;

        case SPF_IR_OP_KOPIE:
            x64_128_laden(rb, ia->op1, SPF_X64_RAX, SPF_X64_RDX);
            x64_128_speichern(rb, ia->ziel, SPF_X64_RAX, SPF_X64_RDX);
            return true;

        case SPF_IR_OP_PARAMETER:
        {
            g32 pos = x64_param_position(rb->routine, (g32)ia->ganz_wert);
            spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, -(rb->param_basis + pos * 8));
            spf_x64_mov_rm64(kod, SPF_X64_RDX, SPF_X64_RBP, -(rb->param_basis + (pos + 1) * 8));
            x64_128_speichern(rb, ia->ziel, SPF_X64_RAX, SPF_X64_RDX);
            return true;
        }

        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_ADD_UMBRUCH:
        case SPF_IR_OP_SUB_UMBRUCH:
        {
            x64_128_laden(rb, ia->op1, SPF_X64_RAX, SPF_X64_RDX);
            x64_128_laden(rb, ia->op2, SPF_X64_RCX, SPF_X64_R10);
            if (ia->op == SPF_IR_OP_ADD || ia->op == SPF_IR_OP_ADD_UMBRUCH)
            {
                spf_x64_add_rr_breite(kod, 64, SPF_X64_RAX, SPF_X64_RCX);
                spf_x64_adc_rr(kod, SPF_X64_RDX, SPF_X64_R10);
            }
            else
            {
                spf_x64_sub_rr_breite(kod, 64, SPF_X64_RAX, SPF_X64_RCX);
                spf_x64_sbb_rr(kod, SPF_X64_RDX, SPF_X64_R10);
            }
            if (prüfung && (ia->op == SPF_IR_OP_ADD || ia->op == SPF_IR_OP_SUB))
            {
                spf_x64_jcc_marke(kod, vorzeichen ? SPF_X64_BED_O : SPF_X64_BED_B, x64_falle(rb, ia, 1));
            }
            x64_128_speichern(rb, ia->ziel, SPF_X64_RAX, SPF_X64_RDX);
            return true;
        }

        case SPF_IR_OP_NEG:
            x64_128_laden(rb, ia->op1, SPF_X64_RCX, SPF_X64_R10);
            spf_x64_xor_r32_r32(kod, SPF_X64_RAX, SPF_X64_RAX);
            spf_x64_xor_r32_r32(kod, SPF_X64_RDX, SPF_X64_RDX);
            spf_x64_sub_rr_breite(kod, 64, SPF_X64_RAX, SPF_X64_RCX);
            spf_x64_sbb_rr(kod, SPF_X64_RDX, SPF_X64_R10);
            x64_128_speichern(rb, ia->ziel, SPF_X64_RAX, SPF_X64_RDX);
            return true;

        case SPF_IR_OP_BIT_NICHT:
            x64_128_laden(rb, ia->op1, SPF_X64_RAX, SPF_X64_RDX);
            spf_x64_not_r64(kod, SPF_X64_RAX);
            spf_x64_not_r64(kod, SPF_X64_RDX);
            x64_128_speichern(rb, ia->ziel, SPF_X64_RAX, SPF_X64_RDX);
            return true;

        case SPF_IR_OP_BIT_UND:
        case SPF_IR_OP_BIT_ODER:
        case SPF_IR_OP_BIT_XOR:
        {
            x64_128_laden(rb, ia->op1, SPF_X64_RAX, SPF_X64_RDX);
            x64_128_laden(rb, ia->op2, SPF_X64_RCX, SPF_X64_R10);
            if (ia->op == SPF_IR_OP_BIT_UND)
            {
                spf_x64_and_rr(kod, SPF_X64_RAX, SPF_X64_RCX);
                spf_x64_and_rr(kod, SPF_X64_RDX, SPF_X64_R10);
            }
            else if (ia->op == SPF_IR_OP_BIT_ODER)
            {
                spf_x64_or_rr(kod, SPF_X64_RAX, SPF_X64_RCX);
                spf_x64_or_rr(kod, SPF_X64_RDX, SPF_X64_R10);
            }
            else
            {
                spf_x64_xor_rr(kod, SPF_X64_RAX, SPF_X64_RCX);
                spf_x64_xor_rr(kod, SPF_X64_RDX, SPF_X64_R10);
            }
            x64_128_speichern(rb, ia->ziel, SPF_X64_RAX, SPF_X64_RDX);
            return true;
        }

        case SPF_IR_OP_GLEICH:
        case SPF_IR_OP_UNGLEICH:
        case SPF_IR_OP_KLEINER:
        case SPF_IR_OP_KLEINER_GLEICH:
        case SPF_IR_OP_GRÖSSER:
        case SPF_IR_OP_GRÖSSER_GLEICH:
        {
            // a > b ist b < a, a <= b ist b >= a
            w32 tauschen = ia->op == SPF_IR_OP_GRÖSSER || ia->op == SPF_IR_OP_KLEINER_GLEICH;
            x64_128_laden(rb, tauschen ? ia->op2 : ia->op1, SPF_X64_RAX, SPF_X64_RDX);
            x64_128_laden(rb, tauschen ? ia->op1 : ia->op2, SPF_X64_RCX, SPF_X64_R10);
            SPF_x64_bed_e bed;
            if (ia->op == SPF_IR_OP_GLEICH || ia->op == SPF_IR_OP_UNGLEICH)
            {
                spf_x64_xor_rr(kod, SPF_X64_RAX, SPF_X64_RCX);
                spf_x64_xor_rr(kod, SPF_X64_RDX, SPF_X64_R10);
                spf_x64_or_rr(kod, SPF_X64_RAX, SPF_X64_RDX);
                bed = ia->op == SPF_IR_OP_GLEICH ? SPF_X64_BED_E : SPF_X64_BED_NE;
            }
            else
            {
                spf_x64_cmp_rr(kod, SPF_X64_RAX, SPF_X64_RCX);
                spf_x64_sbb_rr(kod, SPF_X64_RDX, SPF_X64_R10);
                w32 kleiner = ia->op == SPF_IR_OP_KLEINER || ia->op == SPF_IR_OP_GRÖSSER;
                bed = kleiner ? (vorzeichen ? SPF_X64_BED_L : SPF_X64_BED_B)
                              : (vorzeichen ? SPF_X64_BED_GE : SPF_X64_BED_AE);
            }
            spf_x64_setcc_r8(kod, bed, SPF_X64_RAX);
            spf_x64_movzx_r64_r8(kod, SPF_X64_RAX, SPF_X64_RAX);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            return true;
        }

        case SPF_IR_OP_MUL:
        case SPF_IR_OP_MUL_UMBRUCH:
        case SPF_IR_OP_DIV:
        case SPF_IR_OP_MOD:
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
        {
            g64 art = ia->op == SPF_IR_OP_DIV ? SSS_128_DIV
                : ia->op == SPF_IR_OP_MOD ? SSS_128_MOD
                : ia->op == SPF_IR_OP_SCHIEBEN_LINKS ? SSS_128_SCHIEBEN_LINKS
                : ia->op == SPF_IR_OP_SCHIEBEN_RECHTS ? SSS_128_SCHIEBEN_RECHTS
                : SSS_128_MUL;
            if (vorzeichen) art |= 256;
            if (prüfung && ia->op == SPF_IR_OP_MUL) art |= 512;
            // Beide Operanden sind 128 Bit; nur die Schiebeweite darf schmaler sein
            g32 d1 = x64_128_operand(rb, ia->op1, 0);
            g32 d2 = x64_128_operand(rb, ia->op2, 1);
            g32 dz = x64_128_ergebnis_disp(rb, ia->ziel);
            spf_x64_mov_ri64(kod, x64_abi_int_arg_reg(ziel, 0), art);
            spf_x64_lea_rm(kod, x64_abi_int_arg_reg(ziel, 1), SPF_X64_RBP, dz);
            spf_x64_lea_rm(kod, x64_abi_int_arg_reg(ziel, 2), SPF_X64_RBP, d1);
            spf_x64_lea_rm(kod, x64_abi_int_arg_reg(ziel, 3), SPF_X64_RBP, d2);
            if (ia->panik_routine > 0)
            {
                x64_rt_aufruf_0(kod, "sss_rt_128_versuchen");
                spf_x64_test_rr(kod, SPF_X64_RAX, SPF_X64_RAX);
                spf_x64_jcc_marke(kod, SPF_X64_BED_NE, x64_falle(rb, ia, 0));
            }
            else
            {
                x64_rt_aufruf_0(kod, "sss_rt_128_rechnen");
            }
            x64_128_ergebnis_übernehmen(rb, ia->ziel);
            return true;
        }

        case SPF_IR_OP_WANDELN:
        {
            SPF_ir_typ_e von = (SPF_ir_typ_e)ia->ganz_wert;
            if (spf_ir_typ_ist_dezimal(von))
            {
                x64_wert_laden_xmm(rb, ia->op1, SPF_X64_XMM0);
                spf_x64_movq_rx(kod, SPF_X64_RAX, SPF_X64_XMM0);
                g32 dz = x64_128_ergebnis_disp(rb, ia->ziel);
                spf_x64_mov_rr(kod, x64_abi_int_arg_reg(ziel, 0), SPF_X64_RAX);
                spf_x64_lea_rm(kod, x64_abi_int_arg_reg(ziel, 1), SPF_X64_RBP, dz);
                spf_x64_mov_ri64(kod, x64_abi_int_arg_reg(ziel, 2), vorzeichen ? 1 : 0);
                x64_rt_aufruf_0(kod, "sss_rt_128_von_d64");
                x64_128_ergebnis_übernehmen(rb, ia->ziel);
                return true;
            }
            if (spf_ir_typ_ist_128(von))
            {
                x64_128_laden(rb, ia->op1, SPF_X64_RAX, SPF_X64_RDX);
            }
            else
            {
                // schmalere Werte stehen bereits vorzeichen- bzw. nullerweitert in 64 Bit
                x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                spf_x64_xor_r32_r32(kod, SPF_X64_RDX, SPF_X64_RDX);
                if (!spf_ir_typ_ist_vorzeichenlos(von) && von != SPF_IR_TYP_BOOL)
                {
                    spf_x64_mov_rr(kod, SPF_X64_RDX, SPF_X64_RAX);
                    spf_x64_mov_ri64(kod, SPF_X64_RCX, 63);
                    spf_x64_sar_r64_cl(kod, SPF_X64_RDX);
                }
            }
            x64_128_speichern(rb, ia->ziel, SPF_X64_RAX, SPF_X64_RDX);
            return true;
        }

        case SPF_IR_OP_LADEN:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RCX);
            spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RCX, 0);
            spf_x64_mov_rm64(kod, SPF_X64_RDX, SPF_X64_RCX, 8);
            x64_128_speichern(rb, ia->ziel, SPF_X64_RAX, SPF_X64_RDX);
            return true;

        case SPF_IR_OP_SPEICHERN:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_R11);
            x64_128_laden(rb, ia->op2, SPF_X64_RAX, SPF_X64_RDX);
            spf_x64_mov_mr64(kod, SPF_X64_R11, 0, SPF_X64_RAX);
            spf_x64_mov_mr64(kod, SPF_X64_R11, 8, SPF_X64_RDX);
            return true;

        case SPF_IR_OP_ERGEBNIS:
            if (ia->ganz_wert == 0)
            {
                spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, -rb->letztes_erg0_versatz);
                spf_x64_mov_rm64(kod, SPF_X64_RDX, SPF_X64_RBP, -rb->letztes_erg0_versatz + 8);
                x64_128_speichern(rb, ia->ziel, SPF_X64_RAX, SPF_X64_RDX);
            }
            else
            {
                g32 dz = x64_128_ergebnis_disp(rb, ia->ziel);
                x64_rt_aufruf_1_imm(kod, ziel, "sss_rt_ergebnis_laden", ia->ganz_wert);
                spf_x64_mov_mr64(kod, SPF_X64_RBP, dz, SPF_X64_RAX);
                x64_rt_aufruf_1_imm(kod, ziel, "sss_rt_ergebnis_laden", ia->ganz_wert + 16);
                spf_x64_mov_mr64(kod, SPF_X64_RBP, dz + 8, SPF_X64_RAX);
                x64_128_ergebnis_übernehmen(rb, ia->ziel);
            }
            return true;

        case SPF_IR_OP_AUSGABE:
        {
            if (ia->ganz_wert != SYN_AUSGABE_WERT && ia->ganz_wert != SYN_AUSGABE_TEIL)
            {
                return false;
            }
            g32 d = x64_128_operand(rb, ia->op1, 0);
            spf_x64_lea_rm(kod, x64_abi_int_arg_reg(ziel, 0), SPF_X64_RBP, d);
            spf_x64_mov_ri64(kod, x64_abi_int_arg_reg(ziel, 1), vorzeichen ? 1 : 0);
            x64_rt_aufruf_0(kod, ia->ganz_wert == SYN_AUSGABE_TEIL ? "sss_rt_ausgabe_teil_128" : "sss_rt_ausgabe_128");
            return true;
        }

        default:
            return false;
    }
}
/* }}} */

static void
x64_parallel_kopien_ausgeben(
    SPF_x64_routine_bau_t* rb,
    g32 ziel_block_id,
    g32 arg_start,
    g32 arg_anzahl)
{
    if (arg_anzahl <= 0)
    {
        return;
    }
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_ir_block_t* ziel_b = bis_sf_element(&rb->routine->blöcke, (n64)ziel_block_id);

    // Phase 1: alle Quellen in temporäre Rahmen-Slots sichern (100% zyklenfrei!)
    for (g32 k = 0; k < arg_anzahl; ++k)
    {
        g32 quelle = bis_sf_wert(&rb->routine->aufruf_argumente, (n64)(arg_start + k));
        SPF_ir_typ_e qt = x64_wert_typ(rb->routine, quelle);
        g32 tmp_disp = -(rb->par_basis + k * 16 + 8);
        if (spf_ir_typ_ist_128(qt))
        {
            x64_128_laden(rb, quelle, SPF_X64_RAX, SPF_X64_RDX);
            spf_x64_mov_mr64(kod, SPF_X64_RBP, tmp_disp, SPF_X64_RAX);
            spf_x64_mov_mr64(kod, SPF_X64_RBP, tmp_disp + 8, SPF_X64_RDX);
        }
        else if (spf_ir_typ_ist_dezimal(qt))
        {
            x64_wert_laden_xmm(rb, quelle, SPF_X64_XMM0);
            spf_x64_movsd_mx(kod, SPF_X64_RBP, tmp_disp, SPF_X64_XMM0);
        }
        else
        {
            x64_wert_laden_gpr(rb, quelle, SPF_X64_RAX);
            spf_x64_mov_mr64(kod, SPF_X64_RBP, tmp_disp, SPF_X64_RAX);
        }
    }

    // Phase 2: aus temporären Slots in die Ziel-Blockparameter schreiben
    for (g32 k = 0; k < arg_anzahl; ++k)
    {
        g32 param_id = bis_sf_wert(&ziel_b->parameter, (n64)k);
        SPF_ir_typ_e pt = x64_wert_typ(rb->routine, param_id);
        g32 tmp_disp = -(rb->par_basis + k * 16 + 8);
        if (spf_ir_typ_ist_128(pt))
        {
            spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, tmp_disp);
            spf_x64_mov_rm64(kod, SPF_X64_RDX, SPF_X64_RBP, tmp_disp + 8);
            x64_128_speichern(rb, param_id, SPF_X64_RAX, SPF_X64_RDX);
        }
        else if (spf_ir_typ_ist_dezimal(pt))
        {
            spf_x64_movsd_xm(kod, SPF_X64_XMM0, SPF_X64_RBP, tmp_disp);
            x64_wert_speichern_xmm(rb, param_id, SPF_X64_XMM0);
        }
        else
        {
            spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, tmp_disp);
            x64_wert_speichern_gpr(rb, param_id, SPF_X64_RAX);
        }
    }
}

static void
x64_fremd_arg_anpassen(SPF_x64_kodierer_t* kod, const SPF_ir_routine_t* fremd, SPF_ir_typ_e typ, SPF_x64_xmm_e reg)
{
    if (fremd != NULL && typ == SPF_IR_TYP_D32)
    {
        spf_x64_cvtsd2ss(kod, reg, reg);
    }
}

static void
x64_aufruf_ausgeben(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_x64_ziel_e ziel = rb->mb->ziel;
    SPF_ir_routine_t* r = rb->routine;

    // C-Routinen erwarten D32 als float, SSS rechnet in den Registern mit double
    SPF_ir_routine_t* fremd = NULL;
    if (ia->op == SPF_IR_OP_AUFRUF)
    {
        SPF_ir_routine_t* zr = bis_sf_element(&rb->mb->modul->routinen, (n64)ia->ganz_wert);
        fremd = zr->ist_fremd ? zr : NULL;
    }
    w32 c_variadisch = fremd != NULL && fremd->ist_c_variadisch;
    g32 sysv_gleit_regs = 0; // SysV: Zahl der benutzten XMM-Register für `AL`

    // Schablone in Registern als Ergebnis: Das letzte Argument ist der Puffer, es geht nicht an C
    g32 c_args = ia->arg_anzahl;
    g32 puffer_wert = -1;
    if (fremd != NULL && fremd->fremd_rückgabe_anzahl > 0 && c_args > 0)
    {
        c_args -= 1;
        puffer_wert = bis_sf_wert(&r->aufruf_argumente, (n64)(ia->arg_start + c_args));
    }

    g32 anzahl = 0;
    g32* teil_wert = (g32*)rb->mb->speicher->Anfordern(rb->mb->speicher, (g64)(ia->arg_anzahl * 2 + 1) * (g64)sizeof(g32));
    g32* teil_nr = (g32*)rb->mb->speicher->Anfordern(rb->mb->speicher, (g64)(ia->arg_anzahl * 2 + 1) * (g64)sizeof(g32));
    for (g32 k = 0; k < c_args; ++k)
    {
        g32 aid = bis_sf_wert(&r->aufruf_argumente, (n64)(ia->arg_start + k));
        g32 teile = spf_ir_typ_ist_128(x64_wert_typ(r, aid)) ? 2 : 1;
        for (g32 t = 0; t < teile; ++t)
        {
            teil_wert[anzahl] = aid;
            teil_nr[anzahl] = t;
            anzahl += 1;
        }
    }

    // 1. Stapelargumente zuerst ablegen (nutzt nur Scratch RAX / XMM0)
    if (ziel == SPF_X64_ZIEL_WIN64)
    {
        for (g32 k = 4; k < anzahl; ++k)
        {
            g32 aid = teil_wert[k];
            SPF_ir_typ_e at = x64_wert_typ(r, aid);
            g32 sp_off = 32 + (k - 4) * 8;
            if (spf_ir_typ_ist_dezimal(at))
            {
                x64_wert_laden_xmm(rb, aid, SPF_X64_XMM0);
                x64_fremd_arg_anpassen(kod, fremd, at, SPF_X64_XMM0);
                spf_x64_movsd_mx(kod, SPF_X64_RSP, sp_off, SPF_X64_XMM0);
            }
            else
            {
                x64_teil_laden(rb, aid, teil_nr[k], SPF_X64_RAX);
                spf_x64_mov_mr64(kod, SPF_X64_RSP, sp_off, SPF_X64_RAX);
            }
        }
        // Registerargumente 0..3 (positional nach Win64-ABI)
        for (g32 k = 0; k < anzahl && k < 4; ++k)
        {
            g32 aid = teil_wert[k];
            SPF_ir_typ_e at = x64_wert_typ(r, aid);
            if (spf_ir_typ_ist_dezimal(at))
            {
                x64_wert_laden_xmm(rb, aid, (SPF_x64_xmm_e)k);
                x64_fremd_arg_anpassen(kod, fremd, at, (SPF_x64_xmm_e)k);
                if (c_variadisch)
                {
                    // Win64: variable Argumente liest der Aufgerufene aus den Int-Registern; Fließkomma steht in beiden
                    spf_x64_movq_rx(kod, x64_abi_int_arg_reg(ziel, k), (SPF_x64_xmm_e)k);
                }
            }
            else
            {
                x64_teil_laden(rb, aid, teil_nr[k], x64_abi_int_arg_reg(ziel, k));
            }
        }
    }
    else
    {
        // SysV AMD64 ABI: getrennte Zähler für 6 Int-Regs und 8 XMM-Regs
        g32 int_idx = 0;
        g32 flt_idx = 0;
        g32 stack_idx = 0;
        for (g32 k = 0; k < anzahl; ++k)
        {
            g32 aid = teil_wert[k];
            SPF_ir_typ_e at = x64_wert_typ(r, aid);
            w32 zwang = fremd != NULL && (n64)k < bis_sf_anzahl(&fremd->parameter_stapel) &&
                        bis_sf_wert(&fremd->parameter_stapel, (n64)k) != 0;
            if (spf_ir_typ_ist_dezimal(at))
            {
                if (zwang || flt_idx >= 8)
                {
                    x64_wert_laden_xmm(rb, aid, SPF_X64_XMM0);
                    x64_fremd_arg_anpassen(kod, fremd, at, SPF_X64_XMM0);
                    spf_x64_movsd_mx(kod, SPF_X64_RSP, stack_idx * 8, SPF_X64_XMM0);
                    stack_idx += 1;
                }
                if (!zwang)
                {
                    flt_idx += 1;
                }
            }
            else
            {
                if (zwang || int_idx >= 6)
                {
                    x64_teil_laden(rb, aid, teil_nr[k], SPF_X64_RAX);
                    spf_x64_mov_mr64(kod, SPF_X64_RSP, stack_idx * 8, SPF_X64_RAX);
                    stack_idx += 1;
                }
                if (!zwang)
                {
                    int_idx += 1;
                }
            }
        }
        sysv_gleit_regs = flt_idx < 8 ? flt_idx : 8;
        int_idx = 0;
        flt_idx = 0;
        for (g32 k = 0; k < anzahl; ++k)
        {
            g32 aid = teil_wert[k];
            SPF_ir_typ_e at = x64_wert_typ(r, aid);
            if (fremd != NULL && (n64)k < bis_sf_anzahl(&fremd->parameter_stapel) &&
                bis_sf_wert(&fremd->parameter_stapel, (n64)k) != 0)
            {
                continue; // liegt schon auf dem Stapel
            }
            if (spf_ir_typ_ist_dezimal(at))
            {
                if (flt_idx < 8)
                {
                    x64_wert_laden_xmm(rb, aid, (SPF_x64_xmm_e)flt_idx);
                    x64_fremd_arg_anpassen(kod, fremd, at, (SPF_x64_xmm_e)flt_idx);
                }
                flt_idx += 1;
            }
            else
            {
                if (int_idx < 6)
                {
                    x64_teil_laden(rb, aid, teil_nr[k], x64_abi_int_arg_reg(ziel, int_idx));
                }
                int_idx += 1;
            }
        }
    }

    // SysV: Bei C-variadischen Aufrufen enthält AL die Zahl der benutzten Vektorregister (RAX ist hier kein Argument)
    if (c_variadisch && ziel != SPF_X64_ZIEL_WIN64)
    {
        spf_x64_mov_ri64(kod, SPF_X64_RAX, sysv_gleit_regs);
    }

    // 2. Direkter oder indirekter Aufruf; `fremd (…)` ruft die Adresse aus op1
    if (ia->op == SPF_IR_OP_AUFRUF_INDIREKT || (fremd != NULL && fremd->ist_c_zeiger))
    {
        x64_wert_laden_gpr(rb, ia->op1, SPF_X64_R11);
        spf_x64_call_r64(kod, SPF_X64_R11);
    }
    else
    {
        g32 rid = (g32)ia->ganz_wert;
        spf_x64_call_relok(kod, rb->mb->routine_symbole[rid]);
    }

    // Schablone in Registern: RAX/RDX und XMM0/XMM1 in den Puffer (das Argument lebt über den Aufruf hinweg,
    // weil der Senker es danach noch liest)
    if (puffer_wert >= 0)
    {
        x64_wert_laden_gpr(rb, puffer_wert, SPF_X64_R11);
        g32 ganz_n = 0;
        g32 gleit_n = 0;
        for (g32 i = 0; i < fremd->fremd_rückgabe_anzahl && i < 2; ++i)
        {
            if (fremd->fremd_rückgabe_klassen[i] == 2)
            {
                spf_x64_movsd_mx(kod, SPF_X64_R11, 8 * i, gleit_n == 0 ? SPF_X64_XMM0 : SPF_X64_XMM1);
                gleit_n += 1;
            }
            else
            {
                spf_x64_mov_mr64(kod, SPF_X64_R11, 8 * i, ganz_n == 0 ? SPF_X64_RAX : SPF_X64_RDX);
                ganz_n += 1;
            }
        }
    }

    // C füllt bei schmalen Rückgabetypen nur den unteren Teil des Registers
    if (fremd != NULL)
    {
        if (fremd->rückgabe_typ == SPF_IR_TYP_D32)
        {
            spf_x64_cvtss2sd(kod, SPF_X64_XMM0, SPF_X64_XMM0);
        }
        else if (spf_ir_typ_ist_ganzzahl(fremd->rückgabe_typ))
        {
            x64_ganzzahl_kanonisieren(kod, fremd->rückgabe_typ, SPF_X64_RAX);
        }
    }

    // 3. Rückgabewert übernehmen (und für ERGEBNIS(0) im Rahmen sichern)
    if (spf_ir_typ_ist_128(ia->typ))
    {
        if (rb->hat_ergebnis)
        {
            spf_x64_mov_mr64(kod, SPF_X64_RBP, -rb->letztes_erg0_versatz, SPF_X64_RAX);
            spf_x64_mov_mr64(kod, SPF_X64_RBP, -rb->letztes_erg0_versatz + 8, SPF_X64_RDX);
        }
        x64_128_speichern(rb, ia->ziel, SPF_X64_RAX, SPF_X64_RDX);
        return;
    }
    if (rb->hat_ergebnis)
    {
        if (spf_ir_typ_ist_dezimal(ia->typ))
        {
            spf_x64_movsd_mx(kod, SPF_X64_RBP, -rb->letztes_erg0_versatz, SPF_X64_XMM0);
        }
        else
        {
            spf_x64_mov_mr64(kod, SPF_X64_RBP, -rb->letztes_erg0_versatz, SPF_X64_RAX);
        }
    }
    if (ia->ziel != SPF_IR_WERT_UNGÜLTIG)
    {
        if (spf_ir_typ_ist_dezimal(ia->typ))
        {
            x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
        }
        else
        {
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
        }
    }
}

static void
x64_wandeln_ausgeben(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_ir_typ_e von = (SPF_ir_typ_e)ia->ganz_wert;
    SPF_ir_typ_e nach = ia->typ;

    if (spf_ir_typ_ist_dezimal(nach))
    {
        if (spf_ir_typ_ist_dezimal(von))
        {
            x64_wert_laden_xmm(rb, ia->op1, SPF_X64_XMM0);
            x64_d32_runden(kod, nach);
        }
        else if (von == SPF_IR_TYP_N64)
        {
            // Exakte vorzeichenlose uint64 -> double Konvertierung
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            g32 m_hoch = spf_x64_kod_marke_neu(kod);
            g32 m_ende = spf_x64_kod_marke_neu(kod);
            spf_x64_test_rr(kod, SPF_X64_RAX, SPF_X64_RAX);
            spf_x64_jcc_marke(kod, SPF_X64_BED_S, m_hoch);
            spf_x64_cvtsi2sd_xr(kod, SPF_X64_XMM0, SPF_X64_RAX);
            spf_x64_jmp_marke(kod, m_ende);
            spf_x64_kod_marke_setzen(kod, m_hoch);
            spf_x64_mov_rr(kod, SPF_X64_RCX, SPF_X64_RAX);
            spf_x64_shr_r64_imm8(kod, SPF_X64_RAX, 1);
            spf_x64_and_ri32(kod, SPF_X64_RCX, 1);
            spf_x64_or_rr(kod, SPF_X64_RAX, SPF_X64_RCX);
            spf_x64_cvtsi2sd_xr(kod, SPF_X64_XMM0, SPF_X64_RAX);
            spf_x64_addsd(kod, SPF_X64_XMM0, SPF_X64_XMM0);
            spf_x64_kod_marke_setzen(kod, m_ende);
            x64_d32_runden(kod, nach);
        }
        else
        {
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            spf_x64_cvtsi2sd_xr(kod, SPF_X64_XMM0, SPF_X64_RAX);
            x64_d32_runden(kod, nach);
        }
        x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
        return;
    }

    if (nach == SPF_IR_TYP_BOOL)
    {
        if (spf_ir_typ_ist_dezimal(von))
        {
            x64_wert_laden_xmm(rb, ia->op1, SPF_X64_XMM0);
            spf_x64_xorpd(kod, SPF_X64_XMM1, SPF_X64_XMM1);
            spf_x64_ucomisd(kod, SPF_X64_XMM0, SPF_X64_XMM1);
            spf_x64_setcc_r8(kod, SPF_X64_BED_NE, SPF_X64_RAX);
            spf_x64_setcc_r8(kod, SPF_X64_BED_P, SPF_X64_RDX);
            spf_x64_or_rr(kod, SPF_X64_RAX, SPF_X64_RDX);
            spf_x64_movzx_r64_r8(kod, SPF_X64_RAX, SPF_X64_RAX);
        }
        else
        {
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            spf_x64_test_rr(kod, SPF_X64_RAX, SPF_X64_RAX);
            spf_x64_setcc_r8(kod, SPF_X64_BED_NE, SPF_X64_RAX);
            spf_x64_movzx_r64_r8(kod, SPF_X64_RAX, SPF_X64_RAX);
        }
        x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
        return;
    }

    // Ziel ist Ganzzahl / Zeiger
    if (spf_ir_typ_ist_dezimal(von))
    {
        x64_wert_laden_xmm(rb, ia->op1, SPF_X64_XMM0);
        spf_x64_cvttsd2si_rx(kod, SPF_X64_RAX, SPF_X64_XMM0);
    }
    else
    {
        x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
    }
    x64_ganzzahl_kanonisieren(kod, nach, SPF_X64_RAX);
    x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
}

static void
x64_anweisung_ausgeben(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_x64_ziel_e ziel = rb->mb->ziel;
    w32 überlauf_prüfung = (rb->mb->modul->sicherheits_modus == SPF_SICHERHEIT_DEBUG ||
                            rb->mb->modul->sicherheits_modus == SPF_SICHERHEIT_RELEASE_SICHER);

    if (x64_128_anweisung(rb, ia))
    {
        return;
    }

    switch (ia->op)
    {
        case SPF_IR_OP_KONST_GANZ:
            spf_x64_mov_ri64(kod, SPF_X64_RAX, ia->ganz_wert);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_KONST_TEXT:
            spf_x64_lea_rip_relok(kod, SPF_X64_RAX, bis_text(".rdata$r"),
                (g64)rb->mb->texte_verbunde_relro_versatz + ia->ganz_wert * 16);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_TEXT_VERGLEICHEN:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_R11);
            x64_rt_aufruf_2_int(kod, ziel, "sss_rt_text_vergleich", SPF_X64_RAX, SPF_X64_R11);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_KONST_BOOL:
            spf_x64_mov_ri64(kod, SPF_X64_RAX, ia->ganz_wert != 0 ? 1 : 0);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_KONST_NICHTS:
            spf_x64_xor_r32_r32(kod, SPF_X64_RAX, SPF_X64_RAX);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_KONST_DEZIMAL:
        {
            d64 wert = ia->typ == SPF_IR_TYP_D32 ? (d64)(d32)ia->dezimal_wert : ia->dezimal_wert;
            n32 off = x64_rodata_d64_hinzufügen(rb->mb, wert);
            spf_x64_movsd_x_rip_relok(kod, SPF_X64_XMM0, bis_text(".rdata"), (g64)off);
            x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
        } break;

        case SPF_IR_OP_KOPIE:
            if (spf_ir_typ_ist_dezimal(ia->typ))
            {
                x64_wert_laden_xmm(rb, ia->op1, SPF_X64_XMM0);
                x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
            }
            else
            {
                x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            }
            break;

        case SPF_IR_OP_PARAMETER:
        {
            g32 p_idx = x64_param_position(rb->routine, (g32)ia->ganz_wert);
            g32 disp = -(rb->param_basis + p_idx * 8);
            if (spf_ir_typ_ist_dezimal(ia->typ))
            {
                spf_x64_movsd_xm(kod, SPF_X64_XMM0, SPF_X64_RBP, disp);
                x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
            }
            else
            {
                spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, disp);
                x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            }
        } break;

        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_ADD_UMBRUCH:
        case SPF_IR_OP_SUB_UMBRUCH:
        case SPF_IR_OP_MUL_UMBRUCH:
        {
            w32 ist_add = (ia->op == SPF_IR_OP_ADD || ia->op == SPF_IR_OP_ADD_UMBRUCH);
            w32 ist_sub = (ia->op == SPF_IR_OP_SUB || ia->op == SPF_IR_OP_SUB_UMBRUCH);
            w32 prüfen = überlauf_prüfung &&
                (ia->op == SPF_IR_OP_ADD || ia->op == SPF_IR_OP_SUB || ia->op == SPF_IR_OP_MUL);

            if (spf_ir_typ_ist_dezimal(ia->typ))
            {
                x64_wert_laden_xmm(rb, ia->op1, SPF_X64_XMM0);
                x64_wert_laden_xmm(rb, ia->op2, SPF_X64_XMM1);
                if (ist_add)      spf_x64_addsd(kod, SPF_X64_XMM0, SPF_X64_XMM1);
                else if (ist_sub) spf_x64_subsd(kod, SPF_X64_XMM0, SPF_X64_XMM1);
                else              spf_x64_mulsd(kod, SPF_X64_XMM0, SPF_X64_XMM1);
                x64_d32_runden(kod, ia->typ);
                x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
            }
            else
            {
                g32 breite = x64_typ_breite_bits(ia->typ);
                w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(ia->typ);
                x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RCX);
                if (ist_add)
                {
                    spf_x64_add_rr_breite(kod, breite, SPF_X64_RAX, SPF_X64_RCX);
                }
                else if (ist_sub)
                {
                    spf_x64_sub_rr_breite(kod, breite, SPF_X64_RAX, SPF_X64_RCX);
                }
                else
                {
                    if (vorzeichenlos)
                    {
                        spf_x64_mul_rax_breite(kod, breite, SPF_X64_RCX);
                    }
                    else if (breite == 8)
                    {
                        spf_x64_imul_r8_rax(kod, SPF_X64_RCX);
                    }
                    else
                    {
                        spf_x64_imul_rr_breite(kod, breite, SPF_X64_RAX, SPF_X64_RCX);
                    }
                }
                if (prüfen && spf_ir_typ_ist_ganzzahl(ia->typ))
                {
                    spf_x64_jcc_marke(kod, vorzeichenlos ? SPF_X64_BED_B : SPF_X64_BED_O, x64_falle(rb, ia, 1));
                }
                x64_ganzzahl_kanonisieren(kod, ia->typ, SPF_X64_RAX);
                x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            }
        } break;

        case SPF_IR_OP_DIV:
        case SPF_IR_OP_MOD:
        {
            if (ia->op == SPF_IR_OP_DIV && spf_ir_typ_ist_dezimal(ia->typ))
            {
                x64_wert_laden_xmm(rb, ia->op1, SPF_X64_XMM0);
                x64_wert_laden_xmm(rb, ia->op2, SPF_X64_XMM1);
                // Prüfung auf 0.0 (ohne NaN fälschlich als 0 zu werten)
                spf_x64_xor_r32_r32(kod, SPF_X64_RAX, SPF_X64_RAX);
                spf_x64_movq_rx(kod, SPF_X64_RDX, SPF_X64_XMM1);
                // 0.0 und -0.0 haben Bits (rdx << 1) == 0!
                spf_x64_add_rr_breite(kod, 64, SPF_X64_RDX, SPF_X64_RDX);
                spf_x64_jcc_marke(kod, SPF_X64_BED_E, x64_falle(rb, ia, 2));
                spf_x64_divsd(kod, SPF_X64_XMM0, SPF_X64_XMM1);
                x64_d32_runden(kod, ia->typ);
                x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
            }
            else
            {
                x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RCX);
                spf_x64_test_rr(kod, SPF_X64_RCX, SPF_X64_RCX);
                if (ia->op == SPF_IR_OP_DIV)
                {
                    spf_x64_jcc_marke(kod, SPF_X64_BED_E, x64_falle(rb, ia, 2));
                }
                else
                {
                    spf_x64_jcc_marke(kod, SPF_X64_BED_E, x64_falle(rb, ia, 3));
                }

                if (spf_ir_typ_ist_vorzeichenlos(ia->typ))
                {
                    spf_x64_xor_r32_r32(kod, SPF_X64_RDX, SPF_X64_RDX);
                    spf_x64_div_r64(kod, SPF_X64_RCX);
                }
                else
                {
                    spf_x64_cqo(kod);
                    spf_x64_idiv_r64(kod, SPF_X64_RCX);
                }
                SPF_x64_reg_e erg_reg = (ia->op == SPF_IR_OP_DIV) ? SPF_X64_RAX : SPF_X64_RDX;
                x64_ganzzahl_kanonisieren(kod, ia->typ, erg_reg);
                x64_wert_speichern_gpr(rb, ia->ziel, erg_reg);
            }
        } break;

        case SPF_IR_OP_NEG:
            if (spf_ir_typ_ist_dezimal(ia->typ))
            {
                x64_wert_laden_xmm(rb, ia->op1, SPF_X64_XMM0);
                spf_x64_mov_ri64(kod, SPF_X64_RAX, (g64)0x8000000000000000ULL);
                spf_x64_movq_xr(kod, SPF_X64_XMM1, SPF_X64_RAX);
                spf_x64_xorpd(kod, SPF_X64_XMM0, SPF_X64_XMM1);
                x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
            }
            else
            {
                x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                spf_x64_neg_r64(kod, SPF_X64_RAX);
                x64_ganzzahl_kanonisieren(kod, ia->typ, SPF_X64_RAX);
                x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            }
            break;

        case SPF_IR_OP_GLEICH:
        case SPF_IR_OP_UNGLEICH:
        case SPF_IR_OP_KLEINER:
        case SPF_IR_OP_KLEINER_GLEICH:
        case SPF_IR_OP_GRÖSSER:
        case SPF_IR_OP_GRÖSSER_GLEICH:
        {
            SPF_ir_typ_e op_typ = x64_wert_typ(rb->routine, ia->op1);
            if (spf_ir_typ_ist_dezimal(op_typ))
            {
                x64_wert_laden_xmm(rb, ia->op1, SPF_X64_XMM0);
                x64_wert_laden_xmm(rb, ia->op2, SPF_X64_XMM1);
                if (ia->op == SPF_IR_OP_GLEICH)
                {
                    spf_x64_ucomisd(kod, SPF_X64_XMM0, SPF_X64_XMM1);
                    spf_x64_setcc_r8(kod, SPF_X64_BED_E, SPF_X64_RAX);
                    spf_x64_setcc_r8(kod, SPF_X64_BED_NP, SPF_X64_RDX);
                    spf_x64_and_rr(kod, SPF_X64_RAX, SPF_X64_RDX);
                }
                else if (ia->op == SPF_IR_OP_UNGLEICH)
                {
                    spf_x64_ucomisd(kod, SPF_X64_XMM0, SPF_X64_XMM1);
                    spf_x64_setcc_r8(kod, SPF_X64_BED_NE, SPF_X64_RAX);
                    spf_x64_setcc_r8(kod, SPF_X64_BED_P, SPF_X64_RDX);
                    spf_x64_or_rr(kod, SPF_X64_RAX, SPF_X64_RDX);
                }
                else if (ia->op == SPF_IR_OP_KLEINER)
                {
                    spf_x64_ucomisd(kod, SPF_X64_XMM1, SPF_X64_XMM0);
                    spf_x64_setcc_r8(kod, SPF_X64_BED_A, SPF_X64_RAX);
                }
                else if (ia->op == SPF_IR_OP_KLEINER_GLEICH)
                {
                    spf_x64_ucomisd(kod, SPF_X64_XMM1, SPF_X64_XMM0);
                    spf_x64_setcc_r8(kod, SPF_X64_BED_AE, SPF_X64_RAX);
                }
                else if (ia->op == SPF_IR_OP_GRÖSSER)
                {
                    spf_x64_ucomisd(kod, SPF_X64_XMM0, SPF_X64_XMM1);
                    spf_x64_setcc_r8(kod, SPF_X64_BED_A, SPF_X64_RAX);
                }
                else
                {
                    spf_x64_ucomisd(kod, SPF_X64_XMM0, SPF_X64_XMM1);
                    spf_x64_setcc_r8(kod, SPF_X64_BED_AE, SPF_X64_RAX);
                }
                spf_x64_movzx_r64_r8(kod, SPF_X64_RAX, SPF_X64_RAX);
                x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            }
            else
            {
                w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(op_typ) || op_typ == SPF_IR_TYP_ZEIGER;
                x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RCX);
                spf_x64_cmp_rr(kod, SPF_X64_RAX, SPF_X64_RCX);
                SPF_x64_bed_e bed = SPF_X64_BED_E;
                switch (ia->op)
                {
                    case SPF_IR_OP_GLEICH:         bed = SPF_X64_BED_E; break;
                    case SPF_IR_OP_UNGLEICH:       bed = SPF_X64_BED_NE; break;
                    case SPF_IR_OP_KLEINER:        bed = vorzeichenlos ? SPF_X64_BED_B  : SPF_X64_BED_L; break;
                    case SPF_IR_OP_KLEINER_GLEICH: bed = vorzeichenlos ? SPF_X64_BED_BE : SPF_X64_BED_LE; break;
                    case SPF_IR_OP_GRÖSSER:        bed = vorzeichenlos ? SPF_X64_BED_A  : SPF_X64_BED_G; break;
                    case SPF_IR_OP_GRÖSSER_GLEICH: bed = vorzeichenlos ? SPF_X64_BED_AE : SPF_X64_BED_GE; break;
                    default: break;
                }
                spf_x64_setcc_r8(kod, bed, SPF_X64_RAX);
                spf_x64_movzx_r64_r8(kod, SPF_X64_RAX, SPF_X64_RAX);
                x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            }
        } break;

        case SPF_IR_OP_NICHT:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            spf_x64_test_rr(kod, SPF_X64_RAX, SPF_X64_RAX);
            spf_x64_setcc_r8(kod, SPF_X64_BED_E, SPF_X64_RAX);
            spf_x64_movzx_r64_r8(kod, SPF_X64_RAX, SPF_X64_RAX);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_BIT_NICHT:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            spf_x64_not_r64(kod, SPF_X64_RAX);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_BIT_UND:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RCX);
            spf_x64_and_rr(kod, SPF_X64_RAX, SPF_X64_RCX);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_BIT_ODER:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RCX);
            spf_x64_or_rr(kod, SPF_X64_RAX, SPF_X64_RCX);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_BIT_XOR:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RCX);
            spf_x64_xor_rr(kod, SPF_X64_RAX, SPF_X64_RCX);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_SCHIEBEN_LINKS:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RCX);
            spf_x64_and_ri32(kod, SPF_X64_RCX, 63);
            spf_x64_shl_r64_cl(kod, SPF_X64_RAX);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_SCHIEBEN_RECHTS:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RCX);
            spf_x64_and_ri32(kod, SPF_X64_RCX, 63);
            if (spf_ir_typ_ist_vorzeichenlos(ia->typ))
                spf_x64_shr_r64_cl(kod, SPF_X64_RAX);
            else
                spf_x64_sar_r64_cl(kod, SPF_X64_RAX);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_WANDELN:
            x64_wandeln_ausgeben(rb, ia);
            break;

        case SPF_IR_OP_ALLOKA:
        {
            g64 größe = ia->ganz_wert > 0 ? ia->ganz_wert : 8;
            x64_rt_aufruf_1_imm(kod, ziel, "sss_rt_alloka", größe);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
        } break;

        case SPF_IR_OP_GLOBAL_ADRESSE:
        {
            n32 off = rb->mb->global_versätze[(n64)ia->ganz_wert];
            spf_x64_lea_rip_relok(kod, SPF_X64_RAX, bis_text(".bss"), (g64)off);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
        } break;

        case SPF_IR_OP_ROUTINE_ADRESSE:
            spf_x64_lea_rip_relok(kod, SPF_X64_RAX, rb->mb->routine_symbole[(n64)ia->ganz_wert], 0);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_RÜCKRUF_ADRESSE:
            spf_x64_lea_rip_relok(kod, SPF_X64_RAX, x64_rückruf_symbol(rb->mb, (g32)ia->ganz_wert), 0);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_UMGEBUNG_MERKEN:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            x64_rt_aufruf_1_int(kod, ziel, "sss_rt_umgebung_merken", SPF_X64_RAX);
            break;

        case SPF_IR_OP_VTABLE_ADRESSE:
        {
            n32 off = rb->mb->vtable_versätze[(n64)ia->ganz_wert];
            spf_x64_lea_rip_relok(kod, SPF_X64_RAX, bis_text(".rdata$r"), (g64)off);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
        } break;

        case SPF_IR_OP_ADRESSE_VERSATZ:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            if (ia->ganz_wert >= -2147483648LL && ia->ganz_wert <= 2147483647LL)
            {
                spf_x64_add_ri32(kod, SPF_X64_RAX, (g32)ia->ganz_wert);
            }
            else
            {
                spf_x64_mov_ri64(kod, SPF_X64_RCX, ia->ganz_wert);
                spf_x64_add_rr_breite(kod, 64, SPF_X64_RAX, SPF_X64_RCX);
            }
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_ADRESSE_INDEX:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RCX);
            spf_x64_mov_ri64(kod, SPF_X64_RDX, ia->ganz_wert);
            spf_x64_imul_rr_breite(kod, 64, SPF_X64_RCX, SPF_X64_RDX);
            spf_x64_add_rr_breite(kod, 64, SPF_X64_RAX, SPF_X64_RCX);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_LADEN:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RCX);
            switch (ia->typ)
            {
                case SPF_IR_TYP_BOOL:
                    spf_x64_movzx_rm8(kod, SPF_X64_RAX, SPF_X64_RCX, 0);
                    spf_x64_test_rr(kod, SPF_X64_RAX, SPF_X64_RAX);
                    spf_x64_setcc_r8(kod, SPF_X64_BED_NE, SPF_X64_RAX);
                    spf_x64_movzx_r64_r8(kod, SPF_X64_RAX, SPF_X64_RAX);
                    x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
                    break;
                case SPF_IR_TYP_G8:
                    spf_x64_movsx_rm8(kod, SPF_X64_RAX, SPF_X64_RCX, 0);
                    x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
                    break;
                case SPF_IR_TYP_N8:
                    spf_x64_movzx_rm8(kod, SPF_X64_RAX, SPF_X64_RCX, 0);
                    x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
                    break;
                case SPF_IR_TYP_G16:
                    spf_x64_movsx_rm16(kod, SPF_X64_RAX, SPF_X64_RCX, 0);
                    x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
                    break;
                case SPF_IR_TYP_N16:
                    spf_x64_movzx_rm16(kod, SPF_X64_RAX, SPF_X64_RCX, 0);
                    x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
                    break;
                case SPF_IR_TYP_G32:
                    spf_x64_movsxd_rm32(kod, SPF_X64_RAX, SPF_X64_RCX, 0);
                    x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
                    break;
                case SPF_IR_TYP_N32:
                    spf_x64_mov_rm32_zext(kod, SPF_X64_RAX, SPF_X64_RCX, 0);
                    x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
                    break;
                case SPF_IR_TYP_D32:
                    spf_x64_movss_xm(kod, SPF_X64_XMM0, SPF_X64_RCX, 0);
                    spf_x64_cvtss2sd(kod, SPF_X64_XMM0, SPF_X64_XMM0);
                    x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
                    break;
                case SPF_IR_TYP_D64:
                    spf_x64_movsd_xm(kod, SPF_X64_XMM0, SPF_X64_RCX, 0);
                    x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
                    break;
                default:
                    spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RCX, 0);
                    x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
                    break;
            }
            break;

        case SPF_IR_OP_SPEICHERN:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RDX);
            switch (ia->typ)
            {
                case SPF_IR_TYP_BOOL:
                    x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
                    spf_x64_test_rr(kod, SPF_X64_RAX, SPF_X64_RAX);
                    spf_x64_setcc_r8(kod, SPF_X64_BED_NE, SPF_X64_RAX);
                    spf_x64_mov_mr8(kod, SPF_X64_RDX, 0, SPF_X64_RAX);
                    break;
                case SPF_IR_TYP_G8:
                case SPF_IR_TYP_N8:
                    x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
                    spf_x64_mov_mr8(kod, SPF_X64_RDX, 0, SPF_X64_RAX);
                    break;
                case SPF_IR_TYP_G16:
                case SPF_IR_TYP_N16:
                    x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
                    spf_x64_mov_mr16(kod, SPF_X64_RDX, 0, SPF_X64_RAX);
                    break;
                case SPF_IR_TYP_G32:
                case SPF_IR_TYP_N32:
                    x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
                    spf_x64_mov_mr32(kod, SPF_X64_RDX, 0, SPF_X64_RAX);
                    break;
                case SPF_IR_TYP_D32:
                    x64_wert_laden_xmm(rb, ia->op2, SPF_X64_XMM0);
                    spf_x64_cvtsd2ss(kod, SPF_X64_XMM0, SPF_X64_XMM0);
                    spf_x64_movss_mx(kod, SPF_X64_RDX, 0, SPF_X64_XMM0);
                    break;
                case SPF_IR_TYP_D64:
                    x64_wert_laden_xmm(rb, ia->op2, SPF_X64_XMM0);
                    spf_x64_movsd_mx(kod, SPF_X64_RDX, 0, SPF_X64_XMM0);
                    break;
                default:
                    x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
                    spf_x64_mov_mr64(kod, SPF_X64_RDX, 0, SPF_X64_RAX);
                    break;
            }
            break;

        // Ein gewöhnliches Laden ist auf x86-64 bereits sequentiell konsistent, weil jedes
        // atomare Schreiben über eine gesperrte Anweisung (XCHG, XADD, CMPXCHG) läuft
        case SPF_IR_OP_ATOMAR_LADEN:
        case SPF_IR_OP_ATOMAR_SPEICHERN:
        case SPF_IR_OP_ATOMAR_ADDIEREN:
        case SPF_IR_OP_ATOMAR_TAUSCHEN:
        case SPF_IR_OP_ATOMAR_TAUSCHEN_WENN:
        {
            w32 breit = spf_ir_typ_byte_größe(ia->typ) == 8;
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RCX);
            switch (ia->op)
            {
                case SPF_IR_OP_ATOMAR_LADEN:
                    if (breit) spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RCX, 0);
                    else spf_x64_mov_rm32_zext(kod, SPF_X64_RAX, SPF_X64_RCX, 0);
                    break;
                case SPF_IR_OP_ATOMAR_ADDIEREN:
                    x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
                    spf_x64_lock_xadd_mr(kod, breit, SPF_X64_RCX, SPF_X64_RAX);
                    break;
                case SPF_IR_OP_ATOMAR_TAUSCHEN_WENN:
                    x64_wert_laden_gpr(rb, bis_sf_wert(&rb->routine->aufruf_argumente, (n64)ia->arg_start), SPF_X64_RDX);
                    x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
                    spf_x64_lock_cmpxchg_mr(kod, breit, SPF_X64_RCX, SPF_X64_RDX);
                    break;
                default:
                    x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
                    spf_x64_xchg_mr(kod, breit, SPF_X64_RCX, SPF_X64_RAX);
                    break;
            }
            if (ia->op != SPF_IR_OP_ATOMAR_SPEICHERN)
            {
                // schmale Werte stehen vorzeichen- bzw. nullerweitert in 64 Bit
                if (ia->typ == SPF_IR_TYP_G32) spf_x64_movsxd_r64_r32(kod, SPF_X64_RAX, SPF_X64_RAX);
                else if (!breit) spf_x64_mov_r32_r32(kod, SPF_X64_RAX, SPF_X64_RAX);
                x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            }
        } break;

        case SPF_IR_OP_FADEN_STARTEN:
            // über den Stapel, damit kein Argumentregister einen noch gebrauchten Wert überschreibt
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, bis_sf_wert(&rb->routine->aufruf_argumente, (n64)ia->arg_start), SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            spf_x64_pop(kod, x64_abi_int_arg_reg(ziel, 2));
            spf_x64_pop(kod, x64_abi_int_arg_reg(ziel, 1));
            spf_x64_pop(kod, x64_abi_int_arg_reg(ziel, 0));
            spf_x64_mov_rr(kod, x64_abi_int_arg_reg(ziel, 3), SPF_X64_UMGEBUNG);
            spf_x64_call_relok(kod, bis_text("sss_rt_faden_starten"));
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_FADEN_WARTEN:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            x64_rt_aufruf_1_int(kod, ziel, "sss_rt_faden_warten", SPF_X64_RAX);
            break;

        case SPF_IR_OP_FADEN_LOSLÖSEN:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            x64_rt_aufruf_1_int(kod, ziel, "sss_rt_faden_loslösen", SPF_X64_RAX);
            break;

        case SPF_IR_OP_PROTOKOLL_ZEILE:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_R11);
            x64_rt_aufruf_2_int(kod, ziel, "sss_rt_protokoll_zeile", SPF_X64_RAX, SPF_X64_R11);
            break;

        case SPF_IR_OP_LECK_MELDEN:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_R11);
            x64_rt_aufruf_2_int(kod, ziel, "sss_rt_leck_melden", SPF_X64_RAX, SPF_X64_R11);
            break;

        case SPF_IR_OP_NULLEN:
            if (ia->ganz_wert > 0)
            {
                x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                x64_rt_aufruf_3_int(kod, ziel, "sss_rt_nullen", SPF_X64_RAX, SPF_X64_RAX, ia->ganz_wert);
            }
            break;

        case SPF_IR_OP_KOPIEREN:
            if (ia->ganz_wert > 0)
            {
                x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                x64_wert_laden_gpr(rb, ia->op2, SPF_X64_R11);
                x64_rt_aufruf_3_int(kod, ziel, "sss_rt_kopieren", SPF_X64_RAX, SPF_X64_R11, ia->ganz_wert);
            }
            break;

        case SPF_IR_OP_SPEICHER_KOPIEREN:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, bis_sf_wert(&rb->routine->aufruf_argumente, (n64)ia->arg_start), SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            spf_x64_pop(kod, x64_abi_int_arg_reg(ziel, 2));
            spf_x64_pop(kod, x64_abi_int_arg_reg(ziel, 1));
            spf_x64_pop(kod, x64_abi_int_arg_reg(ziel, 0));
            spf_x64_call_relok(kod, bis_text("sss_rt_kopieren"));
            break;

        case SPF_IR_OP_SPEICHER_SETZEN:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, bis_sf_wert(&rb->routine->aufruf_argumente, (n64)ia->arg_start), SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            spf_x64_pop(kod, x64_abi_int_arg_reg(ziel, 2));
            spf_x64_pop(kod, x64_abi_int_arg_reg(ziel, 1));
            spf_x64_pop(kod, x64_abi_int_arg_reg(ziel, 0));
            spf_x64_call_relok(kod, bis_text("sss_rt_speicher_setzen"));
            break;

        case SPF_IR_OP_PROGRAMM_ARGUMENTE:
            // Ein natives Programm fragt das Betriebssystem selbst
            spf_x64_xor_r32_r32(kod, SPF_X64_RAX, SPF_X64_RAX);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_MATHE:
        {
            // Reihenfolge wie SPF_mathe_e; alle nehmen und liefern double
            static const char* const symbole[SPF_MATHE_ANZAHL] = {
                "sss_rt_mathe_wurzel",
                "sss_rt_mathe_sin",
                "sss_rt_mathe_kos",
                "sss_rt_mathe_tan",
                "sss_rt_mathe_asin",
                "sss_rt_mathe_akos",
                "sss_rt_mathe_atan",
                "sss_rt_mathe_exp",
                "sss_rt_mathe_log",
                "sss_rt_mathe_log2",
                "sss_rt_mathe_log10",
                "sss_rt_mathe_boden",
                "sss_rt_mathe_decke",
                "sss_rt_mathe_runde",
                "sss_rt_mathe_abs",
                "sss_rt_mathe_atan2",
                "sss_rt_mathe_potenz",
            };
            x64_wert_laden_xmm(rb, ia->op1, SPF_X64_XMM0);
            if (ia->op2 != SPF_IR_WERT_UNGÜLTIG)
            {
                x64_wert_laden_xmm(rb, ia->op2, SPF_X64_XMM1);
            }
            x64_rt_aufruf_0(kod, symbole[ia->ganz_wert]);
            x64_d32_runden(kod, ia->typ);
            x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
            break;
        }

        case SPF_IR_OP_SPEICHER_VERGLEICHEN:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, bis_sf_wert(&rb->routine->aufruf_argumente, (n64)ia->arg_start), SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            spf_x64_pop(kod, x64_abi_int_arg_reg(ziel, 2));
            spf_x64_pop(kod, x64_abi_int_arg_reg(ziel, 1));
            spf_x64_pop(kod, x64_abi_int_arg_reg(ziel, 0));
            spf_x64_call_relok(kod, bis_text("sss_rt_speicher_vergleichen"));
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_AUFRUF:
        case SPF_IR_OP_AUFRUF_INDIREKT:
            x64_aufruf_ausgeben(rb, ia);
            break;

        case SPF_IR_OP_ERGEBNIS:
            if (ia->ganz_wert == 0)
            {
                if (spf_ir_typ_ist_dezimal(ia->typ))
                {
                    spf_x64_movsd_xm(kod, SPF_X64_XMM0, SPF_X64_RBP, -rb->letztes_erg0_versatz);
                    x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
                }
                else
                {
                    spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, -rb->letztes_erg0_versatz);
                    x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
                }
            }
            else
            {
                x64_rt_aufruf_1_imm(kod, ziel, "sss_rt_ergebnis_laden", ia->ganz_wert);
                if (spf_ir_typ_ist_dezimal(ia->typ))
                {
                    spf_x64_movq_xr(kod, SPF_X64_XMM0, SPF_X64_RAX);
                    x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
                }
                else
                {
                    x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
                }
            }
            break;

        case SPF_IR_OP_AUSGABE:
            if (ia->ganz_wert == SYN_AUSGABE_ANFANG)
            {
                x64_rt_aufruf_0(kod, "sss_rt_ausgabe_anfang");
            }
            else if (ia->ganz_wert == SYN_AUSGABE_ENDE)
            {
                x64_rt_aufruf_0(kod, "sss_rt_ausgabe_ende");
            }
            else if (ia->ganz_wert == SYN_AUSGABE_ROH_TEXT)
            {
                x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                x64_rt_aufruf_1_int(kod, ziel, "sss_rt_ausgabe_roh_text", SPF_X64_RAX);
            }
            else if (ia->ganz_wert == SYN_AUSGABE_ROH || ia->ganz_wert == SYN_AUSGABE_DEZIMAL_BYTES)
            {
                x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                x64_rt_aufruf_1_int(kod, ziel,
                    ia->ganz_wert == SYN_AUSGABE_ROH ? "sss_rt_roh_ausgabe" : "sss_rt_dezimal_bytes", SPF_X64_RAX);
            }
            else
            {
                w32 teil = (ia->ganz_wert == SYN_AUSGABE_TEIL);
                if (ia->typ == SPF_IR_TYP_TEXT)
                {
                    x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                    x64_rt_aufruf_1_int(kod, ziel, teil ? "sss_rt_ausgabe_teil_text" : "sss_rt_ausgabe_text", SPF_X64_RAX);
                }
                else if (ia->typ == SPF_IR_TYP_BOOL)
                {
                    x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                    x64_rt_aufruf_1_int(kod, ziel, teil ? "sss_rt_ausgabe_teil_bool" : "sss_rt_ausgabe_bool", SPF_X64_RAX);
                }
                else if (spf_ir_typ_ist_dezimal(ia->typ))
                {
                    x64_wert_laden_xmm(rb, ia->op1, SPF_X64_XMM0);
                    const char* sym = ia->typ == SPF_IR_TYP_D32
                        ? (teil ? "sss_rt_ausgabe_teil_d32" : "sss_rt_ausgabe_d32")
                        : (teil ? "sss_rt_ausgabe_teil_d64" : "sss_rt_ausgabe_dezimal");
                    spf_x64_call_relok(kod, bis_text((char*)sym));
                }
                else if (spf_ir_typ_ist_vorzeichenlos(ia->typ))
                {
                    x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                    x64_rt_aufruf_1_int(kod, ziel, teil ? "sss_rt_ausgabe_teil_nat" : "sss_rt_ausgabe_nat", SPF_X64_RAX);
                }
                else
                {
                    x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                    x64_rt_aufruf_1_int(kod, ziel, teil ? "sss_rt_ausgabe_teil_ganz" : "sss_rt_ausgabe_ganz", SPF_X64_RAX);
                }
            }
            break;

        case SPF_IR_OP_UMGEBUNG_LADEN:
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_UMGEBUNG);
            break;

        case SPF_IR_OP_UMGEBUNG_SETZEN:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_UMGEBUNG);
            break;

        case SPF_IR_OP_PANIK:
            if (ia->ganz_hoch != 0)
            {
                x64_rt_aufruf_0(kod, "sss_rt_panik_ende"); // umgebung/panik_steuerung hat gemeldet
                break;
            }
            if (ia->op1 != SPF_IR_WERT_UNGÜLTIG)
            {
                x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                x64_rt_aufruf_1_int(kod, ziel, "sss_rt_panik_text", SPF_X64_RAX);
            }
            else
            {
                x64_rt_aufruf_1_imm(kod, ziel, "sss_rt_panik", ia->ganz_wert);
            }
            break;

        // Nur in unerreichbaren Routinen: erreichbare weist spf/bau.c vorher ab
        case SPF_IR_OP_WERKBANK:
            x64_rt_aufruf_1_imm(kod, ziel, "sss_rt_panik", 0);
            break;

        case SPF_IR_OP_SPRUNG:
            x64_parallel_kopien_ausgeben(rb, ia->block_dann, ia->arg_start, ia->arg_anzahl);
            spf_x64_jmp_marke(kod, rb->block_marken[ia->block_dann]);
            break;

        case SPF_IR_OP_VERZWEIGUNG:
        {
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            spf_x64_test_rr(kod, SPF_X64_RAX, SPF_X64_RAX);
            if (ia->arg_anzahl == 0 && ia->sonst_arg_anzahl == 0)
            {
                spf_x64_jcc_marke(kod, SPF_X64_BED_NE, rb->block_marken[ia->block_dann]);
                spf_x64_jmp_marke(kod, rb->block_marken[ia->block_sonst]);
            }
            else
            {
                g32 m_sonst = spf_x64_kod_marke_neu(kod);
                spf_x64_jcc_marke(kod, SPF_X64_BED_E, m_sonst);
                x64_parallel_kopien_ausgeben(rb, ia->block_dann, ia->arg_start, ia->arg_anzahl);
                spf_x64_jmp_marke(kod, rb->block_marken[ia->block_dann]);
                spf_x64_kod_marke_setzen(kod, m_sonst);
                x64_parallel_kopien_ausgeben(rb, ia->block_sonst, ia->sonst_arg_start, ia->sonst_arg_anzahl);
                spf_x64_jmp_marke(kod, rb->block_marken[ia->block_sonst]);
            }
        } break;

        case SPF_IR_OP_RÜCKGABE:
        {
            if (ia->arg_anzahl > 0)
            {
                // Alle Mehrfach-Rückgabewerte in sss_rt_ergebnisse[k] sichern
                for (g32 k = 0; k < ia->arg_anzahl && k < 16; ++k)
                {
                    g32 aid = bis_sf_wert(&rb->routine->aufruf_argumente, (n64)(ia->arg_start + k));
                    x64_wert_laden_gpr(rb, aid, SPF_X64_R11);
                    spf_x64_mov_ri64(kod, SPF_X64_RAX, (g64)k);
                    x64_rt_aufruf_2_int(kod, ziel, "sss_rt_ergebnis_setzen", SPF_X64_RAX, SPF_X64_R11);
                    if (spf_ir_typ_ist_128(x64_wert_typ(rb->routine, aid)))
                    {
                        x64_teil_laden(rb, aid, 1, SPF_X64_R11);
                        spf_x64_mov_ri64(kod, SPF_X64_RAX, (g64)k + 16);
                        x64_rt_aufruf_2_int(kod, ziel, "sss_rt_ergebnis_setzen", SPF_X64_RAX, SPF_X64_R11);
                    }
                }
                g32 erg0 = bis_sf_wert(&rb->routine->aufruf_argumente, (n64)ia->arg_start);
                if (spf_ir_typ_ist_128(rb->routine->rückgabe_typ))
                {
                    x64_128_laden(rb, erg0, SPF_X64_RAX, SPF_X64_RDX);
                }
                else if (spf_ir_typ_ist_dezimal(rb->routine->rückgabe_typ))
                {
                    x64_wert_laden_xmm(rb, erg0, SPF_X64_XMM0);
                }
                else
                {
                    x64_wert_laden_gpr(rb, erg0, SPF_X64_RAX);
                }
            }
            else if (ia->op1 != SPF_IR_WERT_UNGÜLTIG)
            {
                if (spf_ir_typ_ist_128(rb->routine->rückgabe_typ))
                {
                    x64_128_laden(rb, ia->op1, SPF_X64_RAX, SPF_X64_RDX);
                }
                else if (spf_ir_typ_ist_dezimal(rb->routine->rückgabe_typ))
                {
                    x64_wert_laden_xmm(rb, ia->op1, SPF_X64_XMM0);
                }
                else
                {
                    x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                }
            }
            else
            {
                spf_x64_xor_r32_r32(kod, SPF_X64_RAX, SPF_X64_RAX);
                spf_x64_xorpd(kod, SPF_X64_XMM0, SPF_X64_XMM0);
            }
            spf_x64_jmp_marke(kod, rb->epilog_marke);
        } break;

        default:
            break;
    }
}

static w32
x64_routine_übersetzen(SPF_x64_modul_bau_t* mb, SPF_ir_routine_t* routine)
{
    SPF_x64_kodierer_t* kod = mb->kod;
    spf_x64_kod_ausrichten(kod, 16, 0x90);
    n32 start_versatz = spf_x64_kod_position(kod);

    SPF_x64_symbol_t sym = {
        .name = mb->routine_symbole[routine->id],
        .sektion = SPF_X64_SEKT_TEXT,
        .versatz = start_versatz,
        .ist_global = false,
        .ist_funktion = true,
    };
    bis_sf_hinzufügen(mb->speicher, &mb->symbole, sym);

    SPF_x64_regalloc_t* ra = spf_x64_regalloc_erstellen(mb->speicher);
    spf_x64_regalloc_berechnen(mb->speicher, ra, routine, mb->ziel);
    mb->statistik.gpr_zugewiesen += (n32)ra->gpr_zugewiesen;
    mb->statistik.xmm_zugewiesen += (n32)ra->xmm_zugewiesen;
    mb->statistik.spill_anzahl   += (n32)ra->spill_anzahl;

    SPF_x64_routine_bau_t rb = {0};
    rb.mb = mb;
    rb.routine = routine;
    rb.ra = ra;
    bis_sf_init(&rb.panik_stellen);

    SPF_x64_insp_routine_t* insp = x64_insp_beginnen(mb, sym.name, routine);
    SPF_ir_ort_t ende_ort = routine->ort; // schließende Klammer, sonst die letzte Anweisung
    if (mb->insp.voll)
    {
        g64 größe = (g64)(ra->wert_anzahl + 1) * (g64)sizeof(g32);
        rb.merkplätze = (g32*)mb->speicher->Anfordern(mb->speicher, größe);
        memset(rb.merkplätze, 0, (size_t)größe);
        for (n64 i = 0; i < bis_sf_anzahl(&routine->variablen); ++i)
        {
            const SPF_ir_variable_t* v = bis_sf_element(&routine->variablen, i);
            if (v->adresse >= 0 && v->adresse < ra->wert_anzahl && rb.merkplätze[v->adresse] == 0)
            {
                rb.merkplätze[v->adresse] = ++rb.merkplatz_anzahl;
            }
            if (v->quelle == ende_ort.quelle && v->bis - 1 > ende_ort.versatz)
            {
                ende_ort.versatz = v->bis - 1;
            }
        }
    }

    // Routine scannen: max_call_args, max_par_args, ALLOKA, UMGEBUNG_SETZEN
    g32 max_call_args = 0;
    g32 max_par_args = 0;
    n64 block_anz = bis_sf_anzahl(&routine->blöcke);
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, bi);
        n64 a_anz = bis_sf_anzahl(&b->anweisungen);
        for (n64 ai = 0; ai < a_anz; ++ai)
        {
            SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
            if (ia->op == SPF_IR_OP_ALLOKA) rb.hat_alloka = true;
            if (ia->op == SPF_IR_OP_UMGEBUNG_SETZEN) rb.hat_umgebung_setzen = true;
            if (ia->op == SPF_IR_OP_ERGEBNIS) rb.hat_ergebnis = true;
            if (ia->ort.quelle == ende_ort.quelle && ia->ort.versatz > ende_ort.versatz)
            {
                ende_ort.versatz = ia->ort.versatz;
            }
            if ((ia->op == SPF_IR_OP_AUFRUF || ia->op == SPF_IR_OP_AUFRUF_INDIREKT) &&
                ia->arg_anzahl * 2 > max_call_args)
            {
                max_call_args = ia->arg_anzahl * 2; // 128-Bit-Argumente belegen zwei Plätze
            }
            if ((ia->op == SPF_IR_OP_SPRUNG || ia->op == SPF_IR_OP_VERZWEIGUNG) &&
                ia->arg_anzahl > max_par_args)
            {
                max_par_args = ia->arg_anzahl;
            }
            if (ia->op == SPF_IR_OP_VERZWEIGUNG && ia->sonst_arg_anzahl > max_par_args)
            {
                max_par_args = ia->sonst_arg_anzahl;
            }
        }
    }

    // Genutzte Callee-Saved-Register einsammeln
    static const SPF_x64_reg_e alle_cs_gprs[6] = {
        SPF_X64_RBX, SPF_X64_RSI, SPF_X64_RDI,
        SPF_X64_R12, SPF_X64_R13, SPF_X64_R14
    };
    for (g32 i = 0; i < 6; ++i)
    {
        if ((ra->genutzte_callee_gpr_maske & (1U << (n32)alle_cs_gprs[i])) != 0)
        {
            rb.gesicherte_gprs[rb.gesicherte_gpr_anzahl++] = alle_cs_gprs[i];
        }
    }
    for (g32 x = SPF_X64_XMM6; x <= SPF_X64_XMM15; ++x)
    {
        if ((ra->genutzte_callee_xmm_maske & (1U << (n32)x)) != 0)
        {
            rb.gesicherte_xmms[rb.gesicherte_xmm_anzahl++] = (SPF_x64_xmm_e)x;
        }
    }

    // Rahmenlayout unterhalb RBP berechnen
    g32 ir_param_anz = (g32)bis_sf_anzahl(&routine->parameter_typen);
    g32 param_anz = x64_param_position(routine, ir_param_anz);
    SPF_ir_typ_e* param_teile = (SPF_ir_typ_e*)mb->speicher->Anfordern(
        mb->speicher, (g64)(param_anz + 1) * (g64)sizeof(SPF_ir_typ_e));
    for (g32 p = 0, pos = 0; p < ir_param_anz; ++p)
    {
        SPF_ir_typ_e t = bis_sf_wert(&routine->parameter_typen, (n64)p);
        if (spf_ir_typ_ist_128(t))
        {
            param_teile[pos++] = SPF_IR_TYP_G64;
            param_teile[pos++] = SPF_IR_TYP_G64;
        }
        else
        {
            param_teile[pos++] = t;
        }
    }
    g32 cur = rb.gesicherte_gpr_anzahl * 8;

    rb.xmm_save_basis = cur + 8;
    cur += rb.gesicherte_xmm_anzahl * 8;

    rb.param_basis = cur + 8;
    cur += param_anz * 8;

    rb.spill_basis = cur + 8;
    cur += ra->spill_anzahl * 8;

    rb.par_basis = cur + 8;
    cur += max_par_args * 16;

    rb.marke_versatz = cur + 8;
    if (rb.hat_alloka) cur += 8;

    rb.umg_versatz = cur + 8;
    if (rb.hat_umgebung_setzen) cur += 8;

    rb.ret_versatz = cur + 8;
    if (rb.hat_alloka || rb.hat_umgebung_setzen) cur += 16;
    if (rb.hat_alloka || rb.hat_umgebung_setzen) rb.ret_versatz += 8; // unten: [ret], darüber: obere Hälfte

    rb.letztes_erg0_versatz = cur + 16;
    if (rb.hat_ergebnis) cur += 16;

    cur += 48; // drei 128-Bit-Zwischenspeicher
    rb.temp128_versatz = cur;

    rb.merk_basis = cur + 8;
    cur += rb.merkplatz_anzahl * 8;

    g32 ausgang_bytes = 0;
    if (mb->ziel == SPF_X64_ZIEL_WIN64)
    {
        g32 extra = max_call_args > 4 ? (max_call_args - 4) : 0;
        ausgang_bytes = 32 + extra * 8;
    }
    else
    {
        ausgang_bytes = max_call_args * 8;
    }

    g32 lokal_bytes = (cur - rb.gesicherte_gpr_anzahl * 8) + ausgang_bytes;
    g32 gesamt_unter_rbp = rb.gesicherte_gpr_anzahl * 8 + lokal_bytes;
    if ((gesamt_unter_rbp % 16) != 0)
    {
        lokal_bytes += 16 - (gesamt_unter_rbp % 16);
    }

    // Marken initialisieren
    spf_x64_kod_marken_zurücksetzen(kod);
    rb.block_marken = (g32*)mb->speicher->Anfordern(
        mb->speicher, (g64)(block_anz > 0 ? block_anz : 1) * (g64)sizeof(g32));
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        rb.block_marken[bi] = spf_x64_kod_marke_neu(kod);
    }
    rb.epilog_marke = spf_x64_kod_marke_neu(kod);
    rb.trap_überlauf_marke = spf_x64_kod_marke_neu(kod);
    rb.trap_div0_marke = spf_x64_kod_marke_neu(kod);
    rb.trap_mod0_marke = spf_x64_kod_marke_neu(kod);

    // === PROLOG ===
    x64_insp_zeile(mb, insp, routine->ort);
    spf_x64_push(kod, SPF_X64_RBP);
    spf_x64_mov_rr(kod, SPF_X64_RBP, SPF_X64_RSP);
    insp->rahmen_ab = spf_x64_kod_position(kod);
    for (g32 i = 0; i < rb.gesicherte_gpr_anzahl; ++i)
    {
        spf_x64_push(kod, rb.gesicherte_gprs[i]);
        x64_insp_gesichert(mb, insp, rb.gesicherte_gprs[i], (i + 1) * 8);
    }
    if (lokal_bytes > 0)
    {
        // Seiten-Probing bei Rahmen > 4096 Bytes (Win64-Stapelschutz)
        if (mb->ziel == SPF_X64_ZIEL_WIN64 && lokal_bytes >= 4096)
        {
            g32 rest = lokal_bytes;
            while (rest >= 4096)
            {
                spf_x64_sub_ri32(kod, SPF_X64_RSP, 4096);
                spf_x64_mov_mr64(kod, SPF_X64_RSP, 0, SPF_X64_RSP);
                rest -= 4096;
            }
            if (rest > 0)
            {
                spf_x64_sub_ri32(kod, SPF_X64_RSP, rest);
            }
        }
        else
        {
            spf_x64_sub_ri32(kod, SPF_X64_RSP, lokal_bytes);
        }
    }
    for (g32 i = 0; i < rb.gesicherte_xmm_anzahl; ++i)
    {
        spf_x64_movsd_mx(kod, SPF_X64_RBP, -(rb.xmm_save_basis + i * 8), rb.gesicherte_xmms[i]);
    }

    // Eingehende ABI-Parameter sofort in den Rahmen sichern (vor jedem Helper-Aufruf!)
    if (mb->ziel == SPF_X64_ZIEL_WIN64)
    {
        for (g32 p = 0; p < param_anz; ++p)
        {
            SPF_ir_typ_e pt = param_teile[p];
            g32 ziel_disp = -(rb.param_basis + p * 8);
            if (p < 4)
            {
                if (spf_ir_typ_ist_dezimal(pt))
                {
                    spf_x64_movsd_mx(kod, SPF_X64_RBP, ziel_disp, (SPF_x64_xmm_e)p);
                }
                else
                {
                    spf_x64_mov_mr64(kod, SPF_X64_RBP, ziel_disp, x64_abi_int_arg_reg(mb->ziel, p));
                }
            }
            else
            {
                g32 quell_disp = 48 + (p - 4) * 8;
                spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, quell_disp);
                spf_x64_mov_mr64(kod, SPF_X64_RBP, ziel_disp, SPF_X64_RAX);
            }
        }
    }
    else
    {
        g32 int_idx = 0;
        g32 flt_idx = 0;
        g32 stack_idx = 0;
        for (g32 p = 0; p < param_anz; ++p)
        {
            SPF_ir_typ_e pt = param_teile[p];
            g32 ziel_disp = -(rb.param_basis + p * 8);
            if (spf_ir_typ_ist_dezimal(pt))
            {
                if (flt_idx < 8)
                {
                    spf_x64_movsd_mx(kod, SPF_X64_RBP, ziel_disp, (SPF_x64_xmm_e)flt_idx);
                }
                else
                {
                    spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, 16 + stack_idx * 8);
                    spf_x64_mov_mr64(kod, SPF_X64_RBP, ziel_disp, SPF_X64_RAX);
                    stack_idx += 1;
                }
                flt_idx += 1;
            }
            else
            {
                if (int_idx < 6)
                {
                    spf_x64_mov_mr64(kod, SPF_X64_RBP, ziel_disp, x64_abi_int_arg_reg(mb->ziel, int_idx));
                }
                else
                {
                    spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, 16 + stack_idx * 8);
                    spf_x64_mov_mr64(kod, SPF_X64_RBP, ziel_disp, SPF_X64_RAX);
                    stack_idx += 1;
                }
                int_idx += 1;
            }
        }
    }

    // Falls nötig: Arena-Rahmenmarke & Umgebung sichern
    if (rb.hat_alloka)
    {
        x64_rt_aufruf_0(kod, "sss_rt_marke_laden");
        spf_x64_mov_mr64(kod, SPF_X64_RBP, -rb.marke_versatz, SPF_X64_RAX);
    }
    if (rb.hat_umgebung_setzen)
    {
        spf_x64_mov_mr64(kod, SPF_X64_RBP, -rb.umg_versatz, SPF_X64_UMGEBUNG);
    }
    if (rb.merkplatz_anzahl > 0)
    {
        spf_x64_xor_r32_r32(kod, SPF_X64_RAX, SPF_X64_RAX);
        for (g32 i = 0; i < rb.merkplatz_anzahl; ++i)
        {
            spf_x64_mov_mr64(kod, SPF_X64_RBP, -(rb.merk_basis + i * 8), SPF_X64_RAX);
        }
    }
    insp->prolog_ende = spf_x64_kod_position(kod);

    // === BASISBLÖCKE ===
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        spf_x64_kod_marke_setzen(kod, rb.block_marken[bi]);
        SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, bi);
        n64 a_anz = bis_sf_anzahl(&b->anweisungen);
        for (n64 ai = 0; ai < a_anz; ++ai)
        {
            SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
            const SPF_ir_anweisung_t* schluss = bis_sf_letztes(&b->anweisungen);
            if (mb->insp.voll && ia->op != SPF_IR_OP_ALLOKA && ia->op != SPF_IR_OP_PARAMETER &&
                ia->op != SPF_IR_OP_SPRUNG &&
                (schluss->op != SPF_IR_OP_RÜCKGABE || !x64_insp_zeile_wiederholt(mb, insp, ia->ort, schluss->ort)))
            {
                x64_insp_zeile(mb, insp, ia->ort);
            }
            x64_anweisung_ausgeben(&rb, ia);
            if (rb.merkplatz_anzahl > 0 && ia->ziel >= 0 && ia->ziel < ra->wert_anzahl && rb.merkplätze[ia->ziel] > 0)
            {
                x64_wert_laden_gpr(&rb, ia->ziel, SPF_X64_RAX);
                spf_x64_mov_mr64(
                    kod, SPF_X64_RBP, -(rb.merk_basis + (rb.merkplätze[ia->ziel] - 1) * 8), SPF_X64_RAX);
            }
        }
    }

    // === EPILOG ===
    x64_insp_zeile(mb, insp, ende_ort);
    spf_x64_kod_marke_setzen(kod, rb.epilog_marke);
    if (rb.hat_alloka || rb.hat_umgebung_setzen)
    {
        if (spf_ir_typ_ist_dezimal(routine->rückgabe_typ))
            spf_x64_movsd_mx(kod, SPF_X64_RBP, -rb.ret_versatz, SPF_X64_XMM0);
        else
            spf_x64_mov_mr64(kod, SPF_X64_RBP, -rb.ret_versatz, SPF_X64_RAX);
        if (spf_ir_typ_ist_128(routine->rückgabe_typ))
            spf_x64_mov_mr64(kod, SPF_X64_RBP, -rb.ret_versatz + 8, SPF_X64_RDX);

        if (rb.hat_umgebung_setzen)
        {
            spf_x64_mov_rm64(kod, SPF_X64_UMGEBUNG, SPF_X64_RBP, -rb.umg_versatz);
        }
        if (rb.hat_alloka)
        {
            spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, -rb.marke_versatz);
            x64_rt_aufruf_1_int(kod, mb->ziel, "sss_rt_marke_setzen", SPF_X64_RAX);
        }

        if (spf_ir_typ_ist_dezimal(routine->rückgabe_typ))
            spf_x64_movsd_xm(kod, SPF_X64_XMM0, SPF_X64_RBP, -rb.ret_versatz);
        else
            spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, -rb.ret_versatz);
        if (spf_ir_typ_ist_128(routine->rückgabe_typ))
            spf_x64_mov_rm64(kod, SPF_X64_RDX, SPF_X64_RBP, -rb.ret_versatz + 8);
    }

    for (g32 i = 0; i < rb.gesicherte_xmm_anzahl; ++i)
    {
        spf_x64_movsd_xm(kod, rb.gesicherte_xmms[i], SPF_X64_RBP, -(rb.xmm_save_basis + i * 8));
    }
    if (rb.gesicherte_gpr_anzahl > 0)
    {
        spf_x64_lea_rm(kod, SPF_X64_RSP, SPF_X64_RBP, -(rb.gesicherte_gpr_anzahl * 8));
        for (g32 i = rb.gesicherte_gpr_anzahl - 1; i >= 0; --i)
        {
            spf_x64_pop(kod, rb.gesicherte_gprs[i]);
        }
    }
    else
    {
        spf_x64_mov_rr(kod, SPF_X64_RSP, SPF_X64_RBP);
    }
    spf_x64_pop(kod, SPF_X64_RBP);
    insp->rahmen_bis = spf_x64_kod_position(kod);
    spf_x64_ret(kod);
    insp->ret_ende = spf_x64_kod_position(kod);

    // === LAUFZEIT-FALLEN (kalt am Routinenende) ===
    if (rb.braucht_trap_überlauf)
    {
        spf_x64_kod_marke_setzen(kod, rb.trap_überlauf_marke);
        x64_rt_aufruf_1_imm(kod, mb->ziel, "sss_rt_panik_grund", 1);
    }
    if (rb.braucht_trap_div0)
    {
        spf_x64_kod_marke_setzen(kod, rb.trap_div0_marke);
        x64_rt_aufruf_1_imm(kod, mb->ziel, "sss_rt_panik_grund", 2);
    }
    if (rb.braucht_trap_mod0)
    {
        spf_x64_kod_marke_setzen(kod, rb.trap_mod0_marke);
        x64_rt_aufruf_1_imm(kod, mb->ziel, "sss_rt_panik_grund", 3);
    }

    for (n64 i = 0; i < bis_sf_anzahl(&rb.panik_stellen); ++i)
    {
        const SPF_x64_panik_stelle_t* stelle = bis_sf_element(&rb.panik_stellen, i);
        spf_x64_kod_marke_setzen(kod, stelle->marke);
        x64_insp_zeile(mb, insp, stelle->ort);
        if (stelle->grund == 0)
        {
            spf_x64_mov_rr(kod, x64_abi_int_arg_reg(mb->ziel, 0), SPF_X64_RAX);
        }
        else
        {
            spf_x64_mov_ri64(kod, x64_abi_int_arg_reg(mb->ziel, 0), stelle->grund);
        }
        if (stelle->routine_id < 0)
        {
            spf_x64_call_relok(kod, bis_text("sss_rt_panik_grund"));
            continue;
        }
        spf_x64_call_relok(kod, mb->routine_symbole[stelle->routine_id]);
        x64_rt_aufruf_0(kod, "sss_rt_panik_ende"); // die Ortsroutine kehrt nie zurück
    }

    if (spf_x64_kod_position(kod) > insp->ret_ende)
    {
        // Nach dem letzten Aufruf zeigt die Rücksprungadresse hierher; sie muss noch zur Routine gehören
        spf_x64_ud2(kod);
    }

    insp->bis = spf_x64_kod_position(kod);
    x64_insp_variablen(&rb, insp);
    return spf_x64_kod_marken_auflösen(kod);
}

// Anfang jeder Schale für Aufrufe aus C: Rahmen über RBP, R15 des Aufrufers darunter
static SPF_x64_insp_routine_t*
x64_insp_schale_beginnen(SPF_x64_modul_bau_t* mb, BIS_text_t symbol, g32 rahmen)
{
    SPF_x64_kodierer_t* kod = mb->kod;
    SPF_x64_insp_routine_t* insp = x64_insp_beginnen(mb, symbol, NULL);
    spf_x64_push(kod, SPF_X64_RBP);
    spf_x64_mov_rr(kod, SPF_X64_RBP, SPF_X64_RSP);
    insp->rahmen_ab = spf_x64_kod_position(kod);
    spf_x64_push(kod, SPF_X64_UMGEBUNG);
    x64_insp_gesichert(mb, insp, SPF_X64_UMGEBUNG, 8);
    spf_x64_sub_ri32(kod, SPF_X64_RSP, rahmen);
    insp->prolog_ende = spf_x64_kod_position(kod);
    return insp;
}

static void
x64_insp_schale_enden(SPF_x64_modul_bau_t* mb, SPF_x64_insp_routine_t* insp)
{
    spf_x64_pop(mb->kod, SPF_X64_RBP);
    insp->rahmen_bis = spf_x64_kod_position(mb->kod);
    spf_x64_ret(mb->kod);
    insp->ret_ende = spf_x64_kod_position(mb->kod);
    insp->bis = insp->ret_ende;
}

static void
x64_einstieg_erzeugen(SPF_x64_modul_bau_t* mb, g32 haupt_id)
{
    SPF_x64_kodierer_t* kod = mb->kod;
    SPF_x64_ziel_e ziel = mb->ziel;

    spf_x64_kod_ausrichten(kod, 16, 0x90);
    n32 start_versatz = spf_x64_kod_position(kod);

    SPF_x64_symbol_t sym = {
        .name = bis_text("sss_einstieg"),
        .sektion = SPF_X64_SEKT_TEXT,
        .versatz = start_versatz,
        .ist_global = true,
        .ist_funktion = true,
    };
    bis_sf_hinzufügen(mb->speicher, &mb->symbole, sym);

    SPF_ir_routine_t* haupt_r = bis_sf_element(&mb->modul->routinen, (n64)haupt_id);
    g32 p_anz = (g32)bis_sf_anzahl(&haupt_r->parameter_typen);
    g32 rahmen = (ziel == SPF_X64_ZIEL_WIN64) ? (32 + (p_anz > 4 ? (p_anz - 4) * 8 : 0)) : (p_anz * 8);
    rahmen += p_anz * 8; // Ablage für erzeugte Dummy-Parameter
    rahmen += 8;         // gesichertes R15 des C-Aufrufers
    g32 umg_sicherung = -((p_anz + 1) * 8);
    if ((rahmen % 16) != 0) rahmen += 16 - (rahmen % 16);
    if (rahmen < 32 && ziel == SPF_X64_ZIEL_WIN64) rahmen = 32;

    SPF_x64_insp_routine_t* insp = x64_insp_beginnen(mb, sym.name, NULL);
    spf_x64_push(kod, SPF_X64_RBP);
    spf_x64_mov_rr(kod, SPF_X64_RBP, SPF_X64_RSP);
    insp->rahmen_ab = spf_x64_kod_position(kod);
    if (rahmen > 0)
    {
        spf_x64_sub_ri32(kod, SPF_X64_RSP, rahmen);
    }

    spf_x64_mov_mr64(kod, SPF_X64_RBP, umg_sicherung, SPF_X64_UMGEBUNG);
    x64_insp_gesichert(mb, insp, SPF_X64_UMGEBUNG, -umg_sicherung);
    insp->prolog_ende = spf_x64_kod_position(kod);

    // 1. sss_rt_init(umgebung_größe, sss_texte_daten, sss_texte_längen, sss_texte_anzahl)
    g64 umg_gr = mb->modul->umgebung_größe > 0 ? mb->modul->umgebung_größe : 64;
    SPF_x64_reg_e a0 = x64_abi_int_arg_reg(ziel, 0);
    SPF_x64_reg_e a1 = x64_abi_int_arg_reg(ziel, 1);
    SPF_x64_reg_e a2 = x64_abi_int_arg_reg(ziel, 2);
    SPF_x64_reg_e a3 = x64_abi_int_arg_reg(ziel, 3);

    spf_x64_mov_ri64(kod, a0, umg_gr);
    if (mb->texte_anzahl > 0)
    {
        spf_x64_lea_rip_relok(kod, a1, bis_text(".rdata$r"), (g64)mb->texte_daten_relro_versatz);
        spf_x64_lea_rip_relok(kod, a2, bis_text(".rdata"), (g64)mb->texte_längen_rodata_versatz);
    }
    else
    {
        spf_x64_xor_r32_r32(kod, a1, a1);
        spf_x64_xor_r32_r32(kod, a2, a2);
    }
    spf_x64_mov_ri64(kod, a3, (g64)mb->texte_anzahl);
    spf_x64_call_relok(kod, bis_text("sss_rt_init"));
    spf_x64_mov_ri64(kod, a0, umg_gr);
    spf_x64_call_relok(kod, bis_text("sss_rt_faden_vorbereiten"));
    x64_rt_aufruf_0(kod, "sss_rt_umgebung_laden");
    spf_x64_mov_rr(kod, SPF_X64_UMGEBUNG, SPF_X64_RAX);

    // 2. Globale Initialisierung (__init) vor der Startroutine aufrufen
    if (mb->modul->init_routine_id != SPF_IR_ROUTINE_UNGÜLTIG &&
        mb->modul->init_routine_id != haupt_id)
    {
        spf_x64_call_relok(kod, mb->routine_symbole[mb->modul->init_routine_id]);
    }
    x64_rt_aufruf_0(kod, "sss_rt_modul_bereit");

    // 3. Eintritts-Parameter vorbereiten (wie in VM: 64-Byte-Nullblock für ZEIGER, 0 für Skalare)
    for (g32 p = 0; p < p_anz; ++p)
    {
        SPF_ir_typ_e pt = bis_sf_wert(&haupt_r->parameter_typen, (n64)p);
        if (pt == SPF_IR_TYP_ZEIGER)
        {
            x64_rt_aufruf_1_imm(kod, ziel, "sss_rt_alloka", 64);
        }
        else
        {
            spf_x64_xor_r32_r32(kod, SPF_X64_RAX, SPF_X64_RAX);
        }
        spf_x64_mov_mr64(kod, SPF_X64_RBP, -((p + 1) * 8), SPF_X64_RAX);
    }

    if (ziel == SPF_X64_ZIEL_WIN64)
    {
        for (g32 p = 4; p < p_anz; ++p)
        {
            spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, -((p + 1) * 8));
            spf_x64_mov_mr64(kod, SPF_X64_RSP, 32 + (p - 4) * 8, SPF_X64_RAX);
        }
        for (g32 p = 0; p < p_anz && p < 4; ++p)
        {
            SPF_ir_typ_e pt = bis_sf_wert(&haupt_r->parameter_typen, (n64)p);
            if (spf_ir_typ_ist_dezimal(pt))
                spf_x64_movsd_xm(kod, (SPF_x64_xmm_e)p, SPF_X64_RBP, -((p + 1) * 8));
            else
                spf_x64_mov_rm64(kod, x64_abi_int_arg_reg(ziel, p), SPF_X64_RBP, -((p + 1) * 8));
        }
    }
    else
    {
        g32 ii = 0, fi = 0, si = 0;
        for (g32 p = 0; p < p_anz; ++p)
        {
            SPF_ir_typ_e pt = bis_sf_wert(&haupt_r->parameter_typen, (n64)p);
            if (spf_ir_typ_ist_dezimal(pt))
            {
                if (fi < 8) spf_x64_movsd_xm(kod, (SPF_x64_xmm_e)fi, SPF_X64_RBP, -((p + 1) * 8));
                else
                {
                    spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, -((p + 1) * 8));
                    spf_x64_mov_mr64(kod, SPF_X64_RSP, si * 8, SPF_X64_RAX);
                    si += 1;
                }
                fi += 1;
            }
            else
            {
                if (ii < 6) spf_x64_mov_rm64(kod, x64_abi_int_arg_reg(ziel, ii), SPF_X64_RBP, -((p + 1) * 8));
                else
                {
                    spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, -((p + 1) * 8));
                    spf_x64_mov_mr64(kod, SPF_X64_RSP, si * 8, SPF_X64_RAX);
                    si += 1;
                }
                ii += 1;
            }
        }
    }

    // 4. Hauptroutine aufrufen
    spf_x64_call_relok(kod, mb->routine_symbole[haupt_id]);
    if (haupt_r->rückgabe_typ == SPF_IR_TYP_EINHEIT)
    {
        spf_x64_xor_r32_r32(kod, SPF_X64_RAX, SPF_X64_RAX);
    }
    else if (spf_ir_typ_ist_dezimal(haupt_r->rückgabe_typ))
    {
        spf_x64_cvttsd2si_rx(kod, SPF_X64_RAX, SPF_X64_XMM0);
    }

    spf_x64_mov_rm64(kod, SPF_X64_UMGEBUNG, SPF_X64_RBP, umg_sicherung);
    spf_x64_mov_rr(kod, SPF_X64_RSP, SPF_X64_RBP);
    x64_insp_schale_enden(mb, insp);
}

// Symbolname des C-ABI-Einstiegs für Callbacks auf die Routine `id` (k/ffi.md 5.5)
static BIS_text_t
x64_rückruf_symbol(SPF_x64_modul_bau_t* mb, g32 id)
{
    char* name = mb->speicher->Anfordern(mb->speicher, 40);
    snprintf(name, 40, "sss_rueckruf_%d", id);
    return bis_text(name);
}

// C-ABI-Einstieg für Callbacks (k/ffi.md 5.5) und Exports (k/ffi.md 5.6) auf die SSS-Routine `id`:
// C ruft ihn mit den Argumenten der Routine. Er sichert die Argumentregister, holt die umgebung des Fadens
// aus der Laufzeit (Callback: sss_rt_callback_betreten; Export: sss_rt_export_betreten mit Modulbeschreibung),
// setzt R15, stellt die Argumente kanonisch wieder her (schmale Ganzzahlen, D32 als double) und ruft die
// Routine. R15 des Aufrufers bleibt erhalten. Nur Registerargumente.
static void
x64_c_einstieg_erzeugen(SPF_x64_modul_bau_t* mb, g32 id, BIS_text_t symbol_name, w32 ist_export)
{
    SPF_x64_kodierer_t* kod = mb->kod;
    SPF_x64_ziel_e ziel = mb->ziel;
    SPF_ir_routine_t* ziel_r = bis_sf_element(&mb->modul->routinen, (n64)id);
    w32 win = ziel == SPF_X64_ZIEL_WIN64;

    spf_x64_kod_ausrichten(kod, 16, 0x90);
    SPF_x64_symbol_t sym = {
        .name = symbol_name,
        .sektion = SPF_X64_SEKT_TEXT,
        .versatz = spf_x64_kod_position(kod),
        .ist_global = ist_export,
        .ist_funktion = true,
    };
    bis_sf_hinzufügen(mb->speicher, &mb->symbole, sym);

    // Rahmen: Win64 32 Byte Schattenraum, dann 4 Int- und 4 XMM-Plätze; SysV 6 Int- und 8 XMM-Plätze.
    // Nach push rbp / push r15 steht RSP bei 8 modulo 16, der Rahmen ergänzt auf 16.
    g32 rahmen = win ? 104 : 120;
    g32 int_basis = win ? 32 : 0;
    g32 gleit_basis = win ? 64 : 48;
    g32 int_max = win ? 4 : 6;
    g32 gleit_max = win ? 4 : 8;

    SPF_x64_insp_routine_t* insp = x64_insp_schale_beginnen(mb, symbol_name, rahmen);

    for (g32 i = 0; i < int_max; ++i)
    {
        spf_x64_mov_mr64(kod, SPF_X64_RSP, int_basis + 8 * i, x64_abi_int_arg_reg(ziel, i));
    }
    for (g32 i = 0; i < gleit_max; ++i)
    {
        spf_x64_movsd_mx(kod, SPF_X64_RSP, gleit_basis + 8 * i, (SPF_x64_xmm_e)i);
    }

    if (ist_export)
    {
        spf_x64_lea_rip_relok(kod, x64_abi_int_arg_reg(ziel, 0), bis_text(".rdata$r"), (g64)mb->modul_info_relro_versatz);
        spf_x64_call_relok(kod, bis_text("sss_rt_export_betreten"));
    }
    else
    {
        spf_x64_call_relok(kod, bis_text("sss_rt_callback_betreten"));
    }
    spf_x64_mov_rr(kod, SPF_X64_UMGEBUNG, SPF_X64_RAX);

    // Argumente zurückholen. Win64 zählt Plätze (Platz k belegt Int- und XMM-Register k), SysV zählt je Klasse.
    g32 p_anz = (g32)bis_sf_anzahl(&ziel_r->parameter_typen);
    g32 ganz_n = 0;
    g32 gleit_n = 0;
    for (g32 k = 0; k < p_anz; ++k)
    {
        SPF_ir_typ_e t = bis_sf_wert(&ziel_r->parameter_typen, (n64)k);
        if (spf_ir_typ_ist_dezimal(t))
        {
            g32 reg = win ? k : gleit_n;
            gleit_n += 1;
            if (reg < gleit_max)
            {
                spf_x64_movsd_xm(kod, (SPF_x64_xmm_e)reg, SPF_X64_RSP, gleit_basis + 8 * reg);
                if (t == SPF_IR_TYP_D32)
                {
                    spf_x64_cvtss2sd(kod, (SPF_x64_xmm_e)reg, (SPF_x64_xmm_e)reg);
                }
            }
        }
        else
        {
            g32 reg = win ? k : ganz_n;
            ganz_n += 1;
            if (reg < int_max)
            {
                SPF_x64_reg_e r = x64_abi_int_arg_reg(ziel, reg);
                w32 ist_nische = (n64)k < bis_sf_anzahl(&ziel_r->parameter_nische) &&
                    bis_sf_wert(&ziel_r->parameter_nische, (n64)k);
                if (ist_nische)
                {
                    // C übergibt den Zeigerwert direkt; SSS erwartet die Adresse des 8-Byte-Option-Slots
                    spf_x64_lea_rm(kod, r, SPF_X64_RSP, int_basis + 8 * reg);
                }
                else
                {
                    spf_x64_mov_rm64(kod, r, SPF_X64_RSP, int_basis + 8 * reg);
                    x64_ganzzahl_kanonisieren(kod, t, r);
                }
            }
        }
    }

    spf_x64_call_relok(kod, mb->routine_symbole[id]);
    if (ziel_r->rückgabe_ist_nische)
    {
        // SSS liefert die Adresse des 8-Byte-Option-Slots; C erwartet den Zeigerwert direkt
        spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RAX, 0);
    }
    else if (ziel_r->rückgabe_typ == SPF_IR_TYP_D32)
    {
        spf_x64_cvtsd2ss(kod, SPF_X64_XMM0, SPF_X64_XMM0);
    }

    spf_x64_add_ri32(kod, SPF_X64_RSP, rahmen);
    spf_x64_pop(kod, SPF_X64_UMGEBUNG);
    x64_insp_schale_enden(mb, insp);
}

// `sss_init_schale(umgebung)`: C-ABI-Schale für `__init` (setzt R15 und ruft `__init`)
static void
x64_init_schale_erzeugen(SPF_x64_modul_bau_t* mb, g32 init_id)
{
    SPF_x64_kodierer_t* kod = mb->kod;
    SPF_x64_ziel_e ziel = mb->ziel;

    spf_x64_kod_ausrichten(kod, 16, 0x90);
    SPF_x64_symbol_t sym = {
        .name = bis_text("sss_init_schale"),
        .sektion = SPF_X64_SEKT_TEXT,
        .versatz = spf_x64_kod_position(kod),
        .ist_global = false,
        .ist_funktion = true,
    };
    bis_sf_hinzufügen(mb->speicher, &mb->symbole, sym);

    SPF_x64_insp_routine_t* insp = x64_insp_schale_beginnen(mb, sym.name, 40);
    spf_x64_mov_rr(kod, SPF_X64_UMGEBUNG, x64_abi_int_arg_reg(ziel, 0));
    spf_x64_call_relok(kod, mb->routine_symbole[init_id]);
    spf_x64_add_ri32(kod, SPF_X64_RSP, 40);
    spf_x64_pop(kod, SPF_X64_UMGEBUNG);
    x64_insp_schale_enden(mb, insp);
}

static w32
x64_export_register_reichen(const SPF_ir_routine_t* r, SPF_x64_ziel_e ziel)
{
    g32 ganz = 0;
    g32 gleit = 0;
    n64 p_anz = bis_sf_anzahl(&r->parameter_typen);
    for (n64 k = 0; k < p_anz; ++k)
    {
        SPF_ir_typ_e t = bis_sf_wert(&r->parameter_typen, k);
        if (spf_ir_typ_ist_dezimal(t))
        {
            gleit += 1;
        }
        else
        {
            ganz += 1;
        }
    }
    return (ziel == SPF_X64_ZIEL_SYSV) ? (ganz <= 6 && gleit <= 8) : (ganz + gleit <= 4);
}

// `sss_faden_schale(routine, daten, umgebung)`: aus C heraus R15 setzen und die SSS-Routine rufen
static void
x64_faden_schale_erzeugen(SPF_x64_modul_bau_t* mb)
{
    SPF_x64_kodierer_t* kod = mb->kod;
    SPF_x64_ziel_e ziel = mb->ziel;

    spf_x64_kod_ausrichten(kod, 16, 0x90);
    SPF_x64_symbol_t sym = {
        .name = bis_text("sss_faden_schale"),
        .sektion = SPF_X64_SEKT_TEXT,
        .versatz = spf_x64_kod_position(kod),
        .ist_global = true,
        .ist_funktion = true,
    };
    bis_sf_hinzufügen(mb->speicher, &mb->symbole, sym);

    SPF_x64_insp_routine_t* insp = x64_insp_schale_beginnen(mb, sym.name, 40); // Ausrichtung auf 16 und Schattenraum (Win64)
    spf_x64_mov_rr(kod, SPF_X64_UMGEBUNG, x64_abi_int_arg_reg(ziel, 2));
    spf_x64_mov_rr(kod, SPF_X64_RAX, x64_abi_int_arg_reg(ziel, 0));
    spf_x64_mov_rr(kod, x64_abi_int_arg_reg(ziel, 0), x64_abi_int_arg_reg(ziel, 1));
    spf_x64_call_r64(kod, SPF_X64_RAX);
    spf_x64_add_ri32(kod, SPF_X64_RSP, 40);
    spf_x64_pop(kod, SPF_X64_UMGEBUNG);
    x64_insp_schale_enden(mb, insp);
}

SPF_x64_artefakt_t*
spf_x64_artefakt_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }
    SPF_x64_artefakt_t* a = (SPF_x64_artefakt_t*)speicher->Anfordern(
        speicher, (g64)sizeof(SPF_x64_artefakt_t));
    if (a != NULL)
    {
        memset(a, 0, sizeof(SPF_x64_artefakt_t));
    }
    return a;
}

void
spf_x64_artefakt_init(SPF_x64_artefakt_t* artefakt, SPF_x64_ziel_e ziel)
{
    if (artefakt == NULL)
    {
        return;
    }
    memset(artefakt, 0, sizeof(SPF_x64_artefakt_t));
    artefakt->ziel = ziel;
    artefakt->haupt_routine_id = SPF_IR_ROUTINE_UNGÜLTIG;
}

void*
spf_x64_übersetzen_ziel(
    BIS_speicher_t* speicher,
    SPF_ir_modul_t* modul,
    SPF_x64_ziel_e ziel,
    SPF_diagnostik_t* diagnostik)
{
    if (speicher == NULL || modul == NULL)
    {
        return NULL;
    }
    if (!spf_ir_modul_prüfen(speicher, modul, diagnostik))
    {
        return NULL;
    }

    SPF_x64_modul_bau_t mb = {0};
    mb.speicher = speicher;
    mb.modul = modul;
    mb.ziel = ziel;
    mb.kod = spf_x64_kodierer_erstellen(speicher);
    spf_x64_kodierer_init(speicher, mb.kod);
    x64_dp_init(speicher, &mb.rodata);
    x64_dp_init(speicher, &mb.relro);
    bis_sf_init(&mb.symbole);
    bis_sf_init(&mb.insp.routinen);
    mb.insp.voll = modul->inspektion;

    // 1. Eindeutige ASCII-Symbolnamen für alle Routinen anlegen (sss_fn_<id>)
    n64 rout_anz = bis_sf_anzahl(&modul->routinen);
    mb.routine_symbole = (BIS_text_t*)speicher->Anfordern(
        speicher, (g64)(rout_anz > 0 ? rout_anz : 1) * (g64)sizeof(BIS_text_t));
    for (n64 i = 0; i < rout_anz; ++i)
    {
        char buf[64];
        snprintf(buf, sizeof(buf), "sss_fn_%llu", (unsigned long long)i);
        SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, i);
        mb.routine_symbole[i] = r->ist_fremd ? r->fremd_symbol : x64_text_kopieren(speicher, buf);
    }

    // 2. Globale Variablen in .bss anordnen
    n64 glob_anz = bis_sf_anzahl(&modul->globale);
    mb.global_versätze = (n32*)speicher->Anfordern(
        speicher, (g64)(glob_anz > 0 ? glob_anz : 1) * (g64)sizeof(n32));
    n32 bss_pos = 0;
    for (n64 i = 0; i < glob_anz; ++i)
    {
        SPF_ir_global_t* g = bis_sf_element(&modul->globale, i);
        n32 ausr = g->ausrichtung > 0 ? (n32)g->ausrichtung : 8;
        if (ausr > 1 && (bss_pos % ausr) != 0)
        {
            bss_pos += ausr - (bss_pos % ausr);
        }
        mb.global_versätze[i] = bss_pos;
        bss_pos += g->byte_größe > 0 ? (n32)g->byte_größe : 8;
    }
    if ((bss_pos % 16) != 0) bss_pos += 16 - (bss_pos % 16);
    mb.bss_größe = bss_pos;

    // 3. Text-Pool in .rdata + Zeigertabelle in .rdata$r / .data.rel.ro
    n64 text_anz = bis_sf_anzahl(&modul->texte);
    mb.texte_anzahl = (n32)text_anz;
    if (text_anz > 0)
    {
        n32* text_offs = (n32*)speicher->Anfordern(speicher, (g64)text_anz * (g64)sizeof(n32));
        for (n64 i = 0; i < text_anz; ++i)
        {
            BIS_text_t t = bis_sf_wert(&modul->texte, i);
            if (i < bis_sf_anzahl(&modul->texte_binär) && bis_sf_wert(&modul->texte_binär, i) != 0)
            {
                x64_dp_ausrichten(&mb.rodata, 8);
            }
            text_offs[i] = (n32)bis_sf_anzahl(&mb.rodata.bytes);
            if (t.daten != NULL && t.größe > 0)
            {
                x64_dp_bytes(&mb.rodata, t.daten, (n32)t.größe);
            }
            bis_sf_hinzufügen(speicher, &mb.rodata.bytes, 0);
        }

        mb.texte_längen_rodata_versatz = x64_dp_ausrichten(&mb.rodata, 8);
        for (n64 i = 0; i < text_anz; ++i)
        {
            BIS_text_t t = bis_sf_wert(&modul->texte, i);
            x64_dp_u64(&mb.rodata, (n64)(t.größe > 0 ? t.größe : 0));
        }

        mb.texte_daten_relro_versatz = x64_dp_ausrichten(&mb.relro, 8);
        for (n64 i = 0; i < text_anz; ++i)
        {
            n32 slot_off = (n32)bis_sf_anzahl(&mb.relro.bytes);
            x64_dp_u64(&mb.relro, 0);
            SPF_x64_relok_t rel = {
                .versatz = slot_off,
                .art = SPF_X64_RELOK_ADDR64,
                .symbol = bis_text(".rdata"),
                .addend = (g64)text_offs[i],
            };
            bis_sf_hinzufügen(speicher, &mb.relro.reloks, rel);
        }

        // Verbunde der Text-Werte: KONST_TEXT liefert ihre Adresse
        mb.texte_verbunde_relro_versatz = x64_dp_ausrichten(&mb.relro, 8);
        for (n64 i = 0; i < text_anz; ++i)
        {
            BIS_text_t t = bis_sf_wert(&modul->texte, i);
            n32 slot_off = (n32)bis_sf_anzahl(&mb.relro.bytes);
            x64_dp_u64(&mb.relro, 0);
            x64_dp_u64(&mb.relro, (n64)(t.größe > 0 ? t.größe : 0));
            SPF_x64_relok_t rel = {
                .versatz = slot_off,
                .art = SPF_X64_RELOK_ADDR64,
                .symbol = bis_text(".rdata"),
                .addend = (g64)text_offs[i],
            };
            bis_sf_hinzufügen(speicher, &mb.relro.reloks, rel);
        }
    }

    // 4. VTables in .rdata$r / .data.rel.ro (echte 64-Bit-Funktionszeiger!)
    n64 vt_anz = bis_sf_anzahl(&modul->vtables);
    mb.vtable_versätze = (n32*)speicher->Anfordern(
        speicher, (g64)(vt_anz > 0 ? vt_anz : 1) * (g64)sizeof(n32));
    for (n64 vi = 0; vi < vt_anz; ++vi)
    {
        SPF_ir_vtable_t* vt = bis_sf_element(&modul->vtables, vi);
        mb.vtable_versätze[vi] = x64_dp_ausrichten(&mb.relro, 8);
        n64 m_anz = bis_sf_anzahl(&vt->methoden_ids);
        for (n64 mi = 0; mi < m_anz; ++mi)
        {
            g32 mid = bis_sf_wert(&vt->methoden_ids, mi);
            n32 slot_off = (n32)bis_sf_anzahl(&mb.relro.bytes);
            x64_dp_u64(&mb.relro, 0);
            if (mid >= 0 && (n64)mid < rout_anz)
            {
                SPF_x64_relok_t rel = {
                    .versatz = slot_off,
                    .art = SPF_X64_RELOK_ADDR64,
                    .symbol = mb.routine_symbole[mid],
                    .addend = 0,
                };
                bis_sf_hinzufügen(speicher, &mb.relro.reloks, rel);
            }
        }
        if (m_anz == 0)
        {
            x64_dp_u64(&mb.relro, 0);
        }
    }

    // 5. Alle Routinen in x86-64-Maschinencode übersetzen
    for (n64 ri = 0; ri < rout_anz; ++ri)
    {
        SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, ri);
        if (r->ist_fremd)
        {
            continue;
        }
        n64 anfang_ns = bis_bs_zeit_ns(NULL);
        n32 anfang_versatz = spf_x64_kod_position(mb.kod);
        w32 übersetzt = x64_routine_übersetzen(&mb, r);
        r->backend_ns = bis_bs_zeit_ns(NULL) - anfang_ns;
        r->backend_bytes = spf_x64_kod_position(mb.kod) - anfang_versatz;
        if (!übersetzt)
        {
            if (diagnostik != NULL)
            {
                SPF_fehler_t* f = spf_fehler(
                    speicher,
                    bis_text("x64-Backend: Sprungmarken konnten nicht aufgelöst werden"),
                    SPF_FEHLER_KENNUNG_UNGÜLTIGE_ANWEISUNG);
                spf_diagnostik_melden_fehler(speicher, diagnostik, (SPF_spanne_t){0}, f);
            }
            return NULL;
        }
        mb.statistik.routinen_übersetzt += 1;
    }

    // 6. Einstiegsroutine `sss_einstieg` und `sss_faden_schale` erzeugen
    w32 hat_einstieg = false;
    n32 export_anzahl = 0;
    for (n64 ri = 0; ri < rout_anz; ++ri)
    {
        SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, ri);
        if (r->ist_export)
        {
            if (!x64_export_register_reichen(r, ziel))
            {
                if (diagnostik != NULL)
                {
                    char meldung[256];
                    snprintf(meldung, sizeof(meldung),
                        "Export '%.*s' hat zu viele Parameter für die Zielplattform: nur Registerargumente werden unterstützt (Win64 höchstens 4, SysV höchstens 6 Ganzzahlen/Zeiger und 8 Dezimalzahlen).",
                        (int)r->export_symbol.größe, r->export_symbol.daten != NULL ? r->export_symbol.daten : "");
                    SPF_fehler_t* f = spf_fehler(speicher, x64_text_kopieren(speicher, meldung), SPF_FEHLER_KENNUNG_FREMD_FEHLER);
                    spf_diagnostik_melden_fehler(speicher, diagnostik, r->export_spanne, f);
                }
                return NULL;
            }
            export_anzahl += 1;
        }
    }

    if (modul->haupt_routine_id >= 0 && (n64)modul->haupt_routine_id < rout_anz)
    {
        x64_einstieg_erzeugen(&mb, modul->haupt_routine_id);
        hat_einstieg = true;
    }
    if (hat_einstieg || export_anzahl > 0)
    {
        x64_faden_schale_erzeugen(&mb);
    }

    // 6b. Einstiege für Callbacks (k/ffi.md 5.5): einer je Zielroutine, auf die RÜCKRUF_ADRESSE zeigt
    {
        n8* gebraucht = (n8*)speicher->Anfordern(speicher, (g64)(rout_anz > 0 ? rout_anz : 1));
        memset(gebraucht, 0, (size_t)(rout_anz > 0 ? rout_anz : 1));
        for (n64 ri = 0; ri < rout_anz; ++ri)
        {
            SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, ri);
            n64 b_anz = bis_sf_anzahl(&r->blöcke);
            for (n64 bi = 0; bi < b_anz; ++bi)
            {
                SPF_ir_block_t* blk = bis_sf_element(&r->blöcke, bi);
                n64 a_anz = bis_sf_anzahl(&blk->anweisungen);
                for (n64 ai = 0; ai < a_anz; ++ai)
                {
                    SPF_ir_anweisung_t* a = bis_sf_element(&blk->anweisungen, ai);
                    if (a->op == SPF_IR_OP_RÜCKRUF_ADRESSE && a->ganz_wert >= 0 && (n64)a->ganz_wert < rout_anz)
                    {
                        gebraucht[a->ganz_wert] = 1;
                    }
                }
            }
        }
        for (n64 ri = 0; ri < rout_anz; ++ri)
        {
            if (gebraucht[ri])
            {
                x64_c_einstieg_erzeugen(&mb, (g32)ri, x64_rückruf_symbol(&mb, (g32)ri), false);
            }
        }
    }

    // 6c. Export-Einstiege und Modulbeschreibung (k/ffi.md 5.6)
    if (export_anzahl > 0)
    {
        w32 hat_init_schale = modul->init_routine_id != SPF_IR_ROUTINE_UNGÜLTIG &&
            modul->init_routine_id >= 0 && (n64)modul->init_routine_id < rout_anz;
        if (hat_init_schale)
        {
            x64_init_schale_erzeugen(&mb, modul->init_routine_id);
        }

        mb.modul_info_relro_versatz = x64_dp_ausrichten(&mb.relro, 8);
        g64 umg_gr = modul->umgebung_größe > 0 ? modul->umgebung_größe : 64;
        x64_dp_u64(&mb.relro, (n64)umg_gr);

        n32 td_off = (n32)bis_sf_anzahl(&mb.relro.bytes);
        x64_dp_u64(&mb.relro, 0);
        if (mb.texte_anzahl > 0)
        {
            SPF_x64_relok_t rel = {
                .versatz = td_off,
                .art = SPF_X64_RELOK_ADDR64,
                .symbol = bis_text(".rdata$r"),
                .addend = (g64)mb.texte_daten_relro_versatz,
            };
            bis_sf_hinzufügen(speicher, &mb.relro.reloks, rel);
        }

        n32 tl_off = (n32)bis_sf_anzahl(&mb.relro.bytes);
        x64_dp_u64(&mb.relro, 0);
        if (mb.texte_anzahl > 0)
        {
            SPF_x64_relok_t rel = {
                .versatz = tl_off,
                .art = SPF_X64_RELOK_ADDR64,
                .symbol = bis_text(".rdata"),
                .addend = (g64)mb.texte_längen_rodata_versatz,
            };
            bis_sf_hinzufügen(speicher, &mb.relro.reloks, rel);
        }

        x64_dp_u64(&mb.relro, (n64)mb.texte_anzahl);

        n32 init_off = (n32)bis_sf_anzahl(&mb.relro.bytes);
        x64_dp_u64(&mb.relro, 0);
        if (hat_init_schale)
        {
            SPF_x64_relok_t rel = {
                .versatz = init_off,
                .art = SPF_X64_RELOK_ADDR64,
                .symbol = bis_text("sss_init_schale"),
                .addend = 0,
            };
            bis_sf_hinzufügen(speicher, &mb.relro.reloks, rel);
        }

        for (n64 ri = 0; ri < rout_anz; ++ri)
        {
            SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, ri);
            if (r->ist_export)
            {
                x64_c_einstieg_erzeugen(&mb, (g32)ri, r->export_symbol, true);
            }
        }
    }

    // 7. Flache Sektions- & Relokations-Puffer für den Objektschreiber erstellen
    n32 text_gr = (n32)bis_sf_anzahl(&mb.kod->bytes);
    n8* text_flach = (n8*)speicher->Anfordern(speicher, (g64)(text_gr > 0 ? text_gr : 1));
    for (n32 i = 0; i < text_gr; ++i) text_flach[i] = bis_sf_wert(&mb.kod->bytes, (n64)i);

    n32 text_rel_anz = (n32)bis_sf_anzahl(&mb.kod->reloks);
    SPF_x64_relok_t* text_rel_flach = (SPF_x64_relok_t*)speicher->Anfordern(
        speicher, (g64)(text_rel_anz > 0 ? text_rel_anz : 1) * (g64)sizeof(SPF_x64_relok_t));
    for (n32 i = 0; i < text_rel_anz; ++i) text_rel_flach[i] = bis_sf_wert(&mb.kod->reloks, (n64)i);

    n32 ro_gr = (n32)bis_sf_anzahl(&mb.rodata.bytes);
    n8* ro_flach = (n8*)speicher->Anfordern(speicher, (g64)(ro_gr > 0 ? ro_gr : 1));
    for (n32 i = 0; i < ro_gr; ++i) ro_flach[i] = bis_sf_wert(&mb.rodata.bytes, (n64)i);

    n32 relro_gr = (n32)bis_sf_anzahl(&mb.relro.bytes);
    n8* relro_flach = (n8*)speicher->Anfordern(speicher, (g64)(relro_gr > 0 ? relro_gr : 1));
    for (n32 i = 0; i < relro_gr; ++i) relro_flach[i] = bis_sf_wert(&mb.relro.bytes, (n64)i);

    n32 relro_rel_anz = (n32)bis_sf_anzahl(&mb.relro.reloks);
    SPF_x64_relok_t* relro_rel_flach = (SPF_x64_relok_t*)speicher->Anfordern(
        speicher, (g64)(relro_rel_anz > 0 ? relro_rel_anz : 1) * (g64)sizeof(SPF_x64_relok_t));
    for (n32 i = 0; i < relro_rel_anz; ++i) relro_rel_flach[i] = bis_sf_wert(&mb.relro.reloks, (n64)i);

    n32 sym_anz = (n32)bis_sf_anzahl(&mb.symbole);
    SPF_x64_symbol_t* sym_flach = (SPF_x64_symbol_t*)speicher->Anfordern(
        speicher, (g64)(sym_anz > 0 ? sym_anz : 1) * (g64)sizeof(SPF_x64_symbol_t));
    for (n32 i = 0; i < sym_anz; ++i) sym_flach[i] = bis_sf_wert(&mb.symbole, (n64)i);

    SPF_x64_objekt_eingabe_t eingabe = {
        .text_bytes = text_flach,
        .text_größe = text_gr,
        .text_reloks = text_rel_flach,
        .text_relok_anzahl = text_rel_anz,
        .rodata_bytes = ro_flach,
        .rodata_größe = ro_gr,
        .relro_bytes = relro_flach,
        .relro_größe = relro_gr,
        .relro_reloks = relro_rel_flach,
        .relro_relok_anzahl = relro_rel_anz,
        .bss_größe = mb.bss_größe,
        .symbole = sym_flach,
        .symbol_anzahl = sym_anz,
    };
    spf_x64_inspektion_abschnitte(speicher, modul, ziel, &mb.insp, mb.global_versätze, text_gr, &eingabe);

    SPF_x64_artefakt_t* artefakt = spf_x64_artefakt_erstellen(speicher);
    spf_x64_artefakt_init(artefakt, ziel);
    artefakt->hat_einstieg = hat_einstieg;
    artefakt->export_anzahl = export_anzahl;
    artefakt->haupt_routine_id = modul->haupt_routine_id;
    artefakt->modul = modul;
    artefakt->natvis = mb.insp.natvis;

    mb.statistik.code_bytes = text_gr;
    mb.statistik.rodata_bytes = ro_gr;
    mb.statistik.relro_bytes = relro_gr;
    mb.statistik.bss_bytes = mb.bss_größe;
    mb.statistik.relok_anzahl = text_rel_anz + relro_rel_anz;
    artefakt->statistik = mb.statistik;

    if (!spf_x64_objekt_erzeugen(speicher, ziel, &eingabe, &artefakt->objekt))
    {
        if (diagnostik != NULL)
        {
            SPF_fehler_t* f = spf_fehler(
                speicher,
                bis_text("x64-Backend: Objektdatei konnte nicht erzeugt werden"),
                SPF_FEHLER_KENNUNG_UNGÜLTIGE_ANWEISUNG);
            spf_diagnostik_melden_fehler(speicher, diagnostik, (SPF_spanne_t){0}, f);
        }
        return NULL;
    }

    return artefakt;
}

static void*
spf_x64_übersetzen_win64(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, SPF_diagnostik_t* diagnostik)
{
    return spf_x64_übersetzen_ziel(speicher, modul, SPF_X64_ZIEL_WIN64, diagnostik);
}

static void*
spf_x64_übersetzen_sysv(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, SPF_diagnostik_t* diagnostik)
{
    return spf_x64_übersetzen_ziel(speicher, modul, SPF_X64_ZIEL_SYSV, diagnostik);
}

void*
spf_x64_übersetzen(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, SPF_diagnostik_t* diagnostik)
{
    return spf_x64_übersetzen_ziel(speicher, modul, spf_x64_ziel_host(), diagnostik);
}

SPF_backend_ergebnis_t
spf_x64_ausführen(
    BIS_speicher_t* speicher,
    void* artefakt,
    BIS_text_t start_routine,
    SPF_backend_optionen_t optionen)
{
    (void)speicher;
    (void)artefakt;
    (void)start_routine;
    (void)optionen;
    SPF_backend_ergebnis_t erg = {0};
    erg.erfolgreich = false;
    erg.fehler_text = bis_text("x64-Backend ist ein AOT-Backend (bitte Objektdatei schreiben oder verknüpfen)");
    return erg;
}

SPF_backend_t
spf_x64_backend_für_ziel(SPF_x64_ziel_e ziel)
{
    if (ziel == SPF_X64_ZIEL_WIN64)
    {
        SPF_backend_t b = {
            .name = bis_text("SSS-x86-64-Win64"),
            .Übersetzen = spf_x64_übersetzen_win64,
            .Ausführen = spf_x64_ausführen,
        };
        return b;
    }
    SPF_backend_t b = {
        .name = bis_text("SSS-x86-64-SysV"),
        .Übersetzen = spf_x64_übersetzen_sysv,
        .Ausführen = spf_x64_ausführen,
    };
    return b;
}

SPF_backend_t
spf_x64_backend(void)
{
    return spf_x64_backend_für_ziel(spf_x64_ziel_host());
}

w32
spf_x64_objekt_schreiben(
    BIS_betriebssystem_t* bs,
    const SPF_x64_artefakt_t* artefakt,
    BIS_text_t objekt_pfad)
{
    if (bs == NULL || artefakt == NULL || artefakt->objekt.daten == NULL || artefakt->objekt.größe == 0)
    {
        return false;
    }
    BIS_text_t roh = {
        .daten = (char*)artefakt->objekt.daten,
        .größe = (g32)artefakt->objekt.größe,
        .länge = 0,
    };
    return bis_bs_datei_schreiben(bs, objekt_pfad, roh);
}

// Eingebetteter Fallback-Quelltext der C-Laufzeitbibliothek (sss_rt),
// falls sss außerhalb des Quellverzeichnisses (ohne q/rt/sss_rt.c) ausgeführt wird.
static const char sss_rt_eingebettet[] =
    "#if !defined(_WIN32) && !defined(WIN32)\n#define _DEFAULT_SOURCE\n#endif\n"
    "#include <math.h>\n"
    "#include <stdint.h>\n"
    "#include <stdio.h>\n"
    "#include <stdlib.h>\n"
    "#include <string.h>\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "#include <windows.h>\n"
    "#endif\n"
    "#define SSS_RT_ARENA_CAP (16ULL * 1024ULL * 1024ULL)\n"
    "static _Thread_local uint8_t* sss_a = NULL;\n"
    "static _Thread_local uint64_t sss_cap = 0, sss_sp = 0;\n"
    "static _Thread_local void* sss_umg = NULL;\n"
    "static _Thread_local int64_t sss_erg[32];\n"
    "static const char* const* sss_td = NULL;\n"
    "static const int64_t* sss_tl = NULL;\n"
    "static int64_t sss_ta = 0;\n"
    "static uint64_t sss_al(uint64_t v, uint64_t a){ uint64_t r = v % a; return r ? v + (a - r) : v; }\n"
    "void sss_rt_panik_grund(int64_t g){\n"
    "  const char* m = \"Laufzeitfehler: Panik ausgel\\xC3\\xB6st\";\n"
    "  if(g==1) m=\"Laufzeitfehler: Ganzzahl-\\xC3\\x9C\"\"berlauf\";\n"
    "  else if(g==2) m=\"Laufzeitfehler: Division durch Null\";\n"
    "  else if(g==3) m=\"Laufzeitfehler: Modulo durch Null\";\n"
    "  else if(g==4) m=\"Laufzeitfehler: Speicher\\xC3\\xBC\"\"berlauf bei Allokation\";\n"
    "  else if(g==5) m=\"Laufzeitfehler: Ung\\xC3\\xBCltiger Speicherzugriff\";\n"
    "  fflush(stdout); fprintf(stderr, \"%s\\n\", m); fflush(stderr); exit(1);\n"
    "}\n"
    "void\n"
    "sss_rt_leck_melden(int64_t offen, int64_t doppelt)\n"
    "{\n"
    "    if (offen == 0 && doppelt == 0) return;\n"
    "    fflush(stdout);\n"
    "    if (offen != 0) fprintf(stderr, \"Warnung: Speicherleck, nicht freigegebene Blöcke aus umgebung/speicherwirt: %lld\\n\", (long long)offen);\n"
    "    if (doppelt != 0) fprintf(stderr, \"Warnung: Doppelte Freigaben über umgebung/speicherwirt: %lld\\n\", (long long)doppelt);\n"
    "    fflush(stderr);\n"
    "}\n"
    "void sss_rt_panik_ende(void){ fflush(stdout); exit(1); }\n"
    "void sss_rt_panik(int64_t id){\n"
    "  fflush(stdout);\n"
    "  if(id>=0 && id<sss_ta && sss_td && sss_tl) fprintf(stderr, \"Laufzeitfehler: %.*s\\n\", (int)sss_tl[id], sss_td[id]?sss_td[id]:\"\");\n"
    "  else fprintf(stderr, \"Laufzeitfehler: Panik ausgel\\xC3\\xB6st\\n\");\n"
    "  fflush(stderr); exit(1);\n"
    "}\n"
    "void sss_rt_init(int64_t ug, const char* const* td, const int64_t* tl, int64_t ta){\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "  SetConsoleOutputCP(CP_UTF8); SetConsoleCP(CP_UTF8);\n"
    "#endif\n"
    "  if(!sss_a){ sss_cap = SSS_RT_ARENA_CAP; sss_a = (uint8_t*)calloc(1, (size_t)sss_cap); if(!sss_a) sss_rt_panik_grund(4); }\n"
    "  sss_sp = 16; memset(sss_erg, 0, sizeof(sss_erg)); sss_td = td; sss_tl = tl; sss_ta = ta;\n"
    "  uint64_t g = ug > 0 ? (uint64_t)ug : 64ULL; uint64_t ad = sss_al(sss_sp, 8);\n"
    "  if(ad + g > sss_cap) sss_rt_panik_grund(4);\n"
    "  memset(sss_a + ad, 0, (size_t)g); sss_umg = sss_a + ad; sss_sp = sss_al(ad + g, 16);\n"
    "}\n"
    "void* sss_rt_alloka(int64_t gr){\n"
    "  uint64_t g = gr > 0 ? (uint64_t)gr : 8ULL; uint64_t ad = sss_al(sss_sp, 8);\n"
    "  if(!sss_a || ad + g > sss_cap) sss_rt_panik_grund(4);\n"
    "  memset(sss_a + ad, 0, (size_t)g); sss_sp = ad + g; return sss_a + ad;\n"
    "}\n"
    "int64_t sss_rt_marke_laden(void){ return (int64_t)sss_sp; }\n"
    "void sss_rt_marke_setzen(int64_t m){ if(m >= 16 && (uint64_t)m <= sss_cap) sss_sp = (uint64_t)m; }\n"
    "void* sss_rt_umgebung_laden(void){ return sss_umg; }\n"
    "static _Thread_local void* sss_umg_gemerkt = NULL;\n"
    "void sss_rt_umgebung_merken(void* u){ sss_umg_gemerkt = u; }\n"
    "void* sss_rt_callback_betreten(void){\n"
    "  if(!sss_a){ fprintf(stderr, \"Laufzeitfehler: Callback aus einem Faden, der kein SSS ausf\\xC3\\xBChrt (Callbacks aus fremden F\\xC3\\xA4\"\"den werden noch nicht unterst\\xC3\\xBCtzt)\\n\"); fflush(stderr); exit(1); }\n"
    "  return sss_umg_gemerkt ? sss_umg_gemerkt : sss_umg;\n"
    "}\n"
    "void sss_rt_ergebnis_setzen(int64_t i, int64_t w){ if(i>=0 && i<32) sss_erg[i] = w; }\n"
    "int64_t sss_rt_ergebnis_laden(int64_t i){ return (i>=0 && i<32) ? sss_erg[i] : 0; }\n"
    "void sss_rt_nullen(void* z, const void* u, int64_t g){ (void)u; if(g<=0) return; if(!z) sss_rt_panik_grund(5); memset(z, 0, (size_t)g); }\n"
    "void sss_rt_kopieren(void* z, const void* q, int64_t g){ if(g<=0) return; if(!z||!q) sss_rt_panik_grund(5); memmove(z, q, (size_t)g); }\n"
    "void sss_rt_speicher_setzen(void* z, int64_t w, int64_t g){ if(g<=0) return; if(!z) sss_rt_panik_grund(5); memset(z, (int)(w&0xFF), (size_t)g); }\n"
    "int64_t sss_rt_speicher_vergleichen(const void* a, const void* b, int64_t g){ if(g<=0) return 0; if(!a||!b) sss_rt_panik_grund(5); int r=memcmp(a, b, (size_t)g); return r<0 ? -1 : (r>0 ? 1 : 0); }\n"
    "double sss_rt_mathe_wurzel(double x){ return sqrt(x); }\n"
    "double sss_rt_mathe_sin(double x){ return sin(x); }\n"
    "double sss_rt_mathe_kos(double x){ return cos(x); }\n"
    "double sss_rt_mathe_tan(double x){ return tan(x); }\n"
    "double sss_rt_mathe_asin(double x){ return asin(x); }\n"
    "double sss_rt_mathe_akos(double x){ return acos(x); }\n"
    "double sss_rt_mathe_atan(double x){ return atan(x); }\n"
    "double sss_rt_mathe_exp(double x){ return exp(x); }\n"
    "double sss_rt_mathe_log(double x){ return log(x); }\n"
    "double sss_rt_mathe_log2(double x){ return log2(x); }\n"
    "double sss_rt_mathe_log10(double x){ return log10(x); }\n"
    "double sss_rt_mathe_boden(double x){ return floor(x); }\n"
    "double sss_rt_mathe_decke(double x){ return ceil(x); }\n"
    "double sss_rt_mathe_runde(double x){ return round(x); }\n"
    "double sss_rt_mathe_abs(double x){ return fabs(x); }\n"
    "double sss_rt_mathe_atan2(double x, double y){ return atan2(x, y); }\n"
    "double sss_rt_mathe_potenz(double x, double y){ return pow(x, y); }\n"
    "void sss_rt_ausgabe_anfang(void){\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "  _lock_file(stdout);\n"
    "#else\n"
    "  flockfile(stdout);\n"
    "#endif\n"
    "}\n"
    "void sss_rt_ausgabe_ende(void){\n"
    "  fputc('\\n', stdout);\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "  _unlock_file(stdout);\n"
    "#else\n"
    "  funlockfile(stdout);\n"
    "#endif\n"
    "}\n"
    "static void sss_rt_dezimal_debug_text(char* b, double w, int einfach){\n"
    "  if(w!=w){ strcpy(b, \"NaN\"); return; }\n"
    "  if(w-w!=0){ strcpy(b, w>0 ? \"inf\" : \"-inf\"); return; }\n"
    "  uint64_t bits=0; memcpy(&bits, &w, 8);\n"
    "  int vz=(int)(bits>>63); double aw=vz ? -w : w;\n"
    "  if(aw==0.0){ strcpy(b, vz ? \"-0,0\" : \"0,0\"); return; }\n"
    "  char e[48], z[24];\n"
    "  for(int g=0; g<17; ++g){ snprintf(e, sizeof(e), \"%.*e\", g, aw); double d=strtod(e, NULL); if(einfach ? (float)d==(float)aw : d==aw) break; }\n"
    "  const char* q=e; int k=0;\n"
    "  for(; *q!='\\0' && *q!='e' && *q!='E'; ++q) if(*q!='.') z[k++]=*q;\n"
    "  int x=(*q=='e' || *q=='E') ? atoi(q+1) : 0;\n"
    "  while(k>1 && z[k-1]=='0') --k;\n"
    "  int m=0; if(vz) b[m++]='-';\n"
    "  if(x>=20 || x<-6){\n"
    "    b[m++]=z[0]; b[m++]=',';\n"
    "    if(k>1){ for(int i=1; i<k; ++i) b[m++]=z[i]; } else { b[m++]='0'; }\n"
    "    snprintf(b+m, 24, \"e%d\", x); return;\n"
    "  }\n"
    "  if(x<0){\n"
    "    b[m++]='0'; b[m++]=',';\n"
    "    for(int i=0; i<-x-1; ++i) b[m++]='0';\n"
    "    for(int i=0; i<k; ++i) b[m++]=z[i];\n"
    "  } else {\n"
    "    for(int i=0; i<=x; ++i) b[m++]=i<k ? z[i] : '0';\n"
    "    b[m++]=',';\n"
    "    if(k>x+1){ for(int i=x+1; i<k; ++i) b[m++]=z[i]; } else { b[m++]='0'; }\n"
    "  }\n"
    "  b[m]='\\0';\n"
    "}\n"
    "void sss_rt_ausgabe_teil_ganz(int64_t w){ printf(\"%lld\", (long long)w); }\n"
    "void sss_rt_ausgabe_teil_nat(uint64_t w){ printf(\"%llu\", (unsigned long long)w); }\n"
    "void sss_rt_ausgabe_teil_d32(double w){ char b[64]; sss_rt_dezimal_debug_text(b, w, 1); fputs(b, stdout); }\n"
    "void sss_rt_ausgabe_teil_d64(double w){ char b[64]; sss_rt_dezimal_debug_text(b, w, 0); fputs(b, stdout); }\n"
    "void sss_rt_ausgabe_ganz(int64_t w){ sss_rt_ausgabe_anfang(); sss_rt_ausgabe_teil_ganz(w); sss_rt_ausgabe_ende(); }\n"
    "void sss_rt_ausgabe_nat(uint64_t w){ sss_rt_ausgabe_anfang(); sss_rt_ausgabe_teil_nat(w); sss_rt_ausgabe_ende(); }\n"
    "void sss_rt_ausgabe_d32(double w){ sss_rt_ausgabe_anfang(); sss_rt_ausgabe_teil_d32(w); sss_rt_ausgabe_ende(); }\n"
    "void sss_rt_ausgabe_dezimal(double w){ sss_rt_ausgabe_anfang(); sss_rt_ausgabe_teil_d64(w); sss_rt_ausgabe_ende(); }\n"
    "void\n"
    "sss_rt_roh_ausgabe(const uint8_t* sicht)\n"
    "{\n"
    "const uint8_t* daten = NULL;\n"
    "uint64_t laenge = 0;\n"
    "if (sicht != NULL)\n"
    "{\n"
    "memcpy(&daten, sicht, 8);\n"
    "memcpy(&laenge, sicht + 8, 8);\n"
    "}\n"
    "if (laenge > 0 && daten != NULL)\n"
    "{\n"
    "fwrite(daten, 1, (size_t)laenge, stdout);\n"
    "}\n"
    "}\n"
    "void\n"
    "sss_rt_dezimal_bytes(uint8_t* p)\n"
    "{\n"
    "double w;\n"
    "long long stellen, einfach, n;\n"
    "char b[512];\n"
    "memcpy(&w, p, 8);\n"
    "memcpy(&stellen, p + 8, 8);\n"
    "memcpy(&einfach, p + 16, 8);\n"
    "if (w != w) snprintf(b, sizeof(b), \"NaN\");\n"
    "else if (w - w != 0) snprintf(b, sizeof(b), \"%s\", w > 0 ? \"inf\" : \"-inf\");\n"
    "else if (stellen >= 0) snprintf(b, sizeof(b), \"%.*f\", (int)(stellen > 100 ? 100 : stellen), w);\n"
    "else\n"
    "{\n"
    "char e[40], z[24];\n"
    "for (int genau = 0; genau < 17; ++genau)\n"
    "{\n"
    "snprintf(e, sizeof(e), \"%.*e\", genau, w);\n"
    "double d = strtod(e, NULL);\n"
    "if (einfach ? (float)d == (float)w : d == w) break;\n"
    "}\n"
    "const char* q = e;\n"
    "int vorzeichen = (*q == '-');\n"
    "if (vorzeichen) ++q;\n"
    "int k = 0;\n"
    "for (; *q != 'e'; ++q) if (*q != '.') z[k++] = *q;\n"
    "int x = atoi(q + 1);\n"
    "while (k > 1 && z[k - 1] == '0') --k;\n"
    "int m = 0;\n"
    "if (vorzeichen) b[m++] = '-';\n"
    "if (x < 0)\n"
    "{\n"
    "b[m++] = '0';\n"
    "b[m++] = '.';\n"
    "for (int i = 0; i < -x - 1; ++i) b[m++] = '0';\n"
    "for (int i = 0; i < k; ++i) b[m++] = z[i];\n"
    "}\n"
    "else\n"
    "{\n"
    "for (int i = 0; i <= x; ++i) b[m++] = i < k ? z[i] : '0';\n"
    "if (k > x + 1)\n"
    "{\n"
    "b[m++] = '.';\n"
    "for (int i = x + 1; i < k; ++i) b[m++] = z[i];\n"
    "}\n"
    "}\n"
    "b[m] = '\\0';\n"
    "}\n"
    "n = (long long)strlen(b);\n"
    "memcpy(p + 24, &n, 8);\n"
    "memcpy(p + 32, b, (size_t)n);\n"
    "}\n"
    "#include <stdint.h>\n"
    "#include <string.h>\n"
    "typedef struct { uint64_t lo, hi; } sss_u128;\n"
    "#define SSS_128_ADD 0\n"
    "#define SSS_128_SUB 1\n"
    "#define SSS_128_MUL 2\n"
    "#define SSS_128_DIV 3\n"
    "#define SSS_128_MOD 4\n"
    "#define SSS_128_SCHIEBEN_LINKS 5\n"
    "#define SSS_128_SCHIEBEN_RECHTS 6\n"
    "#define SSS_128_OK 0\n"
    "#define SSS_128_UEBERLAUF 1\n"
    "#define SSS_128_DIVISION_NULL 2\n"
    "#define SSS_128_MODULO_NULL 3\n"
    "static inline sss_u128 sss_128_neu(uint64_t lo, uint64_t hi) { sss_u128 r; r.lo = lo; r.hi = hi; return r; }\n"
    "static inline int sss_128_negativ(sss_u128 a) { return (int)(a.hi >> 63); }\n"
    "static inline int sss_128_null(sss_u128 a) { return a.lo == 0 && a.hi == 0; }\n"
    "static inline sss_u128 sss_128_add(sss_u128 a, sss_u128 b)\n"
    "{\n"
    "sss_u128 r = sss_128_neu(a.lo + b.lo, a.hi + b.hi);\n"
    "r.hi += r.lo < a.lo;\n"
    "return r;\n"
    "}\n"
    "static inline sss_u128 sss_128_sub(sss_u128 a, sss_u128 b)\n"
    "{\n"
    "return sss_128_neu(a.lo - b.lo, a.hi - b.hi - (a.lo < b.lo));\n"
    "}\n"
    "static inline sss_u128 sss_128_neg(sss_u128 a) { return sss_128_sub(sss_128_neu(0, 0), a); }\n"
    "static inline int sss_128_vergleich(sss_u128 a, sss_u128 b, int vorzeichen)\n"
    "{\n"
    "if (vorzeichen && sss_128_negativ(a) != sss_128_negativ(b)) return sss_128_negativ(a) ? -1 : 1;\n"
    "if (a.hi != b.hi) return a.hi < b.hi ? -1 : 1;\n"
    "if (a.lo != b.lo) return a.lo < b.lo ? -1 : 1;\n"
    "return 0;\n"
    "}\n"
    "static inline sss_u128 sss_128_links(sss_u128 a, unsigned n)\n"
    "{\n"
    "n &= 127;\n"
    "if (n == 0) return a;\n"
    "if (n >= 64) return sss_128_neu(0, a.lo << (n - 64));\n"
    "return sss_128_neu(a.lo << n, (a.hi << n) | (a.lo >> (64 - n)));\n"
    "}\n"
    "static inline sss_u128 sss_128_rechts(sss_u128 a, unsigned n, int vorzeichen)\n"
    "{\n"
    "uint64_t fuelle = vorzeichen && sss_128_negativ(a) ? ~0ULL : 0;\n"
    "n &= 127;\n"
    "if (n == 0) return a;\n"
    "if (n == 64) return sss_128_neu(a.hi, fuelle);\n"
    "if (n > 64) return sss_128_neu((a.hi >> (n - 64)) | (fuelle << (128 - n)), fuelle);\n"
    "return sss_128_neu((a.lo >> n) | (a.hi << (64 - n)), (a.hi >> n) | (fuelle << (64 - n)));\n"
    "}\n"
    "static inline sss_u128 sss_128_mul64(uint64_t a, uint64_t b)\n"
    "{\n"
    "uint64_t a0 = a & 0xFFFFFFFFULL, a1 = a >> 32, b0 = b & 0xFFFFFFFFULL, b1 = b >> 32;\n"
    "uint64_t p00 = a0 * b0, p01 = a0 * b1, p10 = a1 * b0, p11 = a1 * b1;\n"
    "uint64_t mitte = (p00 >> 32) + (p01 & 0xFFFFFFFFULL) + (p10 & 0xFFFFFFFFULL);\n"
    "return sss_128_neu((p00 & 0xFFFFFFFFULL) | (mitte << 32), p11 + (p01 >> 32) + (p10 >> 32) + (mitte >> 32));\n"
    "}\n"
    "static inline sss_u128 sss_128_mul(sss_u128 a, sss_u128 b, int* ueberlauf)\n"
    "{\n"
    "sss_u128 r = sss_128_mul64(a.lo, b.lo);\n"
    "sss_u128 k1 = sss_128_mul64(a.hi, b.lo);\n"
    "sss_u128 k2 = sss_128_mul64(a.lo, b.hi);\n"
    "uint64_t h1 = r.hi + k1.lo;\n"
    "uint64_t h2 = h1 + k2.lo;\n"
    "*ueberlauf = (a.hi != 0 && b.hi != 0) || k1.hi != 0 || k2.hi != 0 || h1 < r.hi || h2 < h1;\n"
    "r.hi = h2;\n"
    "return r;\n"
    "}\n"
    "static inline void sss_128_teilen(sss_u128 a, sss_u128 b, sss_u128* quotient, sss_u128* rest)\n"
    "{\n"
    "sss_u128 q = sss_128_neu(0, 0), r = sss_128_neu(0, 0);\n"
    "for (int i = 127; i >= 0; --i)\n"
    "{\n"
    "int uebertrag = sss_128_negativ(r);\n"
    "r = sss_128_links(r, 1);\n"
    "r.lo |= (i >= 64 ? a.hi >> (i - 64) : a.lo >> i) & 1;\n"
    "if (uebertrag || sss_128_vergleich(r, b, 0) >= 0)\n"
    "{\n"
    "r = sss_128_sub(r, b);\n"
    "if (i >= 64) q.hi |= 1ULL << (i - 64);\n"
    "else q.lo |= 1ULL << i;\n"
    "}\n"
    "}\n"
    "*quotient = q;\n"
    "*rest = r;\n"
    "}\n"
    "static inline int sss_128_rechnen(int op, sss_u128* ziel, sss_u128 a, sss_u128 b, int vorzeichen, int pruefen)\n"
    "{\n"
    "sss_u128 r = sss_128_neu(0, 0);\n"
    "int ueberlauf = 0;\n"
    "switch (op)\n"
    "{\n"
    "case SSS_128_ADD:\n"
    "r = sss_128_add(a, b);\n"
    "ueberlauf = vorzeichen\n"
    "? sss_128_negativ(a) == sss_128_negativ(b) && sss_128_negativ(r) != sss_128_negativ(a)\n"
    ": sss_128_vergleich(r, a, 0) < 0;\n"
    "break;\n"
    "case SSS_128_SUB:\n"
    "r = sss_128_sub(a, b);\n"
    "ueberlauf = vorzeichen\n"
    "? sss_128_negativ(a) != sss_128_negativ(b) && sss_128_negativ(r) != sss_128_negativ(a)\n"
    ": sss_128_vergleich(a, b, 0) < 0;\n"
    "break;\n"
    "case SSS_128_MUL:\n"
    "{\n"
    "if (!vorzeichen)\n"
    "{\n"
    "r = sss_128_mul(a, b, &ueberlauf);\n"
    "break;\n"
    "}\n"
    "int negativ = sss_128_negativ(a) != sss_128_negativ(b);\n"
    "r = sss_128_mul(sss_128_negativ(a) ? sss_128_neg(a) : a, sss_128_negativ(b) ? sss_128_neg(b) : b, &ueberlauf);\n"
    "if (sss_128_negativ(r) && !(negativ && r.lo == 0 && r.hi == (1ULL << 63))) ueberlauf = 1;\n"
    "if (negativ) r = sss_128_neg(r);\n"
    "} break;\n"
    "case SSS_128_DIV:\n"
    "case SSS_128_MOD:\n"
    "{\n"
    "if (sss_128_null(b)) return op == SSS_128_DIV ? SSS_128_DIVISION_NULL : SSS_128_MODULO_NULL;\n"
    "int na = vorzeichen && sss_128_negativ(a);\n"
    "int nb = vorzeichen && sss_128_negativ(b);\n"
    "sss_u128 q, rest;\n"
    "sss_128_teilen(na ? sss_128_neg(a) : a, nb ? sss_128_neg(b) : b, &q, &rest);\n"
    "if (op == SSS_128_DIV)\n"
    "{\n"
    "ueberlauf = vorzeichen && na == nb && sss_128_negativ(q);\n"
    "r = na != nb ? sss_128_neg(q) : q;\n"
    "}\n"
    "else\n"
    "{\n"
    "r = na ? sss_128_neg(rest) : rest;\n"
    "}\n"
    "} break;\n"
    "case SSS_128_SCHIEBEN_LINKS: r = sss_128_links(a, (unsigned)b.lo); break;\n"
    "case SSS_128_SCHIEBEN_RECHTS: r = sss_128_rechts(a, (unsigned)b.lo, vorzeichen); break;\n"
    "default: break;\n"
    "}\n"
    "if (pruefen && ueberlauf) return SSS_128_UEBERLAUF;\n"
    "*ziel = r;\n"
    "return SSS_128_OK;\n"
    "}\n"
    "static inline double sss_128_nach_double(sss_u128 a, int vorzeichen)\n"
    "{\n"
    "int negativ = vorzeichen && sss_128_negativ(a);\n"
    "if (negativ) a = sss_128_neg(a);\n"
    "double r = (double)a.hi * 18446744073709551616.0 + (double)a.lo;\n"
    "return negativ ? -r : r;\n"
    "}\n"
    "static inline sss_u128 sss_128_von_double(double d, int vorzeichen)\n"
    "{\n"
    "if (d != d) return sss_128_neu(0, 0);\n"
    "int negativ = d < 0;\n"
    "if (negativ) d = -d;\n"
    "if (negativ && !vorzeichen) return sss_128_neu(0, 0);\n"
    "double grenze = vorzeichen ? 170141183460469231731687303715884105728.0 : 340282366920938463463374607431768211456.0;\n"
    "if (d >= grenze)\n"
    "{\n"
    "if (!vorzeichen) return sss_128_neu(~0ULL, ~0ULL);\n"
    "return negativ ? sss_128_neu(0, 1ULL << 63) : sss_128_neu(~0ULL, ~0ULL >> 1);\n"
    "}\n"
    "uint64_t hi = (uint64_t)(d / 18446744073709551616.0);\n"
    "uint64_t lo = (uint64_t)(d - (double)hi * 18446744073709551616.0);\n"
    "sss_u128 r = sss_128_neu(lo, hi);\n"
    "return negativ ? sss_128_neg(r) : r;\n"
    "}\n"
    "static inline void sss_128_text(char* puffer, sss_u128 a, int vorzeichen)\n"
    "{\n"
    "char ziffern[40];\n"
    "int n = 0, m = 0;\n"
    "if (vorzeichen && sss_128_negativ(a))\n"
    "{\n"
    "a = sss_128_neg(a);\n"
    "puffer[m++] = '-';\n"
    "}\n"
    "do\n"
    "{\n"
    "sss_u128 q, rest;\n"
    "sss_128_teilen(a, sss_128_neu(10, 0), &q, &rest);\n"
    "ziffern[n++] = (char)('0' + rest.lo);\n"
    "a = q;\n"
    "} while (!sss_128_null(a));\n"
    "while (n > 0) puffer[m++] = ziffern[--n];\n"
    "puffer[m] = '\\0';\n"
    "}\n"
    "void\n"
    "sss_rt_128_rechnen(int64_t art, sss_u128* ziel, const sss_u128* a, const sss_u128* b)\n"
    "{\n"
    "int status = sss_128_rechnen((int)(art & 255), ziel, *a, *b, (int)((art >> 8) & 1), (int)((art >> 9) & 1));\n"
    "if (status != SSS_128_OK) sss_rt_panik_grund(status);\n"
    "}\n"
    "int64_t\n"
    "sss_rt_128_versuchen(int64_t art, sss_u128* ziel, const sss_u128* a, const sss_u128* b)\n"
    "{\n"
    "return sss_128_rechnen((int)(art & 255), ziel, *a, *b, (int)((art >> 8) & 1), (int)((art >> 9) & 1));\n"
    "}\n"
    "double\n"
    "sss_rt_128_nach_d64(const sss_u128* a, int64_t vorzeichen)\n"
    "{\n"
    "return sss_128_nach_double(*a, (int)vorzeichen);\n"
    "}\n"
    "void\n"
    "sss_rt_128_von_d64(int64_t bits, sss_u128* ziel, int64_t vorzeichen)\n"
    "{\n"
    "double d;\n"
    "memcpy(&d, &bits, 8);\n"
    "*ziel = sss_128_von_double(d, (int)vorzeichen);\n"
    "}\n"
    "void sss_rt_ausgabe_teil_128(const sss_u128* a, int64_t vorzeichen){ char text[48]; sss_128_text(text, *a, (int)vorzeichen); fputs(text, stdout); }\n"
    "void sss_rt_ausgabe_128(const sss_u128* a, int64_t vorzeichen){ sss_rt_ausgabe_anfang(); sss_rt_ausgabe_teil_128(a, vorzeichen); sss_rt_ausgabe_ende(); }\n"
    "void sss_rt_ausgabe_teil_bool(int64_t w){ fputs(w ? \"wahr\" : \"unwahr\", stdout); }\n"
    "void sss_rt_ausgabe_bool(int64_t w){ sss_rt_ausgabe_anfang(); sss_rt_ausgabe_teil_bool(w); sss_rt_ausgabe_ende(); }\n"
    "typedef struct { const char* daten; int64_t laenge; } sss_rt_text_t;\n"
    "void sss_rt_ausgabe_roh_text(const sss_rt_text_t* t){\n"
    "  if(t && t->laenge>0 && t->daten) fwrite(t->daten, 1, (size_t)t->laenge, stdout);\n"
    "}\n"
    "void sss_rt_ausgabe_teil_text(const sss_rt_text_t* t){\n"
    "  fwrite(\"\\xC2\\xBB\", 1, 2, stdout);\n"
    "  if(t && t->laenge>0 && t->daten){\n"
    "    const char* d=t->daten; int64_t n=t->laenge, st=0;\n"
    "    for(int64_t i=0; i<n; ++i){\n"
    "      const char* er=NULL;\n"
    "      switch(d[i]){ case '\\n': er=\"\\\\n\"; break; case '\\r': er=\"\\\\r\"; break; case '\\t': er=\"\\\\t\"; break; case '\\0': er=\"\\\\0\"; break; case '\\\\': er=\"\\\\\\\\\"; break; default: break; }\n"
    "      if(er){ if(i>st) fwrite(d+st, 1, (size_t)(i-st), stdout); fwrite(er, 1, 2, stdout); st=i+1; }\n"
    "    }\n"
    "    if(n>st) fwrite(d+st, 1, (size_t)(n-st), stdout);\n"
    "  }\n"
    "  fwrite(\"\\xC2\\xAB\", 1, 2, stdout);\n"
    "}\n"
    "void sss_rt_ausgabe_text(const sss_rt_text_t* t){ sss_rt_ausgabe_anfang(); sss_rt_ausgabe_teil_text(t); sss_rt_ausgabe_ende(); }\n"
    "void sss_rt_panik_text(const sss_rt_text_t* t){\n"
    "  fflush(stdout); fprintf(stderr, \"Laufzeitfehler: %.*s\\n\", (int)t->laenge, t->laenge>0 ? t->daten : \"\"); fflush(stderr); exit(1);\n"
    "}\n"
    "void sss_rt_protokoll_zeile(const sss_rt_text_t* s, const sss_rt_text_t* t){\n"
    "  fflush(stdout); fprintf(stderr, \"%.*s: %.*s\\n\", (int)s->laenge, s->laenge>0 ? s->daten : \"\", (int)t->laenge, t->laenge>0 ? t->daten : \"\"); fflush(stderr);\n"
    "}\n"
    "int64_t sss_rt_text_vergleich(const sss_rt_text_t* a, const sss_rt_text_t* b){\n"
    "  int64_t la=a->laenge, lb=b->laenge, n=la<lb?la:lb;\n"
    "  int v = n>0 ? memcmp(a->daten, b->daten, (size_t)n) : 0;\n"
    "  if(v!=0) return v<0?-1:1;\n"
    "  return (la>lb)-(la<lb);\n"
    "}\n"
    // Fäden: aus q/rt/sss_rt.c übernommen (Abschnitt »Fäden«)
    "#if defined(_WIN32) || defined(WIN32)\n"
    "#include <process.h>\n"
    "typedef uintptr_t sss_faden_os_kennung_t;\n"
    "static SRWLOCK sss_faden_sperre = SRWLOCK_INIT;\n"
    "#define SSS_FADEN_SPERREN()    AcquireSRWLockExclusive(&sss_faden_sperre)\n"
    "#define SSS_FADEN_ENTSPERREN() ReleaseSRWLockExclusive(&sss_faden_sperre)\n"
    "#else\n"
    "#include <pthread.h>\n"
    "typedef pthread_t sss_faden_os_kennung_t;\n"
    "static pthread_mutex_t sss_faden_sperre = PTHREAD_MUTEX_INITIALIZER;\n"
    "#define SSS_FADEN_SPERREN()    pthread_mutex_lock(&sss_faden_sperre)\n"
    "#define SSS_FADEN_ENTSPERREN() pthread_mutex_unlock(&sss_faden_sperre)\n"
    "#endif\n"
    "extern void sss_faden_schale(void* routine, void* daten, void* umgebung);\n"
    "enum { SSS_FADEN_OFFEN = 1, SSS_FADEN_WIRD_ERWARTET, SSS_FADEN_LOSGELÖST, SSS_FADEN_BEENDET };\n"
    "typedef struct sss_faden_t\n"
    "{\n"
    "    void* routine;\n"
    "    void* daten;\n"
    "    uint8_t* umgebung;\n"
    "    uint8_t* stapel;\n"
    "    uint64_t stapel_größe;\n"
    "    int64_t kennung;\n"
    "    int64_t starter;\n"
    "    int zustand;\n"
    "    int fertig;\n"
    "    sss_faden_os_kennung_t os_kennung;\n"
    "} sss_faden_t;\n"
    "static sss_faden_t** sss_fäden = NULL;\n"
    "static int64_t sss_fäden_anzahl = 0;\n"
    "static int64_t sss_fäden_platz = 0;\n"
    "static uint32_t sss_nächster_faden_index = 1;\n"
    "static _Thread_local int64_t sss_eigene_kennung = 0;\n"
    "static uint64_t sss_umgebung_größe = 64;\n"
    "static void\n"
    "sss_faden_panik(const char* meldung)\n"
    "{\n"
    "    fprintf(stderr, \"Laufzeitfehler: %s\\n\", meldung);\n"
    "    fflush(stderr);\n"
    "    exit(1);\n"
    "}\n"
    "void\n"
    "sss_rt_faden_vorbereiten(int64_t umgebung_größe)\n"
    "{\n"
    "    sss_umgebung_größe = umgebung_größe > 0 ? (uint64_t)umgebung_größe : 64;\n"
    "}\n"
    "static void\n"
    "sss_faden_abräumen(sss_faden_t* faden)\n"
    "{\n"
    "    faden->zustand = SSS_FADEN_BEENDET;\n"
    "    free(faden->stapel);\n"
    "    free(faden->umgebung);\n"
    "    faden->stapel = NULL;\n"
    "    faden->umgebung = NULL;\n"
    "}\n"
    "static void\n"
    "sss_faden_laufen(sss_faden_t* faden)\n"
    "{\n"
    "    sss_eigene_kennung = faden->kennung;\n"
    "    sss_a = faden->stapel;\n"
    "    sss_cap = faden->stapel_größe;\n"
    "    sss_sp = 16;\n"
    "    sss_umg = faden->umgebung;\n"
    "    sss_faden_schale(faden->routine, faden->daten, faden->umgebung);\n"
    "    sss_a = NULL;\n"
    "    sss_cap = 0;\n"
    "\n"
    "    SSS_FADEN_SPERREN();\n"
    "    faden->fertig = 1;\n"
    "    if (faden->zustand == SSS_FADEN_LOSGELÖST) sss_faden_abräumen(faden);\n"
    "    SSS_FADEN_ENTSPERREN();\n"
    "}\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "static unsigned __stdcall\n"
    "sss_faden_einstieg(void* argument)\n"
    "{\n"
    "    sss_faden_laufen((sss_faden_t*)argument);\n"
    "    return 0;\n"
    "}\n"
    "#else\n"
    "static void*\n"
    "sss_faden_einstieg(void* argument)\n"
    "{\n"
    "    sss_faden_laufen((sss_faden_t*)argument);\n"
    "    return NULL;\n"
    "}\n"
    "#endif\n"
    "static int\n"
    "sss_faden_erzeugen(sss_faden_t* faden, uint64_t größe)\n"
    "{\n"
    "    uint64_t system = größe < 256 * 1024 ? 256 * 1024 : größe;\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "    if (system > 0x7FFFFFFFu) return 0;\n"
    "    faden->os_kennung = _beginthreadex(NULL, (unsigned)system, sss_faden_einstieg, faden,\n"
    "        STACK_SIZE_PARAM_IS_A_RESERVATION, NULL);\n"
    "    return faden->os_kennung != 0;\n"
    "#else\n"
    "    pthread_attr_t merkmale;\n"
    "    if (pthread_attr_init(&merkmale) != 0) return 0;\n"
    "    int gut = pthread_attr_setstacksize(&merkmale, (size_t)system) == 0 &&\n"
    "        pthread_create(&faden->os_kennung, &merkmale, sss_faden_einstieg, faden) == 0;\n"
    "    pthread_attr_destroy(&merkmale);\n"
    "    return gut;\n"
    "#endif\n"
    "}\n"
    "int64_t\n"
    "sss_rt_faden_starten(void* routine, void* daten, uint64_t stapel_größe, const void* umgebung)\n"
    "{\n"
    "    if (routine == NULL) sss_faden_panik(\"Faden mit leerem Routinenwert gestartet\");\n"
    "    uint64_t größe = stapel_größe < 4096 ? 4096 : stapel_größe;\n"
    "    sss_faden_t* faden = (sss_faden_t*)calloc(1, sizeof(sss_faden_t));\n"
    "    if (faden == NULL) return 0;\n"
    "    faden->routine = routine;\n"
    "    faden->daten = daten;\n"
    "    faden->stapel_größe = größe;\n"
    "    faden->stapel = größe <= (uint64_t)INT32_MAX ? (uint8_t*)calloc(1, (size_t)größe) : NULL;\n"
    "    faden->umgebung = (uint8_t*)calloc(1, (size_t)sss_umgebung_größe);\n"
    "    int64_t kennung = 0;\n"
    "    SSS_FADEN_SPERREN();\n"
    "    if (faden->stapel != NULL && faden->umgebung != NULL && sss_fäden_anzahl == sss_fäden_platz)\n"
    "    {\n"
    "        int64_t platz = sss_fäden_platz > 0 ? sss_fäden_platz * 2 : 16;\n"
    "        sss_faden_t** mehr = (sss_faden_t**)realloc(sss_fäden, (size_t)platz * sizeof(sss_faden_t*));\n"
    "        if (mehr != NULL)\n"
    "        {\n"
    "            sss_fäden = mehr;\n"
    "            sss_fäden_platz = platz;\n"
    "        }\n"
    "    }\n"
    "    if (faden->stapel != NULL && faden->umgebung != NULL && sss_fäden_anzahl < sss_fäden_platz)\n"
    "    {\n"
    "        memcpy(faden->umgebung, umgebung, (size_t)sss_umgebung_größe);\n"
    "        faden->kennung = sss_fäden_anzahl + 1;\n"
    "        faden->starter = sss_eigene_kennung;\n"
    "        uint32_t index = sss_nächster_faden_index;\n"
    "        memcpy(faden->umgebung, &index, sizeof(index));\n"
    "        faden->zustand = SSS_FADEN_OFFEN;\n"
    "        if (sss_faden_erzeugen(faden, größe))\n"
    "        {\n"
    "            sss_nächster_faden_index += 1;\n"
    "            sss_fäden[sss_fäden_anzahl++] = faden;\n"
    "            kennung = faden->kennung;\n"
    "        }\n"
    "    }\n"
    "    SSS_FADEN_ENTSPERREN();\n"
    "    if (kennung == 0)\n"
    "    {\n"
    "        free(faden->stapel);\n"
    "        free(faden->umgebung);\n"
    "        free(faden);\n"
    "    }\n"
    "    return kennung;\n"
    "}\n"
    "void\n"
    "sss_rt_faden_warten(int64_t kennung)\n"
    "{\n"
    "    SSS_FADEN_SPERREN();\n"
    "    sss_faden_t* faden = (kennung > 0 && kennung <= sss_fäden_anzahl) ? sss_fäden[kennung - 1] : NULL;\n"
    "    int zustand = faden != NULL ? faden->zustand : 0;\n"
    "    if (zustand == SSS_FADEN_OFFEN && kennung != sss_eigene_kennung) faden->zustand = SSS_FADEN_WIRD_ERWARTET;\n"
    "    SSS_FADEN_ENTSPERREN();\n"
    "    if (faden == NULL) sss_faden_panik(\"Warten auf einen Faden, der nie gestartet wurde\");\n"
    "    if (kennung == sss_eigene_kennung) sss_faden_panik(\"Ein Faden kann nicht auf sich selbst warten\");\n"
    "    if (zustand == SSS_FADEN_LOSGELÖST) sss_faden_panik(\"Warten auf einen losgelösten Faden\");\n"
    "    if (zustand != SSS_FADEN_OFFEN) sss_faden_panik(\"Auf diesen Faden wurde schon gewartet\");\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "    WaitForSingleObject((HANDLE)faden->os_kennung, INFINITE);\n"
    "    CloseHandle((HANDLE)faden->os_kennung);\n"
    "#else\n"
    "    pthread_join(faden->os_kennung, NULL);\n"
    "#endif\n"
    "    SSS_FADEN_SPERREN();\n"
    "    sss_faden_abräumen(faden);\n"
    "    SSS_FADEN_ENTSPERREN();\n"
    "}\n"
    "void\n"
    "sss_rt_faden_loslösen(int64_t kennung)\n"
    "{\n"
    "    SSS_FADEN_SPERREN();\n"
    "    sss_faden_t* faden = (kennung > 0 && kennung <= sss_fäden_anzahl) ? sss_fäden[kennung - 1] : NULL;\n"
    "    int gut = faden != NULL && faden->zustand == SSS_FADEN_OFFEN;\n"
    "    if (gut)\n"
    "    {\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "        CloseHandle((HANDLE)faden->os_kennung);\n"
    "#else\n"
    "        pthread_detach(faden->os_kennung);\n"
    "#endif\n"
    "        faden->zustand = SSS_FADEN_LOSGELÖST;\n"
    "        if (faden->fertig) sss_faden_abräumen(faden);\n"
    "    }\n"
    "    SSS_FADEN_ENTSPERREN();\n"
    "    if (faden == NULL) sss_faden_panik(\"Loslösen eines Fadens, der nie gestartet wurde\");\n"
    "    if (!gut) sss_faden_panik(\"Dieser Faden ist schon losgelöst, oder es wurde auf ihn gewartet\");\n"
    "}\n"
    "#if !defined(SSS_RT_BIBLIOTHEK)\n"
    "static int\n"
    "sss_faden_gehört_losgelöstem(const sss_faden_t* faden)\n"
    "{\n"
    "    while (faden->zustand != SSS_FADEN_LOSGELÖST)\n"
    "    {\n"
    "        if (faden->starter == 0) return 0;\n"
    "        faden = sss_fäden[faden->starter - 1];\n"
    "    }\n"
    "    return 1;\n"
    "}\n"
    "static void\n"
    "sss_faden_abschluss(int64_t ergebnis)\n"
    "{\n"
    "    SSS_FADEN_SPERREN();\n"
    "    int offen = 0;\n"
    "    int losgelöst = 0;\n"
    "    for (int64_t i = 0; i < sss_fäden_anzahl; ++i)\n"
    "    {\n"
    "        int gehört = sss_faden_gehört_losgelöstem(sss_fäden[i]);\n"
    "        losgelöst = losgelöst || gehört;\n"
    "        offen = offen || (sss_fäden[i]->zustand != SSS_FADEN_BEENDET && !gehört);\n"
    "    }\n"
    "    SSS_FADEN_ENTSPERREN();\n"
    "    if (offen)\n"
    "    {\n"
    "        fflush(stdout);\n"
    "        sss_faden_panik(\"Das Programm endet, ohne auf alle Fäden gewartet zu haben\");\n"
    "    }\n"
    "    if (losgelöst)\n"
    "    {\n"
    "        fflush(stdout);\n"
    "        fflush(stderr);\n"
    "        _Exit((int)ergebnis);\n"
    "    }\n"
    "    for (int64_t i = 0; i < sss_fäden_anzahl; ++i)\n"
    "    {\n"
    "        free(sss_fäden[i]);\n"
    "    }\n"
    "    free(sss_fäden);\n"
    "}\n"
    "#endif\n"
    // Export-Laufzeit: aus q/rt/sss_rt.c übernommen (Abschnitt »Export-Laufzeit«)
    "typedef struct sss_rt_modul_t\n"
    "{\n"
    "    int64_t umgebung_größe;\n"
    "    const char* const* texte_daten;\n"
    "    const int64_t* texte_längen;\n"
    "    int64_t texte_anzahl;\n"
    "    void (*init_routine)(void* umgebung);\n"
    "} sss_rt_modul_t;\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "static SRWLOCK sss_export_sperre = SRWLOCK_INIT;\n"
    "#define SSS_EXPORT_SPERREN()    AcquireSRWLockExclusive(&sss_export_sperre)\n"
    "#define SSS_EXPORT_ENTSPERREN() ReleaseSRWLockExclusive(&sss_export_sperre)\n"
    "static DWORD sss_fls_slot = FLS_OUT_OF_INDEXES;\n"
    "static int sss_fls_bereit = 0;\n"
    "static _Thread_local int sss_rt_fremdfaden_besitzt = 0;\n"
    "static volatile LONG64 sss_fremdfäden_aktiv = 0;\n"
    "#else\n"
    "static pthread_mutex_t sss_export_sperre = PTHREAD_MUTEX_INITIALIZER;\n"
    "#define SSS_EXPORT_SPERREN()    pthread_mutex_lock(&sss_export_sperre)\n"
    "#define SSS_EXPORT_ENTSPERREN() pthread_mutex_unlock(&sss_export_sperre)\n"
    "static pthread_key_t sss_fremdfaden_schlüssel;\n"
    "static int sss_fremdfaden_schlüssel_bereit = 0;\n"
    "static int64_t sss_fremdfäden_aktiv = 0;\n"
    "#endif\n"
    "static int sss_modul_initialisiert = 0;\n"
    "static uint8_t* sss_basis_umgebung = NULL;\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "static void WINAPI\n"
    "sss_fls_destruktor(void* daten)\n"
    "{\n"
    "    if (daten == NULL) return;\n"
    "    if (daten == (void*)sss_a)\n"
    "    {\n"
    "        sss_a = NULL; sss_cap = 0; sss_sp = 0;\n"
    "        sss_umg = NULL; sss_umg_gemerkt = NULL; sss_rt_fremdfaden_besitzt = 0;\n"
    "    }\n"
    "    InterlockedDecrement64(&sss_fremdfäden_aktiv);\n"
    "    free(daten);\n"
    "}\n"
    "#else\n"
    "static void\n"
    "sss_fremdfaden_destruktor(void* daten)\n"
    "{\n"
    "    if (daten == NULL) return;\n"
    "    if (daten == (void*)sss_a)\n"
    "    {\n"
    "        sss_a = NULL; sss_cap = 0; sss_sp = 0;\n"
    "        sss_umg = NULL; sss_umg_gemerkt = NULL;\n"
    "    }\n"
    "    __atomic_sub_fetch(&sss_fremdfäden_aktiv, 1, __ATOMIC_RELEASE);\n"
    "    free(daten);\n"
    "}\n"
    "#endif\n"
    "static void\n"
    "sss_fremdfaden_schlüssel_sicherstellen(void)\n"
    "{\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "    if (!sss_fls_bereit) { sss_fls_slot = FlsAlloc(sss_fls_destruktor); sss_fls_bereit = 1; }\n"
    "#else\n"
    "    if (!sss_fremdfaden_schlüssel_bereit)\n"
    "    {\n"
    "        if (pthread_key_create(&sss_fremdfaden_schlüssel, sss_fremdfaden_destruktor) == 0) sss_fremdfaden_schlüssel_bereit = 1;\n"
    "    }\n"
    "#endif\n"
    "}\n"
    "static void\n"
    "sss_basis_umgebung_speichern(const void* quelle)\n"
    "{\n"
    "    uint64_t gr = sss_umgebung_größe > 0 ? sss_umgebung_größe : 64ULL;\n"
    "    if (sss_basis_umgebung == NULL)\n"
    "    {\n"
    "        sss_basis_umgebung = (uint8_t*)calloc(1, (size_t)gr);\n"
    "        if (sss_basis_umgebung == NULL) sss_rt_panik_grund(4);\n"
    "    }\n"
    "    if (quelle != NULL) memcpy(sss_basis_umgebung, quelle, (size_t)gr);\n"
    "    uint32_t null_index = 0;\n"
    "    memcpy(sss_basis_umgebung, &null_index, sizeof(null_index));\n"
    "}\n"
    "static uint32_t\n"
    "sss_faden_index_ziehen(void)\n"
    "{\n"
    "    SSS_FADEN_SPERREN();\n"
    "    uint32_t index = sss_nächster_faden_index++;\n"
    "    SSS_FADEN_ENTSPERREN();\n"
    "    return index;\n"
    "}\n"
    "static void\n"
    "sss_fremdfaden_arena_anlegen(uint32_t faden_index, const void* basis)\n"
    "{\n"
    "    uint64_t kap = SSS_RT_ARENA_CAP;\n"
    "    uint8_t* arena = (uint8_t*)calloc(1, (size_t)kap);\n"
    "    if (arena == NULL) sss_rt_panik_grund(4);\n"
    "    uint64_t umg_gr = sss_umgebung_größe > 0 ? sss_umgebung_größe : 64ULL;\n"
    "    uint64_t umg_adr = sss_al(16ULL, 8ULL);\n"
    "    if (umg_adr + umg_gr > kap) { free(arena); sss_rt_panik_grund(4); }\n"
    "    uint8_t* umg = arena + umg_adr;\n"
    "    if (basis != NULL) memcpy(umg, basis, (size_t)umg_gr);\n"
    "    memcpy(umg, &faden_index, sizeof(faden_index));\n"
    "    sss_a = arena; sss_cap = kap; sss_sp = sss_al(umg_adr + umg_gr, 16ULL);\n"
    "    sss_umg = umg; sss_umg_gemerkt = NULL; memset(sss_erg, 0, sizeof(sss_erg)); sss_eigene_kennung = 0;\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "    sss_rt_fremdfaden_besitzt = 1;\n"
    "    InterlockedIncrement64(&sss_fremdfäden_aktiv);\n"
    "#else\n"
    "    __atomic_add_fetch(&sss_fremdfäden_aktiv, 1, __ATOMIC_RELEASE);\n"
    "#endif\n"
    "}\n"
    "static void\n"
    "sss_fremdfaden_hook_registrieren(void)\n"
    "{\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "    if (sss_fls_slot != FLS_OUT_OF_INDEXES) FlsSetValue(sss_fls_slot, sss_a);\n"
    "#else\n"
    "    if (sss_fremdfaden_schlüssel_bereit) pthread_setspecific(sss_fremdfaden_schlüssel, sss_a);\n"
    "#endif\n"
    "}\n"
    "void*\n"
    "sss_rt_export_betreten(const sss_rt_modul_t* modul)\n"
    "{\n"
    "    if (sss_a != NULL) return sss_umg;\n"
    "    SSS_EXPORT_SPERREN();\n"
    "    if (!sss_modul_initialisiert)\n"
    "    {\n"
    "        if (modul == NULL) { SSS_EXPORT_ENTSPERREN(); sss_faden_panik(\"Export ohne Modulbeschreibung aufgerufen\"); }\n"
    "        sss_td = modul->texte_daten; sss_tl = modul->texte_längen; sss_ta = modul->texte_anzahl;\n"
    "        sss_umgebung_größe = modul->umgebung_größe > 0 ? (uint64_t)modul->umgebung_größe : 64ULL;\n"
    "        sss_fremdfaden_schlüssel_sicherstellen();\n"
    "        sss_fremdfaden_arena_anlegen(0, NULL);\n"
    "        if (modul->init_routine != NULL) modul->init_routine(sss_umg);\n"
    "        sss_basis_umgebung_speichern(sss_umg);\n"
    "        sss_modul_initialisiert = 1;\n"
    "        SSS_EXPORT_ENTSPERREN();\n"
    "        sss_fremdfaden_hook_registrieren();\n"
    "        return sss_umg;\n"
    "    }\n"
    "    SSS_EXPORT_ENTSPERREN();\n"
    "    uint32_t index = sss_faden_index_ziehen();\n"
    "    sss_fremdfaden_arena_anlegen(index, sss_basis_umgebung);\n"
    "    sss_fremdfaden_hook_registrieren();\n"
    "    return sss_umg;\n"
    "}\n"
    "void\n"
    "sss_rt_modul_bereit(void)\n"
    "{\n"
    "    SSS_EXPORT_SPERREN();\n"
    "    if (!sss_modul_initialisiert)\n"
    "    {\n"
    "        sss_fremdfaden_schlüssel_sicherstellen();\n"
    "        if (sss_umg != NULL) sss_basis_umgebung_speichern(sss_umg);\n"
    "        sss_modul_initialisiert = 1;\n"
    "    }\n"
    "    SSS_EXPORT_ENTSPERREN();\n"
    "}\n"
    "int64_t\n"
    "sss_rt_fremdfäden_aktiv(void)\n"
    "{\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "    return (int64_t)InterlockedCompareExchange64(&sss_fremdfäden_aktiv, 0, 0);\n"
    "#else\n"
    "    return __atomic_load_n(&sss_fremdfäden_aktiv, __ATOMIC_ACQUIRE);\n"
    "#endif\n"
    "}\n"
    "#if (defined(_WIN32) || defined(WIN32)) && defined(SSS_RT_BIBLIOTHEK) && !defined(SSS_RT_OHNE_DLLMAIN)\n"
    "BOOL WINAPI\n"
    "DllMain(HINSTANCE instanz, DWORD grund, LPVOID reserviert)\n"
    "{\n"
    "    (void)instanz;\n"
    "    if (grund == DLL_THREAD_DETACH)\n"
    "    {\n"
    "        if (sss_rt_fremdfaden_besitzt)\n"
    "        {\n"
    "            uint8_t* arena = sss_a;\n"
    "            sss_a = NULL; sss_cap = 0; sss_sp = 0;\n"
    "            sss_umg = NULL; sss_umg_gemerkt = NULL; sss_rt_fremdfaden_besitzt = 0;\n"
    "            if (sss_fls_slot != FLS_OUT_OF_INDEXES) FlsSetValue(sss_fls_slot, NULL);\n"
    "            InterlockedDecrement64(&sss_fremdfäden_aktiv);\n"
    "            free(arena);\n"
    "        }\n"
    "    }\n"
    "    else if (grund == DLL_PROCESS_DETACH && reserviert == NULL)\n"
    "    {\n"
    "        if (sss_fls_slot != FLS_OUT_OF_INDEXES) { DWORD slot = sss_fls_slot; sss_fls_slot = FLS_OUT_OF_INDEXES; FlsFree(slot); }\n"
    "        free(sss_basis_umgebung); sss_basis_umgebung = NULL;\n"
    "    }\n"
    "    return TRUE;\n"
    "}\n"
    "#endif\n"
    "#if !defined(SSS_RT_BIBLIOTHEK)\n"
    "extern int64_t sss_einstieg(void);\n"
    "int main(int argc, char** argv){ (void)argc; (void)argv; int64_t r = sss_einstieg(); sss_faden_abschluss(r); fflush(stdout); if(sss_a){ free(sss_a); sss_a=NULL; } if(sss_basis_umgebung){ free(sss_basis_umgebung); sss_basis_umgebung=NULL; } return (int)r; }\n"
    "#endif\n";

#if defined(_WIN32) || defined(WIN32)
static w32
x64_win32_vcvars_suchen(BIS_betriebssystem_t* bs, char* ziel, g64 ziel_größe)
{
    static const char* basis_pfade[] = {
        "C:/Program Files/Microsoft Visual Studio",
        "C:/Program Files (x86)/Microsoft Visual Studio",
    };
    static const char* versionen[] = { "18", "2022", "2019" };
    static const char* editionen[] = { "Community", "Professional", "Enterprise", "BuildTools", "Insiders", "Preview" };

    for (size_t bi = 0; bi < sizeof(basis_pfade) / sizeof(basis_pfade[0]); ++bi)
    {
        for (size_t vi = 0; vi < sizeof(versionen) / sizeof(versionen[0]); ++vi)
        {
            for (size_t ei = 0; ei < sizeof(editionen) / sizeof(editionen[0]); ++ei)
            {
                char kandidat[512];
                snprintf(kandidat, sizeof(kandidat), "%s/%s/%s/VC/Auxiliary/Build/vcvars64.bat",
                    basis_pfade[bi], versionen[vi], editionen[ei]);
                if (bis_bs_datei_existiert(bs, bis_text(kandidat)))
                {
                    if ((g64)strlen(kandidat) + 1 <= ziel_größe)
                    {
                        strcpy(ziel, kandidat);
                        return true;
                    }
                }
            }
        }
    }
    return false;
}
#endif

// Linker-Argument zu einer `#bibliothek`: erst neben der Quelldatei suchen, sonst dem Linker überlassen
static BIS_text_t
x64_bibliothek_argument(BIS_speicher_t* speicher, BIS_betriebssystem_t* bs, const SPF_ir_bibliothek_t* b, w32 ist_win64)
{
    if (bis_text_ist_gleich(b->name, bis_text("c")))
    {
        // Die C-Laufzeit bindet Clang selbst; unter Linux liegt die Mathematik in libm
        return bis_text(ist_win64 ? "" : "-lm");
    }

    g32 ordner = 0;
    for (g32 i = 0; i < b->quelldatei.größe; ++i)
    {
        if (b->quelldatei.daten[i] == '/' || b->quelldatei.daten[i] == '\\')
        {
            ordner = i + 1;
        }
    }
    w32 ist_pfad = false;
    for (g32 i = 0; i < b->name.größe; ++i)
    {
        ist_pfad = ist_pfad || b->name.daten[i] == '/' || b->name.daten[i] == '\\';
    }
    // Ein führendes "./" verhindert, dass ein Dateiname als Linker-Schalter gelesen wird
    const char* hier = ordner == 0 && !bis_bs_pfad_ist_absolut(b->name) ? "./" : "";
    g32 vor_ordner = bis_bs_pfad_ist_absolut(b->name) ? 0 : ordner;

    static const char* const muster_win[] = { "%s%.*s%.*s.lib", "%s%.*s%.*s" };
    static const char* const muster_unix[] = { "%s%.*slib%.*s.so", "%s%.*slib%.*s.a", "%s%.*s%.*s" };
    const char* const* muster = ist_win64 ? muster_win : muster_unix;
    g32 muster_anz = ist_win64 ? 2 : 3;

    char puffer[2048];
    for (g32 i = 0; i < muster_anz; ++i)
    {
        // Ohne Verzeichnisanteil zählt nur die ergänzte Form, mit Pfad auch der volle Dateiname
        if (i == muster_anz - 1 && !ist_pfad)
        {
            break;
        }
        snprintf(puffer, sizeof(puffer), muster[i], hier, (int)vor_ordner, b->quelldatei.daten,
            (int)b->name.größe, b->name.daten);
        if (bis_bs_datei_existiert(bs, bis_text(puffer)))
        {
            break;
        }
        puffer[0] = '\0';
    }
    if (!ist_pfad && puffer[0] == '\0')
    {
        snprintf(puffer, sizeof(puffer), "-l%.*s", (int)b->name.größe, b->name.daten);
    }
    else if (puffer[0] == '\0')
    {
        snprintf(puffer, sizeof(puffer), "%s%.*s%.*s", hier, (int)vor_ordner, b->quelldatei.daten,
            (int)b->name.größe, b->name.daten);
    }
    return x64_text_kopieren(speicher, puffer);
}

#if defined(_WIN32) || defined(WIN32)
static w32
x64_def_datei_schreiben(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    const SPF_ir_modul_t* modul,
    const char* def_pfad)
{
    BIS_SegmentFeld(char) puffer;
    bis_sf_init(&puffer);
    const char* kopf = "EXPORTS\r\n";
    for (const char* p = kopf; *p != '\0'; ++p) bis_sf_hinzufügen(speicher, &puffer, *p);

    n64 rout_anz = modul != NULL ? bis_sf_anzahl(&modul->routinen) : 0;
    for (n64 ri = 0; ri < rout_anz; ++ri)
    {
        SPF_ir_routine_t* r = bis_sf_element((BIS_SegmentFeld(SPF_ir_routine_t)*)&modul->routinen, ri);
        if (!r->ist_export || r->export_symbol.daten == NULL || r->export_symbol.größe <= 0)
        {
            continue;
        }
        const char* einr = "    ";
        for (const char* p = einr; *p != '\0'; ++p) bis_sf_hinzufügen(speicher, &puffer, *p);
        for (g32 k = 0; k < r->export_symbol.größe; ++k)
        {
            bis_sf_hinzufügen(speicher, &puffer, r->export_symbol.daten[k]);
        }
        bis_sf_hinzufügen(speicher, &puffer, '\r');
        bis_sf_hinzufügen(speicher, &puffer, '\n');
    }

    n64 gr = bis_sf_anzahl(&puffer);
    char* flach = (char*)speicher->Anfordern(speicher, (g64)(gr + 1));
    for (n64 i = 0; i < gr; ++i) flach[i] = bis_sf_wert(&puffer, i);
    flach[gr] = '\0';
    BIS_text_t txt = { .daten = flach, .größe = (g32)gr, .länge = 0 };
    return bis_bs_datei_schreiben(bs, bis_text((char*)def_pfad), txt);
}
#endif

static w32
x64_verknüpfen_kern(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    const SPF_x64_artefakt_t* artefakt,
    BIS_text_t ausgabe_pfad,
    w32 als_bib,
    SPF_diagnostik_t* diagnostik)
{
    if (speicher == NULL || bs == NULL || artefakt == NULL ||
        ausgabe_pfad.daten == NULL || ausgabe_pfad.größe <= 0)
    {
        return false;
    }

    if (artefakt->ziel != spf_x64_ziel_host())
    {
        if (diagnostik != NULL)
        {
            SPF_fehler_t* f = spf_fehler(
                speicher,
                bis_text("x64-Backend: Verknüpfen ist nur für das Host-Ziel möglich (für Cross-Ziele bitte -c / --nur-objekt verwenden)"),
                SPF_FEHLER_KENNUNG_UNGÜLTIGE_ANWEISUNG);
            spf_diagnostik_melden_fehler(speicher, diagnostik, (SPF_spanne_t){0}, f);
        }
        return false;
    }

    if (!als_bib && !artefakt->hat_einstieg)
    {
        if (diagnostik != NULL)
        {
            SPF_fehler_t* f = spf_fehler(
                speicher,
                bis_text("x64-Backend: Keine Startroutine zum Verknüpfen vorhanden (für Objektdatei bitte -c, für Bibliothek --bib verwenden)"),
                SPF_FEHLER_KENNUNG_HAUPTMETHODE_FEHLT);
            spf_diagnostik_melden_fehler(speicher, diagnostik, (SPF_spanne_t){0}, f);
        }
        return false;
    }

    if (als_bib && artefakt->export_anzahl == 0)
    {
        if (diagnostik != NULL)
        {
            SPF_fehler_t* f = spf_fehler(
                speicher,
                bis_text("x64-Backend: --bib erfordert mindestens eine mit '#export' markierte Routine"),
                SPF_FEHLER_KENNUNG_FREMD_FEHLER);
            spf_diagnostik_melden_fehler(speicher, diagnostik, (SPF_spanne_t){0}, f);
        }
        return false;
    }

    // 1. Temporäre Objektdatei schreiben
    char obj_pfad[1024];
    const char* obj_endung = (artefakt->ziel == SPF_X64_ZIEL_WIN64) ? ".sss_tmp.obj" : ".sss_tmp.o";
    snprintf(obj_pfad, sizeof(obj_pfad), "%.*s%s", (int)ausgabe_pfad.größe, ausgabe_pfad.daten, obj_endung);

    if (!spf_x64_objekt_schreiben(bs, artefakt, bis_text(obj_pfad)))
    {
        if (diagnostik != NULL)
        {
            SPF_fehler_t* f = spf_fehler(
                speicher,
                bis_text("x64-Backend: Temporäre Objektdatei konnte nicht geschrieben werden"),
                SPF_FEHLER_KENNUNG_UNGÜLTIGE_ANWEISUNG);
            spf_diagnostik_melden_fehler(speicher, diagnostik, (SPF_spanne_t){0}, f);
        }
        return false;
    }

    // 2. C-Runtime-Quelltext bereitstellen (q/rt/sss_rt.c oder eingebetteter Fallback)
    char rt_pfad[1024];
    w32 rt_temporär = false;
    if (bis_bs_datei_existiert(bs, bis_text("q/rt/sss_rt.c")))
    {
        snprintf(rt_pfad, sizeof(rt_pfad), "q/rt/sss_rt.c");
    }
    else
    {
        snprintf(rt_pfad, sizeof(rt_pfad), "%.*s.sss_tmp_rt.c", (int)ausgabe_pfad.größe, ausgabe_pfad.daten);
        BIS_text_t rt_txt = {
            .daten = (char*)sss_rt_eingebettet,
            .größe = (g32)(sizeof(sss_rt_eingebettet) - 1),
            .länge = 0,
        };
        if (!bis_bs_datei_schreiben(bs, bis_text(rt_pfad), rt_txt))
        {
            bis_bs_datei_löschen(bs, bis_text(obj_pfad));
            return false;
        }
        rt_temporär = true;
    }

    char ziel_cstr[1024];
    snprintf(ziel_cstr, sizeof(ziel_cstr), "%.*s", (int)ausgabe_pfad.größe, ausgabe_pfad.daten);

#if defined(_WIN32) || defined(WIN32)
    char def_pfad[1040] = {0};
    char lib_pfad[1040] = {0};
    char exp_pfad[1040] = {0};
    if (als_bib)
    {
        snprintf(def_pfad, sizeof(def_pfad), "%s.sss_tmp.def", ziel_cstr);
        size_t zlen = strlen(ziel_cstr);
        w32 hat_dll = zlen >= 4 && ziel_cstr[zlen - 4] == '.' &&
            (ziel_cstr[zlen - 3] == 'd' || ziel_cstr[zlen - 3] == 'D') &&
            (ziel_cstr[zlen - 2] == 'l' || ziel_cstr[zlen - 2] == 'L') &&
            (ziel_cstr[zlen - 1] == 'l' || ziel_cstr[zlen - 1] == 'L');
        size_t stamm = hat_dll ? zlen - 4 : zlen;
        snprintf(lib_pfad, sizeof(lib_pfad), "%.*s.lib", (int)stamm, ziel_cstr);
        snprintf(exp_pfad, sizeof(exp_pfad), "%.*s.exp", (int)stamm, ziel_cstr);
        if (!x64_def_datei_schreiben(speicher, bs, artefakt->modul, def_pfad))
        {
            bis_bs_datei_löschen(bs, bis_text(obj_pfad));
            if (rt_temporär) bis_bs_datei_löschen(bs, bis_text(rt_pfad));
            return false;
        }
    }
#endif

    // Bibliotheken der `fremd`-Blöcke
    BIS_text_t bibliotheken[SPF_X64_MAX_BIBLIOTHEKEN];
    g32 bib_anz = 0;
    n64 deklariert = artefakt->modul != NULL ? bis_sf_anzahl(&artefakt->modul->bibliotheken) : 0;
    for (n64 i = 0; i < deklariert; ++i)
    {
        BIS_text_t arg = x64_bibliothek_argument(speicher, bs, bis_sf_element(&artefakt->modul->bibliotheken, i),
            artefakt->ziel == SPF_X64_ZIEL_WIN64);
        w32 neu = arg.größe > 0;
        for (g32 k = 0; k < bib_anz; ++k)
        {
            neu = neu && !bis_text_ist_gleich(bibliotheken[k], arg);
        }
        if (neu && bib_anz < SPF_X64_MAX_BIBLIOTHEKEN)
        {
            bibliotheken[bib_anz++] = arg;
        }
        else if (neu)
        {
            if (diagnostik != NULL)
            {
                SPF_fehler_t* f = spf_fehler(speicher,
                    bis_text("x64-Backend: Zu viele Bibliotheken zum Verknüpfen"),
                    SPF_FEHLER_KENNUNG_FREMD_FEHLER);
                spf_diagnostik_melden_fehler(speicher, diagnostik, (SPF_spanne_t){0}, f);
            }
            bis_bs_datei_löschen(bs, bis_text(obj_pfad));
            if (rt_temporär) bis_bs_datei_löschen(bs, bis_text(rt_pfad));
#if defined(_WIN32) || defined(WIN32)
            if (als_bib) bis_bs_datei_löschen(bs, bis_text(def_pfad));
#endif
            return false;
        }
    }

    // 3. Verknüpfen über Clang + BIS ProzessAusführen
    w32 mit_inspektion = artefakt->modul != NULL && artefakt->modul->inspektion; // unter Windows entsteht die PDB
    char linker_ausgabe[4096];
    linker_ausgabe[0] = '\0';
    g32 exit_code = -1;
    w32 gestartet = false;

#if defined(_WIN32) || defined(WIN32)
    char natvis_arg[1100] = {0};
    char natvis_pfad[1040] = {0};
    if (mit_inspektion)
    {
        // link.exe ergänzt eine vorhandene PDB, die Typen des vorigen Stands blieben also darin
        char pdb_pfad[1040];
        const char* punkt = strrchr(ziel_cstr, '.');
        size_t stamm = punkt != NULL && strpbrk(punkt, "/\\") == NULL ? (size_t)(punkt - ziel_cstr) : strlen(ziel_cstr);
        snprintf(pdb_pfad, sizeof(pdb_pfad), "%.*s.pdb", (int)stamm, ziel_cstr);
        bis_bs_datei_löschen(bs, bis_text(pdb_pfad));

        snprintf(natvis_pfad, sizeof(natvis_pfad), "%s.sss_tmp.natvis", ziel_cstr);
        if (artefakt->natvis.größe > 0 && bis_bs_datei_schreiben(bs, bis_text(natvis_pfad), artefakt->natvis))
        {
            snprintf(natvis_arg, sizeof(natvis_arg), "-Wl,/NATVIS:%s", natvis_pfad);
        }
    }
    char vcvars_pfad[512];
    if (getenv("LIB") == NULL && x64_win32_vcvars_suchen(bs, vcvars_pfad, (g64)sizeof(vcvars_pfad)))
    {
        char bat_pfad[1040];
        snprintf(bat_pfad, sizeof(bat_pfad), "%.*s.sss_tmp_link.cmd", (int)ausgabe_pfad.größe, ausgabe_pfad.daten);
        char bib_text[8192];
        size_t bib_len = 0;
        bib_text[0] = '\0';
        for (g32 k = 0; k < bib_anz && bib_len < sizeof(bib_text); ++k)
        {
            bib_len += (size_t)snprintf(bib_text + bib_len, sizeof(bib_text) - bib_len, " \"%.*s\"",
                (int)bibliotheken[k].größe, bibliotheken[k].daten);
        }
        char dll_text[2200];
        if (als_bib)
        {
            snprintf(dll_text, sizeof(dll_text), " -DSSS_RT_BIBLIOTHEK -shared \"-Wl,/DEF:%s\" \"-Wl,/IMPLIB:%s\"",
                def_pfad, lib_pfad);
        }
        else
        {
            dll_text[0] = '\0';
        }
        char insp_text[1200] = {0};
        if (mit_inspektion)
        {
            snprintf(insp_text, sizeof(insp_text), " -g -Wl,/DEBUG -Wl,/INCREMENTAL:NO%s%s%s",
                natvis_arg[0] != '\0' ? " \"" : "", natvis_arg, natvis_arg[0] != '\0' ? "\"" : "");
        }
        char bat_inhalt[16384];
        int bat_len = snprintf(bat_inhalt, sizeof(bat_inhalt),
            "@echo off\r\n"
            "chcp 65001 >nul\r\n" // Pfade in dieser Datei sind UTF-8
            "call \"%s\" >nul 2>&1\r\n"
            "clang.exe -std=c17 -O2%s -fexec-charset=utf-8 -D_CRT_SECURE_NO_WARNINGS%s \"%s\" \"%s\"%s -o \"%s\"\r\n",
            vcvars_pfad, insp_text, dll_text, obj_pfad, rt_pfad, bib_text, ziel_cstr);
        BIS_text_t bat_txt = { .daten = bat_inhalt, .größe = (g32)(bat_len > 0 ? bat_len : 0), .länge = 0 };
        if (bis_bs_datei_schreiben(bs, bis_text(bat_pfad), bat_txt))
        {
            // INFO: cmd.exe liest '/' im Befehlsnamen als Schalter ("e/x.cmd" -> Befehl "e") und sucht
            // einen Namen ohne Verzeichnis nicht zwingend im aktuellen (NoDefaultCurrentDirectoryInExePath)
            w32 ohne_verzeichnis = strpbrk(bat_pfad, "/\\:") == NULL;
            char bat_befehl[1050];
            snprintf(bat_befehl, sizeof(bat_befehl), "%s%s", ohne_verzeichnis ? ".\\" : "", bat_pfad);
            for (char* z = bat_befehl; *z != '\0'; ++z)
            {
                if (*z == '/')
                {
                    *z = '\\';
                }
            }

            const char* args[] = { "cmd.exe", "/c", bat_befehl };
            gestartet = bis_bs_prozess_ausführen(
                bs, args, 3, &exit_code, linker_ausgabe, (g64)sizeof(linker_ausgabe), NULL);
            bis_bs_datei_löschen(bs, bis_text(bat_pfad));
        }
    }
    else
    {
        char def_arg[1060];
        char lib_arg[1060];
        const char* args[24 + SPF_X64_MAX_BIBLIOTHEKEN];
        g32 n = 0;
        args[n++] = "clang.exe";
        args[n++] = "-std=c17";
        args[n++] = "-O2";
        args[n++] = "-fexec-charset=utf-8";
        args[n++] = "-D_CRT_SECURE_NO_WARNINGS";
        if (mit_inspektion)
        {
            args[n++] = "-g";
            args[n++] = "-Wl,/DEBUG";
            args[n++] = "-Wl,/INCREMENTAL:NO";
            if (natvis_arg[0] != '\0')
            {
                args[n++] = natvis_arg;
            }
        }
        if (als_bib)
        {
            snprintf(def_arg, sizeof(def_arg), "-Wl,/DEF:%s", def_pfad);
            snprintf(lib_arg, sizeof(lib_arg), "-Wl,/IMPLIB:%s", lib_pfad);
            args[n++] = "-DSSS_RT_BIBLIOTHEK";
            args[n++] = "-shared";
            args[n++] = def_arg;
            args[n++] = lib_arg;
        }
        args[n++] = obj_pfad;
        args[n++] = rt_pfad;
        for (g32 k = 0; k < bib_anz; ++k) args[n++] = bibliotheken[k].daten;
        args[n++] = "-o";
        args[n++] = ziel_cstr;
        gestartet = bis_bs_prozess_ausführen(
            bs, args, n, &exit_code, linker_ausgabe, (g64)sizeof(linker_ausgabe), NULL);
    }
#else
    const char* args[16 + SPF_X64_MAX_BIBLIOTHEKEN];
    g32 n = 0;
    args[n++] = "clang";
    args[n++] = "-std=c17";
    args[n++] = "-O2";
    args[n++] = "-pthread";
    if (mit_inspektion)
    {
        args[n++] = "-g";
    }
    args[n++] = "-fexec-charset=utf-8";
    if (als_bib)
    {
        args[n++] = "-DSSS_RT_BIBLIOTHEK";
        args[n++] = "-shared";
        args[n++] = "-fPIC";
        args[n++] = "-fvisibility=hidden";
    }
    args[n++] = obj_pfad;
    args[n++] = rt_pfad;
    for (g32 k = 0; k < bib_anz; ++k) args[n++] = bibliotheken[k].daten;
    args[n++] = "-lm"; // die Laufzeit rechnet für std/mathe
    args[n++] = "-o";
    args[n++] = ziel_cstr;
    gestartet = bis_bs_prozess_ausführen(
        bs, args, n, &exit_code, linker_ausgabe, (g64)sizeof(linker_ausgabe), NULL);
#endif

    // 4. Temporäre Dateien aufräumen
    bis_bs_datei_löschen(bs, bis_text(obj_pfad));
    if (rt_temporär)
    {
        bis_bs_datei_löschen(bs, bis_text(rt_pfad));
    }
#if defined(_WIN32) || defined(WIN32)
    if (als_bib)
    {
        bis_bs_datei_löschen(bs, bis_text(def_pfad));
        bis_bs_datei_löschen(bs, bis_text(exp_pfad));
    }
    if (natvis_pfad[0] != '\0')
    {
        bis_bs_datei_löschen(bs, bis_text(natvis_pfad));
    }
#endif

    if (!gestartet || exit_code != 0)
    {
        if (diagnostik != NULL)
        {
            char msg[2048];
            snprintf(msg, sizeof(msg), "x64-Backend: Verknüpfen mit Clang fehlgeschlagen (Code %d): %s",
                exit_code, linker_ausgabe[0] != '\0' ? linker_ausgabe : "unbekannter Fehler");
            SPF_fehler_t* f = spf_fehler(speicher, x64_text_kopieren(speicher, msg), SPF_FEHLER_KENNUNG_UNGÜLTIGE_ANWEISUNG);
            spf_diagnostik_melden_fehler(speicher, diagnostik, (SPF_spanne_t){0}, f);
        }
        return false;
    }

    return true;
}

w32
spf_x64_verknüpfen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    const SPF_x64_artefakt_t* artefakt,
    BIS_text_t ausgabe_pfad,
    SPF_diagnostik_t* diagnostik)
{
    return x64_verknüpfen_kern(speicher, bs, artefakt, ausgabe_pfad, false, diagnostik);
}

w32
spf_x64_bibliothek_verknüpfen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    const SPF_x64_artefakt_t* artefakt,
    BIS_text_t ausgabe_pfad,
    SPF_diagnostik_t* diagnostik)
{
    return x64_verknüpfen_kern(speicher, bs, artefakt, ausgabe_pfad, true, diagnostik);
}
