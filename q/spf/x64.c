#include "spf/x64.h"
#include "spf/x64_inspektion.h"
#include "spf/x64_vektor.h"
#include "spf/opt.h"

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

#define SPF_X64_LETZTE_DEZIMALE 64
typedef struct SPF_x64_dezimal_t
{
    n64 bits;
    n32 versatz; // in .rdata
    w32 gültig;
} SPF_x64_dezimal_t;

typedef struct SPF_x64_bündel_konstante_t
{
    n64 teil[2];
    w32 breit;   // die 16 Byte stehen zweimal da
    n32 versatz; // in .rdata
    w32 gültig;
} SPF_x64_bündel_konstante_t;

// Rücksprungadresse eines Aufrufs mit Rufstelle, wie sss_rt_rufort_t
typedef struct SPF_x64_rufort_t
{
    n32 versatz; // in .text
    g32 rufstelle;
} SPF_x64_rufort_t;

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
    BIS_SegmentFeld(SPF_x64_rufort_t) ruforte; // aufsteigend; leer ohne Stapelverlauf
    n32 ruftafel_relro_versatz; // sss_rt_ruftafel_t
    SPF_x64_statistik_t statistik;
    SPF_x64_inspektion_t insp;
    SPF_x64_dezimal_t letzte_dezimale[SPF_X64_LETZTE_DEZIMALE];
    g32 nächste_dezimale;
    w32 nutzt_bündel; // eine Routine enthält Befehle über SSE2 hinaus
    w32 startet_fasern; // jeder Aufruf in C bekommt x64_fremd_anfang und x64_fremd_ende
    SPF_x64_bündel_konstante_t letzte_bündel[SPF_X64_LETZTE_DEZIMALE];
    g32 nächstes_bündel;
};

// Rechenfalle mit eigener Quellstelle (umgebung/panik_steuerung, --inspektion)
typedef struct SPF_x64_panik_stelle_t
{
    g32 marke;
    g32 routine_id; // -1: gleich die Laufzeit rufen
    g32 grund; // 0: steht in RAX
    g32 rufstelle;
    SPF_ir_ort_t ort;
} SPF_x64_panik_stelle_t;

// Statt eines Blocks in folgender_block
#define SPF_X64_EPILOG_FOLGT (-1)
#define SPF_X64_NICHTS_FOLGT (-2)

typedef struct SPF_x64_routine_bau_t SPF_x64_routine_bau_t;
struct SPF_x64_routine_bau_t
{
    BIS_SegmentFeld(SPF_x64_panik_stelle_t) panik_stellen;
    SPF_x64_modul_bau_t* mb;
    SPF_ir_routine_t* routine;
    SPF_x64_regalloc_t* ra;
    const SPF_x64_auswahl_t* aw;
    g32 folgender_block; // wird gleich danach ausgegeben, ein Sprung dorthin entfällt
    g32* block_marken;
    g32 epilog_marke;
    g32 trap_überlauf_marke;
    g32 trap_div0_marke;
    g32 trap_mod0_marke;
    g32 trap_nichts_marke;
    w32 braucht_trap_nichts;
    w32 braucht_trap_überlauf;
    w32 braucht_trap_div0;
    w32 braucht_trap_mod0;

    SPF_x64_reg_e gesicherte_gprs[8];
    g32 gesicherte_gpr_anzahl;
    SPF_x64_xmm_e gesicherte_xmms[16];
    g32 gesicherte_xmm_anzahl;

    w32 hat_breite; // rechnet mit Bündeln zu 32 Byte

    g32 xmm_save_basis;  // [rbp - xmm_save_basis - i*16]: Win64 verlangt alle 16 Byte von XMM6 bis XMM15
    g32 param_basis;     // [rbp - param_basis - i*8]
    g32 spill_basis;     // [rbp - spill_basis - slot*8]
    g32 marke_versatz;        // [rbp - marke_versatz]
    g32 umg_versatz;          // [rbp - umg_versatz]
    g32 ret_versatz;          // [rbp - ret_versatz]
    g32 letztes_erg0_versatz; // [rbp - letztes_erg0_versatz]
    g32 temp128_versatz;      // [rbp - temp128_versatz], 48 Bytes aufwärts
    g32 rückgabe_zeiger;      // [rbp - rückgabe_zeiger]: Adresse des Platzes, in den die Routine ihren Verbund schreibt
    g32 rückgabe_bytes;       // Größe dieses Verbunds oder 0 (spf_x64_auswahl_rückgabe_platz_von)
    g32 alloka_basis;         // [rbp - alloka_basis + alloka_versatz] ist der Anfang einer ALLOKA im Rahmen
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
    n64 bits = 0;
    memcpy(&bits, &wert, sizeof(bits));
    // Jede Benutzung einer Kommakonstante fragt neu; die letzten werden wiederverwendet
    for (g32 i = 0; i < SPF_X64_LETZTE_DEZIMALE; ++i)
    {
        if (mb->letzte_dezimale[i].gültig && mb->letzte_dezimale[i].bits == bits)
        {
            return mb->letzte_dezimale[i].versatz;
        }
    }
    n32 off = x64_dp_ausrichten(&mb->rodata, 8);
    x64_dp_u64(&mb->rodata, bits);
    mb->letzte_dezimale[mb->nächste_dezimale] = (SPF_x64_dezimal_t){ .bits = bits, .versatz = off, .gültig = true };
    mb->nächste_dezimale = (mb->nächste_dezimale + 1) % SPF_X64_LETZTE_DEZIMALE;
    return off;
}

// Wie oben für 16 Byte, auf 16 ausgerichtet: SSE-Befehle dürfen sie unmittelbar lesen. `breit`: zweimal hintereinander
static n32
x64_rodata_bündel_hinzufügen(SPF_x64_modul_bau_t* mb, n64 unten, n64 oben, w32 breit)
{
    for (g32 i = 0; i < SPF_X64_LETZTE_DEZIMALE; ++i)
    {
        const SPF_x64_bündel_konstante_t* k = &mb->letzte_bündel[i];
        if (k->gültig && k->teil[0] == unten && k->teil[1] == oben && (k->breit || !breit))
        {
            return k->versatz;
        }
    }
    n32 off = x64_dp_ausrichten(&mb->rodata, breit ? 32 : 16);
    for (g32 i = 0; i < (breit ? 2 : 1); ++i)
    {
        x64_dp_u64(&mb->rodata, unten);
        x64_dp_u64(&mb->rodata, oben);
    }
    mb->letzte_bündel[mb->nächstes_bündel] = (SPF_x64_bündel_konstante_t){
        .teil = { unten, oben }, .breit = breit, .versatz = off, .gültig = true };
    mb->nächstes_bündel = (mb->nächstes_bündel + 1) % SPF_X64_LETZTE_DEZIMALE;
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

// Position eines Parameters in der Argumentfolge (128-Bit-Werte und Bündel belegen zwei)
static g32
x64_param_position(SPF_ir_routine_t* routine, g32 index)
{
    g32 pos = 0;
    for (g32 p = 0; p < index; ++p)
    {
        pos += (n64)p < bis_sf_anzahl(&routine->parameter_typen) &&
               spf_ir_typ_byte_größe(bis_sf_wert(&routine->parameter_typen, (n64)p)) == 16 ? 2 : 1;
    }
    return pos;
}

static SPF_x64_platz_t
x64_platz_gpr(SPF_x64_reg_e reg)
{
    return (SPF_x64_platz_t){ .art = SPF_X64_PLATZ_GPR, .reg = (g32)reg };
}

static SPF_x64_platz_t
x64_platz_xmm(SPF_x64_xmm_e reg)
{
    return (SPF_x64_platz_t){ .art = SPF_X64_PLATZ_XMM, .reg = (g32)reg };
}

static SPF_x64_platz_t
x64_platz_rahmen(g32 disp)
{
    return (SPF_x64_platz_t){ .art = SPF_X64_PLATZ_RAHMEN, .zahl = disp };
}

// Ein D32 steht als float in der unteren Hälfte seines Registers oder Platzes; die obere ist beliebig
static g64
x64_dezimal_bits(SPF_ir_typ_e typ, d64 wert)
{
    g64 bits = 0;
    d32 schmal = (d32)wert;
    if (typ == SPF_IR_TYP_D32) memcpy(&bits, &schmal, sizeof(schmal));
    else                       memcpy(&bits, &wert, sizeof(wert));
    return bits;
}

static SPF_x64_platz_t
x64_platz_bündel(const SPF_x64_routine_bau_t* rb, g32 wert_id)
{
    const SPF_x64_wert_ort_t* ort = &rb->ra->orte[wert_id];
    SPF_x64_platz_t p = {
        .bündel = true, .breit = spf_ir_typ_ist_breites_bündel(x64_wert_typ(rb->routine, wert_id)) };
    switch (ort->art)
    {
        case SPF_X64_ORT_XMM:
            p.art = SPF_X64_PLATZ_XMM;
            p.reg = ort->reg;
            break;
        case SPF_X64_ORT_STAPEL:
            p.art = SPF_X64_PLATZ_RAHMEN;
            p.zahl = x64_spill_disp(rb, ort->stapel_versatz);
            break;
        case SPF_X64_ORT_DEZIMAL:
        {
            const SPF_ir_anweisung_t* ia = rb->aw->herkunft[rb->aw->wurzel[wert_id]];
            p.art = SPF_X64_PLATZ_BÜNDEL;
            p.zahl = ia->ganz_wert;
            p.hoch = ia->ganz_hoch;
        } break;
        default:
            break;
    }
    return p;
}

// `teil` 1 ist die obere Hälfte eines 128-Bit-Werts; ein Bündel kommt immer ganz
static SPF_x64_platz_t
x64_platz(const SPF_x64_routine_bau_t* rb, g32 wert_id, g32 teil)
{
    if (wert_id < 0 || wert_id >= rb->ra->wert_anzahl)
    {
        return (SPF_x64_platz_t){0};
    }
    const SPF_x64_wert_ort_t* ort = &rb->ra->orte[wert_id];
    SPF_ir_typ_e typ = x64_wert_typ(rb->routine, wert_id);
    if (spf_ir_typ_ist_bündel(typ))
    {
        return x64_platz_bündel(rb, wert_id);
    }
    if (teil == 1 && !spf_ir_typ_ist_128(typ))
    {
        return (SPF_x64_platz_t){0};
    }
    switch (ort->art)
    {
        case SPF_X64_ORT_GPR:    return x64_platz_gpr((SPF_x64_reg_e)ort->reg);
        case SPF_X64_ORT_PAAR:   return x64_platz_gpr((SPF_x64_reg_e)(teil == 1 ? ort->reg_hoch : ort->reg));
        case SPF_X64_ORT_XMM:    return x64_platz_xmm((SPF_x64_xmm_e)ort->reg);
        case SPF_X64_ORT_STAPEL: return x64_platz_rahmen(x64_spill_disp(rb, ort->stapel_versatz) + teil * 8);
        case SPF_X64_ORT_ADRESSE:
            return (SPF_x64_platz_t){ .art = SPF_X64_PLATZ_ADRESSE, .zahl = wert_id };
        case SPF_X64_ORT_KONST:
        {
            SPF_x64_platz_t p = { .art = SPF_X64_PLATZ_KONST };
            spf_x64_auswahl_konstante(rb->aw, wert_id, &p.zahl);
            return p;
        }
        case SPF_X64_ORT_DEZIMAL:
        {
            const SPF_ir_anweisung_t* ia = rb->aw->herkunft[rb->aw->wurzel[wert_id]];
            return (SPF_x64_platz_t){ .art = SPF_X64_PLATZ_DEZIMAL, .zahl = x64_dezimal_bits(ia->typ, ia->dezimal_wert) };
        }
        default:
            return (SPF_x64_platz_t){0};
    }
}

static void
x64_dezimal_laden(SPF_x64_modul_bau_t* mb, SPF_x64_xmm_e ziel, g64 bits)
{
    if (bits == 0)
    {
        spf_x64_xorpd(mb->kod, ziel, ziel);
        return;
    }
    d64 wert = 0.0;
    memcpy(&wert, &bits, sizeof(wert));
    spf_x64_movsd_x_rip_relok(mb->kod, ziel, bis_text(".rdata"), (g64)x64_rodata_d64_hinzufügen(mb, wert));
}

static SPF_x64_adresse_t x64_adresse(
    SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_reg_e hilf_basis, SPF_x64_reg_e hilf_index);

static g32 x64_falle(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, g32 grund);

// Wofür spf/x64_vektor.c gerade Befehle wählt
typedef struct x64_vek_wirt_t
{
    SPF_x64_routine_bau_t* rb;
    const SPF_ir_anweisung_t* ia; // NULL: nur eine Kopie, die nicht scheitern kann
} x64_vek_wirt_t;

static void
x64_vek_festdaten(void* wirt, SPF_x64_vek_e op, SPF_x64_xmm_e a, n64 unten, n64 oben, g32 imm)
{
    SPF_x64_modul_bau_t* mb = ((x64_vek_wirt_t*)wirt)->rb->mb;
    spf_x64_vek_rip_relok(mb->kod, op, (g32)a, bis_text(".rdata"),
        (g64)x64_rodata_bündel_hinzufügen(mb, unten, oben, mb->kod->breit), imm);
}

static g32
x64_vek_falle(void* wirt, g32 grund)
{
    x64_vek_wirt_t* w = wirt;
    return x64_falle(w->rb, w->ia, grund);
}

static SPF_x64_vek_bau_t
x64_vek_bau(x64_vek_wirt_t* wirt)
{
    return (SPF_x64_vek_bau_t){
        .kod = wirt->rb->mb->kod,
        .rahmen = SPF_X64_RBP,
        .wirt = wirt,
        .festdaten = x64_vek_festdaten,
        .falle = x64_vek_falle,
    };
}

static void x64_umzug(SPF_x64_routine_bau_t* rb, SPF_x64_platz_t ziel, SPF_x64_platz_t quelle);

// Eine Kopie von 16 oder 32 Bytes in ein XMM-Register oder in den Rahmen
static void
x64_umzug_bündel(SPF_x64_routine_bau_t* rb, SPF_x64_platz_t ziel, SPF_x64_platz_t quelle)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    w32 breit = ziel.breit || quelle.breit;
    // Breite Bündel sind nie Argumente. Darum ist XMM0 frei, wenn eins von Platz zu Platz geht
    if (breit && ziel.art != SPF_X64_PLATZ_XMM && quelle.art != SPF_X64_PLATZ_XMM)
    {
        SPF_x64_platz_t hilf = { .art = SPF_X64_PLATZ_XMM, .reg = SPF_X64_XMM0, .bündel = true, .breit = true };
        x64_umzug_bündel(rb, hilf, quelle);
        quelle = hilf;
    }
    if (ziel.art == SPF_X64_PLATZ_XMM)
    {
        x64_vek_wirt_t wirt = { .rb = rb };
        SPF_x64_vek_bau_t bau = x64_vek_bau(&wirt);
        kod->breit = breit;
        spf_x64_vek_laden(&bau, (SPF_x64_xmm_e)ziel.reg, quelle);
        kod->breit = false;
        return;
    }
    if (quelle.art == SPF_X64_PLATZ_XMM)
    {
        kod->breit = breit;
        spf_x64_movups_mx(kod, SPF_X64_RBP, (g32)ziel.zahl, (SPF_x64_xmm_e)quelle.reg);
        kod->breit = false;
        return;
    }
    // Zwei Hälften über RAX: In XMM0 und XMM1 kann beim Verteilen von Argumenten schon eins liegen
    w32 rahmen = quelle.art == SPF_X64_PLATZ_RAHMEN;
    for (g32 t = 0; t < 2; ++t)
    {
        SPF_x64_platz_t halb = { .art = SPF_X64_PLATZ_KONST, .zahl = t == 0 ? quelle.zahl : quelle.hoch };
        x64_umzug(rb, x64_platz_rahmen((g32)ziel.zahl + t * 8),
            rahmen ? x64_platz_rahmen((g32)quelle.zahl + t * 8) : halb);
    }
}

// Eine Kopie von 8 Bytes oder einem ganzen Bündel. Zwischen zwei Plätzen im Speicher läuft sie über RAX
static void
x64_umzug(SPF_x64_routine_bau_t* rb, SPF_x64_platz_t ziel, SPF_x64_platz_t quelle)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    if (ziel.art == SPF_X64_PLATZ_KEINER)
    {
        return;
    }
    if (ziel.art != SPF_X64_PLATZ_GPR && (ziel.bündel || quelle.bündel))
    {
        x64_umzug_bündel(rb, ziel, quelle);
        return;
    }
    if (ziel.art == SPF_X64_PLATZ_GPR)
    {
        SPF_x64_reg_e reg = (SPF_x64_reg_e)ziel.reg;
        switch (quelle.art)
        {
            case SPF_X64_PLATZ_GPR:     spf_x64_mov_rr(kod, reg, (SPF_x64_reg_e)quelle.reg); break;
            case SPF_X64_PLATZ_XMM:     spf_x64_movq_rx(kod, reg, (SPF_x64_xmm_e)quelle.reg); break;
            case SPF_X64_PLATZ_RAHMEN:  spf_x64_mov_rm64(kod, reg, SPF_X64_RBP, (g32)quelle.zahl); break;
            case SPF_X64_PLATZ_KONST:
            case SPF_X64_PLATZ_BÜNDEL:
            case SPF_X64_PLATZ_DEZIMAL: spf_x64_mov_ri64(kod, reg, quelle.zahl); break;
            case SPF_X64_PLATZ_ADRESSE:
                spf_x64_mem(kod, SPF_X64_MEM_LEA, ziel.reg, x64_adresse(rb, (g32)quelle.zahl, SPF_X64_R10, SPF_X64_R11));
                break;
            default:                    spf_x64_xor_r32_r32(kod, reg, reg); break;
        }
        return;
    }
    if (ziel.art == SPF_X64_PLATZ_XMM)
    {
        SPF_x64_xmm_e reg = (SPF_x64_xmm_e)ziel.reg;
        switch (quelle.art)
        {
            case SPF_X64_PLATZ_GPR:     spf_x64_movq_xr(kod, reg, (SPF_x64_reg_e)quelle.reg); break;
            case SPF_X64_PLATZ_XMM:     spf_x64_movaps_xx(kod, reg, (SPF_x64_xmm_e)quelle.reg); break;
            case SPF_X64_PLATZ_RAHMEN:  spf_x64_movsd_xm(kod, reg, SPF_X64_RBP, (g32)quelle.zahl); break;
            case SPF_X64_PLATZ_KONST:
            case SPF_X64_PLATZ_DEZIMAL: x64_dezimal_laden(rb->mb, reg, quelle.zahl); break;
            default:                    spf_x64_xorpd(kod, reg, reg); break;
        }
        return;
    }
    // Ziel im Rahmen
    if (quelle.art == SPF_X64_PLATZ_GPR)
    {
        spf_x64_mov_mr64(kod, SPF_X64_RBP, (g32)ziel.zahl, (SPF_x64_reg_e)quelle.reg);
    }
    else if (quelle.art == SPF_X64_PLATZ_XMM)
    {
        spf_x64_movsd_mx(kod, SPF_X64_RBP, (g32)ziel.zahl, (SPF_x64_xmm_e)quelle.reg);
    }
    else if (quelle.art == SPF_X64_PLATZ_KONST && quelle.zahl == (g64)(g32)quelle.zahl)
    {
        spf_x64_mov_mi32(kod, true, SPF_X64_RBP, (g32)ziel.zahl, (g32)quelle.zahl);
    }
    else
    {
        x64_umzug(rb, x64_platz_gpr(SPF_X64_RAX), quelle);
        spf_x64_mov_mr64(kod, SPF_X64_RBP, (g32)ziel.zahl, SPF_X64_RAX);
    }
}

typedef struct SPF_x64_umzug_t
{
    SPF_x64_platz_t ziel;
    SPF_x64_platz_t quelle;
} SPF_x64_umzug_t;

typedef BIS_SegmentFeld(SPF_x64_umzug_t) SPF_x64_umzüge_t;

static w32
x64_platz_gleich(SPF_x64_platz_t a, SPF_x64_platz_t b)
{
    return a.art == b.art && a.reg == b.reg && a.zahl == b.zahl;
}

static void
x64_umzug_merken(SPF_x64_routine_bau_t* rb, SPF_x64_umzüge_t* liste, SPF_x64_platz_t ziel, SPF_x64_platz_t quelle)
{
    if (ziel.art != SPF_X64_PLATZ_KEINER && !x64_platz_gleich(ziel, quelle))
    {
        SPF_x64_umzug_t u = { .ziel = ziel, .quelle = quelle };
        bis_sf_hinzufügen(rb->mb->speicher, liste, u);
    }
}

// Alle Kopien der Liste, als geschähen sie gleichzeitig. Jedes Ziel kommt nur einmal vor.
// Benutzt RAX zwischen zwei Plätzen im Rahmen und R10 oder einen Zwischenspeicher, um einen Kreis zu öffnen
static void
x64_umzüge_ausgeben(SPF_x64_routine_bau_t* rb, SPF_x64_umzüge_t* liste)
{
    g64 offen = (g64)bis_sf_anzahl(liste);
    while (offen > 0)
    {
        w32 fortschritt = false;
        for (g64 i = 0; i < offen;)
        {
            SPF_x64_umzug_t u = bis_sf_wert(liste, (n64)i);
            w32 frei = true;
            for (g64 k = 0; k < offen && frei; ++k)
            {
                frei = k == i || !x64_platz_gleich(bis_sf_element(liste, (n64)k)->quelle, u.ziel);
            }
            if (!frei)
            {
                i += 1;
                continue;
            }
            x64_umzug(rb, u.ziel, u.quelle);
            // Reihenfolge behalten, damit die Ausgabe vorhersehbar bleibt
            for (g64 k = i; k + 1 < offen; ++k)
            {
                *bis_sf_element(liste, (n64)k) = bis_sf_wert(liste, (n64)k + 1);
            }
            offen -= 1;
            fortschritt = true;
        }
        if (!fortschritt)
        {
            // Nur noch Kreise: ein Ziel beiseitelegen, dann läuft dieser Kreis ganz durch
            // Wie viel dort steht, wissen die, die es noch lesen: Im selben Kreis können ein Bündel und eine Zahl
            // ihre Register tauschen
            SPF_x64_platz_t ziel = bis_sf_element(liste, 0)->ziel;
            SPF_x64_platz_t alt = { .art = ziel.art, .reg = ziel.reg, .zahl = ziel.zahl };
            for (g64 k = 0; k < offen; ++k)
            {
                SPF_x64_platz_t q = bis_sf_element(liste, (n64)k)->quelle;
                w32 liest = x64_platz_gleich(q, ziel);
                alt.bündel |= liest && q.bündel;
                alt.breit |= liest && q.breit;
            }
            SPF_x64_platz_t hilf = alt.bündel ? x64_platz_rahmen(-rb->temp128_versatz) : x64_platz_gpr(SPF_X64_R10);
            hilf.bündel = alt.bündel;
            hilf.breit = alt.breit;
            x64_umzug(rb, hilf, alt);
            for (g64 k = 0; k < offen; ++k)
            {
                SPF_x64_umzug_t* u = bis_sf_element(liste, (n64)k);
                if (x64_platz_gleich(u->quelle, ziel))
                {
                    SPF_x64_platz_t neu = hilf;
                    neu.bündel = u->quelle.bündel;
                    neu.breit = u->quelle.breit;
                    u->quelle = neu;
                }
            }
        }
    }
}

static void
x64_wert_laden_gpr(SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_reg_e ziel_reg)
{
    x64_umzug(rb, x64_platz_gpr(ziel_reg), x64_platz(rb, wert_id, 0));
}

static void
x64_wert_speichern_gpr(SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_reg_e quell_reg)
{
    x64_umzug(rb, x64_platz(rb, wert_id, 0), x64_platz_gpr(quell_reg));
}

static void
x64_wert_laden_xmm(SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_xmm_e ziel_xmm)
{
    x64_umzug(rb, x64_platz_xmm(ziel_xmm), x64_platz(rb, wert_id, 0));
}

static void
x64_wert_speichern_xmm(SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_xmm_e quell_xmm)
{
    x64_umzug(rb, x64_platz(rb, wert_id, 0), x64_platz_xmm(quell_xmm));
}

// Register, in dem der Wert schon steht; sonst wird er nach `hilf` geladen. Nur zum Lesen
static SPF_x64_reg_e
x64_quelle_gpr(SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_reg_e hilf)
{
    SPF_x64_platz_t p = x64_platz(rb, wert_id, 0);
    if (p.art == SPF_X64_PLATZ_GPR)
    {
        return (SPF_x64_reg_e)p.reg;
    }
    x64_umzug(rb, x64_platz_gpr(hilf), p);
    return hilf;
}

static SPF_x64_xmm_e
x64_quelle_xmm(SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_xmm_e hilf)
{
    SPF_x64_platz_t p = x64_platz(rb, wert_id, 0);
    if (p.art == SPF_X64_PLATZ_XMM)
    {
        return (SPF_x64_xmm_e)p.reg;
    }
    x64_umzug(rb, x64_platz_xmm(hilf), p);
    return hilf;
}

// Register, in dem ein Ergebnis gleich entstehen kann; danach x64_wert_speichern_* aufrufen
static SPF_x64_reg_e
x64_ziel_gpr(const SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_reg_e hilf)
{
    SPF_x64_platz_t p = x64_platz(rb, wert_id, 0);
    return p.art == SPF_X64_PLATZ_GPR ? (SPF_x64_reg_e)p.reg : hilf;
}

static SPF_x64_xmm_e
x64_ziel_xmm(const SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_xmm_e hilf)
{
    SPF_x64_platz_t p = x64_platz(rb, wert_id, 0);
    return p.art == SPF_X64_PLATZ_XMM ? (SPF_x64_xmm_e)p.reg : hilf;
}

// Konstante, die als vorzeichenerweiterter 32-Bit-Wert in einen Befehl passt
static w32
x64_konst_32(const SPF_x64_routine_bau_t* rb, g32 wert_id, g32* zahl)
{
    SPF_x64_platz_t p = x64_platz(rb, wert_id, 0);
    if (p.art != SPF_X64_PLATZ_KONST || p.zahl != (g64)(g32)p.zahl)
    {
        return false;
    }
    *zahl = (g32)p.zahl;
    return true;
}

// Adresse für einen Speicherbefehl; Teile ohne Register kommen in die Hilfsregister
static SPF_x64_adresse_t
x64_adresse(SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_reg_e hilf_basis, SPF_x64_reg_e hilf_index)
{
    SPF_x64_adress_teile_t t = spf_x64_auswahl_adresse(rb->aw, wert_id);
    SPF_x64_adresse_t adr = { .index = SPF_X64_REG_KEIN, .skala = t.skala, .disp = t.disp };
    g32 wurzel = t.basis >= 0 && t.basis < rb->aw->wert_anzahl ? rb->aw->wurzel[t.basis] : SPF_IR_WERT_UNGÜLTIG;
    if (wurzel >= 0 && rb->aw->art[wurzel] == SPF_X64_WERT_RAHMEN)
    {
        adr.basis = SPF_X64_RBP;
        adr.disp += rb->aw->alloka_versatz[wurzel] - rb->alloka_basis;
    }
    else
    {
        adr.basis = x64_quelle_gpr(rb, t.basis, hilf_basis);
    }
    if (t.index != SPF_IR_WERT_UNGÜLTIG)
    {
        adr.index = x64_quelle_gpr(rb, t.index, hilf_index);
    }
    return adr;
}

static SPF_x64_adresse_t
x64_adresse_plus(SPF_x64_adresse_t adr, g32 disp)
{
    adr.disp += disp;
    return adr;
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
            .rufstelle = ia->rufstelle,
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
    if (grund == 5)
    {
        rb->braucht_trap_nichts = true;
        return rb->trap_nichts_marke;
    }
    rb->braucht_trap_mod0 = true;
    return rb->trap_mod0_marke;
}

// Gleich nach dem CALL. Auch ein Aufruf ohne sichtbare Rufstelle kommt in die Tafel: Dahinter geht der Verlauf weiter
static void
x64_rufort(SPF_x64_modul_bau_t* mb, g32 rufstelle)
{
    if (bis_sf_anzahl(&mb->modul->rufstellen) > 0)
    {
        SPF_x64_rufort_t neu = { .versatz = spf_x64_kod_position(mb->kod), .rufstelle = rufstelle };
        bis_sf_hinzufügen(mb->speicher, &mb->ruforte, neu);
    }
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

static BIS_text_t x64_rückruf_symbol(SPF_x64_modul_bau_t* mb, g32 id);

static void
x64_rt_aufruf_0(SPF_x64_kodierer_t* kod, const char* sym)
{
    spf_x64_call_relok(kod, bis_text((char*)sym));
}

static void
x64_rt_aufruf_1_int(SPF_x64_kodierer_t* kod, SPF_x64_ziel_e ziel, const char* sym, SPF_x64_reg_e a0)
{
    SPF_x64_reg_e r0 = spf_x64_abi_int_arg_reg(ziel, 0);
    spf_x64_mov_rr(kod, r0, a0);
    spf_x64_call_relok(kod, bis_text((char*)sym));
}

static void
x64_rt_aufruf_1_imm(SPF_x64_kodierer_t* kod, SPF_x64_ziel_e ziel, const char* sym, g64 imm0)
{
    SPF_x64_reg_e r0 = spf_x64_abi_int_arg_reg(ziel, 0);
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
    SPF_x64_reg_e r0 = spf_x64_abi_int_arg_reg(ziel, 0);
    SPF_x64_reg_e r1 = spf_x64_abi_int_arg_reg(ziel, 1);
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
    SPF_x64_reg_e r0 = spf_x64_abi_int_arg_reg(ziel, 0);
    SPF_x64_reg_e r1 = spf_x64_abi_int_arg_reg(ziel, 1);
    SPF_x64_reg_e r2 = spf_x64_abi_int_arg_reg(ziel, 2);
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

// Zielregister sind nur RAX, R10 und R11, die nie vergeben werden, sowie RCX und RDX, in denen bei 128-Bit-
// Befehlen kein Wert lebt (x64_überschreibt in x64_regalloc.c)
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
    else if (spf_ir_typ_ist_bündel(x64_wert_typ(rb->routine, wert_id)))
    {
        SPF_x64_platz_t p = x64_platz(rb, wert_id, 0);
        if (p.art == SPF_X64_PLATZ_XMM)         spf_x64_vek_rr(rb->mb->kod, SPF_X64_VEK_PEXTRQ, p.reg, (g32)reg, 1);
        else if (p.art == SPF_X64_PLATZ_RAHMEN) spf_x64_mov_rm64(rb->mb->kod, reg, SPF_X64_RBP, (g32)p.zahl + 8);
        else                                    spf_x64_mov_ri64(rb->mb->kod, reg, p.hoch);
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

// Ein Ergebnis in double auf den Typ des Ziels bringen
static void
x64_d64_als_typ(SPF_x64_kodierer_t* kod, SPF_ir_typ_e typ, SPF_x64_xmm_e reg)
{
    if (typ == SPF_IR_TYP_D32)
    {
        spf_x64_cvtsd2ss(kod, reg, reg);
    }
}

// Lädt eine Kommazahl nach `ziel` und macht aus einem D32 einen double, etwa für die Laufzeit
static void
x64_wert_laden_d64(SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_xmm_e ziel)
{
    x64_wert_laden_xmm(rb, wert_id, ziel);
    if (x64_wert_typ(rb->routine, wert_id) == SPF_IR_TYP_D32)
    {
        spf_x64_cvtss2sd(rb->mb->kod, ziel, ziel);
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
            spf_x64_lea_rm(kod, spf_x64_abi_int_arg_reg(ziel, 0), SPF_X64_RBP, d);
            spf_x64_mov_ri64(kod, spf_x64_abi_int_arg_reg(ziel, 1), von == SPF_IR_TYP_G128 ? 1 : 0);
            x64_rt_aufruf_0(kod, "sss_rt_128_nach_d64");
            x64_d64_als_typ(kod, typ, SPF_X64_XMM0);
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
            if (rb->aw->parameter_direkt)
            {
                return true;
            }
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
            spf_x64_mov_ri64(kod, spf_x64_abi_int_arg_reg(ziel, 0), art);
            spf_x64_lea_rm(kod, spf_x64_abi_int_arg_reg(ziel, 1), SPF_X64_RBP, dz);
            spf_x64_lea_rm(kod, spf_x64_abi_int_arg_reg(ziel, 2), SPF_X64_RBP, d1);
            spf_x64_lea_rm(kod, spf_x64_abi_int_arg_reg(ziel, 3), SPF_X64_RBP, d2);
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
                x64_wert_laden_d64(rb, ia->op1, SPF_X64_XMM0);
                spf_x64_movq_rx(kod, SPF_X64_RAX, SPF_X64_XMM0);
                g32 dz = x64_128_ergebnis_disp(rb, ia->ziel);
                spf_x64_mov_rr(kod, spf_x64_abi_int_arg_reg(ziel, 0), SPF_X64_RAX);
                spf_x64_lea_rm(kod, spf_x64_abi_int_arg_reg(ziel, 1), SPF_X64_RBP, dz);
                spf_x64_mov_ri64(kod, spf_x64_abi_int_arg_reg(ziel, 2), vorzeichen ? 1 : 0);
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
        {
            SPF_x64_adresse_t adr = x64_adresse(rb, ia->op1, SPF_X64_RCX, SPF_X64_R11);
            spf_x64_mem(kod, SPF_X64_MEM_LADEN_64, SPF_X64_RAX, adr);
            spf_x64_mem(kod, SPF_X64_MEM_LADEN_64, SPF_X64_RDX, x64_adresse_plus(adr, 8));
            x64_128_speichern(rb, ia->ziel, SPF_X64_RAX, SPF_X64_RDX);
            return true;
        }

        case SPF_IR_OP_SPEICHERN:
        {
            SPF_x64_adresse_t adr = x64_adresse(rb, ia->op1, SPF_X64_RCX, SPF_X64_R11);
            x64_128_laden(rb, ia->op2, SPF_X64_RAX, SPF_X64_RDX);
            spf_x64_mem(kod, SPF_X64_MEM_SPEICHERN_64, SPF_X64_RAX, adr);
            spf_x64_mem(kod, SPF_X64_MEM_SPEICHERN_64, SPF_X64_RDX, x64_adresse_plus(adr, 8));
            return true;
        }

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
            spf_x64_lea_rm(kod, spf_x64_abi_int_arg_reg(ziel, 0), SPF_X64_RBP, d);
            spf_x64_mov_ri64(kod, spf_x64_abi_int_arg_reg(ziel, 1), vorzeichen ? 1 : 0);
            x64_rt_aufruf_0(kod, ia->ganz_wert == SYN_AUSGABE_TEIL ? "sss_rt_ausgabe_teil_128" : "sss_rt_ausgabe_128");
            return true;
        }

        default:
            return false;
    }
}
/* }}} */

// Kopien auf dem Weg in einen Block: die Argumente des Sprungs in seine Parameter
static void
x64_block_kopien_sammeln(
    SPF_x64_routine_bau_t* rb, SPF_x64_umzüge_t* liste, g32 ziel_block_id, g32 arg_start, g32 arg_anzahl)
{
    bis_sf_init(liste);
    SPF_ir_block_t* ziel_b = bis_sf_element(&rb->routine->blöcke, (n64)ziel_block_id);
    for (g32 k = 0; k < arg_anzahl; ++k)
    {
        g32 quelle = bis_sf_wert(&rb->routine->aufruf_argumente, (n64)(arg_start + k));
        g32 param = bis_sf_wert(&ziel_b->parameter, (n64)k);
        g32 teile = spf_ir_typ_ist_128(x64_wert_typ(rb->routine, param)) ? 2 : 1;
        for (g32 t = 0; t < teile; ++t)
        {
            x64_umzug_merken(rb, liste, x64_platz(rb, param, t), x64_platz(rb, quelle, t));
        }
    }
}

static void
x64_zum_block(SPF_x64_routine_bau_t* rb, g32 block)
{
    if (block != rb->folgender_block)
    {
        spf_x64_jmp_marke(rb->mb->kod, rb->block_marken[block]);
    }
}

static SPF_x64_adresse_t
x64_adresse_von(SPF_x64_reg_e basis)
{
    return (SPF_x64_adresse_t){ .basis = basis, .index = SPF_X64_REG_KEIN, .skala = 1 };
}

// Kopiert `anzahl` Bytes Stück für Stück; Ziel und Quelle sind gleich oder überlappen sich nicht. Benutzt R10 und XMM0
static void
x64_verbund_kopieren(SPF_x64_kodierer_t* kod, SPF_x64_adresse_t ziel, SPF_x64_adresse_t quelle, g32 anzahl)
{
    static const SPF_x64_mem_e laden[4] = {
        SPF_X64_MEM_LADEN_64, SPF_X64_MEM_LADEN_Z32, SPF_X64_MEM_LADEN_Z16, SPF_X64_MEM_LADEN_Z8 };
    static const SPF_x64_mem_e speichern[4] = {
        SPF_X64_MEM_SPEICHERN_64, SPF_X64_MEM_SPEICHERN_32, SPF_X64_MEM_SPEICHERN_16, SPF_X64_MEM_SPEICHERN_8 };
    g32 pos = 0;
    for (; anzahl - pos >= 16; pos += 16)
    {
        spf_x64_mem(kod, SPF_X64_MEM_MOVUPS_LADEN, SPF_X64_XMM0, x64_adresse_plus(quelle, pos));
        spf_x64_mem(kod, SPF_X64_MEM_MOVUPS_SPEICHERN, SPF_X64_XMM0, x64_adresse_plus(ziel, pos));
    }
    for (g32 art = 0; art < 4; ++art)
    {
        if (anzahl - pos >= 8 >> art)
        {
            spf_x64_mem(kod, laden[art], SPF_X64_R10, x64_adresse_plus(quelle, pos));
            spf_x64_mem(kod, speichern[art], SPF_X64_R10, x64_adresse_plus(ziel, pos));
            pos += 8 >> art;
        }
    }
}

// sss_fremd_stand_t in rt/sss_rt.c
#define X64_FREMD_IN_C    0
#define X64_FREMD_ERSETZT 4

static BIS_text_t
x64_fremd_stand(SPF_x64_ziel_e ziel)
{
    return bis_text(ziel == SPF_X64_ZIEL_WIN64 ? "sss_rt_fremd_versatz" : "sss_rt_fremd_stand");
}

// In Programmen mit Fasern um jeden Aufruf in C: Der Überwacher gibt den Platz eines Arbeiterfadens weg, der dort feststeckt
// (k/fibers.md, 5). Davor sind die Argumente schon in ihren Registern, danach die Ergebnisse noch in RAX, RDX, XMM0 und XMM1.
// Zwischen zwei Befehlen kann die Faser den Faden wechseln, deshalb steht in R10 nur, was in allen gleich ist
static void
x64_fremd_anfang(SPF_x64_modul_bau_t* mb)
{
    spf_x64_fadenlokal_holen(mb->kod, mb->ziel, x64_fremd_stand(mb->ziel));
    spf_x64_fadenlokal_setzen(mb->kod, mb->ziel, X64_FREMD_IN_C, 1);
}

static void
x64_fremd_ende(SPF_x64_modul_bau_t* mb)
{
    SPF_x64_kodierer_t* kod = mb->kod;
    spf_x64_fadenlokal_holen(kod, mb->ziel, x64_fremd_stand(mb->ziel));
    spf_x64_fadenlokal_setzen(kod, mb->ziel, X64_FREMD_IN_C, 0);
    spf_x64_fadenlokal_cmp_null(kod, mb->ziel, X64_FREMD_ERSETZT);
    g32 weiter = spf_x64_kod_marke_neu(kod);
    spf_x64_jcc_marke(kod, SPF_X64_BED_E, weiter);
    spf_x64_call_relok(kod, bis_text("sss_rt_fremd_ersetzt"));
    spf_x64_kod_marke_setzen(kod, weiter);
}

// Der Code aus SSS liegt dazwischen, ohne die Routinen, die die Adresse von errno holen, und ohne die Einstiege aus C
#define X64_CODE_ANFANG "sss_code_von"
#define X64_CODE_ENDE   "sss_code_bis"
// Unter drei abgelegten Werten: 32 Byte Schattenraum, und RSP wieder durch 16 teilbar
#define X64_FASER_CODE_PLATZ 40

static void
x64_code_marke(SPF_x64_modul_bau_t* mb, const char* name)
{
    SPF_x64_symbol_t sym = {
        .name = bis_text((char*)name),
        .sektion = SPF_X64_SEKT_TEXT,
        .versatz = spf_x64_kod_position(mb->kod),
        .ist_global = false,
        .ist_funktion = false,
    };
    bis_sf_hinzufügen(mb->speicher, &mb->symbole, sym);
}

static void
x64_aufruf_ausgeben(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_x64_ziel_e ziel = rb->mb->ziel;
    SPF_ir_routine_t* r = rb->routine;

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

    // Was in Register kommt, wird gesammelt und auf einmal bewegt: Die Quellen können selbst in
    // Argumentregistern liegen. Dazu gehört die Adresse eines indirekten Aufrufs
    SPF_x64_umzüge_t umzüge;
    bis_sf_init(&umzüge);
    w32 indirekt = ia->op == SPF_IR_OP_AUFRUF_INDIREKT || (fremd != NULL && fremd->ist_c_zeiger);
    if (indirekt)
    {
        x64_umzug_merken(rb, &umzüge, x64_platz_gpr(SPF_X64_R11), x64_platz(rb, ia->op1, 0));
    }

    // 1. Stapelargumente zuerst ablegen (nutzt nur Scratch RAX / XMM0)
    if (ziel == SPF_X64_ZIEL_WIN64)
    {
        g32 sp_off = 32;
        for (g32 k = 4; k < anzahl; ++k, sp_off += 8)
        {
            g32 aid = teil_wert[k];
            SPF_ir_typ_e at = x64_wert_typ(r, aid);
            if (spf_ir_typ_ist_bündel(at))
            {
                x64_wert_laden_xmm(rb, aid, SPF_X64_XMM0);
                spf_x64_movups_mx(kod, SPF_X64_RSP, sp_off, SPF_X64_XMM0);
                sp_off += 8;
            }
            else if (spf_ir_typ_ist_dezimal(at))
            {
                x64_wert_laden_xmm(rb, aid, SPF_X64_XMM0);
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
            w32 gleit = spf_x64_typ_in_xmm(x64_wert_typ(r, teil_wert[k]));
            x64_umzug_merken(rb, &umzüge,
                gleit ? x64_platz_xmm((SPF_x64_xmm_e)k) : x64_platz_gpr(spf_x64_abi_int_arg_reg(ziel, k)),
                x64_platz(rb, teil_wert[k], teil_nr[k]));
        }
        x64_umzüge_ausgeben(rb, &umzüge);
        for (g32 k = 0; c_variadisch && k < anzahl && k < 4; ++k)
        {
            if (spf_ir_typ_ist_dezimal(x64_wert_typ(r, teil_wert[k])))
            {
                // Win64: variable Argumente liest der Aufgerufene aus den Int-Registern; Fließkomma steht in beiden
                spf_x64_movq_rx(kod, spf_x64_abi_int_arg_reg(ziel, k), (SPF_x64_xmm_e)k);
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
            if (spf_x64_typ_in_xmm(at))
            {
                if (zwang || flt_idx >= 8)
                {
                    w32 bündel = spf_ir_typ_ist_bündel(at);
                    x64_wert_laden_xmm(rb, aid, SPF_X64_XMM0);
                    if (bündel) spf_x64_movups_mx(kod, SPF_X64_RSP, stack_idx * 8, SPF_X64_XMM0);
                    else        spf_x64_movsd_mx(kod, SPF_X64_RSP, stack_idx * 8, SPF_X64_XMM0);
                    stack_idx += bündel ? 2 : 1;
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
            if (fremd != NULL && (n64)k < bis_sf_anzahl(&fremd->parameter_stapel) &&
                bis_sf_wert(&fremd->parameter_stapel, (n64)k) != 0)
            {
                continue; // liegt schon auf dem Stapel
            }
            SPF_x64_platz_t quelle = x64_platz(rb, teil_wert[k], teil_nr[k]);
            if (spf_x64_typ_in_xmm(x64_wert_typ(r, teil_wert[k])))
            {
                if (flt_idx < 8)
                {
                    x64_umzug_merken(rb, &umzüge, x64_platz_xmm((SPF_x64_xmm_e)flt_idx), quelle);
                }
                flt_idx += 1;
            }
            else
            {
                if (int_idx < 6)
                {
                    x64_umzug_merken(rb, &umzüge, x64_platz_gpr(spf_x64_abi_int_arg_reg(ziel, int_idx)), quelle);
                }
                int_idx += 1;
            }
        }
        x64_umzüge_ausgeben(rb, &umzüge);
    }

    w32 überwacht = fremd != NULL && rb->mb->startet_fasern && !spf_ir_liefert_fehlerstelle(fremd);
    if (überwacht)
    {
        x64_fremd_anfang(rb->mb);
    }

    // SysV: Bei C-variadischen Aufrufen enthält AL die Zahl der benutzten Vektorregister (RAX ist hier kein Argument)
    if (c_variadisch && ziel != SPF_X64_ZIEL_WIN64)
    {
        spf_x64_mov_ri64(kod, SPF_X64_RAX, sysv_gleit_regs);
    }

    // Platz für den Verbund, den die Routine liefert
    g32 platz_bytes = spf_x64_auswahl_rückgabe_platz(rb->mb->modul, ia);
    SPF_x64_adresse_t platz = { .basis = SPF_X64_RBP, .index = SPF_X64_REG_KEIN, .skala = 1 };
    if (platz_bytes > 0)
    {
        g32 versatz = ia->ziel >= 0 && ia->ziel < rb->aw->wert_anzahl ? rb->aw->rückgabe_versatz[ia->ziel] : -1;
        platz.disp = (versatz >= 0 ? versatz : rb->aw->rückgabe_geteilt) - rb->alloka_basis;
        spf_x64_mem(kod, SPF_X64_MEM_LEA, (g32)SPF_X64_RAX, platz);
    }

    // 2. Direkter oder indirekter Aufruf; `fremd (…)` ruft die Adresse aus op1
    if (indirekt)
    {
        spf_x64_call_r64(kod, SPF_X64_R11);
    }
    else
    {
        g32 rid = (g32)ia->ganz_wert;
        spf_x64_call_relok(kod, rb->mb->routine_symbole[rid]);
    }
    x64_rufort(rb->mb, ia->rufstelle);
    if (überwacht)
    {
        x64_fremd_ende(rb->mb);
    }

    if (platz_bytes > 0 && ia->ziel >= 0 && ia->ziel < rb->aw->wert_anzahl && rb->aw->rückgabe_arena[ia->ziel])
    {
        x64_rt_aufruf_1_imm(kod, ziel, "sss_rt_alloka", platz_bytes);
        x64_verbund_kopieren(kod, x64_adresse_von(SPF_X64_RAX), platz, platz_bytes);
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
    if (fremd != NULL && spf_ir_typ_ist_ganzzahl(fremd->rückgabe_typ))
    {
        x64_ganzzahl_kanonisieren(kod, fremd->rückgabe_typ, SPF_X64_RAX);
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
        if (spf_ir_typ_ist_bündel(ia->typ))
        {
            spf_x64_movups_mx(kod, SPF_X64_RBP, -rb->letztes_erg0_versatz, SPF_X64_XMM0);
        }
        else if (spf_ir_typ_ist_dezimal(ia->typ))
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
        if (spf_x64_typ_in_xmm(ia->typ))
        {
            x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
        }
        else
        {
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
        }
    }
}

// Bringt `quelle` nach `ziel` und schneidet auf den schmalen Typ zu
static void
x64_ganzzahl_zuschneiden(SPF_x64_kodierer_t* kod, SPF_ir_typ_e typ, SPF_x64_reg_e ziel, SPF_x64_reg_e quelle)
{
    switch (typ)
    {
        case SPF_IR_TYP_G8:  spf_x64_movsx_r64_r8(kod, ziel, quelle); break;
        case SPF_IR_TYP_G16: spf_x64_movsx_r64_r16(kod, ziel, quelle); break;
        case SPF_IR_TYP_G32: spf_x64_movsxd_r64_r32(kod, ziel, quelle); break;
        case SPF_IR_TYP_N8:  spf_x64_movzx_r64_r8(kod, ziel, quelle); break;
        case SPF_IR_TYP_N16: spf_x64_movzx_r64_r16(kod, ziel, quelle); break;
        case SPF_IR_TYP_N32: spf_x64_mov_r32_r32(kod, ziel, quelle); break;
        default:             spf_x64_mov_rr(kod, ziel, quelle); break;
    }
}

// Bedingung aus AL als Bool ans Ziel
static void
x64_bool_speichern(SPF_x64_routine_bau_t* rb, g32 wert_id)
{
    SPF_x64_reg_e z = x64_ziel_gpr(rb, wert_id, SPF_X64_RAX);
    spf_x64_movzx_r64_r8(rb->mb->kod, z, SPF_X64_RAX);
    x64_wert_speichern_gpr(rb, wert_id, z);
}

// Der Befehl für D64 oder sein Gegenstück für D32. Eine Rechnung in float rundet genau wie eine in double mit
// anschließendem Runden: double hat für + - * : und die Wurzel mehr als doppelt so viele Stellen
static SPF_x64_sse_e
x64_sse_befehl(SPF_ir_typ_e typ, SPF_x64_sse_e op)
{
    if (typ != SPF_IR_TYP_D32)
    {
        return op;
    }
    return op == SPF_X64_SSE_UCOMISD ? SPF_X64_SSE_UCOMISS : (SPF_x64_sse_e)(0xF300U | ((n32)op & 0xFFU));
}

static void
x64_wandeln_ausgeben(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_ir_typ_e von = (SPF_ir_typ_e)ia->ganz_wert;
    SPF_ir_typ_e nach = ia->typ;

    if (spf_ir_typ_ist_dezimal(nach))
    {
        SPF_x64_xmm_e z = x64_ziel_xmm(rb, ia->ziel, SPF_X64_XMM0);
        if (spf_ir_typ_ist_dezimal(von))
        {
            SPF_ir_typ_e quelle = x64_wert_typ(rb->routine, ia->op1);
            x64_wert_laden_xmm(rb, ia->op1, z);
            if (quelle != nach && nach == SPF_IR_TYP_D32) spf_x64_cvtsd2ss(kod, z, z);
            if (quelle != nach && nach == SPF_IR_TYP_D64) spf_x64_cvtss2sd(kod, z, z);
            x64_wert_speichern_xmm(rb, ia->ziel, z);
            return;
        }
        if (von == SPF_IR_TYP_N64)
        {
            // Exakte vorzeichenlose uint64 -> double Konvertierung
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            g32 m_hoch = spf_x64_kod_marke_neu(kod);
            g32 m_ende = spf_x64_kod_marke_neu(kod);
            spf_x64_xorpd(kod, z, z);
            spf_x64_test_rr(kod, SPF_X64_RAX, SPF_X64_RAX);
            spf_x64_jcc_marke(kod, SPF_X64_BED_S, m_hoch);
            spf_x64_cvtsi2sd_xr(kod, z, SPF_X64_RAX);
            spf_x64_jmp_marke(kod, m_ende);
            spf_x64_kod_marke_setzen(kod, m_hoch);
            spf_x64_mov_rr(kod, SPF_X64_R10, SPF_X64_RAX);
            spf_x64_shr_r64_imm8(kod, SPF_X64_RAX, 1);
            spf_x64_and_ri32(kod, SPF_X64_R10, 1);
            spf_x64_or_rr(kod, SPF_X64_RAX, SPF_X64_R10);
            spf_x64_cvtsi2sd_xr(kod, z, SPF_X64_RAX);
            spf_x64_addsd(kod, z, z);
            spf_x64_kod_marke_setzen(kod, m_ende);
        }
        else
        {
            SPF_x64_reg_e q = x64_quelle_gpr(rb, ia->op1, SPF_X64_RAX);
            spf_x64_xorpd(kod, z, z); // CVTSI2SD ließe sonst auf den alten Inhalt warten
            spf_x64_cvtsi2sd_xr(kod, z, q);
        }
        x64_d64_als_typ(kod, nach, z);
        x64_wert_speichern_xmm(rb, ia->ziel, z);
        return;
    }

    if (nach == SPF_IR_TYP_BOOL)
    {
        if (spf_ir_typ_ist_dezimal(von))
        {
            SPF_x64_xmm_e q = x64_quelle_xmm(rb, ia->op1, SPF_X64_XMM0);
            spf_x64_xorpd(kod, SPF_X64_XMM1, SPF_X64_XMM1);
            spf_x64_sse_xx(kod, x64_sse_befehl(x64_wert_typ(rb->routine, ia->op1), SPF_X64_SSE_UCOMISD), q, SPF_X64_XMM1);
            spf_x64_setcc_r8(kod, SPF_X64_BED_NE, SPF_X64_RAX);
            spf_x64_setcc_r8(kod, SPF_X64_BED_P, SPF_X64_R10);
            spf_x64_or_rr(kod, SPF_X64_RAX, SPF_X64_R10);
        }
        else
        {
            SPF_x64_reg_e q = x64_quelle_gpr(rb, ia->op1, SPF_X64_RAX);
            spf_x64_test_rr(kod, q, q);
            spf_x64_setcc_r8(kod, SPF_X64_BED_NE, SPF_X64_RAX);
        }
        x64_bool_speichern(rb, ia->ziel);
        return;
    }

    // Ziel ist Ganzzahl / Zeiger
    SPF_x64_reg_e z = x64_ziel_gpr(rb, ia->ziel, SPF_X64_RAX);
    SPF_x64_reg_e q = z;
    if (spf_ir_typ_ist_dezimal(von))
    {
        SPF_x64_xmm_e komma = x64_quelle_xmm(rb, ia->op1, SPF_X64_XMM0);
        if (x64_wert_typ(rb->routine, ia->op1) == SPF_IR_TYP_D32) spf_x64_cvttss2si_rx(kod, z, komma);
        else                                                      spf_x64_cvttsd2si_rx(kod, z, komma);
    }
    else
    {
        q = x64_quelle_gpr(rb, ia->op1, SPF_X64_RAX);
    }
    x64_ganzzahl_zuschneiden(kod, nach, z, q);
    x64_wert_speichern_gpr(rb, ia->ziel, z);
}

// dst = dst op Wert, der Wert als Konstante, aus seinem Register oder aus dem Rahmen
static void
x64_alu_wert(SPF_x64_routine_bau_t* rb, w32 breit, SPF_x64_alu_e op, SPF_x64_reg_e dst, g32 wert_id)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_x64_platz_t p = x64_platz(rb, wert_id, 0);
    if (p.art == SPF_X64_PLATZ_KONST && (!breit || p.zahl == (g64)(g32)p.zahl))
    {
        spf_x64_alu_ri32(kod, breit, op, dst, (g32)(n32)(n64)p.zahl); // bei 32 Bit zählt nur die untere Hälfte
    }
    else if (p.art == SPF_X64_PLATZ_RAHMEN)
    {
        spf_x64_alu_rm(kod, breit, op, dst, SPF_X64_RBP, (g32)p.zahl);
    }
    else
    {
        spf_x64_alu_rr(kod, breit, op, dst, x64_quelle_gpr(rb, wert_id, SPF_X64_R10));
    }
}

static void
x64_sse_wert(SPF_x64_routine_bau_t* rb, SPF_x64_sse_e op, SPF_x64_xmm_e a, g32 wert_id)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_x64_platz_t p = x64_platz(rb, wert_id, 0);
    if (p.art == SPF_X64_PLATZ_RAHMEN)
    {
        spf_x64_sse_xm(kod, op, a, SPF_X64_RBP, (g32)p.zahl);
    }
    else if (p.art == SPF_X64_PLATZ_DEZIMAL)
    {
        d64 wert = 0.0;
        memcpy(&wert, &p.zahl, sizeof(wert));
        spf_x64_sse_x_rip_relok(kod, op, a, bis_text(".rdata"), (g64)x64_rodata_d64_hinzufügen(rb->mb, wert));
    }
    else
    {
        spf_x64_sse_xx(kod, op, a, x64_quelle_xmm(rb, wert_id, SPF_X64_XMM1));
    }
}

// Zweistellige Rechnung mit Kommazahlen, das Ergebnis entsteht möglichst gleich am Ziel
static void
x64_sse_rechnen(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, SPF_x64_sse_e op)
{
    SPF_x64_xmm_e z = x64_ziel_xmm(rb, ia->ziel, SPF_X64_XMM0);
    // Die Operanden werden nicht vertauscht: Bei zwei NaN entscheidet der erste
    if (x64_platz_gleich(x64_platz(rb, ia->op2, 0), x64_platz_xmm(z)) &&
        !x64_platz_gleich(x64_platz(rb, ia->op1, 0), x64_platz_xmm(z)))
    {
        z = SPF_X64_XMM0;
    }
    x64_wert_laden_xmm(rb, ia->op1, z);
    x64_sse_wert(rb, x64_sse_befehl(ia->typ, op), z, ia->op2);
    x64_wert_speichern_xmm(rb, ia->ziel, z);
}

// k bei 2^k, sonst -1
static g32
x64_zweierpotenz(n64 zahl)
{
    if (zahl == 0 || (zahl & (zahl - 1)) != 0)
    {
        return -1;
    }
    g32 k = 0;
    while ((zahl >> k) != 1)
    {
        k += 1;
    }
    return k;
}

// Rechnet dst = a op b für ADD, SUB, UND, ODER und XOR. Liefert das Register mit dem Ergebnis
static SPF_x64_reg_e
x64_alu_rechnen(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, SPF_x64_alu_e op, w32 breit)
{
    SPF_x64_reg_e z = x64_ziel_gpr(rb, ia->ziel, SPF_X64_RAX);
    g32 a = ia->op1;
    g32 b = ia->op2;
    SPF_x64_platz_t pa = x64_platz(rb, a, 0);
    SPF_x64_platz_t pb = x64_platz(rb, b, 0);
    SPF_x64_platz_t pz = x64_platz_gpr(z);
    w32 b_am_ziel = x64_platz_gleich(pb, pz) && !x64_platz_gleich(pa, pz);
    if (op != SPF_X64_ALU_SUB && (b_am_ziel || pa.art == SPF_X64_PLATZ_KONST))
    {
        a = ia->op2;
        b = ia->op1;
        b_am_ziel = false;
    }
    if (b_am_ziel || x64_platz_gleich(x64_platz(rb, b, 0), pz))
    {
        // Das Laden von a überschriebe b, außer beide sind derselbe Wert
        z = x64_platz_gleich(x64_platz(rb, a, 0), pz) ? z : SPF_X64_RAX;
    }
    x64_wert_laden_gpr(rb, a, z);
    x64_alu_wert(rb, breit, op, z, b);
    return z;
}

static void
x64_ganz_rechnen(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, w32 prüfen)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    w32 ist_add = (ia->op == SPF_IR_OP_ADD || ia->op == SPF_IR_OP_ADD_UMBRUCH);
    w32 ist_sub = (ia->op == SPF_IR_OP_SUB || ia->op == SPF_IR_OP_SUB_UMBRUCH);
    g32 breite = x64_typ_breite_bits(ia->typ);
    w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(ia->typ);
    prüfen = prüfen && spf_ir_typ_ist_ganzzahl(ia->typ);
    SPF_x64_bed_e überlauf = vorzeichenlos ? SPF_X64_BED_B : SPF_X64_BED_O;
    SPF_x64_reg_e z = x64_ziel_gpr(rb, ia->ziel, SPF_X64_RAX);

    if (prüfen && (breite < 32 || (vorzeichenlos && !ist_add && !ist_sub)))
    {
        // Die Prozessorbits für den Überlauf gibt es nur in genau dieser Breite, bei MUL nur in RAX
        x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
        x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RCX);
        if (ist_add)            spf_x64_add_rr_breite(kod, breite, SPF_X64_RAX, SPF_X64_RCX);
        else if (ist_sub)       spf_x64_sub_rr_breite(kod, breite, SPF_X64_RAX, SPF_X64_RCX);
        else if (vorzeichenlos) spf_x64_mul_rax_breite(kod, breite, SPF_X64_RCX);
        else if (breite == 8)   spf_x64_imul_r8_rax(kod, SPF_X64_RCX);
        else                    spf_x64_imul_rr_breite(kod, breite, SPF_X64_RAX, SPF_X64_RCX);
        spf_x64_jcc_marke(kod, überlauf, x64_falle(rb, ia, 1));
        x64_ganzzahl_zuschneiden(kod, ia->typ, z, SPF_X64_RAX);
        x64_wert_speichern_gpr(rb, ia->ziel, z);
        return;
    }

    w32 breit = breite == 64;
    SPF_x64_reg_e erg = z;
    if (ist_add || ist_sub)
    {
        // Ohne Prüfung rechnet LEA in drei Adressen und spart die Kopie
        SPF_x64_platz_t pa = x64_platz(rb, ia->op1, 0);
        SPF_x64_platz_t pb = x64_platz(rb, ia->op2, 0);
        g32 zahl = 0;
        w32 konst = x64_konst_32(rb, ia->op2, &zahl) && zahl != (-2147483647 - 1);
        if (!prüfen && pa.art == SPF_X64_PLATZ_GPR && pa.reg != (g32)z &&
            (konst || (ist_add && pb.art == SPF_X64_PLATZ_GPR && pb.reg != (g32)z)))
        {
            SPF_x64_adresse_t adr = { .basis = (SPF_x64_reg_e)pa.reg, .index = SPF_X64_REG_KEIN, .skala = 1 };
            if (konst) adr.disp = ist_sub ? -zahl : zahl;
            else       adr.index = (SPF_x64_reg_e)pb.reg;
            spf_x64_mem(kod, SPF_X64_MEM_LEA, (g32)z, adr);
            x64_ganzzahl_kanonisieren(kod, ia->typ, z);
            x64_wert_speichern_gpr(rb, ia->ziel, z);
            return;
        }
        erg = x64_alu_rechnen(rb, ia, ist_add ? SPF_X64_ALU_ADD : SPF_X64_ALU_SUB, breit);
    }
    else
    {
        g32 a = ia->op1;
        g32 b = ia->op2;
        if (x64_platz(rb, a, 0).art == SPF_X64_PLATZ_KONST)
        {
            a = ia->op2;
            b = ia->op1;
        }
        g32 zahl = 0;
        w32 konst = x64_konst_32(rb, b, &zahl);
        g32 potenz = konst && zahl > 0 ? x64_zweierpotenz((n64)zahl) : -1;
        if (konst && potenz >= 0 && !prüfen)
        {
            x64_wert_laden_gpr(rb, a, z);
            if (potenz > 0) spf_x64_shl_r64_imm8(kod, z, (n8)potenz);
            breit = true;
        }
        else if (konst)
        {
            spf_x64_imul_rri(kod, breit, z, x64_quelle_gpr(rb, a, SPF_X64_RAX), zahl);
        }
        else
        {
            if (x64_platz_gleich(x64_platz(rb, b, 0), x64_platz_gpr(z)))
            {
                g32 t = a;
                a = b;
                b = t;
            }
            SPF_x64_reg_e rb_reg = x64_quelle_gpr(rb, b, SPF_X64_R10);
            x64_wert_laden_gpr(rb, a, z);
            spf_x64_imul_rr_breite(kod, breit ? 64 : 32, z, rb_reg);
        }
    }
    if (prüfen)
    {
        spf_x64_jcc_marke(kod, überlauf, x64_falle(rb, ia, 1));
    }
    if (ia->typ == SPF_IR_TYP_N32 && !breit)
    {
        // Ein 32-Bit-Befehl hat die obere Hälfte schon geleert
        spf_x64_mov_rr(kod, z, erg);
    }
    else
    {
        x64_ganzzahl_zuschneiden(kod, ia->typ, z, erg);
    }
    x64_wert_speichern_gpr(rb, ia->ziel, z);
}

// RAX : -1 nach RAX bzw. den Rest nach RDX. Die kleinste G64-Zahl bricht um; der Befehl IDIV löste dabei einen Fehler
// aus. Schmalere Typen teilen in 64 Bit und kennen ihn nicht
static void
x64_durch_minus_eins(SPF_x64_kodierer_t* kod, w32 ist_div)
{
    if (ist_div) spf_x64_neg_r64(kod, SPF_X64_RAX);
    else         spf_x64_xor_r32_r32(kod, SPF_X64_RDX, SPF_X64_RDX);
}

// Teilen als Multiplikation: Der Quotient steht in den oberen 64 Bit von x * faktor, danach wird geschoben.
// `addieren`: der Faktor hätte 65 Bit, x kommt einmal dazu (Hacker's Delight, Kapitel 10; libdivide rechnet ebenso)
typedef struct SPF_x64_teiler_t
{
    n64 faktor;
    g32 schieben;
    w32 addieren;
} SPF_x64_teiler_t;

// `teiler` ist keine Zweierpotenz. schmal: Der Dividend passt in 32 Bit. Dann trifft der aufgerundete Kehrwert
// 2^64 : teiler immer, denn sein Fehler bleibt auch mit dem größten Dividenden unter einem Teil des Teilers
static SPF_x64_teiler_t
x64_teiler_berechnen(n64 teiler, w32 vorzeichenlos, w32 schmal)
{
    if (schmal)
    {
        return (SPF_x64_teiler_t){ .faktor = ~0ULL / teiler + 1 };
    }
    g32 stellen = 63;
    while ((teiler >> stellen) == 0)
    {
        stellen -= 1;
    }
    g32 hoch = vorzeichenlos ? stellen : stellen - 1;
    sss_u128 zähler = sss_128_neu(0, 1ULL << hoch);
    sss_u128 nenner = sss_128_neu(teiler, 0);
    sss_u128 faktor = {0};
    sss_u128 rest = {0};
    sss_128_rechnen(SSS_128_DIV, &faktor, zähler, nenner, 0, 0);
    sss_128_rechnen(SSS_128_MOD, &rest, zähler, nenner, 0, 0);
    if (teiler - rest.lo < (1ULL << stellen))
    {
        return (SPF_x64_teiler_t){ .faktor = faktor.lo + 1, .schieben = hoch };
    }
    n64 doppelt = rest.lo * 2;
    w32 mehr = doppelt >= teiler || doppelt < rest.lo;
    return (SPF_x64_teiler_t){ .faktor = faktor.lo * 2 + (mehr ? 2 : 1), .schieben = stellen, .addieren = true };
}

// Behält die unteren `bits` Bit
static void
x64_untere_bits(SPF_x64_kodierer_t* kod, SPF_x64_reg_e reg, g32 bits)
{
    if (bits < 32)
    {
        spf_x64_and_ri32(kod, reg, (g32)((1ULL << bits) - 1));
        return;
    }
    spf_x64_shl_r64_imm8(kod, reg, (n8)(64 - bits));
    spf_x64_shr_r64_imm8(kod, reg, (n8)(64 - bits));
}

// Teilt durch eine Konstante ohne DIV. false: geht nicht, es ist noch nichts ausgegeben
static w32
x64_durch_konstante(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, g64 teiler)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    w32 ist_div = ia->op == SPF_IR_OP_DIV;
    w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(ia->typ);
    w32 negativ = !vorzeichenlos && teiler < 0;
    n64 betrag = negativ ? 0 - (n64)teiler : (n64)teiler;
    if (negativ && (teiler == -1 || teiler == INT64_MIN))
    {
        return false;
    }
    SPF_x64_reg_e z = x64_ziel_gpr(rb, ia->ziel, SPF_X64_RAX);
    g32 potenz = x64_zweierpotenz(betrag);
    if (potenz >= 0 && (vorzeichenlos || potenz == 0))
    {
        if (potenz == 0 && !ist_div)
        {
            spf_x64_xor_r32_r32(kod, z, z);
        }
        else
        {
            x64_wert_laden_gpr(rb, ia->op1, z);
            if (!ist_div)        x64_untere_bits(kod, z, potenz);
            else if (potenz > 0) spf_x64_shr_r64_imm8(kod, z, (n8)potenz);
        }
        x64_ganzzahl_kanonisieren(kod, ia->typ, z);
        x64_wert_speichern_gpr(rb, ia->ziel, z);
        return true;
    }

    SPF_x64_reg_e erg = SPF_X64_RAX;
    if (potenz > 0)
    {
        // Geteilt wird zur Null hin: negative Zahlen vorher um 2^k - 1 anheben
        x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
        spf_x64_mov_rr(kod, SPF_X64_RDX, SPF_X64_RAX);
        if (potenz > 1) spf_x64_sar_r64_imm8(kod, SPF_X64_RDX, 63);
        spf_x64_shr_r64_imm8(kod, SPF_X64_RDX, (n8)(64 - potenz));
        spf_x64_alu_rr(kod, true, SPF_X64_ALU_ADD, SPF_X64_RAX, SPF_X64_RDX);
        if (ist_div)
        {
            spf_x64_sar_r64_imm8(kod, SPF_X64_RAX, (n8)potenz);
        }
        else
        {
            x64_untere_bits(kod, SPF_X64_RAX, potenz);
            spf_x64_alu_rr(kod, true, SPF_X64_ALU_SUB, SPF_X64_RAX, SPF_X64_RDX);
        }
    }
    else
    {
        w32 schmal = x64_typ_breite_bits(ia->typ) <= 32 && spf_x64_auswahl_kanonisch(rb->aw, ia->op1);
        SPF_x64_teiler_t t = x64_teiler_berechnen(betrag, vorzeichenlos, schmal);
        // Die Multiplikation braucht RAX und RDX; x muss sie überleben
        SPF_x64_reg_e x = x64_quelle_gpr(rb, ia->op1, SPF_X64_R11);
        if (x == SPF_X64_RAX || x == SPF_X64_RDX)
        {
            spf_x64_mov_rr(kod, SPF_X64_R11, x);
            x = SPF_X64_R11;
        }
        erg = SPF_X64_RDX;
        spf_x64_mov_ri64(kod, SPF_X64_RAX, (g64)t.faktor);
        if (vorzeichenlos)
        {
            spf_x64_mul_rax_breite(kod, 64, x);
            if (t.addieren)
            {
                // (x + Quotient) : 2, ohne überzulaufen
                spf_x64_mov_rr(kod, SPF_X64_RAX, x);
                spf_x64_alu_rr(kod, true, SPF_X64_ALU_SUB, SPF_X64_RAX, SPF_X64_RDX);
                spf_x64_shr_r64_imm8(kod, SPF_X64_RAX, 1);
                spf_x64_alu_rr(kod, true, SPF_X64_ALU_ADD, SPF_X64_RDX, SPF_X64_RAX);
            }
            if (t.schieben > 0) spf_x64_shr_r64_imm8(kod, SPF_X64_RDX, (n8)t.schieben);
        }
        else
        {
            spf_x64_imul_rax_r64(kod, x);
            if (t.addieren)     spf_x64_alu_rr(kod, true, SPF_X64_ALU_ADD, SPF_X64_RDX, x);
            if (t.schieben > 0) spf_x64_sar_r64_imm8(kod, SPF_X64_RDX, (n8)t.schieben);
            // Bis hier ist nach unten gerundet, bei negativen Zahlen fehlt 1
            spf_x64_mov_rr(kod, SPF_X64_RAX, SPF_X64_RDX);
            spf_x64_shr_r64_imm8(kod, SPF_X64_RAX, 63);
            spf_x64_alu_rr(kod, true, SPF_X64_ALU_ADD, SPF_X64_RDX, SPF_X64_RAX);
        }
        if (!ist_div)
        {
            if (betrag <= INT32_MAX)
            {
                spf_x64_imul_rri(kod, true, SPF_X64_RDX, SPF_X64_RDX, (g32)betrag);
            }
            else
            {
                spf_x64_mov_ri64(kod, SPF_X64_RAX, (g64)betrag);
                spf_x64_imul_rr_breite(kod, 64, SPF_X64_RDX, SPF_X64_RAX);
            }
            spf_x64_mov_rr(kod, SPF_X64_RAX, x);
            spf_x64_alu_rr(kod, true, SPF_X64_ALU_SUB, SPF_X64_RAX, SPF_X64_RDX);
            erg = SPF_X64_RAX;
        }
    }
    if (negativ && ist_div)
    {
        spf_x64_neg_r64(kod, erg);
    }
    x64_ganzzahl_zuschneiden(kod, ia->typ, z, erg);
    x64_wert_speichern_gpr(rb, ia->ziel, z);
    return true;
}

static void
x64_ganz_teilen(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    w32 ist_div = ia->op == SPF_IR_OP_DIV;
    w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(ia->typ);
    SPF_x64_reg_e z = x64_ziel_gpr(rb, ia->ziel, SPF_X64_RAX);
    g64 teiler = 0;
    w32 konst = spf_x64_auswahl_konstante(rb->aw, ia->op2, &teiler) && teiler != 0;
    if (konst && x64_durch_konstante(rb, ia, teiler))
    {
        return;
    }

    x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
    SPF_x64_reg_e t = x64_quelle_gpr(rb, ia->op2, SPF_X64_R10);
    if (!konst)
    {
        spf_x64_test_rr(kod, t, t);
        spf_x64_jcc_marke(kod, SPF_X64_BED_E, x64_falle(rb, ia, ist_div ? 2 : 3));
    }
    // Eine 32-Bit-Division ist auf vielen Prozessoren deutlich schneller. Sie gilt nur, wenn beide Werte
    // sicher in den Typ passen, und mit Vorzeichen nur ohne die Falle kleinste Zahl : -1
    w32 schmal = x64_typ_breite_bits(ia->typ) <= 32 && spf_x64_auswahl_kanonisch(rb->aw, ia->op1) &&
        (konst ? teiler == (vorzeichenlos ? (g64)(n32)teiler : (g64)(g32)teiler) && teiler != -1
               : vorzeichenlos && spf_x64_auswahl_kanonisch(rb->aw, ia->op2));
    if (vorzeichenlos)
    {
        spf_x64_xor_r32_r32(kod, SPF_X64_RDX, SPF_X64_RDX);
        if (schmal) spf_x64_div_r32(kod, t);
        else        spf_x64_div_r64(kod, t);
    }
    else if (schmal)
    {
        spf_x64_cdq(kod);
        spf_x64_idiv_r32(kod, t);
    }
    else if (konst && teiler == -1)
    {
        x64_durch_minus_eins(kod, ist_div);
    }
    else
    {
        w32 minus_eins_möglich = !konst && x64_typ_breite_bits(ia->typ) == 64;
        g32 teilen = spf_x64_kod_marke_neu(kod);
        g32 fertig = spf_x64_kod_marke_neu(kod);
        if (minus_eins_möglich)
        {
            spf_x64_alu_ri32(kod, true, SPF_X64_ALU_CMP, t, -1);
            spf_x64_jcc_marke(kod, SPF_X64_BED_NE, teilen);
            x64_durch_minus_eins(kod, ist_div);
            spf_x64_jmp_marke(kod, fertig);
        }
        spf_x64_kod_marke_setzen(kod, teilen);
        spf_x64_cqo(kod);
        spf_x64_idiv_r64(kod, t);
        spf_x64_kod_marke_setzen(kod, fertig);
    }
    x64_ganzzahl_zuschneiden(kod, ia->typ, z, ist_div ? SPF_X64_RAX : SPF_X64_RDX);
    x64_wert_speichern_gpr(rb, ia->ziel, z);
}

// Wann ein Vergleich nach seinem Befehl wahr ist. Bei D32/D64 zählt auf Gleichheit auch das Paritätsbit (NaN)
typedef struct SPF_x64_urteil_t
{
    SPF_x64_bed_e bed;
    w32 und_np;  // zusätzlich muss P = 0 sein
    w32 oder_p;  // auch wahr, wenn P = 1 ist
} SPF_x64_urteil_t;

static SPF_x64_urteil_t
x64_vergleichen(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    if (ia->op == SPF_IR_OP_LADEN)
    {
        spf_x64_cmp_mem8_null(kod, x64_adresse(rb, ia->op1, SPF_X64_R10, SPF_X64_R11));
        return (SPF_x64_urteil_t){ .bed = SPF_X64_BED_NE };
    }
    SPF_ir_typ_e op_typ = x64_wert_typ(rb->routine, ia->op1);
    if (spf_ir_typ_ist_dezimal(op_typ))
    {
        w32 tauschen = ia->op == SPF_IR_OP_KLEINER || ia->op == SPF_IR_OP_KLEINER_GLEICH;
        SPF_x64_xmm_e a = x64_quelle_xmm(rb, tauschen ? ia->op2 : ia->op1, SPF_X64_XMM0);
        x64_sse_wert(rb, x64_sse_befehl(op_typ, SPF_X64_SSE_UCOMISD), a, tauschen ? ia->op1 : ia->op2);
        switch (ia->op)
        {
            case SPF_IR_OP_GLEICH:   return (SPF_x64_urteil_t){ .bed = SPF_X64_BED_E, .und_np = true };
            case SPF_IR_OP_UNGLEICH: return (SPF_x64_urteil_t){ .bed = SPF_X64_BED_NE, .oder_p = true };
            case SPF_IR_OP_KLEINER:
            case SPF_IR_OP_GRÖSSER:  return (SPF_x64_urteil_t){ .bed = SPF_X64_BED_A };
            default:                 return (SPF_x64_urteil_t){ .bed = SPF_X64_BED_AE };
        }
    }
    w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(op_typ) || op_typ == SPF_IR_TYP_ZEIGER;
    SPF_x64_reg_e a = x64_quelle_gpr(rb, ia->op1, SPF_X64_RAX);
    g32 zahl = -1;
    if (x64_konst_32(rb, ia->op2, &zahl) && zahl == 0)
    {
        spf_x64_test_rr(kod, a, a); // setzt CF und OF auf 0 wie der Vergleich mit 0
    }
    else
    {
        x64_alu_wert(rb, true, SPF_X64_ALU_CMP, a, ia->op2);
    }
    switch (ia->op)
    {
        case SPF_IR_OP_UNGLEICH:       return (SPF_x64_urteil_t){ .bed = SPF_X64_BED_NE };
        case SPF_IR_OP_KLEINER:        return (SPF_x64_urteil_t){ .bed = vorzeichenlos ? SPF_X64_BED_B  : SPF_X64_BED_L };
        case SPF_IR_OP_KLEINER_GLEICH: return (SPF_x64_urteil_t){ .bed = vorzeichenlos ? SPF_X64_BED_BE : SPF_X64_BED_LE };
        case SPF_IR_OP_GRÖSSER:        return (SPF_x64_urteil_t){ .bed = vorzeichenlos ? SPF_X64_BED_A  : SPF_X64_BED_G };
        case SPF_IR_OP_GRÖSSER_GLEICH: return (SPF_x64_urteil_t){ .bed = vorzeichenlos ? SPF_X64_BED_AE : SPF_X64_BED_GE };
        default:                       return (SPF_x64_urteil_t){ .bed = SPF_X64_BED_E };
    }
}

// Die Bedingungen stehen paarweise nebeneinander, das unterste Bit kehrt sie um
static SPF_x64_urteil_t
x64_urteil_umkehren(SPF_x64_urteil_t u)
{
    return (SPF_x64_urteil_t){ .bed = (SPF_x64_bed_e)((n32)u.bed ^ 1U), .und_np = u.oder_p, .oder_p = u.und_np };
}

// Bedingung eines Sprungs; gefaltete Vergleiche werden erst hier ausgerechnet
static SPF_x64_urteil_t
x64_bedingung(SPF_x64_routine_bau_t* rb, g32 wert_id)
{
    w32 umkehren = false;
    while (rb->ra->orte[wert_id].art == SPF_X64_ORT_BEDINGUNG)
    {
        const SPF_ir_anweisung_t* ia = rb->aw->herkunft[rb->aw->wurzel[wert_id]];
        if (ia->op != SPF_IR_OP_NICHT)
        {
            SPF_x64_urteil_t u = x64_vergleichen(rb, ia);
            return umkehren ? x64_urteil_umkehren(u) : u;
        }
        umkehren = !umkehren;
        wert_id = ia->op1;
    }
    SPF_x64_reg_e r = x64_quelle_gpr(rb, wert_id, SPF_X64_RAX);
    spf_x64_test_rr(rb->mb->kod, r, r);
    return (SPF_x64_urteil_t){ .bed = umkehren ? SPF_X64_BED_E : SPF_X64_BED_NE };
}

// Springt nach `marke`, wenn das Urteil wahr ist
static void
x64_sprung_wenn(SPF_x64_routine_bau_t* rb, SPF_x64_urteil_t u, g32 marke)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    if (u.oder_p)
    {
        spf_x64_jcc_marke(kod, SPF_X64_BED_P, marke);
    }
    if (u.und_np)
    {
        g32 weiter = spf_x64_kod_marke_neu(kod);
        spf_x64_jcc_marke(kod, SPF_X64_BED_P, weiter);
        spf_x64_jcc_marke(kod, u.bed, marke);
        spf_x64_kod_marke_setzen(kod, weiter);
        return;
    }
    spf_x64_jcc_marke(kod, u.bed, marke);
}

// Liest einen Wert, ohne die Flags eines Vergleichs davor zu verändern
static SPF_x64_reg_e
x64_quelle_ohne_flags(SPF_x64_routine_bau_t* rb, g32 wert_id, SPF_x64_reg_e hilf)
{
    SPF_x64_platz_t p = x64_platz(rb, wert_id, 0);
    w32 null = (p.art == SPF_X64_PLATZ_KONST && p.zahl == 0) || p.art == SPF_X64_PLATZ_KEINER;
    if (!null)
    {
        return x64_quelle_gpr(rb, wert_id, hilf);
    }
    spf_x64_null_ohne_flags(rb->mb->kod, hilf);
    return hilf;
}

static void
x64_wählen(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    g32 unwahr = bis_sf_wert(&rb->routine->aufruf_argumente, (n64)ia->arg_start);
    SPF_x64_urteil_t u = x64_bedingung(rb, ia->op1);
    SPF_x64_reg_e w = x64_quelle_ohne_flags(rb, ia->op2, SPF_X64_R10);
    SPF_x64_reg_e z = x64_ziel_gpr(rb, ia->ziel, SPF_X64_RAX);
    // CMOV behält den Wert, der schon im Ziel steht. »Und nicht P« lässt sich nur umgekehrt ausdrücken
    if (u.und_np || (w == z && !u.oder_p))
    {
        w = x64_quelle_ohne_flags(rb, unwahr, SPF_X64_R11);
        unwahr = ia->op2;
        u = x64_urteil_umkehren(u);
    }
    SPF_x64_reg_e ab = w == z ? SPF_X64_RAX : z; // sonst ginge `w` verloren, bevor es gebraucht wird
    SPF_x64_reg_e s = x64_quelle_ohne_flags(rb, unwahr, ab);
    if (s != ab)
    {
        spf_x64_mov_rr(kod, ab, s);
    }
    if (u.oder_p)
    {
        spf_x64_cmovcc_rr(kod, SPF_X64_BED_P, ab, w);
    }
    spf_x64_cmovcc_rr(kod, u.bed, ab, w);
    x64_wert_speichern_gpr(rb, ia->ziel, ab);
}

static void
x64_verzweigung_ausgeben(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_x64_umzüge_t dann;
    SPF_x64_umzüge_t sonst;
    x64_block_kopien_sammeln(rb, &dann, ia->block_dann, ia->arg_start, ia->arg_anzahl);
    x64_block_kopien_sammeln(rb, &sonst, ia->block_sonst, ia->sonst_arg_start, ia->sonst_arg_anzahl);

    g64 fest = 0;
    if (spf_x64_auswahl_konstante(rb->aw, ia->op1, &fest))
    {
        x64_umzüge_ausgeben(rb, fest != 0 ? &dann : &sonst);
        x64_zum_block(rb, fest != 0 ? ia->block_dann : ia->block_sonst);
        return;
    }

    SPF_x64_urteil_t u = x64_bedingung(rb, ia->op1);
    w32 dann_leer = bis_sf_anzahl(&dann) == 0;
    w32 sonst_leer = bis_sf_anzahl(&sonst) == 0;
    if (sonst_leer && (!dann_leer || ia->block_dann == rb->folgender_block))
    {
        x64_sprung_wenn(rb, x64_urteil_umkehren(u), rb->block_marken[ia->block_sonst]);
        x64_umzüge_ausgeben(rb, &dann);
        x64_zum_block(rb, ia->block_dann);
    }
    else if (dann_leer)
    {
        x64_sprung_wenn(rb, u, rb->block_marken[ia->block_dann]);
        x64_umzüge_ausgeben(rb, &sonst);
        x64_zum_block(rb, ia->block_sonst);
    }
    else
    {
        g32 m_sonst = spf_x64_kod_marke_neu(kod);
        x64_sprung_wenn(rb, x64_urteil_umkehren(u), m_sonst);
        x64_umzüge_ausgeben(rb, &dann);
        spf_x64_jmp_marke(kod, rb->block_marken[ia->block_dann]);
        spf_x64_kod_marke_setzen(kod, m_sonst);
        x64_umzüge_ausgeben(rb, &sonst);
        x64_zum_block(rb, ia->block_sonst);
    }
}

// Zeiger, die nie `nichts` sind: eigener Speicher und Globale
static w32
x64_ist_nie_nichts(const SPF_x64_routine_bau_t* rb, g32 wert_id)
{
    SPF_x64_adress_teile_t t = spf_x64_auswahl_adresse(rb->aw, wert_id);
    const SPF_ir_anweisung_t* ia = t.basis >= 0 && t.basis < rb->aw->wert_anzahl
        ? rb->aw->herkunft[rb->aw->wurzel[t.basis]] : NULL;
    return ia != NULL && (ia->op == SPF_IR_OP_ALLOKA || ia->op == SPF_IR_OP_GLOBAL_ADRESSE ||
                          ia->op == SPF_IR_OP_KONST_TEXT || ia->op == SPF_IR_OP_VTABLE_ADRESSE);
}

// Wie sss_rt_kopieren und sss_rt_nullen: `nichts` meldet die Laufzeit, statt abzustürzen
static void
x64_auf_nichts_prüfen(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, g32 wert_id, SPF_x64_adresse_t adr)
{
    if (!x64_ist_nie_nichts(rb, wert_id) && adr.disp == 0)
    {
        spf_x64_test_rr(rb->mb->kod, adr.basis, adr.basis);
        spf_x64_jcc_marke(rb->mb->kod, SPF_X64_BED_E, x64_falle(rb, ia, 5));
    }
}

// Kleine Verbunde: erst alles laden, dann speichern, denn Ziel und Quelle dürfen sich überlappen
static void
x64_kopieren_direkt(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    static const SPF_x64_mem_e laden[4] = {
        SPF_X64_MEM_LADEN_64, SPF_X64_MEM_LADEN_Z32, SPF_X64_MEM_LADEN_Z16, SPF_X64_MEM_LADEN_Z8 };
    static const SPF_x64_mem_e speichern[4] = {
        SPF_X64_MEM_SPEICHERN_64, SPF_X64_MEM_SPEICHERN_32, SPF_X64_MEM_SPEICHERN_16, SPF_X64_MEM_SPEICHERN_8 };
    static const SPF_x64_reg_e hilf[4] = { SPF_X64_RAX, SPF_X64_R10, SPF_X64_RCX, SPF_X64_RDX }; // siehe x64_überschreibt

    // Adressen ohne Index (x64_auswahl.c); R11 und RAX tragen die Basis, wenn sie im Rahmen liegt
    SPF_x64_adresse_t z = x64_adresse(rb, ia->op1, SPF_X64_R11, SPF_X64_R11);
    SPF_x64_adresse_t q = x64_adresse(rb, ia->op2, SPF_X64_RAX, SPF_X64_RAX);
    x64_auf_nichts_prüfen(rb, ia, ia->op1, z);
    x64_auf_nichts_prüfen(rb, ia, ia->op2, q);

    g32 rest = (g32)ia->ganz_wert;
    g32 pos = 0;
    for (; rest - pos > SPF_X64_KOPIEREN_DIREKT; pos += SPF_X64_KOPIEREN_DIREKT)
    {
        spf_x64_mem(kod, SPF_X64_MEM_MOVUPS_LADEN, SPF_X64_XMM0, x64_adresse_plus(q, pos));
        spf_x64_mem(kod, SPF_X64_MEM_MOVUPS_LADEN, SPF_X64_XMM1, x64_adresse_plus(q, pos + 16));
        spf_x64_mem(kod, SPF_X64_MEM_MOVUPS_SPEICHERN, SPF_X64_XMM0, x64_adresse_plus(z, pos));
        spf_x64_mem(kod, SPF_X64_MEM_MOVUPS_SPEICHERN, SPF_X64_XMM1, x64_adresse_plus(z, pos + 16));
    }
    struct { w32 xmm; g32 reg; g32 art; g32 pos; } stücke[8];
    g32 anzahl = 0;
    g32 xmm = 0;
    for (; rest - pos >= 16 && xmm < 2; pos += 16, ++xmm)
    {
        stücke[anzahl].xmm = true;
        stücke[anzahl].reg = xmm;
        stücke[anzahl].art = 0;
        stücke[anzahl++].pos = pos;
    }
    // Der Rest (höchstens 15 Bytes) braucht bis zu vier Register; RAX trägt vielleicht noch die Quelle
    // und kommt darum zuletzt dran
    g32 ganz = 1;
    for (g32 art = 0; art < 4; ++art)
    {
        g32 größe = 8 >> art;
        if (rest - pos >= größe)
        {
            stücke[anzahl].xmm = false;
            stücke[anzahl].reg = (g32)hilf[ganz % 4];
            stücke[anzahl].art = art;
            stücke[anzahl++].pos = pos;
            pos += größe;
            ganz += 1;
        }
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        spf_x64_mem(kod, stücke[i].xmm ? SPF_X64_MEM_MOVUPS_LADEN : laden[stücke[i].art],
            stücke[i].reg, x64_adresse_plus(q, stücke[i].pos));
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        spf_x64_mem(kod, stücke[i].xmm ? SPF_X64_MEM_MOVUPS_SPEICHERN : speichern[stücke[i].art],
            stücke[i].reg, x64_adresse_plus(z, stücke[i].pos));
    }
}

// Nullt `anzahl` Bytes ab `adr` (ohne Index). Benutzt XMM0 und bei großen Bereichen R10
static void
x64_bytes_nullen(SPF_x64_kodierer_t* kod, SPF_x64_adresse_t adr, g32 anzahl)
{
    g32 pos = 0;
    if (anzahl >= 16)
    {
        spf_x64_xorpd(kod, SPF_X64_XMM0, SPF_X64_XMM0);
    }
    if (anzahl > 256)
    {
        // R10 zählt von -schleife bis 0
        g32 schleife = anzahl / 64 * 64;
        g32 anfang = spf_x64_kod_marke_neu(kod);
        SPF_x64_adresse_t ziel = adr;
        ziel.index = SPF_X64_R10;
        ziel.skala = 1;
        ziel.disp += schleife;
        spf_x64_mov_ri64(kod, SPF_X64_R10, -schleife);
        spf_x64_kod_marke_setzen(kod, anfang);
        for (g32 k = 0; k < 64; k += 16)
        {
            spf_x64_mem(kod, SPF_X64_MEM_MOVUPS_SPEICHERN, SPF_X64_XMM0, x64_adresse_plus(ziel, k));
        }
        spf_x64_alu_ri32(kod, true, SPF_X64_ALU_ADD, SPF_X64_R10, 64);
        spf_x64_jcc_marke(kod, SPF_X64_BED_NE, anfang);
        pos = schleife;
    }
    for (; anzahl - pos >= 16; pos += 16)
    {
        spf_x64_mem(kod, SPF_X64_MEM_MOVUPS_SPEICHERN, SPF_X64_XMM0, x64_adresse_plus(adr, pos));
    }
    for (g32 größe = 8; größe > 0; größe >>= 1)
    {
        if (anzahl - pos >= größe)
        {
            spf_x64_mem_imm(kod, größe * 8, x64_adresse_plus(adr, pos), 0);
            pos += größe;
        }
    }
}

static void
x64_nullen_direkt(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_adresse_t z = x64_adresse(rb, ia->op1, SPF_X64_R11, SPF_X64_R11);
    x64_auf_nichts_prüfen(rb, ia, ia->op1, z);
    x64_bytes_nullen(rb->mb->kod, z, (g32)ia->ganz_wert);
}

static void
x64_alloka_ausgeben(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    g64 größe = ia->ganz_wert > 0 ? ia->ganz_wert : 8;
    g32 versatz = rb->aw->alloka_versatz[ia->ziel];
    if (versatz < 0)
    {
        x64_rt_aufruf_1_imm(kod, rb->mb->ziel, "sss_rt_alloka", größe);
        x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
        return;
    }
    SPF_x64_adresse_t adr = {
        .basis = SPF_X64_RBP, .index = SPF_X64_REG_KEIN, .skala = 1, .disp = versatz - rb->alloka_basis };
    if (rb->aw->alloka_nullen[ia->ziel])
    {
        x64_bytes_nullen(kod, adr, ((g32)größe + 7) / 8 * 8); // der Platz ist auf 8 Bytes aufgerundet
    }
    if (rb->aw->art[ia->ziel] == SPF_X64_WERT_EIGEN)
    {
        SPF_x64_reg_e z = x64_ziel_gpr(rb, ia->ziel, SPF_X64_RAX);
        spf_x64_mem(kod, SPF_X64_MEM_LEA, (g32)z, adr);
        x64_wert_speichern_gpr(rb, ia->ziel, z);
    }
}

static void
x64_laden_ausgeben(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_x64_adresse_t adr = x64_adresse(rb, ia->op1, SPF_X64_R10, SPF_X64_R11);
    if (spf_x64_typ_in_xmm(ia->typ))
    {
        SPF_x64_xmm_e z = x64_ziel_xmm(rb, ia->ziel, SPF_X64_XMM0);
        spf_x64_mem(kod, ia->typ == SPF_IR_TYP_D32 ? SPF_X64_MEM_MOVSS_LADEN
            : ia->typ == SPF_IR_TYP_D64 ? SPF_X64_MEM_MOVSD_LADEN
            : spf_ir_typ_ist_breites_bündel(ia->typ) ? SPF_X64_MEM_VMOVUPS_LADEN : SPF_X64_MEM_MOVUPS_LADEN, (g32)z, adr);
        x64_wert_speichern_xmm(rb, ia->ziel, z);
        return;
    }
    if (ia->typ == SPF_IR_TYP_BOOL)
    {
        spf_x64_cmp_mem8_null(kod, adr);
        spf_x64_setcc_r8(kod, SPF_X64_BED_NE, SPF_X64_RAX);
        x64_bool_speichern(rb, ia->ziel);
        return;
    }
    SPF_x64_reg_e z = x64_ziel_gpr(rb, ia->ziel, SPF_X64_RAX);
    SPF_x64_mem_e befehl = SPF_X64_MEM_LADEN_64;
    switch (ia->typ)
    {
        case SPF_IR_TYP_G8:  befehl = SPF_X64_MEM_LADEN_S8; break;
        case SPF_IR_TYP_N8:  befehl = SPF_X64_MEM_LADEN_Z8; break;
        case SPF_IR_TYP_G16: befehl = SPF_X64_MEM_LADEN_S16; break;
        case SPF_IR_TYP_N16: befehl = SPF_X64_MEM_LADEN_Z16; break;
        case SPF_IR_TYP_G32: befehl = SPF_X64_MEM_LADEN_S32; break;
        case SPF_IR_TYP_N32: befehl = SPF_X64_MEM_LADEN_Z32; break;
        default: break;
    }
    spf_x64_mem(kod, befehl, (g32)z, adr);
    x64_wert_speichern_gpr(rb, ia->ziel, z);
}

static void
x64_speichern_ausgeben(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_x64_adresse_t adr = x64_adresse(rb, ia->op1, SPF_X64_R10, SPF_X64_R11);
    if (spf_x64_typ_in_xmm(ia->typ))
    {
        spf_x64_mem(kod, ia->typ == SPF_IR_TYP_D32 ? SPF_X64_MEM_MOVSS_SPEICHERN
            : ia->typ == SPF_IR_TYP_D64 ? SPF_X64_MEM_MOVSD_SPEICHERN
            : spf_ir_typ_ist_breites_bündel(ia->typ) ? SPF_X64_MEM_VMOVUPS_SPEICHERN : SPF_X64_MEM_MOVUPS_SPEICHERN,
            (g32)x64_quelle_xmm(rb, ia->op2, SPF_X64_XMM0), adr);
        return;
    }
    g32 breite = x64_typ_breite_bits(ia->typ);
    SPF_x64_platz_t wert = x64_platz(rb, ia->op2, 0);
    if (wert.art == SPF_X64_PLATZ_KONST && (breite < 64 || wert.zahl == (g64)(g32)wert.zahl))
    {
        g32 zahl = ia->typ == SPF_IR_TYP_BOOL ? (wert.zahl != 0) : (g32)(n32)(n64)wert.zahl;
        spf_x64_mem_imm(kod, breite, adr, zahl);
        return;
    }
    SPF_x64_reg_e q = x64_quelle_gpr(rb, ia->op2, SPF_X64_RAX);
    if (ia->typ == SPF_IR_TYP_BOOL && !spf_x64_auswahl_kanonisch(rb->aw, ia->op2))
    {
        spf_x64_test_rr(kod, q, q);
        spf_x64_setcc_r8(kod, SPF_X64_BED_NE, SPF_X64_RAX);
        q = SPF_X64_RAX;
    }
    spf_x64_mem(kod, breite == 8 ? SPF_X64_MEM_SPEICHERN_8 : breite == 16 ? SPF_X64_MEM_SPEICHERN_16
        : breite == 32 ? SPF_X64_MEM_SPEICHERN_32 : SPF_X64_MEM_SPEICHERN_64, (g32)q, adr);
}

static void
x64_adresse_ausgeben(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_x64_reg_e z = x64_ziel_gpr(rb, ia->ziel, SPF_X64_RAX);
    // Nur eine feste Adresse im Rahmen bringt schon einen Abstand mit
    SPF_x64_adresse_t adr = x64_adresse(rb, ia->op1, SPF_X64_RAX, SPF_X64_RAX);
    g64 vorab = adr.disp;
    g64 abstand = ia->ganz_wert;
    if (ia->op == SPF_IR_OP_ADRESSE_INDEX)
    {
        g64 index = 0;
        abstand = 0;
        if (spf_x64_auswahl_konstante(rb->aw, ia->op2, &index))
        {
            abstand = (g64)((n64)index * (n64)ia->ganz_wert);
        }
        else if (ia->ganz_wert == 1 || ia->ganz_wert == 2 || ia->ganz_wert == 4 || ia->ganz_wert == 8)
        {
            adr.index = x64_quelle_gpr(rb, ia->op2, SPF_X64_R10);
            adr.skala = (g32)ia->ganz_wert;
        }
        else
        {
            adr.index = SPF_X64_R10;
            g32 potenz = ia->ganz_wert > 0 ? x64_zweierpotenz((n64)ia->ganz_wert) : -1;
            if (potenz > 0)
            {
                x64_wert_laden_gpr(rb, ia->op2, SPF_X64_R10);
                spf_x64_shl_r64_imm8(kod, SPF_X64_R10, (n8)potenz);
            }
            else if (ia->ganz_wert == (g64)(g32)ia->ganz_wert)
            {
                spf_x64_imul_rri(
                    kod, true, SPF_X64_R10, x64_quelle_gpr(rb, ia->op2, SPF_X64_R10), (g32)ia->ganz_wert);
            }
            else
            {
                x64_wert_laden_gpr(rb, ia->op2, SPF_X64_R10);
                spf_x64_mov_ri64(kod, SPF_X64_R11, ia->ganz_wert);
                spf_x64_imul_rr_breite(kod, 64, SPF_X64_R10, SPF_X64_R11);
            }
        }
    }
    abstand += vorab;
    adr.disp = 0;
    if (abstand == (g64)(g32)abstand)
    {
        adr.disp = (g32)abstand;
    }
    else
    {
        spf_x64_mov_ri64(kod, SPF_X64_R10, abstand); // hier gibt es keinen Index
        adr.index = SPF_X64_R10;
    }
    if (adr.disp == 0 && adr.index == SPF_X64_REG_KEIN)
    {
        spf_x64_mov_rr(kod, z, adr.basis);
    }
    else
    {
        spf_x64_mem(kod, SPF_X64_MEM_LEA, (g32)z, adr);
    }
    x64_wert_speichern_gpr(rb, ia->ziel, z);
}

#include "spf/x64_bündel.c"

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
    if (x64_bündel_anweisung(rb, ia, überlauf_prüfung))
    {
        rb->mb->nutzt_bündel = true;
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
            x64_dezimal_laden(rb->mb, SPF_X64_XMM0, x64_dezimal_bits(ia->typ, ia->dezimal_wert));
            x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
        } break;

        case SPF_IR_OP_KOPIE:
            x64_umzug(rb, x64_platz(rb, ia->ziel, 0), x64_platz(rb, ia->op1, 0));
            break;

        case SPF_IR_OP_PARAMETER:
        {
            if (rb->aw->parameter_direkt)
            {
                break; // steht seit dem Kopf der Routine an seinem Ort
            }
            g32 p_idx = x64_param_position(rb->routine, (g32)ia->ganz_wert);
            g32 disp = -(rb->param_basis + p_idx * 8);
            if (spf_ir_typ_ist_bündel(ia->typ))
            {
                spf_x64_movups_xm(kod, SPF_X64_XMM0, SPF_X64_RBP, disp - 8); // zwei Plätze, der zweite liegt tiefer
                x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
            }
            else if (spf_ir_typ_ist_dezimal(ia->typ))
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
            if (spf_ir_typ_ist_dezimal(ia->typ))
            {
                x64_sse_rechnen(rb, ia,
                    ia->op == SPF_IR_OP_ADD || ia->op == SPF_IR_OP_ADD_UMBRUCH ? SPF_X64_SSE_ADDSD
                    : ia->op == SPF_IR_OP_SUB || ia->op == SPF_IR_OP_SUB_UMBRUCH ? SPF_X64_SSE_SUBSD
                    : SPF_X64_SSE_MULSD);
            }
            else
            {
                x64_ganz_rechnen(rb, ia, überlauf_prüfung &&
                    (ia->op == SPF_IR_OP_ADD || ia->op == SPF_IR_OP_SUB || ia->op == SPF_IR_OP_MUL));
            }
            break;

        case SPF_IR_OP_DIV:
        case SPF_IR_OP_MOD:
            if (ia->op == SPF_IR_OP_DIV && spf_ir_typ_ist_dezimal(ia->typ))
            {
                SPF_x64_platz_t teiler = x64_platz(rb, ia->op2, 0);
                g32 breite = x64_typ_breite_bits(ia->typ);
                if (teiler.art != SPF_X64_PLATZ_DEZIMAL || (n64)teiler.zahl << (65 - breite) == 0)
                {
                    // Prüfung auf 0.0 (ohne NaN fälschlich als 0 zu werten):
                    // Bei 0.0 und -0.0 sind alle Bits außer dem Vorzeichen 0
                    x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
                    spf_x64_add_rr_breite(kod, breite, SPF_X64_RAX, SPF_X64_RAX);
                    spf_x64_jcc_marke(kod, SPF_X64_BED_E, x64_falle(rb, ia, 2));
                }
                x64_sse_rechnen(rb, ia, SPF_X64_SSE_DIVSD);
            }
            else
            {
                x64_ganz_teilen(rb, ia);
            }
            break;

        case SPF_IR_OP_NEG:
            if (spf_ir_typ_ist_dezimal(ia->typ))
            {
                SPF_x64_xmm_e z = x64_ziel_xmm(rb, ia->ziel, SPF_X64_XMM0);
                x64_wert_laden_xmm(rb, ia->op1, z);
                spf_x64_mov_ri64(kod, SPF_X64_RAX,
                    ia->typ == SPF_IR_TYP_D32 ? 0x80000000LL : (g64)0x8000000000000000ULL);
                spf_x64_movq_xr(kod, SPF_X64_XMM1, SPF_X64_RAX);
                spf_x64_xorpd(kod, z, SPF_X64_XMM1);
                x64_wert_speichern_xmm(rb, ia->ziel, z);
            }
            else
            {
                SPF_x64_reg_e z = x64_ziel_gpr(rb, ia->ziel, SPF_X64_RAX);
                x64_wert_laden_gpr(rb, ia->op1, z);
                spf_x64_neg_r64(kod, z);
                x64_ganzzahl_kanonisieren(kod, ia->typ, z);
                x64_wert_speichern_gpr(rb, ia->ziel, z);
            }
            break;

        case SPF_IR_OP_GLEICH:
        case SPF_IR_OP_UNGLEICH:
        case SPF_IR_OP_KLEINER:
        case SPF_IR_OP_KLEINER_GLEICH:
        case SPF_IR_OP_GRÖSSER:
        case SPF_IR_OP_GRÖSSER_GLEICH:
        {
            SPF_x64_urteil_t u = x64_vergleichen(rb, ia);
            spf_x64_setcc_r8(kod, u.bed, SPF_X64_RAX);
            if (u.und_np || u.oder_p)
            {
                spf_x64_setcc_r8(kod, u.und_np ? SPF_X64_BED_NP : SPF_X64_BED_P, SPF_X64_R10);
                spf_x64_alu_rr(kod, false, u.und_np ? SPF_X64_ALU_AND : SPF_X64_ALU_OR, SPF_X64_RAX, SPF_X64_R10);
            }
            x64_bool_speichern(rb, ia->ziel);
        } break;

        case SPF_IR_OP_NICHT:
        {
            SPF_x64_reg_e q = x64_quelle_gpr(rb, ia->op1, SPF_X64_RAX);
            spf_x64_test_rr(kod, q, q);
            spf_x64_setcc_r8(kod, SPF_X64_BED_E, SPF_X64_RAX);
            x64_bool_speichern(rb, ia->ziel);
        } break;

        case SPF_IR_OP_BIT_NICHT:
        {
            SPF_x64_reg_e z = x64_ziel_gpr(rb, ia->ziel, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op1, z);
            spf_x64_not_r64(kod, z);
            x64_ganzzahl_kanonisieren(kod, ia->typ, z);
            x64_wert_speichern_gpr(rb, ia->ziel, z);
        } break;

        case SPF_IR_OP_BIT_UND:
        case SPF_IR_OP_BIT_ODER:
        case SPF_IR_OP_BIT_XOR:
            x64_wert_speichern_gpr(rb, ia->ziel, x64_alu_rechnen(rb, ia,
                ia->op == SPF_IR_OP_BIT_UND ? SPF_X64_ALU_AND
                : ia->op == SPF_IR_OP_BIT_ODER ? SPF_X64_ALU_OR : SPF_X64_ALU_XOR, true));
            break;

        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
        {
            // Der Prozessor nimmt die Weite selbst modulo 64
            SPF_x64_reg_e z = x64_ziel_gpr(rb, ia->ziel, SPF_X64_RAX);
            w32 links = ia->op == SPF_IR_OP_SCHIEBEN_LINKS;
            w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(ia->typ);
            g64 weite = 0;
            if (spf_x64_auswahl_konstante(rb->aw, ia->op2, &weite))
            {
                n8 w = (n8)((n64)weite & 63U);
                x64_wert_laden_gpr(rb, ia->op1, z);
                if (links)              spf_x64_shl_r64_imm8(kod, z, w);
                else if (vorzeichenlos) spf_x64_shr_r64_imm8(kod, z, w);
                else                    spf_x64_sar_r64_imm8(kod, z, w);
            }
            else
            {
                x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RCX);
                x64_wert_laden_gpr(rb, ia->op1, z);
                if (links)              spf_x64_shl_r64_cl(kod, z);
                else if (vorzeichenlos) spf_x64_shr_r64_cl(kod, z);
                else                    spf_x64_sar_r64_cl(kod, z);
            }
            if (links) x64_ganzzahl_kanonisieren(kod, ia->typ, z);
            x64_wert_speichern_gpr(rb, ia->ziel, z);
        } break;

        case SPF_IR_OP_WANDELN:
            x64_wandeln_ausgeben(rb, ia);
            break;

        case SPF_IR_OP_ALLOKA:
            x64_alloka_ausgeben(rb, ia);
            break;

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
        case SPF_IR_OP_ADRESSE_INDEX:
            x64_adresse_ausgeben(rb, ia);
            break;

        case SPF_IR_OP_LADEN:
            x64_laden_ausgeben(rb, ia);
            break;

        case SPF_IR_OP_SPEICHERN:
            x64_speichern_ausgeben(rb, ia);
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
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_R11);
            switch (ia->op)
            {
                case SPF_IR_OP_ATOMAR_LADEN:
                    if (breit) spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_R11, 0);
                    else spf_x64_mov_rm32_zext(kod, SPF_X64_RAX, SPF_X64_R11, 0);
                    break;
                case SPF_IR_OP_ATOMAR_ADDIEREN:
                    x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
                    spf_x64_lock_xadd_mr(kod, breit, SPF_X64_R11, SPF_X64_RAX);
                    break;
                case SPF_IR_OP_ATOMAR_TAUSCHEN_WENN:
                    x64_wert_laden_gpr(rb, bis_sf_wert(&rb->routine->aufruf_argumente, (n64)ia->arg_start), SPF_X64_R10);
                    x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
                    spf_x64_lock_cmpxchg_mr(kod, breit, SPF_X64_R11, SPF_X64_R10);
                    break;
                default:
                    x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
                    spf_x64_xchg_mr(kod, breit, SPF_X64_R11, SPF_X64_RAX);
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
            spf_x64_pop(kod, spf_x64_abi_int_arg_reg(ziel, 2));
            spf_x64_pop(kod, spf_x64_abi_int_arg_reg(ziel, 1));
            spf_x64_pop(kod, spf_x64_abi_int_arg_reg(ziel, 0));
            spf_x64_mov_rr(kod, spf_x64_abi_int_arg_reg(ziel, 3), SPF_X64_UMGEBUNG);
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

        case SPF_IR_OP_FASER_STARTEN:
        case SPF_IR_OP_ADRESSE_WARTEN:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, bis_sf_wert(&rb->routine->aufruf_argumente, (n64)ia->arg_start), SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            if (ia->op == SPF_IR_OP_FASER_STARTEN)
            {
                // Erst jetzt: Die Operanden können in Registern gelegen haben, die der Aufruf ändern darf
                spf_x64_sub_ri32(kod, SPF_X64_RSP, X64_FASER_CODE_PLATZ);
                spf_x64_lea_rip_relok(kod, spf_x64_abi_int_arg_reg(ziel, 0), bis_text(X64_CODE_ANFANG), 0);
                spf_x64_lea_rip_relok(kod, spf_x64_abi_int_arg_reg(ziel, 1), bis_text(X64_CODE_ENDE), 0);
                spf_x64_call_relok(kod, bis_text("sss_rt_faser_code"));
                spf_x64_add_ri32(kod, SPF_X64_RSP, X64_FASER_CODE_PLATZ);
            }
            spf_x64_pop(kod, spf_x64_abi_int_arg_reg(ziel, 2));
            spf_x64_pop(kod, spf_x64_abi_int_arg_reg(ziel, 1));
            spf_x64_pop(kod, spf_x64_abi_int_arg_reg(ziel, 0));
            if (ia->op == SPF_IR_OP_FASER_STARTEN)
            {
                spf_x64_mov_rr(kod, spf_x64_abi_int_arg_reg(ziel, 3), SPF_X64_UMGEBUNG);
            }
            spf_x64_call_relok(kod, bis_text(
                ia->op == SPF_IR_OP_FASER_STARTEN ? "sss_rt_faser_starten" : "sss_rt_adresse_warten"));
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        case SPF_IR_OP_FASER_NACHGEBEN:
            spf_x64_call_relok(kod, bis_text("sss_rt_faser_nachgeben"));
            break;

        case SPF_IR_OP_ADRESSE_WECKEN:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_R11);
            x64_rt_aufruf_2_int(kod, ziel, "sss_rt_adresse_wecken", SPF_X64_RAX, SPF_X64_R11);
            break;

        case SPF_IR_OP_FASER_DIENST:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_R11);
            x64_rt_aufruf_2_int(kod, ziel, "sss_rt_faser_dienst", SPF_X64_RAX, SPF_X64_R11);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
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
            if (ia->ganz_wert > 0 && ia->ganz_wert <= SPF_X64_NULLEN_DIREKT)
            {
                x64_nullen_direkt(rb, ia);
            }
            else if (ia->ganz_wert > 0)
            {
                x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
                x64_rt_aufruf_3_int(kod, ziel, "sss_rt_nullen", SPF_X64_RAX, SPF_X64_RAX, ia->ganz_wert);
            }
            break;

        case SPF_IR_OP_KOPIEREN:
            if (spf_x64_auswahl_kopie_entfällt(rb->aw, ia))
            {
                break;
            }
            if (ia->ganz_wert > 0 && spf_x64_auswahl_kopiert_direkt(rb->aw, ia))
            {
                x64_kopieren_direkt(rb, ia);
            }
            else if (ia->ganz_wert > 0)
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
            spf_x64_pop(kod, spf_x64_abi_int_arg_reg(ziel, 2));
            spf_x64_pop(kod, spf_x64_abi_int_arg_reg(ziel, 1));
            spf_x64_pop(kod, spf_x64_abi_int_arg_reg(ziel, 0));
            spf_x64_call_relok(kod, bis_text("sss_rt_kopieren"));
            break;

        case SPF_IR_OP_SPEICHER_SETZEN:
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, bis_sf_wert(&rb->routine->aufruf_argumente, (n64)ia->arg_start), SPF_X64_RAX);
            spf_x64_push(kod, SPF_X64_RAX);
            spf_x64_pop(kod, spf_x64_abi_int_arg_reg(ziel, 2));
            spf_x64_pop(kod, spf_x64_abi_int_arg_reg(ziel, 1));
            spf_x64_pop(kod, spf_x64_abi_int_arg_reg(ziel, 0));
            spf_x64_call_relok(kod, bis_text("sss_rt_speicher_setzen"));
            break;

        case SPF_IR_OP_STAPELVERLAUF:
            if (bis_sf_anzahl(&rb->mb->modul->rufstellen) == 0)
            {
                spf_x64_xor_r32_r32(kod, SPF_X64_RAX, SPF_X64_RAX);
                x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
                break;
            }
            x64_wert_laden_gpr(rb, ia->op1, SPF_X64_RAX);
            x64_wert_laden_gpr(rb, ia->op2, SPF_X64_R11);
            spf_x64_mov_rr(kod, spf_x64_abi_int_arg_reg(ziel, 2), SPF_X64_RBP);
            spf_x64_lea_rip_relok(kod, spf_x64_abi_int_arg_reg(ziel, 3), bis_text(".rdata$r"),
                (g64)rb->mb->ruftafel_relro_versatz);
            x64_rt_aufruf_2_int(kod, ziel, "sss_rt_stapelverlauf", SPF_X64_RAX, SPF_X64_R11);
            x64_rufort(rb->mb, ia->rufstelle);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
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
            if (ia->ganz_wert == SPF_MATHE_WURZEL)
            {
                SPF_x64_xmm_e z = x64_ziel_xmm(rb, ia->ziel, SPF_X64_XMM0);
                x64_wert_laden_xmm(rb, ia->op1, z);
                spf_x64_sse_xx(kod, x64_sse_befehl(ia->typ, SPF_X64_SSE_SQRTSD), z, z);
                x64_wert_speichern_xmm(rb, ia->ziel, z);
                break;
            }
            x64_wert_laden_d64(rb, ia->op1, SPF_X64_XMM0);
            if (ia->op2 != SPF_IR_WERT_UNGÜLTIG)
            {
                x64_wert_laden_d64(rb, ia->op2, SPF_X64_XMM1);
            }
            x64_rt_aufruf_0(kod, symbole[ia->ganz_wert]);
            x64_d64_als_typ(kod, ia->typ, SPF_X64_XMM0);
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
            spf_x64_pop(kod, spf_x64_abi_int_arg_reg(ziel, 2));
            spf_x64_pop(kod, spf_x64_abi_int_arg_reg(ziel, 1));
            spf_x64_pop(kod, spf_x64_abi_int_arg_reg(ziel, 0));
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
                if (spf_ir_typ_ist_bündel(ia->typ))
                {
                    spf_x64_movups_xm(kod, SPF_X64_XMM0, SPF_X64_RBP, -rb->letztes_erg0_versatz);
                    x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
                }
                else if (spf_ir_typ_ist_dezimal(ia->typ))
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
                if (spf_ir_typ_ist_bündel(ia->typ))
                {
                    spf_x64_mov_mr64(kod, SPF_X64_RBP, x64_128_temp(rb, 2), SPF_X64_RAX);
                    x64_rt_aufruf_1_imm(kod, ziel, "sss_rt_ergebnis_laden", ia->ganz_wert + 16);
                    spf_x64_mov_mr64(kod, SPF_X64_RBP, x64_128_temp(rb, 2) + 8, SPF_X64_RAX);
                    spf_x64_movups_xm(kod, SPF_X64_XMM0, SPF_X64_RBP, x64_128_temp(rb, 2));
                    x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
                }
                else if (spf_ir_typ_ist_dezimal(ia->typ))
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
                    x64_wert_laden_d64(rb, ia->op1, SPF_X64_XMM0);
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

        case SPF_IR_OP_PROZESSOR_KANN:
            x64_rt_aufruf_1_imm(kod, ziel, "sss_rt_prozessor_kann", ia->ganz_wert);
            x64_wert_speichern_gpr(rb, ia->ziel, SPF_X64_RAX);
            break;

        // Nur in unerreichbaren Routinen: erreichbare weist spf/bau.c vorher ab
        case SPF_IR_OP_WERKBANK:
            x64_rt_aufruf_1_imm(kod, ziel, "sss_rt_panik", 0);
            break;

        case SPF_IR_OP_SPRUNG:
        {
            SPF_x64_umzüge_t umzüge;
            x64_block_kopien_sammeln(rb, &umzüge, ia->block_dann, ia->arg_start, ia->arg_anzahl);
            x64_umzüge_ausgeben(rb, &umzüge);
            x64_zum_block(rb, ia->block_dann);
        } break;

        case SPF_IR_OP_VERZWEIGUNG:
            x64_verzweigung_ausgeben(rb, ia);
            break;

        case SPF_IR_OP_WÄHLEN:
            x64_wählen(rb, ia);
            break;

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
                    if (spf_ir_typ_byte_größe(x64_wert_typ(rb->routine, aid)) == 16)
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
                else if (spf_x64_typ_in_xmm(rb->routine->rückgabe_typ))
                {
                    x64_wert_laden_xmm(rb, erg0, SPF_X64_XMM0);
                }
                else
                {
                    x64_wert_laden_gpr(rb, erg0, SPF_X64_RAX);
                }
            }
            else if (rb->rückgabe_bytes > 0 && ia->op1 != SPF_IR_WERT_UNGÜLTIG)
            {
                SPF_x64_adresse_t quelle = x64_adresse(rb, ia->op1, SPF_X64_RAX, SPF_X64_RAX);
                x64_auf_nichts_prüfen(rb, ia, ia->op1, quelle);
                spf_x64_mov_rm64(kod, SPF_X64_R11, SPF_X64_RBP, -rb->rückgabe_zeiger);
                x64_verbund_kopieren(kod, x64_adresse_von(SPF_X64_R11), quelle, rb->rückgabe_bytes);
                spf_x64_mov_rr(kod, SPF_X64_RAX, SPF_X64_R11);
            }
            else if (ia->op1 != SPF_IR_WERT_UNGÜLTIG)
            {
                if (spf_ir_typ_ist_128(rb->routine->rückgabe_typ))
                {
                    x64_128_laden(rb, ia->op1, SPF_X64_RAX, SPF_X64_RDX);
                }
                else if (spf_x64_typ_in_xmm(rb->routine->rückgabe_typ))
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
            if (rb->folgender_block != SPF_X64_EPILOG_FOLGT)
            {
                spf_x64_jmp_marke(kod, rb->epilog_marke);
            }
        } break;

        default:
            break;
    }
}

// Bringt die Parameter aus den Registern der ABI und vom Stapel des Aufrufers auf einmal an ihren Ort
static void
x64_parameter_verteilen(SPF_x64_routine_bau_t* rb, const SPF_ir_typ_e* param_teile, g32 param_anz)
{
    SPF_x64_platz_t* quellen = (SPF_x64_platz_t*)rb->mb->speicher->Anfordern(
        rb->mb->speicher, (g64)(param_anz + 1) * (g64)sizeof(SPF_x64_platz_t));
    w32 win = rb->mb->ziel == SPF_X64_ZIEL_WIN64;
    g32 int_idx = 0;
    g32 flt_idx = 0;
    g32 stack_idx = 0;
    g32 stelle = 0;
    for (g32 p = 0; p < param_anz; ++p)
    {
        w32 bündel = spf_ir_typ_ist_bündel(param_teile[p]);
        w32 gleit = spf_x64_typ_in_xmm(param_teile[p]);
        g32 nr = win ? stelle++ : gleit ? flt_idx++ : int_idx++;
        if (nr < (win ? 4 : gleit ? 8 : 6))
        {
            quellen[p] = gleit
                ? x64_platz_xmm((SPF_x64_xmm_e)nr) : x64_platz_gpr(spf_x64_abi_int_arg_reg(rb->mb->ziel, nr));
        }
        else
        {
            // über Rücksprungadresse und altem RBP, unter Win64 auch über dem Schattenbereich
            quellen[p] = x64_platz_rahmen((win ? 48 : 16) + stack_idx * 8);
            quellen[p].bündel = bündel;
            stack_idx += bündel ? 2 : 1;
        }
        p += bündel ? 1 : 0; // belegt in `param_teile` zwei Einträge, nach der ABI aber ein Register
    }

    SPF_x64_umzüge_t umzüge;
    bis_sf_init(&umzüge);
    if (bis_sf_anzahl(&rb->routine->blöcke) > 0)
    {
        SPF_ir_block_t* b = bis_sf_element(&rb->routine->blöcke, 0);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
            if (ia->op != SPF_IR_OP_PARAMETER || spf_x64_auswahl_entfällt(rb->aw, ia))
            {
                continue;
            }
            g32 pos = x64_param_position(rb->routine, (g32)ia->ganz_wert);
            g32 teile = spf_ir_typ_ist_128(ia->typ) ? 2 : 1;
            for (g32 t = 0; t < teile && pos + t < param_anz; ++t)
            {
                x64_umzug_merken(rb, &umzüge, x64_platz(rb, ia->ziel, t), quellen[pos + t]);
            }
        }
    }
    x64_umzüge_ausgeben(rb, &umzüge);
}

// Die Frage nach dem Prozessor am Eintritt und die Panik danach laufen auch, wo es AVX nicht gibt. Ein solcher Block
// kommt ohne VEX aus, wenn er kein breites Bündel anfasst
static w32
x64_block_ohne_avx(const SPF_x64_routine_bau_t* rb, const SPF_ir_block_t* b)
{
    w32 erg = false;
    for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
    {
        const SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
        if (spf_ir_typ_ist_breites_bündel(ia->typ) ||
            spf_ir_typ_ist_breites_bündel(x64_wert_typ(rb->routine, ia->op1)) || ia->op == SPF_IR_OP_SPRUNG ||
            (ia->op == SPF_IR_OP_VERZWEIGUNG && ia->arg_anzahl + ia->sonst_arg_anzahl > 0))
        {
            return false;
        }
        erg = erg || ia->op == SPF_IR_OP_PANIK || (ia->op == SPF_IR_OP_PROZESSOR_KANN && ia->ganz_hoch == 1);
    }
    return erg;
}

static void
x64_block_ausgeben(SPF_x64_routine_bau_t* rb, SPF_x64_insp_routine_t* insp, g32 block, g32 folgender)
{
    SPF_x64_modul_bau_t* mb = rb->mb;
    SPF_x64_kodierer_t* kod = mb->kod;
    rb->folgender_block = folgender;
    if (rb->routine->prozessor >= SPF_PROZESSOR_AVX2)
    {
        kod->vex = !x64_block_ohne_avx(rb, bis_sf_element(&rb->routine->blöcke, (n64)block));
        kod->oben_benutzt = kod->vex && rb->hat_breite;
    }
    spf_x64_kod_marke_setzen(kod, rb->block_marken[block]);
    SPF_ir_block_t* b = bis_sf_element(&rb->routine->blöcke, (n64)block);
    const SPF_ir_anweisung_t* schluss = bis_sf_letztes(&b->anweisungen);
    for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
    {
        SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
        if (spf_x64_auswahl_entfällt(rb->aw, ia) && ia->op != SPF_IR_OP_ALLOKA) // sie nullt noch ihren Platz
        {
            continue;
        }
        if (mb->insp.voll && ia->op != SPF_IR_OP_ALLOKA && ia->op != SPF_IR_OP_PARAMETER &&
            ia->op != SPF_IR_OP_SPRUNG &&
            (schluss->op != SPF_IR_OP_RÜCKGABE || !x64_insp_zeile_wiederholt(mb, insp, ia->ort, schluss->ort)))
        {
            x64_insp_zeile(mb, insp, ia->ort);
        }
        x64_anweisung_ausgeben(rb, ia);
        if (rb->merkplatz_anzahl > 0 && ia->ziel >= 0 && ia->ziel < rb->ra->wert_anzahl &&
            rb->merkplätze[ia->ziel] > 0)
        {
            x64_wert_laden_gpr(rb, ia->ziel, SPF_X64_RAX);
            spf_x64_mov_mr64(
                kod, SPF_X64_RBP, -(rb->merk_basis + (rb->merkplätze[ia->ziel] - 1) * 8), SPF_X64_RAX);
        }
    }
}

// Blöcke, die in einer Panik enden, stehen hinter dem Epilog: Der übliche Weg läuft dann ohne Sprung durch.
// Mit --inspektion bleibt die Reihenfolge des Quelltexts
static w32
x64_block_ist_kalt(const SPF_x64_routine_bau_t* rb, n64 block)
{
    SPF_ir_block_t* b = bis_sf_element(&rb->routine->blöcke, block);
    return block > 0 && !rb->mb->insp.voll && bis_sf_anzahl(&b->anweisungen) > 0 &&
           bis_sf_letztes(&b->anweisungen)->op == SPF_IR_OP_PANIK;
}

// Welcher Block auf `block` folgt: lieber einer, zu dem er ohnehin springt, dann fällt der Sprung weg. Eine
// innerste Schleife bleibt beisammen, auch wenn der Weg aus ihr heraus kürzer wäre; in ihr sind noch `offen` Blöcke
static g32
x64_folgenden_wählen(const SPF_x64_routine_bau_t* rb, const n8* fertig, g32 block, g32 erster_offener, g32 offen)
{
    const g32* innerste = rb->aw->innerste_schleife;
    const SPF_ir_anweisung_t* schluss = bis_sf_letztes(&bis_sf_element(&rb->routine->blöcke, (n64)block)->anweisungen);
    g32 ziele[2] = {
        schluss->op == SPF_IR_OP_VERZWEIGUNG || schluss->op == SPF_IR_OP_SPRUNG ? schluss->block_dann : -1,
        schluss->op == SPF_IR_OP_VERZWEIGUNG ? schluss->block_sonst : -1,
    };
    for (g32 lauf = offen > 0 ? 0 : 1; lauf < 2; ++lauf)
    {
        for (g32 k = 0; k < 2; ++k)
        {
            if (ziele[k] >= 0 && !fertig[ziele[k]] && (lauf == 1 || innerste[ziele[k]] == innerste[block]))
            {
                return ziele[k];
            }
        }
        for (g32 b = erster_offener; lauf == 0 && b >= 0 && (n64)b < bis_sf_anzahl(&rb->routine->blöcke); ++b)
        {
            if (!fertig[b] && innerste[b] == innerste[block])
            {
                return b;
            }
        }
    }
    return erster_offener;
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
    if (!mb->insp.voll)
    {
        routine = spf_opt_routine_sprünge_ersetzen(mb->speicher, routine, mb->modul->sicherheits_modus);
    }
    const SPF_x64_auswahl_t* aw = spf_x64_auswahl_berechnen(mb->speicher, mb->modul, routine, !mb->insp.voll);
    spf_x64_regalloc_berechnen(mb->speicher, ra, routine, aw, mb->ziel);
    mb->statistik.gpr_zugewiesen += (n32)ra->gpr_zugewiesen;
    mb->statistik.xmm_zugewiesen += (n32)ra->xmm_zugewiesen;
    mb->statistik.spill_anzahl   += (n32)ra->spill_anzahl;

    SPF_x64_routine_bau_t rb = {0};
    rb.mb = mb;
    rb.routine = routine;
    rb.ra = ra;
    rb.aw = aw;
    bis_sf_init(&rb.panik_stellen);
    n64 rufort_anfang = bis_sf_anzahl(&mb->ruforte);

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

    // Routine scannen: max_call_args, max_par_args, UMGEBUNG_SETZEN
    g32 max_call_args = 0;
    n64 block_anz = bis_sf_anzahl(&routine->blöcke);
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, bi);
        n64 a_anz = bis_sf_anzahl(&b->anweisungen);
        for (n64 ai = 0; ai < a_anz; ++ai)
        {
            SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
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
        else if (spf_ir_typ_ist_bündel(t))
        {
            param_teile[pos++] = t;
            param_teile[pos++] = t; // die zweiten 8 Byte; die Leser überspringen sie
        }
        else
        {
            param_teile[pos++] = t;
        }
    }
    g32 cur = rb.gesicherte_gpr_anzahl * 8;

    rb.xmm_save_basis = cur + 16;
    cur += rb.gesicherte_xmm_anzahl * 16;

    rb.param_basis = cur + 8;
    if (!aw->parameter_direkt) cur += param_anz * 8;

    // RBP und alles, was durch 16 teilbar darunter liegt, ist auf 16 Byte ausgerichtet: SSE-Befehle dürfen
    // ausgelagerte Bündel unmittelbar lesen
    cur = (cur + 15) / 16 * 16;
    rb.spill_basis = cur + 8;
    cur += ra->spill_anzahl * 8;

    cur = (cur + 15) / 16 * 16 + (aw->rahmen_bytes + 15) / 16 * 16;
    rb.alloka_basis = cur;

    rb.rückgabe_bytes = spf_x64_auswahl_rückgabe_platz_von(routine);
    rb.rückgabe_zeiger = cur + 8;
    if (rb.rückgabe_bytes > 0) cur += 8;

    rb.marke_versatz = cur + 8;
    if (aw->hat_arena_alloka) cur += 8;

    rb.umg_versatz = cur + 8;
    if (rb.hat_umgebung_setzen) cur += 8;

    rb.ret_versatz = cur + 8;
    if (aw->hat_arena_alloka || rb.hat_umgebung_setzen) cur += 16;
    if (aw->hat_arena_alloka || rb.hat_umgebung_setzen) rb.ret_versatz += 8; // unten: [ret], darüber: obere Hälfte

    rb.letztes_erg0_versatz = cur + 16;
    if (rb.hat_ergebnis) cur += 16;

    cur = (cur + 48 + 15) / 16 * 16; // drei 128-Bit-Zwischenspeicher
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
    rb.trap_nichts_marke = spf_x64_kod_marke_neu(kod);

    // Eine Routine mit `#prozessor /Avx2` rechnet ganz in VEX: SSE-Befehle dazwischen müssten die oberen Hälften der
    // Register bewahren und würden darauf warten
    // (x64_block_ausgeben). Der Kopf rechnet noch nicht und bleibt bei SSE
    for (n64 v = 0; v < bis_sf_anzahl(&routine->wert_typen) && !rb.hat_breite; ++v)
    {
        rb.hat_breite = spf_ir_typ_ist_breites_bündel(bis_sf_wert(&routine->wert_typen, v));
    }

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
    if (rb.rückgabe_bytes > 0)
    {
        spf_x64_mov_mr64(kod, SPF_X64_RBP, -rb.rückgabe_zeiger, SPF_X64_RAX);
    }
    for (g32 i = 0; i < rb.gesicherte_xmm_anzahl; ++i)
    {
        spf_x64_movups_mx(kod, SPF_X64_RBP, -(rb.xmm_save_basis + i * 16), rb.gesicherte_xmms[i]);
    }

    if (aw->parameter_direkt)
    {
        x64_parameter_verteilen(&rb, param_teile, param_anz);
    }
    // Sonst alle in den Rahmen sichern (vor jedem Helper-Aufruf!)
    else if (mb->ziel == SPF_X64_ZIEL_WIN64)
    {
        g32 quell_disp = 48;
        for (g32 p = 0, stelle = 0; p < param_anz; ++p, ++stelle)
        {
            SPF_ir_typ_e pt = param_teile[p];
            g32 ziel_disp = -(rb.param_basis + p * 8);
            if (spf_ir_typ_ist_bündel(pt))
            {
                x64_bündel_parameter_sichern(kod, ziel_disp - 8, stelle < 4 ? stelle : -1, &quell_disp);
                p += 1;
            }
            else if (stelle < 4)
            {
                if (spf_ir_typ_ist_dezimal(pt))
                {
                    spf_x64_movsd_mx(kod, SPF_X64_RBP, ziel_disp, (SPF_x64_xmm_e)stelle);
                }
                else
                {
                    spf_x64_mov_mr64(kod, SPF_X64_RBP, ziel_disp, spf_x64_abi_int_arg_reg(mb->ziel, stelle));
                }
            }
            else
            {
                spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, quell_disp);
                spf_x64_mov_mr64(kod, SPF_X64_RBP, ziel_disp, SPF_X64_RAX);
                quell_disp += 8;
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
            if (spf_ir_typ_ist_bündel(pt))
            {
                g32 quell_disp = 16 + stack_idx * 8;
                x64_bündel_parameter_sichern(kod, ziel_disp - 8, flt_idx < 8 ? flt_idx : -1, &quell_disp);
                stack_idx = (quell_disp - 16) / 8;
                flt_idx += 1;
                p += 1;
            }
            else if (spf_ir_typ_ist_dezimal(pt))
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
                    spf_x64_mov_mr64(kod, SPF_X64_RBP, ziel_disp, spf_x64_abi_int_arg_reg(mb->ziel, int_idx));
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
    if (aw->hat_arena_alloka)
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
    n8* fertig = (n8*)mb->speicher->Anfordern(mb->speicher, (g64)block_anz + 1);
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        fertig[bi] = x64_block_ist_kalt(&rb, bi) ? 1 : 0;
    }
    n64 erster_offener = 0;
    // Je Kopf einer innersten Schleife: Blöcke, die noch fehlen
    g32* offen = (g32*)mb->speicher->Anfordern(mb->speicher, ((g64)block_anz + 1) * (g64)sizeof(g32));
    memset(offen, 0, ((size_t)block_anz + 1) * sizeof(g32));
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        if (!fertig[bi] && aw->innerste_schleife[bi] >= 0) offen[aw->innerste_schleife[bi]] += 1;
    }
    g32 schleife = -1; // Kopf der innersten Schleife, deren Blöcke gerade an der Reihe sind
    n32 schleife_von = 0;
    for (g32 block = block_anz > 0 ? 0 : SPF_X64_EPILOG_FOLGT; block >= 0;)
    {
        fertig[block] = 1;
        while (erster_offener < block_anz && fertig[erster_offener])
        {
            erster_offener += 1;
        }
        g32 folgender = erster_offener < block_anz ? (g32)erster_offener : SPF_X64_EPILOG_FOLGT;
        if (!mb->insp.voll)
        {
            g32 kopf = aw->innerste_schleife[block];
            if (kopf != schleife)
            {
                schleife = kopf;
                schleife_von = spf_x64_kod_position(kod);
            }
            if (kopf >= 0) offen[kopf] -= 1;
            folgender = x64_folgenden_wählen(&rb, fertig, block, folgender, kopf >= 0 ? offen[kopf] : 0);
        }
        x64_block_ausgeben(&rb, insp, block, folgender);
        if (schleife >= 0 && offen[schleife] == 0)
        {
            spf_x64_kod_schleife_ausrichten(kod, schleife_von, spf_x64_kod_position(kod));
        }
        block = folgender;
    }

    // === EPILOG ===
    kod->vex = routine->prozessor >= SPF_PROZESSOR_AVX2;
    kod->oben_benutzt = rb.hat_breite;
    x64_insp_zeile(mb, insp, ende_ort);
    spf_x64_kod_marke_setzen(kod, rb.epilog_marke);
    if (aw->hat_arena_alloka || rb.hat_umgebung_setzen)
    {
        if (spf_ir_typ_ist_bündel(routine->rückgabe_typ))
            spf_x64_movups_mx(kod, SPF_X64_RBP, -rb.ret_versatz, SPF_X64_XMM0);
        else if (spf_ir_typ_ist_dezimal(routine->rückgabe_typ))
            spf_x64_movsd_mx(kod, SPF_X64_RBP, -rb.ret_versatz, SPF_X64_XMM0);
        else
            spf_x64_mov_mr64(kod, SPF_X64_RBP, -rb.ret_versatz, SPF_X64_RAX);
        if (spf_ir_typ_ist_128(routine->rückgabe_typ))
            spf_x64_mov_mr64(kod, SPF_X64_RBP, -rb.ret_versatz + 8, SPF_X64_RDX);

        if (rb.hat_umgebung_setzen)
        {
            spf_x64_mov_rm64(kod, SPF_X64_UMGEBUNG, SPF_X64_RBP, -rb.umg_versatz);
        }
        if (aw->hat_arena_alloka)
        {
            spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, -rb.marke_versatz);
            x64_rt_aufruf_1_int(kod, mb->ziel, "sss_rt_marke_setzen", SPF_X64_RAX);
        }

        if (spf_ir_typ_ist_bündel(routine->rückgabe_typ))
            spf_x64_movups_xm(kod, SPF_X64_XMM0, SPF_X64_RBP, -rb.ret_versatz);
        else if (spf_ir_typ_ist_dezimal(routine->rückgabe_typ))
            spf_x64_movsd_xm(kod, SPF_X64_XMM0, SPF_X64_RBP, -rb.ret_versatz);
        else
            spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, -rb.ret_versatz);
        if (spf_ir_typ_ist_128(routine->rückgabe_typ))
            spf_x64_mov_rm64(kod, SPF_X64_RDX, SPF_X64_RBP, -rb.ret_versatz + 8);
    }

    if (kod->oben_benutzt)
    {
        spf_x64_vzeroupper(kod); // der Aufrufer rechnet vielleicht mit SSE weiter
    }
    kod->vex = false;
    kod->oben_benutzt = false;
    for (g32 i = 0; i < rb.gesicherte_xmm_anzahl; ++i)
    {
        spf_x64_movups_xm(kod, rb.gesicherte_xmms[i], SPF_X64_RBP, -(rb.xmm_save_basis + i * 16));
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

    // === KALTE BLÖCKE ===
    for (n64 bi = 1; bi < block_anz; ++bi)
    {
        if (x64_block_ist_kalt(&rb, bi))
        {
            x64_block_ausgeben(&rb, insp, (g32)bi, SPF_X64_NICHTS_FOLGT);
        }
    }

    kod->vex = false;
    kod->oben_benutzt = false;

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
    if (rb.braucht_trap_nichts)
    {
        spf_x64_kod_marke_setzen(kod, rb.trap_nichts_marke);
        x64_rt_aufruf_1_imm(kod, mb->ziel, "sss_rt_panik_grund", 5);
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
            spf_x64_mov_rr(kod, spf_x64_abi_int_arg_reg(mb->ziel, 0), SPF_X64_RAX);
        }
        else
        {
            spf_x64_mov_ri64(kod, spf_x64_abi_int_arg_reg(mb->ziel, 0), stelle->grund);
        }
        if (stelle->routine_id < 0)
        {
            spf_x64_call_relok(kod, bis_text("sss_rt_panik_grund"));
            continue;
        }
        spf_x64_call_relok(kod, mb->routine_symbole[stelle->routine_id]);
        x64_rufort(mb, stelle->rufstelle);
        x64_rt_aufruf_0(kod, "sss_rt_panik_ende"); // die Ortsroutine kehrt nie zurück
    }

    if (spf_x64_kod_position(kod) > insp->ret_ende)
    {
        // Nach dem letzten Aufruf zeigt die Rücksprungadresse hierher; sie muss noch zur Routine gehören
        spf_x64_ud2(kod);
    }

    spf_x64_kod_sprünge_kürzen(kod);
    insp->bis = spf_x64_kod_position(kod);
    insp->rahmen_ab = spf_x64_kod_neue_stelle(kod, insp->rahmen_ab);
    insp->prolog_ende = spf_x64_kod_neue_stelle(kod, insp->prolog_ende);
    insp->rahmen_bis = spf_x64_kod_neue_stelle(kod, insp->rahmen_bis);
    insp->ret_ende = spf_x64_kod_neue_stelle(kod, insp->ret_ende);
    for (n64 i = 0; i < bis_sf_anzahl(&insp->sicherungen); ++i)
    {
        SPF_x64_insp_sicherung_t* s = bis_sf_element(&insp->sicherungen, i);
        s->ab = spf_x64_kod_neue_stelle(kod, s->ab);
    }
    for (n64 i = rufort_anfang; i < bis_sf_anzahl(&mb->ruforte); ++i)
    {
        // Über das letzte Byte des CALL: Genau dahinter kann Füllung für eine Schleife stehen
        SPF_x64_rufort_t* ruf = bis_sf_element(&mb->ruforte, i);
        ruf->versatz = spf_x64_kod_neue_stelle(kod, ruf->versatz - 1) + 1;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&insp->zeilen); ++i)
    {
        SPF_x64_insp_zeile_t* z = bis_sf_element(&insp->zeilen, i);
        z->versatz = spf_x64_kod_neue_stelle(kod, z->versatz);
    }
    x64_insp_variablen(&rb, insp);
    return spf_x64_kod_marken_auflösen(kod);
}

// Die Tafel, mit der sss_rt_stapelverlauf Rücksprungadressen deutet (sss_rt_ruftafel_t)
static void
x64_ruftafel_füllen(SPF_x64_modul_bau_t* mb)
{
    n64 stellen_anzahl = bis_sf_anzahl(&mb->modul->rufstellen);
    if (stellen_anzahl == 0)
    {
        return;
    }
    n64 orte_anzahl = bis_sf_anzahl(&mb->ruforte);
    n32 orte = x64_dp_ausrichten(&mb->rodata, 8);
    x64_dp_u64(&mb->rodata, orte_anzahl);
    for (n64 i = 0; i < orte_anzahl; ++i)
    {
        x64_dp_bytes(&mb->rodata, bis_sf_element(&mb->ruforte, i), (n32)sizeof(SPF_x64_rufort_t));
    }
    n32 stellen = x64_dp_ausrichten(&mb->rodata, 8);
    for (n64 i = 0; i < stellen_anzahl; ++i)
    {
        x64_dp_bytes(&mb->rodata, bis_sf_element(&mb->modul->rufstellen, i), (n32)sizeof(SPF_ir_rufstelle_t));
    }

    const struct { const char* abschnitt; n32 versatz; } zeiger[4] = {
        { ".text", 0 }, { ".rdata", orte }, { ".rdata$r", mb->texte_verbunde_relro_versatz }, { ".rdata", stellen },
    };
    for (n32 i = 0; i < 4; ++i)
    {
        SPF_x64_relok_t rel = {
            .versatz = mb->ruftafel_relro_versatz + i * 8,
            .art = SPF_X64_RELOK_ADDR64,
            .symbol = bis_text((char*)zeiger[i].abschnitt),
            .addend = (g64)zeiger[i].versatz,
        };
        bis_sf_hinzufügen(mb->speicher, &mb->relro.reloks, rel);
    }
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
    // Platz für einen Verbund, den die Startroutine liefert; ihn liest niemand
    g32 platz_bytes = spf_x64_auswahl_rückgabe_platz_von(haupt_r);
    g32 platz = umg_sicherung - (platz_bytes + 7) / 8 * 8;
    rahmen += umg_sicherung - platz;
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
    SPF_x64_reg_e a0 = spf_x64_abi_int_arg_reg(ziel, 0);
    SPF_x64_reg_e a1 = spf_x64_abi_int_arg_reg(ziel, 1);
    SPF_x64_reg_e a2 = spf_x64_abi_int_arg_reg(ziel, 2);
    SPF_x64_reg_e a3 = spf_x64_abi_int_arg_reg(ziel, 3);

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
    if (mb->nutzt_bündel)
    {
        spf_x64_call_relok(kod, bis_text("sss_rt_prozessor_pruefen"));
    }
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
                spf_x64_mov_rm64(kod, spf_x64_abi_int_arg_reg(ziel, p), SPF_X64_RBP, -((p + 1) * 8));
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
                if (ii < 6) spf_x64_mov_rm64(kod, spf_x64_abi_int_arg_reg(ziel, ii), SPF_X64_RBP, -((p + 1) * 8));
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
    if (platz_bytes > 0)
    {
        spf_x64_lea_rm(kod, SPF_X64_RAX, SPF_X64_RBP, platz);
    }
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

// So viele Parameter der Routine legt C auf den Stapel
static g32
x64_stapel_parameter(const SPF_ir_routine_t* r, SPF_x64_ziel_e ziel)
{
    g32 ganz = 0;
    g32 gleit = 0;
    for (n64 k = 0; k < bis_sf_anzahl(&r->parameter_typen); ++k)
    {
        if (spf_ir_typ_ist_dezimal(bis_sf_wert(&r->parameter_typen, k)))
        {
            gleit += 1;
        }
        else
        {
            ganz += 1;
        }
    }
    if (ziel == SPF_X64_ZIEL_WIN64)
    {
        return ganz + gleit > 4 ? ganz + gleit - 4 : 0;
    }
    return (ganz > 6 ? ganz - 6 : 0) + (gleit > 8 ? gleit - 8 : 0);
}

// C-ABI-Einstieg für Callbacks (k/ffi.md 5.5) und Exports (k/ffi.md 5.6) auf die SSS-Routine `id`:
// C ruft ihn mit den Argumenten der Routine. Er sichert die Argumentregister, holt die umgebung des Fadens
// aus der Laufzeit (Callback: sss_rt_callback_betreten; Export: sss_rt_export_betreten mit Modulbeschreibung),
// setzt R15, stellt die Argumente kanonisch wieder her (schmale Ganzzahlen) und ruft die
// Routine. R15 des Aufrufers bleibt erhalten. Argumente, die C auf den Stapel legt, reicht er dort weiter.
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
    // Dazwischen, hinter dem Schattenraum, liegen die Stapelargumente für die Routine.
    g32 int_max = win ? 4 : 6;
    g32 gleit_max = win ? 4 : 8;
    g32 stapel_basis = win ? 32 : 0;
    g32 stapel_bytes = (x64_stapel_parameter(ziel_r, ziel) * 8 + 15) / 16 * 16;
    g32 rahmen = (win ? 104 : 120) + stapel_bytes;
    g32 int_basis = stapel_basis + stapel_bytes;
    g32 gleit_basis = int_basis + 8 * int_max;
    // Dahinter ist noch Platz für 8 Bytes, die eine `Option[*T]` als Ergebnis braucht
    g32 platz = gleit_basis + 8 * gleit_max;
    g32 platz_bytes = spf_x64_auswahl_rückgabe_platz_von(ziel_r);
    rahmen += platz_bytes > 8 ? (platz_bytes - 8 + 15) / 16 * 16 : 0;

    SPF_x64_insp_routine_t* insp = x64_insp_schale_beginnen(mb, symbol_name, rahmen);

    for (g32 i = 0; i < int_max; ++i)
    {
        spf_x64_mov_mr64(kod, SPF_X64_RSP, int_basis + 8 * i, spf_x64_abi_int_arg_reg(ziel, i));
    }
    for (g32 i = 0; i < gleit_max; ++i)
    {
        spf_x64_movsd_mx(kod, SPF_X64_RSP, gleit_basis + 8 * i, (SPF_x64_xmm_e)i);
    }

    if (ist_export)
    {
        if (mb->nutzt_bündel)
        {
            spf_x64_call_relok(kod, bis_text("sss_rt_prozessor_pruefen"));
        }
        spf_x64_lea_rip_relok(kod, spf_x64_abi_int_arg_reg(ziel, 0), bis_text(".rdata$r"), (g64)mb->modul_info_relro_versatz);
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
    g32 stapel_n = 0;
    for (g32 k = 0; k < p_anz; ++k)
    {
        SPF_ir_typ_e t = bis_sf_wert(&ziel_r->parameter_typen, (n64)k);
        w32 ist_nische = (n64)k < bis_sf_anzahl(&ziel_r->parameter_nische) &&
            bis_sf_wert(&ziel_r->parameter_nische, (n64)k);
        w32 dezimal = spf_ir_typ_ist_dezimal(t);
        if (win ? k >= int_max : dezimal ? gleit_n >= gleit_max : ganz_n >= int_max)
        {
            // Über dem gesicherten RBP und der Rücksprungadresse (Win64: und dem Schattenraum)
            g32 quelle = 16 + stapel_basis + 8 * stapel_n;
            if (ist_nische)
            {
                spf_x64_lea_rm(kod, SPF_X64_RAX, SPF_X64_RBP, quelle);
            }
            else
            {
                spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, quelle);
                if (!dezimal)
                {
                    x64_ganzzahl_kanonisieren(kod, t, SPF_X64_RAX);
                }
            }
            spf_x64_mov_mr64(kod, SPF_X64_RSP, stapel_basis + 8 * stapel_n, SPF_X64_RAX);
            stapel_n += 1;
            continue;
        }
        if (dezimal)
        {
            g32 reg = win ? k : gleit_n;
            gleit_n += 1;
            if (reg < gleit_max)
            {
                spf_x64_movsd_xm(kod, (SPF_x64_xmm_e)reg, SPF_X64_RSP, gleit_basis + 8 * reg);
            }
        }
        else
        {
            g32 reg = win ? k : ganz_n;
            ganz_n += 1;
            if (reg < int_max)
            {
                SPF_x64_reg_e r = spf_x64_abi_int_arg_reg(ziel, reg);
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

    if (platz_bytes > 0)
    {
        spf_x64_lea_rm(kod, SPF_X64_RAX, SPF_X64_RSP, platz);
    }
    spf_x64_call_relok(kod, mb->routine_symbole[id]);
    if (ziel_r->rückgabe_ist_nische)
    {
        // SSS liefert die Adresse des 8-Byte-Option-Slots; C erwartet den Zeigerwert direkt
        spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RAX, 0);
    }
    if (mb->startet_fasern)
    {
        // Der Platz der Argumente ist wieder frei
        spf_x64_mov_mr64(kod, SPF_X64_RSP, int_basis, SPF_X64_RAX);
        spf_x64_movsd_mx(kod, SPF_X64_RSP, gleit_basis, SPF_X64_XMM0);
        spf_x64_call_relok(kod, bis_text("sss_rt_callback_verlassen"));
        spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RSP, int_basis);
        spf_x64_movsd_xm(kod, SPF_X64_XMM0, SPF_X64_RSP, gleit_basis);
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
    spf_x64_mov_rr(kod, SPF_X64_UMGEBUNG, spf_x64_abi_int_arg_reg(ziel, 0));
    spf_x64_call_relok(kod, mb->routine_symbole[init_id]);
    spf_x64_add_ri32(kod, SPF_X64_RSP, 40);
    spf_x64_pop(kod, SPF_X64_UMGEBUNG);
    x64_insp_schale_enden(mb, insp);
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
    spf_x64_mov_rr(kod, SPF_X64_UMGEBUNG, spf_x64_abi_int_arg_reg(ziel, 2));
    spf_x64_mov_rr(kod, SPF_X64_RAX, spf_x64_abi_int_arg_reg(ziel, 0));
    spf_x64_mov_rr(kod, spf_x64_abi_int_arg_reg(ziel, 0), spf_x64_abi_int_arg_reg(ziel, 1));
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

// Je Routine, ob sie ins Programm kommt. Für den Inspektor bleiben alle: Dort kann man auch rufen, was sonst niemand ruft
static const n8*
x64_gebrauchte_routinen(BIS_speicher_t* speicher, SPF_ir_modul_t* modul)
{
    n64 anzahl = bis_sf_anzahl(&modul->routinen);
    w32 hat_anfang = modul->haupt_routine_id >= 0 && (n64)modul->haupt_routine_id < anzahl;
    for (n64 i = 0; i < anzahl && !hat_anfang; ++i)
    {
        hat_anfang = bis_sf_element(&modul->routinen, i)->ist_export;
    }
    n8* erg = hat_anfang && !modul->inspektion
        ? spf_ir_laufzeit_routinen(speicher, modul, modul->haupt_routine_id) : NULL;
    if (erg == NULL)
    {
        erg = (n8*)speicher->Anfordern(speicher, (g64)(anzahl > 0 ? anzahl : 1));
        memset(erg, 1, (size_t)(anzahl > 0 ? anzahl : 1));
    }
    return erg;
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
    if (!spf_ir_modul_prüfen(speicher, modul, diagnostik) ||
        (spf_ir_breite_bündel_teilen(speicher, modul, 0, SPF_PROZESSOR_AVX2) &&
         !spf_ir_modul_prüfen(speicher, modul, diagnostik)))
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
    bis_sf_init(&mb.ruforte);
    bis_sf_init(&mb.symbole);
    bis_sf_init(&mb.insp.routinen);
    mb.insp.voll = modul->inspektion;
    mb.startet_fasern = spf_ir_startet_fasern(modul);

    // 1. Eindeutige ASCII-Symbolnamen für alle Routinen anlegen (sss_fn_<id>)
    n64 rout_anz = bis_sf_anzahl(&modul->routinen);
    const n8* gebraucht = x64_gebrauchte_routinen(speicher, modul);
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

    // Der Kopf der Ruftafel steht vor dem Code fest, x64_ruftafel_füllen trägt seine Zeiger nach
    if (bis_sf_anzahl(&modul->rufstellen) > 0)
    {
        mb.ruftafel_relro_versatz = x64_dp_ausrichten(&mb.relro, 8);
        for (g32 i = 0; i < 4; ++i)
        {
            x64_dp_u64(&mb.relro, 0);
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
            // Fehlt die Methode, benutzt niemand diese Tabelle
            if (mid >= 0 && (n64)mid < rout_anz && gebraucht[mid])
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
        // Verweise auf Tabellen der Oberverträge bekommen ihre Adresse unten, wenn jede ihren Platz hat
        n64 o_anz = bis_sf_anzahl(&vt->ober_ids);
        for (n64 oi = 0; oi < o_anz; ++oi)
        {
            x64_dp_u64(&mb.relro, 0);
        }
        if (m_anz + o_anz == 0)
        {
            x64_dp_u64(&mb.relro, 0);
        }
    }
    for (n64 vi = 0; vi < vt_anz; ++vi)
    {
        SPF_ir_vtable_t* vt = bis_sf_element(&modul->vtables, vi);
        n64 m_anz = bis_sf_anzahl(&vt->methoden_ids);
        for (n64 oi = 0; oi < bis_sf_anzahl(&vt->ober_ids); ++oi)
        {
            g32 ober = bis_sf_wert(&vt->ober_ids, oi);
            if (ober >= 0)
            {
                SPF_x64_relok_t rel = {
                    .versatz = mb.vtable_versätze[vi] + (n32)(m_anz + oi) * 8,
                    .art = SPF_X64_RELOK_ADDR64,
                    .symbol = bis_text(".rdata$r"),
                    .addend = (g64)mb.vtable_versätze[ober],
                };
                bis_sf_hinzufügen(speicher, &mb.relro.reloks, rel);
            }
        }
    }

    // 5. Die gebrauchten Routinen in x86-64-Maschinencode übersetzen
    // Mit Fasern in zwei Durchgängen: zuerst die, in denen keine unterbrochen werden darf
    for (n64 nr = 0; nr < (mb.startet_fasern ? 2 * rout_anz : rout_anz); ++nr)
    {
        n64 ri = nr % rout_anz;
        if (mb.startet_fasern && nr == rout_anz)
        {
            x64_code_marke(&mb, X64_CODE_ANFANG);
        }
        SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, ri);
        if (r->ist_fremd || !gebraucht[ri] || (mb.startet_fasern && spf_ir_holt_fehlerstelle(modul, r) != (nr < rout_anz)))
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

    if (mb.startet_fasern)
    {
        x64_code_marke(&mb, X64_CODE_ENDE);
    }

    // 6. Einstiegsroutine `sss_einstieg` und `sss_faden_schale` erzeugen
    w32 hat_einstieg = false;
    n32 export_anzahl = 0;
    for (n64 ri = 0; ri < rout_anz; ++ri)
    {
        SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, ri);
        if (r->ist_export)
        {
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
        n8* gerufen = (n8*)speicher->Anfordern(speicher, (g64)(rout_anz > 0 ? rout_anz : 1));
        memset(gerufen, 0, (size_t)(rout_anz > 0 ? rout_anz : 1));
        for (n64 ri = 0; ri < rout_anz; ++ri)
        {
            SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, ri);
            n64 b_anz = gebraucht[ri] ? bis_sf_anzahl(&r->blöcke) : 0;
            for (n64 bi = 0; bi < b_anz; ++bi)
            {
                SPF_ir_block_t* blk = bis_sf_element(&r->blöcke, bi);
                n64 a_anz = bis_sf_anzahl(&blk->anweisungen);
                for (n64 ai = 0; ai < a_anz; ++ai)
                {
                    SPF_ir_anweisung_t* a = bis_sf_element(&blk->anweisungen, ai);
                    if (a->op == SPF_IR_OP_RÜCKRUF_ADRESSE && a->ganz_wert >= 0 && (n64)a->ganz_wert < rout_anz)
                    {
                        gerufen[a->ganz_wert] = 1;
                    }
                }
            }
        }
        for (n64 ri = 0; ri < rout_anz; ++ri)
        {
            if (gerufen[ri])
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

    x64_ruftafel_füllen(&mb);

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

// Quelltext der C-Laufzeit für einen Ersteller, neben dem q/rt/sss_rt.c nicht liegt, also jeden installierten.
// Der Assembler liest die Dateien beim Bauen über `-I q` ein: #embed gibt es erst seit Clang 19.
// Alles steht in einem Text, darum übergeht sss_rt.c seine eigenen #include, wenn die Kopfdateien schon da sind. Die
// Zeilenmarken (`# 1 "datei"`) lassen Meldungen und Inspektionsdaten auf die Dateien zeigen.
#ifndef __wasm__
#if defined(_WIN32) || defined(WIN32)
#define X64_LAUFZEIT_ABSCHNITT ".section .rdata,\"dr\"\n"
#elif defined(__APPLE__)
#define X64_LAUFZEIT_ABSCHNITT ".section __TEXT,__const\n"
#else
#define X64_LAUFZEIT_ABSCHNITT ".section .rodata\n"
#endif
#define X64_LAUFZEIT_ALS_TEXT_(x) #x
#define X64_LAUFZEIT_ALS_TEXT(x)  X64_LAUFZEIT_ALS_TEXT_(x)
#define X64_LAUFZEIT_SYMBOL(name) X64_LAUFZEIT_ALS_TEXT(__USER_LABEL_PREFIX__) name
__asm__(
    X64_LAUFZEIT_ABSCHNITT
    ".balign 4\n"
    ".globl " X64_LAUFZEIT_SYMBOL("spf_x64_laufzeit_bytes") "\n"
    X64_LAUFZEIT_SYMBOL("spf_x64_laufzeit_bytes") ": .long spf_x64_laufzeit_ende - " X64_LAUFZEIT_SYMBOL("spf_x64_laufzeit_text") "\n"
    ".globl " X64_LAUFZEIT_SYMBOL("spf_x64_laufzeit_text") "\n"
    X64_LAUFZEIT_SYMBOL("spf_x64_laufzeit_text") ":\n"
    // Muss vor dem ersten #include der C-Bibliothek stehen, das hier schon in sss_laufzeit.h kommt
    ".ascii \"#define _DEFAULT_SOURCE\\n#define SSS_RT_EINGEBETTET\\n\"\n"
    ".ascii \"# 1 \\\"sss_laufzeit.h\\\" 1\\n\"\n"
    ".incbin \"erw/sss_laufzeit.h\"\n"
    ".ascii \"\\n# 1 \\\"sss_128.h\\\" 1\\n\"\n"
    ".incbin \"rt/sss_128.h\"\n"
    ".ascii \"\\n# 1 \\\"sss_rt.c\\\" 2\\n\"\n"
    ".incbin \"rt/sss_rt.c\"\n"
    ".ascii \"\\n# 1 \\\"sss_faser.h\\\" 1\\n\"\n"
    ".incbin \"rt/sss_faser.h\"\n"
    "spf_x64_laufzeit_ende:\n"
    ".text\n");
extern const char spf_x64_laufzeit_text[];
extern const n32 spf_x64_laufzeit_bytes;
#endif

static BIS_text_t
x64_laufzeit_eingebettet(void)
{
#ifdef __wasm__
    return (BIS_text_t){0}; // dort gibt es kein Clang, das sie übersetzen könnte
#else
    return (BIS_text_t){ .daten = (char*)spf_x64_laufzeit_text, .größe = (g32)spf_x64_laufzeit_bytes, .länge = 0 };
#endif
}

// Schalter, mit denen Clang die Laufzeit übersetzt; `args` braucht Platz für SPF_X64_LAUFZEIT_SCHALTER Einträge
#define SPF_X64_LAUFZEIT_SCHALTER 8
static g32
x64_laufzeit_schalter(const char** args, w32 als_bib, w32 mit_inspektion)
{
    g32 n = 0;
    args[n++] = "-std=c17";
    args[n++] = "-O2";
    args[n++] = "-fexec-charset=utf-8";
#if defined(_WIN32) || defined(WIN32)
    args[n++] = "-D_CRT_SECURE_NO_WARNINGS";
#else
    args[n++] = "-pthread";
#endif
    if (mit_inspektion)
    {
        args[n++] = "-g";
    }
    if (als_bib)
    {
        args[n++] = "-DSSS_RT_BIBLIOTHEK";
#if !defined(_WIN32) && !defined(WIN32)
        args[n++] = "-fPIC";
        args[n++] = "-fvisibility=hidden";
#endif
    }
    return n;
}

// FNV-1a über Länge und Inhalt, damit benachbarte Teile nicht ineinander übergehen
static n64
x64_streuwert(n64 streuwert, BIS_text_t teil)
{
    for (g32 i = 0; i < 4; ++i)
    {
        streuwert = (streuwert ^ (n8)((n32)teil.größe >> (8 * i))) * 1099511628211ULL;
    }
    for (g32 i = 0; i < teil.größe; ++i)
    {
        streuwert = (streuwert ^ (n8)teil.daten[i]) * 1099511628211ULL;
    }
    return streuwert;
}

// Pfad der übersetzten Laufzeit im Zwischenspeicher. Der Name hängt an allem, was die Objektdatei bestimmt:
// Quelltext, Schalter, Clang und mit `-g` auch am Arbeitsverzeichnis, das in den Inspektionsdaten steht.
static w32
x64_laufzeit_objekt_pfad(
    BIS_betriebssystem_t* bs,
    w32 rt_eingebettet,
    const char* const* schalter,
    g32 schalter_anz,
    w32 mit_inspektion,
    char* ziel,
    g64 ziel_größe)
{
    n64 streuwert = 14695981039346656037ULL;
    if (rt_eingebettet)
    {
        streuwert = x64_streuwert(streuwert, x64_laufzeit_eingebettet());
    }
    else
    {
        static const char* const quellen[] = { "q/rt/sss_rt.c", "q/rt/sss_128.h", "q/rt/sss_faser.h", "q/erw/sss_laufzeit.h" };
        for (size_t i = 0; i < sizeof(quellen) / sizeof(quellen[0]); ++i)
        {
            BIS_datei_t datei = {0};
            if (!bs->DateiEinlesen(bis_text((char*)quellen[i]), &datei))
            {
                return false;
            }
            streuwert = x64_streuwert(streuwert, datei.inhalt);
            bis_bs_datei_freigeben(bs, &datei);
        }
    }
    for (g32 i = 0; i < schalter_anz; ++i)
    {
        streuwert = x64_streuwert(streuwert, bis_text((char*)schalter[i]));
    }

    // Eine andere Clang-Version erkennt man am Pfad oder an der Größe, ohne sie zu starten
    char clang_pfad[1024];
    g64 clang_größe = 0;
    if (!bis_bs_programm_suchen("clang", clang_pfad, (g64)sizeof(clang_pfad)) ||
        !bis_bs_datei_größe(bis_text(clang_pfad), &clang_größe))
    {
        return false;
    }
    streuwert = x64_streuwert(streuwert, bis_text(clang_pfad));
    streuwert = x64_streuwert(streuwert, (BIS_text_t){
        .daten = (char*)&clang_größe, .größe = (g32)sizeof(clang_größe), .länge = 0 });

    char verzeichnis[1024];
    if (mit_inspektion)
    {
        if (!bis_bs_arbeitsverzeichnis(verzeichnis, (g64)sizeof(verzeichnis)))
        {
            return false;
        }
        streuwert = x64_streuwert(streuwert, bis_text(verzeichnis));
    }

    if (!bis_bs_zwischenspeicher_verzeichnis(verzeichnis, (g64)sizeof(verzeichnis)))
    {
        return false;
    }
#if defined(_WIN32) || defined(WIN32)
    const char* endung = "obj";
#else
    const char* endung = "o";
#endif
    int n = snprintf(ziel, (size_t)ziel_größe, "%s/sss_rt_%016llx.%s", verzeichnis, (unsigned long long)streuwert, endung);
    return n > 0 && (g64)n < ziel_größe;
}

static w32
x64_laufzeit_objekt_vorhanden(const char* objekt_pfad)
{
    g64 größe = 0;
    return bis_bs_datei_größe(bis_text((char*)objekt_pfad), &größe) && größe > 0;
}

// Übersetzt die Laufzeit nach `objekt_pfad`. Gleichzeitige Prozesse sehen die Datei erst, wenn sie fertig ist.
static w32
x64_laufzeit_übersetzen(
    BIS_betriebssystem_t* bs,
    const char* quell_pfad,
    const char* const* schalter,
    g32 schalter_anz,
    const char* ausgabe_pfad,
    const char* objekt_pfad)
{
    // Je Ausgabedatei ein eigener Name: zwei Prozesse, die dieselbe Datei erzeugen, stören sich ohnehin
    char verzeichnis[1024] = {0};
    bis_bs_arbeitsverzeichnis(verzeichnis, (g64)sizeof(verzeichnis));
    n64 kennung = x64_streuwert(14695981039346656037ULL, bis_text(verzeichnis));
    kennung = x64_streuwert(kennung, bis_text((char*)ausgabe_pfad));
    char entwurf[1100];
    int länge = snprintf(entwurf, sizeof(entwurf), "%s.%016llx.sss_tmp", objekt_pfad, (unsigned long long)kennung);
    if (länge <= 0 || länge >= (int)sizeof(entwurf))
    {
        return false;
    }

    const char* args[8 + SPF_X64_LAUFZEIT_SCHALTER];
    g32 n = 0;
    args[n++] = "clang";
    for (g32 i = 0; i < schalter_anz; ++i) args[n++] = schalter[i];
    args[n++] = "-c";
    args[n++] = quell_pfad;
    args[n++] = "-o";
    args[n++] = entwurf;

    char ausgabe[1024];
    g32 exit_code = -1;
    w32 fertig = bis_bs_prozess_ausführen(bs, args, n, &exit_code, ausgabe, (g64)sizeof(ausgabe), NULL) && exit_code == 0;
    if (fertig && bis_bs_datei_umbenennen(entwurf, objekt_pfad))
    {
        return true;
    }
    bis_bs_datei_löschen(bs, bis_text(entwurf));
    // War ein anderer Prozess schneller und verknüpft gerade damit, lässt sich seine Datei nicht ersetzen
    return fertig && x64_laufzeit_objekt_vorhanden(objekt_pfad);
}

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
            return false;
        }
    }
#endif

    // 2. Bibliotheken der `fremd`-Blöcke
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
#if defined(_WIN32) || defined(WIN32)
            if (als_bib) bis_bs_datei_löschen(bs, bis_text(def_pfad));
#endif
            return false;
        }
    }

    // 3. C-Laufzeit: übersetzt aus dem Zwischenspeicher, sonst als Quelltext (q/rt/sss_rt.c oder eingebettet)
    w32 mit_inspektion = artefakt->modul != NULL && artefakt->modul->inspektion; // unter Windows entsteht die PDB
    const char* schalter[SPF_X64_LAUFZEIT_SCHALTER];
    g32 schalter_anz = x64_laufzeit_schalter(schalter, als_bib, mit_inspektion);
    w32 rt_eingebettet = !bis_bs_datei_existiert(bs, bis_text("q/rt/sss_rt.c"));
    w32 rt_temporär = false;
    char rt_quelle[1040] = "q/rt/sss_rt.c";
    char rt_objekt[1080];
    w32 hat_objekt_pfad = x64_laufzeit_objekt_pfad(
        bs, rt_eingebettet, schalter, schalter_anz, mit_inspektion, rt_objekt, (g64)sizeof(rt_objekt));
    w32 rt_übersetzt = hat_objekt_pfad && x64_laufzeit_objekt_vorhanden(rt_objekt);
    if (!rt_übersetzt)
    {
        if (rt_eingebettet)
        {
            snprintf(rt_quelle, sizeof(rt_quelle), "%s.sss_tmp_rt.c", ziel_cstr);
            if (!bis_bs_datei_schreiben(bs, bis_text(rt_quelle), x64_laufzeit_eingebettet()))
            {
                bis_bs_datei_löschen(bs, bis_text(obj_pfad));
#if defined(_WIN32) || defined(WIN32)
                if (als_bib) bis_bs_datei_löschen(bs, bis_text(def_pfad));
#endif
                return false;
            }
            rt_temporär = true;
        }
        rt_übersetzt = hat_objekt_pfad &&
            x64_laufzeit_übersetzen(bs, rt_quelle, schalter, schalter_anz, ziel_cstr, rt_objekt);
    }

    // 4. Verknüpfen über Clang + BIS ProzessAusführen
    const char* args[25 + SPF_X64_LAUFZEIT_SCHALTER + SPF_X64_MAX_BIBLIOTHEKEN];
    g32 n = 0;
    args[n++] = "clang";
    if (!rt_übersetzt)
    {
        for (g32 k = 0; k < schalter_anz; ++k) args[n++] = schalter[k];
    }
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
    // INFO: Clang findet Visual Studio und das Windows-SDK auch ohne Entwicklerumgebung (LIB) selbst;
    //       vcvars64.bat vorher aufzurufen kostet 1,5 s und ändert nichts
    char def_arg[1060];
    char lib_arg[1060];
    if (mit_inspektion)
    {
        if (rt_übersetzt) args[n++] = "-g";
        args[n++] = "-Wl,/DEBUG";
        args[n++] = "-Wl,/INCREMENTAL:NO";
        if (natvis_arg[0] != '\0')
        {
            args[n++] = natvis_arg;
        }
    }
    if (!als_bib)
    {
        // Lokale Verbunde liegen im Rahmen (SPF_X64_RAHMEN_ALLOKA), früher in der Arena von 16 MiB. Mit dem
        // üblichen MiB für Rahmen darüber reicht die Rekursion mindestens so tief; belegt wird nur, was sie nutzt
        args[n++] = "-Wl,/STACK:17825792";
    }
    if (als_bib)
    {
        snprintf(def_arg, sizeof(def_arg), "-Wl,/DEF:%s", def_pfad);
        snprintf(lib_arg, sizeof(lib_arg), "-Wl,/IMPLIB:%s", lib_pfad);
        args[n++] = "-shared";
        args[n++] = def_arg;
        args[n++] = lib_arg;
    }
#else
    if (rt_übersetzt) args[n++] = "-pthread";
    if (als_bib) args[n++] = "-shared";
#endif
    args[n++] = obj_pfad;
    args[n++] = rt_übersetzt ? rt_objekt : rt_quelle;
    for (g32 k = 0; k < bib_anz; ++k) args[n++] = bibliotheken[k].daten;
#if !defined(_WIN32) && !defined(WIN32)
    args[n++] = "-lm"; // die Laufzeit rechnet für std/mathe
#endif
    args[n++] = "-o";
    args[n++] = ziel_cstr;
    gestartet = bis_bs_prozess_ausführen(
        bs, args, n, &exit_code, linker_ausgabe, (g64)sizeof(linker_ausgabe), NULL);

    // 5. Temporäre Dateien aufräumen
    bis_bs_datei_löschen(bs, bis_text(obj_pfad));
    if (rt_temporär)
    {
        bis_bs_datei_löschen(bs, bis_text(rt_quelle));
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
