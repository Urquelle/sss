#include "spf/x64_vektor.h"

#include <string.h>

// Maßstab ist spf_ir_bündel_rechnen (spf/ir_bündel.c): Hier müssen dieselben Bits herauskommen. Hilfsregister sind
// nur XMM0, XMM1 und RAX. Alle drei Orte eines Operanden darf ein SSE-Befehl unmittelbar lesen. Was mehrere Schritte
// braucht, rechnet in XMM0 und XMM1 und schreibt das Ziel erst am Ende, denn das Zielregister kann zugleich ein
// Operand sein.
//
// Bündel zu 32 Byte gibt es hier nur mit AVX2 (`kod->vex`). Fast alle Befehle tun dann in jeder Hälfte dasselbe wie mit
// 16 Byte, und `kod->breit` genügt. Wo sie anders über die Mitte reichen, als das Bündel es verlangt, steht es dabei.

#define X64_VEK_VORZEICHEN_64 0x8000000000000000ULL

static SPF_x64_platz_t
x64_vek_reg(SPF_x64_xmm_e reg)
{
    return (SPF_x64_platz_t){ .art = SPF_X64_PLATZ_XMM, .reg = (g32)reg };
}

// a = a op b; `imm` -1: der Befehl hat keins
static void
x64_vek(const SPF_x64_vek_bau_t* bau, SPF_x64_vek_e op, SPF_x64_xmm_e a, SPF_x64_platz_t b, g32 imm)
{
    if (b.art == SPF_X64_PLATZ_XMM)
    {
        spf_x64_vek_rr(bau->kod, op, (g32)a, b.reg, imm);
    }
    else if (b.art == SPF_X64_PLATZ_RAHMEN)
    {
        spf_x64_vek_rm(bau->kod, op, (g32)a, bau->rahmen, (g32)b.zahl, imm);
    }
    else
    {
        bau->festdaten(bau->wirt, op, a, (n64)b.zahl, (n64)b.hoch, imm);
    }
}

static void
x64_vek_xx(const SPF_x64_vek_bau_t* bau, SPF_x64_vek_e op, SPF_x64_xmm_e a, SPF_x64_xmm_e b)
{
    spf_x64_vek_rr(bau->kod, op, (g32)a, (g32)b, -1);
}

// Folgende Befehle mit 16 oder 32 Byte; liefert, was vorher galt
static w32
x64_vek_breite(const SPF_x64_vek_bau_t* bau, w32 breit)
{
    w32 vorher = bau->kod->breit;
    bau->kod->breit = breit;
    return vorher;
}

// ziel (16 Byte) = Hälfte `nummer` von `a` (32 Byte)
static void
x64_vek_hälfte(const SPF_x64_vek_bau_t* bau, SPF_x64_xmm_e ziel, SPF_x64_platz_t a, g32 nummer)
{
    if (a.art == SPF_X64_PLATZ_XMM && nummer == 1)
    {
        w32 vorher = x64_vek_breite(bau, true);
        spf_x64_vek_rr(bau->kod, SPF_X64_VEK_VEXTRACTI128, a.reg, (g32)ziel, 1);
        x64_vek_breite(bau, vorher);
        return;
    }
    a.zahl += a.art == SPF_X64_PLATZ_RAHMEN ? 16 * nummer : 0;
    w32 vorher = x64_vek_breite(bau, false);
    spf_x64_vek_laden(bau, ziel, a);
    x64_vek_breite(bau, vorher);
}

void
spf_x64_vek_laden(const SPF_x64_vek_bau_t* bau, SPF_x64_xmm_e ziel, SPF_x64_platz_t quelle)
{
    if (quelle.art == SPF_X64_PLATZ_XMM)
    {
        spf_x64_movaps_xx(bau->kod, ziel, (SPF_x64_xmm_e)quelle.reg);
    }
    else if (quelle.art == SPF_X64_PLATZ_RAHMEN)
    {
        spf_x64_movups_xm(bau->kod, ziel, bau->rahmen, (g32)quelle.zahl);
    }
    else if ((quelle.zahl | quelle.hoch) == 0)
    {
        spf_x64_xorpd(bau->kod, ziel, ziel);
    }
    else if ((quelle.zahl & quelle.hoch) == -1)
    {
        x64_vek_xx(bau, SPF_X64_VEK_PCMPEQD, ziel, ziel);
    }
    else
    {
        bau->festdaten(bau->wirt, SPF_X64_VEK_MOVUPS, ziel, (n64)quelle.zahl, (n64)quelle.hoch, -1);
    }
}

// Konstante aus zwei gleichen Hälften
static SPF_x64_platz_t
x64_vek_konstante(n64 hälfte)
{
    return (SPF_x64_platz_t){
        .art = SPF_X64_PLATZ_BÜNDEL, .zahl = (g64)hälfte, .hoch = (g64)hälfte, .bündel = true };
}

// 0 für 8 Bit, 1 für 16, 2 für 32 und 3 für 64
static g32
x64_vek_stufe(SPF_ir_typ_e bahn)
{
    switch (spf_ir_typ_byte_größe(bahn))
    {
        case 1:  return 0;
        case 2:  return 1;
        case 4:  return 2;
        default: return 3;
    }
}

// Nur das oberste Bit jeder Bahn
static SPF_x64_platz_t
x64_vek_vorzeichen(g32 stufe)
{
    static const n64 hälfte[4] = {
        0x8080808080808080ULL, 0x8000800080008000ULL, 0x8000000080000000ULL, X64_VEK_VORZEICHEN_64 };
    return x64_vek_konstante(hälfte[stufe]);
}

// In diesem Register darf das Ergebnis entstehen, sobald `a` gelesen ist
static SPF_x64_xmm_e
x64_vek_ziel(const SPF_x64_vek_befehl_t* bef, SPF_x64_xmm_e sonst)
{
    return bef->ziel >= 0 ? (SPF_x64_xmm_e)bef->ziel : sonst;
}

// Ergebnis = a op b in einem Befehl
static SPF_x64_xmm_e
x64_vek_einfach(
    const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef, SPF_x64_vek_e op, SPF_x64_platz_t a, SPF_x64_platz_t b,
    w32 vertauschbar, g32 imm)
{
    SPF_x64_xmm_e z = x64_vek_ziel(bef, SPF_X64_XMM0);
    w32 a_ist_ziel = a.art == SPF_X64_PLATZ_XMM && a.reg == (g32)z;
    w32 b_ist_ziel = b.art == SPF_X64_PLATZ_XMM && b.reg == (g32)z;
    if (b_ist_ziel && !a_ist_ziel)
    {
        if (vertauschbar)
        {
            SPF_x64_platz_t t = a;
            a = b;
            b = t;
        }
        else
        {
            z = SPF_X64_XMM0;
        }
    }
    spf_x64_vek_laden(bau, z, a);
    x64_vek(bau, op, z, b, imm);
    return z;
}

// Springt in die Falle, wenn in `x` das oberste Bit einer Bahn steht
static void
x64_vek_falle_vorzeichen(const SPF_x64_vek_bau_t* bau, SPF_x64_xmm_e x, w32 breit, g32 grund)
{
    SPF_x64_kodierer_t* kod = bau->kod;
    spf_x64_vek_rr(kod, breit ? SPF_X64_VEK_MOVMSKPD : SPF_X64_VEK_MOVMSKPS, (g32)SPF_X64_RAX, (g32)x, -1);
    spf_x64_test_rr(kod, SPF_X64_RAX, SPF_X64_RAX);
    spf_x64_jcc_marke(kod, SPF_X64_BED_NE, bau->falle(bau->wirt, grund));
}

// Springt in die Falle, wenn in `x` irgendein Bit von `maske` steht
static void
x64_vek_falle_bits(const SPF_x64_vek_bau_t* bau, SPF_x64_xmm_e x, SPF_x64_platz_t maske)
{
    x64_vek(bau, SPF_X64_VEK_PTEST, x, maske, -1);
    spf_x64_jcc_marke(bau->kod, SPF_X64_BED_NE, bau->falle(bau->wirt, 1));
}

// + und - auf ganzen Zahlen mit Prüfung jeder Bahn
static SPF_x64_xmm_e
x64_vek_strich_geprüft(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef, SPF_x64_platz_t a, SPF_x64_platz_t b)
{
    static const SPF_x64_vek_e umbruch[2][4] = {
        { SPF_X64_VEK_PADDB, SPF_X64_VEK_PADDW, SPF_X64_VEK_PADDD, SPF_X64_VEK_PADDQ },
        { SPF_X64_VEK_PSUBB, SPF_X64_VEK_PSUBW, SPF_X64_VEK_PSUBD, SPF_X64_VEK_PSUBQ } };
    static const SPF_x64_vek_e gesättigt[2][2][2] = {
        { { SPF_X64_VEK_PADDSB, SPF_X64_VEK_PADDSW }, { SPF_X64_VEK_PADDUSB, SPF_X64_VEK_PADDUSW } },
        { { SPF_X64_VEK_PSUBSB, SPF_X64_VEK_PSUBSW }, { SPF_X64_VEK_PSUBUSB, SPF_X64_VEK_PSUBUSW } } };
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(bef->typ);
    g32 stufe = x64_vek_stufe(bahn);
    g32 minus = bef->op == SPF_IR_OP_SUB ? 1 : 0;
    w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(bahn);
    SPF_x64_vek_e op = umbruch[minus][stufe];
    if (stufe < 2)
    {
        // Übergelaufen ist eine Bahn genau dann, wenn die gesättigte Rechnung etwas anderes liefert
        spf_x64_vek_laden(bau, SPF_X64_XMM0, a);
        spf_x64_vek_laden(bau, SPF_X64_XMM1, a);
        x64_vek(bau, op, SPF_X64_XMM0, b, -1);
        x64_vek(bau, gesättigt[minus][vorzeichenlos ? 1 : 0][stufe], SPF_X64_XMM1, b, -1);
        x64_vek_xx(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM1, SPF_X64_XMM0);
        x64_vek_falle_bits(bau, SPF_X64_XMM1, x64_vek_reg(SPF_X64_XMM1));
    }
    else if (!vorzeichenlos)
    {
        // Ohne Überlauf ist a + b genau dann kleiner als a, wenn b negativ ist, und a - b genau dann größer
        SPF_x64_vek_e größer = stufe == 2 ? SPF_X64_VEK_PCMPGTD : SPF_X64_VEK_PCMPGTQ;
        spf_x64_vek_laden(bau, SPF_X64_XMM0, a);
        x64_vek(bau, op, SPF_X64_XMM0, b, -1);
        spf_x64_vek_laden(bau, SPF_X64_XMM1, minus ? x64_vek_reg(SPF_X64_XMM0) : a);
        x64_vek(bau, größer, SPF_X64_XMM1, minus ? a : x64_vek_reg(SPF_X64_XMM0), -1);
        x64_vek(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM1, b, -1);
        x64_vek_falle_vorzeichen(bau, SPF_X64_XMM1, stufe == 3, 1);
    }
    else if (stufe == 2)
    {
        // a + b läuft über, wenn die Summe kleiner als a ist; a - b, wenn b größer als a ist
        spf_x64_vek_laden(bau, SPF_X64_XMM0, a);
        x64_vek(bau, op, SPF_X64_XMM0, b, -1);
        SPF_x64_platz_t unten = minus ? a : x64_vek_reg(SPF_X64_XMM0);
        spf_x64_vek_laden(bau, SPF_X64_XMM1, a);
        x64_vek(bau, SPF_X64_VEK_PMAXUD, SPF_X64_XMM1, minus ? b : unten, -1);
        x64_vek(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM1, unten, -1);
        x64_vek_falle_bits(bau, SPF_X64_XMM1, x64_vek_reg(SPF_X64_XMM1));
    }
    else if (minus)
    {
        // Mit gedrehtem obersten Bit vergleicht PCMPGTQ wie ohne Vorzeichen
        spf_x64_vek_laden(bau, SPF_X64_XMM0, x64_vek_vorzeichen(3));
        spf_x64_vek_laden(bau, SPF_X64_XMM1, a);
        x64_vek_xx(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM1, SPF_X64_XMM0);
        x64_vek(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM0, b, -1);
        x64_vek_xx(bau, SPF_X64_VEK_PCMPGTQ, SPF_X64_XMM0, SPF_X64_XMM1);
        x64_vek_falle_vorzeichen(bau, SPF_X64_XMM0, true, 1);
        spf_x64_vek_laden(bau, SPF_X64_XMM0, a);
        x64_vek(bau, op, SPF_X64_XMM0, b, -1);
    }
    else
    {
        // (a ^ oben) + b ist (a + b) ^ oben
        spf_x64_vek_laden(bau, SPF_X64_XMM1, a);
        x64_vek(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM1, x64_vek_vorzeichen(3), -1);
        spf_x64_vek_laden(bau, SPF_X64_XMM0, x64_vek_reg(SPF_X64_XMM1));
        x64_vek(bau, op, SPF_X64_XMM0, b, -1);
        x64_vek_xx(bau, SPF_X64_VEK_PCMPGTQ, SPF_X64_XMM1, SPF_X64_XMM0);
        x64_vek_falle_vorzeichen(bau, SPF_X64_XMM1, true, 1);
        x64_vek(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM0, x64_vek_vorzeichen(3), -1);
    }
    return SPF_X64_XMM0;
}

// Prüft * auf Überlauf (nur 16 und 32 Bit); das Ergebnis selbst rechnet danach der gewöhnliche Befehl
static void
x64_vek_mal_prüfen(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef, SPF_x64_platz_t a, SPF_x64_platz_t b)
{
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(bef->typ);
    w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(bahn);
    if (x64_vek_stufe(bahn) == 1)
    {
        // Die oberen 16 Bit müssen 0 sein, mit Vorzeichen lauter Kopien des obersten Bits der unteren
        spf_x64_vek_laden(bau, SPF_X64_XMM1, a);
        x64_vek(bau, vorzeichenlos ? SPF_X64_VEK_PMULHUW : SPF_X64_VEK_PMULHW, SPF_X64_XMM1, b, -1);
        if (!vorzeichenlos)
        {
            spf_x64_vek_laden(bau, SPF_X64_XMM0, a);
            x64_vek(bau, SPF_X64_VEK_PMULLW, SPF_X64_XMM0, b, -1);
            spf_x64_vek_rr(bau->kod, SPF_X64_VEK_SCHIEBEN_W, 4, (g32)SPF_X64_XMM0, 15);
            x64_vek_xx(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM1, SPF_X64_XMM0);
        }
        x64_vek_falle_bits(bau, SPF_X64_XMM1, x64_vek_reg(SPF_X64_XMM1));
        return;
    }
    // Volle 64-Bit-Produkte, erst der geraden, dann der ungeraden Bahnen. Ohne Vorzeichen müssen die oberen 32 Bit
    // 0 sein; mit Vorzeichen, nachdem 2^31 addiert ist
    SPF_x64_platz_t oben = x64_vek_konstante(0xFFFFFFFF00000000ULL);
    for (g32 ungerade = 0; ungerade < 2; ++ungerade)
    {
        if (ungerade)
        {
            x64_vek(bau, SPF_X64_VEK_PSHUFD, SPF_X64_XMM0, a, 0xF5);
            x64_vek(bau, SPF_X64_VEK_PSHUFD, SPF_X64_XMM1, b, 0xF5);
        }
        else
        {
            spf_x64_vek_laden(bau, SPF_X64_XMM0, a);
        }
        x64_vek(bau, vorzeichenlos ? SPF_X64_VEK_PMULUDQ : SPF_X64_VEK_PMULDQ, SPF_X64_XMM0,
            ungerade ? x64_vek_reg(SPF_X64_XMM1) : b, -1);
        if (!vorzeichenlos)
        {
            x64_vek(bau, SPF_X64_VEK_PADDQ, SPF_X64_XMM0, x64_vek_konstante(0x80000000ULL), -1);
        }
        x64_vek_falle_bits(bau, SPF_X64_XMM0, oben);
    }
}

static SPF_x64_xmm_e
x64_vek_punkt_rechnen(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    static const SPF_x64_vek_e dezimal[4][2] = {
        { SPF_X64_VEK_ADDPS, SPF_X64_VEK_ADDPD },
        { SPF_X64_VEK_SUBPS, SPF_X64_VEK_SUBPD },
        { SPF_X64_VEK_MULPS, SPF_X64_VEK_MULPD },
        { SPF_X64_VEK_DIVPS, SPF_X64_VEK_DIVPD } };
    static const SPF_x64_vek_e ganz[3][4] = {
        { SPF_X64_VEK_PADDB, SPF_X64_VEK_PADDW, SPF_X64_VEK_PADDD, SPF_X64_VEK_PADDQ },
        { SPF_X64_VEK_PSUBB, SPF_X64_VEK_PSUBW, SPF_X64_VEK_PSUBD, SPF_X64_VEK_PSUBQ },
        // Für 8 und 64 Bit gibt es kein * (sem_bündel_operator)
        { SPF_X64_VEK_PMULLW, SPF_X64_VEK_PMULLW, SPF_X64_VEK_PMULLD, SPF_X64_VEK_PMULLD } };
    SPF_x64_platz_t a = bef->a;
    SPF_x64_platz_t b = bef->b;
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(bef->typ);
    w32 plus = bef->op == SPF_IR_OP_ADD || bef->op == SPF_IR_OP_ADD_UMBRUCH;
    w32 minus = bef->op == SPF_IR_OP_SUB || bef->op == SPF_IR_OP_SUB_UMBRUCH;
    g32 art = plus ? 0 : minus ? 1 : bef->op == SPF_IR_OP_DIV ? 3 : 2;
    if (spf_ir_typ_ist_dezimal(bahn))
    {
        w32 kurz = bahn == SPF_IR_TYP_D32;
        if (bef->op == SPF_IR_OP_DIV)
        {
            // Wie bei einzelnen Kommazahlen: Teilen durch 0 ist eine Falle, in jeder Bahn
            spf_x64_vek_laden(bau, SPF_X64_XMM0, x64_vek_konstante(0));
            x64_vek(bau, kurz ? SPF_X64_VEK_CMPPS : SPF_X64_VEK_CMPPD, SPF_X64_XMM0, b, 0);
            x64_vek_falle_vorzeichen(bau, SPF_X64_XMM0, !kurz, 2);
        }
        // Nicht vertauschen: Bei zwei NaN entscheidet der erste Operand
        return x64_vek_einfach(bau, bef, dezimal[art][kurz ? 0 : 1], a, b, false, -1);
    }
    w32 geprüft = bef->prüfen && (bef->op == SPF_IR_OP_ADD || bef->op == SPF_IR_OP_SUB || bef->op == SPF_IR_OP_MUL);
    if (geprüft && art < 2)
    {
        return x64_vek_strich_geprüft(bau, bef, a, b);
    }
    if (geprüft)
    {
        x64_vek_mal_prüfen(bau, bef, a, b);
    }
    return x64_vek_einfach(bau, bef, ganz[art][x64_vek_stufe(bahn)], a, b, art != 1, -1);
}

static SPF_x64_xmm_e
x64_vek_vergleichen(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    static const SPF_x64_vek_e gleich[4] = {
        SPF_X64_VEK_PCMPEQB, SPF_X64_VEK_PCMPEQW, SPF_X64_VEK_PCMPEQD, SPF_X64_VEK_PCMPEQQ };
    static const SPF_x64_vek_e größer[4] = {
        SPF_X64_VEK_PCMPGTB, SPF_X64_VEK_PCMPGTW, SPF_X64_VEK_PCMPGTD, SPF_X64_VEK_PCMPGTQ };
    static const SPF_x64_vek_e größte[3] = { SPF_X64_VEK_PMAXUB, SPF_X64_VEK_PMAXUW, SPF_X64_VEK_PMAXUD };
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(bef->quelle);
    g32 stufe = x64_vek_stufe(bahn);
    SPF_x64_platz_t a = bef->a;
    SPF_x64_platz_t b = bef->b;
    w32 nur_gleich = bef->op == SPF_IR_OP_GLEICH || bef->op == SPF_IR_OP_UNGLEICH;
    if (spf_ir_typ_ist_dezimal(bahn))
    {
        // CMPPS kennt nur »kleiner«; »größer« vergleicht mit vertauschten Operanden
        w32 tauschen = bef->op == SPF_IR_OP_GRÖSSER || bef->op == SPF_IR_OP_GRÖSSER_GLEICH;
        g32 imm = bef->op == SPF_IR_OP_GLEICH ? 0 : bef->op == SPF_IR_OP_UNGLEICH ? 4
            : bef->op == SPF_IR_OP_KLEINER || bef->op == SPF_IR_OP_GRÖSSER ? 1 : 2;
        return x64_vek_einfach(bau, bef, stufe == 2 ? SPF_X64_VEK_CMPPS : SPF_X64_VEK_CMPPD,
            tauschen ? b : a, tauschen ? a : b, nur_gleich, imm);
    }
    if (bef->op == SPF_IR_OP_GLEICH)
    {
        return x64_vek_einfach(bau, bef, gleich[stufe], a, b, true, -1);
    }

    // Alles andere ist »x > y« oder sein Gegenteil
    w32 x_ist_b = bef->op == SPF_IR_OP_KLEINER || bef->op == SPF_IR_OP_GRÖSSER_GLEICH;
    w32 gegenteil = bef->op != SPF_IR_OP_KLEINER && bef->op != SPF_IR_OP_GRÖSSER;
    SPF_x64_platz_t x = x_ist_b ? b : a;
    SPF_x64_platz_t y = x_ist_b ? a : b;
    w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(bahn);
    if (nur_gleich)
    {
        spf_x64_vek_laden(bau, SPF_X64_XMM0, a);
        x64_vek(bau, gleich[stufe], SPF_X64_XMM0, b, -1);
    }
    else if (!vorzeichenlos)
    {
        if (!gegenteil)
        {
            return x64_vek_einfach(bau, bef, größer[stufe], x, y, false, -1);
        }
        spf_x64_vek_laden(bau, SPF_X64_XMM0, x);
        x64_vek(bau, größer[stufe], SPF_X64_XMM0, y, -1);
    }
    else if (stufe < 3)
    {
        // Ist y die größere von beiden, gilt x <= y
        spf_x64_vek_laden(bau, SPF_X64_XMM0, x);
        x64_vek(bau, größte[stufe], SPF_X64_XMM0, y, -1);
        x64_vek(bau, gleich[stufe], SPF_X64_XMM0, y, -1);
        gegenteil = !gegenteil;
    }
    else
    {
        spf_x64_vek_laden(bau, SPF_X64_XMM1, x64_vek_vorzeichen(3));
        spf_x64_vek_laden(bau, SPF_X64_XMM0, x);
        x64_vek_xx(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM0, SPF_X64_XMM1);
        x64_vek(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM1, y, -1);
        x64_vek_xx(bau, SPF_X64_VEK_PCMPGTQ, SPF_X64_XMM0, SPF_X64_XMM1);
    }
    if (gegenteil)
    {
        x64_vek_xx(bau, SPF_X64_VEK_PCMPEQD, SPF_X64_XMM1, SPF_X64_XMM1);
        x64_vek_xx(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM0, SPF_X64_XMM1);
    }
    return SPF_X64_XMM0;
}

// Alle Bahnen um dieselbe Weite; sie zählt modulo 64, ab der Breite der Bahn bleiben nur Nullen oder Vorzeichen
static SPF_x64_xmm_e
x64_vek_schieben(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    static const SPF_x64_vek_e um_zahl[4] = {
        SPF_X64_VEK_SCHIEBEN_W, SPF_X64_VEK_SCHIEBEN_W, SPF_X64_VEK_SCHIEBEN_D, SPF_X64_VEK_SCHIEBEN_Q };
    static const SPF_x64_vek_e um_wert[3][4] = {
        { SPF_X64_VEK_PSLLW, SPF_X64_VEK_PSLLW, SPF_X64_VEK_PSLLD, SPF_X64_VEK_PSLLQ },
        { SPF_X64_VEK_PSRLW, SPF_X64_VEK_PSRLW, SPF_X64_VEK_PSRLD, SPF_X64_VEK_PSRLQ },
        { SPF_X64_VEK_PSRAW, SPF_X64_VEK_PSRAW, SPF_X64_VEK_PSRAD, SPF_X64_VEK_PSRLQ } };
    SPF_x64_kodierer_t* kod = bau->kod;
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(bef->typ);
    g32 stufe = x64_vek_stufe(bahn);
    w32 links = bef->op == SPF_IR_OP_SCHIEBEN_LINKS;
    w32 mit_vorzeichen = !links && !spf_ir_typ_ist_vorzeichenlos(bahn);
    w32 nachbauen = mit_vorzeichen && stufe == 3; // PSRAQ gibt es erst mit AVX-512
    SPF_x64_platz_t a = bef->a;
    SPF_x64_platz_t weite = bef->b;
    if (weite.art == SPF_X64_PLATZ_KONST)
    {
        g32 n = (g32)(weite.zahl & 63);
        SPF_x64_xmm_e z = x64_vek_ziel(bef, SPF_X64_XMM0);
        spf_x64_vek_laden(bau, z, a);
        if (n > 0)
        {
            // Größere Weiten als die Bahn behandelt der Befehl wie gewünscht
            spf_x64_vek_rr(kod, um_zahl[stufe], links ? 6 : mit_vorzeichen && !nachbauen ? 4 : 2, (g32)z, n);
        }
        if (n > 0 && nachbauen)
        {
            // Das Vorzeichen steht jetzt bei Bit 63 - n; (x ^ m) - m füllt alles darüber auf
            SPF_x64_platz_t m = x64_vek_konstante(X64_VEK_VORZEICHEN_64 >> n);
            x64_vek(bau, SPF_X64_VEK_PXOR, z, m, -1);
            x64_vek(bau, SPF_X64_VEK_PSUBQ, z, m, -1);
        }
        return z;
    }
    spf_x64_and_ri32(kod, (SPF_x64_reg_e)weite.reg, 63);
    SPF_x64_vek_e op = um_wert[links ? 0 : mit_vorzeichen ? 2 : 1][stufe];
    if (nachbauen)
    {
        // Negative Zahlen vorher und nachher umdrehen, dann passen die nachrückenden Nullen
        spf_x64_mov_mr64(kod, bau->rahmen, (g32)bef->ablage.zahl, (SPF_x64_reg_e)weite.reg);
        spf_x64_vek_laden(bau, SPF_X64_XMM1, x64_vek_konstante(0));
        x64_vek(bau, SPF_X64_VEK_PCMPGTQ, SPF_X64_XMM1, a, -1);
        spf_x64_vek_laden(bau, SPF_X64_XMM0, a);
        x64_vek_xx(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM0, SPF_X64_XMM1);
        x64_vek(bau, op, SPF_X64_XMM0, bef->ablage, -1);
        x64_vek_xx(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM0, SPF_X64_XMM1);
        return SPF_X64_XMM0;
    }
    spf_x64_movq_xr(kod, SPF_X64_XMM1, (SPF_x64_reg_e)weite.reg);
    SPF_x64_xmm_e z = x64_vek_ziel(bef, SPF_X64_XMM0);
    spf_x64_vek_laden(bau, z, a);
    x64_vek_xx(bau, op, z, SPF_X64_XMM1);
    return z;
}

static SPF_x64_xmm_e
x64_vek_wandeln(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    SPF_x64_kodierer_t* kod = bau->kod;
    SPF_x64_platz_t a = bef->a;
    if (spf_ir_typ_bahn(bef->typ) == SPF_IR_TYP_D32)
    {
        SPF_x64_xmm_e z = x64_vek_ziel(bef, SPF_X64_XMM0);
        x64_vek(bau, SPF_X64_VEK_CVTDQ2PS, z, a, -1);
        return z;
    }
    // CVTTPS2DQ liefert -2^31 für alles, was nicht passt. Einzelne Zahlen gehen über 64 Bit und behalten die unteren
    // 32; steht irgendwo -2^31, rechnet darum jede Bahn wie eine einzelne Zahl
    x64_vek(bau, SPF_X64_VEK_CVTTPS2DQ, SPF_X64_XMM0, a, -1);
    spf_x64_vek_laden(bau, SPF_X64_XMM1, x64_vek_vorzeichen(2));
    x64_vek_xx(bau, SPF_X64_VEK_PCMPEQD, SPF_X64_XMM1, SPF_X64_XMM0);
    x64_vek_xx(bau, SPF_X64_VEK_PTEST, SPF_X64_XMM1, SPF_X64_XMM1);
    g32 fertig = spf_x64_kod_marke_neu(kod);
    spf_x64_jcc_marke(kod, SPF_X64_BED_E, fertig);
    w32 breit = kod->breit;
    for (g32 i = 0; i < spf_ir_typ_bahnen(bef->typ); ++i)
    {
        SPF_x64_platz_t teil = a;
        if (i >= 4)
        {
            x64_vek_hälfte(bau, SPF_X64_XMM1, a, 1);
            teil = x64_vek_reg(SPF_X64_XMM1);
        }
        x64_vek_breite(bau, false);
        x64_vek(bau, SPF_X64_VEK_PSHUFD, SPF_X64_XMM1, teil, i % 4);
        spf_x64_cvttss2si_rx(kod, SPF_X64_RAX, SPF_X64_XMM1);
        if (breit)
        {
            // PINSRD nullte die obere Hälfte
            spf_x64_vek_rr(kod, SPF_X64_VEK_MOVD, (g32)SPF_X64_XMM1, (g32)SPF_X64_RAX, -1);
            x64_vek_breite(bau, true);
            x64_vek_xx(bau, SPF_X64_VEK_VPBROADCASTD, SPF_X64_XMM1, SPF_X64_XMM1);
            spf_x64_vek_rr(kod, SPF_X64_VEK_VPBLENDD, (g32)SPF_X64_XMM0, (g32)SPF_X64_XMM1, 1 << i);
        }
        else
        {
            spf_x64_vek_rr(kod, SPF_X64_VEK_PINSRD, (g32)SPF_X64_XMM0, (g32)SPF_X64_RAX, i);
        }
    }
    spf_x64_kod_marke_setzen(kod, fertig);
    return SPF_X64_XMM0;
}

static SPF_x64_xmm_e
x64_vek_mathe(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    w32 kurz = spf_ir_typ_bahn(bef->typ) == SPF_IR_TYP_D32;
    SPF_x64_vek_e runden = kurz ? SPF_X64_VEK_ROUNDPS : SPF_X64_VEK_ROUNDPD;
    SPF_x64_platz_t a = bef->a;
    SPF_x64_xmm_e z = x64_vek_ziel(bef, SPF_X64_XMM0);
    switch (bef->zahl)
    {
        case SPF_MATHE_WURZEL:
            x64_vek(bau, kurz ? SPF_X64_VEK_SQRTPS : SPF_X64_VEK_SQRTPD, z, a, -1);
            break;
        case SPF_MATHE_BODEN:
            x64_vek(bau, runden, z, a, 9);
            break;
        case SPF_MATHE_DECKE:
            x64_vek(bau, runden, z, a, 10);
            break;
        case SPF_MATHE_RUNDE:
            // Mit der größten Zahl unter 0,5 im Vorzeichen von a, dann zur Null hin: Halbe gehen von der Null weg, und
            // 0,49999997 rundet nicht versehentlich auf 1
            z = SPF_X64_XMM0;
            spf_x64_vek_laden(bau, z, x64_vek_vorzeichen(kurz ? 2 : 3));
            x64_vek(bau, SPF_X64_VEK_PAND, z, a, -1);
            x64_vek(bau, SPF_X64_VEK_POR, z, x64_vek_konstante(kurz ? 0x3EFFFFFF3EFFFFFFULL : 0x3FDFFFFFFFFFFFFFULL), -1);
            x64_vek(bau, kurz ? SPF_X64_VEK_ADDPS : SPF_X64_VEK_ADDPD, z, a, -1);
            spf_x64_vek_rr(bau->kod, runden, (g32)z, (g32)z, 11);
            break;
        default: // SPF_MATHE_ABS
            return x64_vek_einfach(bau, bef, SPF_X64_VEK_PAND, a,
                x64_vek_konstante(kurz ? 0x7FFFFFFF7FFFFFFFULL : 0x7FFFFFFFFFFFFFFFULL), true, -1);
    }
    return z;
}

// Dieselbe Zahl in jeder Bahn
static SPF_x64_xmm_e
x64_vek_alle(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    SPF_x64_kodierer_t* kod = bau->kod;
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(bef->typ);
    g32 stufe = x64_vek_stufe(bahn);
    SPF_x64_platz_t zahl = bef->a;
    SPF_x64_xmm_e z = x64_vek_ziel(bef, SPF_X64_XMM0);
    if (zahl.art == SPF_X64_PLATZ_KONST || zahl.art == SPF_X64_PLATZ_DEZIMAL)
    {
        SPF_ir_bündel_t fest = { .teil = { 0, 0 } };
        for (g32 i = 0; i < 16 >> stufe; ++i)
        {
            memcpy(fest.bytes + ((g64)i << stufe), &zahl.zahl, (size_t)1 << stufe);
        }
        spf_x64_vek_laden(bau, z, x64_vek_konstante(fest.teil[0]));
        return z;
    }
    if (kod->breit)
    {
        static const SPF_x64_vek_e überallhin[4] = {
            SPF_X64_VEK_VPBROADCASTB, SPF_X64_VEK_VPBROADCASTW, SPF_X64_VEK_VPBROADCASTD, SPF_X64_VEK_VPBROADCASTQ };
        if (spf_ir_typ_ist_dezimal(bahn))
        {
            spf_x64_vek_rr(
                kod, stufe == 2 ? SPF_X64_VEK_VBROADCASTSS : SPF_X64_VEK_VBROADCASTSD, (g32)z, zahl.reg, -1);
            return z;
        }
        if (stufe == 3) spf_x64_movq_xr(kod, z, (SPF_x64_reg_e)zahl.reg);
        else            spf_x64_vek_rr(kod, SPF_X64_VEK_MOVD, (g32)z, zahl.reg, -1);
        x64_vek_xx(bau, überallhin[stufe], z, z);
        return z;
    }
    if (spf_ir_typ_ist_dezimal(bahn))
    {
        spf_x64_vek_rr(kod, SPF_X64_VEK_PSHUFD, (g32)z, zahl.reg, stufe == 2 ? 0x00 : 0x44);
        return z;
    }
    if (stufe == 3) spf_x64_movq_xr(kod, z, (SPF_x64_reg_e)zahl.reg);
    else            spf_x64_vek_rr(kod, SPF_X64_VEK_MOVD, (g32)z, zahl.reg, -1);
    if (stufe == 0)
    {
        spf_x64_vek_laden(bau, SPF_X64_XMM1, x64_vek_konstante(0));
        x64_vek_xx(bau, SPF_X64_VEK_PSHUFB, z, SPF_X64_XMM1);
    }
    else
    {
        if (stufe == 1)
        {
            spf_x64_vek_rr(kod, SPF_X64_VEK_PSHUFLW, (g32)z, (g32)z, 0x00);
        }
        spf_x64_vek_rr(kod, SPF_X64_VEK_PSHUFD, (g32)z, (g32)z, stufe == 3 ? 0x44 : 0x00);
    }
    return z;
}

static SPF_x64_xmm_e
x64_vek_bahn_dezimal(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    g32 i = (g32)bef->zahl;
    SPF_x64_xmm_e z = x64_vek_ziel(bef, SPF_X64_XMM0);
    if (i == 0) spf_x64_vek_laden(bau, z, bef->a);
    else        x64_vek(bau, SPF_X64_VEK_PSHUFD, z, bef->a, bef->typ == SPF_IR_TYP_D32 ? i : 0xEE);
    return z;
}

static SPF_x64_reg_e
x64_vek_bahn_ganz(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    SPF_x64_kodierer_t* kod = bau->kod;
    g32 i = (g32)bef->zahl;
    SPF_x64_platz_t a = bef->a;
    SPF_x64_reg_e z = bef->ziel >= 0 ? (SPF_x64_reg_e)bef->ziel : SPF_X64_RAX;
    if (a.art != SPF_X64_PLATZ_XMM)
    {
        spf_x64_vek_laden(bau, SPF_X64_XMM0, a);
        a = x64_vek_reg(SPF_X64_XMM0);
    }
    switch (x64_vek_stufe(bef->typ))
    {
        case 0:
            spf_x64_vek_rr(kod, SPF_X64_VEK_PEXTRB, a.reg, (g32)z, i);
            break;
        case 1:
            spf_x64_vek_rr(kod, SPF_X64_VEK_PEXTRW, (g32)z, a.reg, i);
            break;
        case 2:
            if (i == 0) spf_x64_vek_rr(kod, SPF_X64_VEK_MOVD_GPR, a.reg, (g32)z, -1);
            else        spf_x64_vek_rr(kod, SPF_X64_VEK_PEXTRD, a.reg, (g32)z, i);
            break;
        default:
            if (i == 0) spf_x64_movq_rx(kod, z, (SPF_x64_xmm_e)a.reg);
            else        spf_x64_vek_rr(kod, SPF_X64_VEK_PEXTRQ, a.reg, (g32)z, i);
            break;
    }
    return z;
}

static SPF_x64_xmm_e
x64_vek_bahn_setzen(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    SPF_x64_kodierer_t* kod = bau->kod;
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(bef->typ);
    g32 i = (g32)bef->zahl;
    SPF_x64_platz_t a = bef->a;
    SPF_x64_xmm_e z = x64_vek_ziel(bef, SPF_X64_XMM0);
    if (spf_ir_typ_ist_dezimal(bahn))
    {
        SPF_x64_xmm_e q = (SPF_x64_xmm_e)bef->b.reg;
        z = z == q ? SPF_X64_XMM0 : z;
        spf_x64_vek_laden(bau, z, a);
        if (bahn == SPF_IR_TYP_D32) spf_x64_vek_rr(kod, SPF_X64_VEK_INSERTPS, (g32)z, (g32)q, i << 4);
        else x64_vek_xx(bau, i == 0 ? SPF_X64_VEK_MOVSD : SPF_X64_VEK_PUNPCKLQDQ, z, q);
        return z;
    }
    static const SPF_x64_vek_e setzen[4] = {
        SPF_X64_VEK_PINSRB, SPF_X64_VEK_PINSRW, SPF_X64_VEK_PINSRD, SPF_X64_VEK_PINSRQ };
    spf_x64_vek_laden(bau, z, a);
    spf_x64_vek_rr(kod, setzen[x64_vek_stufe(bahn)], (g32)z, bef->b.reg, i);
    return z;
}

// Eine Maske entsteht nur aus Vergleichen und ihren Verknüpfungen: Jedes Byte ist 0 oder 255, und PBLENDVB wählt
// dieselben Bits wie die Formel mit ∧ und ∨
static SPF_x64_xmm_e
x64_vek_wählen(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    SPF_x64_platz_t wahr = bef->b;
    SPF_x64_platz_t sonst = bef->c;
    SPF_x64_xmm_e z = x64_vek_ziel(bef, SPF_X64_XMM1);
    if (wahr.art == SPF_X64_PLATZ_XMM && wahr.reg == (g32)z)
    {
        z = SPF_X64_XMM1;
    }
    spf_x64_vek_laden(bau, SPF_X64_XMM0, bef->a);
    spf_x64_vek_laden(bau, z, sonst);
    x64_vek(bau, SPF_X64_VEK_PBLENDVB, z, wahr, -1);
    return z;
}

static SPF_x64_reg_e
x64_vek_bits(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    SPF_x64_kodierer_t* kod = bau->kod;
    SPF_ir_typ_e typ = bef->quelle;
    g32 stufe = x64_vek_stufe(spf_ir_typ_bahn(typ));
    SPF_x64_reg_e z = bef->ziel >= 0 ? (SPF_x64_reg_e)bef->ziel : SPF_X64_RAX;
    SPF_x64_xmm_e a = bef->a.art == SPF_X64_PLATZ_XMM ? (SPF_x64_xmm_e)bef->a.reg : SPF_X64_XMM0;
    spf_x64_vek_laden(bau, a, bef->a);
    w32 breit = kod->breit;
    if (stufe == 1 && breit)
    {
        // PACKSSWB mischt die Hälften: die obere kommt als eigener Operand
        x64_vek_hälfte(bau, SPF_X64_XMM1, x64_vek_reg(a), 1);
        x64_vek_breite(bau, false);
        spf_x64_movaps_xx(kod, SPF_X64_XMM0, a);
        x64_vek_xx(bau, SPF_X64_VEK_PACKSSWB, SPF_X64_XMM0, SPF_X64_XMM1);
        a = SPF_X64_XMM0;
    }
    else if (stufe == 1)
    {
        // Halb so breite Bahnen, die das Vorzeichen behalten; oben kommen Nullen dazu
        spf_x64_movaps_xx(kod, SPF_X64_XMM0, a);
        x64_vek(bau, SPF_X64_VEK_PACKSSWB, SPF_X64_XMM0, x64_vek_konstante(0), -1);
        a = SPF_X64_XMM0;
    }
    spf_x64_vek_rr(kod, stufe < 2 ? SPF_X64_VEK_PMOVMSKB : stufe == 2 ? SPF_X64_VEK_MOVMSKPS : SPF_X64_VEK_MOVMSKPD,
        (g32)z, (g32)a, -1);
    x64_vek_breite(bau, breit);
    if (bef->zahl == SPF_BÜNDEL_ANZAHL)
    {
        spf_x64_vek_rr(kod, SPF_X64_VEK_POPCNT, (g32)z, (g32)z, -1);
    }
    else if (bef->zahl == SPF_BÜNDEL_ERSTE)
    {
        // Ein Bit hinter der letzten Bahn: Ist keine wahr, kommt ihre Zahl heraus
        w32 alle = spf_ir_typ_bahnen(typ) == 32; // 32-Bit-Befehle reichen dann nicht
        if (alle) spf_x64_bts_r64_imm8(kod, z, 32);
        else      spf_x64_alu_ri32(kod, false, SPF_X64_ALU_OR, z, 1 << spf_ir_typ_bahnen(typ));
        spf_x64_vek_rr(kod, alle ? SPF_X64_VEK_BSF_64 : SPF_X64_VEK_BSF, (g32)z, (g32)z, -1);
    }
    return z;
}

// Eine feste neue Reihenfolge der Bytes, bei 32 Byte in jeder Hälfte dieselbe; Stellen über 15 werden 0
static SPF_x64_xmm_e
x64_vek_ordnen(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    SPF_x64_platz_t a = bef->a;
    SPF_x64_xmm_e z = x64_vek_ziel(bef, SPF_X64_XMM0);
    SPF_ir_bündel_t muster = { .teil = { (n64)bef->zahl, (n64)bef->hoch } };
    w32 worte = true; // lauter ganze 32-Bit-Stücke
    g32 wahl = 0;
    for (g32 i = 0; i < 16; ++i)
    {
        n8 von = muster.bytes[i];
        worte = worte && von < 16 && von % 4 == i % 4 && von / 4 == muster.bytes[i / 4 * 4] / 4;
        wahl |= i % 4 == 0 && von < 16 ? (von / 4) << (i / 2) : 0;
    }
    if (worte)
    {
        x64_vek(bau, SPF_X64_VEK_PSHUFD, z, a, wahl);
        return z;
    }
    g32 rechts = muster.bytes[0] < 16 ? muster.bytes[0] : 0; // um so viele Bytes verschoben, wenn alles passt
    g32 links = 0;
    while (links < 16 && muster.bytes[links] > 15)
    {
        links += 1;
    }
    w32 nur_rechts = rechts > 0;
    w32 nur_links = links > 0 && links < 16;
    for (g32 i = 0; i < 16; ++i)
    {
        g32 von = muster.bytes[i] > 15 ? -1 : muster.bytes[i];
        nur_rechts = nur_rechts && von == (i + rechts < 16 ? i + rechts : -1);
        nur_links = nur_links && von == (i >= links ? i - links : -1);
    }
    spf_x64_vek_laden(bau, z, a);
    if (nur_rechts || nur_links)
    {
        spf_x64_vek_rr(bau->kod, SPF_X64_VEK_SCHIEBEN_Q, nur_rechts ? 3 : 7, (g32)z, nur_rechts ? rechts : links);
    }
    else
    {
        for (g32 i = 0; i < 16; ++i)
        {
            muster.bytes[i] = muster.bytes[i] > 15 ? 0x80 : muster.bytes[i];
        }
        SPF_x64_platz_t tafel = {
            .art = SPF_X64_PLATZ_BÜNDEL, .zahl = (g64)muster.teil[0], .hoch = (g64)muster.teil[1], .bündel = true };
        x64_vek(bau, SPF_X64_VEK_PSHUFB, z, tafel, -1);
    }
    return z;
}

// Min und Max auf 64 Bit: Vergleichen und auswählen
static SPF_x64_xmm_e
x64_vek_grenze_64(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef, SPF_x64_platz_t a, SPF_x64_platz_t b)
{
    w32 max = bef->zahl == SPF_BÜNDEL_MAX;
    SPF_x64_platz_t groß = max ? a : b; // wo groß > klein gilt, ist a gesucht
    SPF_x64_platz_t klein = max ? b : a;
    spf_x64_vek_laden(bau, SPF_X64_XMM0, groß);
    if (spf_ir_typ_ist_vorzeichenlos(spf_ir_typ_bahn(bef->typ)))
    {
        spf_x64_vek_laden(bau, SPF_X64_XMM1, x64_vek_vorzeichen(3));
        x64_vek_xx(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM0, SPF_X64_XMM1);
        x64_vek(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM1, klein, -1);
        x64_vek_xx(bau, SPF_X64_VEK_PCMPGTQ, SPF_X64_XMM0, SPF_X64_XMM1);
    }
    else
    {
        x64_vek(bau, SPF_X64_VEK_PCMPGTQ, SPF_X64_XMM0, klein, -1);
    }
    spf_x64_vek_laden(bau, SPF_X64_XMM1, b);
    x64_vek(bau, SPF_X64_VEK_BLENDVPD, SPF_X64_XMM1, a, -1);
    return SPF_X64_XMM1;
}

static SPF_x64_vek_e
x64_vek_zweistellig(SPF_bündel_rechnung_e rechnung, SPF_ir_typ_e bahn)
{
    static const SPF_x64_vek_e min[2][3] = {
        { SPF_X64_VEK_PMINSB, SPF_X64_VEK_PMINSW, SPF_X64_VEK_PMINSD },
        { SPF_X64_VEK_PMINUB, SPF_X64_VEK_PMINUW, SPF_X64_VEK_PMINUD } };
    static const SPF_x64_vek_e max[2][3] = {
        { SPF_X64_VEK_PMAXSB, SPF_X64_VEK_PMAXSW, SPF_X64_VEK_PMAXSD },
        { SPF_X64_VEK_PMAXUB, SPF_X64_VEK_PMAXUW, SPF_X64_VEK_PMAXUD } };
    static const SPF_x64_vek_e plus[2][2] = {
        { SPF_X64_VEK_PADDSB, SPF_X64_VEK_PADDSW }, { SPF_X64_VEK_PADDUSB, SPF_X64_VEK_PADDUSW } };
    static const SPF_x64_vek_e minus[2][2] = {
        { SPF_X64_VEK_PSUBSB, SPF_X64_VEK_PSUBSW }, { SPF_X64_VEK_PSUBUSB, SPF_X64_VEK_PSUBUSW } };
    static const SPF_x64_vek_e unten[4] = {
        SPF_X64_VEK_PUNPCKLBW, SPF_X64_VEK_PUNPCKLWD, SPF_X64_VEK_PUNPCKLDQ, SPF_X64_VEK_PUNPCKLQDQ };
    static const SPF_x64_vek_e oben[4] = {
        SPF_X64_VEK_PUNPCKHBW, SPF_X64_VEK_PUNPCKHWD, SPF_X64_VEK_PUNPCKHDQ, SPF_X64_VEK_PUNPCKHQDQ };
    g32 stufe = x64_vek_stufe(bahn);
    g32 ohne = spf_ir_typ_ist_vorzeichenlos(bahn) ? 1 : 0;
    w32 dezimal = spf_ir_typ_ist_dezimal(bahn);
    switch (rechnung)
    {
        case SPF_BÜNDEL_MIN:
            return dezimal ? (stufe == 2 ? SPF_X64_VEK_MINPS : SPF_X64_VEK_MINPD) : min[ohne][stufe];
        case SPF_BÜNDEL_MAX:
            return dezimal ? (stufe == 2 ? SPF_X64_VEK_MAXPS : SPF_X64_VEK_MAXPD) : max[ohne][stufe];
        case SPF_BÜNDEL_ADDIERE_GESÄTTIGT:     return plus[ohne][stufe];
        case SPF_BÜNDEL_SUBTRAHIERE_GESÄTTIGT: return minus[ohne][stufe];
        case SPF_BÜNDEL_MITTEL:                return stufe == 0 ? SPF_X64_VEK_PAVGB : SPF_X64_VEK_PAVGW;
        case SPF_BÜNDEL_MAL_HOCH:              return ohne ? SPF_X64_VEK_PMULHUW : SPF_X64_VEK_PMULHW;
        case SPF_BÜNDEL_MAL_PAARE:             return SPF_X64_VEK_PMADDWD;
        case SPF_BÜNDEL_VERZAHNEN_UNTEN:       return unten[stufe];
        default:                               return oben[stufe];
    }
}

static SPF_x64_xmm_e
x64_vek_erweitern(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef, SPF_ir_typ_e von)
{
    static const SPF_x64_vek_e erweitern[2][3] = {
        { SPF_X64_VEK_PMOVSXBW, SPF_X64_VEK_PMOVSXWD, SPF_X64_VEK_PMOVSXDQ },
        { SPF_X64_VEK_PMOVZXBW, SPF_X64_VEK_PMOVZXWD, SPF_X64_VEK_PMOVZXDQ } };
    SPF_x64_platz_t a = bef->a;
    SPF_x64_xmm_e z = x64_vek_ziel(bef, SPF_X64_XMM0);
    if (bef->zahl == SPF_BÜNDEL_ERWEITERN_OBEN && bau->kod->breit)
    {
        x64_vek_hälfte(bau, z, a, 1);
        a = x64_vek_reg(z);
    }
    else if (bef->zahl == SPF_BÜNDEL_ERWEITERN_OBEN)
    {
        x64_vek(bau, SPF_X64_VEK_PSHUFD, z, a, 0xEE);
        a = x64_vek_reg(z);
    }
    x64_vek(bau, spf_ir_typ_ist_dezimal(von) ? SPF_X64_VEK_CVTPS2PD
        : erweitern[spf_ir_typ_ist_vorzeichenlos(von) ? 1 : 0][x64_vek_stufe(von)], z, a, -1);
    return z;
}

// PUNPCKL… und PUNPCKH… verzahnen je Hälfte; das Bündel will die ersten oder die letzten Bahnen des Ganzen
static SPF_x64_xmm_e
x64_vek_verzahnen_breit(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef, SPF_ir_typ_e von)
{
    spf_x64_vek_laden(bau, SPF_X64_XMM0, bef->a);
    spf_x64_vek_laden(bau, SPF_X64_XMM1, bef->a);
    x64_vek(bau, x64_vek_zweistellig(SPF_BÜNDEL_VERZAHNEN_UNTEN, von), SPF_X64_XMM0, bef->b, -1);
    x64_vek(bau, x64_vek_zweistellig(SPF_BÜNDEL_VERZAHNEN_OBEN, von), SPF_X64_XMM1, bef->b, -1);
    spf_x64_vek_rr(bau->kod, SPF_X64_VEK_VPERM2I128, (g32)SPF_X64_XMM0, (g32)SPF_X64_XMM1,
        bef->zahl == SPF_BÜNDEL_VERZAHNEN_UNTEN ? 0x20 : 0x31);
    return SPF_X64_XMM0;
}

static SPF_x64_xmm_e
x64_vek_rechnung(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    SPF_bündel_rechnung_e rechnung = (SPF_bündel_rechnung_e)bef->zahl;
    SPF_ir_typ_e von = spf_ir_typ_bahn(bef->quelle);
    g32 stufe = x64_vek_stufe(von);
    w32 ganz = spf_ir_typ_ist_ganzzahl(von);
    SPF_x64_platz_t a = bef->a;
    SPF_x64_platz_t b = bef->b;
    switch (rechnung)
    {
        case SPF_BÜNDEL_UMDEUTEN:
        {
            SPF_x64_xmm_e z = x64_vek_ziel(bef, SPF_X64_XMM0);
            spf_x64_vek_laden(bau, z, a);
            return z;
        }

        case SPF_BÜNDEL_BETRAG:
        {
            if (stufe < 3)
            {
                static const SPF_x64_vek_e betrag[3] = { SPF_X64_VEK_PABSB, SPF_X64_VEK_PABSW, SPF_X64_VEK_PABSD };
                SPF_x64_xmm_e z = x64_vek_ziel(bef, SPF_X64_XMM0);
                x64_vek(bau, betrag[stufe], z, a, -1);
                return z;
            }
            // (x ^ m) - m mit m = -1 für negative Zahlen
            spf_x64_vek_laden(bau, SPF_X64_XMM1, x64_vek_konstante(0));
            x64_vek(bau, SPF_X64_VEK_PCMPGTQ, SPF_X64_XMM1, a, -1);
            spf_x64_vek_laden(bau, SPF_X64_XMM0, a);
            x64_vek_xx(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM0, SPF_X64_XMM1);
            x64_vek_xx(bau, SPF_X64_VEK_PSUBQ, SPF_X64_XMM0, SPF_X64_XMM1);
            return SPF_X64_XMM0;
        }

        case SPF_BÜNDEL_ERWEITERN_UNTEN:
        case SPF_BÜNDEL_ERWEITERN_OBEN:
            return x64_vek_erweitern(bau, bef, von);

        case SPF_BÜNDEL_TAFEL:
            // PSHUFB liefert nur bei gesetztem obersten Bit eine 0; ab 16 setzt es die gesättigte Summe
            spf_x64_vek_laden(bau, SPF_X64_XMM1, b);
            x64_vek(bau, SPF_X64_VEK_PADDUSB, SPF_X64_XMM1, x64_vek_konstante(0x7070707070707070ULL), -1);
            spf_x64_vek_laden(bau, SPF_X64_XMM0, a);
            x64_vek_xx(bau, SPF_X64_VEK_PSHUFB, SPF_X64_XMM0, SPF_X64_XMM1);
            return SPF_X64_XMM0;

        case SPF_BÜNDEL_VERENGEN:
        {
            if (!ganz)
            {
                x64_vek(bau, SPF_X64_VEK_CVTPD2PS, SPF_X64_XMM0, a, -1);
                x64_vek(bau, SPF_X64_VEK_CVTPD2PS, SPF_X64_XMM1, b, -1);
                if (bau->kod->breit)
                {
                    spf_x64_vek_rr(bau->kod, SPF_X64_VEK_VINSERTI128, (g32)SPF_X64_XMM0, (g32)SPF_X64_XMM1, 1);
                    return SPF_X64_XMM0;
                }
                x64_vek_xx(bau, SPF_X64_VEK_PUNPCKLQDQ, SPF_X64_XMM0, SPF_X64_XMM1);
                return SPF_X64_XMM0;
            }
            // Die Quellen lesen diese Befehle immer mit Vorzeichen; dafür sorgt der Senker
            w32 ohne = spf_ir_typ_ist_vorzeichenlos(spf_ir_typ_bahn(bef->typ));
            SPF_x64_xmm_e z = x64_vek_einfach(bau, bef, stufe == 1 ? (ohne ? SPF_X64_VEK_PACKUSWB : SPF_X64_VEK_PACKSSWB)
                : ohne ? SPF_X64_VEK_PACKUSDW : SPF_X64_VEK_PACKSSDW, a, b, false, -1);
            if (bau->kod->breit)
            {
                // Jetzt liegen a unten, b unten, a oben, b oben hintereinander
                spf_x64_vek_rr(bau->kod, SPF_X64_VEK_VPERMQ, (g32)z, (g32)z, 0xD8);
            }
            return z;
        }

        case SPF_BÜNDEL_MITTEL:
            if (!spf_ir_typ_ist_vorzeichenlos(von))
            {
                // Um die Hälfte des Zahlenbereichs verschoben, und danach zurück
                SPF_x64_platz_t oben = x64_vek_vorzeichen(stufe);
                spf_x64_vek_laden(bau, SPF_X64_XMM0, a);
                x64_vek(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM0, oben, -1);
                spf_x64_vek_laden(bau, SPF_X64_XMM1, b);
                x64_vek(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM1, oben, -1);
                x64_vek_xx(bau, x64_vek_zweistellig(rechnung, von), SPF_X64_XMM0, SPF_X64_XMM1);
                x64_vek(bau, SPF_X64_VEK_PXOR, SPF_X64_XMM0, oben, -1);
                return SPF_X64_XMM0;
            }
            return x64_vek_einfach(bau, bef, x64_vek_zweistellig(rechnung, von), a, b, true, -1);

        case SPF_BÜNDEL_MIN:
        case SPF_BÜNDEL_MAX:
            if (ganz && stufe == 3)
            {
                return x64_vek_grenze_64(bau, bef, a, b);
            }
            return x64_vek_einfach(bau, bef, x64_vek_zweistellig(rechnung, von), a, b, ganz, -1);

        default:
            if (bau->kod->breit && (rechnung == SPF_BÜNDEL_VERZAHNEN_UNTEN || rechnung == SPF_BÜNDEL_VERZAHNEN_OBEN))
            {
                return x64_vek_verzahnen_breit(bau, bef, von);
            }
            return x64_vek_einfach(bau, bef, x64_vek_zweistellig(rechnung, von), a, b,
                rechnung == SPF_BÜNDEL_ADDIERE_GESÄTTIGT || rechnung == SPF_BÜNDEL_MAL_HOCH ||
                rechnung == SPF_BÜNDEL_MAL_PAARE, -1);
    }
}

static SPF_x64_xmm_e
x64_vek_umkehren(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(bef->typ);
    SPF_x64_platz_t a = bef->a;
    if (bef->op == SPF_IR_OP_BIT_NICHT)
    {
        return x64_vek_einfach(bau, bef, SPF_X64_VEK_PXOR, x64_vek_konstante(~(n64)0), a, true, -1);
    }
    if (spf_ir_typ_ist_dezimal(bahn))
    {
        return x64_vek_einfach(bau, bef, SPF_X64_VEK_PXOR, a, x64_vek_vorzeichen(x64_vek_stufe(bahn)), true, -1);
    }
    static const SPF_x64_vek_e minus[4] = {
        SPF_X64_VEK_PSUBB, SPF_X64_VEK_PSUBW, SPF_X64_VEK_PSUBD, SPF_X64_VEK_PSUBQ };
    return x64_vek_einfach(bau, bef, minus[x64_vek_stufe(bahn)], x64_vek_konstante(0), a, false, -1);
}

w32
spf_x64_vek_rechnet(SPF_ir_op_e op)
{
    switch (op)
    {
        case SPF_IR_OP_KONST_BÜNDEL:
        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_DIV:
        case SPF_IR_OP_ADD_UMBRUCH:
        case SPF_IR_OP_SUB_UMBRUCH:
        case SPF_IR_OP_MUL_UMBRUCH:
        case SPF_IR_OP_NEG:
        case SPF_IR_OP_BIT_NICHT:
        case SPF_IR_OP_GLEICH:
        case SPF_IR_OP_UNGLEICH:
        case SPF_IR_OP_KLEINER:
        case SPF_IR_OP_KLEINER_GLEICH:
        case SPF_IR_OP_GRÖSSER:
        case SPF_IR_OP_GRÖSSER_GLEICH:
        case SPF_IR_OP_BIT_UND:
        case SPF_IR_OP_BIT_ODER:
        case SPF_IR_OP_BIT_XOR:
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
        case SPF_IR_OP_WANDELN:
        case SPF_IR_OP_MATHE:
        case SPF_IR_OP_BÜNDEL_ALLE:
        case SPF_IR_OP_BÜNDEL_BAHN_LESEN:
        case SPF_IR_OP_BÜNDEL_BAHN_SETZEN:
        case SPF_IR_OP_BÜNDEL_WÄHLEN:
        case SPF_IR_OP_BÜNDEL_BITS:
        case SPF_IR_OP_BÜNDEL_ORDNEN:
        case SPF_IR_OP_BÜNDEL_RECHNEN:
        case SPF_IR_OP_BÜNDEL_FÜGEN:
        case SPF_IR_OP_BÜNDEL_HÄLFTE:
            return true;
        default:
            return false;
    }
}

// Zwei Bündel zu 16 Byte in einem Register
static SPF_x64_xmm_e
x64_vek_fügen(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    SPF_x64_xmm_e z = x64_vek_ziel(bef, SPF_X64_XMM0);
    if (bef->b.art == SPF_X64_PLATZ_XMM && bef->b.reg == (g32)z)
    {
        z = SPF_X64_XMM0;
    }
    x64_vek_breite(bau, false);
    spf_x64_vek_laden(bau, z, bef->a);
    x64_vek_breite(bau, true);
    x64_vek(bau, SPF_X64_VEK_VINSERTI128, z, bef->b, 1);
    return z;
}

static SPF_x64_xmm_e
x64_vek_rechne(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    switch (bef->op)
    {
        case SPF_IR_OP_KONST_BÜNDEL:
        {
            SPF_x64_platz_t fest = {
                .art = SPF_X64_PLATZ_BÜNDEL, .zahl = bef->zahl, .hoch = bef->hoch, .bündel = true };
            SPF_x64_xmm_e z = x64_vek_ziel(bef, SPF_X64_XMM0);
            spf_x64_vek_laden(bau, z, fest);
            return z;
        }
        case SPF_IR_OP_NEG:
        case SPF_IR_OP_BIT_NICHT:
            return x64_vek_umkehren(bau, bef);
        case SPF_IR_OP_GLEICH:
        case SPF_IR_OP_UNGLEICH:
        case SPF_IR_OP_KLEINER:
        case SPF_IR_OP_KLEINER_GLEICH:
        case SPF_IR_OP_GRÖSSER:
        case SPF_IR_OP_GRÖSSER_GLEICH:
            return x64_vek_vergleichen(bau, bef);
        case SPF_IR_OP_BIT_UND:
            return x64_vek_einfach(bau, bef, SPF_X64_VEK_PAND, bef->a, bef->b, true, -1);
        case SPF_IR_OP_BIT_ODER:
            return x64_vek_einfach(bau, bef, SPF_X64_VEK_POR, bef->a, bef->b, true, -1);
        case SPF_IR_OP_BIT_XOR:
            return x64_vek_einfach(bau, bef, SPF_X64_VEK_PXOR, bef->a, bef->b, true, -1);
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
            return x64_vek_schieben(bau, bef);
        case SPF_IR_OP_WANDELN:
            return x64_vek_wandeln(bau, bef);
        case SPF_IR_OP_MATHE:
            return x64_vek_mathe(bau, bef);
        case SPF_IR_OP_BÜNDEL_ALLE:
            return x64_vek_alle(bau, bef);
        case SPF_IR_OP_BÜNDEL_BAHN_LESEN:
            return x64_vek_bahn_dezimal(bau, bef);
        case SPF_IR_OP_BÜNDEL_BAHN_SETZEN:
            return x64_vek_bahn_setzen(bau, bef);
        case SPF_IR_OP_BÜNDEL_WÄHLEN:
            return x64_vek_wählen(bau, bef);
        case SPF_IR_OP_BÜNDEL_ORDNEN:
            return x64_vek_ordnen(bau, bef);
        case SPF_IR_OP_BÜNDEL_RECHNEN:
            return x64_vek_rechnung(bau, bef);
        case SPF_IR_OP_BÜNDEL_FÜGEN:
            return x64_vek_fügen(bau, bef);
        case SPF_IR_OP_BÜNDEL_HÄLFTE:
        {
            SPF_x64_xmm_e z = x64_vek_ziel(bef, SPF_X64_XMM0);
            x64_vek_hälfte(bau, z, bef->a, (g32)bef->zahl);
            return z;
        }
        default:
            return x64_vek_punkt_rechnen(bau, bef);
    }
}

static w32
x64_vek_ist_breit(const SPF_x64_vek_befehl_t* bef)
{
    return spf_ir_typ_ist_breites_bündel(bef->typ) || spf_ir_typ_ist_breites_bündel(bef->quelle);
}

SPF_x64_xmm_e
spf_x64_vek_ausgeben(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    w32 vorher = x64_vek_breite(bau, x64_vek_ist_breit(bef));
    SPF_x64_xmm_e erg = x64_vek_rechne(bau, bef);
    x64_vek_breite(bau, vorher);
    return erg;
}

SPF_x64_reg_e
spf_x64_vek_auslesen(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef)
{
    w32 vorher = x64_vek_breite(bau, x64_vek_ist_breit(bef));
    SPF_x64_reg_e erg = bef->op == SPF_IR_OP_BÜNDEL_BITS ? x64_vek_bits(bau, bef) : x64_vek_bahn_ganz(bau, bef);
    x64_vek_breite(bau, vorher);
    return erg;
}
