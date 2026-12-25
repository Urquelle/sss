// Bündel im x64-Backend (k/bündel.md 6.2; Teil von spf/x64.c): SSE4.2, also x86-64-v2.
//
// Maßstab ist spf_ir_bündel_rechnen (spf/ir_bündel.c): Hier müssen dieselben Bits herauskommen. Hilfsregister sind
// nur XMM0 und XMM1, RAX, R10 und R11. Operanden stehen in einem Register, ausgerichtet im Rahmen oder in den
// Festdaten; alle drei Orte darf ein SSE-Befehl unmittelbar lesen. Was mehrere Schritte braucht, rechnet in XMM0 und
// XMM1 und schreibt das Ziel erst am Ende, denn das Zielregister kann zugleich ein Operand sein.

#define X64_VEK_VORZEICHEN_64 0x8000000000000000ULL

// a = a op b; `imm` -1: der Befehl hat keins
static void
x64_vek(SPF_x64_routine_bau_t* rb, SPF_x64_vek_e op, SPF_x64_xmm_e a, SPF_x64_platz_t b, g32 imm)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    if (b.art == SPF_X64_PLATZ_XMM)
    {
        spf_x64_vek_rr(kod, op, (g32)a, b.reg, imm);
    }
    else if (b.art == SPF_X64_PLATZ_RAHMEN)
    {
        spf_x64_vek_rm(kod, op, (g32)a, SPF_X64_RBP, (g32)b.zahl, imm);
    }
    else
    {
        spf_x64_vek_rip_relok(kod, op, (g32)a, bis_text(".rdata"),
            (g64)x64_rodata_bündel_hinzufügen(rb->mb, (n64)b.zahl, (n64)b.hoch), imm);
    }
}

static void
x64_vek_xx(SPF_x64_routine_bau_t* rb, SPF_x64_vek_e op, SPF_x64_xmm_e a, SPF_x64_xmm_e b)
{
    spf_x64_vek_rr(rb->mb->kod, op, (g32)a, (g32)b, -1);
}

static void
x64_vek_laden(SPF_x64_routine_bau_t* rb, SPF_x64_xmm_e ziel, SPF_x64_platz_t quelle)
{
    x64_umzug_bündel(rb, x64_platz_xmm(ziel), quelle);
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
x64_bahn_stufe(SPF_ir_typ_e bahn)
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

// In diesem Register darf das Ergebnis entstehen, sobald `op1` gelesen ist
static SPF_x64_xmm_e
x64_vek_ziel(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    return x64_ziel_xmm(rb, ia->ziel, SPF_X64_XMM0);
}

// Ergebnis = a op b in einem Befehl
static void
x64_vek_einfach(
    SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, SPF_x64_vek_e op, SPF_x64_platz_t a, SPF_x64_platz_t b,
    w32 vertauschbar, g32 imm)
{
    SPF_x64_xmm_e z = x64_vek_ziel(rb, ia);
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
    x64_vek_laden(rb, z, a);
    x64_vek(rb, op, z, b, imm);
    x64_wert_speichern_xmm(rb, ia->ziel, z);
}

// Springt in die Falle, wenn in `x` das oberste Bit einer Bahn steht
static void
x64_vek_falle_vorzeichen(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, SPF_x64_xmm_e x, w32 breit, g32 grund)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    spf_x64_vek_rr(kod, breit ? SPF_X64_VEK_MOVMSKPD : SPF_X64_VEK_MOVMSKPS, (g32)SPF_X64_RAX, (g32)x, -1);
    spf_x64_test_rr(kod, SPF_X64_RAX, SPF_X64_RAX);
    spf_x64_jcc_marke(kod, SPF_X64_BED_NE, x64_falle(rb, ia, grund));
}

// Springt in die Falle, wenn in `x` irgendein Bit von `maske` steht
static void
x64_vek_falle_bits(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, SPF_x64_xmm_e x, SPF_x64_platz_t maske)
{
    x64_vek(rb, SPF_X64_VEK_PTEST, x, maske, -1);
    spf_x64_jcc_marke(rb->mb->kod, SPF_X64_BED_NE, x64_falle(rb, ia, 1));
}

// + und - auf ganzen Zahlen mit Prüfung jeder Bahn
static void
x64_bündel_strich_geprüft(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, SPF_x64_platz_t a, SPF_x64_platz_t b)
{
    static const SPF_x64_vek_e umbruch[2][4] = {
        { SPF_X64_VEK_PADDB, SPF_X64_VEK_PADDW, SPF_X64_VEK_PADDD, SPF_X64_VEK_PADDQ },
        { SPF_X64_VEK_PSUBB, SPF_X64_VEK_PSUBW, SPF_X64_VEK_PSUBD, SPF_X64_VEK_PSUBQ } };
    static const SPF_x64_vek_e gesättigt[2][2][2] = {
        { { SPF_X64_VEK_PADDSB, SPF_X64_VEK_PADDSW }, { SPF_X64_VEK_PADDUSB, SPF_X64_VEK_PADDUSW } },
        { { SPF_X64_VEK_PSUBSB, SPF_X64_VEK_PSUBSW }, { SPF_X64_VEK_PSUBUSB, SPF_X64_VEK_PSUBUSW } } };
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(ia->typ);
    g32 stufe = x64_bahn_stufe(bahn);
    g32 minus = ia->op == SPF_IR_OP_SUB ? 1 : 0;
    w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(bahn);
    SPF_x64_vek_e op = umbruch[minus][stufe];
    if (stufe < 2)
    {
        // Übergelaufen ist eine Bahn genau dann, wenn die gesättigte Rechnung etwas anderes liefert
        x64_vek_laden(rb, SPF_X64_XMM0, a);
        x64_vek_laden(rb, SPF_X64_XMM1, a);
        x64_vek(rb, op, SPF_X64_XMM0, b, -1);
        x64_vek(rb, gesättigt[minus][vorzeichenlos ? 1 : 0][stufe], SPF_X64_XMM1, b, -1);
        x64_vek_xx(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM1, SPF_X64_XMM0);
        x64_vek_falle_bits(rb, ia, SPF_X64_XMM1, x64_platz_xmm(SPF_X64_XMM1));
    }
    else if (!vorzeichenlos)
    {
        // Ohne Überlauf ist a + b genau dann kleiner als a, wenn b negativ ist, und a - b genau dann größer
        SPF_x64_vek_e größer = stufe == 2 ? SPF_X64_VEK_PCMPGTD : SPF_X64_VEK_PCMPGTQ;
        x64_vek_laden(rb, SPF_X64_XMM0, a);
        x64_vek(rb, op, SPF_X64_XMM0, b, -1);
        x64_vek_laden(rb, SPF_X64_XMM1, minus ? x64_platz_xmm(SPF_X64_XMM0) : a);
        x64_vek(rb, größer, SPF_X64_XMM1, minus ? a : x64_platz_xmm(SPF_X64_XMM0), -1);
        x64_vek(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM1, b, -1);
        x64_vek_falle_vorzeichen(rb, ia, SPF_X64_XMM1, stufe == 3, 1);
    }
    else if (stufe == 2)
    {
        // a + b läuft über, wenn die Summe kleiner als a ist; a - b, wenn b größer als a ist
        x64_vek_laden(rb, SPF_X64_XMM0, a);
        x64_vek(rb, op, SPF_X64_XMM0, b, -1);
        SPF_x64_platz_t unten = minus ? a : x64_platz_xmm(SPF_X64_XMM0);
        x64_vek_laden(rb, SPF_X64_XMM1, a);
        x64_vek(rb, SPF_X64_VEK_PMAXUD, SPF_X64_XMM1, minus ? b : unten, -1);
        x64_vek(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM1, unten, -1);
        x64_vek_falle_bits(rb, ia, SPF_X64_XMM1, x64_platz_xmm(SPF_X64_XMM1));
    }
    else if (minus)
    {
        // Mit gedrehtem obersten Bit vergleicht PCMPGTQ wie ohne Vorzeichen
        x64_vek_laden(rb, SPF_X64_XMM0, x64_vek_vorzeichen(3));
        x64_vek_laden(rb, SPF_X64_XMM1, a);
        x64_vek_xx(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM1, SPF_X64_XMM0);
        x64_vek(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM0, b, -1);
        x64_vek_xx(rb, SPF_X64_VEK_PCMPGTQ, SPF_X64_XMM0, SPF_X64_XMM1);
        x64_vek_falle_vorzeichen(rb, ia, SPF_X64_XMM0, true, 1);
        x64_vek_laden(rb, SPF_X64_XMM0, a);
        x64_vek(rb, op, SPF_X64_XMM0, b, -1);
    }
    else
    {
        // (a ^ oben) + b ist (a + b) ^ oben
        x64_vek_laden(rb, SPF_X64_XMM1, a);
        x64_vek(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM1, x64_vek_vorzeichen(3), -1);
        x64_vek_laden(rb, SPF_X64_XMM0, x64_platz_xmm(SPF_X64_XMM1));
        x64_vek(rb, op, SPF_X64_XMM0, b, -1);
        x64_vek_xx(rb, SPF_X64_VEK_PCMPGTQ, SPF_X64_XMM1, SPF_X64_XMM0);
        x64_vek_falle_vorzeichen(rb, ia, SPF_X64_XMM1, true, 1);
        x64_vek(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM0, x64_vek_vorzeichen(3), -1);
    }
    x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
}

// Prüft * auf Überlauf (nur 16 und 32 Bit); das Ergebnis selbst rechnet danach der gewöhnliche Befehl
static void
x64_bündel_mal_prüfen(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, SPF_x64_platz_t a, SPF_x64_platz_t b)
{
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(ia->typ);
    w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(bahn);
    if (x64_bahn_stufe(bahn) == 1)
    {
        // Die oberen 16 Bit müssen 0 sein, mit Vorzeichen lauter Kopien des obersten Bits der unteren
        x64_vek_laden(rb, SPF_X64_XMM1, a);
        x64_vek(rb, vorzeichenlos ? SPF_X64_VEK_PMULHUW : SPF_X64_VEK_PMULHW, SPF_X64_XMM1, b, -1);
        if (!vorzeichenlos)
        {
            x64_vek_laden(rb, SPF_X64_XMM0, a);
            x64_vek(rb, SPF_X64_VEK_PMULLW, SPF_X64_XMM0, b, -1);
            spf_x64_vek_rr(rb->mb->kod, SPF_X64_VEK_SCHIEBEN_W, 4, (g32)SPF_X64_XMM0, 15);
            x64_vek_xx(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM1, SPF_X64_XMM0);
        }
        x64_vek_falle_bits(rb, ia, SPF_X64_XMM1, x64_platz_xmm(SPF_X64_XMM1));
        return;
    }
    // Volle 64-Bit-Produkte, erst der geraden, dann der ungeraden Bahnen. Ohne Vorzeichen müssen die oberen 32 Bit
    // 0 sein; mit Vorzeichen, nachdem 2^31 addiert ist
    SPF_x64_platz_t oben = x64_vek_konstante(0xFFFFFFFF00000000ULL);
    for (g32 ungerade = 0; ungerade < 2; ++ungerade)
    {
        if (ungerade)
        {
            x64_vek(rb, SPF_X64_VEK_PSHUFD, SPF_X64_XMM0, a, 0xF5);
            x64_vek(rb, SPF_X64_VEK_PSHUFD, SPF_X64_XMM1, b, 0xF5);
        }
        else
        {
            x64_vek_laden(rb, SPF_X64_XMM0, a);
        }
        x64_vek(rb, vorzeichenlos ? SPF_X64_VEK_PMULUDQ : SPF_X64_VEK_PMULDQ, SPF_X64_XMM0,
            ungerade ? x64_platz_xmm(SPF_X64_XMM1) : b, -1);
        if (!vorzeichenlos)
        {
            x64_vek(rb, SPF_X64_VEK_PADDQ, SPF_X64_XMM0, x64_vek_konstante(0x80000000ULL), -1);
        }
        x64_vek_falle_bits(rb, ia, SPF_X64_XMM0, oben);
    }
}

static void
x64_bündel_punkt_rechnen(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, w32 prüfen)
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
    SPF_x64_platz_t a = x64_platz(rb, ia->op1, 0);
    SPF_x64_platz_t b = x64_platz(rb, ia->op2, 0);
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(ia->typ);
    w32 plus = ia->op == SPF_IR_OP_ADD || ia->op == SPF_IR_OP_ADD_UMBRUCH;
    w32 minus = ia->op == SPF_IR_OP_SUB || ia->op == SPF_IR_OP_SUB_UMBRUCH;
    g32 art = plus ? 0 : minus ? 1 : ia->op == SPF_IR_OP_DIV ? 3 : 2;
    if (spf_ir_typ_ist_dezimal(bahn))
    {
        w32 kurz = bahn == SPF_IR_TYP_D32;
        if (ia->op == SPF_IR_OP_DIV)
        {
            // Wie bei einzelnen Kommazahlen: Teilen durch 0 ist eine Falle, in jeder Bahn
            x64_vek_laden(rb, SPF_X64_XMM0, x64_vek_konstante(0));
            x64_vek(rb, kurz ? SPF_X64_VEK_CMPPS : SPF_X64_VEK_CMPPD, SPF_X64_XMM0, b, 0);
            x64_vek_falle_vorzeichen(rb, ia, SPF_X64_XMM0, !kurz, 2);
        }
        // Nicht vertauschen: Bei zwei NaN entscheidet der erste Operand
        x64_vek_einfach(rb, ia, dezimal[art][kurz ? 0 : 1], a, b, false, -1);
        return;
    }
    w32 geprüft = prüfen && (ia->op == SPF_IR_OP_ADD || ia->op == SPF_IR_OP_SUB || ia->op == SPF_IR_OP_MUL);
    if (geprüft && art < 2)
    {
        x64_bündel_strich_geprüft(rb, ia, a, b);
        return;
    }
    if (geprüft)
    {
        x64_bündel_mal_prüfen(rb, ia, a, b);
    }
    x64_vek_einfach(rb, ia, ganz[art][x64_bahn_stufe(bahn)], a, b, art != 1, -1);
}

static void
x64_bündel_vergleichen(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    static const SPF_x64_vek_e gleich[4] = {
        SPF_X64_VEK_PCMPEQB, SPF_X64_VEK_PCMPEQW, SPF_X64_VEK_PCMPEQD, SPF_X64_VEK_PCMPEQQ };
    static const SPF_x64_vek_e größer[4] = {
        SPF_X64_VEK_PCMPGTB, SPF_X64_VEK_PCMPGTW, SPF_X64_VEK_PCMPGTD, SPF_X64_VEK_PCMPGTQ };
    static const SPF_x64_vek_e größte[3] = { SPF_X64_VEK_PMAXUB, SPF_X64_VEK_PMAXUW, SPF_X64_VEK_PMAXUD };
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(x64_wert_typ(rb->routine, ia->op1));
    g32 stufe = x64_bahn_stufe(bahn);
    SPF_x64_platz_t a = x64_platz(rb, ia->op1, 0);
    SPF_x64_platz_t b = x64_platz(rb, ia->op2, 0);
    w32 nur_gleich = ia->op == SPF_IR_OP_GLEICH || ia->op == SPF_IR_OP_UNGLEICH;
    if (spf_ir_typ_ist_dezimal(bahn))
    {
        // CMPPS kennt nur »kleiner«; »größer« vergleicht mit vertauschten Operanden
        w32 tauschen = ia->op == SPF_IR_OP_GRÖSSER || ia->op == SPF_IR_OP_GRÖSSER_GLEICH;
        g32 imm = ia->op == SPF_IR_OP_GLEICH ? 0 : ia->op == SPF_IR_OP_UNGLEICH ? 4
            : ia->op == SPF_IR_OP_KLEINER || ia->op == SPF_IR_OP_GRÖSSER ? 1 : 2;
        x64_vek_einfach(rb, ia, stufe == 2 ? SPF_X64_VEK_CMPPS : SPF_X64_VEK_CMPPD,
            tauschen ? b : a, tauschen ? a : b, nur_gleich, imm);
        return;
    }
    if (ia->op == SPF_IR_OP_GLEICH)
    {
        x64_vek_einfach(rb, ia, gleich[stufe], a, b, true, -1);
        return;
    }

    // Alles andere ist »x > y« oder sein Gegenteil
    w32 x_ist_b = ia->op == SPF_IR_OP_KLEINER || ia->op == SPF_IR_OP_GRÖSSER_GLEICH;
    w32 gegenteil = ia->op != SPF_IR_OP_KLEINER && ia->op != SPF_IR_OP_GRÖSSER;
    SPF_x64_platz_t x = x_ist_b ? b : a;
    SPF_x64_platz_t y = x_ist_b ? a : b;
    w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(bahn);
    if (nur_gleich)
    {
        x64_vek_laden(rb, SPF_X64_XMM0, a);
        x64_vek(rb, gleich[stufe], SPF_X64_XMM0, b, -1);
    }
    else if (!vorzeichenlos)
    {
        if (!gegenteil)
        {
            x64_vek_einfach(rb, ia, größer[stufe], x, y, false, -1);
            return;
        }
        x64_vek_laden(rb, SPF_X64_XMM0, x);
        x64_vek(rb, größer[stufe], SPF_X64_XMM0, y, -1);
    }
    else if (stufe < 3)
    {
        // Ist y die größere von beiden, gilt x <= y
        x64_vek_laden(rb, SPF_X64_XMM0, x);
        x64_vek(rb, größte[stufe], SPF_X64_XMM0, y, -1);
        x64_vek(rb, gleich[stufe], SPF_X64_XMM0, y, -1);
        gegenteil = !gegenteil;
    }
    else
    {
        x64_vek_laden(rb, SPF_X64_XMM1, x64_vek_vorzeichen(3));
        x64_vek_laden(rb, SPF_X64_XMM0, x);
        x64_vek_xx(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM0, SPF_X64_XMM1);
        x64_vek(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM1, y, -1);
        x64_vek_xx(rb, SPF_X64_VEK_PCMPGTQ, SPF_X64_XMM0, SPF_X64_XMM1);
    }
    if (gegenteil)
    {
        x64_vek_xx(rb, SPF_X64_VEK_PCMPEQD, SPF_X64_XMM1, SPF_X64_XMM1);
        x64_vek_xx(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM0, SPF_X64_XMM1);
    }
    x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
}

// Alle Bahnen um dieselbe Weite; sie zählt modulo 64, ab der Breite der Bahn bleiben nur Nullen oder Vorzeichen
static void
x64_bündel_schieben(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    static const SPF_x64_vek_e um_zahl[4] = {
        SPF_X64_VEK_SCHIEBEN_W, SPF_X64_VEK_SCHIEBEN_W, SPF_X64_VEK_SCHIEBEN_D, SPF_X64_VEK_SCHIEBEN_Q };
    static const SPF_x64_vek_e um_wert[3][4] = {
        { SPF_X64_VEK_PSLLW, SPF_X64_VEK_PSLLW, SPF_X64_VEK_PSLLD, SPF_X64_VEK_PSLLQ },
        { SPF_X64_VEK_PSRLW, SPF_X64_VEK_PSRLW, SPF_X64_VEK_PSRLD, SPF_X64_VEK_PSRLQ },
        { SPF_X64_VEK_PSRAW, SPF_X64_VEK_PSRAW, SPF_X64_VEK_PSRAD, SPF_X64_VEK_PSRLQ } };
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(ia->typ);
    g32 stufe = x64_bahn_stufe(bahn);
    w32 links = ia->op == SPF_IR_OP_SCHIEBEN_LINKS;
    w32 mit_vorzeichen = !links && !spf_ir_typ_ist_vorzeichenlos(bahn);
    w32 nachbauen = mit_vorzeichen && stufe == 3; // PSRAQ gibt es erst mit AVX-512
    SPF_x64_platz_t a = x64_platz(rb, ia->op1, 0);
    SPF_x64_platz_t weite = x64_platz(rb, ia->op2, 0);
    if (weite.art == SPF_X64_PLATZ_KONST)
    {
        g32 n = (g32)(weite.zahl & 63);
        SPF_x64_xmm_e z = x64_vek_ziel(rb, ia);
        x64_vek_laden(rb, z, a);
        if (n > 0)
        {
            // Größere Weiten als die Bahn behandelt der Befehl wie gewünscht
            spf_x64_vek_rr(kod, um_zahl[stufe], links ? 6 : mit_vorzeichen && !nachbauen ? 4 : 2, (g32)z, n);
        }
        if (n > 0 && nachbauen)
        {
            // Das Vorzeichen steht jetzt bei Bit 63 - n; (x ^ m) - m füllt alles darüber auf
            SPF_x64_platz_t m = x64_vek_konstante(X64_VEK_VORZEICHEN_64 >> n);
            x64_vek(rb, SPF_X64_VEK_PXOR, z, m, -1);
            x64_vek(rb, SPF_X64_VEK_PSUBQ, z, m, -1);
        }
        x64_wert_speichern_xmm(rb, ia->ziel, z);
        return;
    }
    x64_wert_laden_gpr(rb, ia->op2, SPF_X64_R10);
    spf_x64_and_ri32(kod, SPF_X64_R10, 63);
    SPF_x64_vek_e op = um_wert[links ? 0 : mit_vorzeichen ? 2 : 1][stufe];
    if (nachbauen)
    {
        // Negative Zahlen vorher und nachher umdrehen, dann passen die nachrückenden Nullen
        SPF_x64_platz_t ablage = x64_platz_rahmen(x64_128_temp(rb, 0));
        spf_x64_mov_mr64(kod, SPF_X64_RBP, (g32)ablage.zahl, SPF_X64_R10);
        x64_vek_laden(rb, SPF_X64_XMM1, x64_vek_konstante(0));
        x64_vek(rb, SPF_X64_VEK_PCMPGTQ, SPF_X64_XMM1, a, -1);
        x64_vek_laden(rb, SPF_X64_XMM0, a);
        x64_vek_xx(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM0, SPF_X64_XMM1);
        x64_vek(rb, op, SPF_X64_XMM0, ablage, -1);
        x64_vek_xx(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM0, SPF_X64_XMM1);
        x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
        return;
    }
    spf_x64_movq_xr(kod, SPF_X64_XMM1, SPF_X64_R10);
    SPF_x64_xmm_e z = x64_vek_ziel(rb, ia);
    x64_vek_laden(rb, z, a);
    x64_vek_xx(rb, op, z, SPF_X64_XMM1);
    x64_wert_speichern_xmm(rb, ia->ziel, z);
}

static void
x64_bündel_wandeln(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_x64_platz_t a = x64_platz(rb, ia->op1, 0);
    if (ia->typ == SPF_IR_TYP_D32X4)
    {
        SPF_x64_xmm_e z = x64_vek_ziel(rb, ia);
        x64_vek(rb, SPF_X64_VEK_CVTDQ2PS, z, a, -1);
        x64_wert_speichern_xmm(rb, ia->ziel, z);
        return;
    }
    // CVTTPS2DQ liefert -2^31 für alles, was nicht passt. Einzelne Zahlen gehen über 64 Bit und behalten die unteren
    // 32; steht irgendwo -2^31, rechnet darum jede Bahn wie eine einzelne Zahl
    x64_vek(rb, SPF_X64_VEK_CVTTPS2DQ, SPF_X64_XMM0, a, -1);
    x64_vek_laden(rb, SPF_X64_XMM1, x64_vek_vorzeichen(2));
    x64_vek_xx(rb, SPF_X64_VEK_PCMPEQD, SPF_X64_XMM1, SPF_X64_XMM0);
    x64_vek_xx(rb, SPF_X64_VEK_PTEST, SPF_X64_XMM1, SPF_X64_XMM1);
    g32 fertig = spf_x64_kod_marke_neu(kod);
    spf_x64_jcc_marke(kod, SPF_X64_BED_E, fertig);
    for (g32 i = 0; i < 4; ++i)
    {
        x64_vek(rb, SPF_X64_VEK_PSHUFD, SPF_X64_XMM1, a, i);
        spf_x64_cvttss2si_rx(kod, SPF_X64_RAX, SPF_X64_XMM1);
        spf_x64_vek_rr(kod, SPF_X64_VEK_PINSRD, (g32)SPF_X64_XMM0, (g32)SPF_X64_RAX, i);
    }
    spf_x64_kod_marke_setzen(kod, fertig);
    x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
}

static void
x64_bündel_mathe(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    w32 kurz = ia->typ == SPF_IR_TYP_D32X4;
    SPF_x64_vek_e runden = kurz ? SPF_X64_VEK_ROUNDPS : SPF_X64_VEK_ROUNDPD;
    SPF_x64_platz_t a = x64_platz(rb, ia->op1, 0);
    SPF_x64_xmm_e z = x64_vek_ziel(rb, ia);
    switch (ia->ganz_wert)
    {
        case SPF_MATHE_WURZEL:
            x64_vek(rb, kurz ? SPF_X64_VEK_SQRTPS : SPF_X64_VEK_SQRTPD, z, a, -1);
            break;
        case SPF_MATHE_BODEN:
            x64_vek(rb, runden, z, a, 9);
            break;
        case SPF_MATHE_DECKE:
            x64_vek(rb, runden, z, a, 10);
            break;
        case SPF_MATHE_RUNDE:
            // Mit der größten Zahl unter 0,5 im Vorzeichen von a, dann zur Null hin: Halbe gehen von der Null weg, und
            // 0,49999997 rundet nicht versehentlich auf 1
            z = SPF_X64_XMM0;
            x64_vek_laden(rb, z, x64_vek_vorzeichen(kurz ? 2 : 3));
            x64_vek(rb, SPF_X64_VEK_PAND, z, a, -1);
            x64_vek(rb, SPF_X64_VEK_POR, z, x64_vek_konstante(kurz ? 0x3EFFFFFF3EFFFFFFULL : 0x3FDFFFFFFFFFFFFFULL), -1);
            x64_vek(rb, kurz ? SPF_X64_VEK_ADDPS : SPF_X64_VEK_ADDPD, z, a, -1);
            spf_x64_vek_rr(rb->mb->kod, runden, (g32)z, (g32)z, 11);
            break;
        default: // SPF_MATHE_ABS
            x64_vek_einfach(rb, ia, SPF_X64_VEK_PAND, a,
                x64_vek_konstante(kurz ? 0x7FFFFFFF7FFFFFFFULL : 0x7FFFFFFFFFFFFFFFULL), true, -1);
            return;
    }
    x64_wert_speichern_xmm(rb, ia->ziel, z);
}

// Dieselbe Zahl in jeder Bahn
static void
x64_bündel_alle(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(ia->typ);
    g32 stufe = x64_bahn_stufe(bahn);
    SPF_x64_platz_t zahl = x64_platz(rb, ia->op1, 0);
    if (zahl.art == SPF_X64_PLATZ_KONST || zahl.art == SPF_X64_PLATZ_DEZIMAL)
    {
        SPF_ir_bündel_t fest = { .teil = { 0, 0 } };
        for (g32 i = 0; i < spf_ir_typ_bahnen(ia->typ); ++i)
        {
            memcpy(fest.bytes + ((g64)i << stufe), &zahl.zahl, (size_t)1 << stufe);
        }
        x64_umzug(rb, x64_platz(rb, ia->ziel, 0), x64_vek_konstante(fest.teil[0]));
        return;
    }
    SPF_x64_xmm_e z = x64_vek_ziel(rb, ia);
    if (spf_ir_typ_ist_dezimal(bahn))
    {
        SPF_x64_xmm_e q = x64_quelle_xmm(rb, ia->op1, SPF_X64_XMM0);
        spf_x64_vek_rr(kod, SPF_X64_VEK_PSHUFD, (g32)z, (g32)q, stufe == 2 ? 0x00 : 0x44);
        x64_wert_speichern_xmm(rb, ia->ziel, z);
        return;
    }
    SPF_x64_reg_e q = x64_quelle_gpr(rb, ia->op1, SPF_X64_RAX);
    if (stufe == 3) spf_x64_movq_xr(kod, z, q);
    else            spf_x64_vek_rr(kod, SPF_X64_VEK_MOVD, (g32)z, (g32)q, -1);
    if (stufe == 0)
    {
        x64_vek_laden(rb, SPF_X64_XMM1, x64_vek_konstante(0));
        x64_vek_xx(rb, SPF_X64_VEK_PSHUFB, z, SPF_X64_XMM1);
    }
    else
    {
        if (stufe == 1)
        {
            spf_x64_vek_rr(kod, SPF_X64_VEK_PSHUFLW, (g32)z, (g32)z, 0x00);
        }
        spf_x64_vek_rr(kod, SPF_X64_VEK_PSHUFD, (g32)z, (g32)z, stufe == 3 ? 0x44 : 0x00);
    }
    x64_wert_speichern_xmm(rb, ia->ziel, z);
}

static void
x64_bündel_bahn_lesen(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    g32 stufe = x64_bahn_stufe(ia->typ);
    g32 i = (g32)ia->ganz_wert;
    SPF_x64_platz_t a = x64_platz(rb, ia->op1, 0);
    if (spf_ir_typ_ist_dezimal(ia->typ))
    {
        SPF_x64_xmm_e z = x64_ziel_xmm(rb, ia->ziel, SPF_X64_XMM0);
        if (i == 0) x64_vek_laden(rb, z, a);
        else        x64_vek(rb, SPF_X64_VEK_PSHUFD, z, a, stufe == 2 ? i : 0xEE);
        x64_wert_speichern_xmm(rb, ia->ziel, z);
        return;
    }
    SPF_x64_reg_e z = x64_ziel_gpr(rb, ia->ziel, SPF_X64_RAX);
    if (a.art != SPF_X64_PLATZ_XMM)
    {
        x64_vek_laden(rb, SPF_X64_XMM0, a);
        a = x64_platz_xmm(SPF_X64_XMM0);
    }
    switch (stufe)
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
    if (!spf_ir_typ_ist_vorzeichenlos(ia->typ))
    {
        x64_ganzzahl_zuschneiden(kod, ia->typ, z, z); // ohne Vorzeichen stehen die oberen Bits schon auf 0
    }
    x64_wert_speichern_gpr(rb, ia->ziel, z);
}

static void
x64_bündel_bahn_setzen(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(ia->typ);
    g32 i = (g32)ia->ganz_wert;
    SPF_x64_platz_t a = x64_platz(rb, ia->op1, 0);
    SPF_x64_xmm_e z = x64_vek_ziel(rb, ia);
    if (spf_ir_typ_ist_dezimal(bahn))
    {
        SPF_x64_xmm_e q = x64_quelle_xmm(rb, ia->op2, SPF_X64_XMM1);
        z = z == q ? SPF_X64_XMM0 : z;
        x64_vek_laden(rb, z, a);
        if (bahn == SPF_IR_TYP_D32) spf_x64_vek_rr(kod, SPF_X64_VEK_INSERTPS, (g32)z, (g32)q, i << 4);
        else x64_vek_xx(rb, i == 0 ? SPF_X64_VEK_MOVSD : SPF_X64_VEK_PUNPCKLQDQ, z, q);
        x64_wert_speichern_xmm(rb, ia->ziel, z);
        return;
    }
    static const SPF_x64_vek_e setzen[4] = {
        SPF_X64_VEK_PINSRB, SPF_X64_VEK_PINSRW, SPF_X64_VEK_PINSRD, SPF_X64_VEK_PINSRQ };
    SPF_x64_reg_e q = x64_quelle_gpr(rb, ia->op2, SPF_X64_RAX);
    x64_vek_laden(rb, z, a);
    spf_x64_vek_rr(kod, setzen[x64_bahn_stufe(bahn)], (g32)z, (g32)q, i);
    x64_wert_speichern_xmm(rb, ia->ziel, z);
}

// Eine Maske entsteht nur aus Vergleichen und ihren Verknüpfungen: Jedes Byte ist 0 oder 255, und PBLENDVB wählt
// dieselben Bits wie die Formel mit ∧ und ∨
static void
x64_bündel_wählen(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_platz_t wahr = x64_platz(rb, ia->op2, 0);
    SPF_x64_platz_t sonst = x64_platz(rb, bis_sf_wert(&rb->routine->aufruf_argumente, (n64)ia->arg_start), 0);
    SPF_x64_xmm_e z = x64_ziel_xmm(rb, ia->ziel, SPF_X64_XMM1);
    if (wahr.art == SPF_X64_PLATZ_XMM && wahr.reg == (g32)z)
    {
        z = SPF_X64_XMM1;
    }
    x64_vek_laden(rb, SPF_X64_XMM0, x64_platz(rb, ia->op1, 0));
    x64_vek_laden(rb, z, sonst);
    x64_vek(rb, SPF_X64_VEK_PBLENDVB, z, wahr, -1);
    x64_wert_speichern_xmm(rb, ia->ziel, z);
}

static void
x64_bündel_bits(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_kodierer_t* kod = rb->mb->kod;
    SPF_ir_typ_e typ = x64_wert_typ(rb->routine, ia->op1);
    g32 stufe = x64_bahn_stufe(spf_ir_typ_bahn(typ));
    SPF_x64_reg_e z = x64_ziel_gpr(rb, ia->ziel, SPF_X64_RAX);
    SPF_x64_xmm_e a = x64_quelle_xmm(rb, ia->op1, SPF_X64_XMM0);
    if (stufe == 1)
    {
        // Halb so breite Bahnen, die das Vorzeichen behalten; oben kommen Nullen dazu
        spf_x64_movaps_xx(kod, SPF_X64_XMM0, a);
        x64_vek(rb, SPF_X64_VEK_PACKSSWB, SPF_X64_XMM0, x64_vek_konstante(0), -1);
        a = SPF_X64_XMM0;
    }
    spf_x64_vek_rr(kod, stufe < 2 ? SPF_X64_VEK_PMOVMSKB : stufe == 2 ? SPF_X64_VEK_MOVMSKPS : SPF_X64_VEK_MOVMSKPD,
        (g32)z, (g32)a, -1);
    if (ia->ganz_wert == SPF_BÜNDEL_ANZAHL)
    {
        spf_x64_vek_rr(kod, SPF_X64_VEK_POPCNT, (g32)z, (g32)z, -1);
    }
    else if (ia->ganz_wert == SPF_BÜNDEL_ERSTE)
    {
        // Ein Bit hinter der letzten Bahn: Ist keine wahr, kommt ihre Zahl heraus
        spf_x64_alu_ri32(kod, false, SPF_X64_ALU_OR, z, 1 << spf_ir_typ_bahnen(typ));
        spf_x64_vek_rr(kod, SPF_X64_VEK_BSF, (g32)z, (g32)z, -1);
    }
    x64_wert_speichern_gpr(rb, ia->ziel, z);
}

// Eine feste neue Reihenfolge der Bytes; Stellen über 15 werden 0
static void
x64_bündel_ordnen(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_x64_platz_t a = x64_platz(rb, ia->op1, 0);
    SPF_x64_xmm_e z = x64_vek_ziel(rb, ia);
    SPF_ir_bündel_t muster = { .teil = { (n64)ia->ganz_wert, (n64)ia->ganz_hoch } };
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
        x64_vek(rb, SPF_X64_VEK_PSHUFD, z, a, wahl);
        x64_wert_speichern_xmm(rb, ia->ziel, z);
        return;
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
    x64_vek_laden(rb, z, a);
    if (nur_rechts || nur_links)
    {
        spf_x64_vek_rr(rb->mb->kod, SPF_X64_VEK_SCHIEBEN_Q, nur_rechts ? 3 : 7, (g32)z, nur_rechts ? rechts : links);
    }
    else
    {
        for (g32 i = 0; i < 16; ++i)
        {
            muster.bytes[i] = muster.bytes[i] > 15 ? 0x80 : muster.bytes[i];
        }
        SPF_x64_platz_t tafel = {
            .art = SPF_X64_PLATZ_BÜNDEL, .zahl = (g64)muster.teil[0], .hoch = (g64)muster.teil[1], .bündel = true };
        x64_vek(rb, SPF_X64_VEK_PSHUFB, z, tafel, -1);
    }
    x64_wert_speichern_xmm(rb, ia->ziel, z);
}

// Min und Max auf 64 Bit: Vergleichen und auswählen
static void
x64_bündel_grenze_64(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, SPF_x64_platz_t a, SPF_x64_platz_t b)
{
    w32 max = ia->ganz_wert == SPF_BÜNDEL_MAX;
    SPF_x64_platz_t groß = max ? a : b; // wo groß > klein gilt, ist a gesucht
    SPF_x64_platz_t klein = max ? b : a;
    x64_vek_laden(rb, SPF_X64_XMM0, groß);
    if (spf_ir_typ_ist_vorzeichenlos(spf_ir_typ_bahn(ia->typ)))
    {
        x64_vek_laden(rb, SPF_X64_XMM1, x64_vek_vorzeichen(3));
        x64_vek_xx(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM0, SPF_X64_XMM1);
        x64_vek(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM1, klein, -1);
        x64_vek_xx(rb, SPF_X64_VEK_PCMPGTQ, SPF_X64_XMM0, SPF_X64_XMM1);
    }
    else
    {
        x64_vek(rb, SPF_X64_VEK_PCMPGTQ, SPF_X64_XMM0, klein, -1);
    }
    x64_vek_laden(rb, SPF_X64_XMM1, b);
    x64_vek(rb, SPF_X64_VEK_BLENDVPD, SPF_X64_XMM1, a, -1);
    x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM1);
}

static SPF_x64_vek_e
x64_bündel_zweistellig(SPF_bündel_rechnung_e rechnung, SPF_ir_typ_e bahn)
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
    g32 stufe = x64_bahn_stufe(bahn);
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

static void
x64_bündel_erweitern(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, SPF_ir_typ_e von)
{
    static const SPF_x64_vek_e erweitern[2][3] = {
        { SPF_X64_VEK_PMOVSXBW, SPF_X64_VEK_PMOVSXWD, SPF_X64_VEK_PMOVSXDQ },
        { SPF_X64_VEK_PMOVZXBW, SPF_X64_VEK_PMOVZXWD, SPF_X64_VEK_PMOVZXDQ } };
    SPF_x64_platz_t a = x64_platz(rb, ia->op1, 0);
    SPF_x64_xmm_e z = x64_vek_ziel(rb, ia);
    if (ia->ganz_wert == SPF_BÜNDEL_ERWEITERN_OBEN)
    {
        x64_vek(rb, SPF_X64_VEK_PSHUFD, z, a, 0xEE);
        a = x64_platz_xmm(z);
    }
    x64_vek(rb, spf_ir_typ_ist_dezimal(von) ? SPF_X64_VEK_CVTPS2PD
        : erweitern[spf_ir_typ_ist_vorzeichenlos(von) ? 1 : 0][x64_bahn_stufe(von)], z, a, -1);
    x64_wert_speichern_xmm(rb, ia->ziel, z);
}

static void
x64_bündel_rechnung(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_bündel_rechnung_e rechnung = (SPF_bündel_rechnung_e)ia->ganz_wert;
    SPF_ir_typ_e von = spf_ir_typ_bahn(x64_wert_typ(rb->routine, ia->op1));
    g32 stufe = x64_bahn_stufe(von);
    w32 ganz = spf_ir_typ_ist_ganzzahl(von);
    SPF_x64_platz_t a = x64_platz(rb, ia->op1, 0);
    SPF_x64_platz_t b = x64_platz(rb, ia->op2, 0);
    switch (rechnung)
    {
        case SPF_BÜNDEL_UMDEUTEN:
            x64_umzug(rb, x64_platz(rb, ia->ziel, 0), a);
            break;

        case SPF_BÜNDEL_BETRAG:
        {
            if (stufe < 3)
            {
                static const SPF_x64_vek_e betrag[3] = { SPF_X64_VEK_PABSB, SPF_X64_VEK_PABSW, SPF_X64_VEK_PABSD };
                SPF_x64_xmm_e z = x64_vek_ziel(rb, ia);
                x64_vek(rb, betrag[stufe], z, a, -1);
                x64_wert_speichern_xmm(rb, ia->ziel, z);
                break;
            }
            // (x ^ m) - m mit m = -1 für negative Zahlen
            x64_vek_laden(rb, SPF_X64_XMM1, x64_vek_konstante(0));
            x64_vek(rb, SPF_X64_VEK_PCMPGTQ, SPF_X64_XMM1, a, -1);
            x64_vek_laden(rb, SPF_X64_XMM0, a);
            x64_vek_xx(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM0, SPF_X64_XMM1);
            x64_vek_xx(rb, SPF_X64_VEK_PSUBQ, SPF_X64_XMM0, SPF_X64_XMM1);
            x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
        } break;

        case SPF_BÜNDEL_ERWEITERN_UNTEN:
        case SPF_BÜNDEL_ERWEITERN_OBEN:
            x64_bündel_erweitern(rb, ia, von);
            break;

        case SPF_BÜNDEL_TAFEL:
            // PSHUFB liefert nur bei gesetztem obersten Bit eine 0; ab 16 setzt es die gesättigte Summe
            x64_vek_laden(rb, SPF_X64_XMM1, b);
            x64_vek(rb, SPF_X64_VEK_PADDUSB, SPF_X64_XMM1, x64_vek_konstante(0x7070707070707070ULL), -1);
            x64_vek_laden(rb, SPF_X64_XMM0, a);
            x64_vek_xx(rb, SPF_X64_VEK_PSHUFB, SPF_X64_XMM0, SPF_X64_XMM1);
            x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
            break;

        case SPF_BÜNDEL_VERENGEN:
        {
            if (!ganz)
            {
                x64_vek(rb, SPF_X64_VEK_CVTPD2PS, SPF_X64_XMM0, a, -1);
                x64_vek(rb, SPF_X64_VEK_CVTPD2PS, SPF_X64_XMM1, b, -1);
                x64_vek_xx(rb, SPF_X64_VEK_PUNPCKLQDQ, SPF_X64_XMM0, SPF_X64_XMM1);
                x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
                break;
            }
            // Die Quellen lesen diese Befehle immer mit Vorzeichen; dafür sorgt der Senker
            w32 ohne = spf_ir_typ_ist_vorzeichenlos(spf_ir_typ_bahn(ia->typ));
            x64_vek_einfach(rb, ia, stufe == 1 ? (ohne ? SPF_X64_VEK_PACKUSWB : SPF_X64_VEK_PACKSSWB)
                : ohne ? SPF_X64_VEK_PACKUSDW : SPF_X64_VEK_PACKSSDW, a, b, false, -1);
        } break;

        case SPF_BÜNDEL_MITTEL:
            if (!spf_ir_typ_ist_vorzeichenlos(von))
            {
                // Um die Hälfte des Zahlenbereichs verschoben, und danach zurück
                SPF_x64_platz_t oben = x64_vek_vorzeichen(stufe);
                x64_vek_laden(rb, SPF_X64_XMM0, a);
                x64_vek(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM0, oben, -1);
                x64_vek_laden(rb, SPF_X64_XMM1, b);
                x64_vek(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM1, oben, -1);
                x64_vek_xx(rb, x64_bündel_zweistellig(rechnung, von), SPF_X64_XMM0, SPF_X64_XMM1);
                x64_vek(rb, SPF_X64_VEK_PXOR, SPF_X64_XMM0, oben, -1);
                x64_wert_speichern_xmm(rb, ia->ziel, SPF_X64_XMM0);
                break;
            }
            x64_vek_einfach(rb, ia, x64_bündel_zweistellig(rechnung, von), a, b, true, -1);
            break;

        case SPF_BÜNDEL_MIN:
        case SPF_BÜNDEL_MAX:
            if (ganz && stufe == 3)
            {
                x64_bündel_grenze_64(rb, ia, a, b);
                break;
            }
            x64_vek_einfach(rb, ia, x64_bündel_zweistellig(rechnung, von), a, b, ganz, -1);
            break;

        default:
            x64_vek_einfach(rb, ia, x64_bündel_zweistellig(rechnung, von), a, b,
                rechnung == SPF_BÜNDEL_ADDIERE_GESÄTTIGT || rechnung == SPF_BÜNDEL_MAL_HOCH ||
                rechnung == SPF_BÜNDEL_MAL_PAARE, -1);
            break;
    }
}

static void
x64_bündel_umkehren(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia)
{
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(ia->typ);
    SPF_x64_platz_t a = x64_platz(rb, ia->op1, 0);
    if (ia->op == SPF_IR_OP_BIT_NICHT)
    {
        x64_vek_einfach(rb, ia, SPF_X64_VEK_PXOR, x64_vek_konstante(~(n64)0), a, true, -1);
        return;
    }
    if (spf_ir_typ_ist_dezimal(bahn))
    {
        x64_vek_einfach(rb, ia, SPF_X64_VEK_PXOR, a, x64_vek_vorzeichen(x64_bahn_stufe(bahn)), true, -1);
        return;
    }
    static const SPF_x64_vek_e minus[4] = {
        SPF_X64_VEK_PSUBB, SPF_X64_VEK_PSUBW, SPF_X64_VEK_PSUBD, SPF_X64_VEK_PSUBQ };
    x64_vek_einfach(rb, ia, minus[x64_bahn_stufe(bahn)], x64_vek_konstante(0), a, false, -1);
}

// Sichert ein Bündel aus XMM-Register `reg` oder (-1) vom Stapel des Aufrufers in den Rahmen
static void
x64_bündel_parameter_sichern(SPF_x64_kodierer_t* kod, g32 ziel_disp, g32 reg, g32* quell_disp)
{
    if (reg >= 0)
    {
        spf_x64_movups_mx(kod, SPF_X64_RBP, ziel_disp, (SPF_x64_xmm_e)reg);
        return;
    }
    for (g32 t = 0; t < 2; ++t, *quell_disp += 8)
    {
        spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, *quell_disp);
        spf_x64_mov_mr64(kod, SPF_X64_RBP, ziel_disp + t * 8, SPF_X64_RAX);
    }
}

// Liefert false, wenn die Anweisung nicht mit Bündeln rechnet. Laden, Speichern, Kopien und Aufrufe behandelt x64.c
static w32
x64_bündel_anweisung(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, w32 überlauf_prüfung)
{
    if (ia->op == SPF_IR_OP_BÜNDEL_BAHN_LESEN)
    {
        x64_bündel_bahn_lesen(rb, ia);
        return true;
    }
    if (ia->op == SPF_IR_OP_BÜNDEL_BITS)
    {
        x64_bündel_bits(rb, ia);
        return true;
    }
    if (!spf_ir_typ_ist_bündel(ia->typ))
    {
        return false;
    }
    SPF_x64_platz_t a = x64_platz(rb, ia->op1, 0);
    SPF_x64_platz_t b = x64_platz(rb, ia->op2, 0);
    switch (ia->op)
    {
        case SPF_IR_OP_KONST_BÜNDEL:
        {
            SPF_x64_platz_t fest = {
                .art = SPF_X64_PLATZ_BÜNDEL, .zahl = ia->ganz_wert, .hoch = ia->ganz_hoch, .bündel = true };
            x64_umzug(rb, x64_platz(rb, ia->ziel, 0), fest);
            return true;
        }
        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_DIV:
        case SPF_IR_OP_ADD_UMBRUCH:
        case SPF_IR_OP_SUB_UMBRUCH:
        case SPF_IR_OP_MUL_UMBRUCH:
            x64_bündel_punkt_rechnen(rb, ia, überlauf_prüfung);
            return true;
        case SPF_IR_OP_NEG:
        case SPF_IR_OP_BIT_NICHT:
            x64_bündel_umkehren(rb, ia);
            return true;
        case SPF_IR_OP_GLEICH:
        case SPF_IR_OP_UNGLEICH:
        case SPF_IR_OP_KLEINER:
        case SPF_IR_OP_KLEINER_GLEICH:
        case SPF_IR_OP_GRÖSSER:
        case SPF_IR_OP_GRÖSSER_GLEICH:
            x64_bündel_vergleichen(rb, ia);
            return true;
        case SPF_IR_OP_BIT_UND:
            x64_vek_einfach(rb, ia, SPF_X64_VEK_PAND, a, b, true, -1);
            return true;
        case SPF_IR_OP_BIT_ODER:
            x64_vek_einfach(rb, ia, SPF_X64_VEK_POR, a, b, true, -1);
            return true;
        case SPF_IR_OP_BIT_XOR:
            x64_vek_einfach(rb, ia, SPF_X64_VEK_PXOR, a, b, true, -1);
            return true;
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
            x64_bündel_schieben(rb, ia);
            return true;
        case SPF_IR_OP_WANDELN:
            x64_bündel_wandeln(rb, ia);
            return true;
        case SPF_IR_OP_MATHE:
            x64_bündel_mathe(rb, ia);
            return true;
        case SPF_IR_OP_BÜNDEL_ALLE:
            x64_bündel_alle(rb, ia);
            return true;
        case SPF_IR_OP_BÜNDEL_BAHN_SETZEN:
            x64_bündel_bahn_setzen(rb, ia);
            return true;
        case SPF_IR_OP_BÜNDEL_WÄHLEN:
            x64_bündel_wählen(rb, ia);
            return true;
        case SPF_IR_OP_BÜNDEL_ORDNEN:
            x64_bündel_ordnen(rb, ia);
            return true;
        case SPF_IR_OP_BÜNDEL_RECHNEN:
            x64_bündel_rechnung(rb, ia);
            return true;
        default:
            return false;
    }
}
