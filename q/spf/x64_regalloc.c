#include "spf/x64_regalloc.h"

#include <stdlib.h>
#include <string.h>

typedef struct SPF_x64_intervall_t SPF_x64_intervall_t;
struct SPF_x64_intervall_t
{
    g32 wert_id;
    g32 start;
    g32 ende;
    w32 ist_dezimal;
    w32 überlebt_aufruf;
    g32 reg;
    w32 breit;    // 128-Bit-Zahl: braucht ein Registerpaar bzw. zwei Slots
    w32 bündel;   // ganzes XMM-Register bzw. zwei Slots auf einer durch 16 teilbaren Adresse
    w32 bündel_32; // ganzes YMM-Register bzw. vier solche Slots; kein Aufruf erhält die obere Hälfte
    g32 reg_hoch;
    g32 spill_slot;
    g32 berechnet;      // Punkt der Anweisung oder des Blockanfangs, der ihn liefert
    w32 darf_erben;     // darf das Register eines Werts übernehmen, der im selben Befehl zuletzt gelesen wird
    g32 wunsch_reg;     // Register der ABI, das eine Kopie spart, sonst -1
    g32 partner[4];     // Werte, deren Register eine Kopie spart (Kopien-Verschmelzung), sonst -1
    g32 vertreter;      // der Blockparameter, in dessen Lücke er liegt und dessen Ort er teilt, sonst er selbst
    g32 nächster_gast;  // Liste der Werte, die sich einen Vertreter teilen, sonst -1
    d32 gewicht;        // geschätzte Zugriffe je Aufruf der Routine; so viel kostet es, ihn auszulagern
    n32 verboten;       // Maske der Register, die ein Befehl während seiner Lebenszeit überschreibt
};

// RCX und RDX tragen kurze Werte und Argumente, sind aber für manche Befehle fest vorgeschrieben
#define X64_BIT_RCX (1U << SPF_X64_RCX)
#define X64_BIT_RDX (1U << SPF_X64_RDX)

w32
spf_x64_typ_in_xmm(SPF_ir_typ_e typ)
{
    return spf_ir_typ_ist_dezimal(typ) || spf_ir_typ_ist_bündel(typ);
}

// 128-Bit-Operationen, die über die Laufzeit gehen
static w32
x64_128_ruft_auf(const SPF_ir_anweisung_t* ia)
{
    switch (ia->op)
    {
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_MUL_UMBRUCH:
        case SPF_IR_OP_DIV:
        case SPF_IR_OP_MOD:
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
            return spf_ir_typ_ist_128(ia->typ);

        case SPF_IR_OP_WANDELN:
        {
            SPF_ir_typ_e von = (SPF_ir_typ_e)ia->ganz_wert;
            return (spf_ir_typ_ist_128(ia->typ) && spf_ir_typ_ist_dezimal(von)) ||
                   (spf_ir_typ_ist_128(von) && spf_ir_typ_ist_dezimal(ia->typ));
        }

        default:
            return false;
    }
}

static w32
x64_anweisung_ruft_auf(const SPF_x64_auswahl_t* aw, const SPF_ir_anweisung_t* ia)
{
    if (x64_128_ruft_auf(ia))
    {
        return true;
    }

    switch (ia->op)
    {
        case SPF_IR_OP_AUFRUF:
        case SPF_IR_OP_AUFRUF_INDIREKT:
        case SPF_IR_OP_SPEICHER_KOPIEREN:
        case SPF_IR_OP_SPEICHER_SETZEN:
        case SPF_IR_OP_SPEICHER_VERGLEICHEN:
        case SPF_IR_OP_FADEN_STARTEN:
        case SPF_IR_OP_FADEN_WARTEN:
        case SPF_IR_OP_FADEN_LOSLÖSEN:
        case SPF_IR_OP_FASER_STARTEN:
        case SPF_IR_OP_FASER_NACHGEBEN:
        case SPF_IR_OP_ADRESSE_WARTEN:
        case SPF_IR_OP_ADRESSE_WECKEN:
        case SPF_IR_OP_FASER_DIENST:
        case SPF_IR_OP_LECK_MELDEN:
        case SPF_IR_OP_PROTOKOLL_ZEILE:
        case SPF_IR_OP_STAPELVERLAUF:
        case SPF_IR_OP_WERKBANK:
        case SPF_IR_OP_AUSGABE:
        case SPF_IR_OP_UMGEBUNG_MERKEN:
        case SPF_IR_OP_TEXT_VERGLEICHEN:
        case SPF_IR_OP_PANIK:
        case SPF_IR_OP_PROZESSOR_KANN:
            return true;

        case SPF_IR_OP_ALLOKA:
            return ia->ziel < 0 || ia->ziel >= aw->wert_anzahl || aw->alloka_versatz[ia->ziel] < 0;
        case SPF_IR_OP_KOPIEREN:
            return ia->ganz_wert > SPF_X64_KOPIEREN_DIREKT && !spf_x64_auswahl_kopie_entfällt(aw, ia);
        case SPF_IR_OP_NULLEN:
            return ia->ganz_wert > SPF_X64_NULLEN_DIREKT;
        case SPF_IR_OP_MATHE:
            return ia->ganz_wert != SPF_MATHE_WURZEL && !spf_ir_typ_ist_bündel(ia->typ);
        case SPF_IR_OP_ERGEBNIS:
            return ia->ganz_wert != 0; // das erste liegt im Rahmen
        case SPF_IR_OP_RÜCKGABE:
            return ia->arg_anzahl > 0;

        default:
            return false;
    }
}

static w32
x64_wert_ist_128(const SPF_x64_auswahl_t* aw, g32 wert)
{
    return wert >= 0 && (n64)wert < bis_sf_anzahl(&aw->routine->wert_typen) &&
           spf_ir_typ_ist_128(bis_sf_wert(&aw->routine->wert_typen, (n64)wert));
}

// Welche von RCX und RDX der Code der Anweisung (x64.c) als Hilfsregister überschreibt. Werte, die dabei leben,
// auch seine Operanden und sein Ergebnis, dürfen dort nicht stehen. Aufrufe gehören nicht dazu: Sie lesen ihre
// Operanden vorher, und was sie überlebt, steht ohnehin in keinem flüchtigen Register. Alle übrigen Befehle
// kommen mit RAX, R10 und R11 aus, die nie vergeben werden
static n32
x64_überschreibt(const SPF_x64_auswahl_t* aw, const SPF_ir_anweisung_t* ia)
{
    n32 beide = X64_BIT_RCX | X64_BIT_RDX;
    if (ia->op == SPF_IR_OP_AUFRUF || ia->op == SPF_IR_OP_AUFRUF_INDIREKT || spf_ir_op_ist_terminator(ia->op))
    {
        return 0;
    }
    if (spf_ir_typ_ist_128(ia->typ) || x64_wert_ist_128(aw, ia->op1) || x64_wert_ist_128(aw, ia->op2) ||
        x64_wert_ist_128(aw, ia->ziel))
    {
        return beide;
    }
    if (spf_ir_typ_ist_bündel(ia->typ))
    {
        return 0;
    }
    switch (ia->op)
    {
        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_MUL:
            // Prüfung auf Überlauf in der Breite des Typs
            return spf_ir_typ_ist_ganzzahl(ia->typ) && (spf_ir_typ_byte_größe(ia->typ) < 4 ||
                (ia->op == SPF_IR_OP_MUL && spf_ir_typ_ist_vorzeichenlos(ia->typ))) ? beide : 0;
        case SPF_IR_OP_DIV:
        case SPF_IR_OP_MOD:
            return spf_ir_typ_ist_dezimal(ia->typ) ? 0 : X64_BIT_RDX;
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
        {
            g64 weite = 0;
            return spf_x64_auswahl_konstante(aw, ia->op2, &weite) ? 0 : X64_BIT_RCX;
        }
        case SPF_IR_OP_KOPIEREN:
        {
            // Hinter den 16-Byte-Stücken bleiben höchstens 15 Bytes, je gesetztes Bit ein Stück: R10, RCX, RDX, RAX
            g32 stücke = 0;
            for (g64 rest = ia->ganz_wert & 15; rest > 0; rest >>= 1)
            {
                stücke += (g32)(rest & 1);
            }
            return ia->ganz_wert > SPF_X64_KOPIEREN_DIREKT || stücke < 2 ? 0 : stücke == 2 ? X64_BIT_RCX : beide;
        }
        default:
            return 0;
    }
}

// Ob die Anweisung Operanden erst nach ihrem Aufruf liest; sonst reicht es, wenn sie bis dahin leben
static w32
x64_liest_nach_aufruf(const SPF_x64_auswahl_t* aw, const SPF_ir_anweisung_t* ia)
{
    if (ia->op == SPF_IR_OP_AUFRUF)
    {
        // Eine Schablone aus C kommt in Registern an und geht dann in den Puffer, das letzte Argument
        const SPF_ir_routine_t* r = bis_sf_element(&aw->modul->routinen, (n64)ia->ganz_wert);
        return r->ist_fremd && r->fremd_rückgabe_anzahl > 0;
    }
    return ia->op == SPF_IR_OP_RÜCKGABE; // die Werte gehen einzeln an die Laufzeit
}

static inline void
x64_bit_setzen(n64* satz, g32 bit)
{
    satz[(n32)bit >> 6] |= (1ULL << ((n32)bit & 63));
}

static inline w32
x64_bit_testen(const n64* satz, g32 bit)
{
    return (satz[(n32)bit >> 6] & (1ULL << ((n32)bit & 63))) != 0;
}

static void
x64_intervall_erweitern(SPF_x64_intervall_t* iv, g32 punkt)
{
    if (iv->start < 0 || punkt < iv->start)
    {
        iv->start = punkt;
    }
    if (punkt > iv->ende)
    {
        iv->ende = punkt;
    }
}

typedef struct X64_nutzung_kontext_t
{
    SPF_x64_intervall_t* intervalle;
    n64* b_use;
    const n64* b_def;
    g32 punkt;
    d32 häufigkeit;
} X64_nutzung_kontext_t;

static void
x64_benutzung_markieren(void* kontext, g32 wert_id)
{
    X64_nutzung_kontext_t* k = (X64_nutzung_kontext_t*)kontext;
    if (!x64_bit_testen(k->b_def, wert_id))
    {
        x64_bit_setzen(k->b_use, wert_id);
    }
    x64_intervall_erweitern(&k->intervalle[wert_id], k->punkt);
    k->intervalle[wert_id].gewicht += k->häufigkeit;
}

static void
x64_partner_eintragen(SPF_x64_intervall_t* iv, g32 partner)
{
    for (g32 i = 0; i < 4; ++i)
    {
        if (iv->partner[i] < 0 || iv->partner[i] == partner)
        {
            iv->partner[i] = partner;
            return;
        }
    }
}

// Liegen `a` und `b` im selben Register, entfällt die Kopie zwischen ihnen
static void
x64_verschmelzen_wünschen(const SPF_x64_auswahl_t* aw, SPF_x64_intervall_t* intervalle, g32 a, g32 b)
{
    if (a < 0 || b < 0 || a >= aw->wert_anzahl || b >= aw->wert_anzahl)
    {
        return;
    }
    a = aw->wurzel[a];
    b = aw->wurzel[b];
    if (a != b && aw->art[a] == SPF_X64_WERT_EIGEN && aw->art[b] == SPF_X64_WERT_EIGEN &&
        intervalle[a].ist_dezimal == intervalle[b].ist_dezimal && !intervalle[a].breit && !intervalle[b].breit)
    {
        x64_partner_eintragen(&intervalle[a], b);
        x64_partner_eintragen(&intervalle[b], a);
    }
}

static void
x64_block_argumente_wünschen(
    const SPF_x64_auswahl_t* aw, SPF_x64_intervall_t* intervalle, g32 block, g32 arg_start, g32 arg_anzahl)
{
    if (block < 0 || (n64)block >= bis_sf_anzahl(&aw->routine->blöcke))
    {
        return;
    }
    SPF_ir_block_t* b = bis_sf_element(&aw->routine->blöcke, (n64)block);
    for (g32 k = 0; k < arg_anzahl && (n64)k < bis_sf_anzahl(&b->parameter); ++k)
    {
        x64_verschmelzen_wünschen(aw, intervalle, bis_sf_wert(&b->parameter, (n64)k),
            bis_sf_wert(&aw->routine->aufruf_argumente, (n64)(arg_start + k)));
    }
}

// Zweiadressbefehle rechnen im Register des ersten Operanden
static w32
x64_rechnet_im_ersten(SPF_ir_op_e op)
{
    switch (op)
    {
        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_DIV:
        case SPF_IR_OP_MOD:
        case SPF_IR_OP_NEG:
        case SPF_IR_OP_ADD_UMBRUCH:
        case SPF_IR_OP_SUB_UMBRUCH:
        case SPF_IR_OP_MUL_UMBRUCH:
        case SPF_IR_OP_BIT_NICHT:
        case SPF_IR_OP_BIT_UND:
        case SPF_IR_OP_BIT_ODER:
        case SPF_IR_OP_BIT_XOR:
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
        case SPF_IR_OP_WANDELN:
        case SPF_IR_OP_KOPIE:
        case SPF_IR_OP_ADRESSE_VERSATZ:
        case SPF_IR_OP_ADRESSE_INDEX:
        case SPF_IR_OP_BÜNDEL_BAHN_SETZEN:
        case SPF_IR_OP_BÜNDEL_ORDNEN:
        case SPF_IR_OP_BÜNDEL_RECHNEN:
        case SPF_IR_OP_BÜNDEL_FÜGEN:
        case SPF_IR_OP_BÜNDEL_HÄLFTE:
            return true;
        default:
            return false;
    }
}

SPF_x64_reg_e
spf_x64_abi_int_arg_reg(SPF_x64_ziel_e ziel, g32 idx)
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

static int
x64_intervall_vergleich_start(const void* a, const void* b)
{
    const SPF_x64_intervall_t* ia = *(const SPF_x64_intervall_t* const*)a;
    const SPF_x64_intervall_t* ib = *(const SPF_x64_intervall_t* const*)b;
    if (ia->start != ib->start)
    {
        return ia->start < ib->start ? -1 : 1;
    }
    if (ia->ende != ib->ende)
    {
        return ia->ende < ib->ende ? -1 : 1;
    }
    return ia->wert_id < ib->wert_id ? -1 : 1;
}

static w32
x64_ist_callee_saved_gpr(SPF_x64_ziel_e ziel, g32 reg)
{
    if (reg == SPF_X64_RBX || reg == SPF_X64_R12 || reg == SPF_X64_R13 ||
        reg == SPF_X64_R14 || reg == SPF_X64_R15)
    {
        return true;
    }
    if (ziel == SPF_X64_ZIEL_WIN64 && (reg == SPF_X64_RSI || reg == SPF_X64_RDI))
    {
        return true;
    }
    return false;
}

static w32
x64_ist_callee_saved_xmm(SPF_x64_ziel_e ziel, g32 xmm)
{
    return ziel == SPF_X64_ZIEL_WIN64 && xmm >= SPF_X64_XMM6 && xmm <= SPF_X64_XMM15;
}

// Zwei Slots bei 128 Bit, vier bei 256: der höchste Index ist die niedrigste Adresse (untere Hälfte)
static void
x64_auslagern(SPF_x64_intervall_t* iv, g32* spill_zähler)
{
    iv->reg = -1;
    iv->reg_hoch = -1;
    if (iv->bündel && *spill_zähler % 2 != 0)
    {
        *spill_zähler += 1; // der Bereich beginnt ausgerichtet (x64_routine_übersetzen), jedes Paar soll es auch
    }
    g32 slots = iv->bündel_32 ? 4 : iv->breit || iv->bündel ? 2 : 1;
    iv->spill_slot = *spill_zähler + slots - 1;
    *spill_zähler += slots;
}

static void
x64_aktiv_einfügen(SPF_x64_intervall_t** aktiv, g32* aktiv_anz, SPF_x64_intervall_t* iv)
{
    g32 pos = *aktiv_anz;
    while (pos > 0 && aktiv[pos - 1]->ende > iv->ende)
    {
        aktiv[pos] = aktiv[pos - 1];
        pos -= 1;
    }
    aktiv[pos] = iv;
    *aktiv_anz += 1;
}

typedef struct X64_abi_zähler_t
{
    SPF_x64_ziel_e ziel;
    g32 stelle;
    g32 ganz;
    g32 gleit;
} X64_abi_zähler_t;

// Register des nächsten Arguments nach der ABI, -1 auf dem Stapel und bei 128 Bit
static g32
x64_abi_nächstes(X64_abi_zähler_t* z, SPF_ir_typ_e typ)
{
    g32 teile = spf_ir_typ_ist_128(typ) ? 2 : 1;
    w32 gleit = spf_x64_typ_in_xmm(typ);
    w32 win = z->ziel == SPF_X64_ZIEL_WIN64;
    g32 nr = win ? z->stelle : gleit ? z->gleit : z->ganz;
    z->stelle += teile;
    z->gleit += gleit ? 1 : 0;
    z->ganz += gleit ? 0 : teile;
    if (teile == 2)
    {
        return -1;
    }
    return !gleit ? (g32)spf_x64_abi_int_arg_reg(z->ziel, nr) : nr < (win ? 4 : 8) ? nr : -1;
}

typedef struct X64_leben_t
{
    g32 wörter; // je Block und Menge
    const n64* def;
    const n64* in;
    const n64* out;
} X64_leben_t;

typedef struct X64_suche_t
{
    g32 gesucht;
    w32 gefunden;
} X64_suche_t;

static void
x64_benutzung_suchen(void* kontext, g32 wert_id)
{
    X64_suche_t* s = (X64_suche_t*)kontext;
    s->gefunden |= wert_id == s->gesucht;
}

// Ob der Blockparameter `param` noch gebraucht wird, solange `wert` lebt
static w32
x64_stören_sich(
    const SPF_x64_auswahl_t* aw, SPF_ir_routine_t* routine, const X64_leben_t* leben, g32 param, g32 wert)
{
    for (n64 bi = 0; bi < bis_sf_anzahl(&routine->blöcke); ++bi)
    {
        const n64* in = leben->in + bi * (n64)leben->wörter;
        const n64* out = leben->out + bi * (n64)leben->wörter;
        const n64* def = leben->def + bi * (n64)leben->wörter;
        if (x64_bit_testen(in, wert) && (x64_bit_testen(in, param) || x64_bit_testen(def, param)))
        {
            return true;
        }
        if (!x64_bit_testen(def, wert))
        {
            continue;
        }
        if (x64_bit_testen(out, param))
        {
            return true;
        }
        // Im Block der Berechnung darf ihn kein späterer Befehl mehr lesen, auch nicht der Sprung
        SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, bi);
        X64_suche_t suche = { .gesucht = param };
        for (n64 ai = bis_sf_anzahl(&b->anweisungen); ai-- > 0 && !suche.gefunden;)
        {
            const SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
            if (ia->ziel == wert)
            {
                break;
            }
            if (spf_x64_auswahl_entfällt(aw, ia))
            {
                continue;
            }
            spf_x64_auswahl_nutzung(aw, ia->op1, x64_benutzung_suchen, &suche);
            spf_x64_auswahl_nutzung(aw, ia->op2, x64_benutzung_suchen, &suche);
            for (g32 k = 0; k < ia->arg_anzahl; ++k)
            {
                spf_x64_auswahl_nutzung(
                    aw, bis_sf_wert(&routine->aufruf_argumente, (n64)(ia->arg_start + k)), x64_benutzung_suchen, &suche);
            }
            for (g32 k = 0; ia->op == SPF_IR_OP_VERZWEIGUNG && k < ia->sonst_arg_anzahl; ++k)
            {
                spf_x64_auswahl_nutzung(aw, bis_sf_wert(&routine->aufruf_argumente, (n64)(ia->sonst_arg_start + k)),
                    x64_benutzung_suchen, &suche);
            }
        }
        if (suche.gefunden)
        {
            return true;
        }
    }
    return false;
}

static void
x64_argumente_verschmelzen(
    const SPF_x64_auswahl_t* aw, SPF_ir_routine_t* routine, SPF_x64_intervall_t* intervalle,
    const X64_leben_t* leben, g32 ziel_block, g32 arg_start, g32 arg_anzahl)
{
    SPF_ir_block_t* kopf = bis_sf_element(&routine->blöcke, (n64)ziel_block);
    for (g32 k = 0; k < arg_anzahl; ++k)
    {
        g32 param = bis_sf_wert(&kopf->parameter, (n64)k);
        g32 wert = aw->wurzel[bis_sf_wert(&routine->aufruf_argumente, (n64)(arg_start + k))];
        SPF_x64_intervall_t* p = &intervalle[param];
        SPF_x64_intervall_t* w = &intervalle[wert];
        // Ohne Überschneidung genügt der Wunsch nach demselben Register
        if (aw->herkunft[wert] == NULL || w->vertreter != wert || w->breit || w->ist_dezimal != p->ist_dezimal ||
            w->bündel != p->bündel || w->bündel_32 != p->bündel_32 ||
            w->berechnet != w->start || w->start <= p->start || w->start >= p->ende)
        {
            continue;
        }
        w32 frei = true;
        for (g32 g = p->nächster_gast; g >= 0 && frei; g = intervalle[g].nächster_gast)
        {
            frei = intervalle[g].ende < w->start || intervalle[g].start > w->ende;
        }
        if (!frei || x64_stören_sich(aw, routine, leben, param, wert))
        {
            continue;
        }
        w->vertreter = param;
        w->nächster_gast = p->nächster_gast;
        p->nächster_gast = wert;
        p->gewicht += w->gewicht;
        x64_intervall_erweitern(p, w->ende);
    }
}

// Ein Schleifenwert, der auch hinter der Schleife gebraucht wird, hat im Rumpf eine Lücke zwischen seinem
// letzten Lesen und dem Sprung zurück. Dort liegt sein Nachfolger, und beide können sich den Ort teilen.
// Das Intervall kennt keine Lücken, darum geschieht es vor der Vergabe
static void
x64_schleifenwerte_verschmelzen(
    const SPF_x64_auswahl_t* aw, SPF_ir_routine_t* routine, SPF_x64_intervall_t* intervalle, const X64_leben_t* leben)
{
    for (n64 bi = 0; bi < bis_sf_anzahl(&routine->blöcke); ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, bi);
        if (bis_sf_anzahl(&b->anweisungen) == 0)
        {
            continue;
        }
        const SPF_ir_anweisung_t* ia = bis_sf_letztes(&b->anweisungen);
        if (ia->op == SPF_IR_OP_SPRUNG || ia->op == SPF_IR_OP_VERZWEIGUNG)
        {
            x64_argumente_verschmelzen(
                aw, routine, intervalle, leben, ia->block_dann, ia->arg_start, ia->arg_anzahl);
        }
        if (ia->op == SPF_IR_OP_VERZWEIGUNG)
        {
            x64_argumente_verschmelzen(
                aw, routine, intervalle, leben, ia->block_sonst, ia->sonst_arg_start, ia->sonst_arg_anzahl);
        }
    }
}

// Freies Register, das eine Kopie spart, sonst -1
static g32
x64_wunsch_register(
    const SPF_x64_intervall_t* alle, const SPF_x64_intervall_t* cur, const w32* belegt,
    const g32* caller_regs, g32 caller_anzahl, const g32* callee_regs, g32 callee_anzahl)
{
    for (g32 i = -1; i < 4; ++i)
    {
        g32 reg = i < 0 ? cur->wunsch_reg : cur->partner[i] >= 0 ? alle[alle[cur->partner[i]].vertreter].reg : -1;
        if (reg < 0 || reg >= 16 || belegt[reg] || (cur->verboten & (1U << (n32)reg)) != 0)
        {
            continue;
        }
        for (g32 k = 0; !cur->überlebt_aufruf && k < caller_anzahl; ++k)
        {
            if (caller_regs[k] == reg) return reg;
        }
        for (g32 k = 0; k < callee_anzahl; ++k)
        {
            if (callee_regs[k] == reg) return reg;
        }
    }
    return -1;
}

static void
x64_linear_scan_klasse(
    BIS_speicher_t* speicher,
    const SPF_x64_intervall_t* alle,
    SPF_x64_intervall_t** liste,
    g32 anzahl,
    const g32* caller_regs,
    g32 caller_anzahl,
    const g32* callee_regs,
    g32 callee_anzahl,
    g32* spill_zähler)
{
    if (anzahl <= 0)
    {
        return;
    }

    qsort(liste, (size_t)anzahl, sizeof(SPF_x64_intervall_t*), x64_intervall_vergleich_start);

    // Aktive Intervalle sortiert nach steigendem Ende
    SPF_x64_intervall_t** aktiv = (SPF_x64_intervall_t**)speicher->Anfordern(
        speicher, (g64)anzahl * (g64)sizeof(SPF_x64_intervall_t*));
    g32 aktiv_anz = 0;

    w32 belegt[16] = {0};

    for (g32 i = 0; i < anzahl; ++i)
    {
        SPF_x64_intervall_t* cur = liste[i];

        // 1. Abgelaufene Intervalle freigeben; was derselbe Befehl zuletzt liest, darf sein Ergebnis überschreiben
        g32 neu_anz = 0;
        for (g32 j = 0; j < aktiv_anz; ++j)
        {
            if (aktiv[j]->ende < cur->start || (cur->darf_erben && aktiv[j]->ende == cur->start))
            {
                if (aktiv[j]->reg >= 0 && aktiv[j]->reg < 16)
                {
                    belegt[aktiv[j]->reg] = false;
                }
                if (aktiv[j]->breit && aktiv[j]->reg_hoch >= 0 && aktiv[j]->reg_hoch < 16)
                {
                    belegt[aktiv[j]->reg_hoch] = false;
                }
            }
            else
            {
                aktiv[neu_anz++] = aktiv[j];
            }
        }
        aktiv_anz = neu_anz;

        if (cur->breit)
        {
            // Zwei freie Register oder gleich auf den Stapel
            g32 paar[2] = { -1, -1 };
            g32 gefunden = 0;
            for (g32 k = 0; !cur->überlebt_aufruf && k < caller_anzahl && gefunden < 2; ++k)
            {
                if (!belegt[caller_regs[k]] && (cur->verboten & (1U << (n32)caller_regs[k])) == 0) paar[gefunden++] = caller_regs[k];
            }
            for (g32 k = 0; k < callee_anzahl && gefunden < 2; ++k)
            {
                if (!belegt[callee_regs[k]]) paar[gefunden++] = callee_regs[k];
            }
            if (gefunden == 2)
            {
                cur->reg = paar[0];
                cur->reg_hoch = paar[1];
                belegt[paar[0]] = true;
                belegt[paar[1]] = true;
                x64_aktiv_einfügen(aktiv, &aktiv_anz, cur);
            }
            else
            {
                x64_auslagern(cur, spill_zähler);
            }
            continue;
        }

        if (cur->bündel_32 && cur->überlebt_aufruf)
        {
            x64_auslagern(cur, spill_zähler);
            continue;
        }

        // 2. Freies Register suchen (bei Aufruf-Überleben nur Callee-Saved)
        g32 gewählt = x64_wunsch_register(
            alle, cur, belegt, caller_regs, caller_anzahl, callee_regs, callee_anzahl);
        if (gewählt < 0 && !cur->überlebt_aufruf)
        {
            for (g32 k = 0; k < caller_anzahl; ++k)
            {
                if (!belegt[caller_regs[k]] && (cur->verboten & (1U << (n32)caller_regs[k])) == 0)
                {
                    gewählt = caller_regs[k];
                    break;
                }
            }
        }
        if (gewählt < 0)
        {
            for (g32 k = 0; k < callee_anzahl; ++k)
            {
                if (!belegt[callee_regs[k]])
                {
                    gewählt = callee_regs[k];
                    break;
                }
            }
        }

        if (gewählt >= 0)
        {
            cur->reg = gewählt;
            belegt[gewählt] = true;
            // Sortiert nach steigendem Ende in aktiv einfügen
            g32 pos = aktiv_anz;
            while (pos > 0 && aktiv[pos - 1]->ende > cur->ende)
            {
                aktiv[pos] = aktiv[pos - 1];
                pos -= 1;
            }
            aktiv[pos] = cur;
            aktiv_anz += 1;
        }
        else
        {
            // 3. Auslagern, was am wenigsten kostet: den Wert mit den seltensten Zugriffen, bei gleichen den,
            // der am längsten lebt (nach Poletto & Sarkar). `aktiv` ist nach dem Ende sortiert
            g32 opfer_idx = -1;
            d32 kleinstes = cur->gewicht;
            for (g32 j = aktiv_anz - 1; j >= 0; --j)
            {
                w32 günstiger = aktiv[j]->gewicht < kleinstes ||
                    (opfer_idx < 0 && aktiv[j]->gewicht == kleinstes && aktiv[j]->ende > cur->ende);
                if (!günstiger || (cur->verboten & (1U << (n32)aktiv[j]->reg)) != 0)
                {
                    continue;
                }
                w32 geht = !cur->überlebt_aufruf;
                for (g32 k = 0; !geht && k < callee_anzahl; ++k)
                {
                    geht = callee_regs[k] == aktiv[j]->reg;
                }
                if (geht)
                {
                    opfer_idx = j;
                    kleinstes = aktiv[j]->gewicht;
                }
            }

            if (opfer_idx >= 0)
            {
                SPF_x64_intervall_t* opfer = aktiv[opfer_idx];
                cur->reg = opfer->reg;
                if (opfer->breit && opfer->reg_hoch >= 0)
                {
                    belegt[opfer->reg_hoch] = false; // die andere Hälfte wird frei
                }
                x64_auslagern(opfer, spill_zähler);

                // Opfer aus aktiv entfernen
                for (g32 j = opfer_idx; j + 1 < aktiv_anz; ++j)
                {
                    aktiv[j] = aktiv[j + 1];
                }
                aktiv_anz -= 1;

                // cur sortiert nach ende einfügen
                g32 pos = aktiv_anz;
                while (pos > 0 && aktiv[pos - 1]->ende > cur->ende)
                {
                    aktiv[pos] = aktiv[pos - 1];
                    pos -= 1;
                }
                aktiv[pos] = cur;
                aktiv_anz += 1;
            }
            else
            {
                x64_auslagern(cur, spill_zähler);
            }
        }
    }
}

SPF_x64_regalloc_t*
spf_x64_regalloc_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }
    SPF_x64_regalloc_t* ra = (SPF_x64_regalloc_t*)speicher->Anfordern(
        speicher, (g64)sizeof(SPF_x64_regalloc_t));
    if (ra != NULL)
    {
        memset(ra, 0, sizeof(SPF_x64_regalloc_t));
    }
    return ra;
}

void
spf_x64_regalloc_init(SPF_x64_regalloc_t* ra)
{
    if (ra != NULL)
    {
        memset(ra, 0, sizeof(SPF_x64_regalloc_t));
    }
}

void
spf_x64_regalloc_berechnen(
    BIS_speicher_t* speicher,
    SPF_x64_regalloc_t* ra,
    SPF_ir_routine_t* routine,
    const SPF_x64_auswahl_t* aw,
    SPF_x64_ziel_e ziel)
{
    if (speicher == NULL || ra == NULL || routine == NULL)
    {
        return;
    }

    spf_x64_regalloc_init(ra);
    g32 wert_anz = routine->nächste_wert_id;
    ra->wert_anzahl = wert_anz;
    if (wert_anz <= 0)
    {
        return;
    }

    ra->orte = (SPF_x64_wert_ort_t*)speicher->Anfordern(
        speicher, (g64)wert_anz * (g64)sizeof(SPF_x64_wert_ort_t));
    memset(ra->orte, 0, (size_t)wert_anz * sizeof(SPF_x64_wert_ort_t));

    n64 block_anz = bis_sf_anzahl(&routine->blöcke);
    if (block_anz == 0)
    {
        return;
    }

    g32* block_start = (g32*)speicher->Anfordern(speicher, (g64)block_anz * (g64)sizeof(g32));
    g32* block_ende  = (g32*)speicher->Anfordern(speicher, (g64)block_anz * (g64)sizeof(g32));

    SPF_x64_intervall_t* intervalle = (SPF_x64_intervall_t*)speicher->Anfordern(
        speicher, (g64)wert_anz * (g64)sizeof(SPF_x64_intervall_t));
    for (g32 v = 0; v < wert_anz; ++v)
    {
        SPF_ir_typ_e t = (n64)v < bis_sf_anzahl(&routine->wert_typen)
            ? bis_sf_wert(&routine->wert_typen, (n64)v)
            : SPF_IR_TYP_G64;
        intervalle[v] = (SPF_x64_intervall_t){
            .wert_id = v,
            .start = -1,
            .ende = -1,
            .ist_dezimal = spf_x64_typ_in_xmm(t),
            .überlebt_aufruf = false,
            .reg = -1,
            .breit = spf_ir_typ_ist_128(t),
            .bündel = spf_ir_typ_ist_bündel(t),
            .bündel_32 = spf_ir_typ_ist_breites_bündel(t),
            .reg_hoch = -1,
            .spill_slot = -1,
            .berechnet = -1,
            .darf_erben = false,
            .wunsch_reg = -1,
            .partner = { -1, -1, -1, -1 },
            .vertreter = v,
            .nächster_gast = -1,
            .gewicht = 0.0f,
            .verboten = spf_ir_typ_ist_128(t) ? X64_BIT_RCX | X64_BIT_RDX : 0, // dort rechnen die 128-Bit-Befehle
        };
    }

    g32 wörter = (wert_anz + 63) / 64;
    if (wörter <= 0) wörter = 1;

    n64* use_sets = (n64*)speicher->Anfordern(speicher, (g64)(block_anz * (n64)wörter) * (g64)sizeof(n64));
    n64* def_sets = (n64*)speicher->Anfordern(speicher, (g64)(block_anz * (n64)wörter) * (g64)sizeof(n64));
    n64* live_in  = (n64*)speicher->Anfordern(speicher, (g64)(block_anz * (n64)wörter) * (g64)sizeof(n64));
    n64* live_out = (n64*)speicher->Anfordern(speicher, (g64)(block_anz * (n64)wörter) * (g64)sizeof(n64));
    memset(use_sets, 0, (size_t)(block_anz * (n64)wörter) * sizeof(n64));
    memset(def_sets, 0, (size_t)(block_anz * (n64)wörter) * sizeof(n64));
    memset(live_in,  0, (size_t)(block_anz * (n64)wörter) * sizeof(n64));
    memset(live_out, 0, (size_t)(block_anz * (n64)wörter) * sizeof(n64));

    // Punkte mit Aufruf, aufsteigend; `lesen_danach` siehe x64_liest_nach_aufruf
    typedef struct { g32 punkt; w32 lesen_danach; } X64_aufruf_punkt_t;
    BIS_SegmentFeld(X64_aufruf_punkt_t) aufruf_punkte;
    bis_sf_init(&aufruf_punkte);

    // Aufrufe in Blöcken, die mit einer Panik enden. Von dort kommt niemand zurück: Nur was der Block selbst noch
    // liest, muss sie überleben, auch wenn er mitten in einer Schleife steht
    typedef struct { g32 punkt; w32 lesen_danach; g32 block; } X64_kalter_punkt_t;
    BIS_SegmentFeld(X64_kalter_punkt_t) kalte_punkte;
    bis_sf_init(&kalte_punkte);

    // Punkte, an denen ein Befehl RCX bzw. RDX überschreibt, aufsteigend
    BIS_SegmentFeld(g32) rcx_punkte;
    BIS_SegmentFeld(g32) rdx_punkte;
    bis_sf_init(&rcx_punkte);
    bis_sf_init(&rdx_punkte);

    // 1. Programmpunkte vergeben + lokale use/def-Mengen + direkte Intervallgrenzen sammeln
    g32 punkt = 0;
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, bi);
        n64* b_use = use_sets + bi * (n64)wörter;
        n64* b_def = def_sets + bi * (n64)wörter;

        // Eine Schleife läuft geschätzt achtmal, ein Block mit Panik am Ende fast nie
        d32 häufigkeit = 1.0f;
        for (g32 s = 0; s < aw->schleifentiefe[bi] && s < 8; ++s)
        {
            häufigkeit *= 8.0f;
        }
        w32 kalt = bis_sf_anzahl(&b->anweisungen) > 0 && bis_sf_letztes(&b->anweisungen)->op == SPF_IR_OP_PANIK;
        if (kalt)
        {
            häufigkeit = 1.0f / 64.0f;
        }

        block_start[bi] = punkt;
        // Block-Parameter werden am Blockeingang definiert
        n64 p_anz = bis_sf_anzahl(&b->parameter);
        for (n64 pi = 0; pi < p_anz; ++pi)
        {
            g32 pid = bis_sf_wert(&b->parameter, pi);
            if (pid >= 0 && pid < wert_anz)
            {
                x64_bit_setzen(b_def, pid);
                x64_intervall_erweitern(&intervalle[pid], punkt);
                intervalle[pid].berechnet = punkt;
                intervalle[pid].gewicht += häufigkeit;
            }
        }
        punkt += 1;
        if (bi == 0 && aw->hat_arena_alloka)
        {
            // Der Kopf der Routine holt die Marke der Arena, nachdem die Parameter an ihrem Ort sind
            bis_sf_hinzufügen(speicher, &aufruf_punkte, ((X64_aufruf_punkt_t){ .punkt = punkt }));
            punkt += 1;
        }

        n64 a_anz = bis_sf_anzahl(&b->anweisungen);
        for (n64 ai = 0; ai < a_anz; ++ai)
        {
            SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);

            if (spf_x64_auswahl_entfällt(aw, ia))
            {
                punkt += 1;
                continue; // die Benutzer lesen die Operanden selbst
            }

            // Operanden (Benutzungen); Argumentlisten haben Aufrufe, Sprünge und einige andere (atomar, Fäden)
            X64_nutzung_kontext_t nutzung = { .intervalle = intervalle, .b_use = b_use, .b_def = b_def, .punkt = punkt,
                .häufigkeit = häufigkeit };
            spf_x64_auswahl_nutzung(aw, ia->op1, x64_benutzung_markieren, &nutzung);
            spf_x64_auswahl_nutzung(aw, ia->op2, x64_benutzung_markieren, &nutzung);
            for (g32 k = 0; k < ia->arg_anzahl; ++k)
            {
                spf_x64_auswahl_nutzung(aw, bis_sf_wert(&routine->aufruf_argumente, (n64)(ia->arg_start + k)),
                    x64_benutzung_markieren, &nutzung);
            }
            for (g32 k = 0; ia->op == SPF_IR_OP_VERZWEIGUNG && k < ia->sonst_arg_anzahl; ++k)
            {
                spf_x64_auswahl_nutzung(aw, bis_sf_wert(&routine->aufruf_argumente, (n64)(ia->sonst_arg_start + k)),
                    x64_benutzung_markieren, &nutzung);
            }

            // Aufrufpunkt merken (alle Werte, die über diesen Punkt hinaus leben, kreuzen den Call)
            if (x64_anweisung_ruft_auf(aw, ia) && kalt)
            {
                bis_sf_hinzufügen(speicher, &kalte_punkte, ((X64_kalter_punkt_t){
                    .punkt = punkt, .lesen_danach = x64_liest_nach_aufruf(aw, ia), .block = (g32)bi }));
            }
            else if (x64_anweisung_ruft_auf(aw, ia))
            {
                bis_sf_hinzufügen(speicher, &aufruf_punkte, ((X64_aufruf_punkt_t){
                    .punkt = punkt, .lesen_danach = x64_liest_nach_aufruf(aw, ia) }));
            }

            n32 überschrieben = x64_überschreibt(aw, ia);
            if ((überschrieben & X64_BIT_RCX) != 0) bis_sf_hinzufügen(speicher, &rcx_punkte, punkt);
            if ((überschrieben & X64_BIT_RDX) != 0) bis_sf_hinzufügen(speicher, &rdx_punkte, punkt);

            // Definition
            if (ia->ziel >= 0 && ia->ziel < wert_anz)
            {
                x64_bit_setzen(b_def, ia->ziel);
                x64_intervall_erweitern(&intervalle[ia->ziel], punkt);
                intervalle[ia->ziel].berechnet = punkt;
                intervalle[ia->ziel].gewicht += häufigkeit;
                if (ia->op == SPF_IR_OP_PARAMETER && aw->parameter_direkt)
                {
                    // Der Kopf der Routine verteilt alle Parameter auf einmal
                    x64_intervall_erweitern(&intervalle[ia->ziel], 0);
                    X64_abi_zähler_t zähler = { .ziel = ziel };
                    for (g32 p = 0; p < (g32)ia->ganz_wert; ++p)
                    {
                        x64_abi_nächstes(&zähler, bis_sf_wert(&routine->parameter_typen, (n64)p));
                    }
                    intervalle[ia->ziel].wunsch_reg = x64_abi_nächstes(&zähler, ia->typ);
                }
            }

            // Kopien-Verschmelzung: Blockparameter mit ihren Argumenten, Ergebnisse mit dem ersten Operanden
            if (ia->op == SPF_IR_OP_SPRUNG || ia->op == SPF_IR_OP_VERZWEIGUNG)
            {
                x64_block_argumente_wünschen(aw, intervalle, ia->block_dann, ia->arg_start, ia->arg_anzahl);
                if (ia->op == SPF_IR_OP_VERZWEIGUNG)
                {
                    x64_block_argumente_wünschen(
                        aw, intervalle, ia->block_sonst, ia->sonst_arg_start, ia->sonst_arg_anzahl);
                }
            }
            else if (ia->op == SPF_IR_OP_AUFRUF || ia->op == SPF_IR_OP_AUFRUF_INDIREKT)
            {
                X64_abi_zähler_t zähler = { .ziel = ziel };
                for (g32 k = 0; k < ia->arg_anzahl; ++k)
                {
                    g32 arg = bis_sf_wert(&routine->aufruf_argumente, (n64)(ia->arg_start + k));
                    if (arg >= 0 && arg < wert_anz)
                    {
                        g32 reg = x64_abi_nächstes(&zähler, bis_sf_wert(&routine->wert_typen, (n64)arg));
                        intervalle[aw->wurzel[arg]].wunsch_reg = reg;
                    }
                }
            }
            else if (ia->op == SPF_IR_OP_BÜNDEL_WÄHLEN || ia->op == SPF_IR_OP_WÄHLEN)
            {
                // PBLENDVB und CMOV überschreiben den Wert für »unwahr«
                x64_verschmelzen_wünschen(
                    aw, intervalle, ia->ziel, bis_sf_wert(&routine->aufruf_argumente, (n64)ia->arg_start));
            }
            else if (x64_rechnet_im_ersten(ia->op))
            {
                x64_verschmelzen_wünschen(aw, intervalle, ia->ziel, ia->op1);
            }

            punkt += 1;
        }
        block_ende[bi] = punkt - 1;
    }

    // 2. Rückwärts-Datenflussanalyse für live_in / live_out (korrekt auch über Schleifen!)
    w32 geändert = true;
    while (geändert)
    {
        geändert = false;
        for (g64 bi = (g64)block_anz - 1; bi >= 0; --bi)
        {
            SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, (n64)bi);
            n64* out = live_out + (n64)bi * (n64)wörter;
            n64* in  = live_in  + (n64)bi * (n64)wörter;
            n64* use = use_sets + (n64)bi * (n64)wörter;
            n64* def = def_sets + (n64)bi * (n64)wörter;

            // out[b] = union_{s in succ(b)} in[s]
            n64 nf_anz = bis_sf_anzahl(&b->nachfolger);
            for (n64 ni = 0; ni < nf_anz; ++ni)
            {
                g32 sid = bis_sf_wert(&b->nachfolger, ni);
                if (sid >= 0 && (n64)sid < block_anz)
                {
                    n64* s_in = live_in + (n64)sid * (n64)wörter;
                    for (g32 w = 0; w < wörter; ++w)
                    {
                        n64 neu = out[w] | s_in[w];
                        if (neu != out[w])
                        {
                            out[w] = neu;
                            geändert = true;
                        }
                    }
                }
            }

            // in[b] = use[b] | (out[b] & ~def[b])
            for (g32 w = 0; w < wörter; ++w)
            {
                n64 neu = use[w] | (out[w] & ~def[w]);
                if (neu != in[w])
                {
                    in[w] = neu;
                    geändert = true;
                }
            }
        }
    }

    // 3. Intervalle um die Blockgrenzen erweitern, über die ein Wert lebt
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        n64* in  = live_in  + bi * (n64)wörter;
        n64* out = live_out + bi * (n64)wörter;
        for (g32 v = 0; v < wert_anz; ++v)
        {
            if (x64_bit_testen(in, v))
            {
                x64_intervall_erweitern(&intervalle[v], block_start[bi]);
            }
            if (x64_bit_testen(out, v))
            {
                x64_intervall_erweitern(&intervalle[v], block_ende[bi]);
            }
        }
    }
    if (aw->falten)
    {
        X64_leben_t leben = { .wörter = wörter, .def = def_sets, .in = live_in, .out = live_out };
        x64_schleifenwerte_verschmelzen(aw, routine, intervalle, &leben);
    }

    // 4. Prüfen, welche Intervalle einen Funktionsaufruf überleben
    for (n64 k = 0; k < bis_sf_anzahl(&kalte_punkte); ++k)
    {
        const X64_kalter_punkt_t* kp = bis_sf_element(&kalte_punkte, k);
        const n64* in = live_in + (n64)kp->block * (n64)wörter;
        const n64* def = def_sets + (n64)kp->block * (n64)wörter;
        for (g32 w = 0; w < wörter; ++w)
        {
            for (n64 rest = in[w] | def[w]; rest != 0; rest &= rest - 1)
            {
                g32 v = w * 64 + (g32)__builtin_ctzll(rest);
                SPF_x64_intervall_t* iv = &intervalle[intervalle[v].vertreter];
                w32 vorher = x64_bit_testen(in, v) || intervalle[v].berechnet < kp->punkt;
                iv->überlebt_aufruf = iv->überlebt_aufruf ||
                    (vorher && (kp->punkt < iv->ende || (kp->punkt == iv->ende && kp->lesen_danach)));
            }
        }
    }
    n64 call_anz = bis_sf_anzahl(&aufruf_punkte);
    for (g32 v = 0; v < wert_anz; ++v)
    {
        if (intervalle[v].start < 0)
        {
            continue;
        }
        // Wert wird bei start definiert und bis ende genutzt:
        // wenn ein Aufruf bei c stattfindet mit start < c < ende (oder start == c? nein, Ziel wird NACH dem Call geschrieben!),
        // dann muss der Wert den Call überleben.
        // Wer nur als Operand bis zum Aufruf lebt, wird vorher gelesen und darf in einem flüchtigen Register liegen.
        // Steht die Berechnung nicht am Anfang (Schleife vor ihrem Kopf), lebt er am ersten Punkt schon
        w32 am_anfang = intervalle[v].berechnet == intervalle[v].start;
        intervalle[v].darf_erben = am_anfang && aw->herkunft[v] != NULL;
        g32 ab = am_anfang || intervalle[v].start == 0
            ? intervalle[v].start : intervalle[v].start - 1;
        n64 unten = 0;
        n64 oben = call_anz;
        while (unten < oben)
        {
            n64 mitte = (unten + oben) / 2;
            if (bis_sf_element(&aufruf_punkte, mitte)->punkt > ab) oben = mitte;
            else unten = mitte + 1;
        }
        if (unten < call_anz)
        {
            const X64_aufruf_punkt_t* cp = bis_sf_element(&aufruf_punkte, unten);
            intervalle[v].überlebt_aufruf = intervalle[v].überlebt_aufruf ||
                cp->punkt < intervalle[v].ende || (cp->punkt == intervalle[v].ende && cp->lesen_danach);
        }
        if (!intervalle[v].ist_dezimal && !intervalle[v].überlebt_aufruf)
        {
            for (g32 k = 0; k < 2; ++k)
            {
                n64 punkte = k == 0 ? bis_sf_anzahl(&rcx_punkte) : bis_sf_anzahl(&rdx_punkte);
                n64 links = 0;
                n64 rechts = punkte;
                while (links < rechts)
                {
                    n64 mitte = (links + rechts) / 2;
                    g32 p = k == 0 ? bis_sf_wert(&rcx_punkte, mitte) : bis_sf_wert(&rdx_punkte, mitte);
                    if (p >= intervalle[v].start) rechts = mitte;
                    else links = mitte + 1;
                }
                if (links < punkte &&
                    (k == 0 ? bis_sf_wert(&rcx_punkte, links) : bis_sf_wert(&rdx_punkte, links)) <= intervalle[v].ende)
                {
                    intervalle[v].verboten |= k == 0 ? X64_BIT_RCX : X64_BIT_RDX;
                }
            }
        }
    }

    // 5. Intervalle in GPR- und XMM-Klassen aufteilen
    SPF_x64_intervall_t** gpr_liste = (SPF_x64_intervall_t**)speicher->Anfordern(
        speicher, (g64)wert_anz * (g64)sizeof(SPF_x64_intervall_t*));
    SPF_x64_intervall_t** xmm_liste = (SPF_x64_intervall_t**)speicher->Anfordern(
        speicher, (g64)wert_anz * (g64)sizeof(SPF_x64_intervall_t*));
    g32 gpr_anz = 0;
    g32 xmm_anz = 0;

    for (g32 v = 0; v < wert_anz; ++v)
    {
        if (intervalle[v].start < 0 || intervalle[v].vertreter != v)
        {
            continue;
        }
        if (intervalle[v].ist_dezimal)
        {
            xmm_liste[xmm_anz++] = &intervalle[v];
        }
        else
        {
            gpr_liste[gpr_anz++] = &intervalle[v];
        }
    }

    // 6. Linear-Scan pro Klasse ausführen
    // Hilfsregister (nie vergeben): GPR = RAX, R10, R11; XMM = XMM0, XMM1. RCX und RDX bekommt nur, wer keinem
    // Befehl begegnet, der sie überschreibt (x64_überschreibt); darum stehen sie hinten
    // R15 ist reserviert: darin läuft die umgebung von Aufruf zu Aufruf mit
    g32 spill_zähler = 0;

    if (ziel == SPF_X64_ZIEL_WIN64)
    {
        static const g32 win64_gpr_caller[] = { SPF_X64_R8, SPF_X64_R9, SPF_X64_RDX, SPF_X64_RCX };
        static const g32 win64_gpr_callee[] = {
            SPF_X64_RBX, SPF_X64_RSI, SPF_X64_RDI,
            SPF_X64_R12, SPF_X64_R13, SPF_X64_R14
        };
        static const g32 win64_xmm_caller[] = {
            SPF_X64_XMM2, SPF_X64_XMM3, SPF_X64_XMM4, SPF_X64_XMM5
        };
        static const g32 win64_xmm_callee[] = {
            SPF_X64_XMM6, SPF_X64_XMM7, SPF_X64_XMM8, SPF_X64_XMM9,
            SPF_X64_XMM10, SPF_X64_XMM11, SPF_X64_XMM12, SPF_X64_XMM13,
            SPF_X64_XMM14, SPF_X64_XMM15
        };
        x64_linear_scan_klasse(
            speicher, intervalle, gpr_liste, gpr_anz,
            win64_gpr_caller, (g32)(sizeof(win64_gpr_caller) / sizeof(g32)),
            win64_gpr_callee, (g32)(sizeof(win64_gpr_callee) / sizeof(g32)),
            &spill_zähler);
        x64_linear_scan_klasse(
            speicher, intervalle, xmm_liste, xmm_anz,
            win64_xmm_caller, (g32)(sizeof(win64_xmm_caller) / sizeof(g32)),
            win64_xmm_callee, (g32)(sizeof(win64_xmm_callee) / sizeof(g32)),
            &spill_zähler);
    }
    else
    {
        static const g32 sysv_gpr_caller[] = {
            SPF_X64_RDI, SPF_X64_RSI, SPF_X64_R8, SPF_X64_R9, SPF_X64_RCX, SPF_X64_RDX
        };
        static const g32 sysv_gpr_callee[] = {
            SPF_X64_RBX, SPF_X64_R12, SPF_X64_R13, SPF_X64_R14
        };
        static const g32 sysv_xmm_caller[] = {
            SPF_X64_XMM2, SPF_X64_XMM3, SPF_X64_XMM4, SPF_X64_XMM5,
            SPF_X64_XMM6, SPF_X64_XMM7, SPF_X64_XMM8, SPF_X64_XMM9,
            SPF_X64_XMM10, SPF_X64_XMM11, SPF_X64_XMM12, SPF_X64_XMM13,
            SPF_X64_XMM14, SPF_X64_XMM15
        };
        x64_linear_scan_klasse(
            speicher, intervalle, gpr_liste, gpr_anz,
            sysv_gpr_caller, (g32)(sizeof(sysv_gpr_caller) / sizeof(g32)),
            sysv_gpr_callee, (g32)(sizeof(sysv_gpr_callee) / sizeof(g32)),
            &spill_zähler);
        x64_linear_scan_klasse(
            speicher, intervalle, xmm_liste, xmm_anz,
            sysv_xmm_caller, (g32)(sizeof(sysv_xmm_caller) / sizeof(g32)),
            NULL, 0,
            &spill_zähler);
    }

    // 7. Ergebnisse in ra->orte übertragen
    ra->spill_anzahl = spill_zähler;
    for (g32 v = 0; v < wert_anz; ++v)
    {
        SPF_x64_intervall_t* iv = &intervalle[v];
        SPF_x64_wert_ort_t* ort = &ra->orte[v];
        if (iv->vertreter != v)
        {
            continue;
        }
        ort->ist_dezimal = iv->ist_dezimal;
        ort->start_punkt = iv->start;
        ort->ende_punkt = iv->ende;
        ort->überlebt_aufruf = iv->überlebt_aufruf;

        if (iv->start < 0)
        {
            ort->art = SPF_X64_ORT_UNBENUTZT;
            ort->reg = -1;
            switch ((SPF_x64_wert_art_e)aw->art[v])
            {
                case SPF_X64_WERT_KONST_GANZ:    ort->art = SPF_X64_ORT_KONST; break;
                case SPF_X64_WERT_KONST_DEZIMAL: ort->art = SPF_X64_ORT_DEZIMAL; break;
                case SPF_X64_WERT_RAHMEN:
                case SPF_X64_WERT_ADRESSE:       ort->art = SPF_X64_ORT_ADRESSE; break;
                case SPF_X64_WERT_BEDINGUNG:     ort->art = SPF_X64_ORT_BEDINGUNG; break;
                default: break;
            }
        }
        else if (iv->breit && iv->reg >= 0)
        {
            ort->art = SPF_X64_ORT_PAAR;
            ort->reg = iv->reg;
            ort->reg_hoch = iv->reg_hoch;
            ra->gpr_zugewiesen += 2;
            if (x64_ist_callee_saved_gpr(ziel, iv->reg))
            {
                ra->genutzte_callee_gpr_maske |= (1U << (n32)iv->reg);
            }
            if (x64_ist_callee_saved_gpr(ziel, iv->reg_hoch))
            {
                ra->genutzte_callee_gpr_maske |= (1U << (n32)iv->reg_hoch);
            }
        }
        else if (iv->reg >= 0)
        {
            ort->art = iv->ist_dezimal ? SPF_X64_ORT_XMM : SPF_X64_ORT_GPR;
            ort->reg = iv->reg;
            if (iv->ist_dezimal)
            {
                ra->xmm_zugewiesen += 1;
                if (x64_ist_callee_saved_xmm(ziel, iv->reg))
                {
                    ra->genutzte_callee_xmm_maske |= (1U << (n32)iv->reg);
                }
            }
            else
            {
                ra->gpr_zugewiesen += 1;
                if (x64_ist_callee_saved_gpr(ziel, iv->reg))
                {
                    ra->genutzte_callee_gpr_maske |= (1U << (n32)iv->reg);
                }
            }
        }
        else
        {
            ort->art = SPF_X64_ORT_STAPEL;
            ort->reg = -1;
            ort->stapel_versatz = (iv->spill_slot + 1) * 8;
        }
    }

    // Verschmolzene Kopien liegen, wo ihr Vertreter oder ihre Wurzel liegt
    for (g32 v = 0; v < wert_anz; ++v)
    {
        if (intervalle[v].vertreter != v)
        {
            ra->orte[v] = ra->orte[intervalle[v].vertreter];
        }
    }
    for (g32 v = 0; v < wert_anz; ++v)
    {
        if (aw->wurzel[v] != v)
        {
            ra->orte[v] = ra->orte[aw->wurzel[v]];
        }
    }
}
