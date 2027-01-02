#include "spf/x64_auswahl.h"

#include <string.h>

static w32
aw_gültig(const SPF_x64_auswahl_t* aw, g32 wert)
{
    return wert >= 0 && wert < aw->wert_anzahl;
}

static SPF_ir_typ_e
aw_typ(const SPF_x64_auswahl_t* aw, g32 wert)
{
    return (n64)wert < bis_sf_anzahl(&aw->routine->wert_typen)
        ? bis_sf_wert(&aw->routine->wert_typen, (n64)wert) : SPF_IR_TYP_G64;
}

static w32
aw_vorzeichenlos(SPF_ir_typ_e typ)
{
    return spf_ir_typ_ist_vorzeichenlos(typ) || typ == SPF_IR_TYP_BOOL;
}

static w32
aw_passt_in_32(g64 zahl)
{
    return zahl >= -2147483647LL - 1 && zahl <= 2147483647LL;
}

// Bitbefehle hängen von ihren Operanden ab; ohne Grenze liefe die Suche in Ketten wie a & a exponentiell
#define AW_KANONISCH_TIEFE 4

static w32
aw_kanonisch(const SPF_x64_auswahl_t* aw, g32 wert, g32 tiefe)
{
    if (!aw_gültig(aw, wert) || !aw_gültig(aw, aw->wurzel[wert]))
    {
        return false; // die Wurzel fehlt, solange die Analyse den Wert noch nicht erreicht hat
    }
    const SPF_ir_anweisung_t* ia = aw->herkunft[aw->wurzel[wert]];
    if (ia == NULL)
    {
        return false;
    }
    switch (ia->op)
    {
        case SPF_IR_OP_KONST_BOOL:
        case SPF_IR_OP_LADEN:
        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_ADD_UMBRUCH:
        case SPF_IR_OP_SUB_UMBRUCH:
        case SPF_IR_OP_MUL_UMBRUCH:
        case SPF_IR_OP_DIV:
        case SPF_IR_OP_MOD:
        case SPF_IR_OP_NEG:
        case SPF_IR_OP_WANDELN:
        case SPF_IR_OP_NICHT:
        case SPF_IR_OP_GLEICH:
        case SPF_IR_OP_UNGLEICH:
        case SPF_IR_OP_KLEINER:
        case SPF_IR_OP_KLEINER_GLEICH:
        case SPF_IR_OP_GRÖSSER:
        case SPF_IR_OP_GRÖSSER_GLEICH:
        case SPF_IR_OP_BÜNDEL_BAHN_LESEN:
        case SPF_IR_OP_BÜNDEL_BITS:
        case SPF_IR_OP_PROZESSOR_KANN:
            return true;
        case SPF_IR_OP_KONST_GANZ:
            return spf_ir_typ_ist_ganzzahl(ia->typ) && spf_ir_ganz_kürzen(ia->ganz_wert, ia->typ) == ia->ganz_wert;
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_BIT_NICHT:
            return spf_ir_typ_ist_ganzzahl(ia->typ); // die Ausgabe kürzt
        case SPF_IR_OP_SCHIEBEN_RECHTS:
            return tiefe > 0 && aw_typ(aw, ia->op1) == ia->typ && aw_kanonisch(aw, ia->op1, tiefe - 1);
        case SPF_IR_OP_BIT_UND:
        case SPF_IR_OP_BIT_ODER:
        case SPF_IR_OP_BIT_XOR:
        {
            if (tiefe <= 0 || aw_typ(aw, ia->op1) != ia->typ || aw_typ(aw, ia->op2) != ia->typ)
            {
                return false;
            }
            w32 k1 = aw_kanonisch(aw, ia->op1, tiefe - 1);
            // Ohne Vorzeichen löscht ein kanonischer Operand von »und« auch die hohen Bits des anderen
            w32 einer_reicht = ia->op == SPF_IR_OP_BIT_UND && aw_vorzeichenlos(ia->typ);
            return k1 == einer_reicht ? k1 : aw_kanonisch(aw, ia->op2, tiefe - 1);
        }
        case SPF_IR_OP_WÄHLEN:
            return tiefe > 0 && aw_kanonisch(aw, ia->op2, tiefe - 1) &&
                aw_kanonisch(aw, bis_sf_wert(&aw->routine->aufruf_argumente, (n64)ia->arg_start), tiefe - 1);
        default:
            return false;
    }
}

w32
spf_x64_auswahl_kanonisch(const SPF_x64_auswahl_t* aw, g32 wert)
{
    return aw_kanonisch(aw, wert, AW_KANONISCH_TIEFE);
}

// Ändert die Umwandlung nichts am Registerinhalt? Schmale Werte stehen erweitert in 64 Bit
static w32
aw_wandeln_ist_kopie(const SPF_x64_auswahl_t* aw, const SPF_ir_anweisung_t* ia)
{
    SPF_ir_typ_e von = (SPF_ir_typ_e)ia->ganz_wert;
    SPF_ir_typ_e nach = ia->typ;
    if (spf_ir_typ_ist_128(von) || spf_ir_typ_ist_128(nach) || spf_ir_typ_ist_128(aw_typ(aw, ia->op1)) ||
        spf_ir_typ_ist_bündel(nach))
    {
        return false;
    }
    if (spf_ir_typ_ist_dezimal(von) || spf_ir_typ_ist_dezimal(nach))
    {
        return aw_typ(aw, ia->op1) == nach;
    }
    if (nach == SPF_IR_TYP_BOOL)
    {
        return false;
    }
    g64 breite_nach = spf_ir_typ_byte_größe(nach);
    if (!spf_ir_typ_ist_ganzzahl(nach) || breite_nach == 8)
    {
        return true;
    }
    // Ein schmales Ziel schneidet ab; überflüssig ist das nur, wenn der Wert sicher passt
    if (!spf_ir_typ_ist_ganzzahl(von) && von != SPF_IR_TYP_BOOL)
    {
        return false;
    }
    g64 breite_von = spf_ir_typ_byte_größe(von);
    w32 passt = aw_vorzeichenlos(von)
        ? (breite_von < breite_nach || (breite_von == breite_nach && aw_vorzeichenlos(nach)))
        : (!aw_vorzeichenlos(nach) && breite_von <= breite_nach);
    return passt && aw_typ(aw, ia->op1) == von && spf_x64_auswahl_kanonisch(aw, ia->op1);
}

// Ein Abstand, zu dem die Ausgabe noch die Stücke eines Verbunds und den Platz im Rahmen addiert
static w32
aw_abstand_passt(g64 abstand)
{
    return aw_passt_in_32(abstand - (1 << 28)) && aw_passt_in_32(abstand + (1 << 28));
}

static g32
aw_wurzel_auflösen(SPF_x64_auswahl_t* aw, g32 wert)
{
    // SSA ist hier kreisfrei: Nur Blockparameter schließen Schleifen, und die sind selbst Wurzeln
    const SPF_ir_anweisung_t* ia = aw->herkunft[wert];
    if (aw->wurzel[wert] >= 0)
    {
        return aw->wurzel[wert];
    }
    g32 wurzel = wert;
    w32 umdeuten = ia != NULL && ia->op == SPF_IR_OP_BÜNDEL_RECHNEN && ia->ganz_wert == SPF_BÜNDEL_UMDEUTEN;
    if (umdeuten && aw_gültig(aw, ia->op1))
    {
        wurzel = aw_wurzel_auflösen(aw, ia->op1); // dieselben 16 oder 32 Byte
    }
    else if (ia != NULL && (ia->op == SPF_IR_OP_KOPIE || ia->op == SPF_IR_OP_WANDELN) && aw_gültig(aw, ia->op1))
    {
        g32 quelle = aw_wurzel_auflösen(aw, ia->op1);
        w32 gleich = ia->op == SPF_IR_OP_KOPIE
            ? spf_ir_typ_ist_128(aw_typ(aw, ia->op1)) == spf_ir_typ_ist_128(ia->typ) &&
              spf_ir_typ_ist_dezimal(aw_typ(aw, ia->op1)) == spf_ir_typ_ist_dezimal(ia->typ) &&
              spf_ir_typ_ist_bündel(aw_typ(aw, ia->op1)) == spf_ir_typ_ist_bündel(ia->typ) &&
              (aw_typ(aw, ia->op1) == SPF_IR_TYP_D32) == (ia->typ == SPF_IR_TYP_D32)
            : aw_wandeln_ist_kopie(aw, ia);
        wurzel = gleich ? quelle : wert;
    }
    aw->wurzel[wert] = wurzel;
    return wurzel;
}

static w32
aw_ist_vergleich(SPF_ir_op_e op)
{
    return op >= SPF_IR_OP_GLEICH && op <= SPF_IR_OP_GRÖSSER_GLEICH;
}

static w32
aw_ist_wirkungslos(SPF_ir_op_e op)
{
    switch (op)
    {
        case SPF_IR_OP_KONST_TEXT:
        case SPF_IR_OP_KONST_GANZ:
        case SPF_IR_OP_PARAMETER:
        case SPF_IR_OP_WANDELN:
        case SPF_IR_OP_NICHT:
        case SPF_IR_OP_BIT_NICHT:
        case SPF_IR_OP_BIT_UND:
        case SPF_IR_OP_BIT_ODER:
        case SPF_IR_OP_BIT_XOR:
        case SPF_IR_OP_GLOBAL_ADRESSE:
        case SPF_IR_OP_VTABLE_ADRESSE:
        case SPF_IR_OP_ROUTINE_ADRESSE:
        case SPF_IR_OP_ADRESSE_VERSATZ:
        case SPF_IR_OP_ADRESSE_INDEX:
        case SPF_IR_OP_UMGEBUNG_LADEN:
        case SPF_IR_OP_KONST_BÜNDEL:
        case SPF_IR_OP_BÜNDEL_ALLE:
        case SPF_IR_OP_BÜNDEL_BAHN_LESEN:
        case SPF_IR_OP_BÜNDEL_BAHN_SETZEN:
        case SPF_IR_OP_BÜNDEL_WÄHLEN:
        case SPF_IR_OP_BÜNDEL_BITS:
        case SPF_IR_OP_BÜNDEL_ORDNEN:
        case SPF_IR_OP_BÜNDEL_RECHNEN:
        case SPF_IR_OP_BÜNDEL_FÜGEN:
        case SPF_IR_OP_BÜNDEL_HÄLFTE:
        case SPF_IR_OP_PROZESSOR_KANN:
        case SPF_IR_OP_WÄHLEN:
            return true;
        default:
            return aw_ist_vergleich(op);
    }
}

w32
spf_x64_auswahl_konstante(const SPF_x64_auswahl_t* aw, g32 wert, g64* zahl)
{
    if (!aw_gültig(aw, wert) || aw->art[aw->wurzel[wert]] != SPF_X64_WERT_KONST_GANZ)
    {
        return false;
    }
    const SPF_ir_anweisung_t* ia = aw->herkunft[aw->wurzel[wert]];
    *zahl = ia->op == SPF_IR_OP_KONST_BOOL ? (ia->ganz_wert != 0) : ia->op == SPF_IR_OP_KONST_NICHTS ? 0 : ia->ganz_wert;
    return true;
}

// Fester Abstand einer Adressrechnung: ADRESSE_VERSATZ oder ADRESSE_INDEX mit konstantem Index
static w32
aw_fester_abstand(const SPF_x64_auswahl_t* aw, const SPF_ir_anweisung_t* ia, g64* abstand)
{
    if (ia->op == SPF_IR_OP_ADRESSE_VERSATZ)
    {
        *abstand = ia->ganz_wert;
        return aw_passt_in_32(ia->ganz_wert);
    }
    g64 index = 0;
    if (ia->op == SPF_IR_OP_ADRESSE_INDEX && spf_x64_auswahl_konstante(aw, ia->op2, &index) &&
        aw_passt_in_32(index) && aw_passt_in_32(ia->ganz_wert) && aw_passt_in_32(index * ia->ganz_wert))
    {
        *abstand = index * ia->ganz_wert;
        return true;
    }
    return false;
}

SPF_x64_adress_teile_t
spf_x64_auswahl_adresse(const SPF_x64_auswahl_t* aw, g32 wert)
{
    SPF_x64_adress_teile_t t = { .basis = wert, .index = SPF_IR_WERT_UNGÜLTIG, .skala = 1, .disp = 0 };
    while (aw_gültig(aw, t.basis))
    {
        n8 art = aw->art[aw->wurzel[t.basis]];
        const SPF_ir_anweisung_t* ia = aw->herkunft[aw->wurzel[t.basis]];
        if (art != SPF_X64_WERT_ADRESSE && (art != SPF_X64_WERT_RAHMEN || ia->op == SPF_IR_OP_ALLOKA))
        {
            break;
        }
        g64 abstand = 0;
        if (aw_fester_abstand(aw, ia, &abstand))
        {
            t.disp += (g32)abstand; // die Summe wurde beim Falten geprüft
        }
        else
        {
            t.index = ia->op2;
            t.skala = (g32)ia->ganz_wert;
        }
        t.basis = ia->op1;
    }
    return t;
}

void
spf_x64_auswahl_nutzung(const SPF_x64_auswahl_t* aw, g32 wert, SPF_x64_nutzung_fn melden, void* kontext)
{
    if (!aw_gültig(aw, wert))
    {
        return;
    }
    g32 wurzel = aw->wurzel[wert];
    switch ((SPF_x64_wert_art_e)aw->art[wurzel])
    {
        case SPF_X64_WERT_KONST_GANZ:
        case SPF_X64_WERT_KONST_DEZIMAL:
        case SPF_X64_WERT_RAHMEN:
            break;
        case SPF_X64_WERT_ADRESSE:
        {
            SPF_x64_adress_teile_t t = spf_x64_auswahl_adresse(aw, wurzel);
            spf_x64_auswahl_nutzung(aw, t.basis, melden, kontext);
            spf_x64_auswahl_nutzung(aw, t.index, melden, kontext);
        } break;
        case SPF_X64_WERT_BEDINGUNG:
            spf_x64_auswahl_nutzung(aw, aw->herkunft[wurzel]->op1, melden, kontext);
            spf_x64_auswahl_nutzung(aw, aw->herkunft[wurzel]->op2, melden, kontext);
            break;
        default:
            melden(kontext, wurzel);
            break;
    }
}

w32
spf_x64_auswahl_entfällt(const SPF_x64_auswahl_t* aw, const SPF_ir_anweisung_t* ia)
{
    return aw_gültig(aw, ia->ziel) &&
           (aw->wurzel[ia->ziel] != ia->ziel || aw->art[ia->ziel] != SPF_X64_WERT_EIGEN);
}

g32
spf_x64_auswahl_rückgabe_platz_von(const SPF_ir_routine_t* routine)
{
    return !routine->ist_fremd && routine->rückgabe_bytes > 0 && routine->rückgabe_bytes <= SPF_X64_RÜCKGABE_PLATZ
        ? (g32)routine->rückgabe_bytes : 0;
}

g32
spf_x64_auswahl_rückgabe_platz(const SPF_ir_modul_t* modul, const SPF_ir_anweisung_t* aufruf)
{
    if (aufruf->op == SPF_IR_OP_AUFRUF)
    {
        return spf_x64_auswahl_rückgabe_platz_von(bis_sf_element(&modul->routinen, (n64)aufruf->ganz_wert));
    }
    return aufruf->op == SPF_IR_OP_AUFRUF_INDIREKT && aufruf->ganz_hoch > 0 && aufruf->ganz_hoch <= SPF_X64_RÜCKGABE_PLATZ
        ? (g32)aufruf->ganz_hoch : 0;
}

// Die ALLOKA im Rahmen, deren Anfang `wert` ist
static const SPF_ir_anweisung_t*
aw_rahmen_alloka(const SPF_x64_auswahl_t* aw, g32 wert)
{
    const SPF_ir_anweisung_t* ia = aw_gültig(aw, wert) ? aw->herkunft[aw->wurzel[wert]] : NULL;
    return ia != NULL && ia->op == SPF_IR_OP_ALLOKA && aw->alloka_versatz[ia->ziel] >= 0 ? ia : NULL;
}

w32
spf_x64_auswahl_kopie_entfällt(const SPF_x64_auswahl_t* aw, const SPF_ir_anweisung_t* ia)
{
    const SPF_ir_anweisung_t* ziel = ia->op == SPF_IR_OP_KOPIEREN ? aw_rahmen_alloka(aw, ia->op1) : NULL;
    return ziel != NULL && aw_gültig(aw, ia->op2) &&
           aw->rückgabe_versatz[aw->wurzel[ia->op2]] == aw->alloka_versatz[ziel->ziel];
}

static const SPF_ir_anweisung_t*
aw_anfang_suchen(const SPF_x64_auswahl_t* aw, g32 wert)
{
    const SPF_ir_anweisung_t* ia = aw_gültig(aw, wert) ? aw->herkunft[wert] : NULL;
    while (ia != NULL && (ia->op == SPF_IR_OP_ADRESSE_VERSATZ || ia->op == SPF_IR_OP_KOPIE))
    {
        ia = aw_gültig(aw, ia->op1) ? aw->herkunft[ia->op1] : NULL;
    }
    return ia;
}

w32
spf_x64_auswahl_kopiert_direkt(const SPF_x64_auswahl_t* aw, const SPF_ir_anweisung_t* ia)
{
    if (ia->ganz_wert <= SPF_X64_KOPIEREN_DIREKT || ia->ganz_wert > SPF_X64_KOPIEREN_GETRENNT)
    {
        return ia->ganz_wert <= SPF_X64_KOPIEREN_DIREKT;
    }
    const SPF_ir_anweisung_t* ziel = aw_anfang_suchen(aw, ia->op1);
    const SPF_ir_anweisung_t* quelle = aw_anfang_suchen(aw, ia->op2);
    return ziel != quelle && ((ziel != NULL && ziel->op == SPF_IR_OP_ALLOKA) || (quelle != NULL && quelle->op == SPF_IR_OP_ALLOKA));
}

// Wie oft ein Wert auf welche Weise gelesen wird (je Wurzel)
typedef struct AW_nutzung_t
{
    g32 adresse;          // als Adresse, ein Index ist erlaubt
    g32 adresse_einfach;  // als Adresse ohne Index
    g32 bedingung;        // am Sprung eines Blocks
    g32 bedingung_block;
    g32 disp_min;         // Abstände, die schon auf dem Weg zum Speicherbefehl liegen
    g32 disp_max;
} AW_nutzung_t;

static void
aw_zählen(SPF_x64_auswahl_t* aw, g32 wert)
{
    if (aw_gültig(aw, wert))
    {
        aw->nutzungen[aw->wurzel[wert]] += 1;
    }
}

// Ein Verbraucher in `block` liest `wert` als Bedingung. Lesen ihn mehrere Blöcke, gilt keiner davon
static void
aw_bedingung_merken(const SPF_x64_auswahl_t* aw, AW_nutzung_t* nutz, g32 wert, g32 block)
{
    if (aw_gültig(aw, wert))
    {
        AW_nutzung_t* n = &nutz[aw->wurzel[wert]];
        n->bedingung_block = n->bedingung == 0 || n->bedingung_block == block ? block : -1;
        n->bedingung += 1;
    }
}

// Entscheidet am Ort der Berechnung; alle Benutzer sind dann schon gesehen, sonst passt die Anzahl nicht
static void
aw_falten(SPF_x64_auswahl_t* aw, AW_nutzung_t* nutz, const SPF_ir_anweisung_t* ia, g32 block, w32 direkt_vor_sprung)
{
    g32 v = ia->ziel;
    AW_nutzung_t* n = &nutz[v];
    g32 gesamt = aw->nutzungen[v];
    if (gesamt == 0)
    {
        if (aw_ist_wirkungslos(ia->op) && !spf_ir_typ_ist_128(ia->typ))
        {
            aw->art[v] = SPF_X64_WERT_TOT;
        }
        return;
    }

    if (ia->op == SPF_IR_OP_ADRESSE_VERSATZ || ia->op == SPF_IR_OP_ADRESSE_INDEX)
    {
        if (n->adresse + n->adresse_einfach != gesamt || !aw_gültig(aw, ia->op1))
        {
            return;
        }
        AW_nutzung_t* basis = &nutz[aw->wurzel[ia->op1]];
        g64 abstand = 0;
        // Liegt die Basis im Rahmen, steht ihr eigener Abstand schon fest
        g64 vorab = aw->art[aw->wurzel[ia->op1]] == SPF_X64_WERT_RAHMEN ? spf_x64_auswahl_adresse(aw, ia->op1).disp : 0;
        if (!aw_abstand_passt(vorab + n->disp_min) || !aw_abstand_passt(vorab + n->disp_max))
        {
            return;
        }
        g32 mit_index = n->adresse;
        g32 ohne_index = n->adresse_einfach;
        if (aw_fester_abstand(aw, ia, &abstand))
        {
            if (!aw_abstand_passt(vorab + abstand + n->disp_min) || !aw_abstand_passt(vorab + abstand + n->disp_max))
            {
                return;
            }
        }
        else
        {
            // Der Index lebt bis zum letzten Benutzer weiter, daher höchstens Lesen und Zurückschreiben
            w32 skala = ia->ganz_wert == 1 || ia->ganz_wert == 2 || ia->ganz_wert == 4 || ia->ganz_wert == 8;
            if (ohne_index > 0 || gesamt > 2 || !skala || ia->op != SPF_IR_OP_ADRESSE_INDEX)
            {
                return;
            }
            ohne_index = mit_index;
            mit_index = 0;
        }
        aw->art[v] = SPF_X64_WERT_ADRESSE;
        aw->nutzungen[aw->wurzel[ia->op1]] += gesamt - 1;
        basis->adresse += mit_index;
        basis->adresse_einfach += ohne_index;
        g32 min = (g32)abstand + n->disp_min;
        g32 max = (g32)abstand + n->disp_max;
        basis->disp_min = min < basis->disp_min ? min : basis->disp_min;
        basis->disp_max = max > basis->disp_max ? max : basis->disp_max;
        return;
    }

    // Ein geladener Bool nur ohne Befehl dazwischen, der den Speicher ändern könnte. Wählen mehrere WÄHLEN nach derselben
    // Bedingung, vergleicht jedes selbst: Das ist kürzer als ein Bool in einem Register
    w32 geladen = ia->op == SPF_IR_OP_LADEN && ia->typ == SPF_IR_TYP_BOOL && direkt_vor_sprung;
    if ((geladen || ia->op == SPF_IR_OP_NICHT || aw_ist_vergleich(ia->op)) && gesamt == n->bedingung &&
        n->bedingung_block == block && !spf_ir_typ_ist_128(aw_typ(aw, ia->op1)))
    {
        aw->art[v] = SPF_X64_WERT_BEDINGUNG;
        if (ia->op == SPF_IR_OP_NICHT)
        {
            aw_bedingung_merken(aw, nutz, ia->op1, block);
        }
    }
}

// Wie tief jeder Block in Schleifen steckt. Eine Tiefensuche findet die Rücksprünge; zu jedem gehört, was von
// seinem Ausgang rückwärts erreichbar ist, ohne durch den Kopf zu gehen. Mehrere Rücksprünge zu einem Kopf
// sind eine Schleife. Jeder Block auf irgendeinem Kreis kommt so auf mindestens 1
static void
aw_schleifen_messen(BIS_speicher_t* speicher, SPF_x64_auswahl_t* aw)
{
    n64 anzahl = bis_sf_anzahl(&aw->routine->blöcke);
    aw->schleifentiefe = (n8*)speicher->Anfordern(speicher, (g64)anzahl + 1);
    memset(aw->schleifentiefe, 0, (size_t)anzahl + 1);
    aw->innerste_schleife = (g32*)speicher->Anfordern(speicher, ((g64)anzahl + 1) * (g64)sizeof(g32));
    memset(aw->innerste_schleife, 0xFF, ((size_t)anzahl + 1) * sizeof(g32));
    if (anzahl < 2)
    {
        // Der einzige Block kann nur in sich selbst springen
        for (n64 i = 0; anzahl == 1 && i < bis_sf_anzahl(&bis_sf_element(&aw->routine->blöcke, 0)->nachfolger); ++i)
        {
            aw->schleifentiefe[0] = 1;
            aw->innerste_schleife[0] = 0;
        }
        return;
    }

    typedef struct { g32 ende; g32 kopf; } AW_rücksprung_t;
    BIS_SegmentFeld(AW_rücksprung_t) rücksprünge;
    bis_sf_init(&rücksprünge);
    n8* zustand = (n8*)speicher->Anfordern(speicher, (g64)anzahl); // 0 neu, 1 auf dem Weg, 2 fertig
    g32* weg = (g32*)speicher->Anfordern(speicher, (g64)anzahl * (g64)sizeof(g32));
    g32* nächster = (g32*)speicher->Anfordern(speicher, (g64)anzahl * (g64)sizeof(g32));
    memset(zustand, 0, (size_t)anzahl);
    memset(nächster, 0, (size_t)anzahl * sizeof(g32));
    n64 kanten = 0;
    g32 tiefe = 1;
    weg[0] = 0;
    zustand[0] = 1;
    while (tiefe > 0)
    {
        g32 b = weg[tiefe - 1];
        const SPF_ir_block_t* block = bis_sf_element(&aw->routine->blöcke, (n64)b);
        if ((n64)nächster[b] >= bis_sf_anzahl(&block->nachfolger))
        {
            zustand[b] = 2;
            tiefe -= 1;
            continue;
        }
        g32 nach = bis_sf_wert(&block->nachfolger, (n64)nächster[b]);
        nächster[b] += 1;
        if (nach < 0 || (n64)nach >= anzahl)
        {
            continue;
        }
        kanten += 1;
        if (zustand[nach] == 1)
        {
            bis_sf_hinzufügen(speicher, &rücksprünge, ((AW_rücksprung_t){ .ende = b, .kopf = nach }));
        }
        else if (zustand[nach] == 0)
        {
            zustand[nach] = 1;
            weg[tiefe++] = nach;
        }
    }
    n64 rück_anzahl = bis_sf_anzahl(&rücksprünge);
    if (rück_anzahl == 0)
    {
        return;
    }

    // Vorgänger hintereinander in einer Liste; `ab[b]` ist der Anfang derer von b
    g32* ab = (g32*)speicher->Anfordern(speicher, ((g64)anzahl + 1) * (g64)sizeof(g32));
    g32* von = (g32*)speicher->Anfordern(speicher, ((g64)kanten + 1) * (g64)sizeof(g32));
    memset(ab, 0, ((size_t)anzahl + 1) * sizeof(g32));
    for (g32 lauf = 0; lauf < 2; ++lauf)
    {
        for (n64 b = 0; b < anzahl; ++b)
        {
            const SPF_ir_block_t* block = bis_sf_element(&aw->routine->blöcke, b);
            for (n64 k = 0; zustand[b] != 0 && k < bis_sf_anzahl(&block->nachfolger); ++k)
            {
                g32 nach = bis_sf_wert(&block->nachfolger, k);
                if (nach < 0 || (n64)nach >= anzahl) continue;
                if (lauf == 0) ab[nach] += 1;
                else           von[--ab[nach]] = (g32)b;
            }
        }
        for (n64 b = 1; lauf == 0 && b <= anzahl; ++b)
        {
            ab[b] += ab[b - 1]; // Ende der Liste; der zweite Lauf füllt von hinten
        }
    }

    g32* gesehen = nächster; // Nummer der letzten Schleife + 1
    n8* ist_kopf = zustand;  // ab hier: 1 am Kopf einer Schleife
    memset(ist_kopf, 0, (size_t)anzahl);
    for (n64 i = 0; i < rück_anzahl; ++i)
    {
        ist_kopf[bis_sf_element(&rücksprünge, i)->kopf] = 1;
    }
    g32* glieder = (g32*)speicher->Anfordern(speicher, (g64)anzahl * (g64)sizeof(g32));
    memset(gesehen, 0, (size_t)anzahl * sizeof(g32));
    for (n64 i = 0; i < rück_anzahl; ++i)
    {
        g32 kopf = bis_sf_element(&rücksprünge, i)->kopf;
        g32 nummer = (g32)i + 1;
        g32 offen = 0;
        if (kopf < 0)
        {
            continue; // gehört zu einer früheren Schleife
        }
        gesehen[kopf] = nummer;
        for (n64 k = i; k < rück_anzahl; ++k)
        {
            AW_rücksprung_t* rück = bis_sf_element(&rücksprünge, k);
            if (rück->kopf != kopf) continue;
            if (gesehen[rück->ende] != nummer)
            {
                gesehen[rück->ende] = nummer;
                weg[offen++] = rück->ende;
            }
            rück->kopf = -1;
        }
        aw->schleifentiefe[kopf] += aw->schleifentiefe[kopf] < 255 ? 1 : 0;
        g32 glied_anzahl = 0;
        w32 ist_innerste = true;
        glieder[glied_anzahl++] = kopf;
        while (offen > 0)
        {
            g32 b = weg[--offen];
            glieder[glied_anzahl++] = b;
            ist_innerste = ist_innerste && !ist_kopf[b];
            aw->schleifentiefe[b] += aw->schleifentiefe[b] < 255 ? 1 : 0;
            for (g32 k = ab[b]; k < ab[b + 1]; ++k)
            {
                if (gesehen[von[k]] != nummer)
                {
                    gesehen[von[k]] = nummer;
                    weg[offen++] = von[k];
                }
            }
        }
        for (g32 k = 0; ist_innerste && k < glied_anzahl; ++k)
        {
            aw->innerste_schleife[glieder[k]] = kopf;
        }
    }
}

#define AW_RÜCKGABE     1 // der Wert kann die Rückgabe sein
#define AW_AUS_DER_HAND 2 // andere kennen die Adresse: gespeichert, übergeben oder über eine Blockgrenze gereicht

static w32
aw_ist_adresse(const SPF_x64_auswahl_t* aw, g32 wert)
{
    SPF_ir_typ_e typ = aw_typ(aw, wert);
    return typ == SPF_IR_TYP_ZEIGER || typ == SPF_IR_TYP_TEXT;
}

// Setzt `merkmal` für einen Zeiger und liefert, ob das neu war
static w32
aw_merken(const SPF_x64_auswahl_t* aw, n8* merkmale, g32 wert, n8 merkmal)
{
    if (!aw_gültig(aw, wert) || !aw_ist_adresse(aw, wert) || (merkmale[wert] & merkmal) == merkmal)
    {
        return false;
    }
    merkmale[wert] |= merkmal;
    return true;
}

static w32
aw_argumente_merken(const SPF_x64_auswahl_t* aw, n8* merkmale, g32 start, g32 anzahl, n8 merkmal)
{
    w32 erg = false;
    for (g32 k = 0; k < anzahl; ++k)
    {
        erg |= aw_merken(aw, merkmale, bis_sf_wert(&aw->routine->aufruf_argumente, (n64)(start + k)), merkmal);
    }
    return erg;
}

// Die Argumente eines Sprungs übernehmen das Merkmal der Blockparameter, an die sie gehen
static w32
aw_sprung_merken(const SPF_x64_auswahl_t* aw, n8* merkmale, g32 block, g32 start, g32 anzahl)
{
    if (block < 0 || (n64)block >= bis_sf_anzahl(&aw->routine->blöcke))
    {
        return false;
    }
    const SPF_ir_block_t* b = bis_sf_element(&aw->routine->blöcke, (n64)block);
    w32 erg = false;
    for (g32 k = 0; k < anzahl && (n64)k < bis_sf_anzahl(&b->parameter); ++k)
    {
        g32 parameter = bis_sf_wert(&b->parameter, (n64)k);
        if (aw_gültig(aw, parameter) && (merkmale[parameter] & AW_RÜCKGABE) != 0)
        {
            erg |= aw_argumente_merken(aw, merkmale, start + k, 1, AW_RÜCKGABE);
        }
    }
    return erg;
}

// Welche Adressen im Rahmen kann die Routine zurückgeben? Ohne Platz beim Aufrufer (SPF_X64_RÜCKGABE_PLATZ) gehen
// Verbunde als Adresse zurück, und er kopiert sie erst, wenn der Rahmen schon frei ist; dann kann ihn jeder Aufruf und
// unter Linux jedes Signal überschreiben. Ein Platz in der Arena hält bis zur nächsten ALLOKA. NULL: keine
static n8*
aw_rückgaben_suchen(BIS_speicher_t* speicher, const SPF_x64_auswahl_t* aw)
{
    if (spf_x64_auswahl_rückgabe_platz_von(aw->routine) > 0)
    {
        return NULL;
    }
    n8* erg = (n8*)speicher->Anfordern(speicher, (g64)aw->wert_anzahl + 1);
    memset(erg, 0, (size_t)aw->wert_anzahl + 1);
    w32 neu = false;
    for (n64 bi = 0; bi < bis_sf_anzahl(&aw->routine->blöcke); ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&aw->routine->blöcke, bi);
        const SPF_ir_anweisung_t* ia = bis_sf_anzahl(&b->anweisungen) > 0 ? bis_sf_letztes(&b->anweisungen) : NULL;
        if (ia != NULL && ia->op == SPF_IR_OP_RÜCKGABE)
        {
            neu |= aw_merken(aw, erg, ia->op1, AW_RÜCKGABE);
            neu |= aw_argumente_merken(aw, erg, ia->arg_start, ia->arg_anzahl, AW_RÜCKGABE);
        }
    }
    if (!neu)
    {
        return NULL;
    }
    w32 fremd = false; // die Rückgabe kommt aus einem Aufruf oder dem Speicher und kann jede bekannte Adresse sein
    while (neu)
    {
        neu = false;
        // Rückwärts, weil Werte meist vor ihrer Nutzung entstehen
        for (n64 bi = bis_sf_anzahl(&aw->routine->blöcke); bi-- > 0;)
        {
            const SPF_ir_block_t* b = bis_sf_element(&aw->routine->blöcke, bi);
            for (n64 ai = bis_sf_anzahl(&b->anweisungen); ai-- > 0;)
            {
                const SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
                n8 merkmal = aw_gültig(aw, ia->ziel) ? erg[ia->ziel] : 0;
                switch (ia->op)
                {
                    case SPF_IR_OP_ALLOKA:
                    case SPF_IR_OP_PARAMETER:
                    case SPF_IR_OP_KONST_TEXT:
                    case SPF_IR_OP_KONST_NICHTS:
                    case SPF_IR_OP_GLOBAL_ADRESSE:
                    case SPF_IR_OP_VTABLE_ADRESSE:
                    case SPF_IR_OP_ROUTINE_ADRESSE:
                    case SPF_IR_OP_RÜCKRUF_ADRESSE:
                    case SPF_IR_OP_RÜCKGABE:
                    case SPF_IR_OP_NULLEN:
                    case SPF_IR_OP_KOPIEREN:
                    case SPF_IR_OP_SPEICHER_KOPIEREN:
                    case SPF_IR_OP_SPEICHER_SETZEN:
                    case SPF_IR_OP_SPEICHER_VERGLEICHEN:
                    case SPF_IR_OP_TEXT_VERGLEICHEN:
                        break;
                    case SPF_IR_OP_ADRESSE_VERSATZ:
                    case SPF_IR_OP_ADRESSE_INDEX:
                    case SPF_IR_OP_KOPIE:
                        neu |= merkmal != 0 && aw_merken(aw, erg, ia->op1, merkmal);
                        break;
                    case SPF_IR_OP_LADEN:
                        fremd |= (merkmal & AW_RÜCKGABE) != 0;
                        break;
                    case SPF_IR_OP_SPEICHERN:
                        neu |= aw_merken(aw, erg, ia->op2, AW_AUS_DER_HAND);
                        break;
                    case SPF_IR_OP_SPRUNG:
                    case SPF_IR_OP_VERZWEIGUNG:
                        neu |= aw_sprung_merken(aw, erg, ia->block_dann, ia->arg_start, ia->arg_anzahl);
                        neu |= aw_argumente_merken(aw, erg, ia->arg_start, ia->arg_anzahl, AW_AUS_DER_HAND);
                        if (ia->op == SPF_IR_OP_VERZWEIGUNG)
                        {
                            neu |= aw_sprung_merken(
                                aw, erg, ia->block_sonst, ia->sonst_arg_start, ia->sonst_arg_anzahl);
                            neu |= aw_argumente_merken(
                                aw, erg, ia->sonst_arg_start, ia->sonst_arg_anzahl, AW_AUS_DER_HAND);
                        }
                        break;
                    default:
                        fremd |= (merkmal & AW_RÜCKGABE) != 0;
                        neu |= aw_merken(aw, erg, ia->op1, AW_AUS_DER_HAND);
                        neu |= aw_merken(aw, erg, ia->op2, AW_AUS_DER_HAND);
                        neu |= aw_argumente_merken(aw, erg, ia->arg_start, ia->arg_anzahl, AW_AUS_DER_HAND);
                        break;
                }
            }
        }
    }
    for (g32 v = 0; v < aw->wert_anzahl; ++v)
    {
        erg[v] = (erg[v] & AW_RÜCKGABE) != 0 || (fremd && (erg[v] & AW_AUS_DER_HAND) != 0) ? 1 : 0;
    }
    return erg;
}

// Verteilt die ALLOKA auf Rahmen und Arena. In einer Schleife liefe sie mehrfach und bekäme jedes Mal neuen
// Speicher; solche bleiben in der Arena, ebenso alle, die die Routine zurückgeben kann
static void
aw_alloka_verteilen(BIS_speicher_t* speicher, SPF_x64_auswahl_t* aw, const n8* zurückgegeben)
{
    aw->alloka_versatz = (g32*)speicher->Anfordern(speicher, (g64)(aw->wert_anzahl + 1) * (g64)sizeof(g32));
    aw->alloka_nullen = (n8*)speicher->Anfordern(speicher, (g64)aw->wert_anzahl + 1);
    memset(aw->alloka_versatz, 0xFF, (size_t)(aw->wert_anzahl + 1) * sizeof(g32));
    memset(aw->alloka_nullen, 1, (size_t)aw->wert_anzahl + 1);
    for (n64 bi = 0; bi < bis_sf_anzahl(&aw->routine->blöcke); ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&aw->routine->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
            if (ia->op != SPF_IR_OP_ALLOKA)
            {
                continue;
            }
            g64 größe = ia->ganz_wert > 0 ? ia->ganz_wert : 8;
            if (!aw_gültig(aw, ia->ziel) || aw->schleifentiefe[bi] > 0 ||
                (zurückgegeben != NULL && zurückgegeben[ia->ziel]) ||
                größe > SPF_X64_RAHMEN_ALLOKA - aw->rahmen_bytes)
            {
                aw->hat_arena_alloka = true;
                continue;
            }
            aw->alloka_versatz[ia->ziel] = aw->rahmen_bytes;
            aw->rahmen_bytes += ((g32)größe + 7) / 8 * 8;
        }
    }
}

// Gibt jedem Aufruf, der einen Verbund liefert, dafür einen Platz im Rahmen. Meist kopiert der nächste Befehl das
// Ergebnis in eine eigene ALLOKA; dann schreibt die Routine gleich dorthin. Das darf sie, weil sie erst beim Beenden
// schreibt und danach nichts mehr liest
static void
aw_rückgaben_verteilen(BIS_speicher_t* speicher, SPF_x64_auswahl_t* aw, const n8* zurückgegeben)
{
    aw->rückgabe_versatz = (g32*)speicher->Anfordern(speicher, (g64)(aw->wert_anzahl + 1) * (g64)sizeof(g32));
    aw->rückgabe_arena = (n8*)speicher->Anfordern(speicher, (g64)aw->wert_anzahl + 1);
    memset(aw->rückgabe_versatz, 0xFF, (size_t)(aw->wert_anzahl + 1) * sizeof(g32));
    memset(aw->rückgabe_arena, 0, (size_t)aw->wert_anzahl + 1);
    aw->rückgabe_geteilt = -1;
    for (n64 bi = 0; bi < bis_sf_anzahl(&aw->routine->blöcke); ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&aw->routine->blöcke, bi);
        n64 anzahl = bis_sf_anzahl(&b->anweisungen);
        for (n64 ai = 0; ai < anzahl; ++ai)
        {
            const SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
            g32 bytes = spf_x64_auswahl_rückgabe_platz(aw->modul, ia);
            if (bytes == 0)
            {
                continue;
            }
            const SPF_ir_anweisung_t* danach = ai + 1 < anzahl ? bis_sf_element(&b->anweisungen, ai + 1) : NULL;
            w32 gelesen = aw_gültig(aw, ia->ziel) && aw->nutzungen[ia->ziel] > 0;
            w32 gleich_kopiert = gelesen && aw->nutzungen[ia->ziel] == 1 && danach != NULL &&
                danach->op == SPF_IR_OP_KOPIEREN && danach->op2 == ia->ziel;
            const SPF_ir_anweisung_t* alloka = gleich_kopiert ? aw_rahmen_alloka(aw, danach->op1) : NULL;
            if (alloka != NULL && alloka->ganz_wert == bytes && danach->ganz_wert == bytes)
            {
                aw->rückgabe_versatz[ia->ziel] = aw->alloka_versatz[alloka->ziel];
                continue;
            }
            if (!gelesen || gleich_kopiert)
            {
                if (aw->rückgabe_geteilt < 0)
                {
                    aw->rückgabe_geteilt = aw->rahmen_bytes;
                    aw->rahmen_bytes += SPF_X64_RÜCKGABE_PLATZ;
                }
                if (gelesen)
                {
                    aw->rückgabe_versatz[ia->ziel] = aw->rückgabe_geteilt;
                }
                continue;
            }
            aw->rückgabe_versatz[ia->ziel] = aw->rahmen_bytes;
            aw->rahmen_bytes += (bytes + 7) / 8 * 8;
            if (zurückgegeben != NULL && zurückgegeben[ia->ziel])
            {
                aw->rückgabe_arena[ia->ziel] = 1;
                aw->hat_arena_alloka = true;
            }
        }
    }
}

typedef struct AW_schreibspur_t
{
    n64 bytes[SPF_X64_RAHMEN_ALLOKA / 64]; // schon beschriebene Bytes
    g64 größe;
    g64 offen;
} AW_schreibspur_t;

static void
aw_spur_schreiben(AW_schreibspur_t* spur, g64 von, g64 anzahl)
{
    for (g64 i = von; i < von + anzahl && i < spur->größe; ++i)
    {
        n64 bit = 1ULL << ((n64)i & 63);
        spur->offen -= i >= 0 && (spur->bytes[i >> 6] & bit) == 0 ? 1 : 0;
        if (i >= 0) spur->bytes[i >> 6] |= bit;
    }
}

// Ob ein Operand in den Platz von `alloka` zeigt; `versatz` ist dann sein fester Abstand oder -1
static w32
aw_zeigt_auf(const SPF_x64_auswahl_t* aw, g32 wert, g32 alloka, g64* versatz)
{
    *versatz = -1;
    if (!aw_gültig(aw, wert))
    {
        return false;
    }
    SPF_x64_adress_teile_t t = spf_x64_auswahl_adresse(aw, wert);
    if (!aw_gültig(aw, t.basis) || aw->wurzel[t.basis] != alloka)
    {
        return false;
    }
    *versatz = t.index == SPF_IR_WERT_UNGÜLTIG && t.disp >= 0 ? t.disp : -1;
    return true;
}

// Muss die ALLOKA nullen? Nein, wenn der Rest ihres Blocks jedes Byte beschreibt, bevor die Adresse irgendwo
// anders hingeht als in Schreibbefehle
static w32
aw_muss_nullen(const SPF_x64_auswahl_t* aw, const SPF_ir_block_t* b, n64 ai)
{
    const SPF_ir_anweisung_t* alloka = bis_sf_element(&b->anweisungen, ai);
    g32 v = alloka->ziel;
    AW_schreibspur_t spur;
    spur.größe = alloka->ganz_wert > 0 ? alloka->ganz_wert : 8;
    spur.offen = spur.größe;
    memset(spur.bytes, 0, (size_t)((spur.größe + 63) / 64) * sizeof(n64));
    n64 ende = bis_sf_anzahl(&b->anweisungen);
    ende = ende - ai > 64 ? ai + 64 : ende; // weiter weg lohnt die Suche nicht
    for (n64 i = ai + 1; i < ende && spur.offen > 0; ++i)
    {
        const SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, i);
        // Gefaltete Adressen zählen erst bei ihrem Benutzer; ein gefaltetes Laden vor dem Sprung liest dagegen wirklich
        if (spf_x64_auswahl_entfällt(aw, ia) && aw->art[aw->wurzel[ia->ziel]] != SPF_X64_WERT_BEDINGUNG)
        {
            continue;
        }
        g64 ziel = -1;
        g64 egal = -1;
        w32 op1 = aw_zeigt_auf(aw, ia->op1, v, &ziel);
        w32 op2 = aw_zeigt_auf(aw, ia->op2, v, &egal);
        w32 schreibt = op1 && !op2 && ziel >= 0;
        if (schreibt && ia->op == SPF_IR_OP_SPEICHERN)
        {
            aw_spur_schreiben(&spur, ziel, spf_ir_typ_byte_größe(ia->typ));
            continue;
        }
        if (schreibt && (ia->op == SPF_IR_OP_KOPIEREN || ia->op == SPF_IR_OP_NULLEN))
        {
            aw_spur_schreiben(&spur, ziel, ia->ganz_wert);
            continue;
        }
        if (op1 || op2)
        {
            return true;
        }
        for (g32 k = 0; k < ia->arg_anzahl; ++k)
        {
            if (aw_zeigt_auf(aw, bis_sf_wert(&aw->routine->aufruf_argumente, (n64)(ia->arg_start + k)), v, &egal))
            {
                return true;
            }
        }
        for (g32 k = 0; ia->op == SPF_IR_OP_VERZWEIGUNG && k < ia->sonst_arg_anzahl; ++k)
        {
            if (aw_zeigt_auf(aw, bis_sf_wert(&aw->routine->aufruf_argumente, (n64)(ia->sonst_arg_start + k)), v, &egal))
            {
                return true;
            }
        }
    }
    return spur.offen > 0;
}

// --- Nullen über Blockgrenzen hinweg ---
//
// Nach dem Einbetten stehen alle ALLOKA im Einstieg, beschrieben werden sie erst viel später. Hier zählt jeder Weg: Ist
// jedes Byte beschrieben, bevor es jemand liest oder die Adresse weitergeht, braucht der Platz keine Nullen.

enum
{
    AW_MAX_WEGE_BYTES = 64,     // ein Bit je Byte
    AW_MAX_WEGE_SCHRITTE = 4096, // besuchte Blöcke je Platz; danach wird genullt
};

typedef struct AW_zugriff_t
{
    n64 bytes;
    g32 block;
    g32 nächster;   // Zugriff auf denselben Platz in Reihenfolge der Anweisungen, sonst -1
    w32 schreibt;
} AW_zugriff_t;

typedef struct AW_wege_t
{
    const SPF_x64_auswahl_t* aw;
    BIS_speicher_t* speicher;
    BIS_SegmentFeld(AW_zugriff_t) zugriffe;
    g32* erster;    // [Werte] Zugriff auf diese ALLOKA, sonst -1
    g32* letzter;
    g32* im_block;  // [Blöcke] erster Zugriff des untersuchten Platzes
    n64* belegt;    // [Blöcke] am Anfang auf jedem Weg beschriebene Bytes
    n8* besucht;
    n8* wartet;
    g32* offen;
} AW_wege_t;

static n64
aw_bytes_maske(g64 von, g64 anzahl)
{
    n64 maske = anzahl >= AW_MAX_WEGE_BYTES ? ~0ULL : (1ULL << anzahl) - 1;
    return maske << von;
}

// `bytes` < 0: Die Adresse geht weiter, und der Empfänger kann alles lesen
static void
aw_zugriff_merken(AW_wege_t* wege, g32 wert, g32 block, g64 bytes, w32 schreibt)
{
    const SPF_x64_auswahl_t* aw = wege->aw;
    if (!aw_gültig(aw, wert))
    {
        return;
    }
    SPF_x64_adress_teile_t t = spf_x64_auswahl_adresse(aw, wert);
    g32 alloka = aw_gültig(aw, t.basis) ? aw->wurzel[t.basis] : -1;
    const SPF_ir_anweisung_t* ia = alloka >= 0 ? aw->herkunft[alloka] : NULL;
    if (ia == NULL || ia->op != SPF_IR_OP_ALLOKA || ia->ganz_wert <= 0 || ia->ganz_wert > AW_MAX_WEGE_BYTES)
    {
        return;
    }
    w32 bekannt = bytes >= 0 && t.index == SPF_IR_WERT_UNGÜLTIG && t.disp >= 0 && t.disp + bytes <= ia->ganz_wert;
    if (bytes == 0 || (schreibt && !bekannt))
    {
        return; // wohin geschrieben wird, ist offen: zählt nicht als beschrieben
    }
    AW_zugriff_t z = {
        .bytes = bekannt ? aw_bytes_maske(t.disp, bytes) : aw_bytes_maske(0, ia->ganz_wert),
        .block = block,
        .nächster = -1,
        .schreibt = schreibt,
    };
    g32 nummer = (g32)bis_sf_anzahl(&wege->zugriffe);
    bis_sf_hinzufügen(wege->speicher, &wege->zugriffe, z);
    if (wege->letzter[alloka] >= 0)
    {
        bis_sf_element(&wege->zugriffe, (n64)wege->letzter[alloka])->nächster = nummer;
    }
    else
    {
        wege->erster[alloka] = nummer;
    }
    wege->letzter[alloka] = nummer;
}

static void
aw_zugriffe_sammeln(AW_wege_t* wege)
{
    const SPF_x64_auswahl_t* aw = wege->aw;
    for (n64 bi = 0; bi < bis_sf_anzahl(&aw->routine->blöcke); ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&aw->routine->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
            g32 block = (g32)bi;
            if (spf_x64_auswahl_entfällt(aw, ia) && aw->art[aw->wurzel[ia->ziel]] != SPF_X64_WERT_BEDINGUNG)
            {
                continue; // gefaltete Adressen zählen bei ihrem Benutzer
            }
            switch (ia->op)
            {
                case SPF_IR_OP_LADEN:
                    aw_zugriff_merken(wege, ia->op1, block, spf_ir_typ_byte_größe(ia->typ), false);
                    continue;
                case SPF_IR_OP_SPEICHERN:
                    aw_zugriff_merken(wege, ia->op2, block, -1, false);
                    aw_zugriff_merken(wege, ia->op1, block, spf_ir_typ_byte_größe(ia->typ), true);
                    continue;
                case SPF_IR_OP_KOPIEREN:
                    aw_zugriff_merken(wege, ia->op2, block, ia->ganz_wert, false);
                    aw_zugriff_merken(wege, ia->op1, block, ia->ganz_wert, true);
                    continue;
                case SPF_IR_OP_NULLEN:
                    aw_zugriff_merken(wege, ia->op1, block, ia->ganz_wert, true);
                    continue;
                default:
                    break;
            }
            aw_zugriff_merken(wege, ia->op1, block, -1, false);
            aw_zugriff_merken(wege, ia->op2, block, -1, false);
            for (g32 k = 0; k < ia->arg_anzahl; ++k)
            {
                aw_zugriff_merken(wege, bis_sf_wert(&aw->routine->aufruf_argumente, (n64)(ia->arg_start + k)), block, -1, false);
            }
            for (g32 k = 0; ia->op == SPF_IR_OP_VERZWEIGUNG && k < ia->sonst_arg_anzahl; ++k)
            {
                aw_zugriff_merken(wege, bis_sf_wert(&aw->routine->aufruf_argumente, (n64)(ia->sonst_arg_start + k)), block, -1, false);
            }
        }
    }
}

static void
aw_wege_anlegen(BIS_speicher_t* speicher, AW_wege_t* wege, const SPF_x64_auswahl_t* aw)
{
    g64 blöcke = (g64)bis_sf_anzahl(&aw->routine->blöcke) + 1;
    g64 werte = (g64)aw->wert_anzahl + 1;
    *wege = (AW_wege_t){ .aw = aw, .speicher = speicher };
    bis_sf_init(&wege->zugriffe);
    wege->erster = (g32*)speicher->Anfordern(speicher, werte * (g64)sizeof(g32));
    wege->letzter = (g32*)speicher->Anfordern(speicher, werte * (g64)sizeof(g32));
    wege->im_block = (g32*)speicher->Anfordern(speicher, blöcke * (g64)sizeof(g32));
    wege->belegt = (n64*)speicher->Anfordern(speicher, blöcke * (g64)sizeof(n64));
    wege->besucht = (n8*)speicher->Anfordern(speicher, blöcke);
    wege->wartet = (n8*)speicher->Anfordern(speicher, blöcke);
    wege->offen = (g32*)speicher->Anfordern(speicher, blöcke * (g64)sizeof(g32));
    memset(wege->erster, 0xFF, (size_t)werte * sizeof(g32));
    memset(wege->letzter, 0xFF, (size_t)werte * sizeof(g32));
    memset(wege->im_block, 0xFF, (size_t)blöcke * sizeof(g32));
    aw_zugriffe_sammeln(wege);
}

static w32
aw_liest_ungeschriebenes(AW_wege_t* wege, const SPF_ir_anweisung_t* alloka, g32 start)
{
    const SPF_ir_routine_t* r = wege->aw->routine;
    memset(wege->besucht, 0, (size_t)bis_sf_anzahl(&r->blöcke));
    memset(wege->wartet, 0, (size_t)bis_sf_anzahl(&r->blöcke));
    n64 alle = aw_bytes_maske(0, alloka->ganz_wert);
    g32 offen = 0;
    g32 schritte = 0;
    wege->belegt[start] = 0;
    wege->besucht[start] = 1;
    wege->offen[offen++] = start;
    while (offen > 0)
    {
        g32 block = wege->offen[--offen];
        wege->wartet[block] = 0;
        if (++schritte > AW_MAX_WEGE_SCHRITTE)
        {
            return true;
        }
        n64 belegt = wege->belegt[block];
        for (g32 i = wege->im_block[block]; i >= 0 && belegt != alle;)
        {
            const AW_zugriff_t* z = bis_sf_element(&wege->zugriffe, (n64)i);
            if (z->block != block)
            {
                break;
            }
            if (!z->schreibt && (z->bytes & ~belegt) != 0)
            {
                return true;
            }
            belegt |= z->schreibt ? z->bytes : 0;
            i = z->nächster;
        }
        if (belegt == alle)
        {
            continue; // auf diesem Weg steht ab hier überall etwas
        }
        const SPF_ir_anweisung_t* schluss = bis_sf_letztes(&bis_sf_element(&r->blöcke, (n64)block)->anweisungen);
        g32 ziele[2] = {
            schluss->op == SPF_IR_OP_SPRUNG || schluss->op == SPF_IR_OP_VERZWEIGUNG ? schluss->block_dann : -1,
            schluss->op == SPF_IR_OP_VERZWEIGUNG ? schluss->block_sonst : -1,
        };
        for (g32 k = 0; k < 2; ++k)
        {
            g32 nach = ziele[k];
            if (nach < 0 || (wege->besucht[nach] && (wege->belegt[nach] & ~belegt) == 0))
            {
                continue;
            }
            wege->belegt[nach] = wege->besucht[nach] ? wege->belegt[nach] & belegt : belegt;
            wege->besucht[nach] = 1;
            if (!wege->wartet[nach])
            {
                wege->wartet[nach] = 1;
                wege->offen[offen++] = nach;
            }
        }
    }
    return false;
}

static w32
aw_muss_auf_einem_weg_nullen(AW_wege_t* wege, const SPF_ir_anweisung_t* alloka, g32 start)
{
    if (alloka->ganz_wert <= 0 || alloka->ganz_wert > AW_MAX_WEGE_BYTES)
    {
        return true;
    }
    for (g32 i = wege->erster[alloka->ziel], vorher = -1; i >= 0;)
    {
        const AW_zugriff_t* z = bis_sf_element(&wege->zugriffe, (n64)i);
        if (z->block != vorher) wege->im_block[z->block] = i;
        vorher = z->block;
        i = z->nächster;
    }
    w32 erg = aw_liest_ungeschriebenes(wege, alloka, start);
    for (g32 i = wege->erster[alloka->ziel]; i >= 0;)
    {
        const AW_zugriff_t* z = bis_sf_element(&wege->zugriffe, (n64)i);
        wege->im_block[z->block] = -1;
        i = z->nächster;
    }
    return erg;
}

SPF_x64_auswahl_t*
spf_x64_auswahl_berechnen(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, SPF_ir_routine_t* routine, w32 falten)
{
    g32 anzahl = routine->nächste_wert_id > 0 ? routine->nächste_wert_id : 0;
    SPF_x64_auswahl_t* aw = (SPF_x64_auswahl_t*)speicher->Anfordern(speicher, (g64)sizeof(SPF_x64_auswahl_t));
    memset(aw, 0, sizeof(*aw));
    aw->modul = modul;
    aw->routine = routine;
    aw->wert_anzahl = anzahl;
    aw->falten = falten;
    aw->parameter_direkt = true;
    aw->herkunft = (SPF_ir_anweisung_t**)speicher->Anfordern(speicher, (g64)(anzahl + 1) * (g64)sizeof(*aw->herkunft));
    aw->wurzel = (g32*)speicher->Anfordern(speicher, (g64)(anzahl + 1) * (g64)sizeof(g32));
    aw->nutzungen = (g32*)speicher->Anfordern(speicher, (g64)(anzahl + 1) * (g64)sizeof(g32));
    aw->art = (n8*)speicher->Anfordern(speicher, (g64)(anzahl + 1));
    memset(aw->herkunft, 0, (size_t)(anzahl + 1) * sizeof(*aw->herkunft));
    memset(aw->nutzungen, 0, (size_t)(anzahl + 1) * sizeof(g32));
    memset(aw->art, 0, (size_t)(anzahl + 1));

    n64 block_anz = bis_sf_anzahl(&routine->blöcke);
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
            if (aw_gültig(aw, ia->ziel))
            {
                aw->herkunft[ia->ziel] = ia;
            }
            aw->parameter_direkt &= ia->op != SPF_IR_OP_PARAMETER || bi == 0;
        }
    }
    for (g32 v = 0; v < anzahl; ++v)
    {
        aw->wurzel[v] = falten ? -1 : v;
    }
    if (falten)
    {
        // In der Reihenfolge der Anweisungen sind die Quellen meist schon aufgelöst, die Rekursion bleibt flach
        for (n64 bi = 0; bi < block_anz; ++bi)
        {
            SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, bi);
            for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
            {
                g32 ziel = bis_sf_element(&b->anweisungen, ai)->ziel;
                if (aw_gültig(aw, ziel))
                {
                    aw_wurzel_auflösen(aw, ziel);
                }
            }
        }
        for (g32 v = 0; v < anzahl; ++v)
        {
            aw_wurzel_auflösen(aw, v);
        }
    }

    aw_schleifen_messen(speicher, aw);
    const n8* zurückgegeben = aw_rückgaben_suchen(speicher, aw);
    aw_alloka_verteilen(speicher, aw, zurückgegeben);

    // Vorwärts: Konstanten und feste Adressen im Rahmen erkennen und Nutzungen zählen
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
            if (aw_gültig(aw, ia->ziel) && aw->wurzel[ia->ziel] != ia->ziel)
            {
                continue; // verschmolzene Kopie
            }
            if (falten && aw_gültig(aw, ia->ziel) && !spf_ir_typ_ist_128(aw_typ(aw, ia->ziel)))
            {
                w32 dezimal = spf_ir_typ_ist_dezimal(aw_typ(aw, ia->ziel));
                if (!dezimal && (ia->op == SPF_IR_OP_KONST_GANZ || ia->op == SPF_IR_OP_KONST_BOOL ||
                                 ia->op == SPF_IR_OP_KONST_NICHTS))
                {
                    aw->art[ia->ziel] = SPF_X64_WERT_KONST_GANZ;
                }
                else if ((dezimal && ia->op == SPF_IR_OP_KONST_DEZIMAL) || ia->op == SPF_IR_OP_KONST_BÜNDEL)
                {
                    aw->art[ia->ziel] = SPF_X64_WERT_KONST_DEZIMAL;
                }
                else if (ia->op == SPF_IR_OP_ALLOKA && aw->alloka_versatz[ia->ziel] >= 0)
                {
                    aw->art[ia->ziel] = SPF_X64_WERT_RAHMEN;
                }
                else if ((ia->op == SPF_IR_OP_ADRESSE_VERSATZ || ia->op == SPF_IR_OP_ADRESSE_INDEX) &&
                         aw_gültig(aw, ia->op1) && aw->art[aw->wurzel[ia->op1]] == SPF_X64_WERT_RAHMEN)
                {
                    g64 abstand = 0;
                    if (aw_fester_abstand(aw, ia, &abstand) &&
                        aw_abstand_passt(spf_x64_auswahl_adresse(aw, ia->op1).disp + abstand))
                    {
                        aw->art[ia->ziel] = SPF_X64_WERT_RAHMEN;
                    }
                }
            }
            aw_zählen(aw, ia->op1);
            aw_zählen(aw, ia->op2);
            for (g32 k = 0; k < ia->arg_anzahl; ++k)
            {
                aw_zählen(aw, bis_sf_wert(&routine->aufruf_argumente, (n64)(ia->arg_start + k)));
            }
            for (g32 k = 0; ia->op == SPF_IR_OP_VERZWEIGUNG && k < ia->sonst_arg_anzahl; ++k)
            {
                aw_zählen(aw, bis_sf_wert(&routine->aufruf_argumente, (n64)(ia->sonst_arg_start + k)));
            }
        }
    }
    aw_rückgaben_verteilen(speicher, aw, zurückgegeben);
    if (!falten)
    {
        return aw;
    }

    // Rückwärts: Adressen und Bedingungen in ihre Benutzer falten
    AW_nutzung_t* nutz = (AW_nutzung_t*)speicher->Anfordern(speicher, (g64)(anzahl + 1) * (g64)sizeof(AW_nutzung_t));
    memset(nutz, 0, (size_t)(anzahl + 1) * sizeof(AW_nutzung_t));
    for (n64 bi = block_anz; bi-- > 0;)
    {
        SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, bi);
        w32 direkt_vor_sprung = true;
        for (n64 ai = bis_sf_anzahl(&b->anweisungen); ai-- > 0;)
        {
            const SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
            if (aw_gültig(aw, ia->ziel))
            {
                if (aw->wurzel[ia->ziel] != ia->ziel)
                {
                    continue;
                }
                if (aw->art[ia->ziel] == SPF_X64_WERT_EIGEN)
                {
                    aw_falten(aw, nutz, ia, (g32)bi, direkt_vor_sprung);
                }
            }
            direkt_vor_sprung &= spf_ir_op_ist_terminator(ia->op) || spf_x64_auswahl_entfällt(aw, ia);
            switch (ia->op)
            {
                case SPF_IR_OP_LADEN:
                case SPF_IR_OP_SPEICHERN:
                    if (aw_gültig(aw, ia->op1)) nutz[aw->wurzel[ia->op1]].adresse += 1;
                    break;
                case SPF_IR_OP_KOPIEREN:
                    if (spf_x64_auswahl_kopiert_direkt(aw, ia))
                    {
                        if (aw_gültig(aw, ia->op1)) nutz[aw->wurzel[ia->op1]].adresse_einfach += 1;
                        if (aw_gültig(aw, ia->op2)) nutz[aw->wurzel[ia->op2]].adresse_einfach += 1;
                    }
                    break;
                case SPF_IR_OP_NULLEN:
                    if (ia->ganz_wert <= SPF_X64_NULLEN_DIREKT && aw_gültig(aw, ia->op1))
                    {
                        nutz[aw->wurzel[ia->op1]].adresse_einfach += 1;
                    }
                    break;
                case SPF_IR_OP_WÄHLEN:
                case SPF_IR_OP_VERZWEIGUNG:
                    aw_bedingung_merken(aw, nutz, ia->op1, (g32)bi);
                    break;
                default:
                    break;
            }
        }
    }
    AW_wege_t wege = { 0 }; // entsteht erst, wenn ein Platz sie braucht
    for (n64 bi = 0; aw->rahmen_bytes > 0 && bi < block_anz; ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
            if (ia->op == SPF_IR_OP_ALLOKA && aw_gültig(aw, ia->ziel) && aw->alloka_versatz[ia->ziel] >= 0)
            {
                w32 nullen = aw_muss_nullen(aw, b, ai);
                if (nullen)
                {
                    if (wege.aw == NULL) aw_wege_anlegen(speicher, &wege, aw);
                    nullen = aw_muss_auf_einem_weg_nullen(&wege, ia, (g32)bi);
                }
                aw->alloka_nullen[ia->ziel] = nullen ? 1 : 0;
            }
        }
    }
    return aw;
}
