#include "spf/ir_streng.h"

#include <string.h>

// Für IR aus fremder Hand (spf/erweiterung_durchlauf.c). spf_ir_modul_prüfen läuft nach jedem eingebauten Durchlauf und
// prüft nur, was sich billig prüfen lässt. Hier kommt alles dazu, worauf sich VM, x64 und Optimierung sonst blind
// verlassen: Welche Operanden ein Befehl braucht, Nummern in `ganz_wert` und dass jeder Wert vor seiner Benutzung entsteht.

// Was in verschiedenen Registern oder verschieden vielen Bytes liegt, darf nicht für das andere stehen
typedef enum IR_klasse_e
{
    IR_KLASSE_KEINE, // EINHEIT
    IR_KLASSE_GANZ,  // ganze Zahlen bis 64 Bit, BOOL, ZEIGER, TEXT
    IR_KLASSE_128,
    IR_KLASSE_D32,
    IR_KLASSE_D64,
    IR_KLASSE_BÜNDEL, // hier zählt der genaue Typ
} IR_klasse_e;

typedef struct IR_streng_t
{
    BIS_speicher_t speicher;
    SPF_ir_modul_t* modul;
    SPF_ir_routine_t* r;
    g32 werte;
    g32 blöcke;
    g32* def_block; // je Wert; -1: entsteht nirgends
    g64* def_index; // -1: Parameter des Blocks
    g32* ein;       // je Block: Nummern im Baum der Dominatoren, 0: nicht erreichbar
    g32* aus;
    g64 block;
    g64 index;
    SPF_ir_mangel_t* mangel;
} IR_streng_t;

static w32
ir_mangel(IR_streng_t* p, const char* was)
{
    p->mangel->routine = p->r->id;
    p->mangel->block = p->block;
    p->mangel->index = p->index;
    snprintf(p->mangel->was, sizeof(p->mangel->was), "%s", was);
    return false;
}

static IR_klasse_e
ir_klasse(SPF_ir_typ_e typ)
{
    return typ == SPF_IR_TYP_EINHEIT ? IR_KLASSE_KEINE
        : typ == SPF_IR_TYP_D32 ? IR_KLASSE_D32
        : typ == SPF_IR_TYP_D64 ? IR_KLASSE_D64
        : spf_ir_typ_ist_128(typ) ? IR_KLASSE_128
        : spf_ir_typ_ist_bündel(typ) ? IR_KLASSE_BÜNDEL : IR_KLASSE_GANZ;
}

static w32
ir_typ_passt(SPF_ir_typ_e ist, SPF_ir_typ_e soll)
{
    return ir_klasse(ist) == ir_klasse(soll) && (ir_klasse(ist) != IR_KLASSE_BÜNDEL || ist == soll);
}

// --- Dominatoren ---------------------------------------------------------------------------------

static g32
ir_ziele(const SPF_ir_block_t* b, g32 ziele[2])
{
    const SPF_ir_anweisung_t* a = bis_sf_letztes(&b->anweisungen);
    if (a->op != SPF_IR_OP_SPRUNG && a->op != SPF_IR_OP_VERZWEIGUNG)
    {
        return 0;
    }
    ziele[0] = a->block_dann;
    ziele[1] = a->block_sonst;
    return a->op == SPF_IR_OP_VERZWEIGUNG ? 2 : 1;
}

static g32*
ir_feld(IR_streng_t* p, g64 anzahl, g32 wert)
{
    g32* erg = p->speicher.Anfordern(&p->speicher, (anzahl + 1) * (g64)sizeof(g32));
    for (g64 i = 0; i <= anzahl; ++i)
    {
        erg[i] = wert;
    }
    return erg;
}

// Cooper, Harvey, Kennedy: »A Simple, Fast Dominance Algorithm«
static void
ir_dominatoren(IR_streng_t* p)
{
    g32 n = p->blöcke;
    g32* rang = ir_feld(p, n, -1); // Stelle in der Nachordnung
    g32* folge = ir_feld(p, n, 0);
    g32* stapel = ir_feld(p, n, 0);
    g32* stand = ir_feld(p, n, 0);
    g32* besucht = ir_feld(p, n, 0);
    g32 anzahl = 0;
    g32 höhe = 1;
    besucht[0] = 1;
    while (höhe > 0)
    {
        g32 b = stapel[höhe - 1];
        g32 ziele[2];
        g32 zahl = ir_ziele(bis_sf_element(&p->r->blöcke, b), ziele);
        if (stand[b] < zahl)
        {
            g32 z = ziele[stand[b]++];
            if (!besucht[z])
            {
                besucht[z] = 1;
                stapel[höhe++] = z;
            }
            continue;
        }
        rang[b] = anzahl;
        folge[anzahl++] = b;
        höhe -= 1;
    }

    // Vorgänger der erreichbaren Blöcke: b hat die ab beginn[b]
    g32* beginn = ir_feld(p, n + 1, 0);
    for (g32 i = 0; i < anzahl; ++i)
    {
        g32 ziele[2];
        for (g32 k = ir_ziele(bis_sf_element(&p->r->blöcke, folge[i]), ziele); k > 0; --k)
        {
            beginn[ziele[k - 1] + 1] += 1;
        }
    }
    for (g32 b = 0; b < n; ++b)
    {
        beginn[b + 1] += beginn[b];
    }
    g32* vorgänger = ir_feld(p, beginn[n], 0);
    g32* voll = ir_feld(p, n, 0);
    for (g32 i = 0; i < anzahl; ++i)
    {
        g32 ziele[2];
        for (g32 k = ir_ziele(bis_sf_element(&p->r->blöcke, folge[i]), ziele); k > 0; --k)
        {
            g32 z = ziele[k - 1];
            vorgänger[beginn[z] + voll[z]++] = folge[i];
        }
    }

    g32* über = ir_feld(p, n, -1);
    über[0] = 0;
    for (w32 geändert = true; geändert;)
    {
        geändert = false;
        for (g32 i = anzahl - 2; i >= 0; --i)
        {
            g32 b = folge[i];
            g32 neu = -1;
            for (g32 k = beginn[b]; k < beginn[b + 1]; ++k)
            {
                g32 x = vorgänger[k];
                if (über[x] < 0)
                {
                    continue;
                }
                for (g32 y = neu; neu >= 0 && x != y;)
                {
                    while (rang[x] < rang[y]) x = über[x];
                    while (rang[y] < rang[x]) y = über[y];
                }
                neu = x;
            }
            geändert = geändert || über[b] != neu;
            über[b] = neu;
        }
    }

    // Der Baum als Klammern: a dominiert b, wenn b darin liegt
    g32* kind = ir_feld(p, n, -1);
    g32* neben = ir_feld(p, n, -1);
    for (g32 i = 0; i < anzahl - 1; ++i)
    {
        neben[folge[i]] = kind[über[folge[i]]];
        kind[über[folge[i]]] = folge[i];
    }
    p->ein = ir_feld(p, n, 0);
    p->aus = ir_feld(p, n, 0);
    g32 uhr = 1;
    höhe = 1;
    stapel[0] = 0;
    p->ein[0] = uhr++;
    while (höhe > 0)
    {
        g32 b = stapel[höhe - 1];
        g32 k = kind[b];
        if (k >= 0)
        {
            kind[b] = neben[k];
            p->ein[k] = uhr++;
            stapel[höhe++] = k;
            continue;
        }
        p->aus[b] = uhr++;
        höhe -= 1;
    }
}

// Gibt es den Wert schon, wenn der Befehl läuft, an dem geprüft wird?
static w32
ir_lesbar(IR_streng_t* p, g32 wert)
{
    if (wert < 0 || wert >= p->werte)
    {
        return ir_mangel(p, "liest einen Wert, den es nicht gibt");
    }
    g32 b = p->def_block[wert];
    if (b < 0)
    {
        return ir_mangel(p, "liest einen Wert, den kein Befehl erzeugt");
    }
    w32 vorher = b == p->block ? p->def_index[wert] < p->index
        : p->ein[p->block] == 0 || (p->ein[b] > 0 && p->ein[b] < p->ein[p->block] && p->aus[p->block] < p->aus[b]);
    return vorher || ir_mangel(p, "liest einen Wert, der hier noch nicht auf jedem Weg entstanden ist");
}

static SPF_ir_typ_e
ir_wert_typ(const IR_streng_t* p, g32 wert)
{
    return bis_sf_wert(&p->r->wert_typen, (n64)wert);
}

// --- Befehle -------------------------------------------------------------------------------------

typedef enum IR_bedarf_e
{
    IR_NIE,
    IR_IMMER,
    IR_FREI,
} IR_bedarf_e;

typedef struct IR_form_t
{
    n8 ziel, links, rechts; // IR_bedarf_e
    g8 argumente;           // -1: prüft ir_befehl_streng
} IR_form_t;

static IR_form_t
ir_form(const SPF_ir_anweisung_t* a)
{
    // Ohne `default`: Der Übersetzer warnt, wenn hier ein Befehl fehlt
    switch (a->op)
    {
        case SPF_IR_OP_KONST_GANZ:
        case SPF_IR_OP_KONST_DEZIMAL:
        case SPF_IR_OP_KONST_BOOL:
        case SPF_IR_OP_KONST_TEXT:
        case SPF_IR_OP_KONST_NICHTS:
        case SPF_IR_OP_KONST_BÜNDEL:
        case SPF_IR_OP_PARAMETER:
        case SPF_IR_OP_ALLOKA:
        case SPF_IR_OP_GLOBAL_ADRESSE:
        case SPF_IR_OP_VTABLE_ADRESSE:
        case SPF_IR_OP_ROUTINE_ADRESSE:
        case SPF_IR_OP_RÜCKRUF_ADRESSE:
        case SPF_IR_OP_ERGEBNIS:
        case SPF_IR_OP_UMGEBUNG_LADEN:
        case SPF_IR_OP_PROZESSOR_KANN:
            return (IR_form_t){ IR_IMMER, IR_NIE, IR_NIE, 0 };

        case SPF_IR_OP_NEG:
        case SPF_IR_OP_NICHT:
        case SPF_IR_OP_BIT_NICHT:
        case SPF_IR_OP_WANDELN:
        case SPF_IR_OP_KOPIE:
        case SPF_IR_OP_ADRESSE_VERSATZ:
        case SPF_IR_OP_LADEN:
        case SPF_IR_OP_ATOMAR_LADEN:
        case SPF_IR_OP_BÜNDEL_ALLE:
        case SPF_IR_OP_BÜNDEL_BAHN_LESEN:
        case SPF_IR_OP_BÜNDEL_BITS:
        case SPF_IR_OP_BÜNDEL_ORDNEN:
        case SPF_IR_OP_BÜNDEL_HÄLFTE:
            return (IR_form_t){ IR_IMMER, IR_IMMER, IR_NIE, 0 };

        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_DIV:
        case SPF_IR_OP_MOD:
        case SPF_IR_OP_ADD_UMBRUCH:
        case SPF_IR_OP_SUB_UMBRUCH:
        case SPF_IR_OP_MUL_UMBRUCH:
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
        case SPF_IR_OP_ADRESSE_INDEX:
        case SPF_IR_OP_TEXT_VERGLEICHEN:
        case SPF_IR_OP_PROGRAMM_ARGUMENTE:
        case SPF_IR_OP_STAPELVERLAUF:
        case SPF_IR_OP_FASER_DIENST:
        case SPF_IR_OP_BÜNDEL_BAHN_SETZEN:
        case SPF_IR_OP_BÜNDEL_FÜGEN:
            return (IR_form_t){ IR_IMMER, IR_IMMER, IR_IMMER, 0 };

        case SPF_IR_OP_MATHE:
            return (IR_form_t){ IR_IMMER, IR_IMMER, a->ganz_wert >= SPF_MATHE_ATAN2 ? IR_IMMER : IR_NIE, 0 };
        case SPF_IR_OP_BÜNDEL_RECHNEN:
            return (IR_form_t){ IR_IMMER, IR_IMMER, a->ganz_wert < SPF_BÜNDEL_BETRAG ? IR_IMMER : IR_NIE, 0 };

        case SPF_IR_OP_ATOMAR_ADDIEREN:
        case SPF_IR_OP_ATOMAR_TAUSCHEN:
            return (IR_form_t){ IR_FREI, IR_IMMER, IR_IMMER, 0 };
        case SPF_IR_OP_ATOMAR_TAUSCHEN_WENN:
            return (IR_form_t){ IR_FREI, IR_IMMER, IR_IMMER, 1 };
        case SPF_IR_OP_SPEICHER_VERGLEICHEN:
        case SPF_IR_OP_FADEN_STARTEN:
        case SPF_IR_OP_FASER_STARTEN:
        case SPF_IR_OP_ADRESSE_WARTEN:
        case SPF_IR_OP_BÜNDEL_WÄHLEN:
            return (IR_form_t){ IR_IMMER, IR_IMMER, IR_IMMER, 1 };
        case SPF_IR_OP_SPEICHER_KOPIEREN:
        case SPF_IR_OP_SPEICHER_SETZEN:
            return (IR_form_t){ IR_NIE, IR_IMMER, IR_IMMER, 1 };

        case SPF_IR_OP_SPEICHERN:
        case SPF_IR_OP_KOPIEREN:
        case SPF_IR_OP_ATOMAR_SPEICHERN:
        case SPF_IR_OP_LECK_MELDEN:
        case SPF_IR_OP_ADRESSE_WECKEN:
        case SPF_IR_OP_PROTOKOLL_ZEILE:
            return (IR_form_t){ IR_NIE, IR_IMMER, IR_IMMER, 0 };

        case SPF_IR_OP_NULLEN:
        case SPF_IR_OP_FADEN_WARTEN:
        case SPF_IR_OP_FADEN_LOSLÖSEN:
        case SPF_IR_OP_UMGEBUNG_SETZEN:
        case SPF_IR_OP_UMGEBUNG_MERKEN:
            return (IR_form_t){ IR_NIE, IR_IMMER, IR_NIE, 0 };

        case SPF_IR_OP_AUSGABE:
        {
            w32 rand = a->ganz_wert == SYN_AUSGABE_ANFANG || a->ganz_wert == SYN_AUSGABE_ENDE;
            return (IR_form_t){ IR_FREI, rand ? IR_FREI : IR_IMMER, IR_FREI, 0 };
        }
        case SPF_IR_OP_AUFRUF: return (IR_form_t){ IR_FREI, IR_FREI, IR_NIE, -1 };
        case SPF_IR_OP_AUFRUF_INDIREKT: return (IR_form_t){ IR_FREI, IR_IMMER, IR_NIE, -1 };
        case SPF_IR_OP_WERKBANK: return (IR_form_t){ IR_FREI, IR_FREI, IR_FREI, -1 };

        case SPF_IR_OP_FASER_NACHGEBEN: return (IR_form_t){ IR_NIE, IR_NIE, IR_NIE, 0 };
        case SPF_IR_OP_SPRUNG: return (IR_form_t){ IR_NIE, IR_NIE, IR_NIE, -1 };
        case SPF_IR_OP_VERZWEIGUNG: return (IR_form_t){ IR_NIE, IR_IMMER, IR_NIE, -1 };
        case SPF_IR_OP_RÜCKGABE: return (IR_form_t){ IR_NIE, IR_FREI, IR_NIE, -1 };
        case SPF_IR_OP_PANIK: return (IR_form_t){ IR_NIE, IR_FREI, IR_NIE, 0 };
        case SPF_IR_OP_WÄHLEN:
        case SPF_IR_OP_UNGÜLTIG: break;
    }
    return (IR_form_t){ IR_NIE, IR_NIE, IR_NIE, 0 };
}

// Muss `wert` für `soll` stehen können? Ein fehlender Operand ist Sache der Form
static w32
ir_operand(IR_streng_t* p, g32 wert, SPF_ir_typ_e soll)
{
    return wert < 0 || ir_typ_passt(ir_wert_typ(p, wert), soll) || ir_mangel(p, "hat einen Operanden vom falschen Typ");
}

static w32
ir_typen_streng(IR_streng_t* p, const SPF_ir_anweisung_t* a)
{
    w32 vergleich = a->op >= SPF_IR_OP_GLEICH && a->op <= SPF_IR_OP_GRÖSSER_GLEICH;
    if (a->ziel >= 0 && !vergleich && !ir_typ_passt(ir_wert_typ(p, a->ziel), a->typ))
    {
        return ir_mangel(p, "nennt einen anderen Typ, als sein Ziel hat");
    }
    switch (a->op)
    {
        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_DIV:
        case SPF_IR_OP_MOD:
        case SPF_IR_OP_ADD_UMBRUCH:
        case SPF_IR_OP_SUB_UMBRUCH:
        case SPF_IR_OP_MUL_UMBRUCH:
        case SPF_IR_OP_BIT_UND:
        case SPF_IR_OP_BIT_ODER:
        case SPF_IR_OP_BIT_XOR:
        case SPF_IR_OP_MATHE:
            return ir_operand(p, a->op1, a->typ) && ir_operand(p, a->op2, a->typ);
        case SPF_IR_OP_NEG:
        case SPF_IR_OP_BIT_NICHT:
        case SPF_IR_OP_KOPIE:
        case SPF_IR_OP_BÜNDEL_ORDNEN:
            return ir_operand(p, a->op1, a->typ);
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
            return ir_operand(p, a->op1, a->typ) &&
                (ir_klasse(ir_wert_typ(p, a->op2)) == IR_KLASSE_128 || ir_operand(p, a->op2, SPF_IR_TYP_N64));
        case SPF_IR_OP_GLEICH:
        case SPF_IR_OP_UNGLEICH:
        case SPF_IR_OP_KLEINER:
        case SPF_IR_OP_KLEINER_GLEICH:
        case SPF_IR_OP_GRÖSSER:
        case SPF_IR_OP_GRÖSSER_GLEICH:
        {
            SPF_ir_typ_e links = ir_wert_typ(p, a->op1);
            SPF_ir_typ_e soll = spf_ir_typ_ist_bündel(links) ? spf_ir_typ_maske(links) : SPF_IR_TYP_BOOL;
            return ir_operand(p, a->op2, links) &&
                (ir_wert_typ(p, a->ziel) == soll || ir_mangel(p, "vergleicht, aber sein Ziel ist weder BOOL noch die Maske"));
        }
        case SPF_IR_OP_WANDELN:
            return ir_operand(p, a->op1, (SPF_ir_typ_e)a->ganz_wert);
        case SPF_IR_OP_SPEICHERN:
        case SPF_IR_OP_ATOMAR_SPEICHERN:
        case SPF_IR_OP_ATOMAR_ADDIEREN:
        case SPF_IR_OP_ATOMAR_TAUSCHEN:
        case SPF_IR_OP_ATOMAR_TAUSCHEN_WENN:
            return ir_operand(p, a->op1, SPF_IR_TYP_ZEIGER) && ir_operand(p, a->op2, a->typ);
        case SPF_IR_OP_LADEN:
        case SPF_IR_OP_ATOMAR_LADEN:
        case SPF_IR_OP_ADRESSE_VERSATZ:
        case SPF_IR_OP_NULLEN:
        case SPF_IR_OP_AUFRUF_INDIREKT:
        case SPF_IR_OP_UMGEBUNG_SETZEN:
        case SPF_IR_OP_UMGEBUNG_MERKEN:
        case SPF_IR_OP_FADEN_WARTEN:
        case SPF_IR_OP_FADEN_LOSLÖSEN:
        case SPF_IR_OP_NICHT:
        case SPF_IR_OP_VERZWEIGUNG:
        case SPF_IR_OP_PANIK:
            return ir_operand(p, a->op1, SPF_IR_TYP_ZEIGER);
        case SPF_IR_OP_ADRESSE_INDEX:
        case SPF_IR_OP_KOPIEREN:
        case SPF_IR_OP_SPEICHER_KOPIEREN:
        case SPF_IR_OP_SPEICHER_SETZEN:
        case SPF_IR_OP_SPEICHER_VERGLEICHEN:
        case SPF_IR_OP_TEXT_VERGLEICHEN:
        case SPF_IR_OP_FADEN_STARTEN:
        case SPF_IR_OP_FASER_STARTEN:
        case SPF_IR_OP_ADRESSE_WARTEN:
        case SPF_IR_OP_ADRESSE_WECKEN:
        case SPF_IR_OP_FASER_DIENST:
        case SPF_IR_OP_LECK_MELDEN:
        case SPF_IR_OP_PROTOKOLL_ZEILE:
        case SPF_IR_OP_PROGRAMM_ARGUMENTE:
        case SPF_IR_OP_STAPELVERLAUF:
            return ir_operand(p, a->op1, SPF_IR_TYP_ZEIGER) && ir_operand(p, a->op2, SPF_IR_TYP_ZEIGER);
        case SPF_IR_OP_BÜNDEL_ALLE:
            return ir_operand(p, a->op1, spf_ir_typ_bahn(a->typ));
        case SPF_IR_OP_BÜNDEL_BAHN_SETZEN:
            return ir_operand(p, a->op1, a->typ) && ir_operand(p, a->op2, spf_ir_typ_bahn(a->typ));
        case SPF_IR_OP_BÜNDEL_BAHN_LESEN:
        case SPF_IR_OP_BÜNDEL_BITS:
            return spf_ir_typ_ist_bündel(ir_wert_typ(p, a->op1)) || ir_mangel(p, "braucht links ein Bündel");
        case SPF_IR_OP_BÜNDEL_WÄHLEN:
            return ir_operand(p, a->op1, spf_ir_typ_maske(a->typ)) && ir_operand(p, a->op2, a->typ);
        case SPF_IR_OP_BÜNDEL_RECHNEN:
            return (spf_ir_typ_ist_bündel(ir_wert_typ(p, a->op1)) &&
                       (a->op2 < 0 || ir_wert_typ(p, a->op2) == ir_wert_typ(p, a->op1)))
                || ir_mangel(p, "braucht zwei gleiche Bündel");
        case SPF_IR_OP_BÜNDEL_FÜGEN:
            return ir_operand(p, a->op1, spf_ir_typ_hälfte(a->typ)) && ir_operand(p, a->op2, spf_ir_typ_hälfte(a->typ));
        case SPF_IR_OP_BÜNDEL_HÄLFTE:
            return spf_ir_typ_hälfte(ir_wert_typ(p, a->op1)) == a->typ || ir_mangel(p, "hat einen Operanden vom falschen Typ");
        default:
            return true;
    }
}

static w32
ir_zwischen(g64 zahl, n64 anzahl)
{
    return zahl >= 0 && (n64)zahl < anzahl;
}

// Was in `ganz_wert` steht
static w32
ir_zahl_streng(IR_streng_t* p, const SPF_ir_anweisung_t* a)
{
    SPF_ir_modul_t* m = p->modul;
    g64 z = a->ganz_wert;
    switch (a->op)
    {
        case SPF_IR_OP_KONST_TEXT:
            return ir_zwischen(z, bis_sf_anzahl(&m->texte)) || ir_mangel(p, "nennt einen Text, den es nicht gibt");
        case SPF_IR_OP_PANIK:
            return a->op1 >= 0 || a->ganz_hoch != 0 || ir_zwischen(z, bis_sf_anzahl(&m->texte)) ||
                ir_mangel(p, "nennt einen Text, den es nicht gibt");
        case SPF_IR_OP_GLOBAL_ADRESSE:
            return ir_zwischen(z, bis_sf_anzahl(&m->globale)) || ir_mangel(p, "nennt ein Global, das es nicht gibt");
        case SPF_IR_OP_VTABLE_ADRESSE:
            return ir_zwischen(z, bis_sf_anzahl(&m->vtables)) || ir_mangel(p, "nennt eine Vtable, die es nicht gibt");
        case SPF_IR_OP_AUFRUF:
        case SPF_IR_OP_ROUTINE_ADRESSE:
        case SPF_IR_OP_RÜCKRUF_ADRESSE:
            return ir_zwischen(z, bis_sf_anzahl(&m->routinen)) || ir_mangel(p, "nennt eine Routine, die es nicht gibt");
        case SPF_IR_OP_PARAMETER:
            return (ir_zwischen(z, bis_sf_anzahl(&p->r->parameter_typen)) &&
                       ir_typ_passt(a->typ, bis_sf_wert(&p->r->parameter_typen, z)))
                || ir_mangel(p, "nennt einen Parameter, den es nicht oder mit anderem Typ gibt");
        case SPF_IR_OP_ALLOKA:
        case SPF_IR_OP_KOPIEREN:
        case SPF_IR_OP_NULLEN:
            return (z >= 0 && z <= INT32_MAX) || ir_mangel(p, "nennt eine unmögliche Zahl von Bytes");
        case SPF_IR_OP_MATHE:
            return ir_zwischen(z, SPF_MATHE_ANZAHL) || ir_mangel(p, "nennt eine Funktion, die es nicht gibt");
        case SPF_IR_OP_AUSGABE:
            return (z >= SYN_AUSGABE_WERT && z <= SYN_AUSGABE_TEIL) || ir_mangel(p, "nennt eine Ausgabe, die es nicht gibt");
        case SPF_IR_OP_PROZESSOR_KANN:
            return (z >= 0 && z <= SPF_PROZESSOR_AVX2) || ir_mangel(p, "nennt eine Stufe, die es nicht gibt");
        case SPF_IR_OP_BÜNDEL_BAHN_LESEN:
        case SPF_IR_OP_BÜNDEL_BAHN_SETZEN:
            return ir_zwischen(z, (n64)spf_ir_typ_bahnen(ir_wert_typ(p, a->op1))) || ir_mangel(p, "nennt eine Bahn, die es nicht gibt");
        case SPF_IR_OP_BÜNDEL_BITS:
            return (z >= SPF_BÜNDEL_BITS && z <= SPF_BÜNDEL_ERSTE) || ir_mangel(p, "nennt eine Frage, die es nicht gibt");
        case SPF_IR_OP_BÜNDEL_RECHNEN:
            return (z >= SPF_BÜNDEL_MIN && z <= SPF_BÜNDEL_UMDEUTEN) || ir_mangel(p, "nennt eine Rechnung, die es nicht gibt");
        case SPF_IR_OP_BÜNDEL_HÄLFTE:
            return z == 0 || z == 1 || ir_mangel(p, "nennt eine Hälfte, die es nicht gibt");
        default:
            return true;
    }
}

static w32
ir_sprung_streng(IR_streng_t* p, g32 block, g32 start, g32 anzahl)
{
    if (block <= 0 || block >= p->blöcke)
    {
        return ir_mangel(p, block == 0 ? "springt zum Einstieg der Routine" : "springt zu einem Block, den es nicht gibt");
    }
    SPF_ir_block_t* b = bis_sf_element(&p->r->blöcke, block);
    if (bis_sf_anzahl(&b->parameter) != (n64)anzahl)
    {
        return ir_mangel(p, "hat nicht so viele Argumente, wie der Block Parameter hat");
    }
    for (g32 k = 0; k < anzahl; ++k)
    {
        g32 wert = bis_sf_wert(&p->r->aufruf_argumente, start + k);
        if (ir_wert_typ(p, wert) != ir_wert_typ(p, bis_sf_wert(&b->parameter, k)))
        {
            return ir_mangel(p, "gibt einem Parameter des Blocks einen Wert mit anderem Typ");
        }
    }
    return true;
}

static w32
ir_übergabe_streng(IR_streng_t* p, const SPF_ir_block_t* b, const SPF_ir_anweisung_t* a)
{
    SPF_ir_routine_t* r = p->r;
    switch (a->op)
    {
        case SPF_IR_OP_SPRUNG:
            return ir_sprung_streng(p, a->block_dann, a->arg_start, a->arg_anzahl);
        case SPF_IR_OP_VERZWEIGUNG:
            return ir_sprung_streng(p, a->block_dann, a->arg_start, a->arg_anzahl) &&
                ir_sprung_streng(p, a->block_sonst, a->sonst_arg_start, a->sonst_arg_anzahl) &&
                (ir_wert_typ(p, a->op1) == SPF_IR_TYP_BOOL || ir_mangel(p, "braucht links einen BOOL"));
        case SPF_IR_OP_AUFRUF:
        {
            SPF_ir_routine_t* ziel = bis_sf_element(&p->modul->routinen, a->ganz_wert);
            n64 fest = bis_sf_anzahl(&ziel->parameter_typen);
            n64 erwartet = fest + (ziel->fremd_rückgabe_anzahl > 0 ? 1 : 0);
            if (ziel->ist_c_variadisch ? (n64)a->arg_anzahl < erwartet : (n64)a->arg_anzahl != erwartet)
            {
                return ir_mangel(p, "hat nicht so viele Argumente, wie die Routine Parameter hat");
            }
            for (n64 k = 0; k < fest; ++k)
            {
                if (!ir_operand(p, bis_sf_wert(&r->aufruf_argumente, (n64)a->arg_start + k), bis_sf_wert(&ziel->parameter_typen, k)))
                {
                    return false;
                }
            }
            if ((a->op1 >= 0) != (ziel->ist_c_zeiger != 0))
            {
                return ir_mangel(p, "braucht links die Adresse genau dann, wenn er einen Funktionszeiger ruft");
            }
            return a->ziel < 0 || ir_typ_passt(a->typ, ziel->rückgabe_typ) ||
                ir_mangel(p, "erwartet einen anderen Typ, als die Routine liefert");
        }
        case SPF_IR_OP_ERGEBNIS:
        {
            g64 i = p->index - 1;
            const SPF_ir_anweisung_t* ruf = NULL;
            for (; i >= 0 && ruf == NULL; --i)
            {
                const SPF_ir_anweisung_t* v = bis_sf_element(&b->anweisungen, i);
                ruf = v->op == SPF_IR_OP_AUFRUF || v->op == SPF_IR_OP_AUFRUF_INDIREKT ? v : NULL;
            }
            if (ruf == NULL)
            {
                return ir_mangel(p, "hat im selben Block keinen Aufruf davor");
            }
            if (ruf->op == SPF_IR_OP_AUFRUF_INDIREKT)
            {
                return ir_zwischen(a->ganz_wert, 32) || ir_mangel(p, "nennt ein Ergebnis, das es nicht gibt");
            }
            SPF_ir_routine_t* ziel = bis_sf_element(&p->modul->routinen, ruf->ganz_wert);
            n64 anzahl = bis_sf_anzahl(&ziel->rückgabe_typen);
            return (ir_zwischen(a->ganz_wert, anzahl > 0 ? anzahl : 1) &&
                       ir_typ_passt(a->typ, anzahl > 0 ? bis_sf_wert(&ziel->rückgabe_typen, a->ganz_wert) : ziel->rückgabe_typ))
                || ir_mangel(p, "nennt ein Ergebnis, das der Aufruf davor nicht oder mit anderem Typ hat");
        }
        case SPF_IR_OP_RÜCKGABE:
        {
            n64 anzahl = bis_sf_anzahl(&r->rückgabe_typen);
            if (a->arg_anzahl > 0 && (n64)a->arg_anzahl != (anzahl > 0 ? anzahl : 1))
            {
                return ir_mangel(p, "liefert nicht so viele Werte, wie die Routine nennt");
            }
            for (g32 k = 0; k < a->arg_anzahl; ++k)
            {
                if (!ir_operand(p, bis_sf_wert(&r->aufruf_argumente, a->arg_start + k),
                        anzahl > 0 ? bis_sf_wert(&r->rückgabe_typen, k) : r->rückgabe_typ))
                {
                    return false;
                }
            }
            if (a->arg_anzahl > 0)
            {
                return true;
            }
            if (anzahl > 1 || (a->op1 < 0) != (r->rückgabe_typ == SPF_IR_TYP_EINHEIT))
            {
                return ir_mangel(p, "liefert nicht so viele Werte, wie die Routine nennt");
            }
            return ir_operand(p, a->op1, r->rückgabe_typ);
        }
        case SPF_IR_OP_BÜNDEL_WÄHLEN:
            return ir_operand(p, bis_sf_wert(&r->aufruf_argumente, a->arg_start), a->typ);
        case SPF_IR_OP_ATOMAR_TAUSCHEN_WENN:
            return ir_operand(p, bis_sf_wert(&r->aufruf_argumente, a->arg_start), a->typ);
        case SPF_IR_OP_SPEICHER_KOPIEREN:
        case SPF_IR_OP_SPEICHER_SETZEN:
        case SPF_IR_OP_SPEICHER_VERGLEICHEN:
        case SPF_IR_OP_FADEN_STARTEN:
        case SPF_IR_OP_FASER_STARTEN:
        case SPF_IR_OP_ADRESSE_WARTEN:
            return ir_operand(p, bis_sf_wert(&r->aufruf_argumente, a->arg_start), SPF_IR_TYP_N64);
        default:
            return true;
    }
}

static w32
ir_bedarf(IR_streng_t* p, n8 bedarf, g32 wert, const char* fehlt, const char* zu_viel)
{
    return bedarf == IR_FREI || (bedarf == IR_IMMER) == (wert >= 0) || ir_mangel(p, bedarf == IR_IMMER ? fehlt : zu_viel);
}

static w32
ir_befehl_streng(IR_streng_t* p, const SPF_ir_block_t* b, const SPF_ir_anweisung_t* a)
{
    if (a->op == SPF_IR_OP_UNGÜLTIG)
    {
        return ir_mangel(p, "ist kein Befehl");
    }
    if (a->op == SPF_IR_OP_WÄHLEN)
    {
        return ir_mangel(p, "gibt es nur im x64-Backend");
    }
    IR_form_t form = ir_form(a);
    if (!ir_bedarf(p, form.ziel, a->ziel, "braucht ein Ziel", "hat ein Ziel, liefert aber nichts") ||
        !ir_bedarf(p, form.links, a->op1, "braucht links einen Wert", "nimmt links keinen Wert") ||
        !ir_bedarf(p, form.rechts, a->op2, "braucht rechts einen Wert", "nimmt rechts keinen Wert"))
    {
        return false;
    }
    if (form.argumente >= 0 && a->arg_anzahl != form.argumente)
    {
        return ir_mangel(p, "hat die falsche Zahl von Argumenten");
    }
    if ((a->op1 >= 0 && !ir_lesbar(p, a->op1)) || (a->op2 >= 0 && !ir_lesbar(p, a->op2)))
    {
        return false;
    }
    g32 sonst = a->op == SPF_IR_OP_VERZWEIGUNG ? a->sonst_arg_anzahl : 0;
    n64 alle = bis_sf_anzahl(&p->r->aufruf_argumente);
    if (a->arg_anzahl < 0 || sonst < 0 || (a->arg_anzahl > 0 && !ir_zwischen(a->arg_start, alle - (n64)a->arg_anzahl + 1)) ||
        (sonst > 0 && !ir_zwischen(a->sonst_arg_start, alle - (n64)sonst + 1)))
    {
        return ir_mangel(p, "hat Argumente, die es nicht gibt");
    }
    for (g32 k = 0; k < a->arg_anzahl + sonst; ++k)
    {
        g32 stelle = k < a->arg_anzahl ? a->arg_start + k : a->sonst_arg_start + k - a->arg_anzahl;
        if (!ir_lesbar(p, bis_sf_wert(&p->r->aufruf_argumente, stelle)))
        {
            return false;
        }
    }
    if (a->rufstelle != 0 && !ir_zwischen(a->rufstelle - 1, bis_sf_anzahl(&p->modul->rufstellen)))
    {
        return ir_mangel(p, "nennt eine Rufstelle, die es nicht gibt");
    }
    if (a->panik_routine != 0)
    {
        SPF_ir_routine_t* panik = ir_zwischen(a->panik_routine - 1, bis_sf_anzahl(&p->modul->routinen))
            ? bis_sf_element(&p->modul->routinen, a->panik_routine - 1) : NULL;
        if (panik == NULL || panik->ist_fremd || bis_sf_anzahl(&panik->parameter_typen) != 1)
        {
            return ir_mangel(p, "nennt als `panik_routine` keine mit einem Parameter");
        }
    }
    return ir_zahl_streng(p, a) && ir_typen_streng(p, a) && ir_übergabe_streng(p, b, a);
}

static w32
ir_routine_streng(IR_streng_t* p)
{
    SPF_ir_routine_t* r = p->r;
    p->werte = r->nächste_wert_id;
    p->blöcke = (g32)bis_sf_anzahl(&r->blöcke);
    p->def_block = ir_feld(p, p->werte, -1);
    p->def_index = p->speicher.Anfordern(&p->speicher, ((g64)p->werte + 1) * (g64)sizeof(g64));
    // Aufbau der Blöcke und wo jeder Wert entsteht; erst danach sind die Sprünge zu verfolgen
    for (p->block = 0; p->block < p->blöcke; ++p->block)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, p->block);
        n64 parameter = bis_sf_anzahl(&b->parameter);
        g64 anzahl = (g64)bis_sf_anzahl(&b->anweisungen);
        p->index = -1;
        if (p->block == 0 && parameter > 0)
        {
            return ir_mangel(p, "ist der Einstieg und darf keine Parameter haben");
        }
        if (anzahl == 0 || !spf_ir_op_ist_terminator(bis_sf_letztes(&b->anweisungen)->op))
        {
            return ir_mangel(p, "endet nicht mit SPRUNG, VERZWEIGUNG, RÜCKGABE oder PANIK");
        }
        for (g64 i = -(g64)parameter; i < anzahl; ++i)
        {
            const SPF_ir_anweisung_t* a = i >= 0 ? bis_sf_element(&b->anweisungen, i) : NULL;
            p->index = i >= 0 ? i : -1;
            g32 ziel = a != NULL ? a->ziel : bis_sf_wert(&b->parameter, i + (g64)parameter);
            if (a != NULL && i + 1 < anzahl && spf_ir_op_ist_terminator(a->op))
            {
                return ir_mangel(p, "beendet den Block, steht aber nicht am Ende");
            }
            if (a != NULL && (a->op == SPF_IR_OP_SPRUNG || a->op == SPF_IR_OP_VERZWEIGUNG) &&
                (!ir_zwischen(a->block_dann, (n64)p->blöcke) ||
                 (a->op == SPF_IR_OP_VERZWEIGUNG && !ir_zwischen(a->block_sonst, (n64)p->blöcke))))
            {
                return ir_mangel(p, "springt zu einem Block, den es nicht gibt");
            }
            if (a != NULL && ziel < 0)
            {
                continue;
            }
            if (!ir_zwischen(ziel, (n64)p->werte))
            {
                return ir_mangel(p, "erzeugt einen Wert, den es nicht gibt");
            }
            if (p->def_block[ziel] >= 0)
            {
                return ir_mangel(p, "erzeugt einen Wert, den schon ein anderer Befehl erzeugt");
            }
            p->def_block[ziel] = (g32)p->block;
            p->def_index[ziel] = p->index;
        }
    }
    ir_dominatoren(p);
    for (p->block = 0; p->block < p->blöcke; ++p->block)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, p->block);
        for (p->index = 0; p->index < (g64)bis_sf_anzahl(&b->anweisungen); ++p->index)
        {
            if (!ir_befehl_streng(p, b, bis_sf_element(&b->anweisungen, p->index)))
            {
                return false;
            }
        }
    }
    return true;
}

w32
spf_ir_streng_prüfen(SPF_ir_modul_t* modul, SPF_ir_mangel_t* mangel)
{
    IR_streng_t p = { .modul = modul, .mangel = mangel, .speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0) };
    w32 gut = true;
    for (n64 i = 0; i < bis_sf_anzahl(&modul->routinen) && gut; ++i)
    {
        p.r = bis_sf_element(&modul->routinen, i);
        if (p.r->ist_fremd && bis_sf_anzahl(&p.r->blöcke) == 0)
        {
            continue;
        }
        p.block = p.index = -1;
        gut = bis_sf_anzahl(&p.r->blöcke) > 0 ? ir_routine_streng(&p) : ir_mangel(&p, "hat keine Blöcke");
        p.speicher.Zurücksetzen(&p.speicher);
    }
    bis_speicher_arena_zerstören(&p.speicher);
    return gut;
}
