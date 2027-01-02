#include "spf/senker.h"

#include "bis/wert.h"
#include "spf/backend.h"
#include "spf/modul.h"
#include "spf/schlüsselwörter.h"
#include "spf/selbst_schema.h"
#include "spf/vm_fremd.h"

#include <string.h>

static g32 senker_ausdruck_senken(SPF_senker_t* s, SYN_knoten_t* knoten);
static g32 senker_lwert_adresse(SPF_senker_t* s, SYN_knoten_t* knoten);
static g32 senker_werkbank_abonniere(SPF_senker_t* s, SYN_knoten_t* knoten);
static void senker_selbst_schema_erfassen(SPF_senker_t* s, SEM_datentyp_t* symbol_dt);
static void senker_anweisung_senken(SPF_senker_t* s, SYN_knoten_t* knoten);
static w32 senker_ist_rückruf_typ(SEM_datentyp_t* dt);
static g32 senker_rückruf_argument_senken(SPF_senker_t* s, SYN_knoten_t* arg, SEM_datentyp_t* pdt);
static void senker_fremd_umgebung_merken(SPF_senker_t* s);
static g32 senker_c_zeiger_hülle(SPF_senker_t* s, SEM_datentyp_t* r_dt);
static void senker_fremd_hülle_senken(
    SPF_senker_t* s, SPF_ir_routine_t* r, SEM_datentyp_t* r_dt, BIS_text_t name, g32 zeiger, g32 versatz);
static void senker_hlsl_routine_merken(SPF_senker_t* s, g32 id, SYN_knoten_t* dekl, SEM_datentyp_t* datentyp);
static void senker_hlsl_aufruf_merken(SPF_senker_t* s, const SYN_knoten_t* knoten, g32 ziel);
static g32 senker_c_variadischer_aufruf_senken(SPF_senker_t* s, SYN_knoten_t* knoten, SPF_ir_routine_t* hülle, SEM_datentyp_t* r_dt);
static void senker_kompositum_in_ziel_senken(SPF_senker_t* s, SYN_knoten_t* knoten, g32 ziel_adr, SEM_datentyp_t* ziel_dt);
static void senker_standardwerte(SPF_senker_t* s, g32 adr, SEM_datentyp_t* dt);
static g32 senker_standardwert(SPF_senker_t* s, SEM_datentyp_t* dt, SPF_ir_typ_e ir_typ);
static g32 senker_adresse_versetzen(SPF_senker_t* s, g32 adr, g64 versatz);
static void senker_ausgabe_anweisung_senken(SPF_senker_t* s, SYN_knoten_t* ausdruck);
static void senker_ausgabe_helfer_senken(SPF_senker_t* s);
static g32 senker_bündel_alle(SPF_senker_t* s, g32 zahl, SPF_ir_typ_e typ);
static g32 senker_bündel_konst(SPF_senker_t* s, SPF_ir_typ_e typ, SPF_ir_bündel_t b);
static g32 senker_bündel_fügen(SPF_senker_t* s, g32 unten, g32 oben);

static w32
senker_ist_aggregat(SEM_datentyp_t* dt)
{
    if (dt == NULL)
    {
        return false;
    }
    return dt->art == SPF_DATENTYP_ART_SCHABLONE ||
           dt->art == SPF_DATENTYP_ART_VEREINIGUNG ||
           dt->art == SPF_DATENTYP_ART_FELD ||
           dt->art == SPF_DATENTYP_ART_TEXT ||
           dt->art == SPF_DATENTYP_ART_CODE ||
           (dt->art == SPF_DATENTYP_ART_VARIANTE && dt->variante.hat_payload) ||
           sem_datentyp_ist_dyn_zeiger(dt);
}

// Typen ohne Speicher (Einheit, leere Schablonen/Vereinigungen und feste Felder daraus): nichts laden, speichern oder kopieren
static w32
senker_ist_größenlos(SEM_datentyp_t* dt)
{
    if (dt == NULL || dt->größe > 0)
    {
        return false;
    }
    return dt->art == SPF_DATENTYP_ART_EINHEIT ||
           dt->art == SPF_DATENTYP_ART_SCHABLONE ||
           dt->art == SPF_DATENTYP_ART_VEREINIGUNG ||
           (dt->art == SPF_DATENTYP_ART_FELD && dt->feld.anzahl >= 0);
}

static g64
senker_datentyp_größe(SEM_datentyp_t* dt)
{
    if (dt == NULL)
    {
        return 8;
    }
    if (senker_ist_größenlos(dt))
    {
        return 0;
    }
    if (dt->größe > 0)
    {
        return dt->größe;
    }
    g64 ir_gr = spf_ir_typ_byte_größe(spf_ir_typ_von_datentyp(dt));
    return ir_gr > 0 ? ir_gr : 8;
}

// Wie viele Bytes die Routine vom Typ `r_dt` als Verbund `rückgabe` liefert (SPF_ir_routine_t.rückgabe_bytes).
// Aufrufer und Routine müssen auf dieselbe Zahl kommen, auch über Routinenwerte und `*dyn`
static g64
senker_rückgabe_bytes(SEM_datentyp_t* r_dt, SEM_datentyp_t* rückgabe)
{
    SEM_datentyp_t* dt = sem_datentyp_voll(rückgabe);
    if (r_dt == NULL || r_dt->art != SPF_DATENTYP_ART_ROUTINE || bis_feld_anzahl(r_dt->routine.rückgaben) > 1 ||
        !senker_ist_aggregat(dt))
    {
        return 0;
    }
    return senker_datentyp_größe(dt);
}

// SPF_ir_anweisung_t.breite_ergebnisse für einen Aufruf über einen Wert vom Typ `r_dt`
static n32
senker_breite_ergebnisse(const SEM_datentyp_t* r_dt)
{
    n32 erg = 0;
    g32 anzahl = r_dt != NULL && r_dt->art == SPF_DATENTYP_ART_ROUTINE ? bis_feld_anzahl(r_dt->routine.rückgaben) : 0;
    for (g32 k = 0; k < anzahl && k < 32; ++k)
    {
        SPF_ir_typ_e typ = spf_ir_typ_von_datentyp(*(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.rückgaben, k));
        erg |= spf_ir_typ_ist_breites_bündel(typ) ? (n32)1 << k : 0;
    }
    return erg;
}

static SPF_ir_typ_e
senker_wert_typ(SPF_senker_t* s, g32 wert_id)
{
    if (s->aktuelle_routine == NULL ||
        wert_id < 0 ||
        (n64)wert_id >= bis_sf_anzahl(&s->aktuelle_routine->wert_typen))
    {
        return SPF_IR_TYP_EINHEIT;
    }
    return bis_sf_wert(&s->aktuelle_routine->wert_typen, (n64)wert_id);
}

static w32
senker_block_abgeschlossen(SPF_senker_t* s)
{
    if (s->aktuelle_routine == NULL || s->aktueller_block < 0)
    {
        return true;
    }
    SPF_ir_block_t* b = bis_sf_element(&s->aktuelle_routine->blöcke, (n64)s->aktueller_block);
    return b == NULL || b->abgeschlossen;
}

// Ort einer Quellstelle in der IR
static SPF_ir_ort_t
senker_ir_ort(SPF_senker_t* s, const SPF_stelle_t* stelle)
{
    if (spf_stelle_text(stelle).daten == NULL)
    {
        return (SPF_ir_ort_t){0};
    }
    if (s->ort_quelle_daten != spf_stelle_text(stelle).daten)
    {
        s->ort_quelle_daten = spf_stelle_text(stelle).daten;
        s->ort_quelle = spf_ir_quelle_eintragen(s->speicher, s->modul, spf_stelle_datei(stelle), spf_stelle_text(stelle));
    }
    return (SPF_ir_ort_t){ .quelle = s->ort_quelle, .versatz = stelle->versatz };
}

static void
senker_ort_setzen(SPF_senker_t* s, const SYN_knoten_t* knoten)
{
    if (knoten != NULL && spf_stelle_text(&knoten->spanne.von).daten != NULL)
    {
        s->ort = knoten->spanne.von;
    }
}

// Das letzte Zeichen von `knoten`, bei einem Block die schließende Klammer
static void
senker_ort_ans_ende_setzen(SPF_senker_t* s, const SYN_knoten_t* knoten)
{
    if (knoten != NULL && spf_stelle_text(&knoten->spanne.von).daten != NULL && knoten->spanne.bis.versatz > 0)
    {
        s->ort = knoten->spanne.von;
        s->ort.versatz = knoten->spanne.bis.versatz - 1;
    }
}

// Der Rumpf einer Routine beginnt
static void
senker_routine_beginnen(SPF_senker_t* s, const SYN_knoten_t* dekl)
{
    s->ort = (SPF_stelle_t){0};
    senker_ort_setzen(s, dekl);
    s->aktuelle_routine->ort = senker_ir_ort(s, &s->ort);
    if (dekl->art == AST_KNOTEN_DEKLARATION_ROUTINE && dekl->deklaration->routine.ausdruck != NULL &&
        dekl->deklaration->routine.ausdruck->ausdruck != NULL)
    {
        s->aktuelle_routine->prozessor =
            (SPF_prozessor_stufe_e)dekl->deklaration->routine.ausdruck->ausdruck->routine.prozessor;
    }
}

// Wächst das Programm stückweise (REPL)? Dann müssen auch erzeugte Routinen und Globale von Stück zu Stück denselben
// Namen tragen, gezählt werden sie darum nicht: Die VM erkennt sie daran wieder
static w32
senker_wächst(const SPF_senker_t* s)
{
    return s->schöpfer != NULL && s->schöpfer->fortsetzung != NULL;
}

// Lief der Anfangswert an dieser Stelle schon in einem früheren Stück? In frischem Speicher zählt das nicht
static w32
senker_schon_gelaufen(const SPF_senker_t* s, const SPF_modul_t* modul, const SPF_spanne_t* spanne)
{
    return (!s->nur_anfangswerte || s->in_sitzung) &&
        spf_schöpfer_schon_gelaufen(s->schöpfer, modul, &spanne->von);
}

static BIS_text_t senker_selbst_typ_text(SPF_senker_t* s, SEM_datentyp_t* dt, w32 schlüssel, g32 tiefe);
static w32 senker_selbst_ist_aufruf(BIS_text_t name);
static void senker_selbst_aufruf_merken(
    SPF_senker_t* s, BIS_text_t name, BIS_text_t datei, g32 routine_id, const SEM_datentyp_t* r_dt);

static BIS_text_t
senker_typ_name(SPF_senker_t* s, const char* anfang, SEM_datentyp_t* dt)
{
    BIS_text_t typ = senker_selbst_typ_text(s, dt, true, 0);
    size_t länge = strlen(anfang);
    char* name = (char*)s->speicher->Anfordern(s->speicher, (g64)länge + typ.größe + 1);
    memcpy(name, anfang, länge);
    memcpy(name + länge, typ.daten, (size_t)typ.größe);
    name[(g64)länge + typ.größe] = '\0';
    return (BIS_text_t){ .daten = name, .größe = (g64)länge + typ.größe };
}

static g32 senker_emit(SPF_senker_t* s, SPF_ir_anweisung_t anw, w32 mit_ziel);
static g32 senker_rufstelle(SPF_senker_t* s);
static void senker_panik_stelle(SPF_senker_t* s, SPF_ir_anweisung_t* anw);

static g32
senker_emit(SPF_senker_t* s, SPF_ir_anweisung_t anw, w32 mit_ziel)
{
    if (senker_block_abgeschlossen(s))
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }
    senker_panik_stelle(s, &anw);
    if (anw.op == SPF_IR_OP_AUFRUF || anw.op == SPF_IR_OP_AUFRUF_INDIREKT || anw.panik_routine > 0)
    {
        anw.rufstelle = senker_rufstelle(s);
    }

    if (mit_ziel && anw.typ != SPF_IR_TYP_EINHEIT)
    {
        anw.ziel = spf_ir_wert_neu(s->speicher, s->aktuelle_routine, anw.typ);
    }
    else
    {
        anw.ziel = SPF_IR_WERT_UNGÜLTIG;
    }

    if (anw.op == SPF_IR_OP_KONST_GANZ)
    {
        anw.ganz_wert = spf_ir_ganz_kürzen(anw.ganz_wert, anw.typ); // ein Wert aus `#!` kommt als bloße Bits
    }
    anw.standard_wirt = s->senkt_standard_wirt && anw.op == SPF_IR_OP_VTABLE_ADRESSE;
    anw.typ_trennt = s->zugriff_getypt && (anw.op == SPF_IR_OP_LADEN || anw.op == SPF_IR_OP_SPEICHERN);
    anw.ort = senker_ir_ort(s, &s->ort);
    spf_ir_anweisung_anfügen(s->speicher, s->aktuelle_routine, s->aktueller_block, anw);
    return anw.ziel;
}

// Merkt an der Routine, dass sie einen Speicherwirt aus der umgebung liest (spf_ir_fremd_erreichbar)
static void
senker_standardwirt_zugriff_merken(SPF_senker_t* s, const SYN_knoten_t* knoten)
{
    if (knoten == NULL || knoten->art != AST_KNOTEN_AUSDRUCK_EIGENSCHAFT || s->aktuelle_routine == NULL)
    {
        return;
    }
    const SYN_knoten_t* basis = knoten->ausdruck->eigenschaft.basis;
    const SYN_knoten_t* eig = knoten->ausdruck->eigenschaft.eigenschaft;
    SEM_datentyp_t* dt = basis != NULL ? basis->datentyp : NULL;
    if (dt != NULL && dt->art == SPF_DATENTYP_ART_ZEIGER)
    {
        dt = dt->zeiger.basis;
    }
    if (dt == NULL || dt->art != SPF_DATENTYP_ART_SCHABLONE || !dt->ist_umgebung || eig == NULL)
    {
        return;
    }
    BIS_text_t name = eig->ausdruck->bezeichner.wert;
    if (bis_text_ist_gleich(name, bis_text("speicherwirt")) || bis_text_ist_gleich(name, bis_text("temp_speicherwirt")))
    {
        s->aktuelle_routine->liest_standardwirt = true;
    }
}

static g32
senker_konst_128(SPF_senker_t* s, SPF_ir_typ_e typ, g64 unten, g64 oben)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KONST_GANZ,
        .typ = typ,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = unten,
        .ganz_hoch = oben,
    };
    return senker_emit(s, a, true);
}

static g32
senker_konst_ganz(SPF_senker_t* s, SPF_ir_typ_e typ, g64 wert)
{
    SPF_ir_anweisung_t a = {
        // Auch »nichts zurückgegeben« kommt hier an, dann mit 0 in jedem Typ
        .op = spf_ir_typ_ist_bündel(typ) ? SPF_IR_OP_KONST_BÜNDEL : SPF_IR_OP_KONST_GANZ,
        .typ = typ,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = wert,
        .ganz_hoch = spf_ir_typ_ist_128(typ) && wert < 0 ? -1 : 0,
    };
    return senker_emit(s, a, true);
}

static g32
senker_konst_dezimal(SPF_senker_t* s, SPF_ir_typ_e typ, d64 wert)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KONST_DEZIMAL,
        .typ = typ,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .dezimal_wert = wert,
    };
    return senker_emit(s, a, true);
}

static g32 senker_konst_bool(SPF_senker_t* s, w32 wert);

// Konstante Ganzzahl (oder Bool) im Typ der Verwendung; steht dort eine Kommazahl, entsteht sie als solche
static g32
senker_zahl_konstante(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    SPF_ir_typ_e t = spf_ir_typ_von_datentyp(knoten->datentyp);
    g64 wert = knoten->symbol->konst_ganz_wert;
    if (t == SPF_IR_TYP_BOOL)
    {
        return senker_konst_bool(s, wert != 0);
    }
    if (spf_ir_typ_ist_dezimal(t))
    {
        w32 vorzeichenlos = knoten->symbol->datentyp != NULL &&
            sem_datentyp_ist_vorzeichenlos(knoten->symbol->datentyp);
        return senker_konst_dezimal(s, t, vorzeichenlos ? (d64)(n64)wert : (d64)wert);
    }
    return senker_konst_ganz(s, spf_ir_typ_ist_ganzzahl(t) ? t : SPF_IR_TYP_G64, wert);
}

// Kennzeichnet eine eben erzeugte Dezimalkonstante als untypisiert (siehe senker_literal_als_d64)
static g32
senker_als_untypisiert(SPF_senker_t* s, g32 wert_id)
{
    if (wert_id != SPF_IR_WERT_UNGÜLTIG)
    {
        SPF_ir_block_t* block = bis_sf_element(&s->aktuelle_routine->blöcke, (n64)s->aktueller_block);
        SPF_ir_anweisung_t* a = bis_sf_element(&block->anweisungen, bis_sf_anzahl(&block->anweisungen) - 1);
        if (a->ziel == wert_id && a->op == SPF_IR_OP_KONST_DEZIMAL)
        {
            a->ganz_wert = 1;
        }
    }
    return wert_id;
}

static g32
senker_konst_bool(SPF_senker_t* s, w32 wert)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KONST_BOOL,
        .typ = SPF_IR_TYP_BOOL,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = wert ? 1 : 0,
    };
    return senker_emit(s, a, true);
}

static g32 senker_emit_alloka(SPF_senker_t* s, g64 byte_größe);
static void senker_emit_kopieren(SPF_senker_t* s, g32 ziel_adr, g32 quell_adr, g64 byte_größe);

// Adresse des unveränderlichen Verbunds eines Textes aus dem Textpool; nur lesen, nie als Wert weitergeben
static g32
senker_text_pool_adresse(SPF_senker_t* s, BIS_text_t text)
{
    g32 idx = spf_ir_text_internieren(s->speicher, s->modul, text);
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KONST_TEXT,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = idx,
    };
    return senker_emit(s, a, true);
}

// Text-Wert: eine eigene Kopie, denn wie jeder Verbund darf er über Zeiger überschrieben werden
static g32
senker_konst_text(SPF_senker_t* s, BIS_text_t text)
{
    g32 quelle = senker_text_pool_adresse(s, text);
    g32 ziel = senker_emit_alloka(s, 16);
    senker_emit_kopieren(s, ziel, quelle, 16);
    return ziel;
}

// Eingebettete Binärdaten (#einbetten): wie Text ein 16-Byte-Verbund { daten; länge } auf den Konstantenpool
static g32
senker_konst_daten(SPF_senker_t* s, BIS_text_t daten)
{
    g32 idx = spf_ir_daten_internieren(s->speicher, s->modul, daten);
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KONST_TEXT,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = idx,
    };
    g32 quelle = senker_emit(s, a, true);
    g32 ziel = senker_emit_alloka(s, 16);
    senker_emit_kopieren(s, ziel, quelle, 16);
    return ziel;
}

// `a op b` für zwei Text-Werte (byteweise, bei UTF-8 in der Reihenfolge der Codepunkte)
static g32
senker_text_vergleich(SPF_senker_t* s, SPF_ir_op_e op, g32 a, g32 b)
{
    SPF_ir_anweisung_t vergleich = {
        .op = SPF_IR_OP_TEXT_VERGLEICHEN,
        .typ = SPF_IR_TYP_G32,
        .op1 = a,
        .op2 = b,
    };
    SPF_ir_anweisung_t gegen_null = {
        .op = op,
        .typ = SPF_IR_TYP_BOOL,
        .op1 = senker_emit(s, vergleich, true),
        .op2 = senker_konst_ganz(s, SPF_IR_TYP_G32, 0),
    };
    return senker_emit(s, gegen_null, true);
}

static g32
senker_konst_nichts(SPF_senker_t* s)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KONST_NICHTS,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = 0,
    };
    return senker_emit(s, a, true);
}

// Untypisierte Dezimalliterale (`0,1`, auch hinter `K || …`) rechnen als D32, behalten aber ihre volle
// Genauigkeit, bis ihr Typ feststeht. Gehen sie nach D64, entsteht der Ausdruck dort neu; die Backends
// runden D32-Konstanten erst beim Laden. Liefert `SPF_IR_WERT_UNGÜLTIG` für alles andere.
static g32
senker_literal_als_d64(SPF_senker_t* s, g32 wert_id)
{
    SPF_ir_block_t* block = bis_sf_element(&s->aktuelle_routine->blöcke, (n64)s->aktueller_block);
    SPF_ir_anweisung_t quelle = { .op = SPF_IR_OP_SPRUNG };
    for (n64 i = bis_sf_anzahl(&block->anweisungen); i > 0; --i)
    {
        const SPF_ir_anweisung_t* a = bis_sf_element(&block->anweisungen, i - 1);
        if (a->ziel == wert_id)
        {
            quelle = *a;
            break;
        }
    }

    switch (quelle.op)
    {
        case SPF_IR_OP_KONST_DEZIMAL:
            return quelle.ganz_wert != 0 ? senker_konst_dezimal(s, SPF_IR_TYP_D64, quelle.dezimal_wert)
                                         : SPF_IR_WERT_UNGÜLTIG;
        case SPF_IR_OP_NEG:
        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_DIV:
        {
            if (quelle.typ != SPF_IR_TYP_D32)
            {
                return SPF_IR_WERT_UNGÜLTIG;
            }
            quelle.typ = SPF_IR_TYP_D64;
            quelle.op1 = senker_literal_als_d64(s, quelle.op1);
            if (quelle.op != SPF_IR_OP_NEG)
            {
                quelle.op2 = senker_literal_als_d64(s, quelle.op2);
            }
            if (quelle.op1 == SPF_IR_WERT_UNGÜLTIG ||
                (quelle.op != SPF_IR_OP_NEG && quelle.op2 == SPF_IR_WERT_UNGÜLTIG))
            {
                return SPF_IR_WERT_UNGÜLTIG;
            }
            return senker_emit(s, quelle, true);
        }
        default:
            return SPF_IR_WERT_UNGÜLTIG;
    }
}

static g32
senker_wert_anpassen(SPF_senker_t* s, g32 wert_id, SPF_ir_typ_e ziel_typ)
{
    if (wert_id == SPF_IR_WERT_UNGÜLTIG || ziel_typ == SPF_IR_TYP_EINHEIT)
    {
        return wert_id;
    }

    SPF_ir_typ_e quell_typ = senker_wert_typ(s, wert_id);
    if (quell_typ == ziel_typ || quell_typ == SPF_IR_TYP_EINHEIT)
    {
        return wert_id;
    }

    if (spf_ir_typ_ist_bündel(ziel_typ) && !spf_ir_typ_ist_bündel(quell_typ))
    {
        return senker_bündel_alle(s, wert_id, ziel_typ); // `v * 2,0`
    }

    if (quell_typ == SPF_IR_TYP_D32 && ziel_typ == SPF_IR_TYP_D64 && !senker_block_abgeschlossen(s))
    {
        g32 literal = senker_literal_als_d64(s, wert_id);
        if (literal != SPF_IR_WERT_UNGÜLTIG)
        {
            return literal;
        }
    }

    if ((spf_ir_typ_ist_ganzzahl(quell_typ) || spf_ir_typ_ist_dezimal(quell_typ) || quell_typ == SPF_IR_TYP_BOOL) &&
        (spf_ir_typ_ist_ganzzahl(ziel_typ) || spf_ir_typ_ist_dezimal(ziel_typ) || ziel_typ == SPF_IR_TYP_BOOL))
    {
        SPF_ir_anweisung_t a = {
            .op = SPF_IR_OP_WANDELN,
            .typ = ziel_typ,
            .op1 = wert_id,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = (g64)quell_typ,
        };
        return senker_emit(s, a, true);
    }

    return wert_id;
}

static void
senker_emit_sprung(SPF_senker_t* s, g32 ziel_block)
{
    if (senker_block_abgeschlossen(s))
    {
        return;
    }

    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_SPRUNG,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .block_dann = ziel_block,
        .block_sonst = SPF_IR_BLOCK_UNGÜLTIG,
    };
    senker_emit(s, a, false);
}

static void
senker_emit_verzweigung(SPF_senker_t* s, g32 bedingung, g32 dann_block, g32 sonst_block)
{
    if (senker_block_abgeschlossen(s))
    {
        return;
    }

    g32 bed = senker_wert_anpassen(s, bedingung, SPF_IR_TYP_BOOL);
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_VERZWEIGUNG,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = bed,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .block_dann = dann_block,
        .block_sonst = sonst_block,
    };
    senker_emit(s, a, false);
}

static void senker_emit_rückgabe(SPF_senker_t* s, g32 wert_id);
static g32 senker_emit_alloka(SPF_senker_t* s, g64 byte_größe);

static w32
senker_sicherheits_prüfungen_aktiv(SPF_senker_t* s)
{
    return s->sicherheits_modus == SPF_SICHERHEIT_DEBUG ||
           s->sicherheits_modus == SPF_SICHERHEIT_RELEASE_SICHER;
}

static void
senker_emit_panik(SPF_senker_t* s, const char* meldung)
{
    if (senker_block_abgeschlossen(s))
    {
        return;
    }
    g32 tidx = spf_ir_text_internieren(s->speicher, s->modul, bis_text((char*)meldung));
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_PANIK,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = tidx,
    };
    senker_emit(s, a, false);
}

// Ob der Prozessor `stufe` kann. Bei `#!` heißt es `unwahr`: Wo das Programm später läuft, weiß dort niemand
static g32
senker_prozessor_kann(SPF_senker_t* s, SPF_prozessor_stufe_e stufe, w32 am_eintritt)
{
    if (s->nur_anfangswerte)
    {
        return senker_konst_bool(s, false);
    }
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_PROZESSOR_KANN,
        .typ = SPF_IR_TYP_BOOL,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = stufe,
        .ganz_hoch = am_eintritt ? 1 : 0,
    };
    return senker_emit(s, a, true);
}

// Eine Routine mit `#prozessor` prüft mit Sicherheitsprüfungen beim Eintritt, ob sie hier laufen kann
static void
senker_prozessor_prüfen(SPF_senker_t* s)
{
    SPF_prozessor_stufe_e stufe = s->aktuelle_routine->prozessor;
    if (stufe == SPF_PROZESSOR_GRUND || s->nur_anfangswerte || !senker_sicherheits_prüfungen_aktiv(s) ||
        senker_block_abgeschlossen(s))
    {
        return;
    }
    g32 kann = senker_prozessor_kann(s, stufe, true);
    g32 fehlt = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("prozessor_fehlt"))->id;
    g32 weiter = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("prozessor_kann"))->id;
    senker_emit_verzweigung(s, kann, weiter, fehlt);
    s->aktueller_block = fehlt;
    senker_emit_panik(s, "Diese Routine verlangt AVX2, und dieser Prozessor kann es nicht: vorher Prozessor/Kann(/Avx2) fragen");
    s->aktueller_block = weiter;
}

// --- Stapelverlauf ------------------------------------------------------------------------------

// Rufstelle der aktuellen Routine an der aktuellen Quellstelle, 0 ohne `Stapelverlauf` im Programm
static g32
senker_rufstelle(SPF_senker_t* s)
{
    if (s->stapelverlauf == 0 || s->semantik == NULL || s->semantik->umgebung_plan == NULL ||
        !s->semantik->umgebung_plan->verlauf_benutzt)
    {
        return 0;
    }
    g32 id = s->aktuelle_routine->id;
    SPF_ir_ort_t ort = senker_ir_ort(s, &s->ort);
    if (s->rufstelle > 0 && s->rufstelle_routine == id && s->rufstelle_ort.quelle == ort.quelle &&
        s->rufstelle_ort.versatz == ort.versatz)
    {
        return s->rufstelle;
    }

    SPF_ir_rufstelle_t neu = { .routine = -1 };
    // Diese Routinen und alles, was sie rufen, stehen über der Stelle, um die es geht
    if (!s->in_ortsroutine && id != s->stapelverlauf - 1 && id != s->panik_melden - 1 && id != s->panik_grund_melden - 1)
    {
        spf_quelle_zeiger_setzen(&s->ort_zeiger, spf_stelle_text(&s->ort), s->ort.versatz, &neu.zeile, &neu.spalte);
        neu.routine = spf_ir_text_internieren(s->speicher, s->modul, spf_ir_kurzname(s->aktuelle_routine->name));
        neu.datei = spf_ir_text_internieren(s->speicher, s->modul,
            spf_stelle_datei(&s->ort).daten != NULL ? spf_stelle_datei(&s->ort) : bis_text(""));
    }
    bis_sf_hinzufügen(s->speicher, &s->modul->rufstellen, neu);
    s->rufstelle = (g32)bis_sf_anzahl(&s->modul->rufstellen);
    s->rufstelle_routine = id;
    s->rufstelle_ort = ort;
    return s->rufstelle;
}

// --- umgebung/panik_steuerung -------------------------------------------------------------------

static w32
senker_panik_aktiv(SPF_senker_t* s)
{
    return s->panik_melden > 0 && s->panik_grund_melden > 0 && s->semantik != NULL &&
           s->semantik->umgebung_plan != NULL && s->semantik->umgebung_plan->panik_benutzt;
}

static g32
senker_panik_text(SPF_senker_t* s, BIS_text_t text)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KONST_TEXT,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = spf_ir_text_internieren(s->speicher, s->modul, text),
    };
    return senker_emit(s, a, true);
}

static g32
senker_panik_zahl(SPF_senker_t* s, g32 wert)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KONST_GANZ,
        .typ = SPF_IR_TYP_N32,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = wert,
    };
    return senker_emit(s, a, true);
}

// Ruft `ziel(erstes; datei; zeile; spalte)` mit der aktuellen Quellstelle
static void
senker_panik_ruf(SPF_senker_t* s, g32 ziel, g32 erstes)
{
    g32 zeile = 0;
    g32 spalte = 0;
    spf_quelle_zeiger_setzen(&s->ort_zeiger, spf_stelle_text(&s->ort), s->ort.versatz, &zeile, &spalte);
    BIS_text_t datei = spf_stelle_datei(&s->ort).daten != NULL ? spf_stelle_datei(&s->ort) : bis_text("");
    g32 werte[4];
    werte[0] = erstes;
    werte[1] = senker_panik_text(s, datei);
    werte[2] = senker_panik_zahl(s, zeile);
    werte[3] = senker_panik_zahl(s, spalte);

    SPF_ir_anweisung_t ruf = {
        .op = SPF_IR_OP_AUFRUF,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = ziel,
        .arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente),
        .arg_anzahl = 4,
    };
    for (g32 i = 0; i < 4; ++i)
    {
        bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, werte[i]);
    }
    senker_emit(s, ruf, false);
}

// Routine `(grund)` für die Rechenfallen an der aktuellen Stelle: VM und Maschinencode kennen
// dort nur den Grund, die Quellstelle steckt in der Routine
static g32
senker_panik_ortsroutine(SPF_senker_t* s)
{
    if (s->ort_routine > 0 && s->ort_routine_text == (const n8*)spf_stelle_text(&s->ort).daten &&
        s->ort_routine_versatz == s->ort.versatz)
    {
        return s->ort_routine - 1;
    }

    char name[48];
    int länge = snprintf(name, sizeof(name), "__panik_ort_%lld", (long long)bis_sf_anzahl(&s->modul->routinen));
    char* kopie = (char*)s->speicher->Anfordern(s->speicher, (g64)länge + 1);
    memcpy(kopie, name, (size_t)länge + 1);

    SPF_ir_routine_t* r = spf_ir_routine_hinzufügen(s->speicher, s->modul, bis_text(kopie), SPF_IR_TYP_EINHEIT);
    bis_sf_hinzufügen(s->speicher, &r->parameter_typen, SPF_IR_TYP_N64);
    bis_sf_hinzufügen(s->speicher, &r->parameter_namen, bis_text("grund"));
    bis_sf_hinzufügen(s->speicher, &r->parameter_nische, false);
    if (senker_wächst(s))
    {
        r->name = bis_text("__panik_ort");
        r->ort = senker_ir_ort(s, &s->ort);
    }

    SPF_ir_routine_t* alt_routine = s->aktuelle_routine;
    g32 alt_block = s->aktueller_block;
    s->aktuelle_routine = r;
    s->aktueller_block = spf_ir_block_hinzufügen(s->speicher, r, bis_text("einstieg"))->id;

    SPF_ir_anweisung_t grund = {
        .op = SPF_IR_OP_PARAMETER,
        .typ = SPF_IR_TYP_N64,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = 0,
    };
    s->in_ortsroutine = true;
    senker_panik_ruf(s, s->panik_grund_melden - 1, senker_emit(s, grund, true));
    s->in_ortsroutine = false;
    senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);

    s->aktuelle_routine = alt_routine;
    s->aktueller_block = alt_block;
    s->ort_routine = r->id + 1;
    s->ort_routine_text = (const n8*)spf_stelle_text(&s->ort).daten;
    s->ort_routine_versatz = s->ort.versatz;
    return r->id;
}

// Vor jeder Anweisung, die in eine Panik führen kann
static void
senker_panik_stelle(SPF_senker_t* s, SPF_ir_anweisung_t* anw)
{
    if (!senker_panik_aktiv(s))
    {
        return;
    }
    switch (anw->op)
    {
        case SPF_IR_OP_PANIK:
        {
            if (anw->ganz_hoch != 0)
            {
                return;
            }
            g32 nachricht = anw->op1;
            if (nachricht == SPF_IR_WERT_UNGÜLTIG)
            {
                BIS_text_t meldung = bis_sf_wert(&s->modul->texte, (n64)anw->ganz_wert);
                // Die festen Meldungen beginnen mit »VM: «, das gehört nicht zur Nachricht
                if (meldung.größe >= 4 && memcmp(meldung.daten, "VM: ", 4) == 0)
                {
                    meldung = bis_text((char*)meldung.daten + 4);
                }
                nachricht = senker_panik_text(s, meldung);
            }
            senker_panik_ruf(s, s->panik_melden - 1, nachricht);
        } break;

        // »Panik(meldung)«: gemeldet wird die Stelle des Aufrufs
        case SPF_IR_OP_AUFRUF:
        {
            if (s->panik_builtin > 0 && anw->ganz_wert == s->panik_builtin - 1 && anw->arg_anzahl == 1)
            {
                g32 nachricht = bis_sf_wert(&s->aktuelle_routine->aufruf_argumente, (n64)anw->arg_start);
                senker_panik_ruf(s, s->panik_melden - 1, nachricht);
            }
        } break;

        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_NEG:
        {
            if (senker_sicherheits_prüfungen_aktiv(s) && spf_ir_typ_ist_ganzzahl(spf_ir_typ_bahn(anw->typ)))
            {
                anw->panik_routine = senker_panik_ortsroutine(s) + 1;
            }
        } break;

        case SPF_IR_OP_DIV:
        case SPF_IR_OP_MOD:
        {
            anw->panik_routine = senker_panik_ortsroutine(s) + 1;
        } break;

        default:
            break;
    }
}

static g32
senker_umgebung_laden(SPF_senker_t* s)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_UMGEBUNG_LADEN,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
    };
    return senker_emit(s, a, true);
}

static void
senker_umgebung_setzen(SPF_senker_t* s, g32 adr)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_UMGEBUNG_SETZEN,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = adr,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
    };
    senker_emit(s, a, false);
}

static g32
senker_nullwert(SPF_senker_t* s, SEM_datentyp_t* dt, SPF_ir_typ_e ir_typ)
{
    if (senker_ist_aggregat(dt))
    {
        return senker_emit_alloka(s, senker_datentyp_größe(dt));
    }
    if (spf_ir_typ_ist_dezimal(ir_typ))
    {
        return senker_konst_dezimal(s, ir_typ, 0.0);
    }
    if (spf_ir_typ_ist_bündel(ir_typ))
    {
        return senker_bündel_konst(s, ir_typ, (SPF_ir_bündel_t){ .teil = { 0, 0 } });
    }
    if (ir_typ == SPF_IR_TYP_BOOL)
    {
        return senker_konst_bool(s, false);
    }
    if (ir_typ == SPF_IR_TYP_ZEIGER)
    {
        return senker_konst_nichts(s);
    }
    return senker_konst_ganz(s, ir_typ == SPF_IR_TYP_EINHEIT ? SPF_IR_TYP_G32 : ir_typ, 0);
}

static g32
senker_emit_ergebnis(SPF_senker_t* s, g32 index, SPF_ir_typ_e typ)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_ERGEBNIS,
        .typ = typ == SPF_IR_TYP_EINHEIT ? SPF_IR_TYP_G32 : typ,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = index,
    };
    return senker_emit(s, a, true);
}

static void
senker_emit_mehrfach_rückgabe(SPF_senker_t* s, g32* werte, g32 anzahl)
{
    if (senker_block_abgeschlossen(s))
    {
        return;
    }

    if (anzahl <= 0)
    {
        senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
        return;
    }
    if (anzahl == 1)
    {
        senker_emit_rückgabe(s, werte[0]);
        return;
    }

    g32 arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
    for (g32 k = 0; k < anzahl; ++k)
    {
        SPF_ir_typ_e ziel_t = ((n64)k < bis_sf_anzahl(&s->aktuelle_routine->rückgabe_typen))
            ? bis_sf_wert(&s->aktuelle_routine->rückgabe_typen, (n64)k)
            : senker_wert_typ(s, werte[k]);
        g32 v = werte[k];
        if (v == SPF_IR_WERT_UNGÜLTIG)
        {
            v = senker_nullwert(s, NULL, ziel_t);
        }
        else
        {
            v = senker_wert_anpassen(s, v, ziel_t);
        }
        bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, v);
    }

    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_RÜCKGABE,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = bis_sf_wert(&s->aktuelle_routine->aufruf_argumente, (n64)arg_start),
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .arg_start = arg_start,
        .arg_anzahl = anzahl,
    };
    senker_emit(s, a, false);
}

static void
senker_emit_rückgabe(SPF_senker_t* s, g32 wert_id)
{
    if (senker_block_abgeschlossen(s))
    {
        return;
    }

    n64 mehr_anz = bis_sf_anzahl(&s->aktuelle_routine->rückgabe_typen);
    if (mehr_anz > 1 && wert_id == SPF_IR_WERT_UNGÜLTIG)
    {
        g32* vals = (g32*)s->speicher->Anfordern(s->speicher, (g64)mehr_anz * (g64)sizeof(g32));
        for (n64 k = 0; k < mehr_anz; ++k)
        {
            SPF_ir_typ_e kt = bis_sf_wert(&s->aktuelle_routine->rückgabe_typen, k);
            SEM_datentyp_t* kdt = (s->aktuelle_routine_dt != NULL && k < (n64)bis_feld_anzahl(s->aktuelle_routine_dt->routine.rückgaben))
                ? *(SEM_datentyp_t**)bis_feld_zgr_element(s->aktuelle_routine_dt->routine.rückgaben, (g32)k)
                : NULL;
            vals[k] = senker_standardwert(s, kdt, kt);
        }
        senker_emit_mehrfach_rückgabe(s, vals, (g32)mehr_anz);
        return;
    }

    g32 erg = wert_id;
    if (s->aktuelle_routine->rückgabe_typ != SPF_IR_TYP_EINHEIT)
    {
        if (erg == SPF_IR_WERT_UNGÜLTIG)
        {
            if (spf_ir_typ_ist_dezimal(s->aktuelle_routine->rückgabe_typ))
            {
                erg = senker_konst_dezimal(s, s->aktuelle_routine->rückgabe_typ, 0.0);
            }
            else if (s->aktuelle_routine->rückgabe_typ == SPF_IR_TYP_BOOL)
            {
                erg = senker_konst_bool(s, false);
            }
            else if (s->aktuelle_routine_dt != NULL && senker_ist_aggregat(s->aktuelle_routine_dt->routine.rückgabe))
            {
                erg = senker_emit_alloka(s, senker_datentyp_größe(s->aktuelle_routine_dt->routine.rückgabe));
            }
            else if (s->aktuelle_routine->rückgabe_typ == SPF_IR_TYP_ZEIGER)
            {
                erg = senker_konst_nichts(s);
            }
            else
            {
                erg = senker_konst_ganz(s, s->aktuelle_routine->rückgabe_typ, 0);
            }
        }
        else
        {
            erg = senker_wert_anpassen(s, erg, s->aktuelle_routine->rückgabe_typ);
        }
    }
    else
    {
        erg = SPF_IR_WERT_UNGÜLTIG;
    }

    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_RÜCKGABE,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = erg,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
    };
    senker_emit(s, a, false);
}

static g32
senker_emit_alloka(SPF_senker_t* s, g64 byte_größe)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_ALLOKA,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = byte_größe > 0 ? byte_größe : 8,
    };
    return senker_emit(s, a, true);
}

static g32
senker_emit_laden(SPF_senker_t* s, g32 adresse, SPF_ir_typ_e typ)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_LADEN,
        .typ = typ,
        .op1 = adresse,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
    };
    return senker_emit(s, a, true);
}

// Die Tabelle des Obervertrags am Platz `platz` (sem_dyn_ober_platz) von `tabelle`; mit -1 `tabelle` selbst
static g32
senker_ober_tabelle(SPF_senker_t* s, g32 tabelle, g32 platz)
{
    return platz < 0 ? tabelle
        : senker_emit_laden(s, senker_adresse_versetzen(s, tabelle, (g64)platz * 8), SPF_IR_TYP_ZEIGER);
}

// Wert vom Typ `dt` an `adresse` lesen: Aggregate bleiben Adressen, Einheit ist immer `nichts`
static g32
senker_wert_laden(SPF_senker_t* s, g32 adresse, SEM_datentyp_t* dt)
{
    if (senker_ist_aggregat(dt))
    {
        return adresse;
    }
    if (senker_ist_größenlos(dt))
    {
        return senker_konst_nichts(s);
    }
    return senker_emit_laden(s, adresse, spf_ir_typ_von_datentyp(dt));
}

// Liegt neben dem Feld noch etwas anderes an derselben Stelle? Das gibt es, wenn eine Schablone eine Vereinigung mit
// `mit` einbettet
static w32
senker_feld_ist_überlagert(const SEM_datentyp_t* dt, BIS_text_t name)
{
    const SEM_datentyp_schablone_eigenschaft_t* feld = NULL;
    g32 anzahl = bis_feld_anzahl(dt->schablone.eigenschaften);
    for (g32 i = 0; i < anzahl && feld == NULL; ++i)
    {
        const SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
        feld = e != NULL && bis_text_ist_gleich(e->name, name) ? e : NULL;
    }
    if (feld == NULL || feld->datentyp == NULL)
    {
        return true;
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        const SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
        // Eine eingebettete Schablone umfasst ihre Felder; diese stehen auch einzeln in der Liste
        if (e != NULL && e != feld && (e->datentyp == NULL || (e->datentyp->art != SPF_DATENTYP_ART_SCHABLONE &&
            e->versatz < feld->versatz + feld->datentyp->größe && feld->versatz < e->versatz + e->datentyp->größe)))
        {
            return true;
        }
    }
    return false;
}

// Zeigt der Zeiger `knoten` auf das, was sein Typ sagt? Nur was hier steht, gilt; `Umdeuten` gehört nicht dazu
static w32
senker_zeiger_ist_getypt(const SYN_knoten_t* knoten)
{
    while (knoten != NULL && knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
    {
        knoten = knoten->ausdruck->klammer.ausdruck;
    }
    return knoten != NULL &&
        (knoten->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER || knoten->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT ||
         knoten->art == AST_KNOTEN_AUSDRUCK_INDEX ||
         (knoten->art == AST_KNOTEN_AUSDRUCK_AUFRUF && !knoten->ausdruck->aufruf.ist_umdeuten));
}

// Zeiger verschiedener Typen zeigen nicht auf denselben Speicher (k/memory-safety-and-context.md). Gilt das für den
// Platz `knoten`? Nicht, wenn der Weg dorthin durch eine Vereinigung oder Variante führt
static w32
senker_weg_ist_getypt(const SYN_knoten_t* knoten)
{
    while (knoten != NULL)
    {
        const SYN_knoten_t* basis = NULL;
        switch (knoten->art)
        {
            case AST_KNOTEN_AUSDRUCK_KLAMMER:
                knoten = knoten->ausdruck->klammer.ausdruck;
                continue;
            case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
                return true;
            case AST_KNOTEN_AUSDRUCK_UNÄR:
                return knoten->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_DEREF &&
                    senker_zeiger_ist_getypt(knoten->ausdruck->unär.ausdruck);
            case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
                basis = knoten->ausdruck->eigenschaft.basis;
                break;
            case AST_KNOTEN_AUSDRUCK_INDEX:
                if (knoten->ausdruck->index.index_methode != NULL)
                {
                    return true; // liefert einen Zeiger auf das Element
                }
                basis = knoten->ausdruck->index.basis;
                break;
            default:
                return false;
        }
        if (basis == NULL)
        {
            return false;
        }
        if (basis->symbol != NULL && basis->symbol->art == SYM_MODUL)
        {
            return true;
        }
        const SEM_datentyp_t* basis_dt = basis->datentyp;
        w32 über_zeiger = basis_dt != NULL && basis_dt->art == SPF_DATENTYP_ART_ZEIGER;
        if (über_zeiger && knoten->art == AST_KNOTEN_AUSDRUCK_INDEX)
        {
            return senker_zeiger_ist_getypt(basis);
        }
        basis_dt = über_zeiger ? basis_dt->zeiger.basis : basis_dt;
        if (basis_dt == NULL)
        {
            return false;
        }
        if (basis_dt->art == SPF_DATENTYP_ART_FELD)
        {
            if (basis_dt->feld.anzahl == -1 && knoten->art == AST_KNOTEN_AUSDRUCK_INDEX)
            {
                return true; // die Elemente liegen hinter dem Zeiger der Sicht
            }
        }
        else if (basis_dt->art != SPF_DATENTYP_ART_SCHABLONE || knoten->art != AST_KNOTEN_AUSDRUCK_EIGENSCHAFT ||
            knoten->ausdruck->eigenschaft.eigenschaft == NULL ||
            senker_feld_ist_überlagert(basis_dt, SynAusdr_Text(knoten->ausdruck->eigenschaft.eigenschaft).wert))
        {
            return false;
        }
        if (über_zeiger)
        {
            return senker_zeiger_ist_getypt(basis);
        }
        knoten = basis;
    }
    return false;
}

static w32
senker_zugriff_ist_getypt(const SYN_knoten_t* knoten)
{
    const SEM_datentyp_t* dt = knoten != NULL ? knoten->datentyp : NULL;
    return dt != NULL && (dt->art == SPF_DATENTYP_ART_GANZE_ZAHL || dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL ||
        dt->art == SPF_DATENTYP_ART_ZEIGER) && senker_weg_ist_getypt(knoten);
}

// Der Kopf einer Sicht []T besteht aus einem Zeiger und einer N64
static w32
senker_sicht_ist_getypt(const SYN_knoten_t* sicht)
{
    return sicht != NULL && sicht->datentyp != NULL && sicht->datentyp->art == SPF_DATENTYP_ART_FELD &&
        sicht->datentyp->feld.anzahl == -1 && senker_weg_ist_getypt(sicht);
}

// Der Wert an `adresse`, dem Platz von `knoten`
static g32
senker_platz_laden(SPF_senker_t* s, g32 adresse, const SYN_knoten_t* knoten)
{
    s->zugriff_getypt = senker_zugriff_ist_getypt(knoten);
    g32 erg = senker_wert_laden(s, adresse, knoten->datentyp);
    s->zugriff_getypt = false;
    return erg;
}

// Schablone, aus der `knoten` ein Feld liest, wenn C sie beschreiben kann (k/ffi.md 5.4), sonst NULL.
// Ein Element eines festen Felds `[N]*T` zählt zum Feld, in dem es liegt.
static SEM_datentyp_t*
senker_c_schablone_des_felds(const SYN_knoten_t* knoten, BIS_text_t* feld_name)
{
    while (knoten != NULL)
    {
        if (knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
        {
            knoten = knoten->ausdruck->klammer.ausdruck;
            continue;
        }
        if (knoten->art != AST_KNOTEN_AUSDRUCK_INDEX)
        {
            break;
        }
        knoten = knoten->ausdruck->index.basis;
        const SEM_datentyp_t* feld = knoten != NULL ? knoten->datentyp : NULL;
        if (feld == NULL || feld->art != SPF_DATENTYP_ART_FELD || feld->feld.anzahl < 0)
        {
            return NULL;
        }
    }
    if (knoten == NULL || knoten->art != AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        return NULL;
    }
    const SYN_knoten_t* basis = knoten->ausdruck->eigenschaft.basis;
    const SYN_knoten_t* eig = knoten->ausdruck->eigenschaft.eigenschaft;
    SEM_datentyp_t* dt = basis != NULL ? basis->datentyp : NULL;
    if (dt != NULL && dt->art == SPF_DATENTYP_ART_ZEIGER)
    {
        dt = dt->zeiger.basis;
    }
    if (dt == NULL || eig == NULL || (dt->art != SPF_DATENTYP_ART_SCHABLONE && dt->art != SPF_DATENTYP_ART_VEREINIGUNG))
    {
        return NULL;
    }
    const SEM_datentyp_t* voll = dt->symbol != NULL ? dt->symbol->datentyp : NULL;
    if (!dt->ist_c_sichtbar && (voll == NULL || !voll->ist_c_sichtbar))
    {
        return NULL;
    }
    *feld_name = eig->ausdruck->bezeichner.wert;
    return dt;
}

// Gelesenes Zeigerfeld einer Schablone, die C beschreiben kann: Ein `*T` darf nicht null sein
static g32
senker_c_zeigerfeld_prüfen(SPF_senker_t* s, const SYN_knoten_t* knoten, g32 wert)
{
    if (knoten->datentyp == NULL || knoten->datentyp->art != SPF_DATENTYP_ART_ZEIGER ||
        !senker_sicherheits_prüfungen_aktiv(s) || senker_block_abgeschlossen(s))
    {
        return wert;
    }
    BIS_text_t feld = {0};
    SEM_datentyp_t* dt = senker_c_schablone_des_felds(knoten, &feld);
    if (dt == NULL)
    {
        return wert;
    }
    SPF_ir_anweisung_t cmp = {
        .op = SPF_IR_OP_GLEICH,
        .typ = SPF_IR_TYP_BOOL,
        .op1 = wert,
        .op2 = senker_konst_ganz(s, SPF_IR_TYP_ZEIGER, 0),
    };
    g32 ist_null = senker_emit(s, cmp, true);
    g32 b_panik = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("feld_null"))->id;
    g32 b_ok = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("feld_ok"))->id;
    senker_emit_verzweigung(s, ist_null, b_panik, b_ok);

    s->aktueller_block = b_panik;
    BIS_text_t typ = dt->symbol != NULL ? dt->symbol->name : bis_text("");
    char puffer[256];
    snprintf(puffer, sizeof(puffer),
        "Zeigerfeld '%.*s%s%.*s' ist null, darf es aber nicht sein; wo C null liefern kann, gehört Option[*T] hin",
        (int)typ.größe, typ.daten, typ.größe > 0 ? "/" : "", (int)feld.größe, feld.daten);
    g64 länge = (g64)strlen(puffer);
    char* meldung = s->speicher->Anfordern(s->speicher, länge + 1);
    memcpy(meldung, puffer, (size_t)länge + 1);
    senker_emit_panik(s, meldung);

    s->aktueller_block = b_ok;
    return wert;
}

static void
senker_emit_speichern(SPF_senker_t* s, g32 adresse, g32 wert, SPF_ir_typ_e ziel_typ)
{
    g32 angepasst = senker_wert_anpassen(s, wert, ziel_typ);
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_SPEICHERN,
        .typ = ziel_typ,
        .op1 = adresse,
        .op2 = angepasst,
    };
    senker_emit(s, a, false);
}

static void
senker_emit_kopieren(SPF_senker_t* s, g32 ziel_adr, g32 quell_adr, g64 byte_größe)
{
    if (byte_größe <= 0)
    {
        return;
    }

    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KOPIEREN,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = ziel_adr,
        .op2 = quell_adr,
        .ganz_wert = byte_größe,
    };
    senker_emit(s, a, false);
}

// Macht eine lokale Variable bekannt, auch dem Inspektor. Wo sie gilt, steht erst danach fest:
// senker_lokale_gelten_ab und senker_lokale_verlassen
static void
senker_lokal_eintragen(SPF_senker_t* s, SPF_senker_symbol_eintrag_t eintrag, w32 ist_parameter)
{
    SPF_ir_variable_t variable = {
        .name = eintrag.name,
        .datentyp = eintrag.datentyp,
        .adresse = eintrag.wert_id,
        .ist_parameter = ist_parameter,
        .quelle = senker_ir_ort(s, &s->ort).quelle,
        .von = -1,
        .bis = -1,
    };
    bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->variablen, variable);
    eintrag.variable = (g32)bis_sf_anzahl(&s->aktuelle_routine->variablen);
    bis_sf_hinzufügen(s->speicher, &s->lokale_symbole, eintrag);
}

// Die Variablen ab `erste`, deren Anfang noch offen ist, gelten ab `versatz`
static void
senker_lokale_gelten_ab(SPF_senker_t* s, n64 erste, g32 versatz)
{
    for (n64 i = erste; i < bis_sf_anzahl(&s->lokale_symbole); ++i)
    {
        SPF_senker_symbol_eintrag_t* e = bis_sf_element(&s->lokale_symbole, i);
        SPF_ir_variable_t* v = e->variable > 0
            ? bis_sf_element(&s->aktuelle_routine->variablen, (n64)e->variable - 1) : NULL;
        if (v != NULL && v->von < 0)
        {
            v->von = versatz;
        }
    }
}

// Verlässt den Bereich `bereich`: die Variablen ab `erste` gelten darin und danach nicht mehr
static void
senker_lokale_verlassen(SPF_senker_t* s, n64 erste, const SYN_knoten_t* bereich)
{
    if (bereich != NULL)
    {
        senker_lokale_gelten_ab(s, erste, bereich->spanne.von.versatz);
        for (n64 i = erste; i < bis_sf_anzahl(&s->lokale_symbole); ++i)
        {
            SPF_senker_symbol_eintrag_t* e = bis_sf_element(&s->lokale_symbole, i);
            if (e->variable > 0)
            {
                bis_sf_element(&s->aktuelle_routine->variablen, (n64)e->variable - 1)->bis = bereich->spanne.bis.versatz;
            }
        }
    }
    s->lokale_symbole.basis.anzahl = erste;
}

static SPF_senker_symbol_eintrag_t*
senker_lokal_suchen(SPF_senker_t* s, SEM_symbol_t* sym, BIS_text_t name)
{
    n64 anz = bis_sf_anzahl(&s->lokale_symbole);
    // Rueckwaerts suchen fuer korrektes Shadowing in inneren Bloecken
    for (n64 i = anz; i > 0; --i)
    {
        SPF_senker_symbol_eintrag_t* e = bis_sf_element(&s->lokale_symbole, i - 1);
        if (sym != NULL && e->symbol == sym)
        {
            return e;
        }
    }
    if (name.daten != NULL && name.größe > 0)
    {
        for (n64 i = anz; i > 0; --i)
        {
            SPF_senker_symbol_eintrag_t* e = bis_sf_element(&s->lokale_symbole, i - 1);
            if (bis_text_ist_gleich(e->name, name))
            {
                return e;
            }
        }
    }
    return NULL;
}

typedef enum SENKER_symbol_schlüssel_e
{
    SENKER_SYMBOL_ZEIGER,
    SENKER_SYMBOL_KNOTEN, // Knoten und Name: in `a, b | G32.` teilen sich verschiedene Namen einen Knoten
    SENKER_SYMBOL_NAME,
} SENKER_symbol_schlüssel_e;

static w32
senker_symbol_schlüssel_hat(const SPF_senker_symbol_eintrag_t* e, SENKER_symbol_schlüssel_e art, const SEM_symbol_t* sym, BIS_text_t name)
{
    switch (art)
    {
        case SENKER_SYMBOL_ZEIGER: return e->symbol == sym;
        case SENKER_SYMBOL_KNOTEN:
            return e->symbol != NULL && e->symbol->knoten == sym->knoten && bis_text_ist_gleich(e->symbol->name, sym->name);
        case SENKER_SYMBOL_NAME: return bis_text_ist_gleich(e->name, name);
    }
    return false;
}

static n64
senker_symbol_schlüssel_hash(SENKER_symbol_schlüssel_e art, const SEM_symbol_t* sym, BIS_text_t name)
{
    n64 erg = 0;
    switch (art)
    {
        case SENKER_SYMBOL_ZEIGER: erg = (n64)(uintptr_t)sym; break;
        case SENKER_SYMBOL_KNOTEN: erg = (n64)(uintptr_t)sym->knoten ^ bis_tabelle_hash_text(sym->name); break;
        case SENKER_SYMBOL_NAME: erg = bis_tabelle_hash_text(name); break;
    }
    // Zeiger enden auf Nullen: die hohen Bits einmischen
    erg = (erg ^ (n64)art) * 0x9E3779B97F4A7C15ULL;
    return erg ^ (erg >> 32);
}

// Platz im Index: der des Schlüssels oder der freie, an den er gehört
static g32*
senker_symbol_index_platz(SPF_senker_t* s, SENKER_symbol_schlüssel_e art, const SEM_symbol_t* sym, BIS_text_t name)
{
    n64 maske = (n64)s->modul_symbol_index_kapazität - 1;
    for (n64 i = senker_symbol_schlüssel_hash(art, sym, name) & maske;; i = (i + 1) & maske)
    {
        g32* platz = &s->modul_symbol_index[i];
        if (*platz == 0 || ((*platz - 1) % 3 == (g32)art &&
            senker_symbol_schlüssel_hat(bis_sf_element(&s->modul_symbole, (*platz - 1) / 3), art, sym, name)))
        {
            return platz;
        }
    }
}

// Je Schlüssel gilt der früheste Eintrag
static void
senker_symbol_indizieren(SPF_senker_t* s, g32 nummer)
{
    const SPF_senker_symbol_eintrag_t* e = bis_sf_element(&s->modul_symbole, nummer);
    for (g32 art = SENKER_SYMBOL_ZEIGER; art <= SENKER_SYMBOL_NAME; ++art)
    {
        w32 vorhanden = art == SENKER_SYMBOL_NAME ? e->name.daten != NULL && e->name.größe > 0
            : e->symbol != NULL && (art == SENKER_SYMBOL_ZEIGER || e->symbol->knoten != NULL);
        if (!vorhanden)
        {
            continue;
        }
        g32* platz = senker_symbol_index_platz(s, (SENKER_symbol_schlüssel_e)art, e->symbol, e->name);
        if (*platz == 0)
        {
            *platz = nummer * 3 + art + 1;
        }
    }
}

static void
senker_modul_symbol_hinzufügen(SPF_senker_t* s, SPF_senker_symbol_eintrag_t eintrag)
{
    bis_sf_hinzufügen(s->speicher, &s->modul_symbole, eintrag);
    g32 anz = (g32)bis_sf_anzahl(&s->modul_symbole);
    // Drei Schlüssel je Eintrag, höchstens drei Viertel belegt
    if (anz * 4 > s->modul_symbol_index_kapazität)
    {
        s->modul_symbol_index_kapazität = s->modul_symbol_index_kapazität > 0 ? s->modul_symbol_index_kapazität * 2 : 1024;
        g64 größe = (g64)s->modul_symbol_index_kapazität * (g64)sizeof(g32);
        s->modul_symbol_index = s->speicher->Anfordern(s->speicher, größe);
        memset(s->modul_symbol_index, 0, (size_t)größe);
        for (g32 i = 0; i < anz - 1; ++i)
        {
            senker_symbol_indizieren(s, i);
        }
    }
    senker_symbol_indizieren(s, anz - 1);
}

static SPF_senker_symbol_eintrag_t*
senker_modul_symbol_suchen(SPF_senker_t* s, SEM_symbol_t* sym, BIS_text_t name)
{
    if (s->modul_symbol_index_kapazität == 0)
    {
        return NULL;
    }
    if (sym != NULL)
    {
        g32 zeiger = *senker_symbol_index_platz(s, SENKER_SYMBOL_ZEIGER, sym, name);
        // Bei aus Modulen uebernommenen Symbol-Kopien auch knoten vergleichen
        g32 knoten = sym->knoten != NULL ? *senker_symbol_index_platz(s, SENKER_SYMBOL_KNOTEN, sym, name) : 0;
        g32 erster = zeiger == 0 || (knoten != 0 && knoten < zeiger) ? knoten : zeiger;
        if (erster != 0)
        {
            return bis_sf_element(&s->modul_symbole, (erster - 1) / 3);
        }
    }
    if (name.daten != NULL && name.größe > 0)
    {
        g32 platz = *senker_symbol_index_platz(s, SENKER_SYMBOL_NAME, NULL, name);
        return platz != 0 ? bis_sf_element(&s->modul_symbole, (platz - 1) / 3) : NULL;
    }
    return NULL;
}

// Vor dem `final` beim Verlassen der Routine: Ein Verbund ist hier nur eine Adresse, und was dort steht, darf das `final` schon
// ändern oder mit `Entsperren` anderen überlassen. Zurück geht der Wert von vorher, wie bei einer Zahl
static g32
senker_vor_final_sichern(SPF_senker_t* s, g32 wert, SEM_datentyp_t* dt)
{
    if (wert == SPF_IR_WERT_UNGÜLTIG || s->final_aktiv || bis_sf_anzahl(&s->final_stapel) == 0 ||
        !senker_ist_aggregat(dt) || senker_block_abgeschlossen(s))
    {
        return wert;
    }
    g32 platz = senker_emit_alloka(s, senker_datentyp_größe(dt));
    senker_emit_kopieren(s, platz, wert, senker_datentyp_größe(dt));
    return platz;
}

static void
senker_final_ausführen_bis(SPF_senker_t* s, n64 ziel_tiefe)
{
    if (s->final_aktiv)
    {
        return;
    }

    s->final_aktiv = true;
    n64 aktuell = bis_sf_anzahl(&s->final_stapel);
    for (n64 i = aktuell; i > ziel_tiefe; --i)
    {
        SPF_senker_abschluss_t eintrag = bis_sf_wert(&s->final_stapel, i - 1);
        if (senker_block_abgeschlossen(s))
        {
            break;
        }
        if (eintrag.final_anweisung != NULL)
        {
            senker_anweisung_senken(s, eintrag.final_anweisung);
        }
        else if (eintrag.ruft_abschluss)
        {
            SPF_ir_anweisung_t aufruf = {
                .op = SPF_IR_OP_AUFRUF,
                .typ = SPF_IR_TYP_EINHEIT,
                .op1 = SPF_IR_WERT_UNGÜLTIG,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = s->abschluss_routine - 1,
                .arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente),
            };
            senker_emit(s, aufruf, false);
        }
        else if (eintrag.ist_mit_rahmen)
        {
            if (eintrag.rahmen_ist_dyn)
            {
                g32 daten_zgr = senker_emit_laden(s, eintrag.rahmen_slot, SPF_IR_TYP_ZEIGER);
                g32 vt_slot = senker_adresse_versetzen(s, eintrag.rahmen_slot, 8);
                g32 vt_adr = senker_emit_laden(s, vt_slot, SPF_IR_TYP_ZEIGER);
                vt_adr = senker_ober_tabelle(s, vt_adr, eintrag.rahmen_dyn_ober_platz);
                g32 fn_slot = senker_adresse_versetzen(s, vt_adr, (g64)eintrag.rahmen_dyn_vtable_index * 8);
                g32 fn_id = senker_emit_laden(s, fn_slot, SPF_IR_TYP_G64);
                g32 arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
                bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, daten_zgr);
                SPF_ir_anweisung_t aufruf = {
                    .op = SPF_IR_OP_AUFRUF_INDIREKT,
                    .typ = SPF_IR_TYP_EINHEIT,
                    .op1 = fn_id,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .arg_start = arg_start,
                    .arg_anzahl = 1,
                };
                senker_emit(s, aufruf, false);
            }
            else if (eintrag.rahmen_beende_rid != SPF_IR_ROUTINE_UNGÜLTIG)
            {
                g32 ego_zgr = eintrag.rahmen_ist_zeiger
                    ? senker_emit_laden(s, eintrag.rahmen_slot, SPF_IR_TYP_ZEIGER)
                    : eintrag.rahmen_slot;
                g32 arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
                bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, ego_zgr);
                SPF_ir_anweisung_t aufruf = {
                    .op = SPF_IR_OP_AUFRUF,
                    .typ = SPF_IR_TYP_EINHEIT,
                    .op1 = SPF_IR_WERT_UNGÜLTIG,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .ganz_wert = eintrag.rahmen_beende_rid,
                    .arg_start = arg_start,
                    .arg_anzahl = 1,
                };
                senker_emit(s, aufruf, false);
            }
        }
        else if (eintrag.umgebung_wiederherstellen_adr != SPF_IR_WERT_UNGÜLTIG)
        {
            senker_umgebung_setzen(s, eintrag.umgebung_wiederherstellen_adr);
        }
    }
    s->final_aktiv = false;
}

static g32
senker_markierung_block_suchen_oder_anlegen(SPF_senker_t* s, BIS_text_t name)
{
    n64 anz = bis_sf_anzahl(&s->markierungen);
    for (n64 i = 0; i < anz; ++i)
    {
        SPF_senker_markierung_t* m = bis_sf_element(&s->markierungen, i);
        if (bis_text_ist_gleich(m->name, name))
        {
            return m->block_id;
        }
    }

    SPF_ir_block_t* b = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, name);
    SPF_senker_markierung_t neu = {
        .name = name,
        .block_id = b->id,
    };
    bis_sf_hinzufügen(s->speicher, &s->markierungen, neu);
    return b->id;
}

static g64 senker_schablone_feld_versatz(SEM_datentyp_t* schablone_dt, BIS_text_t name, SEM_datentyp_t** feld_dt_erg);

static SPF_ir_typ_e
senker_variante_tag_ir_typ(SEM_datentyp_t* var_dt)
{
    if (var_dt != NULL && var_dt->art == SPF_DATENTYP_ART_VARIANTE && var_dt->variante.tag_typ != NULL)
    {
        return spf_ir_typ_von_datentyp(var_dt->variante.tag_typ);
    }
    return SPF_IR_TYP_G32;
}

static w32
senker_variante_ist_nische(SEM_datentyp_t* var_dt)
{
    return var_dt != NULL && var_dt->art == SPF_DATENTYP_ART_VARIANTE && var_dt->variante.ist_nische;
}

// Tag einer Variante mit Nutzdaten lesen; bei einer Nische ergibt er sich aus dem Zeiger
static g32
senker_variante_tag_laden(SPF_senker_t* s, g32 adr, SEM_datentyp_t* var_dt)
{
    SPF_ir_typ_e tag_typ = senker_variante_tag_ir_typ(var_dt);
    if (!senker_variante_ist_nische(var_dt))
    {
        return senker_emit_laden(s, adr, tag_typ);
    }

    SPF_ir_anweisung_t cmp = {
        .op = SPF_IR_OP_UNGLEICH,
        .typ = SPF_IR_TYP_BOOL,
        .op1 = senker_emit_laden(s, adr, SPF_IR_TYP_ZEIGER),
        .op2 = senker_konst_ganz(s, SPF_IR_TYP_ZEIGER, 0),
    };
    g32 tag = senker_wert_anpassen(s, senker_emit(s, cmp, true), tag_typ);

    g64 leer = var_dt->variante.nische_leer_tag;
    g64 abstand = var_dt->variante.nische_voll_tag - leer;
    if (abstand != 1)
    {
        SPF_ir_anweisung_t mal = {
            .op = SPF_IR_OP_MUL_UMBRUCH, .typ = tag_typ, .op1 = tag, .op2 = senker_konst_ganz(s, tag_typ, abstand)};
        tag = senker_emit(s, mal, true);
    }
    if (leer != 0)
    {
        SPF_ir_anweisung_t plus = {
            .op = SPF_IR_OP_ADD_UMBRUCH, .typ = tag_typ, .op1 = tag, .op2 = senker_konst_ganz(s, tag_typ, leer)};
        tag = senker_emit(s, plus, true);
    }
    return tag;
}

static g32
senker_variante_einheit_erzeugen(SPF_senker_t* s, SEM_datentyp_t* var_dt, g32 vidx)
{
    if (var_dt == NULL || var_dt->art != SPF_DATENTYP_ART_VARIANTE ||
        vidx < 0 || vidx >= bis_feld_anzahl(var_dt->variante.einträge))
    {
        return senker_konst_ganz(s, SPF_IR_TYP_G32, 0);
    }

    SEM_datentyp_variante_eintrag_t* eintrag = bis_feld_zgr_element(var_dt->variante.einträge, vidx);
    SPF_ir_typ_e tag_typ = senker_variante_tag_ir_typ(var_dt);
    g32 tag_val = senker_konst_ganz(s, tag_typ, eintrag->tag);

    if (!var_dt->variante.hat_payload)
    {
        return tag_val;
    }

    g32 adr = senker_emit_alloka(s, senker_datentyp_größe(var_dt));
    if (var_dt->variante.ist_nische)
    {
        senker_emit_speichern(s, adr, senker_konst_ganz(s, SPF_IR_TYP_ZEIGER, 0), SPF_IR_TYP_ZEIGER);
    }
    else
    {
        senker_emit_speichern(s, adr, tag_val, tag_typ);
    }
    return adr;
}

static g32
senker_oder_ergo_wandeln(
    SPF_senker_t* s,
    g32 err_val,
    SEM_datentyp_t* ziel_dt,
    SEM_symbol_t* wandle_sym,
    BIS_text_t wandle_name)
{
    if (wandle_sym == NULL)
    {
        return err_val;
    }
    SPF_senker_symbol_eintrag_t* mod = senker_modul_symbol_suchen(s, wandle_sym, wandle_name);
    g32 rid = (mod != NULL) ? mod->routine_id : SPF_IR_ROUTINE_UNGÜLTIG;
    if (rid == SPF_IR_ROUTINE_UNGÜLTIG)
    {
        SPF_ir_routine_t* r = spf_ir_routine_suchen(s->modul, wandle_name);
        if (r != NULL) rid = r->id;
    }
    if (rid == SPF_IR_ROUTINE_UNGÜLTIG)
    {
        return err_val;
    }
    SPF_ir_routine_t* zr = bis_sf_element(&s->modul->routinen, (n64)rid);
    g32 ziel_slot = senker_ist_aggregat(ziel_dt)
        ? senker_emit_alloka(s, senker_datentyp_größe(ziel_dt))
        : SPF_IR_WERT_UNGÜLTIG;
    g32 arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
    bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, err_val);
    SPF_ir_anweisung_t call = {
        .op = SPF_IR_OP_AUFRUF,
        .typ = spf_ir_routine_rückgabe(zr),
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = rid,
        .arg_start = arg_start,
        .arg_anzahl = 1,
    };
    g32 res = senker_emit(s, call, spf_ir_routine_rückgabe(zr) != SPF_IR_TYP_EINHEIT);
    if (ziel_slot != SPF_IR_WERT_UNGÜLTIG && res != SPF_IR_WERT_UNGÜLTIG)
    {
        senker_emit_kopieren(s, ziel_slot, res, senker_datentyp_größe(ziel_dt));
        return ziel_slot;
    }
    return res;
}

static g32
senker_symbol_slot_finden_oder_anlegen(SPF_senker_t* s, SEM_symbol_t* sym, BIS_text_t name, SEM_datentyp_t* dt)
{
    if (sym != NULL)
    {
        SPF_senker_symbol_eintrag_t* vorhanden = senker_lokal_suchen(s, sym, bis_text(""));
        if (vorhanden != NULL && vorhanden->symbol == sym)
        {
            return vorhanden->wert_id;
        }
    }

    g64 größe = senker_datentyp_größe(dt);
    g32 slot = senker_emit_alloka(s, größe);
    SPF_senker_symbol_eintrag_t eintrag = {
        .symbol = sym,
        .name = name,
        .wert_id = slot,
        .global_id = -1,
        .routine_id = SPF_IR_ROUTINE_UNGÜLTIG,
        .datentyp = dt,
    };
    senker_lokal_eintragen(s, eintrag, false);
    return slot;
}

static BIS_text_t
senker_vtable_name(BIS_speicher_t* speicher, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag)
{
    BIS_text_t tn = (typ != NULL && typ->monomorph_name.größe > 0) ? typ->monomorph_name
        : ((typ != NULL && typ->symbol != NULL) ? typ->symbol->name : bis_text("typ"));
    BIS_text_t vn = (vertrag != NULL && vertrag->symbol != NULL) ? vertrag->symbol->name : bis_text("vertrag");
    char buf[512];
    int n = snprintf(buf, sizeof(buf), "__vtable::%.*s::%.*s",
        (int)tn.größe, tn.daten, (int)vn.größe, vn.daten);
    g64 len = n > 0 ? (g64)n : 0;
    char* res = (char*)speicher->Anfordern(speicher, len + 1);
    if (len > 0) memcpy(res, buf, (size_t)len);
    res[len] = '\0';
    return (BIS_text_t){ .daten = res, .größe = len, .länge = 0 };
}

// Derselbe benannte Typ? Gleich heißende Deklarationen aus zwei Modulen sind verschieden
static w32
senker_vtable_typ_gleich(const SEM_datentyp_t* a, const SEM_datentyp_t* b)
{
    if (a == b || a == NULL || b == NULL)
    {
        return a == b;
    }
    if (a->monomorph_name.größe > 0 || b->monomorph_name.größe > 0)
    {
        return bis_text_ist_gleich(a->monomorph_name, b->monomorph_name);
    }
    return a->deklaration == NULL || b->deklaration == NULL || a->deklaration == b->deklaration;
}

// Die Tabelle zu Typ und Vertrag oder NULL; `freier_name` (oder NULL) erhält dann den Namen für eine neue
static SPF_ir_vtable_t*
senker_vtable_suchen(SPF_senker_t* s, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag, BIS_text_t* freier_name)
{
    BIS_text_t grundname = senker_vtable_name(s->speicher, typ, vertrag);
    BIS_text_t name = grundname;
    for (g32 nummer = 2;; ++nummer)
    {
        SPF_ir_vtable_t* vt = spf_ir_vtable_suchen(s->modul, name);
        if (vt != NULL && senker_vtable_typ_gleich(vt->typ, typ) && senker_vtable_typ_gleich(vt->vertrag, vertrag))
        {
            return vt;
        }
        if (vt == NULL)
        {
            if (freier_name != NULL)
            {
                *freier_name = name;
            }
            return NULL;
        }
        char ende[16];
        snprintf(ende, sizeof(ende), "~%d", (int)nummer);
        name = sem_texte_verbinden(s->speicher, grundname, bis_text(ende));
    }
}

static g32
senker_dyn_fat_pointer_bauen(SPF_senker_t* s, g32 daten_zgr, SEM_datentyp_t* quell_basis_dt, SEM_datentyp_t* vertrag_dt)
{
    SPF_ir_vtable_t* vt = senker_vtable_suchen(s, quell_basis_dt, vertrag_dt, NULL);
    g32 vt_id = vt != NULL ? vt->id : 0;

    g32 fp_adr = senker_emit_alloka(s, 16);
    senker_emit_speichern(s, fp_adr, daten_zgr, SPF_IR_TYP_ZEIGER);

    SPF_ir_anweisung_t vt_a = {
        .op = SPF_IR_OP_VTABLE_ADRESSE,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = vt_id,
    };
    g32 vt_adr = senker_emit(s, vt_a, true);

    SPF_ir_anweisung_t off8 = {
        .op = SPF_IR_OP_ADRESSE_VERSATZ,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = fp_adr,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = 8,
    };
    g32 slot8 = senker_emit(s, off8, true);
    senker_emit_speichern(s, slot8, vt_adr, SPF_IR_TYP_ZEIGER);
    return fp_adr;
}

// `*dyn V` als `*dyn` des Obervertrags am Platz `platz`. Die Tabelle ist die echte von dessen `impl`: An ihrer
// Adresse erkennt `Selbst/IstDahinter` den Typ
static g32
senker_dyn_in_ober_wandeln(SPF_senker_t* s, g32 paar, g32 platz)
{
    g32 daten = senker_emit_laden(s, paar, SPF_IR_TYP_ZEIGER);
    g32 tabelle = senker_emit_laden(s, senker_adresse_versetzen(s, paar, 8), SPF_IR_TYP_ZEIGER);
    tabelle = senker_ober_tabelle(s, tabelle, platz);
    g32 erg = senker_emit_alloka(s, 16);
    senker_emit_speichern(s, erg, daten, SPF_IR_TYP_ZEIGER);
    senker_emit_speichern(s, senker_adresse_versetzen(s, erg, 8), tabelle, SPF_IR_TYP_ZEIGER);
    return erg;
}

static g32 senker_selbst_beliebig(
    SPF_senker_t* s, g32 daten_zgr, SEM_datentyp_t* basis_dt, SPF_spanne_t spanne, SEM_datentyp_t* beliebig_dt);

static g32
senker_ausdruck_mit_zieltyp_senken(SPF_senker_t* s, SYN_knoten_t* expr, SEM_datentyp_t* ziel_dt)
{
    g32 w = senker_ausdruck_senken(s, expr);
    // Ein Aufruf ohne Ergebnis liefert keinen Wert, ein Parameter `Einheit` belegt in der IR aber einen Platz
    if (w == SPF_IR_WERT_UNGÜLTIG && ziel_dt != NULL && ziel_dt->art == SPF_DATENTYP_ART_EINHEIT)
    {
        return senker_konst_ganz(s, SPF_IR_TYP_G32, 0);
    }
    // `*T` wird zu `Selbst/Beliebig` (k/introspection.md Abschnitt 5)
    if (expr != NULL && sem_datentyp_ist_beliebig(ziel_dt) &&
        expr->datentyp != NULL && expr->datentyp->art == SPF_DATENTYP_ART_ZEIGER)
    {
        return senker_selbst_beliebig(s, w, expr->datentyp->zeiger.basis, expr->spanne, ziel_dt);
    }
    if (expr != NULL && sem_datentyp_ist_dyn_zeiger(ziel_dt) && sem_datentyp_ist_dyn_zeiger(expr->datentyp))
    {
        g32 platz = sem_dyn_ober_platz(expr->datentyp->zeiger.basis->dyn.vertrag, ziel_dt->zeiger.basis->dyn.vertrag);
        return platz >= 0 && w != SPF_IR_WERT_UNGÜLTIG ? senker_dyn_in_ober_wandeln(s, w, platz) : w;
    }
    if (expr != NULL && sem_datentyp_ist_dyn_zeiger(ziel_dt) &&
        expr->datentyp != NULL && !sem_datentyp_ist_dyn_zeiger(expr->datentyp) &&
        expr->datentyp->art == SPF_DATENTYP_ART_ZEIGER)
    {
        return senker_dyn_fat_pointer_bauen(s, w, expr->datentyp->zeiger.basis, ziel_dt->zeiger.basis->dyn.vertrag);
    }
    // Implizite Sicht-Umwandlung: festes Feld [N]T -> Slice []T ({ daten: w, länge: N })
    if (expr != NULL && ziel_dt != NULL &&
        ziel_dt->art == SPF_DATENTYP_ART_FELD && ziel_dt->feld.anzahl == -1 &&
        expr->datentyp != NULL && expr->datentyp->art == SPF_DATENTYP_ART_FELD &&
        expr->datentyp->feld.anzahl >= 0)
    {
        g32 slice_adr = senker_emit_alloka(s, 16);
        senker_emit_speichern(s, slice_adr, w, SPF_IR_TYP_ZEIGER);
        SPF_ir_anweisung_t off8 = {
            .op = SPF_IR_OP_ADRESSE_VERSATZ,
            .typ = SPF_IR_TYP_ZEIGER,
            .op1 = slice_adr,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = 8,
        };
        g32 len_slot = senker_emit(s, off8, true);
        g32 len_val = senker_konst_ganz(s, SPF_IR_TYP_N64, expr->datentyp->feld.anzahl);
        senker_emit_speichern(s, len_slot, len_val, SPF_IR_TYP_N64);
        return slice_adr;
    }
    return w;
}

static void
senker_wert_in_slot_schreiben(SPF_senker_t* s, g32 slot, g32 wert, SEM_datentyp_t* dt);

// Zusammengesetztes #!-Ergebnis: Platz anlegen und jeden skalaren Teil als Konstante hineinschreiben
static g32
senker_konstanten_aufbauen(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    if (knoten->datentyp != NULL && knoten->datentyp->art == SPF_DATENTYP_ART_BÜNDEL)
    {
        // Ein Bündel ist ein Wert, kein Platz
        g32 hälften[2] = {0};
        for (g32 i = 0; i < knoten->konstanten_anzahl && i < 2; ++i)
        {
            const SYN_konstante_t* k = &knoten->konstanten[i];
            SPF_ir_bündel_t b = { .teil = { (n64)k->ganz, (n64)k->hoch } };
            hälften[i] = senker_bündel_konst(s, (SPF_ir_typ_e)k->ir_typ, b);
        }
        return knoten->konstanten_anzahl > 1 ? senker_bündel_fügen(s, hälften[0], hälften[1]) : hälften[0];
    }
    g32 ziel = senker_emit_alloka(s, senker_datentyp_größe(knoten->datentyp));
    for (g32 i = 0; i < knoten->konstanten_anzahl; ++i)
    {
        const SYN_konstante_t* k = &knoten->konstanten[i];
        SPF_ir_typ_e typ = (SPF_ir_typ_e)k->ir_typ;
        g32 wert;
        if (typ == SPF_IR_TYP_TEXT)
        {
            wert = senker_text_pool_adresse(s, k->text);
        }
        else if (typ == SPF_IR_TYP_BOOL)
        {
            wert = senker_konst_bool(s, k->ganz != 0);
        }
        else if (spf_ir_typ_ist_dezimal(typ))
        {
            wert = senker_konst_dezimal(s, typ, k->dezimal);
        }
        else if (spf_ir_typ_ist_128(typ))
        {
            wert = senker_konst_128(s, typ, k->ganz, k->hoch);
        }
        else if (spf_ir_typ_ist_bündel(typ))
        {
            wert = senker_bündel_konst(s, typ, (SPF_ir_bündel_t){ .teil = { (n64)k->ganz, (n64)k->hoch } });
        }
        else
        {
            wert = senker_konst_ganz(s, typ, k->ganz);
        }

        g32 adr = ziel;
        if (k->versatz != 0)
        {
            SPF_ir_anweisung_t off = {
                .op = SPF_IR_OP_ADRESSE_VERSATZ,
                .typ = SPF_IR_TYP_ZEIGER,
                .op1 = ziel,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = k->versatz,
            };
            adr = senker_emit(s, off, true);
        }
        if (typ == SPF_IR_TYP_TEXT)
        {
            senker_emit_kopieren(s, adr, wert, 16);
        }
        else
        {
            senker_emit_speichern(s, adr, wert, typ);
        }
    }
    return ziel;
}

// Variadische Argumente: Elemente in ein Feld im Rahmen des Aufrufers legen und als `[]T` übergeben
static g32
senker_variadisch_senken(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    SEM_datentyp_t* folge_dt = knoten->datentyp;
    BIS_feld_t elemente = knoten->ausdruck->variadisch.elemente;
    g32 anzahl = bis_feld_anzahl(elemente);

    if (folge_dt == NULL || folge_dt->art != SPF_DATENTYP_ART_FELD)
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }
    if (knoten->ausdruck->variadisch.ist_spreizung)
    {
        return senker_ausdruck_mit_zieltyp_senken(s, bis_feld_zgr_element(elemente, 0), folge_dt);
    }

    SEM_datentyp_t* element_dt = folge_dt->feld.basis;
    g64 schritt = senker_datentyp_größe(element_dt);
    g32 feld_adr = senker_emit_alloka(s, anzahl * schritt);

    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* element = bis_feld_zgr_element(elemente, i);
        g32 wert;
        if (sem_datentyp_ist_dyn_zeiger(element_dt) && element->datentyp != NULL &&
            element->datentyp->art != SPF_DATENTYP_ART_ZEIGER)
        {
            // Wert kopieren und die Kopie verpacken
            g32 kopie = senker_emit_alloka(s, senker_datentyp_größe(element->datentyp));
            senker_wert_in_slot_schreiben(s, kopie, senker_ausdruck_senken(s, element), element->datentyp);
            wert = senker_dyn_fat_pointer_bauen(s, kopie, element->datentyp, element_dt->zeiger.basis->dyn.vertrag);
        }
        else
        {
            wert = senker_ausdruck_mit_zieltyp_senken(s, element, element_dt);
        }

        SPF_ir_anweisung_t versatz = {
            .op = SPF_IR_OP_ADRESSE_VERSATZ,
            .typ = SPF_IR_TYP_ZEIGER,
            .op1 = feld_adr,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = i * schritt,
        };
        senker_wert_in_slot_schreiben(s, senker_emit(s, versatz, true), wert, element_dt);
    }

    g32 sicht_adr = senker_emit_alloka(s, 16);
    senker_emit_speichern(s, sicht_adr, feld_adr, SPF_IR_TYP_ZEIGER);
    SPF_ir_anweisung_t off8 = {
        .op = SPF_IR_OP_ADRESSE_VERSATZ,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = sicht_adr,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = 8,
    };
    g32 länge_slot = senker_emit(s, off8, true);
    senker_emit_speichern(s, länge_slot, senker_konst_ganz(s, SPF_IR_TYP_N64, anzahl), SPF_IR_TYP_N64);
    return sicht_adr;
}

static void
senker_wert_in_slot_schreiben(SPF_senker_t* s, g32 slot, g32 wert, SEM_datentyp_t* dt)
{
    if (slot == SPF_IR_WERT_UNGÜLTIG || wert == SPF_IR_WERT_UNGÜLTIG || senker_ist_größenlos(dt))
    {
        return;
    }
    if (senker_ist_aggregat(dt))
    {
        SPF_ir_anweisung_t kop = {
            .op = SPF_IR_OP_KOPIEREN,
            .typ = SPF_IR_TYP_EINHEIT,
            .op1 = slot,
            .op2 = wert,
            .ganz_wert = senker_datentyp_größe(dt),
        };
        senker_emit(s, kop, false);
    }
    else
    {
        SPF_ir_typ_e t = spf_ir_typ_von_datentyp(dt);
        if (t == SPF_IR_TYP_EINHEIT) t = senker_wert_typ(s, wert);
        if (t == SPF_IR_TYP_EINHEIT) t = SPF_IR_TYP_G32;
        wert = senker_wert_anpassen(s, wert, t);
        senker_emit_speichern(s, slot, wert, t);
    }
}

// Operand eines überladenen Operators für den Parameter `param`. Nimmt der einen Zeiger, bekommt ein Skalar
// (`2,0 * vek`, eine Variante ohne Nutzdaten) einen eigenen Platz: er hat oft keine Adresse und vielleicht einen
// engeren Typ als das Ziel des Zeigers
static g32
senker_operand_senken(SPF_senker_t* s, SYN_knoten_t* k, SEM_datentyp_t* param)
{
    if (param == NULL || param->art != SPF_DATENTYP_ART_ZEIGER || k->datentyp == NULL ||
        k->datentyp->art == SPF_DATENTYP_ART_ZEIGER)
    {
        return senker_ausdruck_senken(s, k);
    }
    if (senker_ist_aggregat(k->datentyp))
    {
        g32 adresse = senker_lwert_adresse(s, k);
        return adresse != SPF_IR_WERT_UNGÜLTIG ? adresse : senker_ausdruck_senken(s, k);
    }
    SEM_datentyp_t* ziel = param->zeiger.basis;
    g32 wert = senker_ausdruck_mit_zieltyp_senken(s, k, ziel);
    g32 platz = senker_emit_alloka(s, senker_datentyp_größe(ziel));
    senker_wert_in_slot_schreiben(s, platz, wert, ziel);
    return platz;
}

static void
senker_muster_prüfen(
    SPF_senker_t* s,
    SYN_muster_knoten_t* muster,
    g32 ziel_wert,
    SEM_datentyp_t* ziel_dt,
    g32 ok_block,
    g32 fail_block)
{
    if (muster == NULL || senker_block_abgeschlossen(s))
    {
        senker_emit_sprung(s, ok_block);
        return;
    }

    switch (muster->art)
    {
        case SYN_MUSTER_UNGÜLTIG:
        case SYN_MUSTER_SONST:
        case SYN_MUSTER_PLATZHALTER:
        {
            senker_emit_sprung(s, ok_block);
        } break;

        case SYN_MUSTER_BINDUNG:
        {
            SEM_datentyp_t* bind_dt = Datentyp_Gültig(muster->datentyp) ? muster->datentyp : ziel_dt;
            g32 slot = senker_symbol_slot_finden_oder_anlegen(s, muster->symbol, muster->bindung.name, bind_dt);
            senker_wert_in_slot_schreiben(s, slot, ziel_wert, bind_dt);
            senker_emit_sprung(s, ok_block);
        } break;

        case SYN_MUSTER_ALS:
        {
            SEM_datentyp_t* bind_dt = Datentyp_Gültig(muster->datentyp) ? muster->datentyp : ziel_dt;
            g32 slot = senker_symbol_slot_finden_oder_anlegen(s, muster->symbol, muster->als.name, bind_dt);
            senker_wert_in_slot_schreiben(s, slot, ziel_wert, bind_dt);
            senker_muster_prüfen(s, muster->als.innen, ziel_wert, ziel_dt, ok_block, fail_block);
        } break;

        case SYN_MUSTER_LITERAL:
        {
            g32 lit = senker_ausdruck_senken(s, muster->literal.ausdruck);
            if (ziel_dt != NULL && ziel_dt->art == SPF_DATENTYP_ART_TEXT)
            {
                senker_emit_verzweigung(s, senker_text_vergleich(s, SPF_IR_OP_GLEICH, ziel_wert, lit), ok_block, fail_block);
                break;
            }
            SPF_ir_typ_e zt = senker_wert_typ(s, ziel_wert);
            lit = senker_wert_anpassen(s, lit, zt);
            SPF_ir_anweisung_t gl = {
                .op = SPF_IR_OP_GLEICH,
                .typ = SPF_IR_TYP_BOOL,
                .op1 = ziel_wert,
                .op2 = lit,
            };
            g32 passt = senker_emit(s, gl, true);
            senker_emit_verzweigung(s, passt, ok_block, fail_block);
        } break;

        case SYN_MUSTER_BEREICH:
        {
            SPF_ir_typ_e zt = senker_wert_typ(s, ziel_wert);
            if (muster->bereich.min != NULL)
            {
                g32 min_w = senker_ausdruck_senken(s, muster->bereich.min);
                min_w = senker_wert_anpassen(s, min_w, zt);
                SPF_ir_anweisung_t cmp_min = {
                    .op = SPF_IR_OP_GRÖSSER_GLEICH,
                    .typ = SPF_IR_TYP_BOOL,
                    .op1 = ziel_wert,
                    .op2 = min_w,
                };
                g32 ok_min = senker_emit(s, cmp_min, true);
                if (muster->bereich.max == NULL)
                {
                    senker_emit_verzweigung(s, ok_min, ok_block, fail_block);
                    break;
                }
                SPF_ir_block_t* b_max = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("bereich_max"));
                senker_emit_verzweigung(s, ok_min, b_max->id, fail_block);
                s->aktueller_block = b_max->id;
            }

            if (muster->bereich.max != NULL)
            {
                g32 max_w = senker_ausdruck_senken(s, muster->bereich.max);
                max_w = senker_wert_anpassen(s, max_w, zt);
                SPF_ir_anweisung_t cmp_max = {
                    .op = muster->bereich.inklusiv ? SPF_IR_OP_KLEINER_GLEICH : SPF_IR_OP_KLEINER,
                    .typ = SPF_IR_TYP_BOOL,
                    .op1 = ziel_wert,
                    .op2 = max_w,
                };
                g32 ok_max = senker_emit(s, cmp_max, true);
                senker_emit_verzweigung(s, ok_max, ok_block, fail_block);
            }
            else
            {
                senker_emit_sprung(s, ok_block);
            }
        } break;

        case SYN_MUSTER_VARIANTE:
        {
            SEM_datentyp_t* var_dt = (muster->datentyp != NULL && muster->datentyp->art == SPF_DATENTYP_ART_VARIANTE)
                ? muster->datentyp
                : ziel_dt;
            g32 vidx = muster->variante.aufgelöster_index;
            if (var_dt == NULL || var_dt->art != SPF_DATENTYP_ART_VARIANTE ||
                vidx < 0 || vidx >= bis_feld_anzahl(var_dt->variante.einträge))
            {
                senker_emit_sprung(s, fail_block);
                break;
            }

            SEM_datentyp_variante_eintrag_t* eintrag = bis_feld_zgr_element(var_dt->variante.einträge, vidx);
            SPF_ir_typ_e tag_typ = senker_variante_tag_ir_typ(var_dt);
            g32 akt_tag = var_dt->variante.hat_payload
                ? senker_variante_tag_laden(s, ziel_wert, var_dt)
                : senker_wert_anpassen(s, ziel_wert, tag_typ);
            g32 erw_tag = senker_konst_ganz(s, tag_typ, eintrag->tag);

            SPF_ir_anweisung_t cmp = {
                .op = SPF_IR_OP_GLEICH,
                .typ = SPF_IR_TYP_BOOL,
                .op1 = akt_tag,
                .op2 = erw_tag,
            };
            g32 tag_ok = senker_emit(s, cmp, true);

            if (eintrag->art == SYN_VARIANTE_EINTRAG_EINHEIT)
            {
                senker_emit_verzweigung(s, tag_ok, ok_block, fail_block);
                break;
            }

            SPF_ir_block_t* b_pay = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("var_payload"));
            senker_emit_verzweigung(s, tag_ok, b_pay->id, fail_block);
            s->aktueller_block = b_pay->id;

            // Ohne Nutzdaten ist ziel_wert der Tag: keine Adresse bilden, nichts laden
            if (!var_dt->variante.hat_payload)
            {
                if (eintrag->art == SYN_VARIANTE_EINTRAG_EINZEL)
                {
                    SYN_muster_knoten_t* sub = bis_feld_zgr_element(muster->variante.positionale, 0);
                    senker_muster_prüfen(
                        s, sub, senker_konst_nichts(s), eintrag->einzel_typ, ok_block, fail_block);
                }
                else
                {
                    senker_emit_sprung(s, ok_block);
                }
                break;
            }

            SPF_ir_anweisung_t p_off = {
                .op = SPF_IR_OP_ADRESSE_VERSATZ,
                .typ = SPF_IR_TYP_ZEIGER,
                .op1 = ziel_wert,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = var_dt->variante.payload_versatz,
            };
            g32 payload_adr = senker_emit(s, p_off, true);

            if (eintrag->art == SYN_VARIANTE_EINTRAG_EINZEL)
            {
                SYN_muster_knoten_t* sub = bis_feld_zgr_element(muster->variante.positionale, 0);
                SEM_datentyp_t* sub_dt = eintrag->einzel_typ;
                g32 sub_val = senker_wert_laden(s, payload_adr, sub_dt);
                senker_muster_prüfen(s, sub, sub_val, sub_dt, ok_block, fail_block);
            }
            else if (eintrag->art == SYN_VARIANTE_EINTRAG_TUPEL)
            {
                g32 t_anz = bis_feld_anzahl(muster->variante.positionale);
                if (t_anz == 0)
                {
                    senker_emit_sprung(s, ok_block);
                }
                for (g32 k = 0; k < t_anz; ++k)
                {
                    SYN_muster_knoten_t* sub = bis_feld_zgr_element(muster->variante.positionale, k);
                    SEM_datentyp_t* sub_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(eintrag->tupel_typen, k);
                    g64 versatz = *(g64*)bis_feld_zgr_element(eintrag->tupel_versätze, k);

                    SPF_ir_anweisung_t e_off = {
                        .op = SPF_IR_OP_ADRESSE_VERSATZ,
                        .typ = SPF_IR_TYP_ZEIGER,
                        .op1 = payload_adr,
                        .op2 = SPF_IR_WERT_UNGÜLTIG,
                        .ganz_wert = versatz,
                    };
                    g32 elem_adr = senker_emit(s, e_off, true);
                    g32 elem_val = senker_wert_laden(s, elem_adr, sub_dt);

                    g32 nächster_ok = (k + 1 < t_anz)
                        ? spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("tupel_next"))->id
                        : ok_block;
                    senker_muster_prüfen(s, sub, elem_val, sub_dt, nächster_ok, fail_block);
                    if (k + 1 < t_anz)
                    {
                        s->aktueller_block = nächster_ok;
                    }
                }
            }
            else if (eintrag->art == SYN_VARIANTE_EINTRAG_FELDER)
            {
                SEM_datentyp_t* fs = eintrag->felder_schablone;
                g32 f_anz = bis_feld_anzahl(muster->variante.felder);
                if (f_anz == 0)
                {
                    senker_emit_sprung(s, ok_block);
                }
                for (g32 k = 0; k < f_anz; ++k)
                {
                    SYN_muster_feld_t* mf = bis_feld_zgr_element(muster->variante.felder, k);
                    SEM_datentyp_t* feld_dt = NULL;
                    g64 versatz = senker_schablone_feld_versatz(fs, mf->name, &feld_dt);
                    if (versatz < 0)
                    {
                        senker_emit_sprung(s, fail_block);
                        break;
                    }
                    SPF_ir_anweisung_t f_off = {
                        .op = SPF_IR_OP_ADRESSE_VERSATZ,
                        .typ = SPF_IR_TYP_ZEIGER,
                        .op1 = payload_adr,
                        .op2 = SPF_IR_WERT_UNGÜLTIG,
                        .ganz_wert = versatz,
                    };
                    g32 f_adr = senker_emit(s, f_off, true);
                    g32 f_val = senker_wert_laden(s, f_adr, feld_dt);

                    g32 nächster_ok = (k + 1 < f_anz)
                        ? spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("feld_next"))->id
                        : ok_block;
                    senker_muster_prüfen(s, mf->muster, f_val, feld_dt, nächster_ok, fail_block);
                    if (k + 1 < f_anz)
                    {
                        s->aktueller_block = nächster_ok;
                    }
                }
            }
        } break;

        case SYN_MUSTER_SCHABLONE:
        {
            SEM_datentyp_t* sch = (muster->datentyp != NULL && muster->datentyp->art == SPF_DATENTYP_ART_SCHABLONE)
                ? muster->datentyp
                : ziel_dt;
            g32 f_anz = bis_feld_anzahl(muster->schablone.felder);
            if (sch == NULL || f_anz == 0)
            {
                senker_emit_sprung(s, ok_block);
                break;
            }
            for (g32 k = 0; k < f_anz; ++k)
            {
                SYN_muster_feld_t* mf = bis_feld_zgr_element(muster->schablone.felder, k);
                SEM_datentyp_t* feld_dt = NULL;
                g64 versatz = senker_schablone_feld_versatz(sch, mf->name, &feld_dt);
                if (versatz < 0)
                {
                    senker_emit_sprung(s, fail_block);
                    break;
                }
                SPF_ir_anweisung_t f_off = {
                    .op = SPF_IR_OP_ADRESSE_VERSATZ,
                    .typ = SPF_IR_TYP_ZEIGER,
                    .op1 = ziel_wert,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .ganz_wert = versatz,
                };
                g32 f_adr = senker_emit(s, f_off, true);
                g32 f_val = senker_wert_laden(s, f_adr, feld_dt);

                g32 nächster_ok = (k + 1 < f_anz)
                    ? spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("sch_next"))->id
                    : ok_block;
                senker_muster_prüfen(s, mf->muster, f_val, feld_dt, nächster_ok, fail_block);
                if (k + 1 < f_anz)
                {
                    s->aktueller_block = nächster_ok;
                }
            }
        } break;

        case SYN_MUSTER_FELD:
        {
            SEM_datentyp_t* elem_dt = (ziel_dt != NULL && ziel_dt->art == SPF_DATENTYP_ART_FELD)
                ? ziel_dt->feld.basis
                : NULL;
            g32 e_anz = bis_feld_anzahl(muster->sammlung.elemente);
            g32 elemente = ziel_wert;
            if (elem_dt != NULL && ziel_dt->feld.anzahl < 0)
            {
                // Sicht: Die Länge steht erst zur Laufzeit fest, und vor ihr darf kein Element gelesen werden
                SPF_ir_anweisung_t länge_passt = {
                    .op = muster->sammlung.hat_rest ? SPF_IR_OP_GRÖSSER_GLEICH : SPF_IR_OP_GLEICH,
                    .typ = SPF_IR_TYP_BOOL,
                    .op1 = senker_emit_laden(s, senker_adresse_versetzen(s, ziel_wert, 8), SPF_IR_TYP_N64),
                    .op2 = senker_konst_ganz(s, SPF_IR_TYP_N64, e_anz),
                };
                g32 b_elemente = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("sicht_elemente"))->id;
                senker_emit_verzweigung(s, senker_emit(s, länge_passt, true), b_elemente, fail_block);
                s->aktueller_block = b_elemente;
                if (e_anz > 0)
                {
                    elemente = senker_emit_laden(s, ziel_wert, SPF_IR_TYP_ZEIGER);
                }
            }
            if (elem_dt == NULL || e_anz == 0)
            {
                senker_emit_sprung(s, ok_block);
                break;
            }
            g64 stride = senker_datentyp_größe(elem_dt);
            for (g32 k = 0; k < e_anz; ++k)
            {
                SYN_muster_knoten_t* sub = bis_feld_zgr_element(muster->sammlung.elemente, k);
                SPF_ir_anweisung_t e_off = {
                    .op = SPF_IR_OP_ADRESSE_VERSATZ,
                    .typ = SPF_IR_TYP_ZEIGER,
                    .op1 = elemente,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .ganz_wert = (g64)k * stride,
                };
                g32 e_adr = senker_emit(s, e_off, true);
                g32 e_val = senker_wert_laden(s, e_adr, elem_dt);

                g32 nächster_ok = (k + 1 < e_anz)
                    ? spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("arr_next"))->id
                    : ok_block;
                senker_muster_prüfen(s, sub, e_val, elem_dt, nächster_ok, fail_block);
                if (k + 1 < e_anz)
                {
                    s->aktueller_block = nächster_ok;
                }
            }
        } break;

        case SYN_MUSTER_TUPEL:
        {
            senker_emit_sprung(s, ok_block);
        } break;

        case SYN_MUSTER_ODER:
        {
            g32 gem_anz = bis_feld_anzahl(muster->oder.gemeinsame_symbole);
            for (g32 g = 0; g < gem_anz; ++g)
            {
                SEM_symbol_t* sym = *(SEM_symbol_t**)bis_feld_zgr_element(muster->oder.gemeinsame_symbole, g);
                if (sym != NULL)
                {
                    senker_symbol_slot_finden_oder_anlegen(s, sym, sym->name, sym->datentyp);
                }
            }

            g32 alt_anz = bis_feld_anzahl(muster->oder.alternativen);
            if (alt_anz == 0)
            {
                senker_emit_sprung(s, fail_block);
                break;
            }
            for (g32 i = 0; i < alt_anz; ++i)
            {
                SYN_muster_knoten_t* alt = bis_feld_zgr_element(muster->oder.alternativen, i);
                g32 nächste_fail = (i + 1 < alt_anz)
                    ? spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("oder_alt"))->id
                    : fail_block;
                senker_muster_prüfen(s, alt, ziel_wert, ziel_dt, ok_block, nächste_fail);
                if (i + 1 < alt_anz)
                {
                    s->aktueller_block = nächste_fail;
                }
            }
        } break;
    }
}

static g32
senker_weiche_senken(
    SPF_senker_t* s,
    SYN_knoten_t* ausdruck,
    BIS_feld_t muster_arme,
    SEM_datentyp_t* ergebnis_dt,
    w32 ist_ausdruck)
{
    g32 ziel_wert = senker_ausdruck_senken(s, ausdruck);
    SEM_datentyp_t* ziel_dt = ausdruck != NULL ? ausdruck->datentyp : NULL;
    SPF_ir_block_t* b_ende = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("weiche_ende"));

    g32 ergebnis_adr = SPF_IR_WERT_UNGÜLTIG;
    w32 liefert_wert = ist_ausdruck && Datentyp_Gültig(ergebnis_dt) && ergebnis_dt->art != SPF_DATENTYP_ART_EINHEIT;
    if (liefert_wert)
    {
        ergebnis_adr = senker_emit_alloka(s, senker_datentyp_größe(ergebnis_dt));
    }

    SPF_senker_weiche_kontext_t wk = {
        .ergebnis_adr = ergebnis_adr,
        .ergebnis_dt = ergebnis_dt,
        .ende_block = b_ende->id,
        .final_tiefe = bis_sf_anzahl(&s->final_stapel),
    };
    bis_sf_hinzufügen(s->speicher, &s->weichen, wk);

    g32 anz = bis_feld_anzahl(muster_arme);
    for (g32 i = 0; i < anz; ++i)
    {
        SYN_muster_t* m = bis_feld_zgr_element(muster_arme, i);
        SPF_ir_block_t* b_arm = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("weiche_arm"));
        SPF_ir_block_t* b_nächster = (i + 1 < anz)
            ? spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("weiche_prüf"))
            : b_ende;

        n64 vorher_lokale = bis_sf_anzahl(&s->lokale_symbole);

        if (m->wächter != NULL)
        {
            SPF_ir_block_t* b_wächter = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("weiche_wächter"));
            senker_muster_prüfen(s, m->muster, ziel_wert, ziel_dt, b_wächter->id, b_nächster->id);
            s->aktueller_block = b_wächter->id;
            g32 w = senker_ausdruck_senken(s, m->wächter);
            senker_emit_verzweigung(s, w, b_arm->id, b_nächster->id);
        }
        else
        {
            senker_muster_prüfen(s, m->muster, ziel_wert, ziel_dt, b_arm->id, b_nächster->id);
        }

        s->aktueller_block = b_arm->id;
        if (liefert_wert && m->anweisung != NULL && m->anweisung->art == AST_KNOTEN_ANWEISUNG_AUSDRUCK)
        {
            g32 arm_w = senker_ausdruck_senken(s, m->anweisung->anweisung->ausdruck.ausdruck);
            senker_wert_in_slot_schreiben(s, ergebnis_adr, arm_w, ergebnis_dt);
        }
        else
        {
            senker_anweisung_senken(s, m->anweisung);
        }
        senker_emit_sprung(s, b_ende->id);

        senker_lokale_verlassen(s, vorher_lokale, m->anweisung);
        s->aktueller_block = b_nächster->id;
    }

    if (s->aktueller_block != b_ende->id)
    {
        senker_emit_sprung(s, b_ende->id);
        s->aktueller_block = b_ende->id;
    }

    bis_sf_entfernen_ende(&s->weichen);

    if (!liefert_wert)
    {
        return senker_konst_nichts(s);
    }
    if (senker_ist_aggregat(ergebnis_dt))
    {
        return ergebnis_adr;
    }
    SPF_ir_typ_e erg_ir_typ = spf_ir_typ_von_datentyp(ergebnis_dt);
    return senker_emit_laden(s, ergebnis_adr, erg_ir_typ);
}

static g64
senker_schablone_feld_versatz(SEM_datentyp_t* schablone_dt, BIS_text_t name, SEM_datentyp_t** feld_dt_erg)
{
    if (schablone_dt == NULL ||
        (schablone_dt->art != SPF_DATENTYP_ART_SCHABLONE && schablone_dt->art != SPF_DATENTYP_ART_VEREINIGUNG))
    {
        return 0;
    }
    if (schablone_dt->symbol != NULL && schablone_dt->symbol->datentyp != NULL &&
        schablone_dt->symbol->datentyp->art == schablone_dt->art &&
        bis_feld_anzahl(schablone_dt->symbol->datentyp->schablone.eigenschaften) >
            bis_feld_anzahl(schablone_dt->schablone.eigenschaften))
    {
        schablone_dt = schablone_dt->symbol->datentyp;
    }

    g32 anz = bis_feld_anzahl(schablone_dt->schablone.eigenschaften);
    for (g32 i = 0; i < anz; ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(schablone_dt->schablone.eigenschaften, i);
        if (e != NULL && bis_text_ist_gleich(e->name, name))
        {
            if (feld_dt_erg != NULL)
            {
                *feld_dt_erg = e->datentyp;
            }
            return e->versatz;
        }
    }
    return 0;
}

static g32 senker_adresse_versetzen(SPF_senker_t* s, g32 adr, g64 versatz);

static g32
senker_emit_binär(SPF_senker_t* s, SPF_ir_op_e op, SPF_ir_typ_e typ, g32 links, g32 rechts)
{
    SPF_ir_anweisung_t a = { .op = op, .typ = typ, .op1 = links, .op2 = rechts };
    return senker_emit(s, a, true);
}

// Panik, wenn `bedingung` nicht gilt; danach geht es im neuen Block weiter
static void
senker_emit_grenze_prüfen(SPF_senker_t* s, g32 bedingung)
{
    SPF_ir_block_t* b_ok = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("teil_ok"));
    SPF_ir_block_t* b_oob = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("teil_oob"));
    senker_emit_verzweigung(s, bedingung, b_ok->id, b_oob->id);
    s->aktueller_block = b_oob->id;
    senker_emit_panik(s, "VM: Teilsicht außerhalb der Grenzen");
    s->aktueller_block = b_ok->id;
}

// Teilsicht `b[a..c]`: neuer Verbund { daten: b/daten + a; länge: c - a }, die Elemente werden nicht kopiert
static g32
senker_teilsicht_senken(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    SYN_knoten_t* basis = knoten->ausdruck->index.basis;
    SYN_knoten_t* reihe = knoten->ausdruck->index.index;
    SYN_knoten_t* min = reihe->ausdruck->reihe.min;
    SYN_knoten_t* max = reihe->ausdruck->reihe.max;
    SEM_datentyp_t* basis_dt = basis->datentyp;
    if (basis_dt == NULL)
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }

    g32 daten = SPF_IR_WERT_UNGÜLTIG;
    g32 länge = SPF_IR_WERT_UNGÜLTIG; // ungültig: ein Mehrfach-Zeiger kennt sie nicht
    g64 schritt = 1;
    if (basis_dt->art == SPF_DATENTYP_ART_ZEIGER)
    {
        daten = senker_ausdruck_senken(s, basis);
        schritt = senker_datentyp_größe(basis_dt->zeiger.basis);
    }
    else
    {
        g32 adr = senker_lwert_adresse(s, basis);
        if (adr == SPF_IR_WERT_UNGÜLTIG)
        {
            adr = senker_ausdruck_senken(s, basis);
        }
        if (basis_dt->art == SPF_DATENTYP_ART_FELD)
        {
            schritt = senker_datentyp_größe(basis_dt->feld.basis);
        }
        if (basis_dt->art == SPF_DATENTYP_ART_FELD && basis_dt->feld.anzahl >= 0)
        {
            daten = adr;
            länge = senker_konst_ganz(s, SPF_IR_TYP_N64, basis_dt->feld.anzahl);
        }
        else
        {
            daten = senker_emit_laden(s, adr, SPF_IR_TYP_ZEIGER);
            länge = senker_emit_laden(s, senker_adresse_versetzen(s, adr, 8), SPF_IR_TYP_N64);
        }
    }

    // Negative Grenzen sind als N64 riesig und fallen damit durch. Ein Mehrfach-Zeiger darf auch nach vorn (p[-1..2]);
    // dort zählt nur die Reihenfolge, mit Vorzeichen.
    w32 prüfen = senker_sicherheits_prüfungen_aktiv(s);
    SPF_ir_typ_e typ = länge != SPF_IR_WERT_UNGÜLTIG ? SPF_IR_TYP_N64 : SPF_IR_TYP_G64;
    g32 von = min != NULL ? senker_wert_anpassen(s, senker_ausdruck_senken(s, min), typ) : senker_konst_ganz(s, typ, 0);
    g32 bis = länge;
    if (max != NULL)
    {
        bis = senker_wert_anpassen(s, senker_ausdruck_senken(s, max), typ);
        w32 inklusiv = reihe->ausdruck->reihe.inklusiv;
        if (prüfen && länge != SPF_IR_WERT_UNGÜLTIG)
        {
            // Vor dem `+ 1`, damit es nicht überläuft
            senker_emit_grenze_prüfen(s, senker_emit_binär(
                s, inklusiv ? SPF_IR_OP_KLEINER : SPF_IR_OP_KLEINER_GLEICH, SPF_IR_TYP_BOOL, bis, länge));
        }
        if (inklusiv)
        {
            bis = senker_emit_binär(s, SPF_IR_OP_ADD_UMBRUCH, typ, bis, senker_konst_ganz(s, typ, 1));
        }
    }
    if (prüfen && min != NULL)
    {
        senker_emit_grenze_prüfen(s, senker_emit_binär(s, SPF_IR_OP_KLEINER_GLEICH, SPF_IR_TYP_BOOL, von, bis));
    }

    SPF_ir_anweisung_t anfang = {
        .op = SPF_IR_OP_ADRESSE_INDEX,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = daten,
        .op2 = senker_wert_anpassen(s, von, SPF_IR_TYP_G64),
        .ganz_wert = schritt,
    };
    g32 sicht = senker_emit_alloka(s, 16);
    senker_emit_speichern(s, sicht, senker_emit(s, anfang, true), SPF_IR_TYP_ZEIGER);
    g32 neue_länge = senker_wert_anpassen(
        s, senker_emit_binär(s, SPF_IR_OP_SUB_UMBRUCH, typ, bis, von), SPF_IR_TYP_N64);
    senker_emit_speichern(s, senker_adresse_versetzen(s, sicht, 8), neue_länge, SPF_IR_TYP_N64);
    return sicht;
}

static g32
senker_lwert_adresse(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    if (knoten == NULL)
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }
    senker_standardwirt_zugriff_merken(s, knoten);

    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_KLAMMER:
            return senker_lwert_adresse(s, knoten->ausdruck->klammer.ausdruck);

        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            if (knoten->symbol != NULL && knoten->symbol->ist_umgebung)
            {
                return senker_umgebung_laden(s);
            }

            BIS_text_t name = SynAusdr_Text(knoten).wert;
            SPF_senker_symbol_eintrag_t* lok = senker_lokal_suchen(s, knoten->symbol, name);
            if (lok != NULL)
            {
                return lok->wert_id;
            }

            SPF_senker_symbol_eintrag_t* mod = senker_modul_symbol_suchen(s, knoten->symbol, name);
            if (mod != NULL && mod->global_id >= 0)
            {
                SPF_ir_anweisung_t a = {
                    .op = SPF_IR_OP_GLOBAL_ADRESSE,
                    .typ = SPF_IR_TYP_ZEIGER,
                    .op1 = SPF_IR_WERT_UNGÜLTIG,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .ganz_wert = mod->global_id,
                };
                return senker_emit(s, a, true);
            }
            return SPF_IR_WERT_UNGÜLTIG;
        }

        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            SYN_knoten_t* basis = knoten->ausdruck->eigenschaft.basis;
            SYN_knoten_t* eig = knoten->ausdruck->eigenschaft.eigenschaft;

            if (basis != NULL && basis->symbol != NULL && basis->symbol->art == SYM_DATENTYP)
            {
                // Varianten-Konstruktor (`Fehler/KeinFehler`) oder assoziierte Konstante: kein L-Wert
                return SPF_IR_WERT_UNGÜLTIG;
            }
            if (basis != NULL && basis->symbol != NULL && basis->symbol->art == SYM_MODUL)
            {
                // Globale Variable aus einem importierten Modul
                BIS_text_t feld_name = eig != NULL ? SynAusdr_Text(eig).wert : bis_text("");
                SPF_senker_symbol_eintrag_t* mod = senker_modul_symbol_suchen(s, knoten->symbol, feld_name);
                if (mod != NULL && mod->global_id >= 0)
                {
                    SPF_ir_anweisung_t a = {
                        .op = SPF_IR_OP_GLOBAL_ADRESSE,
                        .typ = SPF_IR_TYP_ZEIGER,
                        .op1 = SPF_IR_WERT_UNGÜLTIG,
                        .op2 = SPF_IR_WERT_UNGÜLTIG,
                        .ganz_wert = mod->global_id,
                    };
                    return senker_emit(s, a, true);
                }
                return SPF_IR_WERT_UNGÜLTIG;
            }

            SEM_datentyp_t* basis_dt = basis != NULL ? basis->datentyp : NULL;
            g32 basis_adr = SPF_IR_WERT_UNGÜLTIG;

            if (basis_dt != NULL && basis_dt->art == SPF_DATENTYP_ART_ZEIGER)
            {
                // Auto-Dereferenzierung ueber Zeiger auf Schablone
                basis_adr = senker_ausdruck_senken(s, basis);
                basis_dt = basis_dt->zeiger.basis;
            }
            else
            {
                basis_adr = senker_lwert_adresse(s, basis);
                if (basis_adr == SPF_IR_WERT_UNGÜLTIG)
                {
                    basis_adr = senker_ausdruck_senken(s, basis);
                }
            }
            if (basis_adr == SPF_IR_WERT_UNGÜLTIG)
            {
                return SPF_IR_WERT_UNGÜLTIG;
            }

            BIS_text_t feld_name = eig != NULL ? SynAusdr_Text(eig).wert : bis_text("");
            g64 versatz = 0;
            if (basis_dt != NULL && basis_dt->art == SPF_DATENTYP_ART_FELD && basis_dt->feld.anzahl == -1)
            {
                versatz = bis_text_ist_gleich(feld_name, bis_text("länge")) ? 8 : 0;
            }
            else
            {
                versatz = senker_schablone_feld_versatz(basis_dt, feld_name, NULL);
            }

            SPF_ir_anweisung_t a = {
                .op = SPF_IR_OP_ADRESSE_VERSATZ,
                .typ = SPF_IR_TYP_ZEIGER,
                .op1 = basis_adr,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = versatz,
            };
            return senker_emit(s, a, true);
        }

        case AST_KNOTEN_AUSDRUCK_INDEX:
        {
            SYN_knoten_t* basis = knoten->ausdruck->index.basis;
            SYN_knoten_t* idx_knoten = knoten->ausdruck->index.index;
            if (sem_ist_bündelbahn(knoten))
            {
                return SPF_IR_WERT_UNGÜLTIG; // eine Bahn hat keine Adresse
            }

            if (syn_ist_teilsicht(knoten))
            {
                return senker_teilsicht_senken(s, knoten);
            }

            // H2: MitIndex[S]/Index(*ego; schlüssel) -> *Ego/Element
            if (knoten->ausdruck->index.index_methode != NULL)
            {
                SEM_symbol_t* idx_sym = knoten->ausdruck->index.index_methode;
                BIS_text_t idx_name = knoten->ausdruck->index.index_methode_name;
                SPF_senker_symbol_eintrag_t* mod = senker_modul_symbol_suchen(s, idx_sym, idx_name);
                g32 rid = (mod != NULL) ? mod->routine_id : SPF_IR_ROUTINE_UNGÜLTIG;
                if (rid == SPF_IR_ROUTINE_UNGÜLTIG)
                {
                    SPF_ir_routine_t* r = spf_ir_routine_suchen(s->modul, idx_name);
                    if (r != NULL) rid = r->id;
                }
                if (rid != SPF_IR_ROUTINE_UNGÜLTIG)
                {
                    SEM_datentyp_t* bdt = basis != NULL ? basis->datentyp : NULL;
                    g32 ego_ptr = SPF_IR_WERT_UNGÜLTIG;
                    if (bdt != NULL && bdt->art == SPF_DATENTYP_ART_ZEIGER)
                    {
                        ego_ptr = senker_ausdruck_senken(s, basis);
                    }
                    else
                    {
                        ego_ptr = senker_lwert_adresse(s, basis);
                        if (ego_ptr == SPF_IR_WERT_UNGÜLTIG)
                        {
                            g32 bval = senker_ausdruck_senken(s, basis);
                            if (senker_ist_aggregat(bdt))
                            {
                                ego_ptr = bval;
                            }
                            else
                            {
                                ego_ptr = senker_emit_alloka(s, senker_datentyp_größe(bdt));
                                senker_emit_speichern(s, ego_ptr, bval, spf_ir_typ_von_datentyp(bdt));
                            }
                        }
                    }

                    SEM_datentyp_t* param_dt = knoten->ausdruck->index.index_param_typ;
                    g32 key_val = senker_ausdruck_mit_zieltyp_senken(s, idx_knoten, param_dt);
                    if (param_dt != NULL && !senker_ist_aggregat(param_dt))
                    {
                        key_val = senker_wert_anpassen(s, key_val, spf_ir_typ_von_datentyp(param_dt));
                    }

                    g32 arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
                    bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, ego_ptr);
                    bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, key_val);
                    SPF_ir_anweisung_t call = {
                        .op = SPF_IR_OP_AUFRUF,
                        .typ = SPF_IR_TYP_ZEIGER,
                        .op1 = SPF_IR_WERT_UNGÜLTIG,
                        .op2 = SPF_IR_WERT_UNGÜLTIG,
                        .ganz_wert = rid,
                        .arg_start = arg_start,
                        .arg_anzahl = 2,
                    };
                    return senker_emit(s, call, true);
                }
                return SPF_IR_WERT_UNGÜLTIG;
            }

            SEM_datentyp_t* basis_dt = basis != NULL ? basis->datentyp : NULL;
            g32 basis_adr = SPF_IR_WERT_UNGÜLTIG;
            g64 elem_größe = 8;
            g32 länge_wert = SPF_IR_WERT_UNGÜLTIG;

            if (basis_dt != NULL && basis_dt->art == SPF_DATENTYP_ART_ZEIGER)
            {
                basis_adr = senker_ausdruck_senken(s, basis);
                elem_größe = senker_datentyp_größe(basis_dt->zeiger.basis);
            }
            else
            {
                g32 roh_adr = senker_lwert_adresse(s, basis);
                if (roh_adr == SPF_IR_WERT_UNGÜLTIG)
                {
                    roh_adr = senker_ausdruck_senken(s, basis);
                }
                if (basis_dt != NULL && basis_dt->art == SPF_DATENTYP_ART_FELD)
                {
                    elem_größe = senker_datentyp_größe(basis_dt->feld.basis);
                    if (basis_dt->feld.anzahl == -1)
                    {
                        // Slice []T: { daten: +0, länge: +8 }
                        w32 getypt = senker_sicht_ist_getypt(basis);
                        s->zugriff_getypt = getypt;
                        basis_adr = senker_emit_laden(s, roh_adr, SPF_IR_TYP_ZEIGER);
                        s->zugriff_getypt = false;
                        SPF_ir_anweisung_t off8 = {
                            .op = SPF_IR_OP_ADRESSE_VERSATZ,
                            .typ = SPF_IR_TYP_ZEIGER,
                            .op1 = roh_adr,
                            .op2 = SPF_IR_WERT_UNGÜLTIG,
                            .ganz_wert = 8,
                        };
                        g32 len_adr = senker_emit(s, off8, true);
                        s->zugriff_getypt = getypt;
                        länge_wert = senker_emit_laden(s, len_adr, SPF_IR_TYP_N64);
                        s->zugriff_getypt = false;
                    }
                    else
                    {
                        basis_adr = roh_adr;
                        länge_wert = senker_konst_ganz(s, SPF_IR_TYP_N64, basis_dt->feld.anzahl);
                    }
                }
                else
                {
                    basis_adr = roh_adr;
                }
            }

            g32 idx_wert = senker_ausdruck_senken(s, idx_knoten);
            idx_wert = senker_wert_anpassen(s, idx_wert, SPF_IR_TYP_G64);

            // Laufzeit-Grenzenpruefung (Debug / ReleaseSicher) fuer Felder [N]T und Slices []T
            if (länge_wert != SPF_IR_WERT_UNGÜLTIG && senker_sicherheits_prüfungen_aktiv(s))
            {
                g32 idx_u = senker_wert_anpassen(s, idx_wert, SPF_IR_TYP_N64);
                SPF_ir_anweisung_t cmp = {
                    .op = SPF_IR_OP_KLEINER,
                    .typ = SPF_IR_TYP_BOOL,
                    .op1 = idx_u,
                    .op2 = länge_wert,
                };
                g32 in_grenzen = senker_emit(s, cmp, true);
                SPF_ir_block_t* b_ok = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("idx_ok"));
                SPF_ir_block_t* b_oob = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("idx_oob"));
                senker_emit_verzweigung(s, in_grenzen, b_ok->id, b_oob->id);
                s->aktueller_block = b_oob->id;
                senker_emit_panik(s, "VM: Index außerhalb der Grenzen");
                s->aktueller_block = b_ok->id;
            }

            SPF_ir_anweisung_t a = {
                .op = SPF_IR_OP_ADRESSE_INDEX,
                .typ = SPF_IR_TYP_ZEIGER,
                .op1 = basis_adr,
                .op2 = idx_wert,
                .ganz_wert = elem_größe,
            };
            return senker_emit(s, a, true);
        }

        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            if (knoten->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_DEREF)
            {
                return senker_ausdruck_senken(s, knoten->ausdruck->unär.ausdruck);
            }
            return SPF_IR_WERT_UNGÜLTIG;
        }

        default:
            return SPF_IR_WERT_UNGÜLTIG;
    }
}

static g32
senker_adresse_versetzen(SPF_senker_t* s, g32 adr, g64 versatz)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_ADRESSE_VERSATZ,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = adr,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = versatz,
    };
    return senker_emit(s, a, true);
}

// H3: `für` über einen Typ mit `Iterator` oder `MitIteration`
static void
senker_für_iterator_senken(SPF_senker_t* s, SYN_anweisung_t* anw, SYN_knoten_t* quelle)
{
    SEM_datentyp_t* iter_typ = anw->für.iter_typ;
    SEM_symbol_t* nächstes_sym = anw->für.iter_nächstes_sym;
    BIS_text_t nächstes_name = anw->für.iter_nächstes_name;
    SEM_datentyp_t* opt_dt = anw->für.iter_option_typ;

    SPF_senker_symbol_eintrag_t* nmod = senker_modul_symbol_suchen(s, nächstes_sym, nächstes_name);
    g32 nächstes_rid = (nmod != NULL) ? nmod->routine_id : SPF_IR_ROUTINE_UNGÜLTIG;
    if (nächstes_rid == SPF_IR_ROUTINE_UNGÜLTIG)
    {
        SPF_ir_routine_t* nr = spf_ir_routine_suchen(s->modul, nächstes_name);
        if (nr != NULL) nächstes_rid = nr->id;
    }
    if (nächstes_rid == SPF_IR_ROUTINE_UNGÜLTIG || iter_typ == NULL || opt_dt == NULL)
    {
        return;
    }

    n64 vorher_symbole = bis_sf_anzahl(&s->lokale_symbole);

    // Iterator-Slot einmal vor der Schleife anlegen
    g32 iter_slot = SPF_IR_WERT_UNGÜLTIG;
    if (anw->für.iter_start_sym != NULL)
    {
        SPF_senker_symbol_eintrag_t* smod = senker_modul_symbol_suchen(
            s, anw->für.iter_start_sym, anw->für.iter_start_name);
        g32 start_rid = (smod != NULL) ? smod->routine_id : SPF_IR_ROUTINE_UNGÜLTIG;
        if (start_rid == SPF_IR_ROUTINE_UNGÜLTIG)
        {
            SPF_ir_routine_t* sr = spf_ir_routine_suchen(s->modul, anw->für.iter_start_name);
            if (sr != NULL) start_rid = sr->id;
        }
        if (start_rid == SPF_IR_ROUTINE_UNGÜLTIG)
        {
            return;
        }

        SEM_datentyp_t* qdt = quelle->datentyp;
        g32 src_ptr = SPF_IR_WERT_UNGÜLTIG;
        if (qdt != NULL && qdt->art == SPF_DATENTYP_ART_ZEIGER)
        {
            src_ptr = senker_ausdruck_senken(s, quelle);
        }
        else
        {
            src_ptr = senker_lwert_adresse(s, quelle);
            if (src_ptr == SPF_IR_WERT_UNGÜLTIG)
            {
                g32 qval = senker_ausdruck_senken(s, quelle);
                if (senker_ist_aggregat(qdt))
                {
                    src_ptr = qval;
                }
                else
                {
                    src_ptr = senker_emit_alloka(s, senker_datentyp_größe(qdt));
                    senker_emit_speichern(s, src_ptr, qval, spf_ir_typ_von_datentyp(qdt));
                }
            }
        }

        g64 iter_gr = senker_datentyp_größe(iter_typ);
        iter_slot = senker_emit_alloka(s, iter_gr > 0 ? iter_gr : 1);

        SPF_ir_routine_t* sr = bis_sf_element(&s->modul->routinen, (n64)start_rid);
        g32 arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
        bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, src_ptr);
        SPF_ir_anweisung_t start_call = {
            .op = SPF_IR_OP_AUFRUF,
            .typ = spf_ir_routine_rückgabe(sr),
            .op1 = SPF_IR_WERT_UNGÜLTIG,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = start_rid,
            .arg_start = arg_start,
            .arg_anzahl = 1,
        };
        g32 iter_val = senker_emit(s, start_call, true);
        if (senker_ist_aggregat(iter_typ))
        {
            if (iter_gr > 0) senker_emit_kopieren(s, iter_slot, iter_val, iter_gr);
        }
        else
        {
            senker_emit_speichern(s, iter_slot, iter_val, spf_ir_typ_von_datentyp(iter_typ));
        }
    }
    else
    {
        SEM_datentyp_t* qdt = quelle->datentyp;
        if (qdt != NULL && qdt->art == SPF_DATENTYP_ART_ZEIGER)
        {
            // Zeiger auf Iterator: direkt über den Zeiger weiterschalten
            iter_slot = senker_ausdruck_senken(s, quelle);
        }
        else
        {
            g64 iter_gr = senker_datentyp_größe(iter_typ);
            iter_slot = senker_emit_alloka(s, iter_gr > 0 ? iter_gr : 1);
            g32 iter_val = senker_ausdruck_senken(s, quelle);
            if (senker_ist_aggregat(iter_typ))
            {
                if (iter_gr > 0) senker_emit_kopieren(s, iter_slot, iter_val, iter_gr);
            }
            else
            {
                senker_emit_speichern(s, iter_slot, iter_val, spf_ir_typ_von_datentyp(iter_typ));
            }
        }
    }

    // Feste Slots vor der Schleife anlegen (Stapelspeicher pro Schleife nur einmal belegen!)
    g32 opt_slot = senker_ist_aggregat(opt_dt)
        ? senker_emit_alloka(s, senker_datentyp_größe(opt_dt))
        : SPF_IR_WERT_UNGÜLTIG;

    SEM_symbol_t* sym = anw->für.laufsymbol;
    SEM_datentyp_t* element_dt = (sym != NULL) ? sym->datentyp : NULL;
    g32 element_slot = SPF_IR_WERT_UNGÜLTIG;
    if (element_dt != NULL)
    {
        g64 größe = senker_datentyp_größe(element_dt);
        element_slot = senker_emit_alloka(s, größe > 0 ? größe : 1);
    }
    if (sym != NULL)
    {
        SPF_senker_symbol_eintrag_t eintrag = {
            .symbol = sym,
            .name = sym->name,
            .wert_id = element_slot,
            .global_id = -1,
            .routine_id = SPF_IR_ROUTINE_UNGÜLTIG,
            .datentyp = sym->datentyp,
        };
        senker_lokal_eintragen(s, eintrag, false);
    }

    SPF_ir_block_t* b_kopf  = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("für_iter_kopf"));
    SPF_ir_block_t* b_rumpf = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("für_iter_rumpf"));
    SPF_ir_block_t* b_ende  = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("für_iter_ende"));

    senker_emit_sprung(s, b_kopf->id);

    s->aktueller_block = b_kopf->id;
    SPF_ir_routine_t* nr = bis_sf_element(&s->modul->routinen, (n64)nächstes_rid);
    g32 n_arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
    bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, iter_slot);
    SPF_ir_anweisung_t n_call = {
        .op = SPF_IR_OP_AUFRUF,
        .typ = spf_ir_routine_rückgabe(nr),
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = nächstes_rid,
        .arg_start = n_arg_start,
        .arg_anzahl = 1,
    };
    g32 opt_val = senker_emit(s, n_call, true);
    if (opt_slot != SPF_IR_WERT_UNGÜLTIG)
    {
        senker_emit_kopieren(s, opt_slot, opt_val, senker_datentyp_größe(opt_dt));
        opt_val = opt_slot;
    }

    SPF_ir_typ_e tag_typ = senker_variante_tag_ir_typ(opt_dt);
    g32 tag_val = opt_dt->variante.hat_payload
        ? senker_variante_tag_laden(s, opt_val, opt_dt)
        : senker_wert_anpassen(s, opt_val, tag_typ);
    SPF_ir_anweisung_t cmp = {
        .op = SPF_IR_OP_UNGLEICH,
        .typ = SPF_IR_TYP_BOOL,
        .op1 = tag_val,
        .op2 = senker_konst_ganz(s, tag_typ, 0),
    };
    g32 hat_element = senker_emit(s, cmp, true);
    senker_emit_verzweigung(s, hat_element, b_rumpf->id, b_ende->id);

    SPF_senker_schleife_t sch = {
        .weiter_block = b_kopf->id,
        .raus_block = b_ende->id,
        .final_tiefe = bis_sf_anzahl(&s->final_stapel),
    };
    bis_sf_hinzufügen(s->speicher, &s->schleifen, sch);

    s->aktueller_block = b_rumpf->id;
    if (element_dt != NULL && !senker_ist_größenlos(element_dt))
    {
        if (opt_dt->variante.ist_nische)
        {
            g32 wert = senker_wert_laden(s, opt_val, element_dt);
            senker_emit_speichern(s, element_slot, wert, spf_ir_typ_von_datentyp(element_dt));
        }
        else
        {
            g32 p_adr = senker_adresse_versetzen(s, opt_val, opt_dt->variante.payload_versatz);
            if (senker_ist_aggregat(element_dt))
            {
                senker_emit_kopieren(s, element_slot, p_adr, senker_datentyp_größe(element_dt));
            }
            else
            {
                g32 wert = senker_wert_laden(s, p_adr, element_dt);
                senker_emit_speichern(s, element_slot, wert, spf_ir_typ_von_datentyp(element_dt));
            }
        }
    }

    senker_anweisung_senken(s, anw->für.rumpf);
    if (!senker_block_abgeschlossen(s))
    {
        senker_emit_sprung(s, b_kopf->id);
    }

    bis_sf_entfernen_ende(&s->schleifen);
    senker_lokale_verlassen(s, vorher_symbole, anw->für.rumpf);
    s->aktueller_block = b_ende->id;
}

// `für` läuft über einen Bereich (die Zahl zählt), Feld/Sicht oder einen Iterator
static void
senker_für_senken(SPF_senker_t* s, SYN_anweisung_t* anw)
{
    SYN_knoten_t* quelle = anw->für.bedingung;
    while (quelle != NULL && quelle->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
    {
        quelle = quelle->ausdruck->klammer.ausdruck;
    }
    if (quelle == NULL)
    {
        return;
    }
    if (anw->für.iter_nächstes_sym != NULL)
    {
        senker_für_iterator_senken(s, anw, quelle);
        return;
    }
    w32 ist_reihe = quelle->art == AST_KNOTEN_AUSDRUCK_REIHE;
    SEM_datentyp_t* quell_dt = quelle->datentyp;
    if (!ist_reihe && (quell_dt == NULL || quell_dt->art != SPF_DATENTYP_ART_FELD))
    {
        return; // die Semantik hat den Fehler gemeldet
    }

    n64 vorher_symbole = bis_sf_anzahl(&s->lokale_symbole);

    SPF_ir_typ_e idx_typ = SPF_IR_TYP_N64;
    g32 anfang = SPF_IR_WERT_UNGÜLTIG;
    g32 grenze = SPF_IR_WERT_UNGÜLTIG; // Bereich: letzter Wert, sonst Anzahl der Elemente
    g32 elemente = SPF_IR_WERT_UNGÜLTIG;
    if (ist_reihe)
    {
        // Der Zähler hat den Typ des Bereichs (den der Grenzen), nicht den des ersten Werts
        SEM_datentyp_t* reihe_dt = quell_dt != NULL && sem_datentyp_ist_ganzzahl(quell_dt) ? quell_dt : NULL;
        anfang = senker_ausdruck_mit_zieltyp_senken(s, quelle->ausdruck->reihe.min, reihe_dt);
        grenze = senker_ausdruck_mit_zieltyp_senken(s, quelle->ausdruck->reihe.max, reihe_dt);
        idx_typ = SPF_IR_TYP_G32;
        if (reihe_dt != NULL && spf_ir_typ_ist_ganzzahl(spf_ir_typ_von_datentyp(reihe_dt)))
        {
            idx_typ = spf_ir_typ_von_datentyp(reihe_dt);
        }
        else if (spf_ir_typ_ist_ganzzahl(senker_wert_typ(s, anfang)))
        {
            idx_typ = senker_wert_typ(s, anfang);
        }
        anfang = senker_wert_anpassen(s, anfang, idx_typ);
        grenze = senker_wert_anpassen(s, grenze, idx_typ);
    }
    else
    {
        // Ort und Länge stehen beim Betreten der Schleife fest
        g32 adr = senker_lwert_adresse(s, quelle);
        if (adr == SPF_IR_WERT_UNGÜLTIG)
        {
            adr = senker_ausdruck_senken(s, quelle);
        }
        if (quell_dt->feld.anzahl == -1)
        {
            elemente = senker_emit_laden(s, adr, SPF_IR_TYP_ZEIGER);
            grenze = senker_emit_laden(s, senker_adresse_versetzen(s, adr, 8), SPF_IR_TYP_N64);
        }
        else
        {
            elemente = adr;
            grenze = senker_konst_ganz(s, SPF_IR_TYP_N64, quell_dt->feld.anzahl);
        }
        anfang = senker_konst_ganz(s, SPF_IR_TYP_N64, 0);
    }

    g32 idx_slot = senker_emit_alloka(s, spf_ir_typ_byte_größe(idx_typ));
    senker_emit_speichern(s, idx_slot, anfang, idx_typ);

    // Der Laufname: bei einem Bereich der Zähler selbst, sonst ein eigener Platz für das Element
    SEM_symbol_t* sym = anw->für.laufsymbol;
    g32 element_slot = SPF_IR_WERT_UNGÜLTIG;
    SEM_datentyp_t* element_dt = ist_reihe || sym == NULL ? NULL : quell_dt->feld.basis;
    if (element_dt != NULL)
    {
        g64 größe = senker_datentyp_größe(element_dt);
        element_slot = senker_emit_alloka(s, größe > 0 ? größe : 1);
    }
    if (sym != NULL)
    {
        SPF_senker_symbol_eintrag_t eintrag = {
            .symbol = sym,
            .name = sym->name,
            .wert_id = ist_reihe ? idx_slot : element_slot,
            .global_id = -1,
            .routine_id = SPF_IR_ROUTINE_UNGÜLTIG,
            .datentyp = sym->datentyp,
        };
        senker_lokal_eintragen(s, eintrag, false);
    }

    SPF_ir_block_t* b_kopf    = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("für_kopf"));
    SPF_ir_block_t* b_rumpf   = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("für_rumpf"));
    SPF_ir_block_t* b_schritt = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("für_schritt"));
    SPF_ir_block_t* b_ende    = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("für_ende"));

    senker_emit_sprung(s, b_kopf->id);

    s->aktueller_block = b_kopf->id;
    // `a..=b` schließt das Ende ein; `a..b` und die Elemente zählen bis davor
    w32 mit_ende = ist_reihe && quelle->ausdruck->reihe.inklusiv;
    SPF_ir_anweisung_t vergl = {
        .op = mit_ende ? SPF_IR_OP_KLEINER_GLEICH : SPF_IR_OP_KLEINER,
        .typ = SPF_IR_TYP_BOOL,
        .op1 = senker_emit_laden(s, idx_slot, idx_typ),
        .op2 = grenze,
    };
    g32 weiter_gehen = senker_emit(s, vergl, true);
    senker_emit_verzweigung(s, weiter_gehen, b_rumpf->id, b_ende->id);

    SPF_senker_schleife_t sch = {
        .weiter_block = b_schritt->id,
        .raus_block = b_ende->id,
        .final_tiefe = bis_sf_anzahl(&s->final_stapel),
    };
    bis_sf_hinzufügen(s->speicher, &s->schleifen, sch);

    s->aktueller_block = b_rumpf->id;
    if (element_dt != NULL && !senker_ist_größenlos(element_dt))
    {
        SPF_ir_anweisung_t wahl = {
            .op = SPF_IR_OP_ADRESSE_INDEX,
            .typ = SPF_IR_TYP_ZEIGER,
            .op1 = elemente,
            .op2 = senker_wert_anpassen(s, senker_emit_laden(s, idx_slot, idx_typ), SPF_IR_TYP_G64),
            .ganz_wert = senker_datentyp_größe(element_dt),
        };
        g32 element_adr = senker_emit(s, wahl, true);
        if (senker_ist_aggregat(element_dt))
        {
            senker_emit_kopieren(s, element_slot, element_adr, senker_datentyp_größe(element_dt));
        }
        else
        {
            senker_wert_in_slot_schreiben(s, element_slot, senker_wert_laden(s, element_adr, element_dt), element_dt);
        }
    }
    senker_anweisung_senken(s, anw->für.rumpf);
    senker_emit_sprung(s, b_schritt->id);

    s->aktueller_block = b_schritt->id;
    if (mit_ende)
    {
        // Nach dem letzten Wert nicht mehr hochzählen: er kann der größte seines Typs sein
        SPF_ir_anweisung_t letzter = {
            .op = SPF_IR_OP_GLEICH,
            .typ = SPF_IR_TYP_BOOL,
            .op1 = senker_emit_laden(s, idx_slot, idx_typ),
            .op2 = grenze,
        };
        g32 fertig = senker_emit(s, letzter, true);
        SPF_ir_block_t* b_weiter = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("für_weiter"));
        senker_emit_verzweigung(s, fertig, b_ende->id, b_weiter->id);
        s->aktueller_block = b_weiter->id;
    }
    g32 stand = senker_emit_laden(s, idx_slot, idx_typ);
    SPF_ir_anweisung_t inc = {
        .op = SPF_IR_OP_ADD,
        .typ = idx_typ,
        .op1 = stand,
        .op2 = senker_konst_ganz(s, idx_typ, 1),
    };
    g32 neu = senker_emit(s, inc, true);
    senker_emit_speichern(s, idx_slot, neu, idx_typ);
    senker_emit_sprung(s, b_kopf->id);

    bis_sf_entfernen_ende(&s->schleifen);
    senker_lokale_verlassen(s, vorher_symbole, anw->für.rumpf);
    s->aktueller_block = b_ende->id;
}

#include "spf/senker_bündel.c"

static void
senker_ausdruck_in_ziel_senken(SPF_senker_t* s, SYN_knoten_t* ausdruck, g32 adr, SEM_datentyp_t* dt)
{
    if (ausdruck->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM && senker_ist_aggregat(dt))
    {
        senker_kompositum_in_ziel_senken(s, ausdruck, adr, dt);
    }
    else if (senker_ist_aggregat(dt))
    {
        g32 quell_adr = senker_ausdruck_mit_zieltyp_senken(s, ausdruck, dt);
        senker_emit_kopieren(s, adr, quell_adr, senker_datentyp_größe(dt));
    }
    else
    {
        senker_wert_in_slot_schreiben(s, adr, senker_ausdruck_senken(s, ausdruck), dt);
    }
}

static w32
senker_hat_standardwerte(SEM_datentyp_t* dt)
{
    if (dt == NULL)
    {
        return false;
    }
    if (dt->art == SPF_DATENTYP_ART_VARIANTE)
    {
        return sem_variante_standardeintrag(dt) != NULL; // null ist kein Eintrag: der erste gilt
    }
    if (dt->art == SPF_DATENTYP_ART_FELD)
    {
        return dt->feld.anzahl > 0 && senker_hat_standardwerte(dt->feld.basis);
    }
    if (dt->art != SPF_DATENTYP_ART_SCHABLONE)
    {
        return false;
    }
    if (dt->ist_umgebung)
    {
        return true;
    }
    for (g32 i = 0; i < bis_feld_anzahl(dt->schablone.eigenschaften); ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
        if (e->standard != NULL || senker_hat_standardwerte(e->datentyp))
        {
            return true;
        }
    }
    return false;
}

static g32
senker_global_adresse(SPF_senker_t* s, g32 global_id)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_GLOBAL_ADRESSE,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = global_id,
    };
    return senker_emit(s, a, true);
}

static void
senker_feld_standardwert(SPF_senker_t* s, g32 adr, SEM_datentyp_schablone_eigenschaft_t* e)
{
    if (e->standard != NULL)
    {
        senker_ausdruck_in_ziel_senken(s, e->standard, senker_adresse_versetzen(s, adr, e->versatz), e->datentyp);
    }
    else if (senker_hat_standardwerte(e->datentyp))
    {
        senker_standardwerte(s, senker_adresse_versetzen(s, adr, e->versatz), e->datentyp);
    }
}

// Kopiert die `#umgebung`-Felder, die nicht in `angaben` stehen, aus der beim Start gemerkten
// Standard-umgebung. Auch Felder anderer Module, die diese Sicht nicht nennt.
static void
senker_umgebung_standardwerte(SPF_senker_t* s, g32 adr, SEM_datentyp_t* dt, const BIS_feld_t* angaben)
{
    if (s->standard_umgebung <= 0)
    {
        return;
    }
    SEM_umgebung_plan_t* plan = s->semantik->umgebung_plan;
    for (n64 f = 0; f < bis_sf_anzahl(&plan->felder); ++f)
    {
        SEM_umgebung_feld_t* feld = bis_sf_element(&plan->felder, f);
        w32 angegeben = false;
        g32 anz = angaben != NULL ? bis_feld_anzahl(*angaben) : 0;
        for (g32 i = 0; i < anz && !angegeben; ++i)
        {
            SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(*angaben, i);
            if (e == NULL)
            {
                continue;
            }
            BIS_text_t name = e->name;
            if (!e->ist_benamt && i < bis_feld_anzahl(dt->schablone.eigenschaften))
            {
                SEM_datentyp_schablone_eigenschaft_t* se = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
                name = se->name;
            }
            angegeben = bis_text_ist_gleich(name, feld->name);
        }
        if (!angegeben)
        {
            g32 quelle = senker_adresse_versetzen(
                s, senker_global_adresse(s, s->standard_umgebung - 1), feld->versatz);
            senker_emit_kopieren(s, senker_adresse_versetzen(s, adr, feld->versatz), quelle,
                senker_datentyp_größe(feld->datentyp));
        }
    }
}

// Füllt die Elemente `ab`..Ende eines Feldes: eines aufbauen, dann in Verdopplungsschritten kopieren
static void
senker_feld_standardwerte(SPF_senker_t* s, g32 adr, SEM_datentyp_t* dt, g64 ab)
{
    g64 anzahl = dt->feld.anzahl - ab;
    if (anzahl <= 0 || !senker_hat_standardwerte(dt->feld.basis))
    {
        return;
    }
    g64 größe = senker_datentyp_größe(dt->feld.basis);
    g32 anfang = senker_adresse_versetzen(s, adr, ab * größe);
    senker_standardwerte(s, anfang, dt->feld.basis);
    for (g64 fertig = 1; fertig < anzahl; fertig *= 2)
    {
        g64 teil = fertig < anzahl - fertig ? fertig : anzahl - fertig;
        senker_emit_kopieren(s, senker_adresse_versetzen(s, anfang, fertig * größe), anfang, teil * größe);
    }
}

// Schreibt Kennzahl und Standards der Nutzdaten des Eintrags `e` in genullten Speicher einer Variante
static void
senker_variante_eintrag_schreiben(
    SPF_senker_t* s, g32 adr, SEM_datentyp_t* var_dt, SEM_datentyp_variante_eintrag_t* e)
{
    var_dt = sem_datentyp_voll(var_dt);
    SPF_ir_typ_e tag = senker_variante_tag_ir_typ(var_dt);
    senker_emit_speichern(s, adr, senker_konst_ganz(s, tag, e->tag), tag);

    g64 ab = var_dt->variante.payload_versatz;
    if (e->art == SYN_VARIANTE_EINTRAG_EINZEL)
    {
        senker_standardwerte(s, senker_adresse_versetzen(s, adr, ab), sem_datentyp_voll(e->einzel_typ));
    }
    else if (e->art == SYN_VARIANTE_EINTRAG_TUPEL)
    {
        for (g32 k = 0; k < bis_feld_anzahl(e->tupel_typen); ++k)
        {
            g64 versatz = ab + *(g64*)bis_feld_zgr_element(e->tupel_versätze, k);
            senker_standardwerte(s, senker_adresse_versetzen(s, adr, versatz),
                sem_datentyp_voll(*(SEM_datentyp_t**)bis_feld_zgr_element(e->tupel_typen, k)));
        }
    }
    else if (e->art == SYN_VARIANTE_EINTRAG_FELDER && e->felder_schablone != NULL)
    {
        senker_standardwerte(s, senker_adresse_versetzen(s, adr, ab), sem_datentyp_voll(e->felder_schablone));
    }
}

// Schreibt die Feldstandards in genullten Speicher vom Typ `dt`
static void
senker_standardwerte(SPF_senker_t* s, g32 adr, SEM_datentyp_t* dt)
{
    if (!senker_hat_standardwerte(dt))
    {
        return;
    }
    if (dt->art == SPF_DATENTYP_ART_VARIANTE)
    {
        senker_variante_eintrag_schreiben(s, adr, dt, sem_variante_standardeintrag(dt));
        return;
    }
    if (dt->art == SPF_DATENTYP_ART_FELD)
    {
        senker_feld_standardwerte(s, adr, dt, 0);
        return;
    }
    if (dt->ist_umgebung)
    {
        senker_umgebung_standardwerte(s, adr, dt, NULL);
        return;
    }
    for (g32 i = 0; i < bis_feld_anzahl(dt->schablone.eigenschaften); ++i)
    {
        senker_feld_standardwert(s, adr, bis_feld_zgr_element(dt->schablone.eigenschaften, i));
    }
}

// Wert eines Platzes ohne Anfangswert: Null bzw. die Feldstandards
static g32
senker_standardwert(SPF_senker_t* s, SEM_datentyp_t* dt, SPF_ir_typ_e ir_typ)
{
    SEM_datentyp_variante_eintrag_t* erster = dt != NULL ? sem_variante_standardeintrag(dt) : NULL;
    if (erster != NULL && !senker_ist_aggregat(dt))
    {
        return senker_konst_ganz(s, ir_typ, erster->tag); // Variante ohne Nutzdaten: nur die Kennzahl
    }
    g32 wert = senker_nullwert(s, dt, ir_typ);
    senker_standardwerte(s, wert, dt);
    return wert;
}

// Wert der Rückgabe `index` der laufenden Routine, wenn `ergo` sie nicht nennt: ihr Standardwert,
// sonst null (so füllt auch `oder_ergo` die übrigen Rückgaben)
static g32
senker_rückgabe_standardwert(SPF_senker_t* s, SEM_datentyp_t* routine_dt, g32 index)
{
    SEM_datentyp_t* dt = *(SEM_datentyp_t**)bis_feld_zgr_element(routine_dt->routine.rückgaben, index);
    SYN_knoten_t* standard = index < bis_feld_anzahl(routine_dt->routine.rückgabe_standards)
        ? *(SYN_knoten_t**)bis_feld_zgr_element(routine_dt->routine.rückgabe_standards, index)
        : NULL;
    if (standard != NULL)
    {
        return senker_ausdruck_mit_zieltyp_senken(s, standard, dt);
    }
    return senker_standardwert(s, dt, spf_ir_typ_von_datentyp(dt));
}

// Ende des Rumpfs ohne `ergo`: Haben alle Rückgaben einen Standardwert, werden sie geliefert
static void
senker_rückgabe_ende(SPF_senker_t* s)
{
    SEM_datentyp_t* r_dt = s->aktuelle_routine_dt;
    g32 n = r_dt != NULL ? bis_feld_anzahl(r_dt->routine.rückgaben) : 0;
    w32 alle = n > 0 && bis_feld_anzahl(r_dt->routine.rückgabe_standards) == n;
    for (g32 r = 0; alle && r < n; ++r)
    {
        alle = *(SYN_knoten_t**)bis_feld_zgr_element(r_dt->routine.rückgabe_standards, r) != NULL;
    }
    if (!alle)
    {
        senker_final_ausführen_bis(s, 0);
        senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
        return;
    }
    g32* vals = (g32*)s->speicher->Anfordern(s->speicher, (g64)n * (g64)sizeof(g32));
    for (g32 r = 0; r < n; ++r)
    {
        vals[r] = senker_rückgabe_standardwert(s, r_dt, r);
    }
    senker_final_ausführen_bis(s, 0);
    senker_emit_mehrfach_rückgabe(s, vals, n);
}

// Standards für alles, was ein Kompositum nicht selbst angibt
static void
senker_kompositum_standardwerte(SPF_senker_t* s, SYN_knoten_t* knoten, g32 ziel_adr, SEM_datentyp_t* ziel_dt)
{
    if (!senker_hat_standardwerte(ziel_dt))
    {
        return;
    }

    BIS_feld_t angaben = knoten->ausdruck->kompositum.eigenschaften;
    g32 anz = bis_feld_anzahl(angaben);
    if (ziel_dt->art == SPF_DATENTYP_ART_FELD)
    {
        senker_feld_standardwerte(s, ziel_adr, ziel_dt, anz);
        return;
    }
    if (ziel_dt->ist_umgebung)
    {
        senker_umgebung_standardwerte(s, ziel_adr, ziel_dt, &angaben);
        return;
    }

    for (g32 f = 0; f < bis_feld_anzahl(ziel_dt->schablone.eigenschaften); ++f)
    {
        SEM_datentyp_schablone_eigenschaft_t* feld = bis_feld_zgr_element(ziel_dt->schablone.eigenschaften, f);
        w32 angegeben = false;
        for (g32 i = 0; i < anz && !angegeben; ++i)
        {
            SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(angaben, i);
            angegeben = e != NULL && (e->ist_benamt ? bis_text_ist_gleich(e->name, feld->name) : i == f);
        }
        if (!angegeben)
        {
            senker_feld_standardwert(s, ziel_adr, feld);
        }
    }
}

static void
senker_kompositum_in_ziel_senken(SPF_senker_t* s, SYN_knoten_t* knoten, g32 ziel_adr, SEM_datentyp_t* ziel_dt)
{
    if (knoten == NULL || knoten->art != AST_KNOTEN_AUSDRUCK_KOMPOSITUM || ziel_adr == SPF_IR_WERT_UNGÜLTIG)
    {
        return;
    }

    if (ziel_dt == NULL)
    {
        ziel_dt = knoten->datentyp;
    }

    BIS_feld_t eigenschaften = knoten->ausdruck->kompositum.eigenschaften;
    g32 anz = bis_feld_anzahl(eigenschaften);
    if (ziel_dt != NULL && ziel_dt->art == SPF_DATENTYP_ART_VEREINIGUNG)
    {
        // Restbytes deterministisch nullen, bevor das gewählte Feld geschrieben wird
        g64 größe = senker_datentyp_größe(ziel_dt);
        if (größe > 0)
        {
            SPF_ir_anweisung_t nullen = {
                .op = SPF_IR_OP_NULLEN,
                .typ = SPF_IR_TYP_EINHEIT,
                .op1 = ziel_adr,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = größe,
            };
            senker_emit(s, nullen, false);
        }
    }
    else
    {
        senker_kompositum_standardwerte(s, knoten, ziel_adr, ziel_dt);
    }

    for (g32 i = 0; i < anz; ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(eigenschaften, i);
        if (e == NULL || e->ausdruck == NULL)
        {
            continue;
        }

        g64 versatz = 0;
        SEM_datentyp_t* feld_dt = e->ausdruck->datentyp;

        if (ziel_dt != NULL &&
            (ziel_dt->art == SPF_DATENTYP_ART_SCHABLONE || ziel_dt->art == SPF_DATENTYP_ART_VEREINIGUNG))
        {
            if (e->ist_benamt)
            {
                versatz = senker_schablone_feld_versatz(ziel_dt, e->name, &feld_dt);
            }
            else if (i < bis_feld_anzahl(ziel_dt->schablone.eigenschaften))
            {
                SEM_datentyp_schablone_eigenschaft_t* se =
                    bis_feld_zgr_element(ziel_dt->schablone.eigenschaften, i);
                if (se != NULL)
                {
                    versatz = se->versatz;
                    feld_dt = se->datentyp;
                }
            }
        }
        else if (ziel_dt != NULL && ziel_dt->art == SPF_DATENTYP_ART_TEXT)
        {
            if (bis_text_ist_gleich(e->name, bis_text("länge")))
            {
                versatz = 8;
                feld_dt = s->semantik != NULL ? s->semantik->typen.n64 : e->ausdruck->datentyp;
            }
            else
            {
                feld_dt = e->ausdruck->datentyp; // [*]N8 an Versatz 0
            }
        }
        else if (ziel_dt != NULL && ziel_dt->art == SPF_DATENTYP_ART_FELD)
        {
            if (ziel_dt->feld.anzahl == -1 && e->ist_benamt)
            {
                if (bis_text_ist_gleich(e->name, bis_text("daten")))
                {
                    versatz = 0;
                    feld_dt = sem_datentyp_mehrfach_zeiger(s->speicher, ziel_dt->feld.basis);
                }
                else if (bis_text_ist_gleich(e->name, bis_text("länge")))
                {
                    versatz = 8;
                    feld_dt = s->semantik != NULL ? s->semantik->typen.n64 : e->ausdruck->datentyp;
                }
            }
            else
            {
                feld_dt = ziel_dt->feld.basis;
                versatz = (g64)i * senker_datentyp_größe(feld_dt);
            }
        }

        SPF_ir_anweisung_t adr_anw = {
            .op = SPF_IR_OP_ADRESSE_VERSATZ,
            .typ = SPF_IR_TYP_ZEIGER,
            .op1 = ziel_adr,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = versatz,
        };
        g32 feld_adr = senker_emit(s, adr_anw, true);

        if (e->ausdruck->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM && senker_ist_aggregat(feld_dt))
        {
            senker_kompositum_in_ziel_senken(s, e->ausdruck, feld_adr, feld_dt);
        }
        else if (senker_ist_aggregat(feld_dt))
        {
            g32 quell_adr = senker_ausdruck_mit_zieltyp_senken(s, e->ausdruck, feld_dt);
            senker_emit_kopieren(s, feld_adr, quell_adr, senker_datentyp_größe(feld_dt));
        }
        else
        {
            senker_wert_in_slot_schreiben(s, feld_adr, senker_ausdruck_senken(s, e->ausdruck), feld_dt);
        }
    }
}

static w32
senker_ist_aufruf_über_wert(SYN_knoten_t* knoten)
{
    SYN_knoten_t* basis = knoten->ausdruck->aufruf.basis;
    return basis != NULL && basis->datentyp != NULL && basis->datentyp->art == SPF_DATENTYP_ART_ROUTINE &&
           !knoten->ausdruck->aufruf.ist_methoden_aufruf &&
           knoten->ausdruck->aufruf.aufgelöste_routine == NULL &&
           knoten->ausdruck->aufruf.monomorph_name.größe == 0 &&
           (basis->symbol == NULL || (basis->symbol->art != SYM_ROUTINE && basis->symbol->art != SYM_DATENTYP));
}

static g32
senker_wert_aufruf_senken(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    SYN_knoten_t* basis = knoten->ausdruck->aufruf.basis;
    SEM_datentyp_t* r_dt = basis->datentyp;
    g32 ziel = senker_ausdruck_senken(s, basis);

    BIS_feld_t argumente = knoten->ausdruck->aufruf.argumente;
    g32 anzahl = bis_feld_anzahl(argumente);
    g32* werte = s->speicher->Anfordern(s->speicher, (g64)(anzahl > 0 ? anzahl : 1) * (g64)sizeof(g32));
    w32 ist_c = r_dt->routine.ist_c;
    for (g32 i = 0; i < anzahl; ++i)
    {
        SEM_datentyp_t* pdt = i < bis_feld_anzahl(r_dt->routine.parameter)
            ? *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.parameter, i)
            : NULL;
        g32 w = senker_ausdruck_mit_zieltyp_senken(s, bis_feld_zgr_element(argumente, i), pdt);
        SPF_ir_typ_e pt = spf_ir_typ_von_datentyp(pdt);
        werte[i] = pt == SPF_IR_TYP_EINHEIT ? w : senker_wert_anpassen(s, w, pt);
    }

    // Die Schale eines C-Funktionszeigers prüft selbst auf null
    if (!ist_c && senker_sicherheits_prüfungen_aktiv(s))
    {
        SPF_ir_anweisung_t cmp = {
            .op = SPF_IR_OP_GLEICH,
            .typ = SPF_IR_TYP_BOOL,
            .op1 = ziel,
            .op2 = senker_konst_ganz(s, SPF_IR_TYP_ZEIGER, 0),
        };
        g32 ist_leer = senker_emit(s, cmp, true);
        g32 b_panik = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("wert_leer"))->id;
        g32 b_ok = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("wert_ok"))->id;
        senker_emit_verzweigung(s, ist_leer, b_panik, b_ok);
        s->aktueller_block = b_panik;
        senker_emit_panik(s, "Aufruf eines leeren Routinenwerts");
        s->aktueller_block = b_ok;
    }

    g32 hülle = ist_c ? senker_c_zeiger_hülle(s, r_dt) : SPF_IR_ROUTINE_UNGÜLTIG;
    g32 arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
    if (ist_c)
    {
        bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, ziel);
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, werte[i]);
    }

    g32 slot = senker_ist_aggregat(knoten->datentyp)
        ? senker_emit_alloka(s, senker_datentyp_größe(knoten->datentyp))
        : SPF_IR_WERT_UNGÜLTIG;
    SPF_ir_typ_e rt = spf_ir_typ_von_datentyp(knoten->datentyp);
    SPF_ir_anweisung_t aufruf = {
        .op = ist_c ? SPF_IR_OP_AUFRUF : SPF_IR_OP_AUFRUF_INDIREKT,
        .typ = rt,
        .op1 = ist_c ? SPF_IR_WERT_UNGÜLTIG : ziel,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = ist_c ? hülle : 1, // sonst 1: Aufruf über einen Routinenwert
        .ganz_hoch = ist_c ? 0 : senker_rückgabe_bytes(r_dt, knoten->datentyp),
        .breite_ergebnisse = ist_c ? 0 : senker_breite_ergebnisse(r_dt),
        .arg_start = arg_start,
        .arg_anzahl = ist_c ? anzahl + 1 : anzahl,
    };
    g32 ergebnis = senker_emit(s, aufruf, rt != SPF_IR_TYP_EINHEIT);
    if (slot != SPF_IR_WERT_UNGÜLTIG && ergebnis != SPF_IR_WERT_UNGÜLTIG)
    {
        senker_emit_kopieren(s, slot, ergebnis, senker_datentyp_größe(knoten->datentyp));
        return slot;
    }
    return ergebnis;
}

// Routinenname als Wert (auch `Modul/Routine`); SPF_IR_WERT_UNGÜLTIG, wenn der Knoten keiner ist
static g32
senker_routine_wert_senken(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    SEM_symbol_t* symbol = sem_lambda_symbol(knoten);
    if (symbol == NULL)
    {
        if (knoten == NULL || knoten->ist_aufruf_ziel || knoten->symbol == NULL || knoten->symbol->art != SYM_ROUTINE ||
            (knoten->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER && knoten->art != AST_KNOTEN_AUSDRUCK_EIGENSCHAFT))
        {
            return SPF_IR_WERT_UNGÜLTIG;
        }
        symbol = knoten->symbol;
    }
    SPF_senker_symbol_eintrag_t* e = senker_modul_symbol_suchen(s, symbol, symbol->name);
    if (e == NULL || e->routine_id == SPF_IR_ROUTINE_UNGÜLTIG)
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_ROUTINE_ADRESSE,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = e->routine_id,
    };
    return senker_emit(s, a, true);
}

static g32 senker_selbst_info(SPF_senker_t* s, SYN_knoten_t* knoten);
static g32 senker_selbst_dahinter(SPF_senker_t* s, SYN_knoten_t* knoten);
static g32 senker_selbst_dahinter_als(SPF_senker_t* s, SYN_knoten_t* knoten);

static g32 senker_ausdruck_an_stelle_senken(SPF_senker_t* s, SYN_knoten_t* knoten);

#include "spf/senker_code.c"

static g32
senker_ausdruck_senken(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    SPF_stelle_t außen = s->ort;
    senker_code_vermerken(s, knoten->datentyp, knoten->spanne);
    senker_ort_setzen(s, knoten);
    g32 wert = senker_ausdruck_an_stelle_senken(s, knoten);
    s->ort = außen;
    return wert;
}

// Eine Operatorkette steigt je Glied durch senker_binär_senken ab (SPF_SYNTAX_MAX_OPERATOREN): Was erst nach den
// Operanden kommt, steht darum in eigenen Routinen, deren Rahmen nicht unter ihnen liegt.

// Operator-Ueberladung ueber Standard-Vertraege (`+`, `-`, `*`, `:`, `==`, `!=`, `<`, ...)
static g32
senker_binär_methode_suchen(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    SEM_symbol_t* op_sym = knoten->ausdruck->binär.operator_methode;
    BIS_text_t op_name = knoten->ausdruck->binär.operator_methode_name;
    if (op_sym == NULL)
    {
        return SPF_IR_ROUTINE_UNGÜLTIG;
    }
    SPF_senker_symbol_eintrag_t* mod = senker_modul_symbol_suchen(s, op_sym, op_name);
    if (mod != NULL && mod->routine_id != SPF_IR_ROUTINE_UNGÜLTIG)
    {
        return mod->routine_id;
    }
    SPF_ir_routine_t* r = spf_ir_routine_suchen(s->modul, op_name);
    return r != NULL ? r->id : SPF_IR_ROUTINE_UNGÜLTIG;
}

// Ruft die Methode mit den schon gesenkten Operanden und deutet ihr Ergebnis (`!=`, `<`, …)
static g32
senker_binär_methode_rufen(SPF_senker_t* s, SYN_knoten_t* knoten, g32 rid, g32 lval, g32 rval)
{
    SPF_ir_routine_t* zr = bis_sf_element(&s->modul->routinen, (n64)rid);
    g32 arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
    bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, lval);
    bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, rval);
    g32 op_sicher_slot = senker_ist_aggregat(knoten->datentyp)
        ? senker_emit_alloka(s, senker_datentyp_größe(knoten->datentyp))
        : SPF_IR_WERT_UNGÜLTIG;
    SPF_ir_anweisung_t call = {
        .op = SPF_IR_OP_AUFRUF,
        .typ = spf_ir_routine_rückgabe(zr),
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = rid,
        .arg_start = arg_start,
        .arg_anzahl = 2,
    };
    g32 res = senker_emit(s, call, spf_ir_routine_rückgabe(zr) != SPF_IR_TYP_EINHEIT);
    if (op_sicher_slot != SPF_IR_WERT_UNGÜLTIG && res != SPF_IR_WERT_UNGÜLTIG)
    {
        senker_emit_kopieren(s, op_sicher_slot, res, senker_datentyp_größe(knoten->datentyp));
        res = op_sicher_slot;
    }
    if (knoten->ausdruck->binär.operator_negieren)
    {
        SPF_ir_anweisung_t neg = {
            .op = SPF_IR_OP_NICHT,
            .typ = SPF_IR_TYP_BOOL,
            .op1 = senker_wert_anpassen(s, res, SPF_IR_TYP_BOOL),
            .op2 = SPF_IR_WERT_UNGÜLTIG,
        };
        return senker_emit(s, neg, true);
    }
    if (knoten->ausdruck->binär.operator_vergleich_op != 0)
    {
        SPF_ir_op_e cmp_op = SPF_IR_OP_KLEINER;
        switch (knoten->ausdruck->binär.operator_vergleich_op)
        {
            case AST_AUSDRUCK_BINÄR_KLEINER:        cmp_op = SPF_IR_OP_KLEINER; break;
            case AST_AUSDRUCK_BINÄR_KLEINER_GLEICH: cmp_op = SPF_IR_OP_KLEINER_GLEICH; break;
            case AST_AUSDRUCK_BINÄR_GRÖẞER:         cmp_op = SPF_IR_OP_GRÖSSER; break;
            case AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH:  cmp_op = SPF_IR_OP_GRÖSSER_GLEICH; break;
            default: break;
        }
        SPF_ir_typ_e rt = senker_wert_typ(s, res);
        SPF_ir_anweisung_t cmp = {
            .op = cmp_op,
            .typ = SPF_IR_TYP_BOOL,
            .op1 = res,
            .op2 = senker_konst_ganz(s, rt, 0),
        };
        return senker_emit(s, cmp, true);
    }
    return res;
}

static g32
senker_binär_methode_senken(SPF_senker_t* s, SYN_knoten_t* knoten, g32 rid)
{
    SEM_symbol_t* op_sym = knoten->ausdruck->binär.operator_methode;
    senker_hlsl_aufruf_merken(s, knoten, rid);
    SPF_ir_routine_t* zr = bis_sf_element(&s->modul->routinen, (n64)rid);
    SYN_knoten_t* lk = knoten->ausdruck->binär.links;
    SYN_knoten_t* rk = knoten->ausdruck->binär.rechts;
    SEM_datentyp_t* p0 = (op_sym->datentyp != NULL && bis_feld_anzahl(op_sym->datentyp->routine.parameter) >= 1)
        ? *(SEM_datentyp_t**)bis_feld_zgr_element(op_sym->datentyp->routine.parameter, 0) : NULL;
    SEM_datentyp_t* p1 = (op_sym->datentyp != NULL && bis_feld_anzahl(op_sym->datentyp->routine.parameter) >= 2)
        ? *(SEM_datentyp_t**)bis_feld_zgr_element(op_sym->datentyp->routine.parameter, 1) : NULL;

    g32 lval = senker_operand_senken(s, lk, p0);
    if (p0 != NULL && p0->art != SPF_DATENTYP_ART_ZEIGER && spf_ir_routine_parameter_anzahl(zr) > 0)
    {
        lval = senker_wert_anpassen(s, lval, spf_ir_routine_parameter(zr, 0));
    }
    g32 rval = (p1 != NULL && p1->art != SPF_DATENTYP_ART_ZEIGER)
        ? senker_ausdruck_mit_zieltyp_senken(s, rk, p1) // `…Mit[R]`: R als Wert
        : senker_operand_senken(s, rk, p1);
    if (p1 != NULL && p1->art != SPF_DATENTYP_ART_ZEIGER && spf_ir_routine_parameter_anzahl(zr) > 1)
    {
        rval = senker_wert_anpassen(s, rval, spf_ir_routine_parameter(zr, 1));
    }
    return senker_binär_methode_rufen(s, knoten, rid, lval, rval);
}

// Short-Circuit fuer logisches UND / ODER ueber echte CFG-Basisbloecke!
static g32
senker_binär_logisch_senken(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    g32 op_art = knoten->ausdruck->binär.op;
    g32 erg_slot = senker_emit_alloka(s, 1);
    g32 links = senker_ausdruck_senken(s, knoten->ausdruck->binär.links);
    links = senker_wert_anpassen(s, links, SPF_IR_TYP_BOOL);

    SPF_ir_block_t* b_rechts = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("logik_rechts"));
    SPF_ir_block_t* b_kurz   = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("logik_kurz"));
    SPF_ir_block_t* b_ende   = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("logik_ende"));

    if (op_art == AST_AUSDRUCK_BINÄR_LUND)
    {
        senker_emit_verzweigung(s, links, b_rechts->id, b_kurz->id);
    }
    else
    {
        senker_emit_verzweigung(s, links, b_kurz->id, b_rechts->id);
    }

    // Kurzschluss-Block
    s->aktueller_block = b_kurz->id;
    g32 kurz_wert = senker_konst_bool(s, op_art == AST_AUSDRUCK_BINÄR_LODER);
    senker_emit_speichern(s, erg_slot, kurz_wert, SPF_IR_TYP_BOOL);
    senker_emit_sprung(s, b_ende->id);

    // Rechte Seite nur wenn noetig auswerten
    s->aktueller_block = b_rechts->id;
    g32 rechts = senker_ausdruck_senken(s, knoten->ausdruck->binär.rechts);
    rechts = senker_wert_anpassen(s, rechts, SPF_IR_TYP_BOOL);
    senker_emit_speichern(s, erg_slot, rechts, SPF_IR_TYP_BOOL);
    senker_emit_sprung(s, b_ende->id);

    s->aktueller_block = b_ende->id;
    return senker_emit_laden(s, erg_slot, SPF_IR_TYP_BOOL);
}

// Variante mit Nutzdaten gegen Eintrag ohne: Marken vergleichen, nicht die Adressen
static g32
senker_binär_marke_vergleichen(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    g32 op_art = knoten->ausdruck->binär.op;
    SYN_knoten_t* wert = knoten->ausdruck->binär.marke_links_fest
        ? knoten->ausdruck->binär.rechts : knoten->ausdruck->binär.links;
    SPF_ir_typ_e tag_typ = senker_variante_tag_ir_typ(wert->datentyp);
    g32 tag = senker_variante_tag_laden(s, senker_ausdruck_senken(s, wert), wert->datentyp);
    SPF_ir_anweisung_t cmp = {
        .op = op_art == AST_AUSDRUCK_BINÄR_UNGLEICH ? SPF_IR_OP_UNGLEICH : SPF_IR_OP_GLEICH,
        .typ = SPF_IR_TYP_BOOL,
        .op1 = tag,
        .op2 = senker_konst_ganz(s, tag_typ, knoten->ausdruck->binär.marke_wert),
    };
    return senker_emit(s, cmp, true);
}

// Verknüpft die beiden schon gesenkten Operanden
static g32
senker_binär_rechnen(SPF_senker_t* s, SYN_knoten_t* knoten, g32 links, g32 rechts)
{
    g32 op_art = knoten->ausdruck->binär.op;

    // Zeigerarithmetik auf Mehrfach-Zeigern [*]T
    SYN_knoten_t* lk_ast = knoten->ausdruck->binär.links;
    SYN_knoten_t* rk_ast = knoten->ausdruck->binär.rechts;
    if ((op_art == AST_AUSDRUCK_BINÄR_ADDITION || op_art == AST_AUSDRUCK_BINÄR_SUBTRAKTION) &&
        lk_ast != NULL && lk_ast->datentyp != NULL && lk_ast->datentyp->art == SPF_DATENTYP_ART_ZEIGER)
    {
        g64 stride = senker_datentyp_größe(lk_ast->datentyp->zeiger.basis);
        if (rk_ast != NULL && rk_ast->datentyp != NULL && rk_ast->datentyp->art == SPF_DATENTYP_ART_ZEIGER)
        {
            g32 l_g64 = senker_wert_anpassen(s, links, SPF_IR_TYP_G64);
            g32 r_g64 = senker_wert_anpassen(s, rechts, SPF_IR_TYP_G64);
            SPF_ir_anweisung_t sub_a = {
                .op = SPF_IR_OP_SUB_UMBRUCH,
                .typ = SPF_IR_TYP_G64,
                .op1 = l_g64,
                .op2 = r_g64,
            };
            g32 diff = senker_emit(s, sub_a, true);
            if (stride > 1)
            {
                SPF_ir_anweisung_t div_a = {
                    .op = SPF_IR_OP_DIV,
                    .typ = SPF_IR_TYP_G64,
                    .op1 = diff,
                    .op2 = senker_konst_ganz(s, SPF_IR_TYP_G64, stride),
                };
                return senker_emit(s, div_a, true);
            }
            return diff;
        }

        g32 idx = senker_wert_anpassen(s, rechts, SPF_IR_TYP_G64);
        if (op_art == AST_AUSDRUCK_BINÄR_SUBTRAKTION)
        {
            SPF_ir_anweisung_t neg_a = {
                .op = SPF_IR_OP_NEG,
                .typ = SPF_IR_TYP_G64,
                .op1 = idx,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
            };
            idx = senker_emit(s, neg_a, true);
        }
        SPF_ir_anweisung_t ptr_a = {
            .op = SPF_IR_OP_ADRESSE_INDEX,
            .typ = SPF_IR_TYP_ZEIGER,
            .op1 = links,
            .op2 = idx,
            .ganz_wert = stride,
        };
        return senker_emit(s, ptr_a, true);
    }

    SPF_ir_typ_e lt = senker_wert_typ(s, links);
    SPF_ir_typ_e rt = senker_wert_typ(s, rechts);
    SPF_ir_typ_e gemeinsamer_typ = lt;
    if (spf_ir_typ_ist_bündel(lt) || spf_ir_typ_ist_bündel(rt))
    {
        return senker_bündel_binär(s, op_art, links, rechts);
    }

    if (spf_ir_typ_ist_dezimal(lt) || spf_ir_typ_ist_dezimal(rt))
    {
        gemeinsamer_typ = (lt == SPF_IR_TYP_D64 || rt == SPF_IR_TYP_D64) ? SPF_IR_TYP_D64 : SPF_IR_TYP_D32;
    }
    else if (spf_ir_typ_ist_ganzzahl(lt) && spf_ir_typ_ist_ganzzahl(rt))
    {
        gemeinsamer_typ = spf_ir_typ_byte_größe(lt) >= spf_ir_typ_byte_größe(rt) ? lt : rt;
    }

    links = senker_wert_anpassen(s, links, gemeinsamer_typ);
    rechts = senker_wert_anpassen(s, rechts, gemeinsamer_typ);

    SPF_ir_op_e ir_op = SPF_IR_OP_ADD;
    SPF_ir_typ_e erg_typ = gemeinsamer_typ;

    switch (op_art)
    {
        case AST_AUSDRUCK_BINÄR_ADDITION:          ir_op = SPF_IR_OP_ADD; break;
        case AST_AUSDRUCK_BINÄR_SUBTRAKTION:       ir_op = SPF_IR_OP_SUB; break;
        case AST_AUSDRUCK_BINÄR_MULTIPLIKATION:    ir_op = SPF_IR_OP_MUL; break;
        case AST_AUSDRUCK_BINÄR_ADD_UMBRUCH:       ir_op = SPF_IR_OP_ADD_UMBRUCH; break;
        case AST_AUSDRUCK_BINÄR_SUB_UMBRUCH:       ir_op = SPF_IR_OP_SUB_UMBRUCH; break;
        case AST_AUSDRUCK_BINÄR_MUL_UMBRUCH:       ir_op = SPF_IR_OP_MUL_UMBRUCH; break;
        case AST_AUSDRUCK_BINÄR_DIVISION:          ir_op = SPF_IR_OP_DIV; break;
        case AST_AUSDRUCK_BINÄR_MODULO:            ir_op = SPF_IR_OP_MOD; break;
        case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS: ir_op = SPF_IR_OP_SCHIEBEN_LINKS; break;
        case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS:ir_op = SPF_IR_OP_SCHIEBEN_RECHTS; break;
        case AST_AUSDRUCK_BINÄR_GLEICH:            ir_op = SPF_IR_OP_GLEICH; erg_typ = SPF_IR_TYP_BOOL; break;
        case AST_AUSDRUCK_BINÄR_UNGLEICH:          ir_op = SPF_IR_OP_UNGLEICH; erg_typ = SPF_IR_TYP_BOOL; break;
        case AST_AUSDRUCK_BINÄR_KLEINER:           ir_op = SPF_IR_OP_KLEINER; erg_typ = SPF_IR_TYP_BOOL; break;
        case AST_AUSDRUCK_BINÄR_KLEINER_GLEICH:    ir_op = SPF_IR_OP_KLEINER_GLEICH; erg_typ = SPF_IR_TYP_BOOL; break;
        case AST_AUSDRUCK_BINÄR_GRÖẞER:            ir_op = SPF_IR_OP_GRÖSSER; erg_typ = SPF_IR_TYP_BOOL; break;
        case AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH:     ir_op = SPF_IR_OP_GRÖSSER_GLEICH; erg_typ = SPF_IR_TYP_BOOL; break;
        default: break;
    }

    if (erg_typ == SPF_IR_TYP_BOOL && lk_ast != NULL && lk_ast->datentyp != NULL &&
        lk_ast->datentyp->art == SPF_DATENTYP_ART_TEXT)
    {
        return senker_text_vergleich(s, ir_op, links, rechts);
    }

    SPF_ir_anweisung_t a = {
        .op = ir_op,
        .typ = erg_typ,
        .op1 = links,
        .op2 = rechts,
    };
    return senker_emit(s, a, true);
}

static g32
senker_binär_senken(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    g32 methode = senker_binär_methode_suchen(s, knoten);
    if (methode != SPF_IR_ROUTINE_UNGÜLTIG)
    {
        return senker_binär_methode_senken(s, knoten, methode);
    }
    if ((ausdruck->binär.op == AST_AUSDRUCK_BINÄR_LUND || ausdruck->binär.op == AST_AUSDRUCK_BINÄR_LODER) &&
        !sem_datentyp_ist_maske(knoten->datentyp))
    {
        return senker_binär_logisch_senken(s, knoten);
    }
    if (ausdruck->binär.marke_vergleichen)
    {
        return senker_binär_marke_vergleichen(s, knoten);
    }
    g32 links = senker_ausdruck_senken(s, ausdruck->binär.links);
    g32 rechts = senker_ausdruck_senken(s, ausdruck->binär.rechts);
    return senker_binär_rechnen(s, knoten, links, rechts);
}

static g32 senker_ausdruck_nach_art_senken(SPF_senker_t* s, SYN_knoten_t* knoten);

static g32
senker_ausdruck_an_stelle_senken(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    senker_standardwirt_zugriff_merken(s, knoten);
    while (knoten != NULL && knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER && knoten->ausdruck != NULL)
    {
        knoten = knoten->ausdruck->klammer.ausdruck;
    }

    if (knoten == NULL || senker_block_abgeschlossen(s))
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }

    // `{}` als Routinenwert ist der leere Wert, kein Verbund auf dem Stapel
    if (knoten->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM && knoten->datentyp != NULL &&
        knoten->datentyp->art == SPF_DATENTYP_ART_ROUTINE)
    {
        SPF_ir_anweisung_t leer = {
            .op = SPF_IR_OP_KONST_GANZ,
            .typ = SPF_IR_TYP_ZEIGER,
            .op1 = SPF_IR_WERT_UNGÜLTIG,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
        };
        return senker_emit(s, leer, true);
    }

    // Closure: die eingefangenen Werte in den Rahmen legen; ihr Wert ist wie bei jedem Verbund die Adresse
    if (knoten->art == AST_KNOTEN_AUSDRUCK_ROUTINE && knoten->ausdruck->routine.closure_typ != NULL)
    {
        return senker_ausdruck_senken(s, knoten->ausdruck->routine.einfang);
    }

    g32 routine_wert = senker_routine_wert_senken(s, knoten);
    if (routine_wert != SPF_IR_WERT_UNGÜLTIG)
    {
        return routine_wert;
    }

    if (knoten->symbol != NULL && knoten->symbol->konst_ausdruck != NULL &&
        (knoten->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER || knoten->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT))
    {
        // Eine Ganzzahl hat an jeder Verwendung deren Typ, nicht den ihres Ausdrucks
        SEM_datentyp_t* quelle = knoten->symbol->datentyp;
        SEM_datentyp_t* ziel = knoten->datentyp;
        if (knoten->symbol->hat_konst_wert && quelle != NULL && quelle->größe <= 8 && ziel != NULL &&
            (ziel->art == SPF_DATENTYP_ART_GANZE_ZAHL || ziel->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL) &&
            (ziel->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) == 0 && ziel->größe <= 8)
        {
            return senker_zahl_konstante(s, knoten);
        }
        // Der Wert einer Konstante ist schon so genau wie ihr Ausdruck (`D32(…)` hat bereits gerundet)
        g32 konst = senker_als_untypisiert(s, senker_ausdruck_senken(s, knoten->symbol->konst_ausdruck));
        if (ziel != NULL && ziel->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL &&
            (ziel->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) == 0)
        {
            return senker_wert_anpassen(s, konst, spf_ir_typ_von_datentyp(ziel));
        }
        return konst;
    }

    return knoten->art == AST_KNOTEN_AUSDRUCK_BINÄR
        ? senker_binär_senken(s, knoten)
        : senker_ausdruck_nach_art_senken(s, knoten);
}

static g32
senker_ausdruck_nach_art_senken(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
        {
            SPF_ir_typ_e t = spf_ir_typ_von_datentyp(knoten->datentyp);
            if (spf_ir_typ_ist_dezimal(t))
            {
                d64 oben = (d64)(n64)knoten->ausdruck->ganzzahl.hoch * 18446744073709551616.0;
                return senker_konst_dezimal(s, t, oben + (d64)(n64)knoten->ausdruck->ganzzahl.wert);
            }
            if (!spf_ir_typ_ist_ganzzahl(t))
            {
                t = SPF_IR_TYP_G32;
            }
            if (spf_ir_typ_ist_128(t))
            {
                // Literale sind vorzeichenlose Beträge: keine Vorzeichenerweiterung
                return senker_konst_128(s, t, knoten->ausdruck->ganzzahl.wert, knoten->ausdruck->ganzzahl.hoch);
            }
            return senker_konst_ganz(s, t, knoten->ausdruck->ganzzahl.normiert);
        }

        case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
        {
            SPF_ir_typ_e t = spf_ir_typ_von_datentyp(knoten->datentyp);
            if (!spf_ir_typ_ist_dezimal(t))
            {
                t = SPF_IR_TYP_D32;
            }
            g32 literal = senker_konst_dezimal(s, t, knoten->ausdruck->dezimalzahl.wert);
            w32 untypisiert = knoten->datentyp == NULL ||
                (knoten->datentyp->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0;
            return untypisiert ? senker_als_untypisiert(s, literal) : literal;
        }

        case AST_KNOTEN_AUSDRUCK_TEXT:
            return senker_konst_text(s, knoten->ausdruck->text.wert);

        case AST_KNOTEN_AUSDRUCK_EINBETTEN:
            return senker_konst_daten(s, knoten->ausdruck->einbetten.inhalt);

        case AST_KNOTEN_AUSDRUCK_CODE:
            return senker_code_senken(s, knoten->ausdruck->code);

        case AST_KNOTEN_AUSDRUCK_UNDEFINIERT:
            return senker_nullwert(s, knoten->datentyp, spf_ir_typ_von_datentyp(knoten->datentyp));

        case AST_KNOTEN_AUSDRUCK_KLAMMER:
            return senker_ausdruck_senken(s, knoten->ausdruck->klammer.ausdruck);

        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            if (knoten->symbol != NULL && knoten->symbol->ist_umgebung)
            {
                return senker_umgebung_laden(s);
            }

            BIS_text_t name = SynAusdr_Text(knoten).wert;

            if (!knoten->ausdruck->bezeichner.ist_eskapiert)
            {
                if (bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_WAHR)))
                {
                    return senker_konst_bool(s, true);
                }
                if (bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_UNWAHR)))
                {
                    return senker_konst_bool(s, false);
                }
                if (bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_NICHTS)))
                {
                    return senker_konst_nichts(s);
                }
            }

            // Konstanten-Generik-Parameter oder assoziierte Konstante (z. B. `N` in `Matrix[T; N | n64]`)
            if (knoten->symbol != NULL && knoten->symbol->hat_konst_wert)
            {
                return senker_zahl_konstante(s, knoten);
            }

            // Variante direkt (Einheitsvariante)?
            if (knoten->datentyp != NULL && knoten->datentyp->art == SPF_DATENTYP_ART_VARIANTE &&
                knoten->symbol != NULL && knoten->symbol->art == SYM_KONSTANTE &&
                senker_lokal_suchen(s, knoten->symbol, bis_text("")) == NULL)
            {
                g32 vidx = sem_datentyp_variante_suchen(knoten->datentyp, name);
                if (vidx >= 0)
                {
                    return senker_variante_einheit_erzeugen(s, knoten->datentyp, vidx);
                }
            }

            g32 adr = senker_lwert_adresse(s, knoten);
            if (adr == SPF_IR_WERT_UNGÜLTIG)
            {
                return senker_konst_ganz(s, SPF_IR_TYP_G32, 0);
            }

            return senker_platz_laden(s, adr, knoten);
        }

        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            g32 op_art = knoten->ausdruck->unär.op;
            SYN_knoten_t* innen = knoten->ausdruck->unär.ausdruck;

            if (op_art == AST_AUSDRUCK_UNÄR_ADRESSE)
            {
                return senker_lwert_adresse(s, innen);
            }
            if (op_art == AST_AUSDRUCK_UNÄR_MINUS && knoten->ausdruck->unär.operator_methode != NULL)
            {
                // `-x` auf einer Schablone: `Negierbar/Negiere(&x)` (sss-59j)
                SEM_symbol_t* op_sym = knoten->ausdruck->unär.operator_methode;
                SPF_senker_symbol_eintrag_t* mod =
                    senker_modul_symbol_suchen(s, op_sym, knoten->ausdruck->unär.operator_methode_name);
                g32 rid = (mod != NULL) ? mod->routine_id : SPF_IR_ROUTINE_UNGÜLTIG;
                if (rid == SPF_IR_ROUTINE_UNGÜLTIG)
                {
                    SPF_ir_routine_t* r = spf_ir_routine_suchen(s->modul, knoten->ausdruck->unär.operator_methode_name);
                    if (r != NULL) rid = r->id;
                }
                if (rid != SPF_IR_ROUTINE_UNGÜLTIG)
                {
                    SPF_ir_routine_t* zr = bis_sf_element(&s->modul->routinen, (n64)rid);
                    SEM_datentyp_t* p0 = (op_sym->datentyp != NULL && bis_feld_anzahl(op_sym->datentyp->routine.parameter) >= 1)
                        ? *(SEM_datentyp_t**)bis_feld_zgr_element(op_sym->datentyp->routine.parameter, 0) : NULL;
                    g32 wert = (p0 != NULL && p0->art == SPF_DATENTYP_ART_ZEIGER && innen->datentyp != NULL &&
                                innen->datentyp->art != SPF_DATENTYP_ART_ZEIGER)
                        ? senker_lwert_adresse(s, innen) : senker_ausdruck_senken(s, innen);
                    if (wert == SPF_IR_WERT_UNGÜLTIG) wert = senker_ausdruck_senken(s, innen);
                    g32 arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
                    bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, wert);
                    g32 sicher_slot = senker_ist_aggregat(knoten->datentyp)
                        ? senker_emit_alloka(s, senker_datentyp_größe(knoten->datentyp))
                        : SPF_IR_WERT_UNGÜLTIG;
                    SPF_ir_anweisung_t call = {
                        .op = SPF_IR_OP_AUFRUF,
                        .typ = spf_ir_routine_rückgabe(zr),
                        .op1 = SPF_IR_WERT_UNGÜLTIG,
                        .op2 = SPF_IR_WERT_UNGÜLTIG,
                        .ganz_wert = rid,
                        .arg_start = arg_start,
                        .arg_anzahl = 1,
                    };
                    g32 res = senker_emit(s, call, spf_ir_routine_rückgabe(zr) != SPF_IR_TYP_EINHEIT);
                    if (sicher_slot != SPF_IR_WERT_UNGÜLTIG && res != SPF_IR_WERT_UNGÜLTIG)
                    {
                        senker_emit_kopieren(s, sicher_slot, res, senker_datentyp_größe(knoten->datentyp));
                        res = sicher_slot;
                    }
                    return res;
                }
            }
            if (op_art == AST_AUSDRUCK_UNÄR_DEREF)
            {
                g32 zgr = senker_ausdruck_senken(s, innen);
                return senker_platz_laden(s, zgr, knoten);
            }

            g32 operand = senker_ausdruck_senken(s, innen);
            SPF_ir_typ_e t = senker_wert_typ(s, operand);

            if (op_art == AST_AUSDRUCK_UNÄR_MINUS)
            {
                SPF_ir_anweisung_t a = {
                    .op = SPF_IR_OP_NEG,
                    .typ = t,
                    .op1 = operand,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                };
                return senker_emit(s, a, true);
            }
            if (op_art == AST_AUSDRUCK_UNÄR_NEGIERUNG && spf_ir_typ_ist_bündel(t))
            {
                return senker_emit_binär(s, SPF_IR_OP_BIT_NICHT, t, operand, SPF_IR_WERT_UNGÜLTIG);
            }
            if (op_art == AST_AUSDRUCK_UNÄR_NEGIERUNG)
            {
                g32 b = senker_wert_anpassen(s, operand, SPF_IR_TYP_BOOL);
                SPF_ir_anweisung_t a = {
                    .op = SPF_IR_OP_NICHT,
                    .typ = SPF_IR_TYP_BOOL,
                    .op1 = b,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                };
                return senker_emit(s, a, true);
            }
            if (op_art == AST_AUSDRUCK_UNÄR_INVERTIERUNG)
            {
                SPF_ir_anweisung_t a = {
                    .op = SPF_IR_OP_BIT_NICHT,
                    .typ = t,
                    .op1 = operand,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                };
                return senker_emit(s, a, true);
            }

            return operand;
        }

        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            SYN_knoten_t* basis = knoten->ausdruck->eigenschaft.basis;
            SYN_knoten_t* eig = knoten->ausdruck->eigenschaft.eigenschaft;
            BIS_text_t feld_name = eig != NULL ? SynAusdr_Text(eig).wert : bis_text("");

            // Assoziierte Konstante auf Typ: `Typ/MAX`
            if (knoten->symbol != NULL && knoten->symbol->hat_konst_wert)
            {
                return senker_zahl_konstante(s, knoten);
            }

            // Variante: Farbe/Rot oder Form/Leer
            if (basis != NULL && basis->symbol != NULL && basis->symbol->art == SYM_DATENTYP &&
                basis->symbol->datentyp != NULL && basis->symbol->datentyp->art == SPF_DATENTYP_ART_VARIANTE)
            {
                g32 vidx = sem_datentyp_variante_suchen(basis->symbol->datentyp, feld_name);
                return senker_variante_einheit_erzeugen(s, basis->symbol->datentyp, vidx);
            }

            // Eingebaute Eigenschaften von Text: /länge (Bytes) und /daten
            if (basis != NULL && basis->datentyp != NULL)
            {
                SEM_datentyp_t* tdt = basis->datentyp;
                w32 über_zeiger = tdt->art == SPF_DATENTYP_ART_ZEIGER && tdt->zeiger.basis != NULL;
                if (über_zeiger)
                {
                    tdt = tdt->zeiger.basis;
                }
                w32 ist_länge = bis_text_ist_gleich(feld_name, bis_text("länge"));
                if (tdt->art == SPF_DATENTYP_ART_TEXT && (ist_länge || bis_text_ist_gleich(feld_name, bis_text("daten"))))
                {
                    // Sowohl der Wert als auch ein `*Text` sind die Adresse des Verbunds
                    g32 text = senker_ausdruck_senken(s, basis);
                    return senker_emit_laden(s, senker_adresse_versetzen(s, text, ist_länge ? 8 : 0),
                        ist_länge ? SPF_IR_TYP_N64 : SPF_IR_TYP_ZEIGER);
                }
            }

            // Eingebaute Eigenschaften fuer feste Felder [N]T: /länge (Konstante) und /daten (Basiszeiger)
            if (basis != NULL && basis->datentyp != NULL)
            {
                SEM_datentyp_t* bdt = basis->datentyp;
                w32 ist_zgr = false;
                if (bdt->art == SPF_DATENTYP_ART_ZEIGER && bdt->zeiger.basis != NULL)
                {
                    bdt = bdt->zeiger.basis;
                    ist_zgr = true;
                }
                if (bdt->art == SPF_DATENTYP_ART_FELD && bdt->feld.anzahl >= 0)
                {
                    if (bis_text_ist_gleich(feld_name, bis_text("länge")))
                    {
                        return senker_konst_ganz(s, SPF_IR_TYP_N64, bdt->feld.anzahl);
                    }
                    if (bis_text_ist_gleich(feld_name, bis_text("daten")))
                    {
                        if (ist_zgr) return senker_ausdruck_senken(s, basis);
                        g32 badr = senker_lwert_adresse(s, basis);
                        return badr != SPF_IR_WERT_UNGÜLTIG ? badr : senker_ausdruck_senken(s, basis);
                    }
                }
            }

            g32 adr = senker_lwert_adresse(s, knoten);
            if (adr == SPF_IR_WERT_UNGÜLTIG)
            {
                return senker_konst_ganz(s, SPF_IR_TYP_G32, 0);
            }
            return senker_c_zeigerfeld_prüfen(s, knoten, senker_platz_laden(s, adr, knoten));
        }

        case AST_KNOTEN_AUSDRUCK_INDEX:
        {
            if (sem_ist_bündelbahn(knoten))
            {
                return senker_bündel_index(s, knoten);
            }
            g32 adr = senker_lwert_adresse(s, knoten);
            if (adr == SPF_IR_WERT_UNGÜLTIG)
            {
                return senker_konst_ganz(s, SPF_IR_TYP_G32, 0);
            }
            return senker_c_zeigerfeld_prüfen(s, knoten, senker_platz_laden(s, adr, knoten));
        }

        case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
        {
            if (knoten->datentyp != NULL && knoten->datentyp->art == SPF_DATENTYP_ART_BÜNDEL)
            {
                return senker_bündel_literal(s, knoten);
            }
            g64 größe = senker_datentyp_größe(knoten->datentyp);
            g32 adr = senker_emit_alloka(s, größe);
            senker_kompositum_in_ziel_senken(s, knoten, adr, knoten->datentyp);
            // `{}` für einen einfachen Typ, etwa in einer generischen Routine: der Wert selbst, nicht sein Platz
            SPF_ir_typ_e einfach = spf_ir_typ_von_datentyp(knoten->datentyp);
            return einfach == SPF_IR_TYP_EINHEIT || senker_ist_aggregat(knoten->datentyp)
                ? adr : senker_emit_laden(s, adr, einfach);
        }

        case AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ:
        {
            return senker_variante_einheit_erzeugen(s, knoten->datentyp, knoten->ausdruck->variante_kurz.aufgelöster_index);
        }

        case AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT:
        {
            SEM_datentyp_t* var_dt = knoten->datentyp;
            g32 vidx = knoten->ausdruck->variante_konstrukt.aufgelöster_index;
            if (var_dt == NULL || var_dt->art != SPF_DATENTYP_ART_VARIANTE ||
                vidx < 0 || vidx >= bis_feld_anzahl(var_dt->variante.einträge))
            {
                return senker_konst_ganz(s, SPF_IR_TYP_G32, 0);
            }
            SEM_datentyp_variante_eintrag_t* eintrag = bis_feld_zgr_element(var_dt->variante.einträge, vidx);
            g32 adr = senker_emit_alloka(s, senker_datentyp_größe(var_dt));
            SPF_ir_typ_e tag_typ = senker_variante_tag_ir_typ(var_dt);
            senker_emit_speichern(s, adr, senker_konst_ganz(s, tag_typ, eintrag->tag), tag_typ);

            SPF_ir_anweisung_t p_off = {
                .op = SPF_IR_OP_ADRESSE_VERSATZ,
                .typ = SPF_IR_TYP_ZEIGER,
                .op1 = adr,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = var_dt->variante.payload_versatz,
            };
            g32 payload_adr = senker_emit(s, p_off, true);
            senker_kompositum_in_ziel_senken(
                s, knoten->ausdruck->variante_konstrukt.kompositum, payload_adr, eintrag->felder_schablone);
            return adr;
        }

        case AST_KNOTEN_AUSDRUCK_WEICHE:
        {
            return senker_weiche_senken(
                s, knoten->ausdruck->weiche.ausdruck, knoten->ausdruck->weiche.muster, knoten->datentyp, true);
        }

        case AST_KNOTEN_AUSDRUCK_VARIADISCH:
        {
            return senker_variadisch_senken(s, knoten);
        }

        case AST_KNOTEN_AUSDRUCK_ODER_ERGO:
        {
            SYN_knoten_t* innen = knoten->ausdruck->oder_ergo.ausdruck;
            w32 ist_option = knoten->ausdruck->oder_ergo.ist_option;
            w32 ist_einzelwert = knoten->ausdruck->oder_ergo.ist_einzelwert;
            SEM_datentyp_t* err_dt = knoten->ausdruck->oder_ergo.fehler_dt;
            SEM_symbol_t* wandle_sym = knoten->ausdruck->oder_ergo.wandle_sym;
            BIS_text_t wandle_name = knoten->ausdruck->oder_ergo.wandle_name;

            g32 umg_k = (s->aktuelle_routine_dt != NULL)
                ? bis_feld_anzahl(s->aktuelle_routine_dt->routine.rückgaben)
                : 1;
            SEM_datentyp_t* umg_err_dt = (s->aktuelle_routine_dt != NULL && umg_k >= 1)
                ? *(SEM_datentyp_t**)bis_feld_zgr_element(s->aktuelle_routine_dt->routine.rückgaben, umg_k - 1)
                : err_dt;

            if (ist_option && err_dt != NULL && err_dt->art == SPF_DATENTYP_ART_VARIANTE)
            {
                g32 opt_val = senker_ausdruck_senken(s, innen);
                SPF_ir_typ_e tag_typ = senker_variante_tag_ir_typ(err_dt);
                g32 tag_val = err_dt->variante.hat_payload
                    ? senker_variante_tag_laden(s, opt_val, err_dt)
                    : senker_wert_anpassen(s, opt_val, tag_typ);
                SPF_ir_anweisung_t cmp = {
                    .op = SPF_IR_OP_GLEICH,
                    .typ = SPF_IR_TYP_BOOL,
                    .op1 = tag_val,
                    .op2 = senker_konst_ganz(s, tag_typ, 0),
                };
                g32 ist_nichts = senker_emit(s, cmp, true);

                SPF_ir_block_t* b_nichts = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("oder_ergo_nichts"));
                SPF_ir_block_t* b_ok     = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("oder_ergo_ok"));
                senker_emit_verzweigung(s, ist_nichts, b_nichts->id, b_ok->id);

                s->aktueller_block = b_nichts->id;
                senker_final_ausführen_bis(s, 0);
                g32 nichts_val = senker_variante_einheit_erzeugen(s, umg_err_dt, 0);
                if (umg_k <= 1)
                {
                    senker_emit_rückgabe(s, nichts_val);
                }
                else
                {
                    g32* ret_vals = (g32*)s->speicher->Anfordern(s->speicher, (g64)umg_k * (g64)sizeof(g32));
                    for (g32 r = 0; r < umg_k - 1; ++r)
                    {
                        ret_vals[r] = senker_rückgabe_standardwert(s, s->aktuelle_routine_dt, r);
                    }
                    ret_vals[umg_k - 1] = nichts_val;
                    senker_emit_mehrfach_rückgabe(s, ret_vals, umg_k);
                }

                s->aktueller_block = b_ok->id;
                SEM_datentyp_t* etwas_dt = knoten->datentyp;
                if (err_dt->variante.ist_nische)
                {
                    return senker_wert_laden(s, opt_val, etwas_dt);
                }
                g32 p_adr = senker_adresse_versetzen(s, opt_val, err_dt->variante.payload_versatz);
                if (senker_ist_aggregat(etwas_dt))
                {
                    g32 kopie = senker_emit_alloka(s, senker_datentyp_größe(etwas_dt));
                    senker_emit_kopieren(s, kopie, p_adr, senker_datentyp_größe(etwas_dt));
                    return kopie;
                }
                return senker_wert_laden(s, p_adr, etwas_dt);
            }

            if (ist_einzelwert)
            {
                if (err_dt == NULL || err_dt->art != SPF_DATENTYP_ART_VARIANTE)
                {
                    (void)senker_ausdruck_senken(s, innen);
                    return senker_konst_nichts(s);
                }
                g32 err_sicher_slot = senker_ist_aggregat(err_dt)
                    ? senker_emit_alloka(s, senker_datentyp_größe(err_dt))
                    : SPF_IR_WERT_UNGÜLTIG;
                g32 err_val = senker_ausdruck_senken(s, innen);

                SPF_ir_typ_e tag_typ = senker_variante_tag_ir_typ(err_dt);
                g32 tag_val = err_dt->variante.hat_payload
                    ? senker_variante_tag_laden(s, err_val, err_dt)
                    : senker_wert_anpassen(s, err_val, tag_typ);
                SPF_ir_anweisung_t cmp = {
                    .op = SPF_IR_OP_UNGLEICH,
                    .typ = SPF_IR_TYP_BOOL,
                    .op1 = tag_val,
                    .op2 = senker_konst_ganz(s, tag_typ, 0),
                };
                g32 ist_fehler = senker_emit(s, cmp, true);

                SPF_ir_block_t* b_fehler = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("oder_ergo_fehler"));
                SPF_ir_block_t* b_ok     = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("oder_ergo_ok"));
                senker_emit_verzweigung(s, ist_fehler, b_fehler->id, b_ok->id);

                s->aktueller_block = b_fehler->id;
                if (err_sicher_slot != SPF_IR_WERT_UNGÜLTIG)
                {
                    senker_emit_kopieren(s, err_sicher_slot, err_val, senker_datentyp_größe(err_dt));
                    err_val = err_sicher_slot;
                }
                err_val = senker_oder_ergo_wandeln(s, err_val, umg_err_dt, wandle_sym, wandle_name);
                err_val = senker_vor_final_sichern(s, err_val, umg_err_dt);
                senker_final_ausführen_bis(s, 0);
                if (umg_k <= 1)
                {
                    senker_emit_rückgabe(s, err_val);
                }
                else
                {
                    g32* ret_vals = (g32*)s->speicher->Anfordern(s->speicher, (g64)umg_k * (g64)sizeof(g32));
                    for (g32 r = 0; r < umg_k - 1; ++r)
                    {
                        ret_vals[r] = senker_rückgabe_standardwert(s, s->aktuelle_routine_dt, r);
                    }
                    ret_vals[umg_k - 1] = err_val;
                    senker_emit_mehrfach_rückgabe(s, ret_vals, umg_k);
                }

                s->aktueller_block = b_ok->id;
                return senker_konst_nichts(s);
            }

            SEM_datentyp_t* callee_dt = NULL;
            if (innen != NULL && innen->art == AST_KNOTEN_AUSDRUCK_AUFRUF &&
                innen->ausdruck->aufruf.basis != NULL)
            {
                callee_dt = innen->ausdruck->aufruf.basis->datentyp;
            }
            if (callee_dt == NULL || callee_dt->art != SPF_DATENTYP_ART_ROUTINE ||
                bis_feld_anzahl(callee_dt->routine.rückgaben) < 1)
            {
                (void)senker_ausdruck_senken(s, innen);
                return senker_konst_ganz(s, SPF_IR_TYP_G32, 0);
            }

            g32 k = bis_feld_anzahl(callee_dt->routine.rückgaben);
            SEM_datentyp_t* wert_dt = (k >= 2) ? *(SEM_datentyp_t**)bis_feld_zgr_element(callee_dt->routine.rückgaben, 0) : NULL;
            err_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(callee_dt->routine.rückgaben, k - 1);

            g32 err_sicher_slot = senker_ist_aggregat(err_dt)
                ? senker_emit_alloka(s, senker_datentyp_größe(err_dt))
                : SPF_IR_WERT_UNGÜLTIG;

            (void)senker_ausdruck_senken(s, innen);

            g32 wert_val = (k >= 2) ? senker_emit_ergebnis(s, 0, spf_ir_typ_von_datentyp(wert_dt)) : senker_konst_nichts(s);
            g32 err_val  = senker_emit_ergebnis(s, k - 1, spf_ir_typ_von_datentyp(err_dt));

            // Fehler pruefen: Variante Tag != 0 bedeutet Fehler
            SPF_ir_typ_e tag_typ = senker_variante_tag_ir_typ(err_dt);
            g32 tag_val = err_dt->variante.hat_payload
                ? senker_variante_tag_laden(s, err_val, err_dt)
                : senker_wert_anpassen(s, err_val, tag_typ);
            g32 null_tag = senker_konst_ganz(s, tag_typ, 0);
            SPF_ir_anweisung_t cmp = {
                .op = SPF_IR_OP_UNGLEICH,
                .typ = SPF_IR_TYP_BOOL,
                .op1 = tag_val,
                .op2 = null_tag,
            };
            g32 ist_fehler = senker_emit(s, cmp, true);

            SPF_ir_block_t* b_fehler = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("oder_ergo_fehler"));
            SPF_ir_block_t* b_ok     = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("oder_ergo_ok"));
            senker_emit_verzweigung(s, ist_fehler, b_fehler->id, b_ok->id);

            s->aktueller_block = b_fehler->id;
            if (err_sicher_slot != SPF_IR_WERT_UNGÜLTIG)
            {
                senker_emit_kopieren(s, err_sicher_slot, err_val, senker_datentyp_größe(err_dt));
                err_val = err_sicher_slot;
            }
            err_val = senker_oder_ergo_wandeln(s, err_val, umg_err_dt, wandle_sym, wandle_name);
            err_val = senker_vor_final_sichern(s, err_val, umg_err_dt);
            senker_final_ausführen_bis(s, 0);
            if (umg_k <= 1)
            {
                senker_emit_rückgabe(s, err_val);
            }
            else
            {
                g32* ret_vals = (g32*)s->speicher->Anfordern(s->speicher, (g64)umg_k * (g64)sizeof(g32));
                for (g32 r = 0; r < umg_k - 1; ++r)
                {
                    ret_vals[r] = senker_rückgabe_standardwert(s, s->aktuelle_routine_dt, r);
                }
                ret_vals[umg_k - 1] = err_val;
                senker_emit_mehrfach_rückgabe(s, ret_vals, umg_k);
            }

            s->aktueller_block = b_ok->id;
            return wert_val;
        }

        case AST_KNOTEN_AUSDRUCK_AUFRUF:
        {
            if (knoten->ausdruck->aufruf.rechenschritt != NULL)
            {
                return senker_binär_senken(s, knoten->ausdruck->aufruf.rechenschritt);
            }
            if (knoten->ausdruck->aufruf.ist_info)
            {
                return senker_selbst_info(s, knoten);
            }
            if (knoten->ausdruck->aufruf.ist_dahinter)
            {
                return senker_selbst_dahinter(s, knoten);
            }
            if (knoten->ausdruck->aufruf.dahinter_als != 0)
            {
                return senker_selbst_dahinter_als(s, knoten);
            }
            if (knoten->ausdruck->aufruf.ist_umdeuten)
            {
                // Zur Laufzeit dieselbe Adresse
                return senker_ausdruck_senken(
                    s, bis_feld_zgr_element(knoten->ausdruck->aufruf.argumente, 0));
            }
            if (knoten->ausdruck->aufruf.typ_abfrage != 0)
            {
                SEM_datentyp_t* t = knoten->ausdruck->aufruf.info_datentyp;
                g64 wert = 0;
                if (knoten->ausdruck->aufruf.typ_abfrage == 1)
                {
                    wert = (t != NULL) ? senker_datentyp_größe(t) : 0;
                }
                else
                {
                    wert = (t != NULL && t->ausrichtung > 0) ? t->ausrichtung : 1;
                }
                return senker_konst_ganz(s, SPF_IR_TYP_N64, wert);
            }

            SYN_knoten_t* basis = knoten->ausdruck->aufruf.basis;

            if (knoten->ausdruck->aufruf.ist_abonniere)
            {
                return senker_werkbank_abonniere(s, knoten);
            }

            // Varianten-Konstruktor: Form/Kreis(5,0), /Kreis(5,0), Form/Punkt(1,0; 2,0)
            if (knoten->ausdruck->aufruf.aufgelöste_routine == NULL &&
                !knoten->ausdruck->aufruf.ist_methoden_aufruf &&
                !knoten->ausdruck->aufruf.ist_dyn_aufruf &&
                knoten->datentyp != NULL && knoten->datentyp->art == SPF_DATENTYP_ART_VARIANTE &&
                basis != NULL &&
                (basis->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ ||
                 (basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT &&
                  basis->ausdruck->eigenschaft.basis != NULL &&
                  basis->ausdruck->eigenschaft.basis->datentyp == knoten->datentyp)))
            {
                SEM_datentyp_t* var_dt = knoten->datentyp;
                g32 vidx = -1;
                if (basis->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ)
                {
                    vidx = basis->ausdruck->variante_kurz.aufgelöster_index;
                }
                else
                {
                    BIS_text_t vname = SynAusdr_Text(basis->ausdruck->eigenschaft.eigenschaft).wert;
                    vidx = sem_datentyp_variante_suchen(var_dt, vname);
                }

                if (vidx < 0 || vidx >= bis_feld_anzahl(var_dt->variante.einträge))
                {
                    return senker_konst_ganz(s, SPF_IR_TYP_G32, 0);
                }

                SEM_datentyp_variante_eintrag_t* eintrag = bis_feld_zgr_element(var_dt->variante.einträge, vidx);

                // Ohne Nutzdaten (z. B. Option[Einheit]) ist der Wert der Tag selbst, keine Adresse.
                // Die Argumente werden dennoch ausgewertet (Seiteneffekte).
                if (!var_dt->variante.hat_payload)
                {
                    BIS_feld_t leere_argumente = knoten->ausdruck->aufruf.argumente;
                    for (g32 k = 0; k < bis_feld_anzahl(leere_argumente); ++k)
                    {
                        (void)senker_ausdruck_senken(s, bis_feld_zgr_element(leere_argumente, k));
                    }
                    return senker_variante_einheit_erzeugen(s, var_dt, vidx);
                }

                g32 adr = senker_emit_alloka(s, senker_datentyp_größe(var_dt));
                SPF_ir_typ_e tag_typ = senker_variante_tag_ir_typ(var_dt);
                if (!senker_variante_ist_nische(var_dt))
                {
                    senker_emit_speichern(s, adr, senker_konst_ganz(s, tag_typ, eintrag->tag), tag_typ);
                }

                SPF_ir_anweisung_t p_off = {
                    .op = SPF_IR_OP_ADRESSE_VERSATZ,
                    .typ = SPF_IR_TYP_ZEIGER,
                    .op1 = adr,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .ganz_wert = var_dt->variante.payload_versatz,
                };
                g32 payload_adr = senker_emit(s, p_off, true);

                BIS_feld_t argumente = knoten->ausdruck->aufruf.argumente;
                if (eintrag->art == SYN_VARIANTE_EINTRAG_EINZEL)
                {
                    SYN_knoten_t* arg = bis_feld_zgr_element(argumente, 0);
                    g32 w = senker_ausdruck_mit_zieltyp_senken(s, arg, eintrag->einzel_typ);
                    senker_wert_in_slot_schreiben(s, payload_adr, w, eintrag->einzel_typ);
                }
                else if (eintrag->art == SYN_VARIANTE_EINTRAG_TUPEL)
                {
                    g32 t_anz = bis_feld_anzahl(eintrag->tupel_typen);
                    for (g32 k = 0; k < t_anz; ++k)
                    {
                        SEM_datentyp_t* t_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(eintrag->tupel_typen, k);
                        g64 versatz = *(g64*)bis_feld_zgr_element(eintrag->tupel_versätze, k);
                        SYN_knoten_t* arg = bis_feld_zgr_element(argumente, k);
                        g32 w = senker_ausdruck_mit_zieltyp_senken(s, arg, t_dt);
                        SPF_ir_anweisung_t e_off = {
                            .op = SPF_IR_OP_ADRESSE_VERSATZ,
                            .typ = SPF_IR_TYP_ZEIGER,
                            .op1 = payload_adr,
                            .op2 = SPF_IR_WERT_UNGÜLTIG,
                            .ganz_wert = versatz,
                        };
                        g32 elem_adr = senker_emit(s, e_off, true);
                        senker_wert_in_slot_schreiben(s, elem_adr, w, t_dt);
                    }
                }
                return adr;
            }
            // 1. Dynamischer Dispatch auf `*dyn Vertrag`: `d/Methode(...)`
            if (knoten->ausdruck->aufruf.ist_dyn_aufruf)
            {
                SYN_knoten_t* empf = knoten->ausdruck->aufruf.empfänger;
                g32 fp_adr = senker_ausdruck_senken(s, empf);
                g32 daten_zgr = senker_emit_laden(s, fp_adr, SPF_IR_TYP_ZEIGER);
                SPF_ir_anweisung_t off8 = {
                    .op = SPF_IR_OP_ADRESSE_VERSATZ,
                    .typ = SPF_IR_TYP_ZEIGER,
                    .op1 = fp_adr,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .ganz_wert = 8,
                };
                g32 vt_slot = senker_emit(s, off8, true);
                g32 vt_adr = senker_emit_laden(s, vt_slot, SPF_IR_TYP_ZEIGER);
                vt_adr = senker_ober_tabelle(s, vt_adr, sem_dyn_ober_platz(
                    empf->datentyp->zeiger.basis->dyn.vertrag, knoten->ausdruck->aufruf.dyn_vertrag_typ));
                SPF_ir_anweisung_t m_off = {
                    .op = SPF_IR_OP_ADRESSE_VERSATZ,
                    .typ = SPF_IR_TYP_ZEIGER,
                    .op1 = vt_adr,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .ganz_wert = (g64)knoten->ausdruck->aufruf.dyn_vtable_index * 8,
                };
                g32 fn_slot = senker_emit(s, m_off, true);
                g32 fn_id = senker_emit_laden(s, fn_slot, SPF_IR_TYP_G64);

                BIS_feld_t argumente = knoten->ausdruck->aufruf.argumente;
                g32 arg_anz = bis_feld_anzahl(argumente);
                g32 ges_args = 1 + arg_anz;
                g32* arg_ids = (g32*)s->speicher->Anfordern(s->speicher, (g64)ges_args * (g64)sizeof(g32));
                arg_ids[0] = daten_zgr;

                SEM_datentyp_t* mdt = basis != NULL ? basis->datentyp : NULL;
                for (g32 i = 0; i < arg_anz; ++i)
                {
                    SYN_knoten_t* arg = bis_feld_zgr_element(argumente, i);
                    SEM_datentyp_t* pdt = (mdt != NULL && i + 1 < bis_feld_anzahl(mdt->routine.parameter))
                        ? *(SEM_datentyp_t**)bis_feld_zgr_element(mdt->routine.parameter, i + 1) : NULL;
                    g32 w = senker_ausdruck_mit_zieltyp_senken(s, arg, pdt);
                    if (pdt != NULL)
                    {
                        w = senker_wert_anpassen(s, w, spf_ir_typ_von_datentyp(pdt));
                    }
                    arg_ids[1 + i] = w;
                }

                g32 arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
                for (g32 i = 0; i < ges_args; ++i)
                {
                    bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, arg_ids[i]);
                }

                g32 dyn_sicher_slot = senker_ist_aggregat(knoten->datentyp)
                    ? senker_emit_alloka(s, senker_datentyp_größe(knoten->datentyp))
                    : SPF_IR_WERT_UNGÜLTIG;
                SPF_ir_typ_e ret_t = spf_ir_typ_von_datentyp(knoten->datentyp);
                SPF_ir_anweisung_t call = {
                    .op = SPF_IR_OP_AUFRUF_INDIREKT,
                    .typ = ret_t,
                    .op1 = fn_id,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .ganz_hoch = senker_rückgabe_bytes(mdt, knoten->datentyp),
                    .breite_ergebnisse = senker_breite_ergebnisse(mdt),
                    .arg_start = arg_start,
                    .arg_anzahl = ges_args,
                };
                g32 dyn_res = senker_emit(s, call, ret_t != SPF_IR_TYP_EINHEIT);
                if (dyn_sicher_slot != SPF_IR_WERT_UNGÜLTIG && dyn_res != SPF_IR_WERT_UNGÜLTIG)
                {
                    senker_emit_kopieren(s, dyn_sicher_slot, dyn_res, senker_datentyp_größe(knoten->datentyp));
                    return dyn_sicher_slot;
                }
                return dyn_res;
            }

            // 1a. Aufruf über einen Routinenwert (Variable, Parameter, Feld, Rückgabe)
            if (senker_ist_aufruf_über_wert(knoten))
            {
                return senker_wert_aufruf_senken(s, knoten);
            }

            // 1b. Explizite skalare Typumwandlung: `n8(x)`, `g64(x)`, `n64(x)`, `d64(x)`, `bool(x)`
            if (!knoten->ausdruck->aufruf.ist_dyn_aufruf &&
                !knoten->ausdruck->aufruf.ist_methoden_aufruf &&
                knoten->ausdruck->aufruf.aufgelöste_routine == NULL &&
                basis != NULL && basis->symbol != NULL && basis->symbol->art == SYM_DATENTYP &&
                bis_feld_anzahl(knoten->ausdruck->aufruf.argumente) == 1 &&
                Datentyp_Gültig(knoten->datentyp) &&
                (sem_datentyp_ist_arithmetisch(knoten->datentyp) || knoten->datentyp->art == SPF_DATENTYP_ART_BOOL))
            {
                SYN_knoten_t* arg = bis_feld_zgr_element(knoten->ausdruck->aufruf.argumente, 0);
                g32 w = senker_ausdruck_senken(s, arg);
                SPF_ir_typ_e ziel_typ = spf_ir_typ_von_datentyp(knoten->datentyp);
                if (ziel_typ == SPF_IR_TYP_D32 && senker_wert_typ(s, w) == SPF_IR_TYP_D32)
                {
                    // `D32(0,1)` rundet: danach ist auch ein Literal kein untypisiertes mehr
                    SPF_ir_anweisung_t rundung = {
                        .op = SPF_IR_OP_WANDELN,
                        .typ = SPF_IR_TYP_D32,
                        .op1 = w,
                        .op2 = SPF_IR_WERT_UNGÜLTIG,
                        .ganz_wert = (g64)SPF_IR_TYP_D32,
                    };
                    return senker_emit(s, rundung, true);
                }
                return senker_wert_anpassen(s, w, ziel_typ);
            }

            SYN_eingebaut_e bündel_methode = sem_bündel_methode(knoten);
            if (bündel_methode != SYN_EINGEBAUT_KEINE)
            {
                return senker_bündel_aufruf_senken(s, knoten, bündel_methode);
            }

            SEM_symbol_t* ziel_sym = knoten->ausdruck->aufruf.aufgelöste_routine != NULL
                ? knoten->ausdruck->aufruf.aufgelöste_routine
                : (basis != NULL ? basis->symbol : NULL);
            BIS_text_t ziel_name = knoten->ausdruck->aufruf.monomorph_name;

            if (ziel_name.größe == 0)
            {
                if (basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
                {
                    ziel_name = SynAusdr_Text(basis).wert;
                }
                else if (basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT &&
                         basis->ausdruck->eigenschaft.eigenschaft != NULL)
                {
                    ziel_name = SynAusdr_Text(basis->ausdruck->eigenschaft.eigenschaft).wert;
                }
            }

            SPF_senker_symbol_eintrag_t* mod = senker_modul_symbol_suchen(s, ziel_sym, ziel_name);
            g32 routine_id = (mod != NULL) ? mod->routine_id : SPF_IR_ROUTINE_UNGÜLTIG;
            if (routine_id == SPF_IR_ROUTINE_UNGÜLTIG)
            {
                SPF_ir_routine_t* r = spf_ir_routine_suchen(s->modul, ziel_name);
                if (r != NULL)
                {
                    routine_id = r->id;
                }
            }

            if (routine_id == SPF_IR_ROUTINE_UNGÜLTIG)
            {
                return SPF_IR_WERT_UNGÜLTIG;
            }

            senker_hlsl_aufruf_merken(s, knoten, routine_id);
            SPF_ir_routine_t* ziel_r = bis_sf_element(&s->modul->routinen, (n64)routine_id);
            SEM_datentyp_t* ziel_dt = (mod != NULL) ? mod->datentyp : (ziel_sym != NULL ? ziel_sym->datentyp : NULL);
            if (ziel_dt != NULL && ziel_dt->art == SPF_DATENTYP_ART_ROUTINE && ziel_dt->ist_c_variadisch &&
                ziel_r->fremd_symbol.größe > 0)
            {
                return senker_c_variadischer_aufruf_senken(s, knoten, ziel_r, ziel_dt);
            }
            BIS_feld_t argumente = knoten->ausdruck->aufruf.argumente;
            g32 arg_anzahl = bis_feld_anzahl(argumente);
            g32 hat_empf = knoten->ausdruck->aufruf.ist_methoden_aufruf ? 1 : 0;
            g32 ges_args = hat_empf + arg_anzahl;

            // Argumente zuerst auswerten (wichtig bei verschachtelten Aufrufen!)
            g32* arg_ids = NULL;
            if (ges_args > 0)
            {
                arg_ids = (g32*)s->speicher->Anfordern(s->speicher, (g64)ges_args * (g64)sizeof(g32));
                if (hat_empf)
                {
                    SYN_knoten_t* empf = knoten->ausdruck->aufruf.empfänger;
                    g32 ew = SPF_IR_WERT_UNGÜLTIG;
                    if (knoten->ausdruck->aufruf.auto_ref)
                    {
                        ew = senker_lwert_adresse(s, empf);
                        if (ew == SPF_IR_WERT_UNGÜLTIG)
                        {
                            // Nicht-L-Wert (z. B. Temporaerwert): in temporaeren Stack-Slot legen!
                            g32 tmp_val = senker_ausdruck_mit_zieltyp_senken(s, empf, empf->datentyp);
                            if (senker_ist_aggregat(empf->datentyp))
                            {
                                ew = tmp_val;
                            }
                            else
                            {
                                g32 tmp_slot = senker_emit_alloka(s, senker_datentyp_größe(empf->datentyp));
                                senker_wert_in_slot_schreiben(s, tmp_slot, tmp_val, empf->datentyp);
                                ew = tmp_slot;
                            }
                        }
                    }
                    else if (knoten->ausdruck->aufruf.auto_deref)
                    {
                        g32 zgr = senker_ausdruck_senken(s, empf);
                        SEM_datentyp_t* bdt = (empf->datentyp != NULL && empf->datentyp->art == SPF_DATENTYP_ART_ZEIGER)
                            ? empf->datentyp->zeiger.basis : NULL;
                        ew = senker_ist_aggregat(bdt)
                            ? zgr
                            : senker_emit_laden(s, zgr, spf_ir_typ_von_datentyp(bdt));
                    }
                    else
                    {
                        ew = senker_ausdruck_mit_zieltyp_senken(s, empf, empf->datentyp);
                    }
                    if (spf_ir_routine_parameter_anzahl(ziel_r) > 0)
                    {
                        ew = senker_wert_anpassen(s, ew, spf_ir_routine_parameter(ziel_r, 0));
                    }
                    arg_ids[0] = ew;
                }

                for (g32 i = 0; i < arg_anzahl; ++i)
                {
                    SYN_knoten_t* arg = bis_feld_zgr_element(argumente, i);
                    SEM_datentyp_t* pdt = (ziel_dt != NULL && hat_empf + i < bis_feld_anzahl(ziel_dt->routine.parameter))
                        ? *(SEM_datentyp_t**)bis_feld_zgr_element(ziel_dt->routine.parameter, hat_empf + i) : NULL;
                    g32 w = SPF_IR_WERT_UNGÜLTIG;
                    if (ziel_r->fremd_symbol.größe > 0 && senker_ist_rückruf_typ(pdt))
                    {
                        w = senker_rückruf_argument_senken(s, arg, pdt); // C bekommt den Einstieg, nicht die SSS-Routine
                    }
                    if (w == SPF_IR_WERT_UNGÜLTIG)
                    {
                        w = senker_ausdruck_mit_zieltyp_senken(s, arg, pdt);
                    }
                    if ((n64)(hat_empf + i) < spf_ir_routine_parameter_anzahl(ziel_r))
                    {
                        SPF_ir_typ_e erw = spf_ir_routine_parameter(ziel_r, (n64)(hat_empf + i));
                        w = senker_wert_anpassen(s, w, erw);
                    }
                    arg_ids[hat_empf + i] = w;
                }
            }

            g32 arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
            for (g32 i = 0; i < ges_args; ++i)
            {
                bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, arg_ids[i]);
            }

            g32 aufruf_sicher_slot = senker_ist_aggregat(knoten->datentyp)
                ? senker_emit_alloka(s, senker_datentyp_größe(knoten->datentyp))
                : SPF_IR_WERT_UNGÜLTIG;
            SPF_ir_anweisung_t a = {
                .op = SPF_IR_OP_AUFRUF,
                .typ = spf_ir_routine_rückgabe(ziel_r),
                .op1 = SPF_IR_WERT_UNGÜLTIG,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = routine_id,
                .arg_start = arg_start,
                .arg_anzahl = ges_args,
            };
            g32 aufruf_res = senker_emit(s, a, spf_ir_routine_rückgabe(ziel_r) != SPF_IR_TYP_EINHEIT);
            if (aufruf_sicher_slot != SPF_IR_WERT_UNGÜLTIG && aufruf_res != SPF_IR_WERT_UNGÜLTIG)
            {
                senker_emit_kopieren(s, aufruf_sicher_slot, aufruf_res, senker_datentyp_größe(knoten->datentyp));
                return aufruf_sicher_slot;
            }
            return aufruf_res;
        }

        case AST_KNOTEN_AUSDRUCK_AUSFÜHREN:
        {
            if (knoten->ist_konstante_bekannt)
            {
                if (knoten->datentyp != NULL && knoten->datentyp->art == SPF_DATENTYP_ART_EINHEIT)
                {
                    return SPF_IR_WERT_UNGÜLTIG; // ist beim Erstellen gelaufen und liefert nichts
                }
                return senker_konstanten_aufbauen(s, knoten);
            }
            // Falls Comptime (#!) den Ausdruck bereits zu einer Konstante gefaltet hat:
            if (knoten->wert != NULL)
            {
                switch (knoten->wert->art)
                {
                    case BIS_WERT_ART_GANZZAHL:
                    {
                        SPF_ir_typ_e t = spf_ir_typ_von_datentyp(knoten->datentyp);
                        if (!spf_ir_typ_ist_ganzzahl(t)) t = SPF_IR_TYP_G32;
                        if (spf_ir_typ_ist_128(t))
                        {
                            return senker_konst_128(s, t, knoten->wert->wert_128.unten, knoten->wert->wert_128.oben);
                        }
                        return senker_konst_ganz(s, t, knoten->wert->wert_g64);
                    }
                    case BIS_WERT_ART_DEZIMALZAHL:
                    {
                        SPF_ir_typ_e t = spf_ir_typ_von_datentyp(knoten->datentyp);
                        if (!spf_ir_typ_ist_dezimal(t)) t = SPF_IR_TYP_D64;
                        // Vorab berechnet: der Wert ist schon so genau wie sein Ausdruck
                        return senker_als_untypisiert(s, senker_konst_dezimal(s, t, knoten->wert->wert_d64));
                    }
                    case BIS_WERT_ART_WAHRHEITSWERT:
                        return senker_konst_bool(s, knoten->wert->wert_w32);
                    case BIS_WERT_ART_TEXT:
                        return senker_konst_text(s, knoten->wert->wert_txt);
                    default:
                        break;
                }
            }
            if (s->ausführen != NULL)
            {
                w32 in_init = s->aktuelle_routine->id == s->modul->init_routine_id;
                SPF_senker_offen_t offen = {
                    .knoten = knoten,
                    .routine_id = s->aktuelle_routine->id,
                    .abschnitt = in_init ? (g32)bis_sf_anzahl(&s->abschnitte) - 1 : -1,
                };
                bis_sf_hinzufügen(s->speicher, &s->offene, offen);
            }
            return senker_ausdruck_senken(s, knoten->ausdruck->ausführen.ausdruck);
        }

        default:
            return SPF_IR_WERT_UNGÜLTIG;
    }
}

static void
senker_lokale_variable_senken(SPF_senker_t* s, SYN_knoten_t* dekl_knoten)
{
    if (dekl_knoten == NULL || dekl_knoten->deklaration == NULL)
    {
        return;
    }

    BIS_feld_t namen = dekl_knoten->deklaration->namen;
    SYN_knoten_t* init = dekl_knoten->deklaration->initialisierung;
    g32 anz = bis_feld_anzahl(namen);

    for (g32 i = 0; i < anz; ++i)
    {
        SYN_knoten_t* name_knoten = bis_feld_zgr_element(namen, i);
        BIS_text_t name = SynAusdr_Text(name_knoten).wert;
        SEM_symbol_t* sym = name_knoten->symbol != NULL ? name_knoten->symbol : dekl_knoten->symbol;
        SEM_datentyp_t* dt = (sym != NULL && sym->datentyp != NULL) ? sym->datentyp : dekl_knoten->datentyp;
        if (dt == NULL && init != NULL)
        {
            dt = init->datentyp;
        }

        senker_code_vermerken(s, dt, name_knoten->spanne);
        g64 größe = senker_datentyp_größe(dt);
        g32 slot = senker_emit_alloka(s, größe);

        SPF_senker_symbol_eintrag_t eintrag = {
            .symbol = sym,
            .name = name,
            .wert_id = slot,
            .global_id = -1,
            .routine_id = SPF_IR_ROUTINE_UNGÜLTIG,
            .datentyp = dt,
        };
        senker_lokal_eintragen(s, eintrag, false);

        if (init == NULL || !syn_ausdruck_gültig(init))
        {
            senker_standardwerte(s, slot, dt);
        }
        else if (init->art != AST_KNOTEN_AUSDRUCK_UNDEFINIERT)
        {
            if (init->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM && senker_ist_aggregat(dt))
            {
                senker_kompositum_in_ziel_senken(s, init, slot, dt);
            }
            else if (senker_ist_aggregat(dt))
            {
                g32 quell_adr = senker_ausdruck_mit_zieltyp_senken(s, init, dt);
                senker_emit_kopieren(s, slot, quell_adr, größe);
            }
            else
            {
                senker_wert_in_slot_schreiben(s, slot, senker_ausdruck_senken(s, init), dt);
            }
        }
    }
}

// Die mit `#prägen` festgelegten Parameter: Variablen, die nur hier geschrieben werden
static void
senker_eingeprägte_senken(SPF_senker_t* s, SYN_knoten_t* routine)
{
    BIS_feld_t eingeprägt = routine->ausdruck->routine.eingeprägt;
    for (g32 i = 0; i < bis_feld_anzahl(eingeprägt); ++i)
    {
        senker_lokale_variable_senken(s, bis_feld_zgr_element(eingeprägt, i));
    }
}

// Direkt nach einem Aufruf mit `oder_ergo` und mehreren Rückgaben: Ist der letzte Wert ein Fehler, kehrt
// die Routine mit ihm zurück; danach geht es im Erfolgsblock weiter. `err_sicher_slot` ist vor dem
// Aufruf angelegt, wenn der Fehler ein Verbund ist.
static void
senker_oder_ergo_fehler_prüfen(
    SPF_senker_t* s, SYN_knoten_t* oder_ergo, SEM_datentyp_t* callee_dt, SEM_datentyp_t* err_dt,
    g32 err_sicher_slot)
{
    g32 k = bis_feld_anzahl(callee_dt->routine.rückgaben);
    if (err_dt == NULL)
    {
        err_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(callee_dt->routine.rückgaben, k - 1);
    }
    g32 err_val = senker_emit_ergebnis(s, k - 1, spf_ir_typ_von_datentyp(err_dt));

    SPF_ir_typ_e tag_typ = senker_variante_tag_ir_typ(err_dt);
    g32 tag_val = err_dt->variante.hat_payload
        ? senker_variante_tag_laden(s, err_val, err_dt)
        : senker_wert_anpassen(s, err_val, tag_typ);
    SPF_ir_anweisung_t cmp = {
        .op = SPF_IR_OP_UNGLEICH,
        .typ = SPF_IR_TYP_BOOL,
        .op1 = tag_val,
        .op2 = senker_konst_ganz(s, tag_typ, 0),
    };
    g32 ist_fehler = senker_emit(s, cmp, true);

    SPF_ir_block_t* b_fehler = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("oder_ergo_fehler"));
    g32 fehler_block = b_fehler->id;
    SPF_ir_block_t* b_ok     = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("oder_ergo_ok"));
    g32 ok_block = b_ok->id;
    senker_emit_verzweigung(s, ist_fehler, fehler_block, ok_block);

    s->aktueller_block = fehler_block;
    if (err_sicher_slot != SPF_IR_WERT_UNGÜLTIG)
    {
        senker_emit_kopieren(s, err_sicher_slot, err_val, senker_datentyp_größe(err_dt));
        err_val = err_sicher_slot;
    }
    g32 umg_k = (s->aktuelle_routine_dt != NULL)
        ? bis_feld_anzahl(s->aktuelle_routine_dt->routine.rückgaben)
        : 1;
    SEM_datentyp_t* umg_err_dt = (s->aktuelle_routine_dt != NULL && umg_k >= 1)
        ? *(SEM_datentyp_t**)bis_feld_zgr_element(s->aktuelle_routine_dt->routine.rückgaben, umg_k - 1)
        : err_dt;
    err_val = senker_oder_ergo_wandeln(
        s, err_val, umg_err_dt,
        oder_ergo->ausdruck->oder_ergo.wandle_sym,
        oder_ergo->ausdruck->oder_ergo.wandle_name);
    err_val = senker_vor_final_sichern(s, err_val, umg_err_dt);
    senker_final_ausführen_bis(s, 0);
    if (umg_k <= 1)
    {
        senker_emit_rückgabe(s, err_val);
    }
    else
    {
        g32* ret_vals = (g32*)s->speicher->Anfordern(s->speicher, (g64)umg_k * (g64)sizeof(g32));
        for (g32 r = 0; r < umg_k - 1; ++r)
        {
            ret_vals[r] = senker_rückgabe_standardwert(s, s->aktuelle_routine_dt, r);
        }
        ret_vals[umg_k - 1] = err_val;
        senker_emit_mehrfach_rückgabe(s, ret_vals, umg_k);
    }

    s->aktueller_block = ok_block;
}

static SYN_knoten_t*
senker_ohne_klammern(SYN_knoten_t* knoten)
{
    while (knoten != NULL && knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER && knoten->ausdruck != NULL)
    {
        knoten = knoten->ausdruck->klammer.ausdruck;
    }
    return knoten;
}

// `ergo F().` mit mehreren Werten (die Semantik hat Anzahl und Typen geprüft)
static void
senker_ergo_weiterreichen(SPF_senker_t* s, SYN_anweisung_t* anw)
{
    SEM_datentyp_t* r_dt = s->aktuelle_routine_dt;
    g32 erw_anz = bis_feld_anzahl(r_dt->routine.rückgaben);
    g32 werte = anw->res.weiterreichen;
    SYN_ergo_eintrag_t* eintrag = bis_feld_zgr_element(anw->res.einträge, 0);
    SYN_knoten_t* quelle = senker_ohne_klammern(eintrag->ausdruck);
    w32 ist_oder_ergo = quelle->art == AST_KNOTEN_AUSDRUCK_ODER_ERGO;
    SYN_knoten_t* aufruf = ist_oder_ergo ? senker_ohne_klammern(quelle->ausdruck->oder_ergo.ausdruck) : quelle;
    SEM_datentyp_t* callee_dt = aufruf->ausdruck->aufruf.basis->datentyp;

    g32* vals = (g32*)s->speicher->Anfordern(s->speicher, (g64)erw_anz * (g64)sizeof(g32));
    g32* plätze = (g32*)s->speicher->Anfordern(s->speicher, (g64)werte * (g64)sizeof(g32));
    // Verbunde kommen als Adressen in den Stapel des Gerufenen: eigene Plätze vor dem Aufruf anlegen
    for (g32 i = 0; i < werte; ++i)
    {
        SEM_datentyp_t* ziel = *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.rückgaben, i);
        plätze[i] = senker_ist_aggregat(ziel)
            ? senker_emit_alloka(s, senker_datentyp_größe(ziel))
            : SPF_IR_WERT_UNGÜLTIG;
    }
    SEM_datentyp_t* err_dt = NULL;
    g32 err_sicher_slot = SPF_IR_WERT_UNGÜLTIG;
    if (ist_oder_ergo)
    {
        g32 k = bis_feld_anzahl(callee_dt->routine.rückgaben);
        err_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(callee_dt->routine.rückgaben, k - 1);
        if (senker_ist_aggregat(err_dt))
        {
            err_sicher_slot = senker_emit_alloka(s, senker_datentyp_größe(err_dt));
        }
    }

    (void)senker_ausdruck_senken(s, aufruf);
    if (senker_block_abgeschlossen(s))
    {
        return;
    }

    // Die Rückgaberegister sofort auslesen, mit den Typen des Gerufenen
    for (g32 i = 0; i < werte; ++i)
    {
        SEM_datentyp_t* q = *(SEM_datentyp_t**)bis_feld_zgr_element(callee_dt->routine.rückgaben, i);
        vals[i] = senker_emit_ergebnis(s, i, spf_ir_typ_von_datentyp(q));
    }
    if (ist_oder_ergo)
    {
        senker_oder_ergo_fehler_prüfen(s, quelle, callee_dt, err_dt, err_sicher_slot);
    }
    for (g32 i = 0; i < werte; ++i)
    {
        if (plätze[i] != SPF_IR_WERT_UNGÜLTIG)
        {
            SEM_datentyp_t* ziel = *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.rückgaben, i);
            senker_emit_kopieren(s, plätze[i], vals[i], senker_datentyp_größe(ziel));
            vals[i] = plätze[i];
        }
    }
    // Erst jetzt: Standardwerte dürfen rufen und den Stapel des Gerufenen überschreiben
    for (g32 r = werte; r < erw_anz; ++r)
    {
        vals[r] = senker_rückgabe_standardwert(s, r_dt, r);
    }
    senker_final_ausführen_bis(s, 0);
    senker_emit_mehrfach_rückgabe(s, vals, erw_anz);
}

static void senker_anweisung_an_stelle_senken(SPF_senker_t* s, SYN_knoten_t* knoten);

// `FasernImProgramm()` (std/parallel): steht schon fest, wenn der erste Rumpf gesenkt wird
static w32
senker_fragt_nach_fasern(const SYN_knoten_t* bedingung)
{
    if (bedingung == NULL || bedingung->art != AST_KNOTEN_AUSDRUCK_AUFRUF)
    {
        return false;
    }
    const SYN_knoten_t* basis = bedingung->ausdruck->aufruf.basis;
    const SEM_symbol_t* r = basis != NULL ? basis->symbol : NULL;
    if (r == NULL || r->knoten == NULL || r->knoten->art != AST_KNOTEN_DEKLARATION_ROUTINE)
    {
        return false;
    }
    const SYN_knoten_t* rumpf = r->knoten->deklaration->routine.ausdruck;
    return rumpf != NULL && rumpf->ausdruck != NULL &&
        rumpf->ausdruck->routine.eingebaut == SYN_EINGEBAUT_FASERN_IM_PROGRAMM;
}

static void
senker_anweisung_senken(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    if (knoten == NULL || knoten->anweisung == NULL || senker_block_abgeschlossen(s))
    {
        return;
    }
    SPF_stelle_t außen = s->ort;
    senker_ort_setzen(s, knoten);
    senker_anweisung_an_stelle_senken(s, knoten);
    s->ort = außen;
}

static void
senker_anweisung_an_stelle_senken(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    SYN_anweisung_t* anw = knoten->anweisung;

    switch (knoten->art)
    {
        case AST_KNOTEN_ANWEISUNG_UNGÜLTIG:
        case AST_KNOTEN_ANWEISUNG_IMPORT:
        case AST_KNOTEN_ANWEISUNG_LADE:
            break;

        case AST_KNOTEN_ANWEISUNG_DEKLARATION:
        {
            SYN_knoten_t* dekl = anw->deklaration.deklaration;
            if (dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_VARIABLE)
            {
                senker_lokale_variable_senken(s, dekl);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_MIT:
        {
            // Nur die versteckte Zeigervariable erzeugt Code; die Namen sind bereits aufgelöst
            if (anw->mit.versteckte_deklaration != NULL)
            {
                senker_anweisung_senken(s, anw->mit.versteckte_deklaration);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_BLOCK:
        {
            n64 vorher_symbole = bis_sf_anzahl(&s->lokale_symbole);
            n64 vorher_final = bis_sf_anzahl(&s->final_stapel);

            g32 anz = bis_feld_anzahl(anw->block.anweisungen);
            for (g32 i = 0; i < anz; ++i)
            {
                if (senker_block_abgeschlossen(s))
                {
                    break;
                }
                SYN_knoten_t* kind = bis_feld_zgr_element(anw->block.anweisungen, i);
                n64 vor_kind = bis_sf_anzahl(&s->lokale_symbole);
                senker_anweisung_senken(s, kind);
                senker_lokale_gelten_ab(s, vor_kind, kind->spanne.bis.versatz);
            }

            if (!senker_block_abgeschlossen(s))
            {
                senker_ort_ans_ende_setzen(s, knoten);
                senker_final_ausführen_bis(s, vorher_final);
            }
            s->final_stapel.basis.anzahl = vorher_final;
            senker_lokale_verlassen(s, vorher_symbole, knoten);
        } break;

        case AST_KNOTEN_ANWEISUNG_FINAL:
        {
            SPF_senker_abschluss_t eintrag = {
                .final_anweisung = anw->final.anweisung,
                .umgebung_wiederherstellen_adr = SPF_IR_WERT_UNGÜLTIG,
            };
            bis_sf_hinzufügen(s->speicher, &s->final_stapel, eintrag);
        } break;

        case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
        {
            senker_ausdruck_senken(s, anw->ausdruck.ausdruck);
        } break;

        case AST_KNOTEN_ANWEISUNG_AUSGABE:
        {
            if (anw->ausgabe.art != SYN_AUSGABE_WERT)
            {
                g32 wert = senker_ausdruck_senken(s, anw->ausgabe.ausdruck);
                if (wert != SPF_IR_WERT_UNGÜLTIG)
                {
                    SPF_ir_anweisung_t a = {
                        .op = SPF_IR_OP_AUSGABE,
                        .typ = SPF_IR_TYP_ZEIGER,
                        .op1 = wert,
                        .op2 = SPF_IR_WERT_UNGÜLTIG,
                        .ganz_wert = anw->ausgabe.art,
                    };
                    senker_emit(s, a, false);
                }
            }
            else
            {
                senker_ausgabe_anweisung_senken(s, anw->ausgabe.ausdruck);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
        {
            SYN_knoten_t* links = anw->zuweisung.links;
            SYN_knoten_t* rechts = anw->zuweisung.rechts;
            g32 op_art = anw->zuweisung.op != NULL ? anw->zuweisung.op->art : SPF_GLIED_ZUWEISUNG;

            w32 ist_bahn = sem_ist_bündelbahn(links);
            SPF_senker_bahn_t bahn = { .adresse = SPF_IR_WERT_UNGÜLTIG };
            if (ist_bahn)
            {
                bahn = senker_bahn_ziel(s, links);
            }
            g32 ziel_adr = ist_bahn ? bahn.adresse : senker_lwert_adresse(s, links);
            if (ziel_adr == SPF_IR_WERT_UNGÜLTIG)
            {
                break;
            }

            SEM_datentyp_t* ziel_dt = links->datentyp;
            if (op_art == SPF_GLIED_ZUWEISUNG && senker_ist_aggregat(ziel_dt))
            {
                if (rechts->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM)
                {
                    // Das Literal ersetzt den ganzen Wert; erst fertig aufbauen, es darf das Ziel lesen
                    g32 neu = senker_emit_alloka(s, senker_datentyp_größe(ziel_dt));
                    senker_kompositum_in_ziel_senken(s, rechts, neu, ziel_dt);
                    senker_emit_kopieren(s, ziel_adr, neu, senker_datentyp_größe(ziel_dt));
                }
                else
                {
                    g32 quell_adr = senker_ausdruck_mit_zieltyp_senken(s, rechts, ziel_dt);
                    senker_emit_kopieren(s, ziel_adr, quell_adr, senker_datentyp_größe(ziel_dt));
                }
                break;
            }

            g32 rechts_wert = senker_ausdruck_senken(s, rechts);
            if (senker_ist_größenlos(ziel_dt))
            {
                break;
            }
            SPF_ir_typ_e ziel_typ = spf_ir_typ_von_datentyp(ziel_dt);
            if (ziel_typ == SPF_IR_TYP_EINHEIT)
            {
                ziel_typ = senker_wert_typ(s, rechts_wert);
            }

            w32 getypt = !ist_bahn && senker_zugriff_ist_getypt(links);
            if (op_art != SPF_GLIED_ZUWEISUNG)
            {
                s->zugriff_getypt = getypt;
                g32 alt = ist_bahn
                    ? senker_bahn_lesen(s, senker_emit_laden(s, ziel_adr, bahn.typ), &bahn)
                    : senker_emit_laden(s, ziel_adr, ziel_typ);
                s->zugriff_getypt = false;
                g32 rhs = senker_wert_anpassen(s, rechts_wert, ziel_typ);
                SPF_ir_op_e ir_op = SPF_IR_OP_ADD;
                switch (op_art)
                {
                    case SPF_GLIED_ZUWEISUNG_PLUS:        ir_op = SPF_IR_OP_ADD; break;
                    case SPF_GLIED_ZUWEISUNG_MINUS:       ir_op = SPF_IR_OP_SUB; break;
                    case SPF_GLIED_ZUWEISUNG_STERN:       ir_op = SPF_IR_OP_MUL; break;
                    case SPF_GLIED_ZUWEISUNG_DOPPELPUNKT: ir_op = SPF_IR_OP_DIV; break;
                    case SPF_GLIED_ZUWEISUNG_PROZENT:     ir_op = SPF_IR_OP_MOD; break;
                    default: break;
                }
                SPF_ir_anweisung_t rechen = {
                    .op = ir_op,
                    .typ = ziel_typ,
                    .op1 = alt,
                    .op2 = rhs,
                };
                rechts_wert = senker_emit(s, rechen, true);
            }

            if (ist_bahn)
            {
                senker_bahn_schreiben(s, &bahn, rechts_wert);
                break;
            }
            s->zugriff_getypt = getypt;
            senker_emit_speichern(s, ziel_adr, rechts_wert, ziel_typ);
            s->zugriff_getypt = false;
        } break;

        case AST_KNOTEN_ANWEISUNG_WENN:
        {
            w32 hat_alt = anw->wenn.alternative != NULL &&
                          anw->wenn.alternative->art != AST_KNOTEN_ANWEISUNG_UNGÜLTIG;

            if (anw->wenn.muster != NULL)
            {
                g32 scr = senker_ausdruck_senken(s, anw->wenn.bedingung);
                SEM_datentyp_t* scr_dt = anw->wenn.bedingung != NULL ? anw->wenn.bedingung->datentyp : NULL;
                SPF_ir_block_t* b_dann = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("wenn_dann"));
                SPF_ir_block_t* b_alt  = hat_alt ? spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("wenn_sonst")) : NULL;
                SPF_ir_block_t* b_ende = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("wenn_ende"));

                n64 vorher_lokale = bis_sf_anzahl(&s->lokale_symbole);
                senker_muster_prüfen(s, anw->wenn.muster, scr, scr_dt, b_dann->id, hat_alt ? b_alt->id : b_ende->id);

                s->aktueller_block = b_dann->id;
                senker_anweisung_senken(s, anw->wenn.rumpf);
                senker_emit_sprung(s, b_ende->id);
                senker_lokale_verlassen(s, vorher_lokale, anw->wenn.rumpf);

                if (hat_alt)
                {
                    s->aktueller_block = b_alt->id;
                    senker_anweisung_senken(s, anw->wenn.alternative);
                    senker_emit_sprung(s, b_ende->id);
                }

                s->aktueller_block = b_ende->id;
                break;
            }

            if (senker_fragt_nach_fasern(anw->wenn.bedingung))
            {
                // Der andere Zweig entsteht gar nicht erst: Ohne Fasern kosten die Sperren in std/parallel so viel wie zuvor
                SYN_knoten_t* zweig = s->hat_fasern ? anw->wenn.rumpf : hat_alt ? anw->wenn.alternative : NULL;
                const SYN_knoten_t* bed = zweig != NULL && zweig->art == AST_KNOTEN_ANWEISUNG_WENN ? zweig->anweisung->wenn.bedingung : NULL;
                if (bed != NULL && bed->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER &&
                    bis_text_ist_gleich(SynAusdr_Text(bed).wert, bis_text("wahr")))
                {
                    zweig = zweig->anweisung->wenn.rumpf; // `sonst { … }` liest der Parser als `sonst wenn wahr { … }`
                }
                if (zweig != NULL)
                {
                    senker_anweisung_senken(s, zweig);
                    if (senker_block_abgeschlossen(s))
                    {
                        s->aktueller_block = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("wenn_ende"))->id;
                    }
                }
                break;
            }

            g32 bed = senker_ausdruck_senken(s, anw->wenn.bedingung);

            SPF_ir_block_t* b_dann = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("wenn_dann"));
            SPF_ir_block_t* b_alt  = hat_alt ? spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("wenn_sonst")) : NULL;
            SPF_ir_block_t* b_ende = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("wenn_ende"));

            senker_emit_verzweigung(s, bed, b_dann->id, hat_alt ? b_alt->id : b_ende->id);

            s->aktueller_block = b_dann->id;
            senker_anweisung_senken(s, anw->wenn.rumpf);
            senker_emit_sprung(s, b_ende->id);

            if (hat_alt)
            {
                s->aktueller_block = b_alt->id;
                senker_anweisung_senken(s, anw->wenn.alternative);
                senker_emit_sprung(s, b_ende->id);
            }

            s->aktueller_block = b_ende->id;
        } break;

        case AST_KNOTEN_ANWEISUNG_SOLANGE:
        {
            SPF_ir_block_t* b_kopf  = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("solange_kopf"));
            SPF_ir_block_t* b_rumpf = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("solange_rumpf"));
            SPF_ir_block_t* b_ende  = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("solange_ende"));

            senker_emit_sprung(s, b_kopf->id);

            s->aktueller_block = b_kopf->id;
            n64 vorher_lokale = bis_sf_anzahl(&s->lokale_symbole);
            if (anw->solange.muster != NULL)
            {
                g32 scr = senker_ausdruck_senken(s, anw->solange.bedingung);
                SEM_datentyp_t* scr_dt = anw->solange.bedingung != NULL ? anw->solange.bedingung->datentyp : NULL;
                senker_muster_prüfen(s, anw->solange.muster, scr, scr_dt, b_rumpf->id, b_ende->id);
            }
            else
            {
                g32 bed = senker_ausdruck_senken(s, anw->solange.bedingung);
                senker_emit_verzweigung(s, bed, b_rumpf->id, b_ende->id);
            }

            SPF_senker_schleife_t sch = {
                .weiter_block = b_kopf->id,
                .raus_block = b_ende->id,
                .final_tiefe = bis_sf_anzahl(&s->final_stapel),
            };
            bis_sf_hinzufügen(s->speicher, &s->schleifen, sch);

            s->aktueller_block = b_rumpf->id;
            senker_anweisung_senken(s, anw->solange.rumpf);
            senker_emit_sprung(s, b_kopf->id);

            bis_sf_entfernen_ende(&s->schleifen);
            senker_lokale_verlassen(s, vorher_lokale, anw->solange.rumpf);
            s->aktueller_block = b_ende->id;
        } break;

        case AST_KNOTEN_ANWEISUNG_FÜR:
        {
            senker_für_senken(s, anw);
        } break;

        case AST_KNOTEN_ANWEISUNG_WEICHE:
        {
            (void)senker_weiche_senken(s, anw->weiche.ausdruck, anw->weiche.muster, NULL, false);
        } break;

        case AST_KNOTEN_ANWEISUNG_WERT:
        {
            if (!bis_sf_leer(&s->weichen))
            {
                SPF_senker_weiche_kontext_t* wk = bis_sf_letztes(&s->weichen);
                if (anw->wert.ausdruck != NULL && syn_ausdruck_gültig(anw->wert.ausdruck))
                {
                    g32 w = senker_ausdruck_senken(s, anw->wert.ausdruck);
                    if (wk->ergebnis_adr != SPF_IR_WERT_UNGÜLTIG)
                    {
                        senker_wert_in_slot_schreiben(s, wk->ergebnis_adr, w, wk->ergebnis_dt);
                    }
                }
                senker_final_ausführen_bis(s, wk->final_tiefe);
                senker_emit_sprung(s, wk->ende_block);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_WEITER:
        {
            if (!bis_sf_leer(&s->schleifen))
            {
                SPF_senker_schleife_t* sch = bis_sf_letztes(&s->schleifen);
                senker_final_ausführen_bis(s, sch->final_tiefe);
                senker_emit_sprung(s, sch->weiter_block);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_RAUS:
        {
            if (!bis_sf_leer(&s->schleifen))
            {
                SPF_senker_schleife_t* sch = bis_sf_letztes(&s->schleifen);
                senker_final_ausführen_bis(s, sch->final_tiefe);
                senker_emit_sprung(s, sch->raus_block);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_RES:
        {
            SEM_datentyp_t* r_dt = s->aktuelle_routine_dt;
            g32 erw_anz = (r_dt != NULL) ? bis_feld_anzahl(r_dt->routine.rückgaben) : 0;
            BIS_feld_t einträge = anw->res.einträge;
            g32 e_anz = bis_feld_anzahl(einträge);

            if (anw->res.weiterreichen >= 2)
            {
                senker_ergo_weiterreichen(s, anw);
                break;
            }

            // Mehrere Rückgaben oder ausgelassene mit Standardwert: `ergo a = 10; b = 20.`, `ergo a; b.`, `ergo.`
            w32 hat_benamt = false;
            for (g32 i = 0; i < e_anz; ++i)
            {
                SYN_ergo_eintrag_t* e = bis_feld_zgr_element(einträge, i);
                if (e != NULL && e->ist_benamt)
                {
                    hat_benamt = true;
                    break;
                }
            }
            w32 nackt = e_anz == 0 && !syn_ausdruck_gültig(anw->res.ausdruck) && erw_anz > 0;

            if (hat_benamt || nackt || e_anz > 1 || (erw_anz > 1 && e_anz >= 1))
            {
                g32* vals = (g32*)s->speicher->Anfordern(s->speicher, (g64)(erw_anz > 0 ? erw_anz : 1) * (g64)sizeof(g32));
                n8* gesetzt = (n8*)s->speicher->Anfordern(s->speicher, (g64)(erw_anz > 0 ? erw_anz : 1));
                memset(gesetzt, 0, (size_t)(erw_anz > 0 ? erw_anz : 1));
                for (g32 i = 0; i < e_anz; ++i)
                {
                    SYN_ergo_eintrag_t* e = bis_feld_zgr_element(einträge, i);
                    if (e == NULL)
                    {
                        continue;
                    }
                    g32 ziel = i;
                    if (hat_benamt)
                    {
                        ziel = -1;
                        for (g32 r = 0; r < erw_anz; ++r)
                        {
                            BIS_text_t rn = *(BIS_text_t*)bis_feld_zgr_element(r_dt->routine.rückgabe_namen, r);
                            if (e->ist_benamt && rn.größe > 0 && bis_text_ist_gleich(rn, e->name))
                            {
                                ziel = r;
                                break;
                            }
                        }
                    }
                    if (ziel < 0 || ziel >= erw_anz)
                    {
                        continue;
                    }
                    SEM_datentyp_t* sdt = *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.rückgaben, ziel);
                    vals[ziel] = senker_vor_final_sichern(s, senker_ausdruck_mit_zieltyp_senken(s, e->ausdruck, sdt), sdt);
                    gesetzt[ziel] = 1;
                }
                for (g32 r = 0; r < erw_anz; ++r)
                {
                    if (!gesetzt[r])
                    {
                        vals[r] = senker_rückgabe_standardwert(s, r_dt, r);
                    }
                }
                senker_final_ausführen_bis(s, 0);
                senker_emit_mehrfach_rückgabe(s, vals, erw_anz);
                break;
            }

            // Klassische Einzel-Rueckgabe: `ergo x.`
            g32 wert = SPF_IR_WERT_UNGÜLTIG;
            if (anw->res.ausdruck != NULL && syn_ausdruck_gültig(anw->res.ausdruck))
            {
                SEM_datentyp_t* ret_dt = (r_dt != NULL) ? r_dt->routine.rückgabe : NULL;
                wert = senker_vor_final_sichern(s, senker_ausdruck_mit_zieltyp_senken(s, anw->res.ausdruck, ret_dt), ret_dt);
            }
            senker_final_ausführen_bis(s, 0);
            senker_emit_rückgabe(s, wert);
        } break;

        case AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG:
        {
            BIS_feld_t ziele = anw->mehrfach_bindung.ziele;
            g32 z_anz = bis_feld_anzahl(ziele);
            g32* ziel_slots = (g32*)s->speicher->Anfordern(s->speicher, (g64)(z_anz > 0 ? z_anz : 1) * (g64)sizeof(g32));

            // Ziel-Slots VOR dem Aufruf allozieren, damit Aggregat-Rueckgaben nicht ueberschrieben werden!
            for (g32 i = 0; i < z_anz; ++i)
            {
                SYN_bindung_ziel_t* z = bis_feld_zgr_element(ziele, i);
                if (z->ist_platzhalter)
                {
                    ziel_slots[i] = SPF_IR_WERT_UNGÜLTIG;
                    continue;
                }
                if (z->ort != NULL)
                {
                    // Wie bei der einfachen Zuweisung steht der Ort (auch sein Index) vor dem Aufruf fest
                    ziel_slots[i] = senker_lwert_adresse(s, z->ort);
                }
                else if (z->ist_deklaration && !anw->mehrfach_bindung.ist_global)
                {
                    ziel_slots[i] = senker_symbol_slot_finden_oder_anlegen(s, z->symbol, z->name, z->datentyp);
                }
                else
                {
                    SPF_senker_symbol_eintrag_t* lok = senker_lokal_suchen(s, z->symbol, z->name);
                    if (lok != NULL)
                    {
                        ziel_slots[i] = lok->wert_id;
                    }
                    else
                    {
                        SPF_senker_symbol_eintrag_t* glob = senker_modul_symbol_suchen(s, z->symbol, z->name);
                        if (glob != NULL && glob->global_id >= 0)
                        {
                            SPF_ir_anweisung_t ga = {
                                .op = SPF_IR_OP_GLOBAL_ADRESSE,
                                .typ = SPF_IR_TYP_ZEIGER,
                                .op1 = SPF_IR_WERT_UNGÜLTIG,
                                .op2 = SPF_IR_WERT_UNGÜLTIG,
                                .ganz_wert = glob->global_id,
                            };
                            ziel_slots[i] = senker_emit(s, ga, true);
                        }
                        else
                        {
                            ziel_slots[i] = SPF_IR_WERT_UNGÜLTIG;
                        }
                    }
                }
            }

            // Ein Aggregat kommt als Adresse zurück, vielleicht auf eines der Ziele (`a; b = Tausche(&a; &b).`).
            // Was nach einem schon vorhandenen Ziel geschrieben wird, braucht deshalb eine Kopie davor.
            g32* kopien = (g32*)s->speicher->Anfordern(s->speicher, (g64)(z_anz > 0 ? z_anz : 1) * (g64)sizeof(g32));
            w32 überschreibt = false;
            for (g32 i = 0; i < z_anz; ++i)
            {
                SYN_bindung_ziel_t* z = bis_feld_zgr_element(ziele, i);
                w32 schreibt = !z->ist_platzhalter && ziel_slots[i] != SPF_IR_WERT_UNGÜLTIG;
                kopien[i] = schreibt && überschreibt && senker_ist_aggregat(z->datentyp)
                    ? senker_emit_alloka(s, senker_datentyp_größe(z->datentyp)) : SPF_IR_WERT_UNGÜLTIG;
                überschreibt = überschreibt || (schreibt && !z->ist_deklaration);
            }

            SYN_knoten_t* rhs = anw->mehrfach_bindung.ausdruck;
            w32 ist_oder_ergo = (rhs != NULL && rhs->art == AST_KNOTEN_AUSDRUCK_ODER_ERGO);
            SYN_knoten_t* aufruf = ist_oder_ergo ? rhs->ausdruck->oder_ergo.ausdruck : rhs;

            SEM_datentyp_t* err_dt_vorab = NULL;
            g32 err_sicher_slot = SPF_IR_WERT_UNGÜLTIG;
            if (ist_oder_ergo && aufruf != NULL && aufruf->ausdruck->aufruf.basis != NULL)
            {
                SEM_datentyp_t* cdt = aufruf->ausdruck->aufruf.basis->datentyp;
                g32 ck = bis_feld_anzahl(cdt->routine.rückgaben);
                if (ck >= 1)
                {
                    err_dt_vorab = *(SEM_datentyp_t**)bis_feld_zgr_element(cdt->routine.rückgaben, ck - 1);
                    if (senker_ist_aggregat(err_dt_vorab))
                    {
                        err_sicher_slot = senker_emit_alloka(s, senker_datentyp_größe(err_dt_vorab));
                    }
                }
            }

            (void)senker_ausdruck_senken(s, aufruf);

            // Rueckgaberegister 0..z_anz-1 sofort auslesen
            g32* extrahiert = (g32*)s->speicher->Anfordern(s->speicher, (g64)(z_anz > 0 ? z_anz : 1) * (g64)sizeof(g32));
            for (g32 i = 0; i < z_anz; ++i)
            {
                SYN_bindung_ziel_t* z = bis_feld_zgr_element(ziele, i);
                SPF_ir_typ_e ir_t = spf_ir_typ_von_datentyp(z->datentyp);
                extrahiert[i] = senker_emit_ergebnis(s, i, ir_t);
            }

            if (ist_oder_ergo && aufruf != NULL && aufruf->ausdruck->aufruf.basis != NULL)
            {
                senker_oder_ergo_fehler_prüfen(
                    s, rhs, aufruf->ausdruck->aufruf.basis->datentyp, err_dt_vorab, err_sicher_slot);
            }

            for (g32 i = 0; i < z_anz; ++i)
            {
                SYN_bindung_ziel_t* z = bis_feld_zgr_element(ziele, i);
                if (kopien[i] != SPF_IR_WERT_UNGÜLTIG)
                {
                    senker_wert_in_slot_schreiben(s, kopien[i], extrahiert[i], z->datentyp);
                    extrahiert[i] = kopien[i];
                }
            }

            for (g32 i = 0; i < z_anz; ++i)
            {
                SYN_bindung_ziel_t* z = bis_feld_zgr_element(ziele, i);
                if (!z->ist_platzhalter && ziel_slots[i] != SPF_IR_WERT_UNGÜLTIG)
                {
                    senker_wert_in_slot_schreiben(s, ziel_slots[i], extrahiert[i], z->datentyp);
                }
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_MARKIERUNG:
        {
            g32 ziel_block = senker_markierung_block_suchen_oder_anlegen(s, anw->markierung.markierung);
            senker_emit_sprung(s, ziel_block);
            s->aktueller_block = ziel_block;
        } break;

        case AST_KNOTEN_ANWEISUNG_SPRUNG:
        {
            if (anw->sprung.markierung != NULL && anw->sprung.markierung->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
            {
                g32 ziel_block = senker_markierung_block_suchen_oder_anlegen(
                    s, SynAusdr_Text(anw->sprung.markierung).wert);
                senker_emit_sprung(s, ziel_block);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_ANNAHME:
        {
            if (senker_sicherheits_prüfungen_aktiv(s) && anw->annahme.bedingung != NULL)
            {
                g32 bed = senker_ausdruck_senken(s, anw->annahme.bedingung);
                SPF_ir_block_t* b_ok   = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("annahme_ok"));
                SPF_ir_block_t* b_fail = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("annahme_fail"));
                senker_emit_verzweigung(s, bed, b_ok->id, b_fail->id);
                s->aktueller_block = b_fail->id;
                senker_emit_panik(s, "VM: Annahme fehlgeschlagen");
                s->aktueller_block = b_ok->id;
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_UNERREICHBAR:
        {
            senker_emit_panik(s, "VM: Unerreichbarer Code erreicht");
        } break;

        case AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG:
        {
            SEM_datentyp_t* u_dt = s->semantik != NULL ? s->semantik->umgebung_typ : NULL;
            if (u_dt == NULL) break;
            g64 u_größe = senker_datentyp_größe(u_dt);

            g32 alt_umg_adr = senker_umgebung_laden(s);
            g32 neu_umg_adr = senker_emit_alloka(s, u_größe);

            if (anw->schiebe_umgebung.ist_einzelfeld)
            {
                senker_emit_kopieren(s, neu_umg_adr, alt_umg_adr, u_größe);
                SEM_datentyp_t* fdt = anw->schiebe_umgebung.feld_typ;
                g64 versatz = anw->schiebe_umgebung.feld_versatz;
                SPF_ir_anweisung_t off = {
                    .op = SPF_IR_OP_ADRESSE_VERSATZ,
                    .typ = SPF_IR_TYP_ZEIGER,
                    .op1 = neu_umg_adr,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .ganz_wert = versatz,
                };
                g32 feld_adr = senker_emit(s, off, true);
                SYN_knoten_t* expr = anw->schiebe_umgebung.ausdruck;
                if (expr != NULL)
                {
                    if (expr->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM && senker_ist_aggregat(fdt))
                    {
                        senker_kompositum_in_ziel_senken(s, expr, feld_adr, fdt);
                    }
                    else if (senker_ist_aggregat(fdt))
                    {
                        g32 q_adr = senker_ausdruck_mit_zieltyp_senken(s, expr, fdt);
                        senker_emit_kopieren(s, feld_adr, q_adr, senker_datentyp_größe(fdt));
                    }
                    else
                    {
                        senker_wert_in_slot_schreiben(s, feld_adr, senker_ausdruck_senken(s, expr), fdt);
                    }
                }
            }
            else
            {
                SYN_knoten_t* expr = anw->schiebe_umgebung.ausdruck;
                if (expr != NULL)
                {
                    if (expr->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM)
                    {
                        senker_kompositum_in_ziel_senken(s, expr, neu_umg_adr, u_dt);
                    }
                    else
                    {
                        g32 q_adr = senker_ausdruck_senken(s, expr);
                        senker_emit_kopieren(s, neu_umg_adr, q_adr, u_größe);
                    }
                }
            }

            senker_umgebung_setzen(s, neu_umg_adr);
            n64 vorher_final = bis_sf_anzahl(&s->final_stapel);
            n64 vorher_symbole = bis_sf_anzahl(&s->lokale_symbole);
            SPF_senker_abschluss_t restore = {
                .final_anweisung = NULL,
                .umgebung_wiederherstellen_adr = alt_umg_adr,
            };
            bis_sf_hinzufügen(s->speicher, &s->final_stapel, restore);

            senker_anweisung_senken(s, anw->schiebe_umgebung.rumpf);

            if (!senker_block_abgeschlossen(s))
            {
                senker_final_ausführen_bis(s, vorher_final);
            }
            s->final_stapel.basis.anzahl = vorher_final;
            senker_lokale_verlassen(s, vorher_symbole, anw->schiebe_umgebung.rumpf);
        } break;

        case AST_KNOTEN_ANWEISUNG_MIT_RAHMEN:
        {
            SEM_datentyp_t* r_dt = anw->mit_rahmen.rahmen_typ;
            if (!Datentyp_Gültig(r_dt))
            {
                break;
            }

            g32 beende_rid = SPF_IR_ROUTINE_UNGÜLTIG;
            if (!anw->mit_rahmen.ist_dyn)
            {
                SPF_senker_symbol_eintrag_t* bmod = senker_modul_symbol_suchen(
                    s, anw->mit_rahmen.beende_sym, anw->mit_rahmen.beende_ir_name);
                if (bmod != NULL)
                {
                    beende_rid = bmod->routine_id;
                }
                if (beende_rid == SPF_IR_ROUTINE_UNGÜLTIG)
                {
                    SPF_ir_routine_t* br = spf_ir_routine_suchen(s->modul, anw->mit_rahmen.beende_ir_name);
                    if (br != NULL)
                    {
                        beende_rid = br->id;
                    }
                }
                if (beende_rid == SPF_IR_ROUTINE_UNGÜLTIG)
                {
                    break;
                }
            }

            g64 r_größe = senker_datentyp_größe(r_dt);
            g32 rahmen_slot = senker_emit_alloka(s, r_größe > 0 ? r_größe : 1);
            SPF_senker_abschluss_t abschluss = {
                .final_anweisung = NULL,
                .umgebung_wiederherstellen_adr = SPF_IR_WERT_UNGÜLTIG,
                .ist_mit_rahmen = true,
                .rahmen_ist_dyn = anw->mit_rahmen.ist_dyn,
                .rahmen_ist_zeiger = anw->mit_rahmen.ist_zeiger,
                .rahmen_slot = rahmen_slot,
                .rahmen_beende_rid = beende_rid,
                .rahmen_dyn_vtable_index = anw->mit_rahmen.dyn_vtable_index,
                .rahmen_dyn_ober_platz = anw->mit_rahmen.ist_dyn
                    ? sem_dyn_ober_platz(r_dt->zeiger.basis->dyn.vertrag, anw->mit_rahmen.dyn_vertrag_typ) : -1,
            };

            if (anw->mit_rahmen.ist_option)
            {
                SEM_datentyp_t* opt_dt = anw->mit_rahmen.option_typ;
                if (opt_dt == NULL)
                {
                    break;
                }
                g32 opt_val = senker_ausdruck_senken(s, anw->mit_rahmen.ausdruck);
                if (opt_val == SPF_IR_WERT_UNGÜLTIG)
                {
                    break;
                }

                SPF_ir_typ_e tag_typ = senker_variante_tag_ir_typ(opt_dt);
                g32 tag_val = opt_dt->variante.hat_payload
                    ? senker_variante_tag_laden(s, opt_val, opt_dt)
                    : senker_wert_anpassen(s, opt_val, tag_typ);
                SPF_ir_anweisung_t cmp = {
                    .op = SPF_IR_OP_UNGLEICH,
                    .typ = SPF_IR_TYP_BOOL,
                    .op1 = tag_val,
                    .op2 = senker_konst_ganz(s, tag_typ, 0),
                };
                g32 hat_wert = senker_emit(s, cmp, true);

                SPF_ir_block_t* b_rumpf = spf_ir_block_hinzufügen(
                    s->speicher, s->aktuelle_routine, bis_text("mit_rahmen_rumpf"));
                SPF_ir_block_t* b_ende = spf_ir_block_hinzufügen(
                    s->speicher, s->aktuelle_routine, bis_text("mit_rahmen_ende"));
                senker_emit_verzweigung(s, hat_wert, b_rumpf->id, b_ende->id);

                s->aktueller_block = b_rumpf->id;
                if (!senker_ist_größenlos(r_dt))
                {
                    if (opt_dt->variante.ist_nische)
                    {
                        g32 wert = senker_wert_laden(s, opt_val, r_dt);
                        senker_emit_speichern(s, rahmen_slot, wert, spf_ir_typ_von_datentyp(r_dt));
                    }
                    else
                    {
                        g32 p_adr = senker_adresse_versetzen(s, opt_val, opt_dt->variante.payload_versatz);
                        if (senker_ist_aggregat(r_dt))
                        {
                            senker_emit_kopieren(s, rahmen_slot, p_adr, r_größe);
                        }
                        else
                        {
                            g32 wert = senker_wert_laden(s, p_adr, r_dt);
                            senker_emit_speichern(s, rahmen_slot, wert, spf_ir_typ_von_datentyp(r_dt));
                        }
                    }
                }

                n64 vorher_final = bis_sf_anzahl(&s->final_stapel);
                n64 vorher_symbole = bis_sf_anzahl(&s->lokale_symbole);
                if (anw->mit_rahmen.rahmen_symbol != NULL)
                {
                    SEM_symbol_t* sym = anw->mit_rahmen.rahmen_symbol;
                    SPF_senker_symbol_eintrag_t eintrag = {
                        .symbol = sym,
                        .name = sym->name,
                        .wert_id = rahmen_slot,
                        .global_id = -1,
                        .routine_id = SPF_IR_ROUTINE_UNGÜLTIG,
                        .datentyp = r_dt,
                    };
                    senker_lokal_eintragen(s, eintrag, false);
                }
                bis_sf_hinzufügen(s->speicher, &s->final_stapel, abschluss);

                senker_anweisung_senken(s, anw->mit_rahmen.rumpf);

                if (!senker_block_abgeschlossen(s))
                {
                    senker_ort_ans_ende_setzen(s, anw->mit_rahmen.rumpf);
                    senker_final_ausführen_bis(s, vorher_final);
                    if (!senker_block_abgeschlossen(s))
                    {
                        senker_emit_sprung(s, b_ende->id);
                    }
                }
                s->final_stapel.basis.anzahl = vorher_final;
                senker_lokale_verlassen(s, vorher_symbole, anw->mit_rahmen.rumpf);
                s->aktueller_block = b_ende->id;
            }
            else
            {
                SYN_knoten_t* expr = anw->mit_rahmen.ausdruck;
                if (!senker_ist_größenlos(r_dt))
                {
                    if (expr->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM && senker_ist_aggregat(r_dt))
                    {
                        senker_kompositum_in_ziel_senken(s, expr, rahmen_slot, r_dt);
                    }
                    else if (senker_ist_aggregat(r_dt))
                    {
                        g32 q_adr = senker_ausdruck_mit_zieltyp_senken(s, expr, r_dt);
                        if (q_adr != SPF_IR_WERT_UNGÜLTIG)
                        {
                            senker_emit_kopieren(s, rahmen_slot, q_adr, r_größe);
                        }
                    }
                    else
                    {
                        g32 val = senker_ausdruck_mit_zieltyp_senken(s, expr, r_dt);
                        if (val != SPF_IR_WERT_UNGÜLTIG)
                        {
                            senker_wert_in_slot_schreiben(s, rahmen_slot, val, r_dt);
                        }
                    }
                }
                else
                {
                    senker_ausdruck_senken(s, expr);
                }

                n64 vorher_final = bis_sf_anzahl(&s->final_stapel);
                n64 vorher_symbole = bis_sf_anzahl(&s->lokale_symbole);
                if (anw->mit_rahmen.rahmen_symbol != NULL)
                {
                    SEM_symbol_t* sym = anw->mit_rahmen.rahmen_symbol;
                    SPF_senker_symbol_eintrag_t eintrag = {
                        .symbol = sym,
                        .name = sym->name,
                        .wert_id = rahmen_slot,
                        .global_id = -1,
                        .routine_id = SPF_IR_ROUTINE_UNGÜLTIG,
                        .datentyp = r_dt,
                    };
                    senker_lokal_eintragen(s, eintrag, false);
                }
                bis_sf_hinzufügen(s->speicher, &s->final_stapel, abschluss);

                senker_anweisung_senken(s, anw->mit_rahmen.rumpf);

                if (!senker_block_abgeschlossen(s))
                {
                    senker_ort_ans_ende_setzen(s, anw->mit_rahmen.rumpf);
                    senker_final_ausführen_bis(s, vorher_final);
                }
                s->final_stapel.basis.anzahl = vorher_final;
                senker_lokale_verlassen(s, vorher_symbole, anw->mit_rahmen.rumpf);
            }
        } break;

        default:
            break;
    }
}

// --- Callbacks: C ruft SSS (k/ffi.md 5.5) ---

static w32
senker_ist_rückruf_typ(SEM_datentyp_t* dt)
{
    if (dt != NULL && dt->art == SPF_DATENTYP_ART_ROUTINE && dt->routine.ist_c)
    {
        return false; // ein C-Funktionszeiger geht als Wert an C
    }
    if (dt != NULL && dt->art == SPF_DATENTYP_ART_VARIANTE && dt->variante.nische_typ != NULL &&
        dt->variante.nische_typ->art == SPF_DATENTYP_ART_ROUTINE && dt->variante.nische_typ->routine.ist_c)
    {
        return false;
    }
    return dt != NULL && (dt->art == SPF_DATENTYP_ART_ROUTINE ||
                          (dt->art == SPF_DATENTYP_ART_VARIANTE && dt->variante.ist_nische &&
                           dt->variante.nische_typ != NULL && dt->variante.nische_typ->art == SPF_DATENTYP_ART_ROUTINE));
}

// Jeder fremde Aufruf merkt sich die umgebung des Fadens, damit ein Callback sie wiederherstellen kann.
// Nur nötig, wenn das Programm irgendwo einen Callback übergibt (s->hat_rückrufe).
static void
senker_fremd_umgebung_merken(SPF_senker_t* s)
{
    if (!s->hat_rückrufe)
    {
        return;
    }
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_UMGEBUNG_MERKEN,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = senker_umgebung_laden(s),
        .op2 = SPF_IR_WERT_UNGÜLTIG,
    };
    senker_emit(s, a, false);
}

// Argument für einen Routinentyp-Parameter einer fremden Routine: C bekommt den Einstieg, der die benannte
// Routine als Callback ruft. Bei `Option[…]` liegt er in einem Option-Platz. SPF_IR_WERT_UNGÜLTIG, wenn das
// Argument keine benannte Routine ist (`/Nichts`): dann gilt der gewöhnliche Weg.
static g32
senker_rückruf_argument_senken(SPF_senker_t* s, SYN_knoten_t* arg, SEM_datentyp_t* pdt)
{
    w32 ist_option = pdt->art == SPF_DATENTYP_ART_VARIANTE;
    SYN_knoten_t* benannt = arg;
    if (ist_option && arg->art == AST_KNOTEN_AUSDRUCK_AUFRUF && arg->ausdruck->aufruf.basis != NULL &&
        arg->ausdruck->aufruf.basis->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ &&
        bis_feld_anzahl(arg->ausdruck->aufruf.argumente) == 1)
    {
        benannt = bis_feld_zgr_element(arg->ausdruck->aufruf.argumente, 0);
    }
    SEM_symbol_t* symbol = sem_lambda_symbol(benannt);
    if (symbol == NULL)
    {
        if (benannt == NULL || benannt->symbol == NULL || benannt->symbol->art != SYM_ROUTINE ||
            (benannt->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER && benannt->art != AST_KNOTEN_AUSDRUCK_EIGENSCHAFT))
        {
            return SPF_IR_WERT_UNGÜLTIG;
        }
        symbol = benannt->symbol;
    }
    SPF_senker_symbol_eintrag_t* e = senker_modul_symbol_suchen(s, symbol, symbol->name);
    if (e == NULL || e->routine_id == SPF_IR_ROUTINE_UNGÜLTIG)
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_RÜCKRUF_ADRESSE,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = e->routine_id,
    };
    g32 einstieg = senker_emit(s, a, true);
    if (!ist_option)
    {
        return einstieg;
    }
    g32 platz = senker_emit_alloka(s, 8);
    senker_emit_speichern(s, platz, einstieg, SPF_IR_TYP_ZEIGER);
    return platz;
}

// --- Schablonen als Wert an C (k/ffi.md 5.4) ---
// Die Hülle zerlegt jede Schablone nach der ABI in Skalare; die externe Routine bekommt nur Skalare.
// Eine Schablone, die in Registern zurückkommt, landet in einem Puffer: das letzte Aufrufargument.

typedef struct senker_fremd_teil_t
{
    SPF_ir_typ_e typ;
    w32 stapel;  // geht immer auf den Stapel (SysV: die Schablone passt nicht in die freien Register)
    g32 art;     // 0: Skalar, 1: Achtbyte der Schablone, 2: Zeiger auf eine Kopie, 3: ganze kleine Schablone (Win64)
    g64 versatz; // art 1: Byte-Versatz des Achtbyte
} senker_fremd_teil_t;

typedef BIS_SegmentFeld(senker_fremd_teil_t) senker_fremd_teile_t;

typedef struct senker_fremd_zähler_t
{
    g32 ganz;  // belegte Int-Register (SysV)
    g32 gleit; // belegte XMM-Register (SysV)
} senker_fremd_zähler_t;

static w32
senker_fremd_ist_wert_schablone(SEM_datentyp_t* dt)
{
    return dt != NULL &&
           (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG) &&
           !dt->ist_undurchsichtig;
}

// Klasse der beiden Achtbyte einer Schablone oder Vereinigung bis 16 Byte: 1 = INTEGER, 2 = SSE (nur Fließkomma), 0 = leer
static void
senker_abi_klassen_sammeln(SEM_datentyp_t* dt, g64 versatz, n8 klassen[2])
{
    if (dt == NULL)
    {
        return;
    }
    if (dt->art == SPF_DATENTYP_ART_FELD)
    {
        g64 elem = senker_datentyp_größe(dt->feld.basis);
        for (g64 k = 0; k < dt->feld.anzahl && k < 16; ++k)
        {
            senker_abi_klassen_sammeln(dt->feld.basis, versatz + k * elem, klassen);
        }
        return;
    }
    if (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG)
    {
        g32 felder = bis_feld_anzahl(dt->schablone.eigenschaften);
        for (g32 i = 0; i < felder; ++i)
        {
            SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
            senker_abi_klassen_sammeln(e->datentyp, versatz + e->versatz, klassen);
        }
        return;
    }
    g64 idx = versatz / 8;
    if (idx < 0 || idx > 1)
    {
        return;
    }
    if (dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
    {
        if (klassen[idx] == 0)
        {
            klassen[idx] = 2;
        }
    }
    else
    {
        klassen[idx] = 1;
    }
}

static SPF_ir_typ_e
senker_fremd_ganz_typ(g64 bytes)
{
    return bytes == 1 ? SPF_IR_TYP_N8 : bytes == 2 ? SPF_IR_TYP_N16 : bytes == 4 ? SPF_IR_TYP_N32 : SPF_IR_TYP_N64;
}

// Teile eines Parameters (ein Skalar oder die Zerlegung einer Schablone) hinten anhängen
static void
senker_fremd_zerlegen(
    SPF_senker_t* s,
    SEM_datentyp_t* dt,
    senker_fremd_zähler_t* z,
    senker_fremd_teile_t* teile)
{
    w32 sysv = s->schöpfer->ziel_sysv != 0;
    if (!senker_fremd_ist_wert_schablone(dt))
    {
        senker_fremd_teil_t t = {.typ = spf_ir_typ_von_datentyp(dt), .art = 0};
        if (t.typ == SPF_IR_TYP_EINHEIT)
        {
            t.typ = SPF_IR_TYP_G32;
        }
        if (sysv)
        {
            g32* belegt = spf_ir_typ_ist_dezimal(t.typ) ? &z->gleit : &z->ganz;
            g32 grenze = spf_ir_typ_ist_dezimal(t.typ) ? 8 : 6;
            if (*belegt < grenze)
            {
                *belegt += 1;
            }
        }
        bis_sf_hinzufügen(s->speicher, teile, t);
        return;
    }

    g64 größe = senker_datentyp_größe(dt);
    if (!sysv)
    {
        senker_fremd_teil_t t = (größe == 1 || größe == 2 || größe == 4 || größe == 8)
            ? (senker_fremd_teil_t){.typ = senker_fremd_ganz_typ(größe), .art = 3}
            : (senker_fremd_teil_t){.typ = SPF_IR_TYP_ZEIGER, .art = 2};
        bis_sf_hinzufügen(s->speicher, teile, t);
        return;
    }

    g64 achtbyte = (größe + 7) / 8;
    n8 klassen[2] = {0, 0};
    w32 im_speicher = größe > 16;
    if (!im_speicher)
    {
        senker_abi_klassen_sammeln(dt, 0, klassen);
        g32 ganz = 0;
        g32 gleit = 0;
        for (g64 i = 0; i < achtbyte; ++i)
        {
            if (klassen[i] == 2)
            {
                gleit += 1;
            }
            else
            {
                ganz += 1;
            }
        }
        im_speicher = z->ganz + ganz > 6 || z->gleit + gleit > 8;
        if (!im_speicher)
        {
            z->ganz += ganz;
            z->gleit += gleit;
        }
    }
    for (g64 i = 0; i < achtbyte; ++i)
    {
        senker_fremd_teil_t t = {
            .typ = !im_speicher && klassen[i] == 2 ? SPF_IR_TYP_D64 : SPF_IR_TYP_N64,
            .stapel = im_speicher,
            .art = 1,
            .versatz = i * 8,
        };
        bis_sf_hinzufügen(s->speicher, teile, t);
    }
}

// Rückgabe einer Schablone: 0 = kein Wert-Fall, 1 = in Registern (Klassen, Zahl), 2 = über einen versteckten Zeiger
static g32
senker_fremd_rückgabe_plan(SPF_senker_t* s, SEM_datentyp_t* dt, n8 klassen[2], g32* anzahl)
{
    if (!senker_fremd_ist_wert_schablone(dt))
    {
        return 0;
    }
    g64 größe = senker_datentyp_größe(dt);
    klassen[0] = 0;
    klassen[1] = 0;
    if (s->schöpfer->ziel_sysv)
    {
        if (größe > 16)
        {
            return 2;
        }
        senker_abi_klassen_sammeln(dt, 0, klassen);
        *anzahl = (g32)((größe + 7) / 8);
        return 1;
    }
    if (größe == 1 || größe == 2 || größe == 4 || größe == 8)
    {
        klassen[0] = 1;
        *anzahl = 1;
        return 1;
    }
    return 2;
}

// Hat die Routine eine Schablone als Wert (Parameter oder Rückgabe)?
static w32
senker_fremd_hat_wert_schablone(SEM_datentyp_t* r_dt)
{
    if (r_dt == NULL || r_dt->art != SPF_DATENTYP_ART_ROUTINE)
    {
        return false;
    }
    if (senker_fremd_ist_wert_schablone(r_dt->routine.rückgabe))
    {
        return true;
    }
    for (g32 i = 0; i < bis_feld_anzahl(r_dt->routine.parameter); ++i)
    {
        if (senker_fremd_ist_wert_schablone(*(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.parameter, i)))
        {
            return true;
        }
    }
    return false;
}

// Signatur der externen Routine bei Schablonen als Wert
static void
senker_fremd_signatur_zerlegt(SPF_senker_t* s, SPF_ir_routine_t* extern_r, SEM_datentyp_t* r_dt)
{
    senker_fremd_zähler_t z = {0, 0};
    n8 klassen[2];
    g32 anzahl = 0;
    g32 plan = senker_fremd_rückgabe_plan(s, r_dt->routine.rückgabe, klassen, &anzahl);
    if (plan == 2)
    {
        // Versteckter Zeiger auf den Ergebnisplatz: erster Parameter
        extern_r->rückgabe_typ = SPF_IR_TYP_ZEIGER;
        bis_sf_hinzufügen(s->speicher, &extern_r->parameter_typen, SPF_IR_TYP_ZEIGER);
        bis_sf_hinzufügen(s->speicher, &extern_r->parameter_namen, bis_text("rückgabe"));
        bis_sf_hinzufügen(s->speicher, &extern_r->parameter_stapel, (w32)false);
        z.ganz = 1;
    }
    else if (plan == 1)
    {
        extern_r->rückgabe_typ = SPF_IR_TYP_EINHEIT;
        extern_r->fremd_rückgabe_anzahl = anzahl;
        extern_r->fremd_rückgabe_klassen[0] = klassen[0];
        extern_r->fremd_rückgabe_klassen[1] = klassen[1];
    }

    senker_fremd_teile_t teile;
    bis_sf_init(&teile);
    for (g32 i = 0; i < bis_feld_anzahl(r_dt->routine.parameter); ++i)
    {
        senker_fremd_zerlegen(s, *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.parameter, i), &z, &teile);
    }
    for (n64 i = 0; i < bis_sf_anzahl(&teile); ++i)
    {
        senker_fremd_teil_t t = bis_sf_wert(&teile, i);
        bis_sf_hinzufügen(s->speicher, &extern_r->parameter_typen, t.typ);
        bis_sf_hinzufügen(s->speicher, &extern_r->parameter_namen, bis_text("teil"));
        bis_sf_hinzufügen(s->speicher, &extern_r->parameter_stapel, (w32)t.stapel);
    }
}

// Externe C-Routine zur Hülle `r` anlegen. Aufrufer sehen nur die Hülle mit SSS-Signatur;
// `r->fremd_symbol` merkt sich dort den Namen der externen Routine.
static void
senker_fremd_anlegen(SPF_senker_t* s, SPF_ir_routine_t* r, SYN_knoten_t* dekl)
{
    g64 länge = (g64)r->name.größe + 7;
    char* name = s->speicher->Anfordern(s->speicher, länge + 1);
    snprintf(name, (size_t)länge + 1, "fremd::%.*s", (int)r->name.größe, r->name.daten);

    SPF_ir_routine_t* extern_r = spf_ir_routine_hinzufügen(s->speicher, s->modul, bis_text(name), r->rückgabe_typ);
    extern_r->ist_fremd = true;

    // Schablonen als Wert (k/ffi.md 5.4)
    SEM_datentyp_t* fremd_dt = dekl->deklaration->symbol != NULL ? dekl->deklaration->symbol->datentyp : NULL;
    w32 als_wert = senker_fremd_hat_wert_schablone(fremd_dt);

    // Callbacks (k/ffi.md 5.5): Frontend steht, die Backends noch nicht (sss-uaw.3.2, sss-uaw.3.3)
    if (fremd_dt != NULL && fremd_dt->art == SPF_DATENTYP_ART_ROUTINE)
    {
        for (g32 i = 0; i < bis_feld_anzahl(fremd_dt->routine.parameter); ++i)
        {
            SEM_datentyp_t* pdt = *(SEM_datentyp_t**)bis_feld_zgr_element(fremd_dt->routine.parameter, i);
            w32 ist_routine = senker_ist_rückruf_typ(pdt);
            if (ist_routine)
            {
                s->hat_rückrufe = true;
                SEM_datentyp_t* cb = pdt->art == SPF_DATENTYP_ART_ROUTINE ? pdt : pdt->variante.nische_typ;
                if (bis_feld_anzahl(cb->routine.parameter) > SPF_FREMD_RÜCKRUF_MAX_PARAMETER)
                {
                    spf_diagnostik_melden_fehler_fremd(s->speicher, s->diagnostik, dekl->spanne,
                        bis_text("Ein Callback darf höchstens 32 Parameter haben."));
                }
            }
        }
    }
    if (als_wert && fremd_dt->ist_c_variadisch)
    {
        spf_diagnostik_melden_fehler_fremd(s->speicher, s->diagnostik, dekl->spanne,
            bis_text("Eine Schablone als Wert zusammen mit 'name | ...' ist noch nicht umgesetzt; übergib einen Zeiger."));
        als_wert = false;
    }
    extern_r->ist_c_variadisch = dekl->deklaration->symbol != NULL && dekl->deklaration->symbol->datentyp != NULL &&
        dekl->deklaration->symbol->datentyp->ist_c_variadisch;
    extern_r->fremd_symbol = dekl->deklaration->fremd_symbol;
    extern_r->fremd_bibliothek = -1;
    r->fremd_symbol = bis_text(name);

    n64 p_anz = bis_sf_anzahl(&r->parameter_typen);
    if (als_wert)
    {
        senker_fremd_signatur_zerlegt(s, extern_r, fremd_dt);
        p_anz = 0;
    }
    for (n64 p = 0; p < p_anz; ++p)
    {
        bis_sf_hinzufügen(s->speicher, &extern_r->parameter_typen, bis_sf_wert(&r->parameter_typen, p));
        bis_sf_hinzufügen(s->speicher, &extern_r->parameter_namen, bis_sf_wert(&r->parameter_namen, p));
    }

    SYN_knoten_t* bibliothek = dekl->deklaration->fremd_bibliothek_knoten;
    if (bibliothek == NULL || bibliothek->deklaration == NULL)
    {
        return;
    }
    SPF_ir_bibliothek_t eintrag = {
        .name = bibliothek->deklaration->fremd_bibliothek,
        .quelldatei = spf_stelle_datei(spf_stelle_ursprung(&bibliothek->spanne.von)), // daneben wird sie gesucht
    };
    n64 anz = bis_sf_anzahl(&s->modul->bibliotheken);
    for (n64 i = 0; i < anz; ++i)
    {
        SPF_ir_bibliothek_t* b = bis_sf_element(&s->modul->bibliotheken, i);
        if (bis_text_ist_gleich(b->name, eintrag.name) && bis_text_ist_gleich(b->quelldatei, eintrag.quelldatei))
        {
            extern_r->fremd_bibliothek = (g32)i;
            return;
        }
    }
    extern_r->fremd_bibliothek = (g32)anz;
    bis_sf_hinzufügen(s->speicher, &s->modul->bibliotheken, eintrag);
}

// Schale zu `fremd (…) -> R` anlegen: SSS-Signatur mit der Adresse davor, dazu die externe Signatur ohne
// Symbol. Den Rumpf senkt `senker_c_hüllen_senken`, wenn alle anderen Routinen fertig sind.
static g32
senker_c_zeiger_hülle(SPF_senker_t* s, SEM_datentyp_t* r_dt)
{
    for (n64 i = 0; i < bis_sf_anzahl(&s->c_hüllen); ++i)
    {
        SPF_senker_c_hülle_t* h = bis_sf_element(&s->c_hüllen, i);
        if (h->datentyp == r_dt)
        {
            return h->routine_id;
        }
    }

    char* name = s->speicher->Anfordern(s->speicher, 64);
    char* extern_name = s->speicher->Anfordern(s->speicher, 64);
    unsigned long long nr = (unsigned long long)bis_sf_anzahl(&s->c_hüllen);
    snprintf(name, 64, "fremdzeiger::%llu", nr);
    snprintf(extern_name, 64, "fremd::zeiger::%llu", nr);
    if (senker_wächst(s))
    {
        name = (char*)senker_typ_name(s, "fremdzeiger::", r_dt).daten;
        extern_name = (char*)senker_typ_name(s, "fremd::zeiger::", r_dt).daten;
    }

    SEM_datentyp_t* rdt = r_dt->routine.rückgabe;
    SPF_ir_typ_e rückgabe = rdt != NULL ? spf_ir_typ_von_datentyp(rdt) : SPF_IR_TYP_EINHEIT;
    SPF_ir_routine_t* r = spf_ir_routine_hinzufügen(s->speicher, s->modul, bis_text(name), rückgabe);
    r->rückgabe_bytes = senker_rückgabe_bytes(r_dt, rdt);
    r->rückgabe_ist_nische = senker_variante_ist_nische(rdt);
    bis_sf_hinzufügen(s->speicher, &r->parameter_typen, SPF_IR_TYP_ZEIGER);
    bis_sf_hinzufügen(s->speicher, &r->parameter_namen, bis_text("adresse"));
    bis_sf_hinzufügen(s->speicher, &r->parameter_nische, (w32)false);
    for (g32 p = 0; p < bis_feld_anzahl(r_dt->routine.parameter); ++p)
    {
        SEM_datentyp_t* pdt = *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.parameter, p);
        SPF_ir_typ_e pt = spf_ir_typ_von_datentyp(pdt);
        bis_sf_hinzufügen(s->speicher, &r->parameter_typen, pt == SPF_IR_TYP_EINHEIT ? SPF_IR_TYP_G32 : pt);
        bis_sf_hinzufügen(s->speicher, &r->parameter_namen, bis_text("wert"));
        bis_sf_hinzufügen(s->speicher, &r->parameter_nische, senker_variante_ist_nische(pdt));
    }

    SPF_ir_routine_t* extern_r = spf_ir_routine_hinzufügen(s->speicher, s->modul, bis_text(extern_name), rückgabe);
    extern_r->ist_fremd = true;
    extern_r->ist_c_zeiger = true;
    extern_r->fremd_symbol = bis_text("fremd (…) über einen Zeiger");
    extern_r->fremd_bibliothek = -1;
    r->fremd_symbol = bis_text(extern_name);
    if (senker_fremd_hat_wert_schablone(r_dt))
    {
        senker_fremd_signatur_zerlegt(s, extern_r, r_dt);
    }
    else
    {
        for (n64 p = 1; p < bis_sf_anzahl(&r->parameter_typen); ++p)
        {
            bis_sf_hinzufügen(s->speicher, &extern_r->parameter_typen, bis_sf_wert(&r->parameter_typen, p));
            bis_sf_hinzufügen(s->speicher, &extern_r->parameter_namen, bis_sf_wert(&r->parameter_namen, p));
        }
    }

    SPF_senker_c_hülle_t h = {.datentyp = r_dt, .routine_id = r->id};
    bis_sf_hinzufügen(s->speicher, &s->c_hüllen, h);
    return r->id;
}

// Rümpfe der Schalen: Adresse auf null prüfen, dann wie bei einer `fremd`-Routine an C
static void
senker_c_hüllen_senken(SPF_senker_t* s)
{
    for (n64 i = 0; i < bis_sf_anzahl(&s->c_hüllen); ++i)
    {
        SPF_senker_c_hülle_t h = *(SPF_senker_c_hülle_t*)bis_sf_element(&s->c_hüllen, i);
        SPF_ir_routine_t* r = bis_sf_element(&s->modul->routinen, (n64)h.routine_id);
        if (bis_sf_anzahl(&r->blöcke) > 0)
        {
            continue; // aus einem früheren Durchgang
        }
        s->aktuelle_routine = r;
        s->aktueller_block = spf_ir_block_hinzufügen(s->speicher, r, bis_text("einstieg"))->id;
        s->ort = (SPF_stelle_t){0};

        SPF_ir_anweisung_t p_anw = {
            .op = SPF_IR_OP_PARAMETER,
            .typ = SPF_IR_TYP_ZEIGER,
            .op1 = SPF_IR_WERT_UNGÜLTIG,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = 0,
        };
        g32 adresse = senker_emit(s, p_anw, true);
        if (senker_sicherheits_prüfungen_aktiv(s))
        {
            SPF_ir_anweisung_t cmp = {
                .op = SPF_IR_OP_GLEICH,
                .typ = SPF_IR_TYP_BOOL,
                .op1 = adresse,
                .op2 = senker_konst_ganz(s, SPF_IR_TYP_ZEIGER, 0),
            };
            g32 ist_null = senker_emit(s, cmp, true);
            g32 b_panik = spf_ir_block_hinzufügen(s->speicher, r, bis_text("zeiger_null"))->id;
            g32 b_ok = spf_ir_block_hinzufügen(s->speicher, r, bis_text("zeiger_ok"))->id;
            senker_emit_verzweigung(s, ist_null, b_panik, b_ok);
            s->aktueller_block = b_panik;
            senker_emit_panik(s, "Aufruf über einen C-Funktionszeiger, der null ist");
            s->aktueller_block = b_ok;
        }
        senker_fremd_hülle_senken(s, r, h.datentyp, bis_text("fremd (…)"), adresse, 1);
    }
}

// --- Shader nach HLSL (spf/hlsl.c) ---

static void
senker_hlsl_routine_merken(SPF_senker_t* s, g32 id, SYN_knoten_t* dekl, SEM_datentyp_t* datentyp)
{
    if (s->hlsl_aktiv)
    {
        SPF_hlsl_routine_t r = {.id = id, .dekl = dekl, .datentyp = datentyp};
        bis_sf_hinzufügen(s->speicher, &s->hlsl_routinen, r);
    }
}

static void
senker_hlsl_aufruf_merken(SPF_senker_t* s, const SYN_knoten_t* knoten, g32 ziel)
{
    if (s->hlsl_aktiv && s->aktuelle_routine != NULL)
    {
        SPF_hlsl_aufruf_t a = {.aufrufer = s->aktuelle_routine->id, .knoten = knoten, .ziel = ziel};
        bis_sf_hinzufügen(s->speicher, &s->hlsl_aufrufe, a);
    }
}

static g32
senker_hlsl_methode(SPF_senker_t* s, SEM_impl_eintrag_t* imp, const char* name, SEM_impl_methode_t** methode)
{
    for (n64 m = 0; m < bis_sf_anzahl(&imp->methoden); ++m)
    {
        SEM_impl_methode_t* me = bis_sf_element(&imp->methoden, m);
        if (bis_text_ist_gleich(me->name, bis_text((char*)name)))
        {
            SPF_senker_symbol_eintrag_t* e = senker_modul_symbol_suchen(s, me->symbol, me->ir_name);
            if (methode != NULL)
            {
                *methode = me;
            }
            return e != NULL ? e->routine_id : SPF_IR_ROUTINE_UNGÜLTIG;
        }
    }
    return SPF_IR_ROUTINE_UNGÜLTIG;
}

// Beim Prüfen einer Vorlage mit offenen Typen entstanden: gerufen wird daraus nichts, und die offenen Ausprägungen,
// die ihre Methoden rufen, fehlen in der IR
static w32
senker_impl_ist_offen(const SEM_impl_eintrag_t* imp)
{
    return imp->verworfen || (imp->ziel_typ != NULL && sem_enthält_generik_param(imp->ziel_typ, 0));
}

// Der Standardrumpf von `HlslQuelle` gibt einen Platzhaltertext zurück: hier kommt die Quelle hinein
static void
senker_hlsl_übersetzen(SPF_senker_t* s)
{
    if (!s->hlsl_aktiv || s->semantik == NULL)
    {
        return;
    }
    n64 imp_anz = bis_sf_anzahl(&s->semantik->impls);
    for (n64 i = 0; i < imp_anz; ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&s->semantik->impls, i);
        // Ein geerbter Shader reicht Quelle und Uniforms gemeinsam von der Basis weiter
        if (imp->ist_generisch_vorlage || imp->verworfen || imp->geerbt_feld.größe > 0 || imp->vertrag_typ == NULL ||
            imp->ziel_typ == NULL || imp->vertrag_typ->symbol == NULL || imp->vertrag_typ->deklaration == NULL ||
            !bis_text_ist_gleich(imp->vertrag_typ->symbol->name, bis_text("Shader")) ||
            !spf_syn_pfad_ist_mitgeliefert(spf_stelle_datei(&imp->vertrag_typ->deklaration->spanne.von)))
        {
            continue;
        }
        SEM_impl_methode_t* quelle = NULL;
        g32 quelle_id = senker_hlsl_methode(s, imp, "HlslQuelle", &quelle);
        g32 vertex = senker_hlsl_methode(s, imp, "Vertex", NULL);
        g32 fragment = senker_hlsl_methode(s, imp, "Fragment", NULL);
        if (quelle_id == SPF_IR_ROUTINE_UNGÜLTIG || vertex == SPF_IR_ROUTINE_UNGÜLTIG ||
            fragment == SPF_IR_ROUTINE_UNGÜLTIG ||
            !spf_syn_pfad_ist_mitgeliefert(spf_stelle_datei(&quelle->deklaration->spanne.von)))
        {
            continue; // eine eigene `HlslQuelle` bleibt, wie sie ist
        }
        SEM_datentyp_t* shader = sem_datentyp_voll(imp->ziel_typ);
        if (shader == NULL || shader->art != SPF_DATENTYP_ART_SCHABLONE || shader->symbol == NULL ||
            shader->deklaration == NULL)
        {
            continue;
        }
        SPF_hlsl_auftrag_t auftrag = {
            .speicher = s->speicher,
            .diagnostik = s->diagnostik,
            .symbol_wahr = s->semantik->typen.symbol_wahr,
            .symbol_unwahr = s->semantik->typen.symbol_unwahr,
            .routinen = &s->hlsl_routinen,
            .aufrufe = &s->hlsl_aufrufe,
            .shader = shader,
            .vertex = vertex,
            .fragment = fragment,
            .spanne = shader->deklaration->spanne,
        };
        BIS_text_t hlsl = spf_hlsl_übersetzen(&auftrag);
        if (hlsl.größe <= 0)
        {
            continue;
        }
        SPF_ir_routine_t* r = bis_sf_element(&s->modul->routinen, (n64)quelle_id);
        for (n64 b = 0; b < bis_sf_anzahl(&r->blöcke); ++b)
        {
            SPF_ir_block_t* block = bis_sf_element(&r->blöcke, b);
            for (n64 a = 0; a < bis_sf_anzahl(&block->anweisungen); ++a)
            {
                SPF_ir_anweisung_t* anweisung = bis_sf_element(&block->anweisungen, a);
                if (anweisung->op == SPF_IR_OP_KONST_TEXT)
                {
                    anweisung->ganz_wert = spf_ir_text_internieren(s->speicher, s->modul, hlsl);
                }
            }
        }
    }
}

// Rückgabe einer fremden Routine: `Option[*T]` landet als Zeiger im Speicher, ein `*T` darf nicht null sein
static g32
senker_fremd_ergebnis_prüfen(SPF_senker_t* s, SEM_datentyp_t* r_dt, BIS_text_t name, g32 ergebnis)
{
    SPF_ir_routine_t* r = s->aktuelle_routine;
    SEM_datentyp_t* rdt = r_dt->routine.rückgabe;
    if (senker_variante_ist_nische(rdt))
    {
        g32 slot = senker_emit_alloka(s, 8);
        senker_emit_speichern(s, slot, ergebnis, SPF_IR_TYP_ZEIGER);
        ergebnis = slot;
    }
    else if (rdt != NULL && (rdt->art == SPF_DATENTYP_ART_ZEIGER || rdt->art == SPF_DATENTYP_ART_ROUTINE) &&
             senker_sicherheits_prüfungen_aktiv(s))
    {
        SPF_ir_anweisung_t cmp = {
            .op = SPF_IR_OP_GLEICH,
            .typ = SPF_IR_TYP_BOOL,
            .op1 = ergebnis,
            .op2 = senker_konst_ganz(s, SPF_IR_TYP_ZEIGER, 0),
        };
        g32 ist_null = senker_emit(s, cmp, true);
        g32 b_panik = spf_ir_block_hinzufügen(s->speicher, r, bis_text("fremd_null"))->id;
        g32 b_ok = spf_ir_block_hinzufügen(s->speicher, r, bis_text("fremd_ok"))->id;
        senker_emit_verzweigung(s, ist_null, b_panik, b_ok);

        s->aktueller_block = b_panik;
        char puffer[256];
        snprintf(puffer, sizeof(puffer),
            "Fremde Routine '%.*s' lieferte null für einen Zeiger, der nicht null sein darf",
            (int)name.größe, name.daten);
        g64 länge = (g64)strlen(puffer);
        char* meldung = s->speicher->Anfordern(s->speicher, länge + 1);
        memcpy(meldung, puffer, (size_t)länge + 1);
        senker_emit_panik(s, meldung);

        s->aktueller_block = b_ok;
    }
    return ergebnis;
}

// Rumpf der Hülle bei Schablonen als Wert: Parameter in Skalare zerlegen, Ergebnis aus Register oder Zeiger holen
static void
senker_fremd_hülle_wert_senken(
    SPF_senker_t* s, SPF_ir_routine_t* r, SPF_ir_routine_t* extern_r, SEM_datentyp_t* r_dt, BIS_text_t name,
    g32 zeiger, g32 versatz)
{
    senker_fremd_zähler_t z = {0, 0};
    n8 klassen[2];
    g32 klassen_anzahl = 0;
    SEM_datentyp_t* rdt = r_dt->routine.rückgabe;
    g32 plan = senker_fremd_rückgabe_plan(s, rdt, klassen, &klassen_anzahl);
    w32 sysv = s->schöpfer->ziel_sysv != 0;
    g64 ergebnis_größe = plan != 0 ? senker_datentyp_größe(rdt) : 0;

    BIS_SegmentFeld(g32) werte;
    bis_sf_init(&werte);

    g32 ergebnis_platz = SPF_IR_WERT_UNGÜLTIG;
    if (plan == 2)
    {
        ergebnis_platz = senker_emit_alloka(s, ergebnis_größe);
        bis_sf_hinzufügen(s->speicher, &werte, ergebnis_platz);
        z.ganz = 1;
    }

    g32 p_anz = (g32)bis_sf_anzahl(&r->parameter_typen) - versatz;
    for (g32 p = 0; p < p_anz; ++p)
    {
        SEM_datentyp_t* pdt = p < bis_feld_anzahl(r_dt->routine.parameter)
            ? *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.parameter, p)
            : NULL;
        SPF_ir_anweisung_t p_anw = {
            .op = SPF_IR_OP_PARAMETER,
            .typ = bis_sf_wert(&r->parameter_typen, (n64)(p + versatz)),
            .op1 = SPF_IR_WERT_UNGÜLTIG,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = p + versatz,
        };
        g32 w = senker_emit(s, p_anw, true);

        senker_fremd_teile_t teile;
        bis_sf_init(&teile);
        senker_fremd_zerlegen(s, pdt, &z, &teile); // zählt auch bei Skalaren die Register mit

        if (!senker_fremd_ist_wert_schablone(pdt))
        {
            if (senker_variante_ist_nische(pdt))
            {
                w = senker_emit_laden(s, w, SPF_IR_TYP_ZEIGER);
            }
            bis_sf_hinzufügen(s->speicher, &werte, w);
            continue;
        }

        // `w` ist die Adresse der Schablone
        g64 größe = senker_datentyp_größe(pdt);
        g32 basis = w;
        if (sysv && größe % 8 != 0)
        {
            // Das letzte Achtbyte reicht über die Schablone hinaus: aus einer aufgefüllten Kopie lesen
            g64 aufgefüllt = (größe + 7) / 8 * 8;
            basis = senker_emit_alloka(s, aufgefüllt);
            g32 null = senker_konst_ganz(s, SPF_IR_TYP_N64, 0);
            SPF_ir_anweisung_t letztes = {
                .op = SPF_IR_OP_ADRESSE_VERSATZ,
                .typ = SPF_IR_TYP_ZEIGER,
                .op1 = basis,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = aufgefüllt - 8,
            };
            senker_emit_speichern(s, senker_emit(s, letztes, true), null, SPF_IR_TYP_N64);
            senker_emit_kopieren(s, basis, w, größe);
        }
        for (n64 k = 0; k < bis_sf_anzahl(&teile); ++k)
        {
            senker_fremd_teil_t t = bis_sf_wert(&teile, k);
            g32 teil_wert;
            if (t.art == 2)
            {
                teil_wert = senker_emit_alloka(s, größe); // C bekommt einen Zeiger auf eine Kopie
                senker_emit_kopieren(s, teil_wert, w, größe);
            }
            else if (t.art == 3)
            {
                teil_wert = senker_emit_laden(s, w, t.typ);
            }
            else
            {
                g32 adresse = basis;
                if (t.versatz != 0)
                {
                    SPF_ir_anweisung_t v = {
                        .op = SPF_IR_OP_ADRESSE_VERSATZ,
                        .typ = SPF_IR_TYP_ZEIGER,
                        .op1 = basis,
                        .op2 = SPF_IR_WERT_UNGÜLTIG,
                        .ganz_wert = t.versatz,
                    };
                    adresse = senker_emit(s, v, true);
                }
                teil_wert = senker_emit_laden(s, adresse, t.typ);
            }
            bis_sf_hinzufügen(s->speicher, &werte, teil_wert);
        }
    }

    g32 puffer = SPF_IR_WERT_UNGÜLTIG;
    if (plan == 1)
    {
        puffer = senker_emit_alloka(s, 16);
        bis_sf_hinzufügen(s->speicher, &werte, puffer);
    }

    senker_fremd_umgebung_merken(s);
    g32 arg_start = (g32)bis_sf_anzahl(&r->aufruf_argumente);
    g32 anzahl = (g32)bis_sf_anzahl(&werte);
    for (g32 i = 0; i < anzahl; ++i)
    {
        bis_sf_hinzufügen(s->speicher, &r->aufruf_argumente, bis_sf_wert(&werte, (n64)i));
    }
    SPF_ir_anweisung_t aufruf = {
        .op = SPF_IR_OP_AUFRUF,
        .typ = extern_r->rückgabe_typ,
        .op1 = zeiger,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = extern_r->id,
        .arg_start = arg_start,
        .arg_anzahl = anzahl,
    };
    w32 hat_wert = extern_r->rückgabe_typ != SPF_IR_TYP_EINHEIT;
    g32 ergebnis = senker_emit(s, aufruf, hat_wert);

    if (plan == 1)
    {
        ergebnis_platz = senker_emit_alloka(s, ergebnis_größe);
        senker_emit_kopieren(s, ergebnis_platz, puffer, ergebnis_größe);
        senker_emit_rückgabe(s, ergebnis_platz);
        return;
    }
    if (plan == 2)
    {
        senker_emit_rückgabe(s, ergebnis_platz);
        return;
    }
    if (!hat_wert)
    {
        senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
        return;
    }
    senker_emit_rückgabe(s, senker_fremd_ergebnis_prüfen(s, r_dt, name, ergebnis));
}

// Rumpf der Hülle: `Option[*T]` ist im Speicher ein Zeiger, an C geht sein Wert
static void
senker_fremd_hülle_senken(
    SPF_senker_t* s, SPF_ir_routine_t* r, SEM_datentyp_t* r_dt, BIS_text_t name, g32 zeiger, g32 versatz)
{
    SPF_ir_routine_t* extern_r = spf_ir_routine_suchen(s->modul, r->fremd_symbol);
    if (extern_r == NULL || r_dt == NULL || r_dt->art != SPF_DATENTYP_ART_ROUTINE)
    {
        senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
        return;
    }

    if (senker_fremd_hat_wert_schablone(r_dt) && !r_dt->ist_c_variadisch)
    {
        senker_fremd_hülle_wert_senken(s, r, extern_r, r_dt, name, zeiger, versatz);
        return;
    }

    g32 p_anz = (g32)bis_sf_anzahl(&r->parameter_typen) - versatz;
    g32* werte = s->speicher->Anfordern(s->speicher, (g64)(p_anz > 0 ? p_anz : 1) * (g64)sizeof(g32));
    for (g32 p = 0; p < p_anz; ++p)
    {
        SEM_datentyp_t* pdt = p < bis_feld_anzahl(r_dt->routine.parameter)
            ? *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.parameter, p)
            : NULL;
        SPF_ir_anweisung_t p_anw = {
            .op = SPF_IR_OP_PARAMETER,
            .typ = bis_sf_wert(&r->parameter_typen, (n64)(p + versatz)),
            .op1 = SPF_IR_WERT_UNGÜLTIG,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = p + versatz,
        };
        werte[p] = senker_emit(s, p_anw, true);
        if (senker_variante_ist_nische(pdt))
        {
            werte[p] = senker_emit_laden(s, werte[p], SPF_IR_TYP_ZEIGER);
        }
    }

    senker_fremd_umgebung_merken(s);
    g32 arg_start = (g32)bis_sf_anzahl(&r->aufruf_argumente);
    for (g32 p = 0; p < p_anz; ++p)
    {
        bis_sf_hinzufügen(s->speicher, &r->aufruf_argumente, werte[p]);
    }
    SPF_ir_anweisung_t aufruf = {
        .op = SPF_IR_OP_AUFRUF,
        .typ = extern_r->rückgabe_typ,
        .op1 = zeiger,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = extern_r->id,
        .arg_start = arg_start,
        .arg_anzahl = p_anz,
    };
    w32 hat_wert = extern_r->rückgabe_typ != SPF_IR_TYP_EINHEIT;
    g32 ergebnis = senker_emit(s, aufruf, hat_wert);
    if (!hat_wert)
    {
        senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
        return;
    }

    ergebnis = senker_fremd_ergebnis_prüfen(s, r_dt, name, ergebnis);
    senker_emit_rückgabe(s, ergebnis);
}

// Aufruf einer C-variadischen Routine (k/ffi.md 5.3). Er geht direkt an die externe Routine: die Hülle
// kennt die variablen Argumente nicht. Jedes variable Argument wird nach den C-Standardpromotionen
// übergeben; eine Spreizung `..feld` (`[N]T`, nur als letztes) wird in ihre Elemente aufgelöst.
static g32
senker_c_variadischer_aufruf_senken(SPF_senker_t* s, SYN_knoten_t* knoten, SPF_ir_routine_t* hülle, SEM_datentyp_t* r_dt)
{
    SPF_ir_routine_t* extern_r = spf_ir_routine_suchen(s->modul, hülle->fremd_symbol);
    if (extern_r == NULL)
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }

    BIS_feld_t argumente = knoten->ausdruck->aufruf.argumente;
    g32 arg_anzahl = bis_feld_anzahl(argumente);
    g32 fest = bis_feld_anzahl(r_dt->routine.parameter);

    // Obergrenze der IR-Argumente: feste + einzelne + Elemente einer Spreizung
    g64 maximal = arg_anzahl;
    for (g32 i = fest; i < arg_anzahl; ++i)
    {
        SYN_knoten_t* arg = bis_feld_zgr_element(argumente, i);
        if (arg->art == AST_KNOTEN_AUSDRUCK_VARIADISCH && arg->ausdruck->variadisch.ist_spreizung &&
            arg->datentyp != NULL && arg->datentyp->art == SPF_DATENTYP_ART_FELD)
        {
            maximal += arg->datentyp->feld.anzahl;
        }
    }
    g32* werte = s->speicher->Anfordern(s->speicher, (maximal > 0 ? maximal : 1) * (g64)sizeof(g32));
    g32 anzahl = 0;

    for (g32 i = 0; i < fest && i < arg_anzahl; ++i)
    {
        SYN_knoten_t* arg = bis_feld_zgr_element(argumente, i);
        SEM_datentyp_t* pdt = *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.parameter, i);
        g32 w = SPF_IR_WERT_UNGÜLTIG;
        if (senker_ist_rückruf_typ(pdt))
        {
            w = senker_rückruf_argument_senken(s, arg, pdt);
        }
        if (w == SPF_IR_WERT_UNGÜLTIG)
        {
            w = senker_ausdruck_mit_zieltyp_senken(s, arg, pdt);
        }
        if (senker_variante_ist_nische(pdt))
        {
            w = senker_emit_laden(s, w, SPF_IR_TYP_ZEIGER);
        }
        if ((n64)i < bis_sf_anzahl(&extern_r->parameter_typen))
        {
            w = senker_wert_anpassen(s, w, bis_sf_wert(&extern_r->parameter_typen, (n64)i));
        }
        werte[anzahl++] = w;
    }

    for (g32 i = fest; i < arg_anzahl; ++i)
    {
        SYN_knoten_t* arg = bis_feld_zgr_element(argumente, i);
        if (arg->art == AST_KNOTEN_AUSDRUCK_VARIADISCH && arg->ausdruck->variadisch.ist_spreizung)
        {
            SYN_knoten_t* folge = bis_feld_zgr_element(arg->ausdruck->variadisch.elemente, 0);
            SEM_datentyp_t* feld_dt = folge->datentyp;
            if (feld_dt == NULL || feld_dt->art != SPF_DATENTYP_ART_FELD || feld_dt->feld.anzahl < 0)
            {
                continue;
            }
            SEM_datentyp_t* elem_dt = feld_dt->feld.basis;
            g64 elem_größe = senker_datentyp_größe(elem_dt);
            g32 basis_adr = senker_lwert_adresse(s, folge);
            if (basis_adr == SPF_IR_WERT_UNGÜLTIG)
            {
                basis_adr = senker_ausdruck_senken(s, folge); // Aggregat: der Wert ist seine Adresse
            }
            SEM_datentyp_t* konkret = sem_fremd_c_promotion(s->semantik, elem_dt);
            for (g64 k = 0; k < feld_dt->feld.anzahl; ++k)
            {
                SPF_ir_anweisung_t versatz = {
                    .op = SPF_IR_OP_ADRESSE_VERSATZ,
                    .typ = SPF_IR_TYP_ZEIGER,
                    .op1 = basis_adr,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .ganz_wert = k * elem_größe,
                };
                g32 adr = senker_emit(s, versatz, true);
                SPF_ir_typ_e et = senker_variante_ist_nische(elem_dt) ? SPF_IR_TYP_ZEIGER : spf_ir_typ_von_datentyp(elem_dt);
                g32 w = senker_emit_laden(s, adr, et);
                if (!senker_variante_ist_nische(elem_dt))
                {
                    w = senker_wert_anpassen(s, w, spf_ir_typ_von_datentyp(konkret));
                }
                werte[anzahl++] = w;
            }
            continue;
        }

        g32 w = senker_ausdruck_senken(s, arg);
        SEM_datentyp_t* dt = arg->datentyp;
        if (senker_variante_ist_nische(dt))
        {
            w = senker_emit_laden(s, w, SPF_IR_TYP_ZEIGER);
        }
        else
        {
            w = senker_wert_anpassen(s, w, spf_ir_typ_von_datentyp(sem_fremd_c_promotion(s->semantik, dt)));
        }
        werte[anzahl++] = w;
    }

    senker_fremd_umgebung_merken(s);
    g32 arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
    for (g32 i = 0; i < anzahl; ++i)
    {
        bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, werte[i]);
    }
    SPF_ir_anweisung_t aufruf = {
        .op = SPF_IR_OP_AUFRUF,
        .typ = extern_r->rückgabe_typ,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = extern_r->id,
        .arg_start = arg_start,
        .arg_anzahl = anzahl,
    };
    w32 hat_wert = extern_r->rückgabe_typ != SPF_IR_TYP_EINHEIT;
    g32 ergebnis = senker_emit(s, aufruf, hat_wert);
    if (!hat_wert)
    {
        return ergebnis;
    }
    return senker_fremd_ergebnis_prüfen(s, r_dt, hülle->name, ergebnis);
}

// Ruf in den Ersteller (std/ersteller); alle Werte stehen in den Argumenten
static g32
senker_werkbank_ruf(SPF_senker_t* s, g32 ruf, const g32* werte, g32 anzahl, SPF_ir_typ_e typ)
{
    g32 arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
    for (g32 i = 0; i < anzahl; ++i)
    {
        bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, werte[i]);
    }
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_WERKBANK,
        .typ = typ,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = ruf,
        .arg_start = arg_start,
        .arg_anzahl = anzahl,
    };
    s->hat_symbol_rumpf = s->hat_symbol_rumpf || ruf == SPF_WERKBANK_SYMBOL_RUMPF;
    return senker_emit(s, a, typ != SPF_IR_TYP_EINHEIT);
}

// `bank/Abonniere(behandle; zustand)`: die Kennung ist das erste Feld der Werkbank
static g32
senker_werkbank_abonniere(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    SYN_knoten_t* empf = knoten->ausdruck->aufruf.empfänger;
    g32 adr = knoten->ausdruck->aufruf.auto_ref ? senker_lwert_adresse(s, empf) : senker_ausdruck_senken(s, empf);
    if (adr == SPF_IR_WERT_UNGÜLTIG)
    {
        adr = senker_ausdruck_senken(s, empf);
    }
    BIS_feld_t argumente = knoten->ausdruck->aufruf.argumente;
    if (bis_feld_anzahl(argumente) != 2)
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }
    SYN_knoten_t* behandle = bis_feld_zgr_element(argumente, 0);
    SYN_knoten_t* zustand = bis_feld_zgr_element(argumente, 1);
    g32 werte[3];
    werte[0] = senker_emit_laden(s, adr, SPF_IR_TYP_G64);
    werte[1] = senker_ausdruck_mit_zieltyp_senken(s, behandle, behandle->datentyp);
    werte[2] = senker_ausdruck_senken(s, zustand);
    senker_werkbank_ruf(s, SPF_WERKBANK_ABONNIERE, werte, 3, SPF_IR_TYP_EINHEIT);
    return SPF_IR_WERT_UNGÜLTIG;
}

// Rumpf einer `#eingebaut`-Routine: Parameter holen, eine IR-Operation, Ergebnis zurückgeben
// Die umgebung, die ein neuer Faden kopiert: temp_speicherwirt nie vom Erzeuger (eine Arena wäre
// nicht fadensicher), sondern wie beim Programmstart. Gibt die bisherige umgebung zurück.
static g32
senker_faden_umgebung_setzen(SPF_senker_t* s)
{
    SEM_datentyp_t* u_dt = s->semantik != NULL ? s->semantik->umgebung_typ : NULL;
    if (u_dt == NULL)
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }
    g64 größe = senker_datentyp_größe(u_dt);
    g32 alt = senker_umgebung_laden(s);
    g32 neu = senker_emit_alloka(s, größe);
    senker_emit_kopieren(s, neu, alt, größe);

    g32 temp = senker_adresse_versetzen(s, neu, SEM_UMGEBUNG_TEMP_SPEICHERWIRT_VERSATZ);
    if (s->standard_umgebung > 0)
    {
        // Ohne Standardwirt steht dort null
        senker_emit_kopieren(s, temp, senker_adresse_versetzen(
            s, senker_global_adresse(s, s->standard_umgebung - 1), SEM_UMGEBUNG_TEMP_SPEICHERWIRT_VERSATZ), 16);
    }
    else
    {
        SPF_ir_anweisung_t nullen = {
            .op = SPF_IR_OP_NULLEN,
            .typ = SPF_IR_TYP_EINHEIT,
            .op1 = temp,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = 16,
        };
        senker_emit(s, nullen, false);
    }
    senker_umgebung_setzen(s, neu);
    return alt;
}

static void
senker_eingebaut_senken(SPF_senker_t* s, SPF_ir_routine_t* r, g32 eingebaut)
{
    // Der Rumpf hat keinen Quelltext: eine Panik darin nennt keinen Ort statt der Deklaration
    s->ort = (SPF_stelle_t){0};
    if (eingebaut >= SYN_EINGEBAUT_WERKBANK_NEU && eingebaut < SYN_EINGEBAUT_WERKBANK_ABONNIERE)
    {
        if (s->aktuelle_routine_dt != NULL && s->aktuelle_routine_dt->routine.rückgabe != NULL &&
            (eingebaut == SYN_EINGEBAUT_WERKBANK_EREIGNIS_SYMBOL ||
             eingebaut == SYN_EINGEBAUT_WERKBANK_DEKLARATIONEN ||
             eingebaut == SYN_EINGEBAUT_WERKBANK_MODULE ||
             eingebaut == SYN_EINGEBAUT_WERKBANK_KNOTEN_SYMBOL))
        {
            SEM_datentyp_t* rt = s->aktuelle_routine_dt->routine.rückgabe;
            if (rt->art == SPF_DATENTYP_ART_FELD && rt->feld.basis != NULL)
            {
                rt = rt->feld.basis;
            }
            if (rt->art == SPF_DATENTYP_ART_ZEIGER && rt->zeiger.basis != NULL)
            {
                senker_selbst_schema_erfassen(s, rt->zeiger.basis);
            }
        }
        g32 p_anz = (g32)bis_sf_anzahl(&r->parameter_typen);
        g32 parameter[SPF_WERKBANK_MAX_ARGUMENTE];
        for (g32 p = 0; p < p_anz && p < SPF_WERKBANK_MAX_ARGUMENTE; ++p)
        {
            SPF_ir_anweisung_t p_anw = {
                .op = SPF_IR_OP_PARAMETER,
                .typ = bis_sf_wert(&r->parameter_typen, (n64)p),
                .op1 = SPF_IR_WERT_UNGÜLTIG,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = p,
            };
            parameter[p] = senker_emit(s, p_anw, true);
        }
        w32 hat_wert = r->rückgabe_typ != SPF_IR_TYP_EINHEIT;
        g32 ergebnis = senker_werkbank_ruf(
            s, eingebaut - SYN_EINGEBAUT_WERKBANK_NEU, parameter, p_anz, r->rückgabe_typ);
        senker_emit_rückgabe(s, hat_wert ? ergebnis : SPF_IR_WERT_UNGÜLTIG);
        return;
    }
    if (eingebaut >= SYN_EINGEBAUT_BÜNDEL_ALLE)
    {
        // Auch die Methoden der Bündel setzt der Aufruf um (senker_bündel.c)
        senker_emit_rückgabe(s, r->rückgabe_typ == SPF_IR_TYP_EINHEIT
            ? SPF_IR_WERT_UNGÜLTIG : senker_nullwert(s, NULL, r->rückgabe_typ));
        return;
    }
    // Die Routinen der Selbstwahrnehmung und »Abonniere« setzt der Aufruf um; ihr Rumpf läuft nie
    if (eingebaut >= SYN_EINGEBAUT_INFO)
    {
        senker_emit_rückgabe(s, senker_konst_nichts(s));
        return;
    }
    g32 werte[3] = { SPF_IR_WERT_UNGÜLTIG, SPF_IR_WERT_UNGÜLTIG, SPF_IR_WERT_UNGÜLTIG };
    g32 p_anz = (g32)bis_sf_anzahl(&r->parameter_typen);
    for (g32 p = 0; p < p_anz && p < 3; ++p)
    {
        SPF_ir_anweisung_t p_anw = {
            .op = SPF_IR_OP_PARAMETER,
            .typ = bis_sf_wert(&r->parameter_typen, (n64)p),
            .op1 = SPF_IR_WERT_UNGÜLTIG,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = p,
        };
        werte[p] = senker_emit(s, p_anw, true);
    }

    if (eingebaut == SYN_EINGEBAUT_FADEN_ANLEGEN || eingebaut == SYN_EINGEBAUT_FASER_ANLEGEN)
    {
        g32 alt_umg_adr = senker_faden_umgebung_setzen(s);
        SPF_ir_anweisung_t start = {
            .op = eingebaut == SYN_EINGEBAUT_FADEN_ANLEGEN ? SPF_IR_OP_FADEN_STARTEN : SPF_IR_OP_FASER_STARTEN,
            .typ = r->rückgabe_typ,
            .op1 = werte[0],
            .op2 = werte[1],
            .arg_start = (g32)bis_sf_anzahl(&r->aufruf_argumente),
            .arg_anzahl = 1,
        };
        bis_sf_hinzufügen(s->speicher, &r->aufruf_argumente, werte[2]);
        g32 kennung = senker_emit(s, start, true);
        if (alt_umg_adr != SPF_IR_WERT_UNGÜLTIG)
        {
            senker_umgebung_setzen(s, alt_umg_adr);
        }
        senker_emit_rückgabe(s, kennung);
        return;
    }
    if (eingebaut == SYN_EINGEBAUT_PANIK)
    {
        // Anders als »annahme« entfällt das in keinem Modus
        SPF_ir_anweisung_t panik = {
            .op = SPF_IR_OP_PANIK,
            .typ = SPF_IR_TYP_EINHEIT,
            .op1 = werte[0], // Adresse des Text-Verbunds
            .op2 = SPF_IR_WERT_UNGÜLTIG,
        };
        senker_emit(s, panik, false);
        return;
    }
    if (eingebaut == SYN_EINGEBAUT_PANIK_ENDE)
    {
        SPF_ir_anweisung_t ende = {
            .op = SPF_IR_OP_PANIK,
            .typ = SPF_IR_TYP_EINHEIT,
            .op1 = werte[0], // Adresse des Text-Verbunds: die VM nennt ihn ihrem Aufrufer
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_hoch = 1,
        };
        senker_emit(s, ende, false);
        return;
    }
    if (eingebaut == SYN_EINGEBAUT_PROTOKOLL_ZEILE)
    {
        SPF_ir_anweisung_t zeile = {
            .op = SPF_IR_OP_PROTOKOLL_ZEILE,
            .typ = SPF_IR_TYP_EINHEIT,
            .op1 = werte[0],
            .op2 = werte[1],
        };
        senker_emit(s, zeile, false);
        senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
        return;
    }
    if (eingebaut == SYN_EINGEBAUT_LECK_MELDEN)
    {
        SPF_ir_anweisung_t melden = {
            .op = SPF_IR_OP_LECK_MELDEN,
            .typ = SPF_IR_TYP_EINHEIT,
            .op1 = werte[0],
            .op2 = werte[1],
        };
        senker_emit(s, melden, false);
        senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
        return;
    }
    if (eingebaut == SYN_EINGEBAUT_FADEN_ABWARTEN || eingebaut == SYN_EINGEBAUT_FADEN_LOSLÖSEN)
    {
        SPF_ir_anweisung_t warten = {
            .op = eingebaut == SYN_EINGEBAUT_FADEN_ABWARTEN ? SPF_IR_OP_FADEN_WARTEN : SPF_IR_OP_FADEN_LOSLÖSEN,
            .typ = SPF_IR_TYP_EINHEIT,
            .op1 = werte[0],
            .op2 = SPF_IR_WERT_UNGÜLTIG,
        };
        senker_emit(s, warten, false);
        senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
        return;
    }
    if (eingebaut == SYN_EINGEBAUT_FASERN_IM_PROGRAMM)
    {
        senker_emit_rückgabe(s, senker_konst_bool(s, s->hat_fasern));
        return;
    }
    if (eingebaut == SYN_EINGEBAUT_ADRESSE_WARTEN)
    {
        SPF_ir_anweisung_t warten = {
            .op = SPF_IR_OP_ADRESSE_WARTEN,
            .typ = r->rückgabe_typ,
            .op1 = werte[0],
            .op2 = werte[1],
            .arg_start = (g32)bis_sf_anzahl(&r->aufruf_argumente),
            .arg_anzahl = 1,
        };
        bis_sf_hinzufügen(s->speicher, &r->aufruf_argumente, werte[2]);
        senker_emit_rückgabe(s, senker_emit(s, warten, true));
        return;
    }
    if (eingebaut == SYN_EINGEBAUT_FASER_DIENST)
    {
        SPF_ir_anweisung_t dienst = {
            .op = SPF_IR_OP_FASER_DIENST,
            .typ = r->rückgabe_typ,
            .op1 = werte[0],
            .op2 = werte[1],
        };
        senker_emit_rückgabe(s, senker_emit(s, dienst, true));
        return;
    }
    if (eingebaut == SYN_EINGEBAUT_ADRESSE_WECKEN || eingebaut == SYN_EINGEBAUT_FASER_NACHGEBEN)
    {
        SPF_ir_anweisung_t wecken = {
            .op = eingebaut == SYN_EINGEBAUT_ADRESSE_WECKEN ? SPF_IR_OP_ADRESSE_WECKEN : SPF_IR_OP_FASER_NACHGEBEN,
            .typ = SPF_IR_TYP_EINHEIT,
            .op1 = werte[0],
            .op2 = werte[1],
        };
        senker_emit(s, wecken, false);
        senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
        return;
    }
    if (eingebaut == SYN_EINGEBAUT_SPEICHER_KOPIEREN ||
        eingebaut == SYN_EINGEBAUT_SPEICHER_VERSCHIEBEN)
    {
        SPF_ir_anweisung_t kop = {
            .op = SPF_IR_OP_SPEICHER_KOPIEREN,
            .typ = SPF_IR_TYP_EINHEIT,
            .op1 = werte[0],
            .op2 = werte[1],
            .arg_start = (g32)bis_sf_anzahl(&r->aufruf_argumente),
            .arg_anzahl = 1,
        };
        bis_sf_hinzufügen(s->speicher, &r->aufruf_argumente, werte[2]);
        senker_emit(s, kop, false);
        senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
        return;
    }
    if (eingebaut == SYN_EINGEBAUT_SPEICHER_SETZEN)
    {
        SPF_ir_anweisung_t setzen = {
            .op = SPF_IR_OP_SPEICHER_SETZEN,
            .typ = SPF_IR_TYP_EINHEIT,
            .op1 = werte[0],
            .op2 = werte[1],
            .arg_start = (g32)bis_sf_anzahl(&r->aufruf_argumente),
            .arg_anzahl = 1,
        };
        bis_sf_hinzufügen(s->speicher, &r->aufruf_argumente, werte[2]);
        senker_emit(s, setzen, false);
        senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
        return;
    }
    if (eingebaut == SYN_EINGEBAUT_PROGRAMM_ARGUMENTE || eingebaut == SYN_EINGEBAUT_STAPEL_LESEN)
    {
        SPF_ir_anweisung_t argumente = {
            .op = eingebaut == SYN_EINGEBAUT_STAPEL_LESEN ? SPF_IR_OP_STAPELVERLAUF : SPF_IR_OP_PROGRAMM_ARGUMENTE,
            .typ = r->rückgabe_typ,
            .op1 = werte[0],
            .op2 = werte[1],
        };
        g32 ergebnis = senker_emit(s, argumente, true);
        senker_emit_rückgabe(s, ergebnis);
        return;
    }
    if (eingebaut == SYN_EINGEBAUT_BIT_XODER || (eingebaut >= SYN_EINGEBAUT_WURZEL && eingebaut <= SYN_EINGEBAUT_POTENZ))
    {
        w32 ist_xoder = eingebaut == SYN_EINGEBAUT_BIT_XODER;
        SPF_ir_anweisung_t rechnung = {
            .op = ist_xoder ? SPF_IR_OP_BIT_XOR : SPF_IR_OP_MATHE,
            .typ = r->rückgabe_typ,
            .op1 = werte[0],
            .op2 = werte[1],
            .ganz_wert = ist_xoder ? 0 : eingebaut - SYN_EINGEBAUT_WURZEL,
        };
        g32 ergebnis = senker_emit(s, rechnung, true);
        senker_emit_rückgabe(s, ergebnis);
        return;
    }
    if (eingebaut == SYN_EINGEBAUT_MISCHE)
    {
        SPF_ir_anweisung_t abstand = { .op = SPF_IR_OP_SUB, .typ = r->rückgabe_typ, .op1 = werte[1], .op2 = werte[0] };
        SPF_ir_anweisung_t anteil = { .op = SPF_IR_OP_MUL, .typ = r->rückgabe_typ,
            .op1 = senker_emit(s, abstand, true), .op2 = werte[2] };
        SPF_ir_anweisung_t summe = { .op = SPF_IR_OP_ADD, .typ = r->rückgabe_typ,
            .op1 = werte[0], .op2 = senker_emit(s, anteil, true) };
        senker_emit_rückgabe(s, senker_emit(s, summe, true));
        return;
    }
    if (eingebaut == SYN_EINGEBAUT_SPEICHER_VERGLEICHEN)
    {
        SPF_ir_anweisung_t vgl = {
            .op = SPF_IR_OP_SPEICHER_VERGLEICHEN,
            .typ = r->rückgabe_typ,
            .op1 = werte[0],
            .op2 = werte[1],
            .arg_start = (g32)bis_sf_anzahl(&r->aufruf_argumente),
            .arg_anzahl = 1,
        };
        bis_sf_hinzufügen(s->speicher, &r->aufruf_argumente, werte[2]);
        g32 ergebnis = senker_emit(s, vgl, true);
        senker_emit_rückgabe(s, ergebnis);
        return;
    }

    static const SPF_ir_op_e ops[] = {
        [SYN_EINGEBAUT_LADEN] = SPF_IR_OP_ATOMAR_LADEN,
        [SYN_EINGEBAUT_SPEICHERN] = SPF_IR_OP_ATOMAR_SPEICHERN,
        [SYN_EINGEBAUT_ADDIEREN] = SPF_IR_OP_ATOMAR_ADDIEREN,
        [SYN_EINGEBAUT_TAUSCHEN] = SPF_IR_OP_ATOMAR_TAUSCHEN,
        [SYN_EINGEBAUT_TAUSCHEN_WENN] = SPF_IR_OP_ATOMAR_TAUSCHEN_WENN,
    };
    w32 speichern = eingebaut == SYN_EINGEBAUT_SPEICHERN;
    SPF_ir_anweisung_t anw = {
        .op = ops[eingebaut],
        .typ = speichern ? bis_sf_wert(&r->parameter_typen, 1) : r->rückgabe_typ,
        .op1 = werte[0],
        .op2 = werte[1],
    };
    if (eingebaut == SYN_EINGEBAUT_TAUSCHEN_WENN)
    {
        anw.arg_start = (g32)bis_sf_anzahl(&r->aufruf_argumente);
        anw.arg_anzahl = 1;
        bis_sf_hinzufügen(s->speicher, &r->aufruf_argumente, werte[2]);
    }
    g32 ergebnis = senker_emit(s, anw, !speichern);
    senker_emit_rückgabe(s, speichern ? SPF_IR_WERT_UNGÜLTIG : ergebnis);
}

static void
senker_globale_registrieren(SPF_senker_t* s, BIS_text_t modul, SEM_symbol_t* sym, BIS_text_t name, SEM_datentyp_t* dt)
{
    if (sym != NULL && senker_modul_symbol_suchen(s, sym, bis_text("")) != NULL)
    {
        return;
    }

    SPF_ir_typ_e t = spf_ir_typ_von_datentyp(dt);
    if (t == SPF_IR_TYP_EINHEIT) t = SPF_IR_TYP_G32;
    g64 größe = senker_datentyp_größe(dt);
    g64 ausr = (dt != NULL && dt->ausrichtung > 0) ? dt->ausrichtung : 8;

    SPF_ir_global_t* g = spf_ir_global_hinzufügen(s->speicher, s->modul, name, t, größe, ausr);
    g->datentyp = dt;
    g->modul = modul;
    SPF_senker_symbol_eintrag_t eintrag = {
        .symbol = sym,
        .name = name,
        .wert_id = SPF_IR_WERT_UNGÜLTIG,
        .global_id = g->id,
        .routine_id = SPF_IR_ROUTINE_UNGÜLTIG,
        .datentyp = dt,
    };
    senker_modul_symbol_hinzufügen(s, eintrag);
}

// `a; b |= F().` auf Dateiebene
static w32
senker_ist_globale_bindung(const SYN_knoten_t* anw)
{
    return anw != NULL && anw->art == AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG &&
        anw->anweisung->mehrfach_bindung.ist_global;
}

static void
senker_asb_deklarationen_registrieren(SPF_senker_t* s, SYN_asb_t* asb, BIS_text_t modul_präfix)
{
    if (asb == NULL)
    {
        return;
    }

    g32 anz = bis_feld_anzahl(asb->anweisungen);
    for (g32 i = 0; i < anz; ++i)
    {
        SYN_knoten_t* anw = bis_feld_zgr_element(asb->anweisungen, i);
        if (senker_ist_globale_bindung(anw))
        {
            BIS_feld_t ziele = anw->anweisung->mehrfach_bindung.ziele;
            for (g32 z = 0; z < bis_feld_anzahl(ziele); ++z)
            {
                SYN_bindung_ziel_t* ziel = bis_feld_zgr_element(ziele, z);
                if (ziel->symbol != NULL)
                {
                    senker_globale_registrieren(s, modul_präfix, ziel->symbol, ziel->name, ziel->symbol->datentyp);
                }
            }
            continue;
        }
        if (anw == NULL || anw->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }

        SYN_knoten_t* dekl = anw->anweisung->deklaration.deklaration;
        if (dekl == NULL || dekl->deklaration == NULL)
        {
            continue;
        }
        // Die Marke von std/grafik/hlsl.sss
        if (dekl->art == AST_KNOTEN_DEKLARATION_SCHABLONE && bis_feld_anzahl(dekl->deklaration->namen) > 0)
        {
            SYN_knoten_t* namensknoten = bis_feld_zgr_element(dekl->deklaration->namen, 0);
            if (bis_text_ist_gleich(SynAusdr_Text(namensknoten).wert, bis_text("HlslÜbersetzung")) &&
                spf_syn_pfad_ist_mitgeliefert(spf_stelle_datei(&dekl->spanne.von)))
            {
                s->hlsl_aktiv = true;
            }
        }

        if (dekl->art == AST_KNOTEN_DEKLARATION_ROUTINE)
        {
            // Generische Routinen-Vorlagen werden erst ueber monomorph_routinen registriert
            if (bis_feld_anzahl(dekl->deklaration->generik_parameter) > 0)
            {
                continue;
            }
            SYN_knoten_t* name_knoten = bis_feld_zgr_element(dekl->deklaration->namen, 0);
            BIS_text_t kurz_name = SynAusdr_Text(name_knoten).wert;
            SEM_symbol_t* sym = name_knoten->symbol != NULL ? name_knoten->symbol : dekl->symbol;

            // Pruefe ob genau diese Routine-Deklaration bereits registriert wurde
            if (sym != NULL && senker_modul_symbol_suchen(s, sym, bis_text("")) != NULL)
            {
                continue;
            }

            // Gleiche C-Namen in zwei Bereichen brauchen verschiedene IR-Namen
            BIS_text_t voll_name = kurz_name;
            if (sym != NULL && sym->ist_überladen && sym->datentyp != NULL)
            {
                // Überladene Routinen unterscheiden sich im IR durch ihre Parametertypen (sss-59j)
                voll_name = sem_texte_verbinden(s->speicher, kurz_name,
                    sem_überladung_parameter_text(s->speicher, sym->datentyp));
            }
            if (dekl->deklaration->ist_fremd_bereich)
            {
                BIS_text_t bereich = dekl->deklaration->fremd_bibliothek;
                g64 ges = bereich.größe + 2 + kurz_name.größe;
                char* buf = (char*)s->speicher->Anfordern(s->speicher, ges + 1);
                snprintf(buf, (size_t)ges + 1, "%.*s::%.*s",
                    (int)bereich.größe, bereich.daten, (int)kurz_name.größe, kurz_name.daten);
                voll_name = bis_text(buf);
            }
            if (modul_präfix.daten != NULL && modul_präfix.größe > 0)
            {
                g64 ges = modul_präfix.größe + 2 + voll_name.größe;
                char* buf = (char*)s->speicher->Anfordern(s->speicher, ges + 1);
                memcpy(buf, modul_präfix.daten, (size_t)modul_präfix.größe);
                buf[modul_präfix.größe] = ':';
                buf[modul_präfix.größe + 1] = ':';
                memcpy(buf + modul_präfix.größe + 2, voll_name.daten, (size_t)voll_name.größe);
                buf[ges] = '\0';
                voll_name = bis_text(buf);
            }

            SEM_datentyp_t* r_dt = (sym != NULL && sym->datentyp != NULL) ? sym->datentyp : dekl->datentyp;
            SPF_ir_typ_e rückgabe = SPF_IR_TYP_EINHEIT;
            if (r_dt != NULL && r_dt->art == SPF_DATENTYP_ART_ROUTINE && r_dt->routine.rückgabe != NULL)
            {
                rückgabe = spf_ir_typ_von_datentyp(r_dt->routine.rückgabe);
            }

            SPF_ir_routine_t* r = spf_ir_routine_hinzufügen(s->speicher, s->modul, voll_name, rückgabe);
            if (r_dt != NULL && r_dt->art == SPF_DATENTYP_ART_ROUTINE)
            {
                r->rückgabe_bytes = senker_rückgabe_bytes(r_dt, r_dt->routine.rückgabe);
                r->rückgabe_ist_nische = senker_variante_ist_nische(r_dt->routine.rückgabe);
            }

            if (r_dt != NULL && r_dt->art == SPF_DATENTYP_ART_ROUTINE)
            {
                g32 r_anz = bis_feld_anzahl(r_dt->routine.rückgaben);
                for (g32 k = 0; k < r_anz; ++k)
                {
                    SEM_datentyp_t* r_elem = *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.rückgaben, k);
                    SPF_ir_typ_e rt = spf_ir_typ_von_datentyp(r_elem);
                    bis_sf_hinzufügen(s->speicher, &r->rückgabe_typen, rt);
                }
            }

            SYN_knoten_t* r_ausdruck = dekl->deklaration->routine.ausdruck;
            if (r_ausdruck != NULL && r_ausdruck->ausdruck != NULL)
            {
                BIS_feld_t params = r_ausdruck->ausdruck->routine.parameter;
                g32 p_anz = bis_feld_anzahl(params);
                for (g32 p = 0; p < p_anz; ++p)
                {
                    SYN_knoten_t* pk = bis_feld_zgr_element(params, p);
                    if (syn_parameter_ist_c_variadisch(pk)) continue; // 'name | ...': kein IR-Parameter
                    SYN_knoten_t* pn = bis_feld_zgr_element(pk->deklaration->namen, 0);
                    BIS_text_t pname = SynAusdr_Text(pn).wert;
                    SEM_datentyp_t* pdt = (pk->symbol != NULL && pk->symbol->datentyp != NULL)
                        ? pk->symbol->datentyp
                        : pk->datentyp;
                    SPF_ir_typ_e pt = spf_ir_typ_von_datentyp(pdt);
                    if (pt == SPF_IR_TYP_EINHEIT) pt = SPF_IR_TYP_G32;
                    bis_sf_hinzufügen(s->speicher, &r->parameter_typen, pt);
                    bis_sf_hinzufügen(s->speicher, &r->parameter_namen, pname);
                    bis_sf_hinzufügen(s->speicher, &r->parameter_nische, senker_variante_ist_nische(pdt));
                }
            }

            SPF_senker_symbol_eintrag_t eintrag = {
                .symbol = sym,
                .name = voll_name,
                .wert_id = SPF_IR_WERT_UNGÜLTIG,
                .global_id = -1,
                .routine_id = r->id,
                .datentyp = r_dt,
            };
            senker_modul_symbol_hinzufügen(s, eintrag);

            if (bis_text_ist_gleich(SynAusdr_Text(name_knoten).wert, bis_text("StandardWirtAbschluss")) &&
                spf_syn_pfad_ist_mitgeliefert(spf_stelle_datei(&dekl->spanne.von)))
            {
                s->abschluss_routine = r->id + 1;
            }

            // Nicht FaserAnlegen: Das ist generisch und entsteht erst mit der ersten Ausprägung
            if (bis_text_ist_gleich(kurz_name, bis_text("FaserNachgeben")) &&
                spf_syn_pfad_ist_mitgeliefert(spf_stelle_datei(&dekl->spanne.von)))
            {
#if !defined(__wasm__) // im Erkunder lässt sich keine Faser starten; dort bleiben die Sperren und `Schlafen`, wie sie sind
                s->hat_fasern = true;
#endif
            }

            if (senker_selbst_ist_aufruf(kurz_name) && spf_syn_pfad_ist_mitgeliefert(spf_stelle_datei(&dekl->spanne.von)))
            {
                senker_selbst_aufruf_merken(s, kurz_name, spf_stelle_datei(&dekl->spanne.von), r->id, r_dt);
            }

            if ((bis_text_ist_gleich(kurz_name, bis_text("Panik")) ||
                 bis_text_ist_gleich(kurz_name, bis_text("PanikMelden")) ||
                 bis_text_ist_gleich(kurz_name, bis_text("PanikGrundMelden")) ||
                 bis_text_ist_gleich(kurz_name, bis_text("Stapelverlauf"))) &&
                spf_syn_pfad_ist_mitgeliefert(spf_stelle_datei(&dekl->spanne.von)))
            {
                if (bis_text_ist_gleich(kurz_name, bis_text("Panik")))
                {
                    s->panik_builtin = r->id + 1;
                }
                else if (bis_text_ist_gleich(kurz_name, bis_text("PanikMelden")))
                {
                    s->panik_melden = r->id + 1;
                }
                else if (bis_text_ist_gleich(kurz_name, bis_text("PanikGrundMelden")))
                {
                    s->panik_grund_melden = r->id + 1;
                }
                else
                {
                    s->stapelverlauf = r->id + 1;
                }
            }

            if (modul_präfix.größe == 0 && bis_text_ist_gleich(voll_name, bis_text("Ausführen")))
            {
                s->modul->haupt_routine_id = r->id;
            }

            if (modul_präfix.größe == 0 && r_ausdruck != NULL && r_ausdruck->ausdruck != NULL &&
                r_ausdruck->ausdruck->routine.ist_export)
            {
                r->ist_export = true;
                r->export_symbol = r_ausdruck->ausdruck->routine.export_name.größe > 0
                    ? r_ausdruck->ausdruck->routine.export_name
                    : kurz_name;
                r->export_spanne = r_ausdruck->ausdruck->routine.export_spanne;
            }

            if (dekl->deklaration->ist_fremd)
            {
                senker_fremd_anlegen(s, r, dekl);
            }
        }
        else if (dekl->art == AST_KNOTEN_DEKLARATION_VARIABLE)
        {
            BIS_feld_t namen = dekl->deklaration->namen;
            g32 n_anz = bis_feld_anzahl(namen);
            for (g32 n = 0; n < n_anz; ++n)
            {
                SYN_knoten_t* nk = bis_feld_zgr_element(namen, n);
                BIS_text_t name = SynAusdr_Text(nk).wert;
                SEM_symbol_t* sym = nk->symbol != NULL ? nk->symbol : dekl->symbol;
                SEM_datentyp_t* dt = (sym != NULL && sym->datentyp != NULL) ? sym->datentyp : dekl->datentyp;
                senker_globale_registrieren(s, modul_präfix, sym, name, dt);
            }
        }
    }
}

static SPF_ir_routine_t*
senker_einzel_routine_registrieren(SPF_senker_t* s, SEM_symbol_t* sym, BIS_text_t voll_name, SEM_datentyp_t* r_dt, SYN_knoten_t* dekl)
{
    if (sym != NULL && senker_modul_symbol_suchen(s, sym, bis_text("")) != NULL)
    {
        SPF_senker_symbol_eintrag_t* e = senker_modul_symbol_suchen(s, sym, bis_text(""));
        return (e != NULL && e->routine_id != SPF_IR_ROUTINE_UNGÜLTIG)
            ? bis_sf_element(&s->modul->routinen, (n64)e->routine_id)
            : NULL;
    }

    SPF_ir_typ_e rückgabe = SPF_IR_TYP_EINHEIT;
    if (r_dt != NULL && r_dt->art == SPF_DATENTYP_ART_ROUTINE && r_dt->routine.rückgabe != NULL)
    {
        rückgabe = spf_ir_typ_von_datentyp(r_dt->routine.rückgabe);
    }

    SPF_ir_routine_t* r = spf_ir_routine_hinzufügen(s->speicher, s->modul, voll_name, rückgabe);
    if (r_dt != NULL && r_dt->art == SPF_DATENTYP_ART_ROUTINE)
    {
        r->rückgabe_bytes = senker_rückgabe_bytes(r_dt, r_dt->routine.rückgabe);
        r->rückgabe_ist_nische = senker_variante_ist_nische(r_dt->routine.rückgabe);
        g32 r_anz = bis_feld_anzahl(r_dt->routine.rückgaben);
        for (g32 k = 0; k < r_anz; ++k)
        {
            SEM_datentyp_t* r_elem = *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.rückgaben, k);
            bis_sf_hinzufügen(s->speicher, &r->rückgabe_typen, spf_ir_typ_von_datentyp(r_elem));
        }
    }

    SYN_knoten_t* r_ausdruck = (dekl != NULL && dekl->deklaration != NULL) ? dekl->deklaration->routine.ausdruck : NULL;
    if (r_ausdruck != NULL && r_ausdruck->ausdruck != NULL)
    {
        BIS_feld_t params = r_ausdruck->ausdruck->routine.parameter;
        g32 p_anz = bis_feld_anzahl(params);
        for (g32 p = 0; p < p_anz; ++p)
        {
            SYN_knoten_t* pk = bis_feld_zgr_element(params, p);
            if (syn_parameter_ist_c_variadisch(pk)) continue; // 'name | ...': kein IR-Parameter
            SYN_knoten_t* pn = bis_feld_zgr_element(pk->deklaration->namen, 0);
            BIS_text_t pname = SynAusdr_Text(pn).wert;
            SEM_datentyp_t* pdt = (pk->symbol != NULL && pk->symbol->datentyp != NULL)
                ? pk->symbol->datentyp : pk->datentyp;
            SPF_ir_typ_e pt = spf_ir_typ_von_datentyp(pdt);
            if (pt == SPF_IR_TYP_EINHEIT) pt = SPF_IR_TYP_G32;
            bis_sf_hinzufügen(s->speicher, &r->parameter_typen, pt);
            bis_sf_hinzufügen(s->speicher, &r->parameter_namen, pname);
            bis_sf_hinzufügen(s->speicher, &r->parameter_nische, senker_variante_ist_nische(pdt));
        }
    }

    SPF_senker_symbol_eintrag_t eintrag = {
        .symbol = sym,
        .name = voll_name,
        .wert_id = SPF_IR_WERT_UNGÜLTIG,
        .global_id = -1,
        .routine_id = r->id,
        .datentyp = r_dt,
    };
    senker_modul_symbol_hinzufügen(s, eintrag);
    return r;
}

// Methode eines Typs, der einem Modul übergeben wurde, im Teilprogramm einer Bedingung oder Konstanten
// dieses Moduls: ihr Rumpf ist dort noch nicht geprüft (semantik_import.c, bedingt_geber.c)
static void
senker_ohne_rumpf_senken(SPF_senker_t* s, SPF_ir_routine_t* r, SEM_datentyp_t* r_dt, const char* meldung)
{
    if (bis_sf_anzahl(&r->blöcke) > 0)
    {
        return;
    }
    s->aktuelle_routine = r;
    s->aktuelle_routine_dt = r_dt;
    bis_sf_leeren(&s->lokale_symbole);
    s->aktueller_block = spf_ir_block_hinzufügen(s->speicher, r, bis_text("einstieg"))->id;
    senker_emit_panik(s, meldung);
    if (!senker_block_abgeschlossen(s))
    {
        senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
    }
}

static void
senker_einzel_routine_rumpf_senken(SPF_senker_t* s, SPF_ir_routine_t* r, SEM_datentyp_t* r_dt, SYN_knoten_t* dekl)
{
    if (r == NULL || dekl == NULL || bis_sf_anzahl(&r->blöcke) > 0)
    {
        return;
    }
    const SYN_knoten_t* ohne = dekl->deklaration->routine.ausdruck;
    if (ohne != NULL && ohne->ausdruck != NULL && ohne->ausdruck->routine.ohne_rumpf.größe > 0)
    {
        senker_ohne_rumpf_senken(s, r, r_dt, ohne->ausdruck->routine.ohne_rumpf.daten);
        return;
    }

    senker_hlsl_routine_merken(s, r->id, dekl, r_dt);
    s->aktuelle_routine = r;
    s->aktuelle_routine_dt = r_dt;
    bis_sf_leeren(&s->lokale_symbole);
    bis_sf_leeren(&s->schleifen);
    bis_sf_leeren(&s->final_stapel);
    bis_sf_leeren(&s->markierungen);
    s->final_aktiv = false;

    SPF_ir_block_t* einstieg = spf_ir_block_hinzufügen(s->speicher, r, bis_text("einstieg"));
    s->aktueller_block = einstieg->id;
    senker_routine_beginnen(s, dekl);

    SYN_knoten_t* r_ausdruck = dekl->deklaration->routine.ausdruck;
    if (r_ausdruck != NULL && r_ausdruck->ausdruck != NULL &&
        r_ausdruck->ausdruck->routine.eingebaut != SYN_EINGEBAUT_KEINE)
    {
        senker_eingebaut_senken(s, r, r_ausdruck->ausdruck->routine.eingebaut);
        return;
    }
    if (r_ausdruck != NULL && r_ausdruck->ausdruck != NULL)
    {
        BIS_feld_t params = r_ausdruck->ausdruck->routine.parameter;
        g32 p_anz = bis_feld_anzahl(params);
        for (g32 p = 0; p < p_anz; ++p)
        {
            SYN_knoten_t* pk = bis_feld_zgr_element(params, p);
            if (syn_parameter_ist_c_variadisch(pk)) continue; // 'name | ...': kein IR-Parameter
            SYN_knoten_t* pn = bis_feld_zgr_element(pk->deklaration->namen, 0);
            BIS_text_t pname = SynAusdr_Text(pn).wert;
            SEM_symbol_t* psym = pk->symbol != NULL ? pk->symbol : pn->symbol;
            SEM_datentyp_t* pdt = (psym != NULL && psym->datentyp != NULL) ? psym->datentyp : pk->datentyp;
            SPF_ir_typ_e pt = bis_sf_wert(&r->parameter_typen, (n64)p);

            SPF_ir_anweisung_t p_anw = {
                .op = SPF_IR_OP_PARAMETER,
                .typ = pt,
                .op1 = SPF_IR_WERT_UNGÜLTIG,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = p,
            };
            g32 p_wert = senker_emit(s, p_anw, true);

            g32 slot = SPF_IR_WERT_UNGÜLTIG;
            if (senker_ist_aggregat(pdt))
            {
                g64 agr_größe = senker_datentyp_größe(pdt);
                slot = senker_emit_alloka(s, agr_größe);
                senker_emit_kopieren(s, slot, p_wert, agr_größe);
            }
            else
            {
                slot = senker_emit_alloka(s, spf_ir_typ_byte_größe(pt));
                senker_emit_speichern(s, slot, p_wert, pt);
            }

            SPF_senker_symbol_eintrag_t pe = {
                .symbol = psym,
                .name = pname,
                .wert_id = slot,
                .global_id = -1,
                .routine_id = SPF_IR_ROUTINE_UNGÜLTIG,
                .datentyp = pdt,
            };
            senker_lokal_eintragen(s, pe, true);
        }

        senker_eingeprägte_senken(s, r_ausdruck);
        senker_prozessor_prüfen(s);
        if (r_ausdruck->ausdruck->routine.rumpf != NULL)
        {
            senker_anweisung_senken(s, r_ausdruck->ausdruck->routine.rumpf);
            senker_ort_ans_ende_setzen(s, r_ausdruck->ausdruck->routine.rumpf);
        }
    }

    if (!senker_block_abgeschlossen(s))
    {
        senker_rückgabe_ende(s);
    }
    senker_lokale_verlassen(s, 0, dekl);

    n64 b_anz = bis_sf_anzahl(&r->blöcke);
    for (n64 bi = 0; bi < b_anz; ++bi)
    {
        SPF_ir_block_t* blk = bis_sf_element(&r->blöcke, bi);
        if (!blk->abgeschlossen)
        {
            s->aktueller_block = blk->id;
            senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
        }
    }
}

static void
senker_impls_und_generiks_registrieren(SPF_senker_t* s)
{
    if (s->semantik == NULL) return;

    // 1. Alle konkreten impl-Methoden registrieren
    n64 imp_anz = bis_sf_anzahl(&s->semantik->impls);
    for (n64 i = 0; i < imp_anz; ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&s->semantik->impls, i);
        if (imp->ist_generisch_vorlage || senker_impl_ist_offen(imp)) continue;
        for (n64 m = 0; m < bis_sf_anzahl(&imp->methoden); ++m)
        {
            SEM_impl_methode_t* me = bis_sf_element(&imp->methoden, m);
            if (me->symbol->datentyp->ist_generisch_vorlage) continue; // ihre Ausprägungen folgen in 2.
            senker_einzel_routine_registrieren(s, me->symbol, me->ir_name, me->symbol->datentyp, me->deklaration);
        }
    }

    // 2. Alle monomorphisierten generischen Routinen registrieren
    n64 mono_anz = bis_sf_anzahl(&s->semantik->monomorph_routinen);
    for (n64 i = 0; i < mono_anz; ++i)
    {
        SEM_monomorph_routine_t* mr = bis_sf_element(&s->semantik->monomorph_routinen, i);
        if (mr->verworfen) continue;
        senker_einzel_routine_registrieren(s, mr->symbol, mr->schlüssel, mr->datentyp, mr->deklaration);
    }

    // 3. VTables fuer alle objektsicheren Vertrags-impls erzeugen
    for (n64 i = 0; i < imp_anz; ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&s->semantik->impls, i);
        if (imp->ist_generisch_vorlage || senker_impl_ist_offen(imp) || imp->vertrag_typ == NULL || imp->ziel_typ == NULL) continue;
        if (!imp->vertrag_typ->vertrag.ist_objektsicher) continue;

        BIS_text_t vt_name = bis_text("");
        if (senker_vtable_suchen(s, imp->ziel_typ, imp->vertrag_typ, &vt_name) != NULL) continue;
        SPF_ir_vtable_t* vt = spf_ir_vtable_hinzufügen(s->speicher, s->modul, vt_name);
        vt->typ = imp->ziel_typ;
        vt->vertrag = imp->vertrag_typ;

        g32 vm_anz = bis_feld_anzahl(imp->vertrag_typ->vertrag.methoden);
        for (g32 k = 0; k < vm_anz; ++k)
        {
            SEM_datentyp_vertrag_methode_t* vm = bis_feld_zgr_element(imp->vertrag_typ->vertrag.methoden, k);
            g32 rid = 0;
            for (n64 m = 0; m < bis_sf_anzahl(&imp->methoden); ++m)
            {
                SEM_impl_methode_t* me = bis_sf_element(&imp->methoden, m);
                if (bis_text_ist_gleich(me->name, vm->name))
                {
                    SPF_senker_symbol_eintrag_t* e = senker_modul_symbol_suchen(s, me->symbol, me->ir_name);
                    if (e != NULL && e->routine_id != SPF_IR_ROUTINE_UNGÜLTIG) rid = e->routine_id;
                    break;
                }
            }
            bis_sf_hinzufügen(s->speicher, &vt->methoden_ids, rid);
        }
    }

    // 4. Verweise auf die Tabellen der Oberverträge: jetzt gibt es alle
    for (n64 i = 0; i < bis_sf_anzahl(&s->modul->vtables); ++i)
    {
        SPF_ir_vtable_t* vt = bis_sf_element(&s->modul->vtables, i);
        BIS_feld_t ober = vt->vertrag->vertrag.ober_tabellen;
        for (g32 k = (g32)bis_sf_anzahl(&vt->ober_ids); k < bis_feld_anzahl(ober); ++k)
        {
            SPF_ir_vtable_t* ob = senker_vtable_suchen(
                s, vt->typ, *(SEM_datentyp_t**)bis_feld_zgr_element(ober, k), NULL);
            bis_sf_hinzufügen(s->speicher, &vt->ober_ids, ob != NULL ? ob->id : -1);
        }
    }
}

// Mit Abonnenten (Werkbank) zählt die Zeit je Routine für »RoutineErzeugt«
static void
senker_einzel_routine_gemessen_senken(SPF_senker_t* s, SPF_ir_routine_t* r, SEM_datentyp_t* r_dt, SYN_knoten_t* dekl)
{
    if (!spf_schöpfer_hat_empfänger(s->schöpfer))
    {
        senker_einzel_routine_rumpf_senken(s, r, r_dt, dekl);
        return;
    }
    n64 anfang = spf_schöpfer_zeit_ns(s->schöpfer);
    senker_einzel_routine_rumpf_senken(s, r, r_dt, dekl);
    r->senken_ns += spf_schöpfer_zeit_ns(s->schöpfer) - anfang;
}

static void
senker_impls_und_generiks_senken(SPF_senker_t* s)
{
    if (s->semantik == NULL) return;

    n64 imp_anz = bis_sf_anzahl(&s->semantik->impls);
    for (n64 i = 0; i < imp_anz; ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&s->semantik->impls, i);
        if (imp->ist_generisch_vorlage || senker_impl_ist_offen(imp)) continue;
        for (n64 m = 0; m < bis_sf_anzahl(&imp->methoden); ++m)
        {
            SEM_impl_methode_t* me = bis_sf_element(&imp->methoden, m);
            // Unter ihrem Namen kann eine Überladung aus einem anderen `impl` stehen
            if (me->symbol->datentyp->ist_generisch_vorlage) continue;
            SPF_senker_symbol_eintrag_t* e = senker_modul_symbol_suchen(s, me->symbol, me->ir_name);
            if (e != NULL && e->routine_id != SPF_IR_ROUTINE_UNGÜLTIG)
            {
                SPF_ir_routine_t* r = bis_sf_element(&s->modul->routinen, (n64)e->routine_id);
                if (imp->nur_signatur)
                {
                    senker_ohne_rumpf_senken(s, r, e->datentyp, SENKER_MELDUNG_OHNE_RUMPF);
                    continue;
                }
                senker_einzel_routine_gemessen_senken(s, r, e->datentyp, me->deklaration);
            }
        }
    }

    n64 mono_anz = bis_sf_anzahl(&s->semantik->monomorph_routinen);
    for (n64 i = 0; i < mono_anz; ++i)
    {
        SEM_monomorph_routine_t* mr = bis_sf_element(&s->semantik->monomorph_routinen, i);
        if (mr->verworfen) continue;
        SPF_senker_symbol_eintrag_t* e = senker_modul_symbol_suchen(s, mr->symbol, mr->schlüssel);
        if (e != NULL && e->routine_id != SPF_IR_ROUTINE_UNGÜLTIG)
        {
            SPF_ir_routine_t* r = bis_sf_element(&s->modul->routinen, (n64)e->routine_id);
            senker_einzel_routine_gemessen_senken(s, r, e->datentyp, mr->deklaration);
        }
    }
}

#include "spf/senker_reihenfolge.c"

static void
senker_asb_rümpfe_senken(
    SPF_senker_t* s, const SPF_modul_t* modul, SYN_asb_t* asb, SPF_ir_routine_t* init_routine, g32* init_block_id)
{
    if (asb == NULL)
    {
        return;
    }

    // Die Zeit einer Routine endet, wo die nächste Deklaration beginnt
    w32 messen = spf_schöpfer_hat_empfänger(s->schöpfer);
    SPF_ir_routine_t* gemessen = NULL;
    n64 gemessen_seit = 0;
    g32 anz = bis_feld_anzahl(asb->anweisungen);
    for (g32 i = 0; i <= anz; ++i)
    {
        if (gemessen != NULL)
        {
            gemessen->senken_ns += spf_schöpfer_zeit_ns(s->schöpfer) - gemessen_seit;
            gemessen = NULL;
        }
        if (i == anz)
        {
            break;
        }
        SYN_knoten_t* anw = bis_feld_zgr_element(asb->anweisungen, i);
        if (senker_ist_globale_bindung(anw) && init_routine != NULL && init_block_id != NULL)
        {
            if (senker_schon_gelaufen(s, modul, &anw->spanne))
            {
                continue;
            }
            senker_abschnitt_beginnen(s, init_routine, anw, *init_block_id);
            BIS_feld_t ziele = anw->anweisung->mehrfach_bindung.ziele;
            for (g32 z = 0; z < bis_feld_anzahl(ziele); ++z)
            {
                SYN_bindung_ziel_t* ziel = bis_feld_zgr_element(ziele, z);
                SPF_senker_symbol_eintrag_t* ge = ziel->symbol != NULL
                    ? senker_modul_symbol_suchen(s, ziel->symbol, ziel->name) : NULL;
                if (ge != NULL && ge->global_id >= 0)
                {
                    bis_sf_hinzufügen(s->speicher, &s->abschnitt_globale, ge->global_id);
                }
            }
            s->aktuelle_routine = init_routine;
            s->aktueller_block = *init_block_id;
            bis_sf_leeren(&s->lokale_symbole);
            bis_sf_leeren(&s->schleifen);
            bis_sf_leeren(&s->final_stapel);
            bis_sf_leeren(&s->markierungen);
            senker_anweisung_senken(s, anw);
            *init_block_id = s->aktueller_block;
            continue;
        }
        if (anw == NULL || anw->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }

        SYN_knoten_t* dekl = anw->anweisung->deklaration.deklaration;
        if (dekl == NULL || dekl->deklaration == NULL)
        {
            continue;
        }

        if (dekl->art == AST_KNOTEN_DEKLARATION_ROUTINE)
        {
            // Generische Routinen-Vorlagen werden erst ueber monomorph_routinen registriert
            if (bis_feld_anzahl(dekl->deklaration->generik_parameter) > 0)
            {
                continue;
            }
            SYN_knoten_t* name_knoten = bis_feld_zgr_element(dekl->deklaration->namen, 0);
            SEM_symbol_t* sym = name_knoten->symbol != NULL ? name_knoten->symbol : dekl->symbol;
            BIS_text_t name = SynAusdr_Text(name_knoten).wert;

            SPF_senker_symbol_eintrag_t* eintrag = senker_modul_symbol_suchen(s, sym, name);
            if (eintrag == NULL || eintrag->routine_id == SPF_IR_ROUTINE_UNGÜLTIG)
            {
                continue;
            }

            SPF_ir_routine_t* r = bis_sf_element(&s->modul->routinen, (n64)eintrag->routine_id);
            if (bis_sf_anzahl(&r->blöcke) > 0)
            {
                continue; // Bereits gesenkt
            }
            if (messen)
            {
                gemessen = r;
                gemessen_seit = spf_schöpfer_zeit_ns(s->schöpfer);
            }

            s->aktuelle_routine = r;
            s->aktuelle_routine_dt = eintrag->datentyp;
            bis_sf_leeren(&s->lokale_symbole);
                    bis_sf_leeren(&s->schleifen);
            bis_sf_leeren(&s->final_stapel);
            bis_sf_leeren(&s->markierungen);
            s->final_aktiv = false;

            SPF_ir_block_t* einstieg = spf_ir_block_hinzufügen(s->speicher, r, bis_text("einstieg"));
            s->aktueller_block = einstieg->id;
            senker_routine_beginnen(s, dekl);

            senker_hlsl_routine_merken(s, r->id, dekl, eintrag->datentyp);
            if (dekl->deklaration->ist_fremd)
            {
                senker_fremd_hülle_senken(s, r, eintrag->datentyp, name, SPF_IR_WERT_UNGÜLTIG, 0);
                continue;
            }
            SYN_knoten_t* eigene = dekl->deklaration->routine.ausdruck;
            if (eigene != NULL && eigene->ausdruck != NULL && eigene->ausdruck->routine.eingebaut != SYN_EINGEBAUT_KEINE)
            {
                senker_eingebaut_senken(s, r, eigene->ausdruck->routine.eingebaut);
                continue;
            }

            SYN_knoten_t* r_ausdruck = dekl->deklaration->routine.ausdruck;
            if (r_ausdruck != NULL && r_ausdruck->ausdruck != NULL)
            {
                // Parameter in lokale Stack-Slots uebernehmen (damit sie mutierbar & adressierbar sind!)
                BIS_feld_t params = r_ausdruck->ausdruck->routine.parameter;
                g32 p_anz = bis_feld_anzahl(params);
                for (g32 p = 0; p < p_anz; ++p)
                {
                    SYN_knoten_t* pk = bis_feld_zgr_element(params, p);
                    if (syn_parameter_ist_c_variadisch(pk)) continue; // 'name | ...': kein IR-Parameter
                    SYN_knoten_t* pn = bis_feld_zgr_element(pk->deklaration->namen, 0);
                    BIS_text_t pname = SynAusdr_Text(pn).wert;
                    SEM_symbol_t* psym = pk->symbol != NULL ? pk->symbol : pn->symbol;
                    SEM_datentyp_t* pdt = (psym != NULL && psym->datentyp != NULL) ? psym->datentyp : pk->datentyp;
                    SPF_ir_typ_e pt = bis_sf_wert(&r->parameter_typen, (n64)p);

                    SPF_ir_anweisung_t p_anw = {
                        .op = SPF_IR_OP_PARAMETER,
                        .typ = pt,
                        .op1 = SPF_IR_WERT_UNGÜLTIG,
                        .op2 = SPF_IR_WERT_UNGÜLTIG,
                        .ganz_wert = p,
                    };
                    g32 p_wert = senker_emit(s, p_anw, true);

                    g32 slot = SPF_IR_WERT_UNGÜLTIG;
                    if (senker_ist_aggregat(pdt))
                    {
                        g64 agr_größe = senker_datentyp_größe(pdt);
                        slot = senker_emit_alloka(s, agr_größe);
                        senker_emit_kopieren(s, slot, p_wert, agr_größe);
                    }
                    else
                    {
                        slot = senker_emit_alloka(s, spf_ir_typ_byte_größe(pt));
                        senker_emit_speichern(s, slot, p_wert, pt);
                    }

                    SPF_senker_symbol_eintrag_t pe = {
                        .symbol = psym,
                        .name = pname,
                        .wert_id = slot,
                        .global_id = -1,
                        .routine_id = SPF_IR_ROUTINE_UNGÜLTIG,
                        .datentyp = pdt,
                    };
                    senker_lokal_eintragen(s, pe, true);
                }

                // Als erster Eintrag läuft die Speicherprüfung nach allen `final` der Startroutine
                if (r->id == s->modul->haupt_routine_id && s->abschluss_routine > 0 && !senker_wächst(s))
                {
                    SPF_senker_abschluss_t abschluss = {
                        .umgebung_wiederherstellen_adr = SPF_IR_WERT_UNGÜLTIG,
                        .ruft_abschluss = true,
                    };
                    bis_sf_hinzufügen(s->speicher, &s->final_stapel, abschluss);
                }

                senker_eingeprägte_senken(s, r_ausdruck);
                senker_prozessor_prüfen(s);
                // Rumpf senken
                if (r_ausdruck->ausdruck->routine.rumpf != NULL)
                {
                    senker_anweisung_senken(s, r_ausdruck->ausdruck->routine.rumpf);
                    senker_ort_ans_ende_setzen(s, r_ausdruck->ausdruck->routine.rumpf);
                }
            }

            // Impliziter Abschluss, falls letzter Block noch keinen Terminator hat
            if (!senker_block_abgeschlossen(s))
            {
                senker_rückgabe_ende(s);
            }
            senker_lokale_verlassen(s, 0, dekl);

            // Garantiere, dass jeder Basisblock der Routine sauber mit einem Terminator endet
            n64 b_anz = bis_sf_anzahl(&r->blöcke);
            for (n64 bi = 0; bi < b_anz; ++bi)
            {
                SPF_ir_block_t* blk = bis_sf_element(&r->blöcke, bi);
                if (!blk->abgeschlossen)
                {
                    s->aktueller_block = blk->id;
                    senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
                }
            }
        }
        else if (dekl->art == AST_KNOTEN_DEKLARATION_VARIABLE && init_routine != NULL && init_block_id != NULL)
        {
            SYN_knoten_t* init = dekl->deklaration->initialisierung;
            w32 ohne_wert = init == NULL || !syn_ausdruck_gültig(init);
            if (senker_schon_gelaufen(s, modul, &dekl->spanne))
            {
                continue;
            }

            senker_abschnitt_beginnen(s, init_routine, dekl, *init_block_id);
            s->aktuelle_routine = init_routine;
            s->aktueller_block = *init_block_id;
            senker_ort_setzen(s, dekl);
            bis_sf_leeren(&s->lokale_symbole);
            bis_sf_leeren(&s->schleifen);
            bis_sf_leeren(&s->final_stapel);
            bis_sf_leeren(&s->markierungen);

            BIS_feld_t namen = dekl->deklaration->namen;
            g32 n_anz = bis_feld_anzahl(namen);
            for (g32 n = 0; n < n_anz; ++n)
            {
                SYN_knoten_t* nk = bis_feld_zgr_element(namen, n);
                SEM_symbol_t* sym = nk->symbol != NULL ? nk->symbol : dekl->symbol;
                BIS_text_t name = SynAusdr_Text(nk).wert;
                SPF_senker_symbol_eintrag_t* ge = senker_modul_symbol_suchen(s, sym, name);
                if (ge == NULL || ge->global_id < 0)
                {
                    continue;
                }
                bis_sf_hinzufügen(s->speicher, &s->abschnitt_globale, ge->global_id);
                senker_code_vermerken(s, ge->datentyp, nk->spanne);

                // `undefiniert` schreibt nichts: die Standard-umgebung kann den Wert schon gesetzt haben
                if (!ohne_wert && init->art == AST_KNOTEN_AUSDRUCK_UNDEFINIERT)
                {
                    continue;
                }

                SPF_ir_anweisung_t g_adr_anw = {
                    .op = SPF_IR_OP_GLOBAL_ADRESSE,
                    .typ = SPF_IR_TYP_ZEIGER,
                    .op1 = SPF_IR_WERT_UNGÜLTIG,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .ganz_wert = ge->global_id,
                };
                g32 g_adr = senker_emit(s, g_adr_anw, true);

                if (ohne_wert)
                {
                    senker_standardwerte(s, g_adr, ge->datentyp);
                }
                else if (init->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM && senker_ist_aggregat(ge->datentyp))
                {
                    senker_kompositum_in_ziel_senken(s, init, g_adr, ge->datentyp);
                }
                else if (senker_ist_aggregat(ge->datentyp))
                {
                    g32 quell_adr = senker_ausdruck_mit_zieltyp_senken(s, init, ge->datentyp);
                    senker_emit_kopieren(s, g_adr, quell_adr, senker_datentyp_größe(ge->datentyp));
                }
                else
                {
                    senker_wert_in_slot_schreiben(s, g_adr, senker_ausdruck_senken(s, init), ge->datentyp);
                }
            }

            *init_block_id = s->aktueller_block;
        }
    }
    if (init_routine != NULL && init_block_id != NULL)
    {
        senker_abschnitt_beginnen(s, init_routine, NULL, *init_block_id);
    }
}

// --- Debug-Ausgabe (#ausgabe) für alle Datentypen in Quelltextschreibweise ---

#define SPF_AUSGABE_MAX_TIEFE 16

static SEM_datentyp_t*
senker_ausgabe_typ_normalisieren(SEM_datentyp_t* dt)
{
    if (dt == NULL)
    {
        return NULL;
    }
    if (dt->monomorph_name.größe == 0 &&
        (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG) &&
        dt->symbol != NULL && dt->symbol->datentyp != NULL &&
        dt->symbol->datentyp->art == dt->art &&
        bis_feld_anzahl(dt->symbol->datentyp->schablone.eigenschaften) >
            bis_feld_anzahl(dt->schablone.eigenschaften))
    {
        return dt->symbol->datentyp;
    }
    if (dt->monomorph_name.größe == 0 &&
        dt->art == SPF_DATENTYP_ART_VARIANTE &&
        dt->symbol != NULL && dt->symbol->datentyp != NULL &&
        dt->symbol->datentyp->art == SPF_DATENTYP_ART_VARIANTE &&
        bis_feld_anzahl(dt->symbol->datentyp->variante.einträge) >
            bis_feld_anzahl(dt->variante.einträge))
    {
        return dt->symbol->datentyp;
    }
    return dt;
}

static w32
senker_ausgabe_typen_gleich(SEM_datentyp_t* a, SEM_datentyp_t* b)
{
    a = senker_ausgabe_typ_normalisieren(a);
    b = senker_ausgabe_typ_normalisieren(b);
    if (a == b)
    {
        return true;
    }
    if (a == NULL || b == NULL || a->art != b->art)
    {
        return false;
    }
    switch (a->art)
    {
        case SPF_DATENTYP_ART_SCHABLONE:
        case SPF_DATENTYP_ART_VEREINIGUNG:
            if (a->schablone.eigenschaften.anfang != NULL &&
                a->schablone.eigenschaften.anfang == b->schablone.eigenschaften.anfang)
            {
                return true;
            }
            return a->symbol != NULL && a->symbol == b->symbol &&
                   bis_text_ist_gleich(a->monomorph_name, b->monomorph_name);
        case SPF_DATENTYP_ART_VARIANTE:
            if (a->variante.einträge.anfang != NULL &&
                a->variante.einträge.anfang == b->variante.einträge.anfang)
            {
                return true;
            }
            return a->symbol != NULL && a->symbol == b->symbol &&
                   bis_text_ist_gleich(a->monomorph_name, b->monomorph_name);
        case SPF_DATENTYP_ART_FELD:
            return a->feld.anzahl == b->feld.anzahl &&
                   senker_ausgabe_typen_gleich(a->feld.basis, b->feld.basis);
        case SPF_DATENTYP_ART_BÜNDEL:
            return a->bündel.anzahl == b->bündel.anzahl && a->bündel.ist_maske == b->bündel.ist_maske &&
                   senker_ausgabe_typen_gleich(a->bündel.basis, b->bündel.basis);
        case SPF_DATENTYP_ART_ZEIGER:
            return a->zeiger.ist_mehrfach == b->zeiger.ist_mehrfach &&
                   senker_ausgabe_typen_gleich(a->zeiger.basis, b->zeiger.basis);
        case SPF_DATENTYP_ART_DYN:
            return a->dyn.vertrag == b->dyn.vertrag;
        case SPF_DATENTYP_ART_GANZE_ZAHL:
        case SPF_DATENTYP_ART_DEZIMAL_ZAHL:
            return a->größe == b->größe &&
                   sem_datentyp_ist_vorzeichenlos(a) == sem_datentyp_ist_vorzeichenlos(b);
        case SPF_DATENTYP_ART_BOOL:
        case SPF_DATENTYP_ART_TEXT:
        case SPF_DATENTYP_ART_EINHEIT:
        case SPF_DATENTYP_ART_ROUTINE:
            return true;
        default:
            return false;
    }
}

static void
senker_ausgabe_roh_text(SPF_senker_t* s, BIS_text_t text)
{
    if (text.größe <= 0 || text.daten == NULL)
    {
        return;
    }
    g32 w = senker_text_pool_adresse(s, text);
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_AUSGABE,
        .typ = SPF_IR_TYP_TEXT,
        .op1 = w,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = SYN_AUSGABE_ROH_TEXT,
    };
    senker_emit(s, a, false);
}

static void
senker_ausgabe_roh_cstr(SPF_senker_t* s, const char* text)
{
    senker_ausgabe_roh_text(s, bis_text((char*)text));
}

static BIS_text_t
senker_ausgabe_text_bauen(SPF_senker_t* s, const char* präfix, BIS_text_t mitte, const char* suffix)
{
    g64 p_len = präfix != NULL ? (g64)strlen(präfix) : 0;
    g64 m_len = (mitte.daten != NULL && mitte.größe > 0) ? (g64)mitte.größe : 0;
    g64 s_len = suffix != NULL ? (g64)strlen(suffix) : 0;
    g64 gesamt = p_len + m_len + s_len;
    char* puffer = (char*)s->speicher->Anfordern(s->speicher, gesamt + 1);
    if (p_len > 0) memcpy(puffer, präfix, (size_t)p_len);
    if (m_len > 0) memcpy(puffer + p_len, mitte.daten, (size_t)m_len);
    if (s_len > 0) memcpy(puffer + p_len + m_len, suffix, (size_t)s_len);
    puffer[gesamt] = '\0';
    return (BIS_text_t){ .daten = puffer, .größe = (g32)gesamt, .länge = (g32)gesamt };
}

static g32
senker_ausgabe_wert_aus_speicher(SPF_senker_t* s, g32 adr, SEM_datentyp_t* dt)
{
    dt = senker_ausgabe_typ_normalisieren(dt);
    if (dt == NULL || dt->art == SPF_DATENTYP_ART_EINHEIT || dt->art == SPF_DATENTYP_ART_UNGÜLTIG)
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }
    if (senker_ist_aggregat(dt))
    {
        return adr;
    }
    return senker_emit_laden(s, adr, spf_ir_typ_von_datentyp(dt));
}

static g32
senker_ausgabe_helfer_id(SPF_senker_t* s, SEM_datentyp_t* dt)
{
    dt = senker_ausgabe_typ_normalisieren(dt);
    n64 anz = bis_sf_anzahl(&s->ausgabe_helfer);
    for (n64 i = 0; i < anz; ++i)
    {
        SPF_senker_ausgabe_helfer_t* h = bis_sf_element(&s->ausgabe_helfer, i);
        if (senker_ausgabe_typen_gleich(h->datentyp, dt))
        {
            return h->routine_id;
        }
    }

    char name_buf[64];
    int nlen = snprintf(name_buf, sizeof(name_buf), "__sss_ausgabe_%llu", (unsigned long long)anz);
    char* name_kopie = (char*)s->speicher->Anfordern(s->speicher, (g64)nlen + 1);
    memcpy(name_kopie, name_buf, (size_t)nlen + 1);
    BIS_text_t rname = { .daten = name_kopie, .größe = (g32)nlen, .länge = (g32)nlen };
    if (senker_wächst(s))
    {
        rname = senker_typ_name(s, "__sss_ausgabe_", dt);
    }

    SPF_ir_routine_t* r = spf_ir_routine_hinzufügen(s->speicher, s->modul, rname, SPF_IR_TYP_EINHEIT);
    SPF_ir_typ_e wert_typ = senker_ist_aggregat(dt) ? SPF_IR_TYP_ZEIGER : spf_ir_typ_von_datentyp(dt);
    if (wert_typ == SPF_IR_TYP_EINHEIT)
    {
        wert_typ = SPF_IR_TYP_G32;
    }
    bis_sf_hinzufügen(s->speicher, &r->parameter_typen, wert_typ);
    bis_sf_hinzufügen(s->speicher, &r->parameter_namen, bis_text("wert"));
    bis_sf_hinzufügen(s->speicher, &r->parameter_nische, (w32)false);
    bis_sf_hinzufügen(s->speicher, &r->parameter_typen, SPF_IR_TYP_G32);
    bis_sf_hinzufügen(s->speicher, &r->parameter_namen, bis_text("tiefe"));
    bis_sf_hinzufügen(s->speicher, &r->parameter_nische, (w32)false);

    SPF_senker_ausgabe_helfer_t eintrag = {
        .datentyp = dt,
        .routine_id = r->id,
        .gesenkt = false,
    };
    bis_sf_hinzufügen(s->speicher, &s->ausgabe_helfer, eintrag);
    return r->id;
}

static void
senker_ausgabe_null_zweig(SPF_senker_t* s, g32 zeiger, const char* wenn_null, const char* sonst_text)
{
    SPF_ir_anweisung_t cmp = {
        .op = SPF_IR_OP_GLEICH,
        .typ = SPF_IR_TYP_BOOL,
        .op1 = zeiger,
        .op2 = senker_konst_ganz(s, SPF_IR_TYP_ZEIGER, 0),
    };
    g32 ist_null = senker_emit(s, cmp, true);
    g32 b_null = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("ausg_null"))->id;
    g32 b_sonst = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("ausg_wert"))->id;
    g32 b_ende = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("ausg_ende"))->id;
    senker_emit_verzweigung(s, ist_null, b_null, b_sonst);

    s->aktueller_block = b_null;
    senker_ausgabe_roh_cstr(s, wenn_null);
    senker_emit_sprung(s, b_ende);

    s->aktueller_block = b_sonst;
    senker_ausgabe_roh_cstr(s, sonst_text);
    senker_emit_sprung(s, b_ende);

    s->aktueller_block = b_ende;
}

static void
senker_ausgabe_wert_teil(SPF_senker_t* s, g32 wert, SEM_datentyp_t* dt, g32 tiefe)
{
    dt = senker_ausgabe_typ_normalisieren(dt);
    if (dt == NULL || dt->art == SPF_DATENTYP_ART_UNGÜLTIG)
    {
        senker_ausgabe_roh_cstr(s, "<ungültig>");
        return;
    }

    switch (dt->art)
    {
        case SPF_DATENTYP_ART_EINHEIT:
            senker_ausgabe_roh_cstr(s, "nichts");
            return;

        case SPF_DATENTYP_ART_GANZE_ZAHL:
        case SPF_DATENTYP_ART_DEZIMAL_ZAHL:
        case SPF_DATENTYP_ART_BOOL:
        case SPF_DATENTYP_ART_TEXT:
        {
            if (wert == SPF_IR_WERT_UNGÜLTIG)
            {
                senker_ausgabe_roh_cstr(s, "<ungültig>");
                return;
            }
            SPF_ir_anweisung_t a = {
                .op = SPF_IR_OP_AUSGABE,
                .typ = dt->art == SPF_DATENTYP_ART_TEXT ? SPF_IR_TYP_TEXT : senker_wert_typ(s, wert),
                .op1 = wert,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = SYN_AUSGABE_TEIL,
            };
            senker_emit(s, a, false);
        } return;

        case SPF_DATENTYP_ART_ROUTINE:
        {
            senker_ausgabe_null_zweig(s, wert, "<Routine leer>", "<Routine>");
        } return;

        case SPF_DATENTYP_ART_ZEIGER:
        {
            if (sem_datentyp_ist_dyn_zeiger(dt))
            {
                g32 daten = senker_emit_laden(s, wert, SPF_IR_TYP_ZEIGER);
                BIS_text_t vname = bis_text("Vertrag");
                if (dt->zeiger.basis != NULL && dt->zeiger.basis->dyn.vertrag != NULL &&
                    dt->zeiger.basis->dyn.vertrag->symbol != NULL &&
                    dt->zeiger.basis->dyn.vertrag->symbol->name.größe > 0)
                {
                    vname = dt->zeiger.basis->dyn.vertrag->symbol->name;
                }
                BIS_text_t t_null = senker_ausgabe_text_bauen(s, "<dyn ", vname, " null>");
                BIS_text_t t_voll = senker_ausgabe_text_bauen(s, "<dyn ", vname, ">");
                senker_ausgabe_null_zweig(s, daten, t_null.daten, t_voll.daten);
                return;
            }
            if (dt->zeiger.ist_mehrfach)
            {
                senker_ausgabe_null_zweig(s, wert, "<Mehrfachzeiger null>", "<Mehrfachzeiger>");
                return;
            }
            SEM_datentyp_t* basis = senker_ausgabe_typ_normalisieren(dt->zeiger.basis);
            if (basis == NULL || basis->ist_undurchsichtig || basis->art == SPF_DATENTYP_ART_UNGÜLTIG)
            {
                senker_ausgabe_null_zweig(s, wert, "<null>", "<Zeiger>");
                return;
            }
            // Dereferenzierbarer Einzelzeiger `*T`: über Hilfsroutine (unterstützt Zyklen & Tiefenlimit)
            g32 rid = senker_ausgabe_helfer_id(s, dt);
            g32 arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
            bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, wert);
            bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, tiefe);
            SPF_ir_anweisung_t aufruf = {
                .op = SPF_IR_OP_AUFRUF,
                .typ = SPF_IR_TYP_EINHEIT,
                .op1 = SPF_IR_WERT_UNGÜLTIG,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = rid,
                .arg_start = arg_start,
                .arg_anzahl = 2,
            };
            senker_emit(s, aufruf, false);
        } return;

        case SPF_DATENTYP_ART_SCHABLONE:
        case SPF_DATENTYP_ART_VEREINIGUNG:
        case SPF_DATENTYP_ART_FELD:
        case SPF_DATENTYP_ART_BÜNDEL:
        case SPF_DATENTYP_ART_VARIANTE:
        {
            g32 rid = senker_ausgabe_helfer_id(s, dt);
            g32 arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
            bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, wert);
            bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, tiefe);
            SPF_ir_anweisung_t aufruf = {
                .op = SPF_IR_OP_AUFRUF,
                .typ = SPF_IR_TYP_EINHEIT,
                .op1 = SPF_IR_WERT_UNGÜLTIG,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = rid,
                .arg_start = arg_start,
                .arg_anzahl = 2,
            };
            senker_emit(s, aufruf, false);
        } return;

        default:
            senker_ausgabe_roh_cstr(s, "<Wert>");
            return;
    }
}

static void
senker_ausgabe_anweisung_senken(SPF_senker_t* s, SYN_knoten_t* ausdruck)
{
    if (ausdruck == NULL)
    {
        return;
    }
    SEM_datentyp_t* dt = senker_ausgabe_typ_normalisieren(ausdruck->datentyp);
    g32 wert = senker_ausdruck_senken(s, ausdruck);
    if (senker_block_abgeschlossen(s))
    {
        return;
    }

    // Kurzer Pfad für einfache Skalare: ein einziger IR-Befehl
    if (dt != NULL && wert != SPF_IR_WERT_UNGÜLTIG &&
        (dt->art == SPF_DATENTYP_ART_GANZE_ZAHL ||
         dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL ||
         dt->art == SPF_DATENTYP_ART_BOOL ||
         dt->art == SPF_DATENTYP_ART_TEXT))
    {
        SPF_ir_anweisung_t a = {
            .op = SPF_IR_OP_AUSGABE,
            .typ = dt->art == SPF_DATENTYP_ART_TEXT ? SPF_IR_TYP_TEXT : senker_wert_typ(s, wert),
            .op1 = wert,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = SYN_AUSGABE_WERT,
        };
        senker_emit(s, a, false);
        return;
    }

    SPF_ir_anweisung_t anfang = {
        .op = SPF_IR_OP_AUSGABE,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = SYN_AUSGABE_ANFANG,
    };
    senker_emit(s, anfang, false);

    senker_ausgabe_wert_teil(s, wert, dt, senker_konst_ganz(s, SPF_IR_TYP_G32, 0));

    SPF_ir_anweisung_t ende = {
        .op = SPF_IR_OP_AUSGABE,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = SYN_AUSGABE_ENDE,
    };
    senker_emit(s, ende, false);
}

static void
senker_ausgabe_helfer_rumpf_senken(SPF_senker_t* s, SPF_senker_ausgabe_helfer_t* h)
{
    SPF_ir_routine_t* r = bis_sf_element(&s->modul->routinen, (n64)h->routine_id);
    SEM_datentyp_t* dt = senker_ausgabe_typ_normalisieren(h->datentyp);

    s->aktuelle_routine = r;
    s->aktuelle_routine_dt = NULL;
    bis_sf_leeren(&s->lokale_symbole);
    bis_sf_leeren(&s->schleifen);
    bis_sf_leeren(&s->weichen);
    bis_sf_leeren(&s->final_stapel);
    bis_sf_leeren(&s->markierungen);
    s->final_aktiv = false;

    SPF_ir_block_t* einstieg = spf_ir_block_hinzufügen(s->speicher, r, bis_text("einstieg"));
    s->aktueller_block = einstieg->id;
    s->ort = (SPF_stelle_t){0};

    SPF_ir_typ_e p0_typ = bis_sf_wert(&r->parameter_typen, 0);
    SPF_ir_anweisung_t p0 = {
        .op = SPF_IR_OP_PARAMETER,
        .typ = p0_typ,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = 0,
    };
    g32 wert = senker_emit(s, p0, true);

    SPF_ir_anweisung_t p1 = {
        .op = SPF_IR_OP_PARAMETER,
        .typ = SPF_IR_TYP_G32,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = 1,
    };
    g32 tiefe = senker_emit(s, p1, true);

    if (dt->art == SPF_DATENTYP_ART_SCHABLONE)
    {
        g32 anz = bis_feld_anzahl(dt->schablone.eigenschaften);
        if (anz == 0)
        {
            senker_ausgabe_roh_cstr(s, "{}");
        }
        else
        {
            for (g32 i = 0; i < anz; ++i)
            {
                SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
                BIS_text_t kopf = senker_ausgabe_text_bauen(s, i == 0 ? "{ /" : "; /", e->name, " = ");
                senker_ausgabe_roh_text(s, kopf);
                g32 feld_adr = senker_adresse_versetzen(s, wert, e->versatz);
                g32 feld_val = senker_ausgabe_wert_aus_speicher(s, feld_adr, e->datentyp);
                senker_ausgabe_wert_teil(s, feld_val, e->datentyp, tiefe);
            }
            senker_ausgabe_roh_cstr(s, " }");
        }
    }
    else if (dt->art == SPF_DATENTYP_ART_VEREINIGUNG)
    {
        // Vereinigungen haben keine Kennzahl: niemals Felder dereferenzieren, stattdessen Typname + rohe Hex-Bytes
        BIS_text_t name = dt->monomorph_name.größe > 0
            ? dt->monomorph_name
            : (dt->symbol != NULL ? dt->symbol->name : bis_text("Vereinigung"));
        BIS_text_t kopf = senker_ausgabe_text_bauen(s, "", name, " [");
        senker_ausgabe_roh_text(s, kopf);

        g64 größe = dt->größe;
        if (größe <= 0)
        {
            senker_ausgabe_roh_cstr(s, "]");
        }
        else
        {
            g64 zeig = größe > 32 ? 32 : größe;
            g32 buf = senker_emit_alloka(s, zeig * 3);
            g32 sicht = senker_emit_alloka(s, 16);
            g32 idx_slot = senker_emit_alloka(s, 8);
            senker_emit_speichern(s, idx_slot, senker_konst_ganz(s, SPF_IR_TYP_N64, 0), SPF_IR_TYP_N64);

            g32 hex_text = senker_text_pool_adresse(s, bis_text("0123456789abcdef"));
            g32 hex_daten = senker_emit_laden(s, hex_text, SPF_IR_TYP_ZEIGER);

            g32 b_kopf = spf_ir_block_hinzufügen(s->speicher, r, bis_text("ver_kopf"))->id;
            g32 b_rumpf = spf_ir_block_hinzufügen(s->speicher, r, bis_text("ver_rumpf"))->id;
            g32 b_ende = spf_ir_block_hinzufügen(s->speicher, r, bis_text("ver_ende"))->id;
            senker_emit_sprung(s, b_kopf);

            s->aktueller_block = b_kopf;
            g32 i = senker_emit_laden(s, idx_slot, SPF_IR_TYP_N64);
            SPF_ir_anweisung_t cmp = {
                .op = SPF_IR_OP_KLEINER,
                .typ = SPF_IR_TYP_BOOL,
                .op1 = i,
                .op2 = senker_konst_ganz(s, SPF_IR_TYP_N64, zeig),
            };
            g32 weiter = senker_emit(s, cmp, true);
            senker_emit_verzweigung(s, weiter, b_rumpf, b_ende);

            s->aktueller_block = b_rumpf;
            SPF_ir_anweisung_t b_adr_a = {
                .op = SPF_IR_OP_ADRESSE_INDEX,
                .typ = SPF_IR_TYP_ZEIGER,
                .op1 = wert,
                .op2 = i,
                .ganz_wert = 1,
            };
            g32 b_adr = senker_emit(s, b_adr_a, true);
            g32 byte_n8 = senker_emit_laden(s, b_adr, SPF_IR_TYP_N8);
            SPF_ir_anweisung_t byte_w = {
                .op = SPF_IR_OP_WANDELN,
                .typ = SPF_IR_TYP_N64,
                .op1 = byte_n8,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = (g64)SPF_IR_TYP_N8,
            };
            g32 byte_n64 = senker_emit(s, byte_w, true);
            SPF_ir_anweisung_t hi_a = {
                .op = SPF_IR_OP_SCHIEBEN_RECHTS,
                .typ = SPF_IR_TYP_N64,
                .op1 = byte_n64,
                .op2 = senker_konst_ganz(s, SPF_IR_TYP_N64, 4),
            };
            g32 hi = senker_emit(s, hi_a, true);
            SPF_ir_anweisung_t lo_a = {
                .op = SPF_IR_OP_BIT_UND,
                .typ = SPF_IR_TYP_N64,
                .op1 = byte_n64,
                .op2 = senker_konst_ganz(s, SPF_IR_TYP_N64, 15),
            };
            g32 lo = senker_emit(s, lo_a, true);

            SPF_ir_anweisung_t hi_z = {
                .op = SPF_IR_OP_ADRESSE_INDEX,
                .typ = SPF_IR_TYP_ZEIGER,
                .op1 = hex_daten,
                .op2 = hi,
                .ganz_wert = 1,
            };
            g32 ch_hi = senker_emit_laden(s, senker_emit(s, hi_z, true), SPF_IR_TYP_N8);
            SPF_ir_anweisung_t lo_z = {
                .op = SPF_IR_OP_ADRESSE_INDEX,
                .typ = SPF_IR_TYP_ZEIGER,
                .op1 = hex_daten,
                .op2 = lo,
                .ganz_wert = 1,
            };
            g32 ch_lo = senker_emit_laden(s, senker_emit(s, lo_z, true), SPF_IR_TYP_N8);

            SPF_ir_anweisung_t ziel_a = {
                .op = SPF_IR_OP_ADRESSE_INDEX,
                .typ = SPF_IR_TYP_ZEIGER,
                .op1 = buf,
                .op2 = i,
                .ganz_wert = 3,
            };
            g32 ziel = senker_emit(s, ziel_a, true);
            senker_emit_speichern(s, ziel, ch_hi, SPF_IR_TYP_N8);
            senker_emit_speichern(s, senker_adresse_versetzen(s, ziel, 1), ch_lo, SPF_IR_TYP_N8);
            senker_emit_speichern(s, senker_adresse_versetzen(s, ziel, 2), senker_konst_ganz(s, SPF_IR_TYP_N8, ' '), SPF_IR_TYP_N8);

            SPF_ir_anweisung_t inc = {
                .op = SPF_IR_OP_ADD_UMBRUCH,
                .typ = SPF_IR_TYP_N64,
                .op1 = i,
                .op2 = senker_konst_ganz(s, SPF_IR_TYP_N64, 1),
            };
            senker_emit_speichern(s, idx_slot, senker_emit(s, inc, true), SPF_IR_TYP_N64);
            senker_emit_sprung(s, b_kopf);

            s->aktueller_block = b_ende;
            senker_emit_speichern(s, sicht, buf, SPF_IR_TYP_ZEIGER);
            senker_emit_speichern(s, senker_adresse_versetzen(s, sicht, 8),
                senker_konst_ganz(s, SPF_IR_TYP_N64, zeig * 3 - 1), SPF_IR_TYP_N64);
            SPF_ir_anweisung_t roh_aus = {
                .op = SPF_IR_OP_AUSGABE,
                .typ = SPF_IR_TYP_ZEIGER,
                .op1 = sicht,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = SYN_AUSGABE_ROH,
            };
            senker_emit(s, roh_aus, false);
            senker_ausgabe_roh_cstr(s, größe > 32 ? " …]" : "]");
        }
    }
    else if (dt->art == SPF_DATENTYP_ART_FELD)
    {
        SEM_datentyp_t* elem_dt = senker_ausgabe_typ_normalisieren(dt->feld.basis);
        g64 elem_größe = senker_datentyp_größe(elem_dt);
        w32 ist_sicht = (dt->feld.anzahl < 0);

        g32 daten_adr = wert;
        g32 länge = SPF_IR_WERT_UNGÜLTIG;
        g32 elem_tiefe = tiefe;
        g32 b_ende = spf_ir_block_hinzufügen(s->speicher, r, bis_text("feld_ende"))->id;

        if (ist_sicht)
        {
            daten_adr = senker_emit_laden(s, wert, SPF_IR_TYP_ZEIGER);
            länge = senker_emit_laden(s, senker_adresse_versetzen(s, wert, 8), SPF_IR_TYP_N64);

            // Länge == 0 -> "{}"
            SPF_ir_anweisung_t cmp_leer = {
                .op = SPF_IR_OP_GLEICH,
                .typ = SPF_IR_TYP_BOOL,
                .op1 = länge,
                .op2 = senker_konst_ganz(s, SPF_IR_TYP_N64, 0),
            };
            g32 ist_leer = senker_emit(s, cmp_leer, true);
            g32 b_leer = spf_ir_block_hinzufügen(s->speicher, r, bis_text("sicht_leer"))->id;
            g32 b_prüf_null = spf_ir_block_hinzufügen(s->speicher, r, bis_text("sicht_nullp"))->id;
            senker_emit_verzweigung(s, ist_leer, b_leer, b_prüf_null);

            s->aktueller_block = b_leer;
            senker_ausgabe_roh_cstr(s, "{}");
            senker_emit_sprung(s, b_ende);

            // daten == NULL -> "<Sicht null>"
            s->aktueller_block = b_prüf_null;
            SPF_ir_anweisung_t cmp_null = {
                .op = SPF_IR_OP_GLEICH,
                .typ = SPF_IR_TYP_BOOL,
                .op1 = daten_adr,
                .op2 = senker_konst_ganz(s, SPF_IR_TYP_ZEIGER, 0),
            };
            g32 ist_null = senker_emit(s, cmp_null, true);
            g32 b_null = spf_ir_block_hinzufügen(s->speicher, r, bis_text("sicht_null"))->id;
            g32 b_prüf_tiefe = spf_ir_block_hinzufügen(s->speicher, r, bis_text("sicht_tiefep"))->id;
            senker_emit_verzweigung(s, ist_null, b_null, b_prüf_tiefe);

            s->aktueller_block = b_null;
            senker_ausgabe_roh_cstr(s, "<Sicht null>");
            senker_emit_sprung(s, b_ende);

            // tiefe >= MAX_TIEFE -> "{ … }"
            s->aktueller_block = b_prüf_tiefe;
            SPF_ir_anweisung_t cmp_t = {
                .op = SPF_IR_OP_GRÖSSER_GLEICH,
                .typ = SPF_IR_TYP_BOOL,
                .op1 = tiefe,
                .op2 = senker_konst_ganz(s, SPF_IR_TYP_G32, SPF_AUSGABE_MAX_TIEFE),
            };
            g32 zu_tief = senker_emit(s, cmp_t, true);
            g32 b_tief = spf_ir_block_hinzufügen(s->speicher, r, bis_text("sicht_tief"))->id;
            g32 b_schleife_start = spf_ir_block_hinzufügen(s->speicher, r, bis_text("sicht_start"))->id;
            senker_emit_verzweigung(s, zu_tief, b_tief, b_schleife_start);

            s->aktueller_block = b_tief;
            senker_ausgabe_roh_cstr(s, "{ … }");
            senker_emit_sprung(s, b_ende);

            s->aktueller_block = b_schleife_start;
            SPF_ir_anweisung_t t_plus = {
                .op = SPF_IR_OP_ADD_UMBRUCH,
                .typ = SPF_IR_TYP_G32,
                .op1 = tiefe,
                .op2 = senker_konst_ganz(s, SPF_IR_TYP_G32, 1),
            };
            elem_tiefe = senker_emit(s, t_plus, true);
        }
        else
        {
            if (dt->feld.anzahl == 0)
            {
                senker_ausgabe_roh_cstr(s, "{}");
                senker_emit_sprung(s, b_ende);
                s->aktueller_block = b_ende;
                senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
                return;
            }
            länge = senker_konst_ganz(s, SPF_IR_TYP_N64, dt->feld.anzahl);
        }

        senker_ausgabe_roh_cstr(s, "{ ");
        g32 idx_slot = senker_emit_alloka(s, 8);
        senker_emit_speichern(s, idx_slot, senker_konst_ganz(s, SPF_IR_TYP_N64, 0), SPF_IR_TYP_N64);

        g32 b_kopf = spf_ir_block_hinzufügen(s->speicher, r, bis_text("feld_kopf"))->id;
        g32 b_trenner = spf_ir_block_hinzufügen(s->speicher, r, bis_text("feld_trenn"))->id;
        g32 b_elem = spf_ir_block_hinzufügen(s->speicher, r, bis_text("feld_elem"))->id;
        g32 b_schluss = spf_ir_block_hinzufügen(s->speicher, r, bis_text("feld_schluss"))->id;
        senker_emit_sprung(s, b_kopf);

        s->aktueller_block = b_kopf;
        g32 idx = senker_emit_laden(s, idx_slot, SPF_IR_TYP_N64);
        SPF_ir_anweisung_t cmp_gt0 = {
            .op = SPF_IR_OP_UNGLEICH,
            .typ = SPF_IR_TYP_BOOL,
            .op1 = idx,
            .op2 = senker_konst_ganz(s, SPF_IR_TYP_N64, 0),
        };
        senker_emit_verzweigung(s, senker_emit(s, cmp_gt0, true), b_trenner, b_elem);

        s->aktueller_block = b_trenner;
        senker_ausgabe_roh_cstr(s, "; ");
        senker_emit_sprung(s, b_elem);

        s->aktueller_block = b_elem;
        SPF_ir_anweisung_t e_adr_a = {
            .op = SPF_IR_OP_ADRESSE_INDEX,
            .typ = SPF_IR_TYP_ZEIGER,
            .op1 = daten_adr,
            .op2 = idx,
            .ganz_wert = elem_größe,
        };
        g32 elem_adr = senker_emit(s, e_adr_a, true);
        g32 elem_val = senker_ausgabe_wert_aus_speicher(s, elem_adr, elem_dt);
        senker_ausgabe_wert_teil(s, elem_val, elem_dt, elem_tiefe);

        SPF_ir_anweisung_t inc = {
            .op = SPF_IR_OP_ADD_UMBRUCH,
            .typ = SPF_IR_TYP_N64,
            .op1 = idx,
            .op2 = senker_konst_ganz(s, SPF_IR_TYP_N64, 1),
        };
        g32 nächstes = senker_emit(s, inc, true);
        senker_emit_speichern(s, idx_slot, nächstes, SPF_IR_TYP_N64);
        SPF_ir_anweisung_t cmp_weiter = {
            .op = SPF_IR_OP_KLEINER,
            .typ = SPF_IR_TYP_BOOL,
            .op1 = nächstes,
            .op2 = länge,
        };
        senker_emit_verzweigung(s, senker_emit(s, cmp_weiter, true), b_kopf, b_schluss);

        s->aktueller_block = b_schluss;
        senker_ausgabe_roh_cstr(s, " }");
        senker_emit_sprung(s, b_ende);

        s->aktueller_block = b_ende;
    }
    else if (dt->art == SPF_DATENTYP_ART_BÜNDEL)
    {
        // Wie ein Feld fester Größe; eine Maske zeigt Wahrheitswerte
        for (g64 bahn = 0; bahn < dt->bündel.anzahl; ++bahn)
        {
            senker_ausgabe_roh_cstr(s, bahn == 0 ? "{ " : "; ");
            g32 zahl = senker_bündel_lesen(s, wert, bahn);
            SPF_ir_anweisung_t teil = {
                .op = SPF_IR_OP_AUSGABE,
                .typ = dt->bündel.ist_maske ? SPF_IR_TYP_BOOL : senker_wert_typ(s, zahl),
                .op1 = zahl,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = SYN_AUSGABE_TEIL,
            };
            senker_emit(s, teil, false);
        }
        senker_ausgabe_roh_cstr(s, " }");
    }
    else if (dt->art == SPF_DATENTYP_ART_VARIANTE)
    {
        SPF_ir_typ_e tag_typ = senker_variante_tag_ir_typ(dt);
        g32 tag_val = dt->variante.hat_payload
            ? senker_variante_tag_laden(s, wert, dt)
            : senker_wert_anpassen(s, wert, tag_typ);
        g32 payload_adr = dt->variante.hat_payload
            ? senker_adresse_versetzen(s, wert, dt->variante.payload_versatz)
            : SPF_IR_WERT_UNGÜLTIG;

        g32 e_anz = bis_feld_anzahl(dt->variante.einträge);
        g32 b_ende = spf_ir_block_hinzufügen(s->speicher, r, bis_text("var_ende"))->id;

        for (g32 i = 0; i < e_anz; ++i)
        {
            SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(dt->variante.einträge, i);
            SPF_ir_anweisung_t cmp = {
                .op = SPF_IR_OP_GLEICH,
                .typ = SPF_IR_TYP_BOOL,
                .op1 = tag_val,
                .op2 = senker_konst_ganz(s, tag_typ, e->tag),
            };
            g32 b_treffer = spf_ir_block_hinzufügen(s->speicher, r, bis_text("var_arm"))->id;
            g32 b_weiter = spf_ir_block_hinzufügen(s->speicher, r, bis_text("var_weiter"))->id;
            senker_emit_verzweigung(s, senker_emit(s, cmp, true), b_treffer, b_weiter);

            s->aktueller_block = b_treffer;
            if (e->art == SYN_VARIANTE_EINTRAG_EINHEIT)
            {
                senker_ausgabe_roh_text(s, senker_ausgabe_text_bauen(s, "/", e->name, ""));
            }
            else if (e->art == SYN_VARIANTE_EINTRAG_EINZEL)
            {
                senker_ausgabe_roh_text(s, senker_ausgabe_text_bauen(s, "/", e->name, "("));
                g32 sub_val = senker_ausgabe_wert_aus_speicher(s, payload_adr, e->einzel_typ);
                senker_ausgabe_wert_teil(s, sub_val, e->einzel_typ, tiefe);
                senker_ausgabe_roh_cstr(s, ")");
            }
            else if (e->art == SYN_VARIANTE_EINTRAG_TUPEL)
            {
                senker_ausgabe_roh_text(s, senker_ausgabe_text_bauen(s, "/", e->name, "("));
                g32 t_anz = bis_feld_anzahl(e->tupel_typen);
                for (g32 k = 0; k < t_anz; ++k)
                {
                    if (k > 0)
                    {
                        senker_ausgabe_roh_cstr(s, "; ");
                    }
                    SEM_datentyp_t* sub_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(e->tupel_typen, k);
                    g64 versatz = *(g64*)bis_feld_zgr_element(e->tupel_versätze, k);
                    g32 elem_adr = senker_adresse_versetzen(s, payload_adr, versatz);
                    g32 elem_val = senker_ausgabe_wert_aus_speicher(s, elem_adr, sub_dt);
                    senker_ausgabe_wert_teil(s, elem_val, sub_dt, tiefe);
                }
                senker_ausgabe_roh_cstr(s, ")");
            }
            else if (e->art == SYN_VARIANTE_EINTRAG_FELDER)
            {
                senker_ausgabe_roh_text(s, senker_ausgabe_text_bauen(s, "/", e->name, " "));
                senker_ausgabe_wert_teil(s, payload_adr, e->felder_schablone, tiefe);
            }
            senker_emit_sprung(s, b_ende);

            s->aktueller_block = b_weiter;
        }

        // Unbekannter Tag (z. B. aus undefiniertem Speicher)
        senker_ausgabe_roh_cstr(s, "<Variante tag=");
        SPF_ir_anweisung_t tag_out = {
            .op = SPF_IR_OP_AUSGABE,
            .typ = tag_typ,
            .op1 = tag_val,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = SYN_AUSGABE_TEIL,
        };
        senker_emit(s, tag_out, false);
        senker_ausgabe_roh_cstr(s, ">");
        senker_emit_sprung(s, b_ende);

        s->aktueller_block = b_ende;
    }
    else if (dt->art == SPF_DATENTYP_ART_ZEIGER)
    {
        SEM_datentyp_t* basis = senker_ausgabe_typ_normalisieren(dt->zeiger.basis);
        g32 b_ende = spf_ir_block_hinzufügen(s->speicher, r, bis_text("zgr_ende"))->id;

        SPF_ir_anweisung_t cmp_null = {
            .op = SPF_IR_OP_GLEICH,
            .typ = SPF_IR_TYP_BOOL,
            .op1 = wert,
            .op2 = senker_konst_ganz(s, SPF_IR_TYP_ZEIGER, 0),
        };
        g32 b_null = spf_ir_block_hinzufügen(s->speicher, r, bis_text("zgr_null"))->id;
        g32 b_prüf_tiefe = spf_ir_block_hinzufügen(s->speicher, r, bis_text("zgr_tiefep"))->id;
        senker_emit_verzweigung(s, senker_emit(s, cmp_null, true), b_null, b_prüf_tiefe);

        s->aktueller_block = b_null;
        senker_ausgabe_roh_cstr(s, "<null>");
        senker_emit_sprung(s, b_ende);

        s->aktueller_block = b_prüf_tiefe;
        SPF_ir_anweisung_t cmp_t = {
            .op = SPF_IR_OP_GRÖSSER_GLEICH,
            .typ = SPF_IR_TYP_BOOL,
            .op1 = tiefe,
            .op2 = senker_konst_ganz(s, SPF_IR_TYP_G32, SPF_AUSGABE_MAX_TIEFE),
        };
        g32 b_tief = spf_ir_block_hinzufügen(s->speicher, r, bis_text("zgr_tief"))->id;
        g32 b_deref = spf_ir_block_hinzufügen(s->speicher, r, bis_text("zgr_deref"))->id;
        senker_emit_verzweigung(s, senker_emit(s, cmp_t, true), b_tief, b_deref);

        s->aktueller_block = b_tief;
        senker_ausgabe_roh_cstr(s, "&…");
        senker_emit_sprung(s, b_ende);

        s->aktueller_block = b_deref;
        senker_ausgabe_roh_cstr(s, "&");
        SPF_ir_anweisung_t t_plus = {
            .op = SPF_IR_OP_ADD_UMBRUCH,
            .typ = SPF_IR_TYP_G32,
            .op1 = tiefe,
            .op2 = senker_konst_ganz(s, SPF_IR_TYP_G32, 1),
        };
        g32 nächste_tiefe = senker_emit(s, t_plus, true);
        g32 ziel_val = senker_ausgabe_wert_aus_speicher(s, wert, basis);
        senker_ausgabe_wert_teil(s, ziel_val, basis, nächste_tiefe);
        senker_emit_sprung(s, b_ende);

        s->aktueller_block = b_ende;
    }

    if (!senker_block_abgeschlossen(s))
    {
        senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
    }
}

static void
senker_ausgabe_helfer_senken(SPF_senker_t* s)
{
    for (n64 i = 0; i < bis_sf_anzahl(&s->ausgabe_helfer); ++i)
    {
        SPF_senker_ausgabe_helfer_t* h = bis_sf_element(&s->ausgabe_helfer, i);
        if (h->gesenkt)
        {
            continue;
        }
        h->gesenkt = true;
        senker_ausgabe_helfer_rumpf_senken(s, h);
    }
}

#include "spf/senker_selbst.c"

SPF_senker_t*
spf_senker_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }

    SPF_senker_t* erg = (SPF_senker_t*)speicher->Anfordern(speicher, (g64)sizeof(SPF_senker_t));
    if (erg != NULL)
    {
        memset(erg, 0, sizeof(SPF_senker_t));
    }
    return erg;
}

void
spf_senker_init(
    BIS_speicher_t* speicher,
    SPF_senker_t* senker,
    SPF_schöpfer_t* schöpfer,
    SYN_asb_t* asb,
    SEM_t* semantik)
{
    if (speicher == NULL || senker == NULL)
    {
        return;
    }

    memset(senker, 0, sizeof(SPF_senker_t));
    senker->speicher = speicher;
    senker->schöpfer = schöpfer;
    senker->asb = asb;
    senker->semantik = semantik;
    senker->diagnostik = semantik != NULL ? semantik->diagnostik : spf_diagnostik(speicher);
    senker->modul = spf_ir_modul_erstellen(speicher);
    spf_ir_modul_init(speicher, senker->modul);

    bis_sf_init(&senker->modul_symbole);
    bis_sf_init(&senker->c_hüllen);
    bis_sf_init(&senker->hlsl_routinen);
    bis_sf_init(&senker->hlsl_aufrufe);
    bis_sf_init(&senker->ausgabe_helfer);
    bis_sf_init(&senker->abschnitte);
    bis_sf_init(&senker->abschnitt_globale);
    bis_sf_init(&senker->offene);
    senker->ausführen_id = SPF_IR_ROUTINE_UNGÜLTIG;
    bis_sf_init(&senker->selbst);
    bis_sf_init(&senker->selbst_verwendungen);
    bis_sf_init(&senker->code_verwendungen);
    senker->hat_symbol_rumpf = false;
    bis_sf_init(&senker->selbst_impl_schlüssel);
    bis_sf_init(&senker->selbst_schalen);
    senker->selbst_init_id = SPF_IR_ROUTINE_UNGÜLTIG;
    bis_sf_init(&senker->lokale_symbole);
    bis_sf_init(&senker->schleifen);
    bis_sf_init(&senker->weichen);
    bis_sf_init(&senker->final_stapel);
    bis_sf_init(&senker->markierungen);
    senker->aktueller_block = SPF_IR_BLOCK_UNGÜLTIG;
}

// Liegt der Block auf einem Kreis im Ablaufgraphen, wird er also eventuell mehrfach ausgeführt?
static w32
senker_block_in_schleife(SPF_ir_routine_t* r, g32 start, n8* gesehen, g32* offen)
{
    n64 anzahl = bis_sf_anzahl(&r->blöcke);
    memset(gesehen, 0, (size_t)anzahl);
    n64 offen_anz = 0;
    g32 aktuell = start;
    for (;;)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)aktuell);
        if (bis_sf_anzahl(&b->anweisungen) > 0)
        {
            SPF_ir_anweisung_t* ende = bis_sf_letztes(&b->anweisungen);
            g32 ziele[2] = {
                ende->op == SPF_IR_OP_SPRUNG || ende->op == SPF_IR_OP_VERZWEIGUNG ? ende->block_dann : -1,
                ende->op == SPF_IR_OP_VERZWEIGUNG ? ende->block_sonst : -1,
            };
            for (g32 i = 0; i < 2; ++i)
            {
                if (ziele[i] == start)
                {
                    return true;
                }
                if (ziele[i] >= 0 && (n64)ziele[i] < anzahl && !gesehen[ziele[i]])
                {
                    gesehen[ziele[i]] = 1;
                    offen[offen_anz++] = ziele[i];
                }
            }
        }
        if (offen_anz == 0)
        {
            return false;
        }
        aktuell = offen[--offen_anz];
    }
}

// `alloka` gibt erst am Routinenende frei. In Schleifen wandert die Anforderung deshalb in den
// Einstiegsblock; an ihrer Stelle bleibt nur das Nullen. Jeder Durchlauf benutzt denselben Platz.
// Sie kommt ganz nach vorn: Ruft der Einstieg eine Routine auf, liegen deren Ergebnisse noch in ihrem verlassenen Rahmen,
// und eine Anforderung zwischen dem Aufruf und dem Abholen der Ergebnisse gäbe diesen Speicher neu aus.
static void
senker_schleifen_allokas_hochziehen(SPF_senker_t* s, SPF_ir_routine_t* r)
{
    n64 block_anz = bis_sf_anzahl(&r->blöcke);
    if (block_anz < 2)
    {
        return;
    }
    SPF_ir_block_t* einstieg = bis_sf_element(&r->blöcke, 0);
    if (bis_sf_anzahl(&einstieg->anweisungen) == 0)
    {
        return;
    }

    n8* gesehen = s->speicher->Anfordern(s->speicher, (g64)block_anz);
    g32* offen = s->speicher->Anfordern(s->speicher, (g64)block_anz * (g64)sizeof(g32));
    BIS_SegmentFeld(SPF_ir_anweisung_t) vorn = {0};

    for (n64 bi = 1; bi < block_anz; ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        n64 a_anz = bis_sf_anzahl(&b->anweisungen);
        w32 geprüft = false;
        w32 in_schleife = false;
        for (n64 ai = 0; ai < a_anz; ++ai)
        {
            SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            if (a->op != SPF_IR_OP_ALLOKA)
            {
                continue;
            }
            if (!geprüft)
            {
                geprüft = true;
                in_schleife = senker_block_in_schleife(r, (g32)bi, gesehen, offen);
            }
            if (!in_schleife)
            {
                break;
            }
            SPF_ir_anweisung_t anforderung = *a;
            a->op = SPF_IR_OP_NULLEN;
            a->typ = SPF_IR_TYP_EINHEIT;
            a->op1 = anforderung.ziel;
            a->ziel = SPF_IR_WERT_UNGÜLTIG;
            bis_sf_hinzufügen(s->speicher, &vorn, anforderung);
        }
    }

    if (bis_sf_anzahl(&vorn) == 0)
    {
        return;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&einstieg->anweisungen); ++i)
    {
        bis_sf_hinzufügen(s->speicher, &vorn, bis_sf_wert(&einstieg->anweisungen, i));
    }
    einstieg->anweisungen.basis = vorn.basis;
}

// Anfangswerte von speicherwirt und temp_speicherwirt in der laufenden und der Standard-umgebung
static void
senker_umgebung_eingebaute_setzen(SPF_senker_t* s)
{
    if (s->standard_umgebung <= 0)
    {
        return;
    }
    // Stehen sie schon, bleibt der Code dafür da und läuft nur nicht: An ihm erkennt spf_ir_fremd_erreichbar, wohin
    // ein Speicherwirt aus der umgebung führt
    SPF_ir_block_t* danach = NULL;
    if (senker_wächst(s) && (!s->nur_anfangswerte || s->in_sitzung) && s->schöpfer->fortsetzung->speicherwirt_steht)
    {
        SPF_ir_block_t* setzen = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("wirt_setzen"));
        danach = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("wirt_steht"));
        senker_emit_verzweigung(s, senker_konst_bool(s, false), setzen->id, danach->id);
        s->aktueller_block = setzen->id;
    }
    SEM_umgebung_plan_t* plan = s->semantik->umgebung_plan;
    for (n64 i = 0; i < bis_sf_anzahl(&plan->felder); ++i)
    {
        SEM_umgebung_feld_t* feld = bis_sf_element(&plan->felder, i);
        if (!feld->eingebaut)
        {
            continue;
        }
        g32 adr = senker_adresse_versetzen(s, senker_umgebung_laden(s), feld->versatz);
        s->senkt_standard_wirt = true;
        senker_ausdruck_in_ziel_senken(s, feld->standard, adr, feld->datentyp);
        s->senkt_standard_wirt = false;
        senker_emit_kopieren(s,
            senker_adresse_versetzen(s, senker_global_adresse(s, s->standard_umgebung - 1), feld->versatz),
            adr, senker_datentyp_größe(feld->datentyp));
    }
    if (danach != NULL)
    {
        senker_emit_sprung(s, danach->id);
        s->aktueller_block = danach->id;
    }
}

static w32
senker_ist_geladenes_modul(const SPF_modul_t* m)
{
    return m != NULL && m->status == SPF_MODUL_STATUS_GELADEN && m->asb != NULL;
}

// Die geladenen Module, jedes hinter denen, die es importiert: `__init` setzt sie in dieser Reihenfolge
static SPF_modul_t**
senker_module_ordnen(SPF_senker_t* s, n64* anzahl)
{
    *anzahl = 0;
    if (s->schöpfer == NULL || s->schöpfer->module == NULL || s->schöpfer->module->geladen_anzahl == 0)
    {
        return NULL;
    }
    SPF_modul_speicher_t* ms = s->schöpfer->module;
    g64 bytes = (g64)ms->geladen_anzahl * (g64)sizeof(SPF_modul_t*);
    SPF_modul_t** erg = s->speicher->Anfordern(s->speicher, bytes);
    memset(erg, 0, (size_t)bytes);
    for (n64 i = 0; i < bis_sf_anzahl(&ms->module); ++i)
    {
        SPF_modul_t* m = bis_sf_element(&ms->module, i);
        if (senker_ist_geladenes_modul(m) && m->rang < ms->geladen_anzahl)
        {
            erg[m->rang] = m;
        }
    }
    *anzahl = ms->geladen_anzahl;
    return erg;
}

// Den Standardwert in die laufende und in die Standard-umgebung schreiben
static void
senker_umgebung_standard_setzen(SPF_senker_t* s, const SEM_umgebung_feld_t* feld)
{
    SYN_knoten_t* init = feld->standard;
    if (feld->eingebaut || init == NULL || !syn_ausdruck_gültig(init) ||
        init->art == AST_KNOTEN_AUSDRUCK_UNDEFINIERT)
    {
        return;
    }
    // Ein `#!` rechnet den Standardwert erst aus, in dem es steht
    if (s->ausführen != NULL && spf_stelle_text(&s->ausführen->spanne.von).daten == spf_stelle_text(&init->spanne.von).daten &&
        s->ausführen->spanne.von.versatz >= init->spanne.von.versatz &&
        s->ausführen->spanne.bis.versatz <= init->spanne.bis.versatz)
    {
        return;
    }
    senker_ausdruck_in_ziel_senken(
        s, init, senker_adresse_versetzen(s, senker_umgebung_laden(s), feld->versatz), feld->datentyp);
    senker_emit_kopieren(s,
        senker_adresse_versetzen(s, senker_global_adresse(s, s->standard_umgebung - 1), feld->versatz),
        senker_adresse_versetzen(s, senker_umgebung_laden(s), feld->versatz),
        senker_datentyp_größe(feld->datentyp));
}

// Zweiter Teil einer Datei in `__init`, nach ihren globalen Variablen: `#umgebung`-Standardwerte,
// dann die Anweisungen auf Dateiebene
static void
senker_datei_abschließen(SPF_senker_t* s, SEM_t* datei, SPF_ir_routine_t* init_r, g32* init_block_id)
{
    SPF_spanne_t ganze_datei = {0};
    if (datei->modul != NULL && senker_schon_gelaufen(s, datei->modul, &ganze_datei))
    {
        return;
    }
    s->aktuelle_routine = init_r;
    s->aktuelle_routine_dt = NULL;
    s->aktueller_block = *init_block_id;
    s->ort = (SPF_stelle_t){0};
    bis_sf_leeren(&s->lokale_symbole);
    bis_sf_leeren(&s->schleifen);
    bis_sf_leeren(&s->final_stapel);
    bis_sf_leeren(&s->markierungen);
    s->final_aktiv = false;

    SYN_knoten_t* anweisungen = s->nur_anfangswerte ? NULL : datei->globale_anweisungen;
    if (s->standard_umgebung > 0)
    {
        SEM_umgebung_plan_t* plan = s->semantik->umgebung_plan;
        for (n64 i = 0; i < bis_sf_anzahl(&plan->felder); ++i)
        {
            const SEM_umgebung_feld_t* feld = bis_sf_element(&plan->felder, i);
            const SEM_umgebung_feld_t* eigenes = feld;
            while (eigenes != NULL && eigenes->besitzer != datei)
            {
                eigenes = eigenes->ersetzt;
            }
            // Ein abgelöster Standard zählt nur, solange die Anweisungen dieses Moduls laufen
            if (eigenes != NULL && (eigenes == feld || anweisungen != NULL) &&
                !senker_schon_gelaufen(s, datei->modul, &eigenes->spanne))
            {
                senker_umgebung_standard_setzen(s, eigenes);
            }
        }
    }
    if (anweisungen != NULL)
    {
        senker_anweisung_senken(s, anweisungen);
    }
    *init_block_id = s->aktueller_block;
}

// Gibt den Routinen ab Nummer `ab`, die nur eine Signatur haben, einen leeren Rumpf und ordnet ihre `alloka`
static void
senker_routinen_abschließen(SPF_senker_t* s, n64 ab)
{
    for (n64 i = ab; i < bis_sf_anzahl(&s->modul->routinen); ++i)
    {
        SPF_ir_routine_t* r = bis_sf_element(&s->modul->routinen, i);
        if (bis_sf_anzahl(&r->blöcke) == 0 && !r->ist_fremd)
        {
            SPF_ir_block_t* b = spf_ir_block_hinzufügen(s->speicher, r, bis_text("einstieg"));
            s->aktuelle_routine = r;
            s->aktueller_block = b->id;
            senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
        }
        senker_schleifen_allokas_hochziehen(s, r);
    }
}

// Der Ausdruck von `#!` als eigene Routine
static void
senker_ausführen_senken(SPF_senker_t* senker)
{
    SYN_knoten_t* ausdruck = senker->ausführen->ausdruck->ausführen.ausdruck;
    SPF_ir_typ_e erg_typ = spf_ir_typ_von_datentyp(ausdruck->datentyp);
    // Ein untypisiertes Dezimalergebnis behält seine volle Genauigkeit, bis die Verwendung den Typ festlegt
    if (erg_typ == SPF_IR_TYP_D32 && (ausdruck->datentyp->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0)
    {
        erg_typ = SPF_IR_TYP_D64;
    }
    // Ein Bündel zu 32 Byte passt nicht in ein Ergebnis der VM: die Routine liefert seine Adresse
    w32 über_speicher = spf_ir_typ_ist_breites_bündel(erg_typ);
    SPF_ir_routine_t* r = spf_ir_routine_hinzufügen(
        senker->speicher, senker->modul, senker->ausführen_name, über_speicher ? SPF_IR_TYP_ZEIGER : erg_typ);
    SPF_ir_block_t* einstieg = spf_ir_block_hinzufügen(senker->speicher, r, bis_text("einstieg"));

    senker->aktuelle_routine = r;
    senker->aktueller_block = einstieg->id;
    bis_sf_leeren(&senker->lokale_symbole);
    bis_sf_leeren(&senker->schleifen);
    bis_sf_leeren(&senker->final_stapel);
    bis_sf_leeren(&senker->markierungen);
    senker->final_aktiv = false;

    g32 wert = senker_ausdruck_senken(senker, ausdruck);
    if (über_speicher)
    {
        g32 ablage = senker_emit_alloka(senker, spf_ir_typ_byte_größe(erg_typ));
        senker_emit_speichern(senker, ablage, wert, erg_typ);
        wert = ablage;
        erg_typ = SPF_IR_TYP_ZEIGER;
    }
    if (!senker_block_abgeschlossen(senker))
    {
        senker_emit_rückgabe(senker, senker_wert_anpassen(senker, wert, erg_typ));
    }
    senker->ausführen_id = r->id;
}

SPF_ir_modul_t*
spf_senker_ausführen(SPF_senker_t* senker)
{
    if (senker == NULL || senker->asb == NULL)
    {
        return NULL;
    }

    if (spf_schöpfer_ir_generierung_begonnen(
            senker->schöpfer, senker->asb->dateiname, senker->modul, senker->diagnostik) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
        spf_schöpfer_ist_abgebrochen(senker->schöpfer))
    {
        return NULL;
    }

    // Pass 1: Alle Routinen & Globale registrieren (importierte Module + Haupt-ASB)
    if (senker->schöpfer != NULL && senker->schöpfer->module != NULL)
    {
        n64 mod_anz = bis_sf_anzahl(&senker->schöpfer->module->module);
        for (n64 i = 0; i < mod_anz; ++i)
        {
            SPF_modul_t* m = bis_sf_element(&senker->schöpfer->module->module, i);
            if (senker_ist_geladenes_modul(m))
            {
                senker_asb_deklarationen_registrieren(senker, m->asb, m->schlüssel);
            }
        }
    }
    senker_asb_deklarationen_registrieren(senker, senker->asb, bis_text(""));
    senker_impls_und_generiks_registrieren(senker);

    // Platz für die Standard-umgebung, aus der `Umgebung`-Werte ihre `#umgebung`-Felder beziehen
    if (senker->semantik != NULL && senker->semantik->umgebung_typ != NULL &&
        bis_sf_anzahl(&senker->semantik->umgebung_plan->felder) > 0)
    {
        SPF_ir_global_t* g = spf_ir_global_hinzufügen(
            senker->speicher, senker->modul, bis_text("__standard_umgebung"), SPF_IR_TYP_ZEIGER,
            senker->semantik->umgebung_typ->größe, 16);
        senker->standard_umgebung = g->id + 1;
    }

    // Interne __init Routine fuer globale Variablen-Initialisierungen
    SPF_ir_routine_t* init_r = spf_ir_routine_hinzufügen(
        senker->speicher, senker->modul, bis_text("__init"), SPF_IR_TYP_EINHEIT);
    SPF_ir_block_t* init_b = spf_ir_block_hinzufügen(senker->speicher, init_r, bis_text("einstieg"));
    g32 init_block_id = init_b->id;
    senker->modul->init_routine_id = init_r->id;

    // Die Speicherwirte zuerst: schon globale Initialisierungen dürfen anfordern
    senker->aktuelle_routine = init_r;
    senker->aktueller_block = init_block_id;
    senker_umgebung_eingebaute_setzen(senker);
    init_block_id = senker->aktueller_block;

    // Pass 2: Alle Routinenruempfe & globale Initialisierungen senken
    n64 mod_anz = 0;
    SPF_modul_t** module = senker_module_ordnen(senker, &mod_anz);
    for (n64 i = 0; i < mod_anz; ++i)
    {
        if (module[i] != NULL)
        {
            senker_asb_rümpfe_senken(senker, module[i], module[i]->asb, init_r, &init_block_id);
            senker_datei_abschließen(senker, module[i]->semantik, init_r, &init_block_id);
        }
    }
    senker_asb_rümpfe_senken(senker, NULL, senker->asb, init_r, &init_block_id);
    if (senker->semantik != NULL)
    {
        senker_datei_abschließen(senker, senker->semantik, init_r, &init_block_id);
    }
    senker_impls_und_generiks_senken(senker);

    // Sicherheitsmodus & Umgebungsgröße ins IR-Modul schreiben
    senker->modul->sicherheits_modus = senker->sicherheits_modus;
    senker->modul->umgebung_größe = (senker->semantik != NULL && senker->semantik->umgebung_typ != NULL)
        ? senker->semantik->umgebung_typ->größe
        : 64;

    senker->aktuelle_routine = init_r;
    senker->aktueller_block = init_block_id;
    senker->ort = (SPF_stelle_t){0};

    // __init sauber mit RÜCKGABE abschliessen
    if (!senker_block_abgeschlossen(senker))
    {
        senker_emit_rückgabe(senker, SPF_IR_WERT_UNGÜLTIG);
    }
    if (senker->ausführen != NULL)
    {
        senker_ausführen_senken(senker);
    }

    // Hilfsroutinen für strukturiertes `#ausgabe` senken (inkl. verschachtelter Typen)
    senker_ausgabe_helfer_senken(senker);

    // Die Tabellen zuerst: Wer über Metadaten ruft, hängt von den Routinen darin ab
    senker_selbst_abschließen(senker);
    senker_globale_ordnen(senker, init_r);
    senker_selbst_in_init(senker);
    senker_c_hüllen_senken(senker);
    senker_hlsl_übersetzen(senker);

    senker_routinen_abschließen(senker, 0);

    if (spf_schöpfer_hat_empfänger(senker->schöpfer))
    {
        for (n64 i = 0; i < bis_sf_anzahl(&senker->modul->routinen); ++i)
        {
            SPF_ir_routine_t* r = bis_sf_element(&senker->modul->routinen, i);
            if (r->ist_fremd)
            {
                continue;
            }
            SPF_ereignis_t ereignis = {
                .art = SPF_EREIGNIS_ART_ROUTINE_ERZEUGT,
                .quelle = bis_text(""),
                .routine = {
                    .name = r->name,
                    .blöcke = (g32)bis_sf_anzahl(&r->blöcke),
                    .befehle = spf_ir_routine_befehle(r),
                    .komplexität = spf_ir_routine_komplexität(r),
                    .dauer_ns = r->senken_ns,
                },
            };
            if (spf_schöpfer_ereignis_melden(senker->schöpfer, &ereignis) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
                spf_schöpfer_ist_abgebrochen(senker->schöpfer))
            {
                break;
            }
        }
    }

    spf_schöpfer_ir_generierung_beendet(
        senker->schöpfer, senker->asb->dateiname, senker->modul, senker->diagnostik);

    return senker->modul;
}

SPF_ir_routine_t*
spf_senker_ausdruck_nachreichen(
    SPF_senker_t* s,
    BIS_text_t routine_name,
    SYN_knoten_t* ausdruck,
    SEM_symbol_t* const* variablen,
    g32 variablen_anzahl,
    g32* vorher_id)
{
    n64 vorher = bis_sf_anzahl(&s->modul->routinen);
    *vorher_id = SPF_IR_ROUTINE_UNGÜLTIG;
    senker_impls_und_generiks_registrieren(s);
    senker_impls_und_generiks_senken(s);

    g64 größe = senker_ist_größenlos(ausdruck->datentyp) ? 0 : senker_datentyp_größe(ausdruck->datentyp);
    SPF_ir_routine_t* r = spf_ir_routine_hinzufügen(
        s->speicher, s->modul, routine_name, größe > 0 ? SPF_IR_TYP_ZEIGER : SPF_IR_TYP_EINHEIT);
    s->aktuelle_routine = r;
    s->aktuelle_routine_dt = NULL;
    s->aktueller_block = spf_ir_block_hinzufügen(s->speicher, r, bis_text("einstieg"))->id;
    bis_sf_leeren(&s->lokale_symbole);
    bis_sf_leeren(&s->schleifen);
    bis_sf_leeren(&s->weichen);
    bis_sf_leeren(&s->final_stapel);
    bis_sf_leeren(&s->markierungen);
    s->final_aktiv = false;
    senker_routine_beginnen(s, ausdruck);
    for (g32 i = 0; i < variablen_anzahl; ++i)
    {
        SPF_ir_anweisung_t parameter = {
            .op = SPF_IR_OP_PARAMETER,
            .typ = SPF_IR_TYP_ZEIGER,
            .op1 = SPF_IR_WERT_UNGÜLTIG,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = i,
        };
        bis_sf_hinzufügen(s->speicher, &r->parameter_typen, SPF_IR_TYP_ZEIGER);
        bis_sf_hinzufügen(s->speicher, &r->parameter_namen, variablen[i]->name);
        bis_sf_hinzufügen(s->speicher, &r->parameter_nische, false);
        SPF_senker_symbol_eintrag_t eintrag = {
            .symbol = variablen[i],
            .name = variablen[i]->name,
            .wert_id = senker_emit(s, parameter, true),
            .global_id = -1,
            .routine_id = SPF_IR_ROUTINE_UNGÜLTIG,
            .datentyp = variablen[i]->datentyp,
        };
        bis_sf_hinzufügen(s->speicher, &s->lokale_symbole, eintrag);
    }
    g32 ziel = SPF_IR_WERT_UNGÜLTIG;
    if (größe > 0)
    {
        ziel = senker_emit_alloka(s, größe);
        senker_ausdruck_in_ziel_senken(s, ausdruck, ziel, ausdruck->datentyp);
    }
    else
    {
        senker_ausdruck_senken(s, ausdruck);
    }
    if (!senker_block_abgeschlossen(s))
    {
        senker_emit_rückgabe(s, ziel);
    }

    senker_ausgabe_helfer_senken(s);
    if (s->selbst_gefüllt < bis_sf_anzahl(&s->selbst) || (!s->selbst_aufrufbar && senker_selbst_wird_gerufen(s)))
    {
        // `__selbst_init` ist schon gelaufen: neue Tabellen füllt eine eigene Routine
        s->selbst_init_id = senker_selbst_routine(s, "__selbst_nachgereicht")->id;
        senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
        senker_selbst_abschließen(s);
        *vorher_id = s->selbst_init_id;
    }
    senker_c_hüllen_senken(s);
    if (spf_diagnostik_hat_fehler(*s->diagnostik))
    {
        // Die Routinen sind schon eingetragen; mit einem Rumpf, der scheitert, bleibt das Modul gültig
        for (n64 i = vorher; i < bis_sf_anzahl(&s->modul->routinen); ++i)
        {
            SPF_ir_routine_t* neu = bis_sf_element(&s->modul->routinen, i);
            bis_sf_leeren(&neu->blöcke);
            s->aktuelle_routine = neu;
            s->aktueller_block = spf_ir_block_hinzufügen(s->speicher, neu, bis_text("einstieg"))->id;
            s->ort = (SPF_stelle_t){0};
            senker_emit_panik(s, "Diese Routine ließ sich nicht übersetzen");
        }
        *vorher_id = SPF_IR_ROUTINE_UNGÜLTIG;
        r = NULL;
    }
    senker_routinen_abschließen(s, vorher);
    return r;
}
