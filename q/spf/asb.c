#include "spf/asb.h"
#include "bis/feld.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include <string.h>

g64 global_asb_knoten_id = 0;

SYN_muster_t*
syn_muster(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_muster_knoten_t* muster, Syn_Ausdruck* wächter, SYN_knoten_t* anweisung)
{
    SYN_muster_t* erg = speicher->Anfordern(speicher, sizeof(SYN_muster_t));
    memset(erg, 0, sizeof(SYN_muster_t));
    erg->spanne = spanne;
    erg->muster = muster;
    erg->wächter = wächter;
    erg->anweisung = anweisung;
    return erg;
}

SYN_muster_knoten_t*
syn_muster_knoten(BIS_speicher_t* speicher, SYN_muster_art_e art, SPF_spanne_t spanne)
{
    SYN_muster_knoten_t* erg = speicher->Anfordern(speicher, sizeof(SYN_muster_knoten_t));
    memset(erg, 0, sizeof(SYN_muster_knoten_t));
    erg->art = art;
    erg->spanne = spanne;
    if (art == SYN_MUSTER_VARIANTE)
    {
        erg->variante.aufgelöster_index = -1;
    }
    return erg;
}

SYN_muster_feld_t*
syn_muster_feld(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name, SYN_muster_knoten_t* muster)
{
    SYN_muster_feld_t* erg = speicher->Anfordern(speicher, sizeof(SYN_muster_feld_t));
    memset(erg, 0, sizeof(SYN_muster_feld_t));
    erg->spanne = spanne;
    erg->name = name;
    erg->muster = muster;
    return erg;
}

SYN_variante_eintrag_t*
syn_variante_eintrag(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name, SYN_variante_eintrag_art_e art)
{
    SYN_variante_eintrag_t* erg = speicher->Anfordern(speicher, sizeof(SYN_variante_eintrag_t));
    memset(erg, 0, sizeof(SYN_variante_eintrag_t));
    erg->spanne = spanne;
    erg->name = name;
    erg->art = art;
    return erg;
}

SYN_rückgabe_eintrag_t*
syn_rückgabe_eintrag(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name, SYN_knoten_t* spezifizierung)
{
    SYN_rückgabe_eintrag_t* erg = speicher->Anfordern(speicher, sizeof(SYN_rückgabe_eintrag_t));
    memset(erg, 0, sizeof(SYN_rückgabe_eintrag_t));
    erg->spanne = spanne;
    erg->name = name;
    erg->spezifizierung = spezifizierung;
    return erg;
}

SYN_ergo_eintrag_t*
syn_ergo_eintrag(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name, w32 ist_benamt, SYN_knoten_t* ausdruck)
{
    SYN_ergo_eintrag_t* erg = speicher->Anfordern(speicher, sizeof(SYN_ergo_eintrag_t));
    memset(erg, 0, sizeof(SYN_ergo_eintrag_t));
    erg->spanne = spanne;
    erg->name = name;
    erg->ist_benamt = ist_benamt;
    erg->ausdruck = ausdruck;
    return erg;
}

SYN_bindung_ziel_t*
syn_bindung_ziel(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name, w32 ist_platzhalter, SYN_bindung_art_e art, SYN_knoten_t* spezifizierung)
{
    SYN_bindung_ziel_t* erg = speicher->Anfordern(speicher, sizeof(SYN_bindung_ziel_t));
    memset(erg, 0, sizeof(SYN_bindung_ziel_t));
    erg->spanne = spanne;
    erg->name = name;
    erg->ist_platzhalter = ist_platzhalter;
    erg->art = art;
    erg->ist_deklaration = !ist_platzhalter && art != SYN_BINDUNG_ZUWEISEN;
    erg->spezifizierung = spezifizierung;
    return erg;
}

SYN_generik_param_t*
syn_generik_param(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    BIS_text_t name,
    w32 ist_konst,
    SYN_knoten_t* konst_typ,
    BIS_Feld(SYN_knoten_t*) schranken,
    SYN_knoten_t* standard_typ)
{
    SYN_generik_param_t* erg = speicher->Anfordern(speicher, sizeof(SYN_generik_param_t));
    memset(erg, 0, sizeof(SYN_generik_param_t));
    erg->spanne = spanne;
    erg->name = name;
    erg->ist_konst = ist_konst;
    erg->konst_typ = konst_typ;
    erg->schranken = schranken;
    erg->standard_typ = standard_typ;
    erg->argument_position = -1;
    return erg;
}

SYN_wobei_schranke_t*
syn_wobei_schranke(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    SYN_knoten_t* ziel_spez,
    BIS_Feld(SYN_knoten_t*) schranken)
{
    SYN_wobei_schranke_t* erg = speicher->Anfordern(speicher, sizeof(SYN_wobei_schranke_t));
    memset(erg, 0, sizeof(SYN_wobei_schranke_t));
    erg->spanne = spanne;
    erg->ziel_spez = ziel_spez;
    erg->schranken = schranken;
    return erg;
}

SYN_vertrag_typ_t*
syn_vertrag_typ(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    BIS_text_t name,
    BIS_Feld(SYN_knoten_t*) schranken)
{
    SYN_vertrag_typ_t* erg = speicher->Anfordern(speicher, sizeof(SYN_vertrag_typ_t));
    memset(erg, 0, sizeof(SYN_vertrag_typ_t));
    erg->spanne = spanne;
    erg->name = name;
    erg->schranken = schranken;
    return erg;
}

SYN_marke_t*
syn_marke(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t wert)
{
    SYN_marke_t* erg = speicher->Anfordern(speicher, sizeof(SYN_marke_t));

    erg->spanne = spanne;
    erg->wert = wert;

    return erg;
}

SYN_knoten_t*
syn_knoten(BIS_speicher_t* speicher, g32 art, g32 kategorie, SPF_spanne_t spanne)
{
    SYN_knoten_t* erg = speicher->Anfordern(speicher, sizeof(SYN_knoten_t));
    erg->id = ++global_asb_knoten_id;
    erg->art = art;
    erg->kategorie = kategorie;
    erg->spanne = spanne;
    erg->symbol = NULL;
    erg->datentyp = NULL;
    erg->fehler_gemeldet = false;
    erg->herkunft_zone = NULL;
    memset(erg->eingriffe, 0, sizeof(erg->eingriffe));
    return erg;
}
// ausdruck {{{
// Bytes eines Ausdrucks dieser Art. Routine, Aufruf, Vertrag und Einbettung sind viel größer als der Rest, und ein
// Programm mit Wieland hat fast eine Million Knoten. Alle übrigen Arten sind gleich groß, denn ein Knoten darf seine
// Art an Ort und Stelle wechseln (semantik_mit.c). Einen Ausdruck darum nie als Ganzes kopieren (`*a = *b`)
static g64
syn_ausdruck_größe(g32 art)
{
#define SYN_BYTES(FALL) ((g64)sizeof(((SYN_ausdruck_t*)0)->FALL))
    switch (art)
    {
        case AST_KNOTEN_AUSDRUCK_ROUTINE: return SYN_BYTES(routine);
        case AST_KNOTEN_AUSDRUCK_AUFRUF: return SYN_BYTES(aufruf);
        case AST_KNOTEN_AUSDRUCK_VERTRAG: return SYN_BYTES(vertrag);
        case AST_KNOTEN_AUSDRUCK_EINBETTEN: return SYN_BYTES(einbetten);
        default: return SYN_BYTES(binär);
    }
#undef SYN_BYTES
}

SYN_knoten_t*
syn_ausdruck(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne)
{
    SYN_knoten_t* erg = syn_knoten(speicher, art, AST_KNOTEN_KATEGORIE_AUSDRUCK, spanne);
    g64 größe = syn_ausdruck_größe(art);
#ifdef SSS_GIFT
    // Prüfbau: wer einen Fall liest, den die Art nicht hat, bekommt Unsinn statt null
    erg->ausdruck = speicher->Anfordern(speicher, sizeof(SYN_ausdruck_t));
    memset(erg->ausdruck, 0xDD, sizeof(SYN_ausdruck_t));
#else
    erg->ausdruck = speicher->Anfordern(speicher, größe);
#endif
    memset(erg->ausdruck, 0, (size_t)größe);
    return erg;
}

SYN_knoten_t*
syn_ausdruck_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_UNGÜLTIG, spanne);
    return erg;
}

SYN_knoten_t*
syn_ausdruck_ganzzahl(BIS_speicher_t* speicher, SPF_spanne_t spanne, g64 wert)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_GANZZAHL, spanne);
    erg->ausdruck->ganzzahl.wert = wert;
    erg->ausdruck->ganzzahl.normiert = wert;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_dezimalzahl(BIS_speicher_t* speicher, SPF_spanne_t spanne, d64 wert)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_DEZIMALZAHL, spanne);
    erg->ausdruck->dezimalzahl.wert = wert;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_bezeichner(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t wert)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_BEZEICHNER, spanne);
    erg->ausdruck->bezeichner.wert = wert;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_text(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t wert)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_TEXT, spanne);
    erg->ausdruck->text.wert = wert;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_binär(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 op, SYN_knoten_t* links, SYN_knoten_t* rechts)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_BINÄR, spanne);
    erg->ausdruck->binär.op = op;
    erg->ausdruck->binär.links = links;
    erg->ausdruck->binär.rechts = rechts;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_unär(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 op, SYN_knoten_t* ausdruck)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_UNÄR, spanne);
    erg->ausdruck->unär.op = op;
    erg->ausdruck->unär.ausdruck = ausdruck;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_klammer(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_KLAMMER, spanne);
    erg->ausdruck->klammer.ausdruck = ausdruck;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_index(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis, SYN_knoten_t* index)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_INDEX, spanne);
    erg->ausdruck->index.basis = basis;
    erg->ausdruck->index.index = index;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_eigenschaft(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis, SYN_knoten_t* eigenschaft)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_EIGENSCHAFT, spanne);
    erg->ausdruck->eigenschaft.basis = basis;
    erg->ausdruck->eigenschaft.eigenschaft = eigenschaft;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_aufruf(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis, BIS_Feld(SYN_knoten_t*) argumente)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_AUFRUF, spanne);
    erg->ausdruck->aufruf.basis = basis;
    erg->ausdruck->aufruf.argumente = argumente;
    return erg;
}

SYN_knoten_t*
syn_rechenschritt(SYN_knoten_t* knoten)
{
    return knoten != NULL && knoten->art == AST_KNOTEN_AUSDRUCK_AUFRUF && knoten->ausdruck != NULL &&
            knoten->ausdruck->aufruf.rechenschritt != NULL
        ? knoten->ausdruck->aufruf.rechenschritt
        : knoten;
}

SYN_knoten_t*
syn_ausdruck_variadisch(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_knoten_t*) elemente, w32 ist_spreizung)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_VARIADISCH, spanne);
    erg->ausdruck->variadisch.elemente = elemente;
    erg->ausdruck->variadisch.ist_spreizung = ist_spreizung;
    return erg;
}

w32
syn_parameter_ist_variadisch(SYN_knoten_t* parameter)
{
    return parameter != NULL && parameter->deklaration != NULL &&
           Spezifizierung_Gültig(parameter->deklaration->spezifizierung) &&
           parameter->deklaration->spezifizierung->spezifizierung->ist_variadisch;
}

w32
syn_parameter_ist_c_variadisch(SYN_knoten_t* parameter)
{
    return parameter != NULL && parameter->deklaration != NULL &&
           parameter->deklaration->spezifizierung != NULL &&
           parameter->deklaration->spezifizierung->spezifizierung != NULL &&
           parameter->deklaration->spezifizierung->spezifizierung->ist_c_variadisch;
}

SYN_knoten_t*
syn_ausdruck_ausführen(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_AUSFÜHREN, spanne);
    erg->ausdruck->ausführen.ausdruck = ausdruck;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_reihe(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* min, SYN_knoten_t* max)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_REIHE, spanne);
    erg->ausdruck->reihe.min = min;
    erg->ausdruck->reihe.max = max;
    return erg;
}

w32
syn_ist_teilsicht(const SYN_knoten_t* knoten)
{
    return knoten != NULL && knoten->art == AST_KNOTEN_AUSDRUCK_INDEX && knoten->ausdruck != NULL &&
        knoten->ausdruck->index.index != NULL && knoten->ausdruck->index.index->art == AST_KNOTEN_AUSDRUCK_REIHE;
}

SYN_knoten_t*
syn_ausdruck_import(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_glied_t* raute, BIS_text_t dateiname)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_IMPORT, spanne);
    erg->ausdruck->import.raute = raute;
    erg->ausdruck->import.dateiname = dateiname;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_code(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_code_t* code)
{
    SYN_knoten_t* erg = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_CODE, spanne);
    erg->ausdruck->code = code;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_einbetten(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t dateiname, BIS_text_t quellpfad)
{
    SYN_knoten_t* erg = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_EINBETTEN, spanne);
    erg->ausdruck->einbetten.dateiname = dateiname;
    erg->ausdruck->einbetten.quellpfad = quellpfad;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_kompositum(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_ausdruck_kompositum_eigenschaft_t*) eigenschaften, w32 ist_benamt, SYN_knoten_t* spezifizierung)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_KOMPOSITUM, spanne);
    erg->ausdruck->kompositum.eigenschaften = eigenschaften;
    erg->ausdruck->kompositum.ist_benamt = ist_benamt;
    erg->ausdruck->kompositum.spezifizierung = spezifizierung;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_routine(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_knoten_t*) parameter, SYN_knoten_t* rückgabe, SYN_knoten_t* rumpf)
{
    SYN_knoten_t* erg = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_ROUTINE, spanne);
    erg->ausdruck->routine.parameter = parameter;
    erg->ausdruck->routine.rückgabe = rückgabe;
    erg->ausdruck->routine.rumpf = rumpf;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_schablone(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_knoten_t*) eigenschaften)
{
    SYN_knoten_t* erg = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_SCHABLONE, spanne);
    erg->ausdruck->schablone.eigenschaften = eigenschaften;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_vereinigung(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_knoten_t*) eigenschaften)
{
    SYN_knoten_t* erg = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_VEREINIGUNG, spanne);
    erg->ausdruck->vereinigung.eigenschaften = eigenschaften;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_variante(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* tag_typ, BIS_Feld(SYN_variante_eintrag_t*) einträge)
{
    SYN_knoten_t* erg = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_VARIANTE, spanne);
    erg->ausdruck->variante.tag_typ = tag_typ;
    erg->ausdruck->variante.einträge = einträge;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_variante_kurz(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name)
{
    SYN_knoten_t* erg = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ, spanne);
    erg->ausdruck->variante_kurz.name = name;
    erg->ausdruck->variante_kurz.aufgelöster_index = -1;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_variante_konstrukt(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis, SYN_knoten_t* kompositum)
{
    SYN_knoten_t* erg = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT, spanne);
    erg->ausdruck->variante_konstrukt.basis = basis;
    erg->ausdruck->variante_konstrukt.kompositum = kompositum;
    erg->ausdruck->variante_konstrukt.aufgelöster_index = -1;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_weiche(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck, BIS_Feld(SYN_muster_t*) muster)
{
    SYN_knoten_t* erg = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_WEICHE, spanne);
    erg->ausdruck->weiche.ausdruck = ausdruck;
    erg->ausdruck->weiche.muster = muster;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_oder_ergo(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck)
{
    SYN_knoten_t* erg = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_ODER_ERGO, spanne);
    erg->ausdruck->oder_ergo.ausdruck = ausdruck;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_vertrag(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    BIS_Feld(SYN_knoten_t*) super_verträge,
    BIS_Feld(SYN_knoten_t*) methoden,
    BIS_Feld(SYN_vertrag_typ_t*) assoziierte_typen,
    BIS_Feld(SYN_knoten_t*) assoziierte_konstanten)
{
    SYN_knoten_t* erg = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_VERTRAG, spanne);
    erg->ausdruck->vertrag.super_verträge = super_verträge;
    erg->ausdruck->vertrag.methoden = methoden;
    erg->ausdruck->vertrag.assoziierte_typen = assoziierte_typen;
    erg->ausdruck->vertrag.assoziierte_konstanten = assoziierte_konstanten;
    erg->ausdruck->vertrag.annahmen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    return erg;
}

SYN_knoten_t*
syn_ausdruck_typ_alias(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ziel)
{
    SYN_knoten_t* erg = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_TYP_ALIAS, spanne);
    erg->ausdruck->typ_alias.ziel = ziel;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_generik_instanz(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    SYN_knoten_t* basis,
    BIS_Feld(SYN_knoten_t*) typ_argumente)
{
    SYN_knoten_t* erg = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_GENERIK_INSTANZ, spanne);
    erg->ausdruck->generik_instanz.basis = basis;
    erg->ausdruck->generik_instanz.typ_argumente = typ_argumente;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_typ_als(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* typ_spez, SYN_knoten_t* vertrag_spez)
{
    SYN_knoten_t* erg = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_TYP_ALS, spanne);
    erg->ausdruck->typ_als.typ_spez = typ_spez;
    erg->ausdruck->typ_als.vertrag_spez = vertrag_spez;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_typ(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* spezifizierung)
{
    SYN_knoten_t* erg = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_TYP, spanne);
    erg->ausdruck->typ.spezifizierung = spezifizierung;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_undefiniert(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    return syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_UNDEFINIERT, spanne);
}

w32 syn_ausdruck_gültig(Syn_Ausdruck* ausdruck)
{
    w32 erg = (ausdruck != NULL) && (ausdruck->art != AST_KNOTEN_AUSDRUCK_UNGÜLTIG);
    return erg;
}
// }}}
// spezifizierung {{{
SYN_knoten_t*
syn_spezifizierung(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne)
{
    SYN_knoten_t* erg =  syn_knoten(speicher, art, AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG, spanne);
    erg->spezifizierung = speicher->Anfordern(speicher, sizeof(SYN_spezifizierung_t));
    memset(erg->spezifizierung, 0, sizeof(SYN_spezifizierung_t));
    erg->spezifizierung->größe = 0;
    return erg;
}

SYN_knoten_t*
syn_spezifizierung_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    SYN_knoten_t* erg = syn_spezifizierung(speicher, AST_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG, spanne);
    return erg;
}

SYN_knoten_t*
syn_spezifizierung_bezeichner(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name)
{
    SYN_knoten_t* erg = syn_spezifizierung(speicher, AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, spanne);
    erg->spezifizierung->bezeichner.name = name;
    return erg;
}

SYN_knoten_t*
syn_spezifizierung_feld(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis, SYN_knoten_t* index)
{
    SYN_knoten_t* erg = syn_spezifizierung(speicher, AST_KNOTEN_SPEZIFIZIERUNG_FELD, spanne);
    erg->spezifizierung->feld.basis = basis;
    erg->spezifizierung->feld.index = index;
    return erg;
}

SYN_knoten_t*
syn_spezifizierung_zeiger(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis)
{
    SYN_knoten_t* erg = syn_spezifizierung(speicher, AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER, spanne);
    erg->spezifizierung->zeiger.basis = basis;
    return erg;
}

SYN_knoten_t*
syn_spezifizierung_routine(BIS_speicher_t* speicher, SPF_spanne_t spanne,
    BIS_Feld(SYN_knoten_t*) parameter, SYN_knoten_t* rückgabe)
{
    SYN_knoten_t* erg = syn_spezifizierung(speicher, AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE, spanne);
    erg->spezifizierung->routine.parameter = parameter;
    erg->spezifizierung->routine.rückgabe = rückgabe;
    return erg;
}

SYN_knoten_t*
syn_spezifizierung_dyn(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* vertrag_spez)
{
    SYN_knoten_t* erg = syn_spezifizierung(speicher, AST_KNOTEN_SPEZIFIZIERUNG_DYN, spanne);
    erg->spezifizierung->dyn.vertrag_spez = vertrag_spez;
    return erg;
}

SYN_knoten_t*
syn_spezifizierung_assoziiert(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    SYN_knoten_t* basis_spez,
    SYN_knoten_t* vertrag_spez,
    BIS_text_t name)
{
    SYN_knoten_t* erg = syn_spezifizierung(speicher, AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT, spanne);
    erg->spezifizierung->assoziiert.basis_spez = basis_spez;
    erg->spezifizierung->assoziiert.vertrag_spez = vertrag_spez;
    erg->spezifizierung->assoziiert.name = name;
    erg->spezifizierung->assoziiert.typ_argumente = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    return erg;
}
// }}}
// deklaration {{{
SYN_knoten_t*
syn_deklaration(BIS_speicher_t* speicher, g32 art,
    SPF_spanne_t spanne, BIS_Feld(Syn_Ausdruck) namen,
    SYN_knoten_t* spezifizierung, SYN_knoten_t* initialisierung)
{
    SYN_knoten_t* erg = syn_knoten(speicher, art, AST_KNOTEN_KATEGORIE_DEKLARATION, spanne);
    erg->deklaration = speicher->Anfordern(speicher, sizeof(SYN_deklaration_t));
    memset(erg->deklaration, 0, sizeof(SYN_deklaration_t));
    erg->deklaration->namen = namen;
    erg->deklaration->spezifizierung = spezifizierung;
    erg->deklaration->initialisierung = initialisierung;
    erg->deklaration->symbol = NULL;
    return erg;
}

Syn_Deklaration*
syn_deklaration_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    SYN_knoten_t* erg = syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_UNGÜLTIG,
        spanne, bis_feld_zgr(speicher, 0),
        syn_spezifizierung_ungültig(speicher, spanne),
        syn_ausdruck_ungültig(speicher, spanne));
    return erg;
}

Syn_Deklaration*
syn_deklaration_variable(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    BIS_Feld(Syn_Ausdruck) namen,
    Syn_Spezifizierung* spezifizierung,
    Syn_Ausdruck* initialisierung)
{
    Syn_Deklaration* erg = syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_VARIABLE,
        spanne,
        namen,
        spezifizierung,
        initialisierung);
    return erg;
}

Syn_Deklaration*
syn_deklaration_routine(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    BIS_Feld(Syn_Ausdruck) namen,
    Syn_Spezifizierung* spezifizierung,
    Syn_Ausdruck* ausdruck)
{
    Syn_Deklaration* erg = syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_ROUTINE,
        spanne,
        namen,
        spezifizierung,
        syn_ausdruck_ungültig(speicher, spanne));
    erg->deklaration->routine.ausdruck = ausdruck;
    return erg;
}

Syn_Deklaration*
syn_deklaration_schablone(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    BIS_Feld(Syn_Ausdruck) namen,
    BIS_Feld(Syn_Ausdruck) eigenschaften)
{
    Syn_Deklaration* erg = syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_SCHABLONE,
        spanne,
        namen,
        syn_spezifizierung_ungültig(speicher, spanne),
        syn_ausdruck_ungültig(speicher, spanne));
    erg->deklaration->schablone.eigenschaften = eigenschaften;
    return erg;
}

Syn_Deklaration*
syn_deklaration_vereinigung(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    BIS_Feld(Syn_Ausdruck) namen,
    BIS_Feld(Syn_Ausdruck) eigenschaften)
{
    Syn_Deklaration* erg = syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_VEREINIGUNG,
        spanne,
        namen,
        syn_spezifizierung_ungültig(speicher, spanne),
        syn_ausdruck_ungültig(speicher, spanne));
    erg->deklaration->vereinigung.eigenschaften = eigenschaften;
    return erg;
}

Syn_Deklaration*
syn_deklaration_import(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    BIS_Feld(Syn_Ausdruck) namen,
    Syn_Ausdruck* ausdruck)
{
    Syn_Deklaration* erg = syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_IMPORT,
        spanne,
        namen,
        syn_spezifizierung_ungültig(speicher, spanne),
        syn_ausdruck_ungültig(speicher, spanne));
    erg->deklaration->import.ausdruck = ausdruck;
    return erg;
}

Syn_Deklaration*
syn_deklaration_variante(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    BIS_Feld(Syn_Ausdruck) namen,
    Syn_Ausdruck* ausdruck)
{
    Syn_Deklaration* erg = syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_VARIANTE,
        spanne,
        namen,
        syn_spezifizierung_ungültig(speicher, spanne),
        syn_ausdruck_ungültig(speicher, spanne));
    erg->deklaration->variante.ausdruck = ausdruck;
    return erg;
}

Syn_Deklaration*
syn_deklaration_vertrag(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    BIS_Feld(Syn_Ausdruck) namen,
    Syn_Ausdruck* ausdruck)
{
    Syn_Deklaration* erg = syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_VERTRAG,
        spanne,
        namen,
        syn_spezifizierung_ungültig(speicher, spanne),
        syn_ausdruck_ungültig(speicher, spanne));
    erg->deklaration->vertrag.ausdruck = ausdruck;
    return erg;
}

Syn_Deklaration*
syn_deklaration_fremd(
    BIS_speicher_t* speicher,
    AST_knoten_art_e art,
    SPF_spanne_t spanne,
    BIS_Feld(Syn_Ausdruck) namen)
{
    return syn_deklaration(speicher,
        art,
        spanne,
        namen,
        syn_spezifizierung_ungültig(speicher, spanne),
        syn_ausdruck_ungültig(speicher, spanne));
}

Syn_Deklaration*
syn_deklaration_typ_alias(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    BIS_Feld(Syn_Ausdruck) namen,
    SYN_knoten_t* ziel)
{
    Syn_Deklaration* erg = syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_TYP_ALIAS,
        spanne,
        namen,
        syn_spezifizierung_ungültig(speicher, spanne),
        syn_ausdruck_ungültig(speicher, spanne));
    erg->deklaration->typ_alias.ziel = ziel;
    return erg;
}

Syn_Deklaration*
syn_deklaration_impl(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    SYN_knoten_t* vertrag_spez,
    SYN_knoten_t* ziel_spez,
    BIS_Feld(SYN_knoten_t*) methoden,
    BIS_Feld(SYN_knoten_t*) assoziierte_typen,
    BIS_Feld(SYN_knoten_t*) assoziierte_konstanten)
{
    Syn_Deklaration* erg = syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_IMPL,
        spanne,
        bis_feld_zgr(speicher, sizeof(SYN_knoten_t)),
        syn_spezifizierung_ungültig(speicher, spanne),
        syn_ausdruck_ungültig(speicher, spanne));
    erg->deklaration->impl.vertrag_spez = vertrag_spez;
    erg->deklaration->impl.ziel_spez = ziel_spez;
    erg->deklaration->impl.methoden = methoden;
    erg->deklaration->impl.assoziierte_typen = assoziierte_typen;
    erg->deklaration->impl.assoziierte_konstanten = assoziierte_konstanten;
    return erg;
}

Syn_Deklaration*
syn_deklaration_umgebung_feld(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    BIS_Feld(Syn_Ausdruck) namen,
    SYN_knoten_t* spezifizierung,
    SYN_knoten_t* initialisierung)
{
    return syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_UMGEBUNG_FELD,
        spanne,
        namen,
        spezifizierung,
        initialisierung);
}
// }}}
// anweisung {{{
SYN_knoten_t*
syn_anweisung(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne)
{
    SYN_knoten_t* erg = syn_knoten(speicher, art, AST_KNOTEN_KATEGORIE_ANWEISUNG, spanne);
    erg->anweisung = speicher->Anfordern(speicher, sizeof(SYN_anweisung_t));
    memset(erg->anweisung, 0, sizeof(SYN_anweisung_t));
    return erg;
}

SYN_knoten_t*
syn_anweisung_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_UNGÜLTIG, spanne);
    return erg;
}

SYN_knoten_t*
syn_anweisung_zuweisung(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_glied_t* op,
    SYN_knoten_t* links, SYN_knoten_t* rechts)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_ZUWEISUNG, spanne);
    erg->anweisung->zuweisung.op = op;
    erg->anweisung->zuweisung.links = links;
    erg->anweisung->zuweisung.rechts = rechts;
    return erg;
}

SYN_knoten_t*
syn_anweisung_wenn(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* bedingung,
    SYN_knoten_t* rumpf, SYN_knoten_t* alternative)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_WENN, spanne);
    erg->anweisung->wenn.bedingung = bedingung;
    erg->anweisung->wenn.rumpf = rumpf;
    erg->anweisung->wenn.alternative = alternative;
    return erg;
}

SYN_knoten_t*
syn_anweisung_für(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* index,
    SYN_knoten_t* bedingung, SYN_knoten_t* rumpf)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_FÜR, spanne);
    erg->anweisung->für.index = index;
    erg->anweisung->für.bedingung = bedingung;
    erg->anweisung->für.laufsymbol = NULL;
    erg->anweisung->für.rumpf = rumpf;
    return erg;
}

SYN_knoten_t*
syn_anweisung_solange(BIS_speicher_t* speicher, SPF_spanne_t spanne,
    SYN_knoten_t* bedingung, SYN_knoten_t* rumpf)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_SOLANGE, spanne);
    erg->anweisung->solange.bedingung = bedingung;
    erg->anweisung->solange.rumpf = rumpf;
    return erg;
}

SYN_knoten_t*
syn_anweisung_block(BIS_speicher_t* speicher, SPF_spanne_t spanne,
    BIS_Feld(SYN_knoten_t*) anweisungen)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_BLOCK, spanne);
    erg->anweisung->block.anweisungen = anweisungen;
    return erg;
}

SYN_knoten_t*
syn_anweisung_deklaration(BIS_speicher_t* speicher, SPF_spanne_t spanne,
    SYN_knoten_t* deklaration)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_DEKLARATION, spanne);
    erg->anweisung->deklaration.deklaration = deklaration;
    return erg;
}

SYN_knoten_t*
syn_anweisung_import(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t dateiname)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_IMPORT, spanne);
    erg->anweisung->import.dateiname = dateiname;
    return erg;
}

SYN_knoten_t*
syn_anweisung_bedingt(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_BEDINGT, spanne);
    erg->anweisung->bedingt.dann = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    erg->anweisung->bedingt.sonst = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    return erg;
}

SYN_knoten_t*
syn_anweisung_fehler(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    return syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_FEHLER, spanne);
}

SYN_knoten_t*
syn_anweisung_lade(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t dateiname)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_LADE, spanne);
    erg->anweisung->lade.dateiname = dateiname;
    return erg;
}

SYN_knoten_t*
syn_anweisung_ausdruck(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_AUSDRUCK, spanne);
    erg->anweisung->ausdruck.ausdruck = ausdruck;
    return erg;
}

SYN_knoten_t*
syn_anweisung_final(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* anweisung)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_FINAL, spanne);
    erg->anweisung->final.anweisung = anweisung;
    return erg;
}

SYN_knoten_t*
syn_anweisung_weiche(BIS_speicher_t* speicher, SPF_spanne_t spanne,
    SYN_knoten_t* ausdruck, BIS_Feld(SYN_muster_t*) muster)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_WEICHE, spanne);
    erg->anweisung->weiche.ausdruck = ausdruck;
    erg->anweisung->weiche.muster = muster;
    return erg;
}

SYN_knoten_t*
syn_anweisung_res(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_RES, spanne);
    erg->anweisung->res.ausdruck = ausdruck;
    return erg;
}

SYN_knoten_t*
syn_anweisung_weiter(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_WEITER, spanne);
    return erg;
}

SYN_knoten_t*
syn_anweisung_sprung(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* markierung)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_SPRUNG, spanne);
    erg->anweisung->sprung.markierung = markierung;
    return erg;
}

SYN_knoten_t*
syn_anweisung_raus(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_RAUS, spanne);
    return erg;
}

SYN_knoten_t*
syn_anweisung_markierung(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t markierung)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_MARKIERUNG, spanne);
    erg->anweisung->markierung.markierung = markierung;
    return erg;
}

SYN_knoten_t*
syn_anweisung_ausgabe(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_AUSGABE, spanne);
    erg->anweisung->ausgabe.ausdruck = ausdruck;
    return erg;
}

SYN_knoten_t*
syn_anweisung_wert(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_WERT, spanne);
    erg->anweisung->wert.ausdruck = ausdruck;
    return erg;
}

SYN_knoten_t*
syn_anweisung_mehrfach_bindung(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    BIS_Feld(SYN_bindung_ziel_t*) ziele,
    SYN_knoten_t* ausdruck)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG, spanne);
    erg->anweisung->mehrfach_bindung.ziele = ziele;
    erg->anweisung->mehrfach_bindung.ausdruck = ausdruck;
    return erg;
}

SYN_knoten_t*
syn_anweisung_annahme(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* bedingung)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_ANNAHME, spanne);
    erg->anweisung->annahme.bedingung = bedingung;
    return erg;
}

SYN_knoten_t*
syn_anweisung_unerreichbar(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    return syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_UNERREICHBAR, spanne);
}

SYN_knoten_t*
syn_anweisung_mit(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ziel, BIS_Feld(SYN_knoten_t*) auswahl)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_MIT, spanne);
    erg->anweisung->mit.ziel = ziel;
    erg->anweisung->mit.auswahl = auswahl;
    erg->anweisung->mit.versteckte_deklaration = NULL;
    erg->anweisung->mit.versteckter_name = bis_text("");
    erg->anweisung->mit.symbole = bis_feld_zgr(speicher, sizeof(SEM_symbol_t));
    return erg;
}

SYN_knoten_t*
syn_anweisung_schiebe_umgebung(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    w32 ist_einzelfeld,
    BIS_text_t feld_name,
    SYN_knoten_t* ausdruck,
    SYN_knoten_t* rumpf)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG, spanne);
    erg->anweisung->schiebe_umgebung.ist_einzelfeld = ist_einzelfeld;
    erg->anweisung->schiebe_umgebung.feld_name = feld_name;
    erg->anweisung->schiebe_umgebung.ausdruck = ausdruck;
    erg->anweisung->schiebe_umgebung.rumpf = rumpf;
    return erg;
}

SYN_knoten_t*
syn_anweisung_mit_rahmen(
    BIS_speicher_t* speicher,
    SPF_spanne_t spanne,
    SYN_knoten_t* name,
    SYN_knoten_t* spezifizierung,
    SYN_knoten_t* ausdruck,
    SYN_knoten_t* rumpf)
{
    SYN_knoten_t* erg = syn_anweisung(speicher, AST_KNOTEN_ANWEISUNG_MIT_RAHMEN, spanne);
    erg->anweisung->mit_rahmen.name = name;
    erg->anweisung->mit_rahmen.spezifizierung = spezifizierung;
    erg->anweisung->mit_rahmen.ausdruck = ausdruck;
    erg->anweisung->mit_rahmen.rumpf = rumpf;
    return erg;
}
// }}}

SYN_ausdruck_kompositum_eigenschaft_t*
syn_ausdruck_kompositum_eigenschaft(BIS_speicher_t* speicher, SPF_spanne_t spanne,
    BIS_text_t name, SYN_knoten_t* ausdruck, w32 ist_benamt)
{
    SYN_ausdruck_kompositum_eigenschaft_t* erg = speicher->Anfordern(speicher, sizeof(SYN_ausdruck_kompositum_eigenschaft_t));
    erg->spanne = spanne;
    erg->name = name;
    erg->ausdruck = ausdruck;
    erg->ist_benamt = ist_benamt;
    return erg;
}
/* ausgabe {{{ */
void
syn_asb_ausgeben(BIS_speicher_t* speicher, SYN_asb_t* asb, FILE* ausgabe)
{
    for (g32 i = 0; i < bis_feld_anzahl(asb->anweisungen); ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(asb->anweisungen, i);
        syn_knoten_ausgeben(speicher, anweisung, 0, ausgabe);
    }
}

void
syn_knoten_ausgeben(BIS_speicher_t* speicher, SYN_knoten_t* knoten, g32 tiefe, FILE* ausgabe)
{
    switch (knoten->kategorie)
    {
        case AST_KNOTEN_KATEGORIE_AUSDRUCK:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "\n");
            syn_ausdruck_ausgeben(speicher, knoten, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_KATEGORIE_DEKLARATION:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "\n");
            syn_deklaration_ausgeben(speicher, knoten, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "\n");
            syn_spezifizierung_ausgeben(speicher, knoten, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_KATEGORIE_ANWEISUNG:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "\n");
            syn_anweisung_ausgeben(speicher, knoten, tiefe+1, ausgabe);
        } break;

        default: Annahme(0);
    }
}

void
syn_anweisung_ausgeben(BIS_speicher_t* speicher, SYN_knoten_t* knoten, g32 tiefe, FILE* ausgabe)
{
    syn_einschub_ausgeben(speicher, tiefe, ausgabe);
    syn_ausgabe(ausgabe, "Anweisung\n");

    SYN_anweisung_t* anweisung = knoten->anweisung;
    switch (knoten->art)
    {
        case AST_KNOTEN_ANWEISUNG_BLOCK:
        {
            for (g32 i = 0; i < bis_feld_anzahl(anweisung->block.anweisungen); ++i)
            {
                Syn_Anweisung* a = bis_feld_zgr_element(anweisung->block.anweisungen, i);
                syn_anweisung_ausgeben(speicher, a, tiefe+1, ausgabe);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
        {
            syn_ausdruck_ausgeben(speicher, anweisung->ausdruck.ausdruck, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_ANWEISUNG_DEKLARATION:
        {
            syn_deklaration_ausgeben(speicher, anweisung->deklaration.deklaration, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_ANWEISUNG_IMPORT:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Import\n");
            syn_einschub_ausgeben(speicher, tiefe+1, ausgabe);
            bis_text_ausgeben(anweisung->import.dateiname, ausgabe);
        } break;

        case AST_KNOTEN_ANWEISUNG_AUSGABE:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Ausgabe\n");
            syn_ausdruck_ausgeben(speicher, anweisung->ausgabe.ausdruck, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Zuweisung\n");
            syn_ausdruck_ausgeben(speicher, anweisung->zuweisung.links, tiefe+1, ausgabe);
            syn_ausdruck_ausgeben(speicher, anweisung->zuweisung.rechts, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_ANWEISUNG_WENN:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Wenn\n");
            syn_ausdruck_ausgeben(speicher, anweisung->wenn.bedingung, tiefe+1, ausgabe);
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Dann\n");
            syn_anweisung_ausgeben(speicher, anweisung->wenn.rumpf, tiefe+1, ausgabe);
            if (anweisung->wenn.alternative)
            {
                syn_einschub_ausgeben(speicher, tiefe, ausgabe);
                syn_ausgabe(ausgabe, "Sonst\n");
                syn_anweisung_ausgeben(speicher, anweisung->wenn.alternative, tiefe+1, ausgabe);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_FÜR:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Für");
            if (anweisung->für.index)
            {
                syn_ausgabe(ausgabe, " Index: ");
                syn_ausdruck_ausgeben(speicher, anweisung->für.index, tiefe+1, ausgabe);
            }
            syn_ausgabe(ausgabe, "\n");
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Bedingung\n");
            syn_ausdruck_ausgeben(speicher, anweisung->für.bedingung, tiefe+1, ausgabe);
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Rumpf\n");
            syn_anweisung_ausgeben(speicher, anweisung->für.rumpf, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_ANWEISUNG_SOLANGE:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Solange\n");
            syn_ausdruck_ausgeben(speicher, anweisung->solange.bedingung, tiefe+1, ausgabe);
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Rumpf\n");
            syn_anweisung_ausgeben(speicher, anweisung->solange.rumpf, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_ANWEISUNG_WEITER:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Weiter\n");
        } break;

        case AST_KNOTEN_ANWEISUNG_RAUS:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Raus\n");
        } break;

        case AST_KNOTEN_ANWEISUNG_SPRUNG:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Sprung\n");
        } break;

        case AST_KNOTEN_ANWEISUNG_MARKIERUNG:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Markierung: ");
            bis_text_ausgeben(anweisung->markierung.markierung, ausgabe);
        } break;

        case AST_KNOTEN_ANWEISUNG_UNGÜLTIG:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Ungültige Anweisung\n");
        } break;

        case AST_KNOTEN_ANWEISUNG_LADE:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Lade\n");
            syn_einschub_ausgeben(speicher, tiefe+1, ausgabe);
            bis_text_ausgeben(anweisung->lade.dateiname, ausgabe);
        } break;

        case AST_KNOTEN_ANWEISUNG_FINAL:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Final\n");
        } break;

        case AST_KNOTEN_ANWEISUNG_WEICHE:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Weiche\n");
        } break;

        case AST_KNOTEN_ANWEISUNG_RES:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Res\n");
        } break;

        case AST_KNOTEN_ANWEISUNG_WERT:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Wert\n");
        } break;

        case AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "MehrfachBindung\n");
        } break;

        case AST_KNOTEN_ANWEISUNG_BEDINGT:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, anweisung->bedingt.einfügung != NULL ? "#einfügen (je Ausprägung)\n"
                : anweisung->bedingt.ist_annahme ? "#annahme (je Ausprägung)\n" : "#wenn (je Ausprägung)\n");
        } break;

        case AST_KNOTEN_ANWEISUNG_FEHLER:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "#fehler\n");
        } break;

        case AST_KNOTEN_ANWEISUNG_ANNAHME:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Annahme\n");
        } break;

        case AST_KNOTEN_ANWEISUNG_UNERREICHBAR:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Unerreichbar\n");
        } break;

        case AST_KNOTEN_ANWEISUNG_MIT:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Mit\n");
        } break;

        case AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "SchiebeUmgebung\n");
        } break;

        case AST_KNOTEN_ANWEISUNG_ERWEITERUNG:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Erweiterung\n");
        } break;

        case AST_KNOTEN_ANWEISUNG_MIT_RAHMEN:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "MitRahmen\n");
        } break;

        default: Annahme(!"unbekannte Anweisung");
    }

    // syn_ausgabe(ausgabe, "\n");
}

void
syn_ausdruck_ausgeben(BIS_speicher_t* speicher, SYN_knoten_t* knoten, g32 tiefe, FILE* ausgabe)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Bezeichner (");
            bis_text_ausgeben(ausdruck->bezeichner.wert, ausgabe);
            syn_ausgabe(ausgabe, ")");
        } break;

        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Ganzzahl (%lld)", (long long)ausdruck->ganzzahl.wert);
        } break;

        case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Dezimalzahl (%f)", ausdruck->dezimalzahl.wert);
        } break;

        case AST_KNOTEN_AUSDRUCK_TEXT:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Text (»");
            bis_text_ausgeben(ausdruck->text.wert, ausgabe);
            syn_ausgabe(ausgabe, "«)");
        } break;

        case AST_KNOTEN_AUSDRUCK_ERWEITERUNG:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Erweiterung");
        } break;

        case AST_KNOTEN_AUSDRUCK_CODE:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, ausdruck->code->ist_ausdruck ? "Code (Ausdruck)\n" : "Code\n");
            for (g32 i = 0; i < bis_feld_anzahl(ausdruck->code->lücken); ++i)
            {
                const SYN_code_lücke_t* l = bis_feld_zgr_element(ausdruck->code->lücken, i);
                syn_ausdruck_ausgeben(speicher, l->ausdruck, tiefe + 1, ausgabe);
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_EINBETTEN:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Einbetten (»");
            bis_text_ausgeben(ausdruck->einbetten.dateiname, ausgabe);
            syn_ausgabe(ausgabe, "«)");
        } break;

        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Unär\n");

            syn_einschub_ausgeben(speicher, tiefe+1, ausgabe);
            syn_ausgabe(ausgabe, "Op (%d)\n", ausdruck->unär.op);
            syn_ausdruck_ausgeben(speicher, ausdruck->unär.ausdruck, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_AUSDRUCK_BINÄR:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Binär\n");

            syn_einschub_ausgeben(speicher, tiefe+1, ausgabe);
            syn_ausgabe(ausgabe, "Op (%d)\n", ausdruck->binär.op);

            syn_ausdruck_ausgeben(speicher, ausdruck->binär.links, tiefe+2, ausgabe);
            syn_ausgabe(ausgabe, "\n");
            syn_ausdruck_ausgeben(speicher, ausdruck->binär.rechts, tiefe+2, ausgabe);
        } break;

        case AST_KNOTEN_AUSDRUCK_INDEX:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Index\n");

            syn_einschub_ausgeben(speicher, tiefe+1, ausgabe);
            syn_ausgabe(ausgabe, "Basis\n");
            syn_ausdruck_ausgeben(speicher, ausdruck->index.basis, tiefe+2, ausgabe);

            syn_ausgabe(ausgabe, "\n");
            syn_einschub_ausgeben(speicher, tiefe+1, ausgabe);
            syn_ausgabe(ausgabe, "Index\n");
            syn_ausdruck_ausgeben(speicher, ausdruck->index.index, tiefe+2, ausgabe);
        } break;

        case AST_KNOTEN_AUSDRUCK_KLAMMER:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            if (ausdruck->klammer.einfügung != NULL && ausdruck->klammer.ausdruck->art == AST_KNOTEN_AUSDRUCK_UNGÜLTIG)
            {
                syn_ausgabe(ausgabe, "#einfügen (je Ausprägung)\n");
                break;
            }
            syn_ausgabe(ausgabe, "Klammer\n");
            syn_ausdruck_ausgeben(speicher, ausdruck->klammer.ausdruck, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_AUSDRUCK_AUFRUF:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Aufruf\n");
            syn_ausdruck_ausgeben(speicher, ausdruck->aufruf.basis, tiefe+1, ausgabe);

            syn_ausgabe(ausgabe, "\n");
            syn_einschub_ausgeben(speicher, tiefe+1, ausgabe);
            syn_ausgabe(ausgabe, "Argumente");
            for (g32 i = 0; i < bis_feld_anzahl(ausdruck->aufruf.argumente); ++i)
            {
                // if (i > 0) syn_ausgabe(ausgabe, "\n");
                SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->aufruf.argumente, i);
                syn_knoten_ausgeben(speicher, arg, tiefe+2, ausgabe);
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_VARIADISCH:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, ausdruck->variadisch.ist_spreizung ? "Spreizung\n" : "Variadisch\n");
            for (g32 i = 0; i < bis_feld_anzahl(ausdruck->variadisch.elemente); ++i)
            {
                SYN_knoten_t* element = bis_feld_zgr_element(ausdruck->variadisch.elemente, i);
                syn_knoten_ausgeben(speicher, element, tiefe+1, ausgabe);
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Eigenschaft\n");
            syn_ausdruck_ausgeben(speicher, ausdruck->eigenschaft.basis, tiefe+1, ausgabe);
            syn_ausgabe(ausgabe, "\n");
            syn_ausdruck_ausgeben(speicher, ausdruck->eigenschaft.eigenschaft, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_AUSDRUCK_ROUTINE:
        {
            syn_ausgabe(ausgabe, "\n");
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Routine");

            if (ausdruck->routine.prägung_ziel != NULL)
            {
                syn_knoten_ausgeben(speicher, ausdruck->routine.prägung_ziel, tiefe+1, ausgabe);
                syn_knoten_ausgeben(speicher, ausdruck->routine.prägung_argumente, tiefe+1, ausgabe);
                break;
            }
            for (g32 i = 0; i < bis_feld_anzahl(ausdruck->routine.parameter); ++i)
            {
                SYN_knoten_t* parameter = bis_feld_zgr_element(ausdruck->routine.parameter, i);
                syn_knoten_ausgeben(speicher, parameter, tiefe+1, ausgabe);
            }

            syn_knoten_ausgeben(speicher, ausdruck->routine.rückgabe, tiefe+1, ausgabe);
            if (ausdruck->routine.einfang != NULL)
            {
                syn_knoten_ausgeben(speicher, ausdruck->routine.einfang, tiefe+1, ausgabe);
            }
            syn_knoten_ausgeben(speicher, ausdruck->routine.rumpf, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_AUSDRUCK_UNGÜLTIG:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Ungültiger Ausdruck\n");
        } break;

        case AST_KNOTEN_AUSDRUCK_IMPORT:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            bis_text_ausgeben(ausdruck->import.dateiname, ausgabe);
        } break;

        case AST_KNOTEN_AUSDRUCK_REIHE:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Reihe\n");
            SYN_knoten_t* grenzen[] = { ausdruck->reihe.min, ausdruck->reihe.max };
            for (g32 i = 0; i < 2; ++i)
            {
                if (grenzen[i] != NULL)
                {
                    syn_ausdruck_ausgeben(speicher, grenzen[i], tiefe+1, ausgabe);
                }
                else
                {
                    syn_einschub_ausgeben(speicher, tiefe+1, ausgabe);
                    syn_ausgabe(ausgabe, "Offen");
                }
                syn_ausgabe(ausgabe, i == 0 ? "\n" : "");
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Kompositum\n");

            g32 anzahl_eigenschaften = bis_feld_anzahl(ausdruck->kompositum.eigenschaften);
            for (g32 i = 0; i < anzahl_eigenschaften; ++i)
            {
                syn_einschub_ausgeben(speicher, tiefe+1, ausgabe);
                syn_ausgabe(ausgabe, "Eigenschaft\n");

                SYN_ausdruck_kompositum_eigenschaft_t* eigenschaft = bis_feld_zgr_element(ausdruck->kompositum.eigenschaften, i);
                if (eigenschaft->ist_benamt)
                {
                    syn_einschub_ausgeben(speicher, tiefe+2, ausgabe);
                    bis_text_ausgeben(eigenschaft->name, ausgabe);
                    syn_ausgabe(ausgabe, "\n");
                }

                syn_ausdruck_ausgeben(speicher, eigenschaft->ausdruck, tiefe+2, ausgabe);
                syn_ausgabe(ausgabe, "\n");
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_SCHABLONE:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Schablone\n");
        } break;

        case AST_KNOTEN_AUSDRUCK_VEREINIGUNG:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Vereinigung\n");
        } break;

        case AST_KNOTEN_AUSDRUCK_VARIANTE:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Variante\n");
        } break;

        case AST_KNOTEN_AUSDRUCK_WEICHE:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Weiche\n");
        } break;

        case AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "VarianteKurz (/");
            bis_text_ausgeben(ausdruck->variante_kurz.name, ausgabe);
            syn_ausgabe(ausgabe, ")\n");
        } break;

        case AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "VarianteKonstrukt\n");
        } break;

        case AST_KNOTEN_AUSDRUCK_ODER_ERGO:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "OderErgo\n");
        } break;

        case AST_KNOTEN_AUSDRUCK_AUSFÜHREN:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Ausführen\n");
            syn_ausdruck_ausgeben(speicher, ausdruck->ausführen.ausdruck, tiefe + 1, ausgabe);
        } break;

        default:
        {
            syn_einschub_ausgeben(speicher, tiefe, ausgabe);
            syn_ausgabe(ausgabe, "Unbekannter Ausdruck\n");
        } break;
    }
}

void
syn_deklaration_ausgeben(BIS_speicher_t* speicher, SYN_knoten_t* knoten, g32 tiefe, FILE* ausgabe)
{
    SYN_deklaration_t* deklaration = knoten->deklaration;

    syn_einschub_ausgeben(speicher, tiefe, ausgabe);
    syn_ausgabe(ausgabe, "Deklaration\n");

    for (int i = 0; i < bis_feld_anzahl(deklaration->namen); ++i)
    {
        syn_ausgabe(ausgabe, i > 0 ? "\n" : "");

        syn_einschub_ausgeben(speicher, tiefe+1, ausgabe);
        syn_ausgabe(ausgabe, "%sName (", i == 0 ? "" : ",");

        Syn_Ausdruck* name = bis_feld_zgr_element(deklaration->namen, i);
        bis_text_ausgeben(SynAusdr_Bez(name).wert, ausgabe);
        syn_ausgabe(ausgabe, ")");

        if (deklaration->spezifizierung->art != AST_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG)
        {
            syn_ausgabe(ausgabe, "\n");
            syn_spezifizierung_ausgeben(speicher, deklaration->spezifizierung, tiefe+1, ausgabe);
        }

        if (deklaration->initialisierung->art != AST_KNOTEN_AUSDRUCK_UNGÜLTIG)
        {
            syn_ausgabe(ausgabe, "\n");
            syn_einschub_ausgeben(speicher, tiefe+1, ausgabe);
            syn_ausgabe(ausgabe, "Initialisierung\n");
            syn_ausdruck_ausgeben(speicher, deklaration->initialisierung, tiefe+2, ausgabe);
        }
    }

    switch (knoten->art)
    {
        case AST_KNOTEN_DEKLARATION_ROUTINE:
        {
            syn_ausdruck_ausgeben(speicher, deklaration->routine.ausdruck, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_DEKLARATION_IMPORT:
        {
            syn_ausgabe(ausgabe, "\n");
            syn_einschub_ausgeben(speicher, tiefe+1, ausgabe);
            syn_ausgabe(ausgabe, "Import\n");
            syn_ausdruck_ausgeben(speicher, deklaration->import.ausdruck, tiefe+2, ausgabe);
        } break;

        case AST_KNOTEN_DEKLARATION_SCHABLONE:
        case AST_KNOTEN_DEKLARATION_VEREINIGUNG:
        {
            syn_ausgabe(ausgabe, "\n");
            syn_einschub_ausgeben(speicher, tiefe+1, ausgabe);
            syn_ausgabe(ausgabe, knoten->art == AST_KNOTEN_DEKLARATION_VEREINIGUNG ? "Vereinigung\n" : "Schablone\n");

            BIS_feld_t eigenschaften = knoten->art == AST_KNOTEN_DEKLARATION_VEREINIGUNG
                ? deklaration->vereinigung.eigenschaften
                : deklaration->schablone.eigenschaften;
            g32 anzahl_eigenschaften = bis_feld_anzahl(eigenschaften);
            for (g32 i = 0; i < anzahl_eigenschaften; ++i)
            {
                Syn_Deklaration* eigenschaft = bis_feld_zgr_element(eigenschaften, i);
                // Zwischen den Feldern kann `#wenn` bzw. `#fehler` stehen
                if (eigenschaft->kategorie == AST_KNOTEN_KATEGORIE_ANWEISUNG)
                {
                    syn_anweisung_ausgeben(speicher, eigenschaft, tiefe+2, ausgabe);
                }
                else
                {
                    syn_deklaration_ausgeben(speicher, eigenschaft, tiefe+2, ausgabe);
                }
            }
        } break;

        default:
        {
            // Andere Deklarationen besitzen keine eigene Detailausgabe
        } break;
    }
}

void
syn_spezifizierung_ausgeben(BIS_speicher_t* speicher, SYN_knoten_t* knoten, g32 tiefe, FILE* ausgabe)
{
    SYN_spezifizierung_t* spezifizierung = knoten->spezifizierung;
    syn_einschub_ausgeben(speicher, tiefe, ausgabe);
    syn_ausgabe(ausgabe, "Spezifizierung\n");

    switch (knoten->art)
    {
        case AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER:
        {
            syn_einschub_ausgeben(speicher, tiefe+1, ausgabe);
            syn_ausgabe(ausgabe, "Bezeichner\n");
            syn_einschub_ausgeben(speicher, tiefe+2, ausgabe);
            bis_text_ausgeben(spezifizierung->bezeichner.name, ausgabe);
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_FELD:
        {
            syn_einschub_ausgeben(speicher, tiefe+1, ausgabe);
            syn_ausgabe(ausgabe, "Feld\n");

            syn_einschub_ausgeben(speicher, tiefe+2, ausgabe);
            syn_ausgabe(ausgabe, "Kapazität\n");
            syn_ausdruck_ausgeben(speicher, spezifizierung->feld.index, tiefe+3, ausgabe);

            syn_einschub_ausgeben(speicher, tiefe+2, ausgabe);
            syn_ausgabe(ausgabe, "Basis");
            syn_knoten_ausgeben(speicher, spezifizierung->feld.basis, tiefe+3, ausgabe);
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER:
        {
            syn_einschub_ausgeben(speicher, tiefe + 1, ausgabe);
            syn_ausgabe(ausgabe, "Zeiger\n");
            syn_spezifizierung_ausgeben(speicher, spezifizierung->zeiger.basis, tiefe + 2, ausgabe);
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE:
        {
            syn_einschub_ausgeben(speicher, tiefe + 1, ausgabe);
            syn_ausgabe(ausgabe, "Routine\n");
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT:
        {
            syn_einschub_ausgeben(speicher, tiefe + 1, ausgabe);
            syn_ausgabe(ausgabe, "Assoziiert\n");
            syn_einschub_ausgeben(speicher, tiefe + 2, ausgabe);
            bis_text_ausgeben(spezifizierung->assoziiert.name, ausgabe);
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG:
        {
            syn_einschub_ausgeben(speicher, tiefe+1, ausgabe);
            syn_ausgabe(ausgabe, "Ungültige Spezifizierung\n");
        } break;

        default:
        {
            syn_einschub_ausgeben(speicher, tiefe + 1, ausgabe);
            syn_ausgabe(ausgabe, "Unbekannte Spezifizierung\n");
        } break;
    }
}

void
syn_einschub_ausgeben(BIS_speicher_t* speicher, g32 tiefe, FILE* ausgabe)
{
    (void)speicher;
    syn_ausgabe(ausgabe, "%*s", tiefe*2, "");
}

// --- Tiefes Klonen von ASB-Knoten (fuer Monomorphisierung, Default-Methoden & Werkbank) ---
static SYN_knoten_t* syn_knoten_klonen_intern(BIS_speicher_t* speicher, SYN_knoten_t* knoten, w32 id_behalten);

static BIS_feld_t
syn_feld_knoten_klonen(BIS_speicher_t* speicher, BIS_feld_t quelle, w32 id_behalten)
{
    g32 anz = bis_feld_anzahl(quelle);
    BIS_feld_t ziel = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    for (g32 i = 0; i < anz; ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(quelle, i);
        SYN_knoten_t* klon = syn_knoten_klonen_intern(speicher, k, id_behalten);
        if (klon != NULL)
        {
            bis_feld_zgr_hinzufügen(speicher, &ziel, klon);
        }
    }
    return ziel;
}

static SYN_muster_knoten_t*
syn_muster_knoten_klonen(BIS_speicher_t* speicher, SYN_muster_knoten_t* m, w32 id_behalten)
{
    if (m == NULL) return NULL;
    SYN_muster_knoten_t* k = syn_muster_knoten(speicher, m->art, m->spanne);
    switch (m->art)
    {
        case SYN_MUSTER_LITERAL:
            k->literal.ausdruck = syn_knoten_klonen_intern(speicher, m->literal.ausdruck, id_behalten);
            break;
        case SYN_MUSTER_BEREICH:
            k->bereich.min = syn_knoten_klonen_intern(speicher, m->bereich.min, id_behalten);
            k->bereich.max = syn_knoten_klonen_intern(speicher, m->bereich.max, id_behalten);
            k->bereich.inklusiv = m->bereich.inklusiv;
            break;
        case SYN_MUSTER_BINDUNG:
            k->bindung = m->bindung;
            break;
        case SYN_MUSTER_VARIANTE:
        {
            k->variante.typ_name = m->variante.typ_name;
            k->variante.variante_name = m->variante.variante_name;
            k->variante.ist_kurzform = m->variante.ist_kurzform;
            k->variante.hat_klammern = m->variante.hat_klammern;
            k->variante.hat_felder = m->variante.hat_felder;
            k->variante.hat_rest = m->variante.hat_rest;
            k->variante.aufgelöster_index = -1;
            k->variante.positionale = bis_feld_zgr(speicher, sizeof(SYN_muster_knoten_t));
            for (g32 i = 0; i < bis_feld_anzahl(m->variante.positionale); ++i)
            {
                SYN_muster_knoten_t* p = syn_muster_knoten_klonen(speicher, bis_feld_zgr_element(m->variante.positionale, i), id_behalten);
                bis_feld_zgr_hinzufügen(speicher, &k->variante.positionale, p);
            }
            k->variante.felder = bis_feld_zgr(speicher, sizeof(SYN_muster_feld_t));
            for (g32 i = 0; i < bis_feld_anzahl(m->variante.felder); ++i)
            {
                SYN_muster_feld_t* f = bis_feld_zgr_element(m->variante.felder, i);
                SYN_muster_feld_t* fk = syn_muster_feld(speicher, f->spanne, f->name, syn_muster_knoten_klonen(speicher, f->muster, id_behalten));
                bis_feld_zgr_hinzufügen(speicher, &k->variante.felder, fk);
            }
        } break;
        case SYN_MUSTER_SCHABLONE:
        {
            k->ist_einbettung = m->ist_einbettung;
            k->schablone.typ_name = m->schablone.typ_name;
            k->schablone.hat_rest = m->schablone.hat_rest;
            k->schablone.felder = bis_feld_zgr(speicher, sizeof(SYN_muster_feld_t));
            for (g32 i = 0; i < bis_feld_anzahl(m->schablone.felder); ++i)
            {
                SYN_muster_feld_t* f = bis_feld_zgr_element(m->schablone.felder, i);
                SYN_muster_feld_t* fk = syn_muster_feld(speicher, f->spanne, f->name, syn_muster_knoten_klonen(speicher, f->muster, id_behalten));
                bis_feld_zgr_hinzufügen(speicher, &k->schablone.felder, fk);
            }
        } break;
        case SYN_MUSTER_FELD:
        case SYN_MUSTER_TUPEL:
        {
            k->sammlung.hat_rest = m->sammlung.hat_rest;
            k->sammlung.elemente = bis_feld_zgr(speicher, sizeof(SYN_muster_knoten_t));
            for (g32 i = 0; i < bis_feld_anzahl(m->sammlung.elemente); ++i)
            {
                SYN_muster_knoten_t* e = syn_muster_knoten_klonen(speicher, bis_feld_zgr_element(m->sammlung.elemente, i), id_behalten);
                bis_feld_zgr_hinzufügen(speicher, &k->sammlung.elemente, e);
            }
        } break;
        case SYN_MUSTER_ODER:
        {
            k->oder.alternativen = bis_feld_zgr(speicher, sizeof(SYN_muster_knoten_t));
            for (g32 i = 0; i < bis_feld_anzahl(m->oder.alternativen); ++i)
            {
                SYN_muster_knoten_t* a = syn_muster_knoten_klonen(speicher, bis_feld_zgr_element(m->oder.alternativen, i), id_behalten);
                bis_feld_zgr_hinzufügen(speicher, &k->oder.alternativen, a);
            }
            k->oder.gemeinsame_symbole = bis_feld_zgr(speicher, sizeof(SEM_symbol_t*));
        } break;
        case SYN_MUSTER_ALS:
            k->als.innen = syn_muster_knoten_klonen(speicher, m->als.innen, id_behalten);
            k->als.name = m->als.name;
            k->als.ist_eskapiert = m->als.ist_eskapiert;
            break;
        default:
            break;
    }
    return k;
}

static BIS_feld_t
syn_muster_liste_klonen(BIS_speicher_t* speicher, BIS_feld_t liste, w32 id_behalten)
{
    BIS_feld_t erg = bis_feld_zgr(speicher, sizeof(SYN_muster_t));
    g32 anz = bis_feld_anzahl(liste);
    for (g32 i = 0; i < anz; ++i)
    {
        SYN_muster_t* m = bis_feld_zgr_element(liste, i);
        SYN_muster_t* mk = syn_muster(
            speicher, m->spanne,
            syn_muster_knoten_klonen(speicher, m->muster, id_behalten),
            syn_knoten_klonen_intern(speicher, m->wächter, id_behalten),
            syn_knoten_klonen_intern(speicher, m->anweisung, id_behalten));
        bis_feld_zgr_hinzufügen(speicher, &erg, mk);
    }
    return erg;
}

static BIS_Feld(SYN_variante_eintrag_t*)
syn_variante_liste_klonen(BIS_speicher_t* speicher, BIS_Feld(SYN_variante_eintrag_t*) quelle, w32 id_behalten)
{
    BIS_Feld(SYN_variante_eintrag_t*) erg = bis_feld_zgr(speicher, sizeof(SYN_variante_eintrag_t));
    for (g32 i = 0; i < bis_feld_anzahl(quelle); ++i)
    {
        SYN_variante_eintrag_t* ve = bis_feld_zgr_element(quelle, i);
        SYN_variante_eintrag_t* vek = syn_variante_eintrag(speicher, ve->spanne, ve->name, ve->art);
        vek->bedingt = syn_knoten_klonen_intern(speicher, ve->bedingt, id_behalten);
        vek->einzel_typ = syn_knoten_klonen_intern(speicher, ve->einzel_typ, id_behalten);
        vek->tupel_typen = syn_feld_knoten_klonen(speicher, ve->tupel_typen, id_behalten);
        vek->felder = syn_feld_knoten_klonen(speicher, ve->felder, id_behalten);
        vek->diskriminante = syn_knoten_klonen_intern(speicher, ve->diskriminante, id_behalten);
        vek->hat_ungültige_init = ve->hat_ungültige_init;
        vek->marken = ve->marken;
        bis_feld_zgr_hinzufügen(speicher, &erg, vek);
    }
    return erg;
}

static BIS_Feld(SYN_generik_param_t*)
syn_generik_parameter_klonen(BIS_speicher_t* speicher, BIS_Feld(SYN_generik_param_t*) quelle, w32 id_behalten)
{
    BIS_Feld(SYN_generik_param_t*) erg = bis_feld_zgr(speicher, sizeof(SYN_generik_param_t));
    for (g32 i = 0; i < bis_feld_anzahl(quelle); ++i)
    {
        SYN_generik_param_t* p = bis_feld_zgr_element(quelle, i);
        SYN_generik_param_t* k = speicher->Anfordern(speicher, sizeof(SYN_generik_param_t));
        *k = *p;
        k->konst_typ = syn_knoten_klonen_intern(speicher, p->konst_typ, id_behalten);
        k->schranken = syn_feld_knoten_klonen(speicher, p->schranken, id_behalten);
        k->standard_typ = syn_knoten_klonen_intern(speicher, p->standard_typ, id_behalten);
        k->vorlage_spez = syn_knoten_klonen_intern(speicher, p->vorlage_spez, id_behalten);
        bis_feld_zgr_hinzufügen(speicher, &erg, k);
    }
    return erg;
}

static BIS_Feld(SYN_wobei_schranke_t*)
syn_wobei_schranken_klonen(BIS_speicher_t* speicher, BIS_Feld(SYN_wobei_schranke_t*) quelle, w32 id_behalten)
{
    BIS_Feld(SYN_wobei_schranke_t*) erg = bis_feld_zgr(speicher, sizeof(SYN_wobei_schranke_t));
    for (g32 i = 0; i < bis_feld_anzahl(quelle); ++i)
    {
        SYN_wobei_schranke_t* w = bis_feld_zgr_element(quelle, i);
        SYN_wobei_schranke_t* k = speicher->Anfordern(speicher, sizeof(SYN_wobei_schranke_t));
        *k = *w;
        k->ziel_spez = syn_knoten_klonen_intern(speicher, w->ziel_spez, id_behalten);
        k->schranken = syn_feld_knoten_klonen(speicher, w->schranken, id_behalten);
        bis_feld_zgr_hinzufügen(speicher, &erg, k);
    }
    return erg;
}

static SYN_knoten_t*
syn_knoten_klonen_kern(BIS_speicher_t* speicher, SYN_knoten_t* knoten, w32 id_behalten);

static SYN_eigener_t*
syn_eigener_klonen(BIS_speicher_t* speicher, const SYN_eigener_t* eigener, w32 id_behalten)
{
    SYN_eigener_t* erg = speicher->Anfordern(speicher, sizeof(SYN_eigener_t));
    *erg = *eigener;
    erg->kinder = syn_feld_knoten_klonen(speicher, eigener->kinder, id_behalten);
    return erg;
}

static SYN_code_t*
syn_code_klonen(BIS_speicher_t* speicher, const SYN_code_t* code, w32 id_behalten)
{
    SYN_code_t* erg = speicher->Anfordern(speicher, sizeof(SYN_code_t));
    *erg = *code;
    erg->lücken = bis_feld_zgr(speicher, sizeof(SYN_code_lücke_t));
    for (g32 i = 0; i < bis_feld_anzahl(code->lücken); ++i)
    {
        SYN_code_lücke_t l = *(const SYN_code_lücke_t*)bis_feld_zgr_element(code->lücken, i);
        l.ausdruck = syn_knoten_klonen_intern(speicher, l.ausdruck, id_behalten);
        bis_feld_zgr_hinzufügen(speicher, &erg->lücken, &l);
    }
    return erg;
}

static SYN_knoten_t*
syn_ausdruck_kopf_klonen(BIS_speicher_t* speicher, SYN_knoten_t* knoten, w32 id_behalten)
{
    SYN_knoten_t* k = syn_ausdruck(speicher, knoten->art, knoten->spanne);
    if (id_behalten) { k->id = knoten->id; }
    k->merkmale = 0;
    k->fehler_gemeldet = knoten->fehler_gemeldet;
    k->herkunft_zone = knoten->herkunft_zone;
    memcpy(k->eingriffe, knoten->eingriffe, sizeof(k->eingriffe));
    return k;
}

// Operatorketten sind lang (SPF_SYNTAX_MAX_OPERATOREN): sie steigen hier ab, ohne den Rahmen der großen `weiche`
static SYN_knoten_t*
syn_knoten_klonen_intern(BIS_speicher_t* speicher, SYN_knoten_t* knoten, w32 id_behalten)
{
    if (knoten == NULL || knoten->kategorie != AST_KNOTEN_KATEGORIE_AUSDRUCK ||
        knoten->art != AST_KNOTEN_AUSDRUCK_BINÄR)
    {
        return syn_knoten_klonen_kern(speicher, knoten, id_behalten);
    }
    SYN_knoten_t* k = syn_ausdruck_kopf_klonen(speicher, knoten, id_behalten);
    k->ausdruck->binär.op = knoten->ausdruck->binär.op;
    k->ausdruck->binär.links = syn_knoten_klonen_intern(speicher, knoten->ausdruck->binär.links, id_behalten);
    k->ausdruck->binär.rechts = syn_knoten_klonen_intern(speicher, knoten->ausdruck->binär.rechts, id_behalten);
    return k;
}

static SYN_knoten_t*
syn_knoten_klonen_kern(BIS_speicher_t* speicher, SYN_knoten_t* knoten, w32 id_behalten)
{
    if (knoten == NULL) return NULL;
#define KLON_K(N) syn_knoten_klonen_intern(speicher, (N), id_behalten)
#define KLON_F(F) syn_feld_knoten_klonen(speicher, (F), id_behalten)

    switch (knoten->kategorie)
    {
        case AST_KNOTEN_KATEGORIE_AUSDRUCK:
        {
            SYN_knoten_t* k = syn_ausdruck_kopf_klonen(speicher, knoten, id_behalten);
            SYN_ausdruck_t* q = knoten->ausdruck;
            SYN_ausdruck_t* z = k->ausdruck;
            switch (knoten->art)
            {
                case AST_KNOTEN_AUSDRUCK_GANZZAHL:
                    z->ganzzahl = q->ganzzahl;
                    break;
                case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
                    z->dezimalzahl = q->dezimalzahl;
                    break;
                case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
                    z->bezeichner = q->bezeichner;
                    break;
                case AST_KNOTEN_AUSDRUCK_TEXT:
                    z->text = q->text;
                    break;
                case AST_KNOTEN_AUSDRUCK_EINBETTEN:
                    z->einbetten = q->einbetten;
                    break;
                case AST_KNOTEN_AUSDRUCK_CODE:
                    z->code = syn_code_klonen(speicher, q->code, id_behalten);
                    break;
                case AST_KNOTEN_AUSDRUCK_ERWEITERUNG:
                    z->eigener = syn_eigener_klonen(speicher, q->eigener, id_behalten);
                    break;
                case AST_KNOTEN_AUSDRUCK_UNÄR:
                    z->unär.op = q->unär.op;
                    z->unär.ausdruck = KLON_K(q->unär.ausdruck);
                    break;
                case AST_KNOTEN_AUSDRUCK_KLAMMER:
                    z->klammer.ausdruck = KLON_K(q->klammer.ausdruck);
                    z->klammer.einfügung = q->klammer.einfügung;
                    break;
                case AST_KNOTEN_AUSDRUCK_INDEX:
                    z->index.basis = KLON_K(q->index.basis);
                    z->index.index = KLON_K(q->index.index);
                    break;
                case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
                    z->eigenschaft.basis = KLON_K(q->eigenschaft.basis);
                    z->eigenschaft.eigenschaft = KLON_K(q->eigenschaft.eigenschaft);
                    break;
                case AST_KNOTEN_AUSDRUCK_AUFRUF:
                    z->aufruf.basis = KLON_K(q->aufruf.basis);
                    z->aufruf.argumente = KLON_F(q->aufruf.argumente);
                    z->aufruf.argumente_getrennt = q->aufruf.argumente_getrennt;
                    z->aufruf.vorlage = id_behalten ? NULL : knoten; // die Kopie eines ganzen ASB überlebt ihn
                    if (q->aufruf.argumente_getrennt)
                    {
                        z->aufruf.erstellungszeit_argumente = KLON_F(q->aufruf.erstellungszeit_argumente);
                        z->aufruf.überladung = q->aufruf.überladung;
                    }
                    else if ((q->aufruf.ist_umdeuten || q->aufruf.typ_abfrage != 0 || q->aufruf.ist_info ||
                              q->aufruf.dahinter_als != 0) &&
                             bis_feld_anzahl(q->aufruf.erstellungszeit_argumente) > 0)
                    {
                        z->aufruf.argumente = KLON_F(q->aufruf.erstellungszeit_argumente);
                    }
                    break;
                case AST_KNOTEN_AUSDRUCK_AUSFÜHREN:
                    z->ausführen.ausdruck = KLON_K(q->ausführen.ausdruck);
                    break;
                case AST_KNOTEN_AUSDRUCK_REIHE:
                    z->reihe.min = KLON_K(q->reihe.min);
                    z->reihe.max = KLON_K(q->reihe.max);
                    z->reihe.inklusiv = q->reihe.inklusiv;
                    break;
                case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
                {
                    z->kompositum.ist_benamt = q->kompositum.ist_benamt;
                    z->kompositum.spezifizierung = KLON_K(q->kompositum.spezifizierung);
                    z->kompositum.eigenschaften = bis_feld_zgr(speicher, sizeof(SYN_ausdruck_kompositum_eigenschaft_t));
                    for (g32 i = 0; i < bis_feld_anzahl(q->kompositum.eigenschaften); ++i)
                    {
                        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(q->kompositum.eigenschaften, i);
                        SYN_ausdruck_kompositum_eigenschaft_t* ek = syn_ausdruck_kompositum_eigenschaft(
                            speicher, e->spanne, e->name, KLON_K(e->ausdruck), e->ist_benamt);
                        ek->glied_anfang = e->glied_anfang;
                        ek->glied_ende = e->glied_ende;
                        ek->ist_typ = e->ist_typ;
                        ek->typ = e->typ;
                        ek->ist_programmweit = e->ist_programmweit;
                        bis_feld_zgr_hinzufügen(speicher, &z->kompositum.eigenschaften, ek);
                    }
                } break;
                case AST_KNOTEN_AUSDRUCK_IMPORT:
                    z->import = q->import;
                    break;
                case AST_KNOTEN_AUSDRUCK_ROUTINE:
                {
                    if (q->routine.prägung_ziel != NULL && !q->routine.prägung_benannt)
                    {
                        // `#prägen` als Ausdruck entsteht in jeder Ausprägung neu: seine Werte können sich unterscheiden
                        z->routine.rückgabe = syn_spezifizierung_ungültig(speicher, knoten->spanne);
                        z->routine.rumpf = syn_anweisung_ungültig(speicher, knoten->spanne);
                        z->routine.prägung_ziel = KLON_K(q->routine.prägung_ziel);
                        z->routine.prägung_argumente = KLON_K(q->routine.prägung_argumente);
                        break;
                    }
                    z->routine.eingeprägt = KLON_F(q->routine.eingeprägt);
                    z->routine.heimat_zone = q->routine.heimat_zone;
                    z->routine.parameter = KLON_F(q->routine.parameter);
                    z->routine.rückgabe = KLON_K(q->routine.rückgabe);
                    z->routine.rückgaben = bis_feld_zgr(speicher, sizeof(SYN_rückgabe_eintrag_t));
                    for (g32 i = 0; i < bis_feld_anzahl(q->routine.rückgaben); ++i)
                    {
                        SYN_rückgabe_eintrag_t* re = bis_feld_zgr_element(q->routine.rückgaben, i);
                        SYN_knoten_t* rspez = (re->spezifizierung != NULL && re->spezifizierung == q->routine.rückgabe)
                            ? z->routine.rückgabe
                            : KLON_K(re->spezifizierung);
                        SYN_rückgabe_eintrag_t* rek = syn_rückgabe_eintrag(
                            speicher, re->spanne, re->name, rspez);
                        rek->standard = re->standard != NULL ? KLON_K(re->standard) : NULL;
                        bis_feld_zgr_hinzufügen(speicher, &z->routine.rückgaben, rek);
                    }
                    z->routine.rumpf = KLON_K(q->routine.rumpf);
                    z->routine.einfang = q->routine.einfang != NULL ? KLON_K(q->routine.einfang) : NULL;
                    z->routine.generik_parameter = syn_generik_parameter_klonen(speicher, q->routine.generik_parameter, id_behalten);
                    z->routine.wobei_schranken = syn_wobei_schranken_klonen(speicher, q->routine.wobei_schranken, id_behalten);
                    z->routine.ist_methode = q->routine.ist_methode;
                    z->routine.ego_ist_zeiger = q->routine.ego_ist_zeiger;
                    z->routine.eingebaut = q->routine.eingebaut;
                    z->routine.ohne_rumpf = q->routine.ohne_rumpf;
                    z->routine.ist_export = q->routine.ist_export;
                    z->routine.export_name = q->routine.export_name;
                    z->routine.export_spanne = q->routine.export_spanne;
                    z->routine.prozessor = q->routine.prozessor;
                    z->routine.prozessor_spanne = q->routine.prozessor_spanne;
                    z->routine.anpassen = q->routine.anpassen; // wird vor jeder Auswertung geklont
                } break;
                case AST_KNOTEN_AUSDRUCK_VARIANTE:
                {
                    z->variante.tag_typ = KLON_K(q->variante.tag_typ);
                    z->variante.einträge = syn_variante_liste_klonen(speicher, q->variante.einträge, id_behalten);
                } break;
                case AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ:
                    z->variante_kurz.name = q->variante_kurz.name;
                    z->variante_kurz.aufgelöster_index = -1;
                    break;
                case AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT:
                    z->variante_konstrukt.basis = KLON_K(q->variante_konstrukt.basis);
                    z->variante_konstrukt.kompositum = KLON_K(q->variante_konstrukt.kompositum);
                    z->variante_konstrukt.aufgelöster_index = -1;
                    break;
                case AST_KNOTEN_AUSDRUCK_WEICHE:
                    z->weiche.ausdruck = KLON_K(q->weiche.ausdruck);
                    z->weiche.muster = syn_muster_liste_klonen(speicher, q->weiche.muster, id_behalten);
                    break;
                case AST_KNOTEN_AUSDRUCK_VARIADISCH:
                    z->variadisch.elemente = KLON_F(q->variadisch.elemente);
                    z->variadisch.ist_spreizung = q->variadisch.ist_spreizung;
                    z->variadisch.ist_gepackt = q->variadisch.ist_gepackt;
                    break;
                case AST_KNOTEN_AUSDRUCK_ODER_ERGO:
                    z->oder_ergo.ausdruck = KLON_K(q->oder_ergo.ausdruck);
                    break;
                case AST_KNOTEN_AUSDRUCK_GENERIK_INSTANZ:
                    z->generik_instanz.basis = KLON_K(q->generik_instanz.basis);
                    z->generik_instanz.typ_argumente = KLON_F(q->generik_instanz.typ_argumente);
                    break;
                case AST_KNOTEN_AUSDRUCK_TYP_ALS:
                    z->typ_als.typ_spez = KLON_K(q->typ_als.typ_spez);
                    z->typ_als.vertrag_spez = KLON_K(q->typ_als.vertrag_spez);
                    break;
                case AST_KNOTEN_AUSDRUCK_VERTRAG:
                {
                    z->vertrag.super_verträge = KLON_F(q->vertrag.super_verträge);
                    z->vertrag.methoden = KLON_F(q->vertrag.methoden);
                    z->vertrag.assoziierte_typen = bis_feld_zgr(speicher, sizeof(SYN_vertrag_typ_t));
                    for (g32 i = 0; i < bis_feld_anzahl(q->vertrag.assoziierte_typen); ++i)
                    {
                        SYN_vertrag_typ_t* vt = bis_feld_zgr_element(q->vertrag.assoziierte_typen, i);
                        SYN_vertrag_typ_t* vtk = syn_vertrag_typ(
                            speicher, vt->spanne, vt->name, KLON_F(vt->schranken));
                        bis_feld_zgr_hinzufügen(speicher, &z->vertrag.assoziierte_typen, vtk);
                    }
                    z->vertrag.assoziierte_konstanten = KLON_F(q->vertrag.assoziierte_konstanten);
                    z->vertrag.annahmen = KLON_F(q->vertrag.annahmen);
                } break;
                case AST_KNOTEN_AUSDRUCK_TYP:
                    z->typ.spezifizierung = KLON_K(q->typ.spezifizierung);
                    break;
                case AST_KNOTEN_AUSDRUCK_UNDEFINIERT:
                    break;
                default:
                    break;
            }
            return k;
        }

        case AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG:
        {
            SYN_knoten_t* k = syn_spezifizierung(speicher, knoten->art, knoten->spanne);
            if (id_behalten) { k->id = knoten->id; }
            SYN_spezifizierung_t* q = knoten->spezifizierung;
            SYN_spezifizierung_t* z = k->spezifizierung;
            z->ist_variadisch = q->ist_variadisch;
            z->ist_c_variadisch = q->ist_c_variadisch;
            z->ist_bestimmend = q->ist_bestimmend;
            z->index_bestimmend = q->index_bestimmend;
            switch (knoten->art)
            {
                case AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER:
                    z->bezeichner.name = q->bezeichner.name;
                    z->bezeichner.typ_argumente = KLON_F(q->bezeichner.typ_argumente);
                    break;
                case AST_KNOTEN_SPEZIFIZIERUNG_FELD:
                    z->feld.basis = KLON_K(q->feld.basis);
                    z->feld.index = KLON_K(q->feld.index);
                    break;
                case AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER:
                    z->zeiger.basis = KLON_K(q->zeiger.basis);
                    z->zeiger.ist_mehrfach = q->zeiger.ist_mehrfach;
                    break;
                case AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE:
                {
                    z->routine.parameter = KLON_F(q->routine.parameter);
                    z->routine.rückgabe = KLON_K(q->routine.rückgabe);
                    z->routine.ist_fremd = q->routine.ist_fremd;
                    z->routine.rückgaben = bis_feld_zgr(speicher, sizeof(SYN_rückgabe_eintrag_t));
                    for (g32 i = 0; i < bis_feld_anzahl(q->routine.rückgaben); ++i)
                    {
                        SYN_rückgabe_eintrag_t* re = bis_feld_zgr_element(q->routine.rückgaben, i);
                        SYN_knoten_t* rspez = (re->spezifizierung != NULL && re->spezifizierung == q->routine.rückgabe)
                            ? z->routine.rückgabe
                            : KLON_K(re->spezifizierung);
                        SYN_rückgabe_eintrag_t* rek = syn_rückgabe_eintrag(
                            speicher, re->spanne, re->name, rspez);
                        rek->standard = re->standard != NULL ? KLON_K(re->standard) : NULL;
                        bis_feld_zgr_hinzufügen(speicher, &z->routine.rückgaben, rek);
                    }
                } break;
                case AST_KNOTEN_SPEZIFIZIERUNG_DYN:
                    z->dyn.vertrag_spez = KLON_K(q->dyn.vertrag_spez);
                    break;
                case AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT:
                    z->assoziiert.basis_spez = KLON_K(q->assoziiert.basis_spez);
                    z->assoziiert.vertrag_spez = KLON_K(q->assoziiert.vertrag_spez);
                    z->assoziiert.name = q->assoziiert.name;
                    z->assoziiert.typ_argumente = KLON_F(q->assoziiert.typ_argumente);
                    break;
                default:
                    break;
            }
            return k;
        }

        case AST_KNOTEN_KATEGORIE_DEKLARATION:
        {
            SYN_deklaration_t* q = knoten->deklaration;
            SYN_knoten_t* k = syn_deklaration(
                speicher, knoten->art, knoten->spanne,
                KLON_F(q->namen),
                KLON_K(q->spezifizierung),
                KLON_K(q->initialisierung));
            if (id_behalten) { k->id = knoten->id; }
            SYN_deklaration_t* z = k->deklaration;
            k->merkmale = knoten->merkmale;
            z->ist_eingebettet = q->ist_eingebettet;
            z->marken = q->marken;
            z->ist_weiterer_name = q->ist_weiterer_name;
            z->ist_lokal = q->ist_lokal;
            z->ist_beliebig = q->ist_beliebig;
            z->bündel_art = q->bündel_art;
            z->ist_parameter = q->ist_parameter;
            z->ist_programmweit = q->ist_programmweit;
            z->parameter_gesetzt = q->parameter_gesetzt;
            z->parameter_zuweisung = q->parameter_zuweisung;
            z->parameter_typ = q->parameter_typ;
            z->parameter_spanne = q->parameter_spanne;
            if (q->ist_parameter && knoten->art == AST_KNOTEN_DEKLARATION_TYP_ALIAS)
            {
                z->parameter_schranken = KLON_F(q->parameter_schranken);
            }
            z->generik_parameter = syn_generik_parameter_klonen(speicher, q->generik_parameter, id_behalten);
            z->wobei_schranken = syn_wobei_schranken_klonen(speicher, q->wobei_schranken, id_behalten);
            z->ist_fremd = q->ist_fremd;
            z->fremd_bibliothek = q->fremd_bibliothek;
            z->fremd_symbol = q->fremd_symbol;
            z->fremd_symbol_ausdrücklich = q->fremd_symbol_ausdrücklich;
            z->fremd_bibliothek_knoten = q->fremd_bibliothek_knoten;
            z->fremd_bibliothek_spanne = q->fremd_bibliothek_spanne;
            z->ist_fremd_bereich = q->ist_fremd_bereich;
            switch (knoten->art)
            {
                case AST_KNOTEN_DEKLARATION_ROUTINE:
                    z->routine.ausdruck = KLON_K(q->routine.ausdruck);
                    break;
                case AST_KNOTEN_DEKLARATION_SCHABLONE:
                    z->schablone.eigenschaften = KLON_F(q->schablone.eigenschaften);
                    break;
                case AST_KNOTEN_DEKLARATION_VEREINIGUNG:
                    z->vereinigung.eigenschaften = KLON_F(q->vereinigung.eigenschaften);
                    break;
                case AST_KNOTEN_DEKLARATION_IMPORT:
                    z->import.ausdruck = KLON_K(q->import.ausdruck);
                    break;
                case AST_KNOTEN_DEKLARATION_VARIANTE:
                    z->variante.ausdruck = KLON_K(q->variante.ausdruck);
                    break;
                case AST_KNOTEN_DEKLARATION_VERTRAG:
                    z->vertrag.ausdruck = KLON_K(q->vertrag.ausdruck);
                    break;
                case AST_KNOTEN_DEKLARATION_TYP_ALIAS:
                    z->typ_alias.ziel = KLON_K(q->typ_alias.ziel);
                    break;
                case AST_KNOTEN_DEKLARATION_IMPL:
                    z->impl.vertrag_spez = KLON_K(q->impl.vertrag_spez);
                    z->impl.ziel_spez = KLON_K(q->impl.ziel_spez);
                    z->impl.methoden = KLON_F(q->impl.methoden);
                    z->impl.assoziierte_typen = KLON_F(q->impl.assoziierte_typen);
                    z->impl.assoziierte_konstanten = KLON_F(q->impl.assoziierte_konstanten);
                    z->impl.mitglieder = KLON_F(q->impl.mitglieder);
                    z->impl.hat_mitglieder = q->impl.hat_mitglieder;
                    break;
                case AST_KNOTEN_DEKLARATION_KONSTANTE:
                    if (z->initialisierung != NULL && q->initialisierung != NULL)
                    {
                        z->initialisierung->wert = q->initialisierung->wert;
                        z->initialisierung->datentyp = q->initialisierung->datentyp;
                    }
                    break;
                default:
                    break;
            }
            return k;
        }

        case AST_KNOTEN_KATEGORIE_ANWEISUNG:
        {
            SYN_knoten_t* k = syn_anweisung(speicher, knoten->art, knoten->spanne);
            memcpy(k->eingriffe, knoten->eingriffe, sizeof(k->eingriffe));
            if (id_behalten) { k->id = knoten->id; }
            SYN_anweisung_t* q = knoten->anweisung;
            SYN_anweisung_t* z = k->anweisung;
            switch (knoten->art)
            {
                case AST_KNOTEN_ANWEISUNG_BEDINGT:
                    // Abhängige `#wenn` werden erst an der geklonten Ausprägung entschieden
                    z->bedingt = q->bedingt;
                    z->bedingt.bedingung = KLON_K(q->bedingt.bedingung);
                    z->bedingt.dann = q->bedingt.varianten
                        ? syn_variante_liste_klonen(speicher, q->bedingt.dann, id_behalten)
                        : KLON_F(q->bedingt.dann);
                    z->bedingt.sonst = q->bedingt.varianten
                        ? syn_variante_liste_klonen(speicher, q->bedingt.sonst, id_behalten)
                        : KLON_F(q->bedingt.sonst);
                    k->herkunft = knoten->herkunft;
                    k->glied_anfang = knoten->glied_anfang;
                    k->glied_ende = knoten->glied_ende;
                    break;
                case AST_KNOTEN_ANWEISUNG_FEHLER:
                    z->fehler = q->fehler;
                    break;
                case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
                    z->zuweisung.op = q->zuweisung.op;
                    z->zuweisung.links = KLON_K(q->zuweisung.links);
                    z->zuweisung.rechts = KLON_K(q->zuweisung.rechts);
                    break;
                case AST_KNOTEN_ANWEISUNG_WENN:
                    z->wenn.muster = syn_muster_knoten_klonen(speicher, q->wenn.muster, id_behalten);
                    z->wenn.bedingung = KLON_K(q->wenn.bedingung);
                    z->wenn.rumpf = KLON_K(q->wenn.rumpf);
                    z->wenn.alternative = KLON_K(q->wenn.alternative);
                    break;
                case AST_KNOTEN_ANWEISUNG_FÜR:
                    z->für.index = KLON_K(q->für.index);
                    z->für.bedingung = KLON_K(q->für.bedingung);
                    z->für.rumpf = KLON_K(q->für.rumpf);
                    break;
                case AST_KNOTEN_ANWEISUNG_SOLANGE:
                    z->solange.muster = syn_muster_knoten_klonen(speicher, q->solange.muster, id_behalten);
                    z->solange.bedingung = KLON_K(q->solange.bedingung);
                    z->solange.rumpf = KLON_K(q->solange.rumpf);
                    break;
                case AST_KNOTEN_ANWEISUNG_BLOCK:
                    z->block.anweisungen = KLON_F(q->block.anweisungen);
                    break;
                case AST_KNOTEN_ANWEISUNG_DEKLARATION:
                    z->deklaration.deklaration = KLON_K(q->deklaration.deklaration);
                    break;
                case AST_KNOTEN_ANWEISUNG_IMPORT:
                    z->import = q->import;
                    break;
                case AST_KNOTEN_ANWEISUNG_LADE:
                    z->lade = q->lade;
                    break;
                case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
                    z->ausdruck.ausdruck = KLON_K(q->ausdruck.ausdruck);
                    break;
                case AST_KNOTEN_ANWEISUNG_FINAL:
                    z->final.anweisung = KLON_K(q->final.anweisung);
                    break;
                case AST_KNOTEN_ANWEISUNG_WEICHE:
                    z->weiche.ausdruck = KLON_K(q->weiche.ausdruck);
                    z->weiche.muster = syn_muster_liste_klonen(speicher, q->weiche.muster, id_behalten);
                    break;
                case AST_KNOTEN_ANWEISUNG_RES:
                {
                    z->res.ausdruck = KLON_K(q->res.ausdruck);
                    z->res.einträge = bis_feld_zgr(speicher, sizeof(SYN_ergo_eintrag_t));
                    for (g32 i = 0; i < bis_feld_anzahl(q->res.einträge); ++i)
                    {
                        SYN_ergo_eintrag_t* e = bis_feld_zgr_element(q->res.einträge, i);
                        SYN_knoten_t* ea = (e->ausdruck != NULL && e->ausdruck == q->res.ausdruck)
                            ? z->res.ausdruck
                            : KLON_K(e->ausdruck);
                        SYN_ergo_eintrag_t* ek = syn_ergo_eintrag(
                            speicher, e->spanne, e->name, e->ist_benamt, ea);
                        bis_feld_zgr_hinzufügen(speicher, &z->res.einträge, ek);
                    }
                } break;
                case AST_KNOTEN_ANWEISUNG_SPRUNG:
                    z->sprung.markierung = KLON_K(q->sprung.markierung);
                    break;
                case AST_KNOTEN_ANWEISUNG_MARKIERUNG:
                    z->markierung.markierung = q->markierung.markierung;
                    break;
                case AST_KNOTEN_ANWEISUNG_AUSGABE:
                    z->ausgabe.ausdruck = KLON_K(q->ausgabe.ausdruck);
                    z->ausgabe.art = q->ausgabe.art;
                    break;
                case AST_KNOTEN_ANWEISUNG_WERT:
                    z->wert.ausdruck = KLON_K(q->wert.ausdruck);
                    break;
                case AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG:
                {
                    z->mehrfach_bindung.ausdruck = KLON_K(q->mehrfach_bindung.ausdruck);
                    z->mehrfach_bindung.ist_lokal = q->mehrfach_bindung.ist_lokal;
                    z->mehrfach_bindung.ziele = bis_feld_zgr(speicher, sizeof(SYN_bindung_ziel_t));
                    for (g32 i = 0; i < bis_feld_anzahl(q->mehrfach_bindung.ziele); ++i)
                    {
                        SYN_bindung_ziel_t* bz = bis_feld_zgr_element(q->mehrfach_bindung.ziele, i);
                        SYN_bindung_ziel_t* bzk = syn_bindung_ziel(
                            speicher, bz->spanne, bz->name, bz->ist_platzhalter, bz->art, KLON_K(bz->spezifizierung));
                        bzk->ort = KLON_K(bz->ort);
                        bis_feld_zgr_hinzufügen(speicher, &z->mehrfach_bindung.ziele, bzk);
                    }
                } break;
                case AST_KNOTEN_ANWEISUNG_ANNAHME:
                    z->annahme.bedingung = KLON_K(q->annahme.bedingung);
                    break;
                case AST_KNOTEN_ANWEISUNG_UNERREICHBAR:
                    break;
                case AST_KNOTEN_ANWEISUNG_MIT:
                    z->mit.ziel = KLON_K(q->mit.ziel);
                    z->mit.auswahl = KLON_F(q->mit.auswahl);
                    z->mit.versteckte_deklaration = KLON_K(q->mit.versteckte_deklaration);
                    z->mit.versteckter_name = q->mit.versteckter_name;
                    z->mit.symbole = bis_feld_zgr(speicher, sizeof(SEM_symbol_t));
                    break;
                case AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG:
                    z->schiebe_umgebung.ist_einzelfeld = q->schiebe_umgebung.ist_einzelfeld;
                    z->schiebe_umgebung.feld_name = q->schiebe_umgebung.feld_name;
                    z->schiebe_umgebung.ausdruck = KLON_K(q->schiebe_umgebung.ausdruck);
                    z->schiebe_umgebung.rumpf = KLON_K(q->schiebe_umgebung.rumpf);
                    break;
                case AST_KNOTEN_ANWEISUNG_ERWEITERUNG:
                    z->eigener = syn_eigener_klonen(speicher, q->eigener, id_behalten);
                    break;
                case AST_KNOTEN_ANWEISUNG_MIT_RAHMEN:
                    z->mit_rahmen.name = KLON_K(q->mit_rahmen.name);
                    z->mit_rahmen.spezifizierung = KLON_K(q->mit_rahmen.spezifizierung);
                    z->mit_rahmen.ausdruck = KLON_K(q->mit_rahmen.ausdruck);
                    z->mit_rahmen.rumpf = KLON_K(q->mit_rahmen.rumpf);
                    break;
                default:
                    break;
            }
            return k;
        }

        default:
            return NULL;
    }
#undef KLON_K
#undef KLON_F
}

SYN_knoten_t*
syn_knoten_klonen(BIS_speicher_t* speicher, SYN_knoten_t* knoten)
{
    return syn_knoten_klonen_intern(speicher, knoten, false);
}

SYN_asb_t*
syn_asb_klonen(BIS_speicher_t* speicher, SYN_asb_t* asb)
{
    if (asb == NULL)
    {
        return NULL;
    }
    SYN_asb_t* erg = speicher->Anfordern(speicher, sizeof(SYN_asb_t));
    *erg = (SYN_asb_t){0};
    erg->dateiname = asb->dateiname;
    erg->anweisungen = syn_feld_knoten_klonen(speicher, asb->anweisungen, true);
    erg->geladene = asb->geladene;
    erg->auflösung = NULL;
    // Verweise von fremd-Bereichsroutinen auf ihren geklonten Bibliotheksknoten umbiegen
    g32 anzahl = bis_feld_anzahl(asb->anweisungen);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* neu_anw = bis_feld_zgr_element(erg->anweisungen, i);
        if (neu_anw == NULL || neu_anw->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }
        SYN_knoten_t* neu_dekl = neu_anw->anweisung->deklaration.deklaration;
        if (neu_dekl == NULL || neu_dekl->art != AST_KNOTEN_DEKLARATION_ROUTINE ||
            !neu_dekl->deklaration->ist_fremd_bereich || neu_dekl->deklaration->fremd_bibliothek_knoten == NULL)
        {
            continue;
        }
        SYN_knoten_t* gesucht = neu_dekl->deklaration->fremd_bibliothek_knoten;
        for (g32 j = 0; j < anzahl; ++j)
        {
            SYN_knoten_t* a = bis_feld_zgr_element(asb->anweisungen, j);
            if (a != NULL && a->art == AST_KNOTEN_ANWEISUNG_DEKLARATION &&
                a->anweisung->deklaration.deklaration == gesucht)
            {
                SYN_knoten_t* n = bis_feld_zgr_element(erg->anweisungen, j);
                neu_dekl->deklaration->fremd_bibliothek_knoten = n->anweisung->deklaration.deklaration;
                break;
            }
        }
    }
    return erg;
}
/* }}} */
