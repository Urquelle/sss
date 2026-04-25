#include "spf/asb.h"
#include "bis/feld.h"
#include "bis/speicher.h"
#include "bis/text.h"

g64 global_asb_knoten_id = 0;

SYN_muster_t*
syn_muster(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t *muster, SYN_knoten_t *anweisung)
{
    SYN_muster_t* erg = speicher->Anfordern(speicher, sizeof(SYN_muster_t));

    erg->spanne = spanne;
    erg->muster = muster;
    erg->anweisung = anweisung;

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
    return erg;
}
// ausdruck {{{
SYN_knoten_t*
syn_ausdruck(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne)
{
    SYN_knoten_t* erg = syn_knoten(speicher, art, AST_KNOTEN_KATEGORIE_AUSDRUCK, spanne);
    erg->ausdruck  = speicher->Anfordern(speicher, sizeof(SYN_ausdruck_t));
    return erg;
}

SYN_knoten_t*
syn_ausdruck_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_UNGÜLTIG, spanne);
    return erg;
}

SYN_knoten_t*
syn_ausdruck_ganzzahl(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 wert)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_GANZZAHL, spanne);
    erg->ausdruck->ganzzahl.wert = wert;
    return erg;
}

SYN_knoten_t*
syn_ausdruck_dezimalzahl(BIS_speicher_t* speicher, SPF_spanne_t spanne, d32 wert)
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

SYN_knoten_t*
syn_ausdruck_import(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_glied_t* raute, BIS_text_t dateiname)
{
    SYN_knoten_t* erg  = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_IMPORT, spanne);
    erg->ausdruck->import.raute = raute;
    erg->ausdruck->import.dateiname = dateiname;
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
syn_ausdruck_option(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_knoten_t*) eigenschaften)
{
    SYN_knoten_t* erg = syn_ausdruck(speicher, AST_KNOTEN_AUSDRUCK_OPTION, spanne);
    erg->ausdruck->option.eigenschaften = eigenschaften;
    return erg;
}

w32 syn_ausdruck_gültig(Spf_Ausdruck* ausdruck)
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
// }}}
// deklaration {{{
SYN_knoten_t*
syn_deklaration(BIS_speicher_t* speicher, g32 art,
    SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen,
    SYN_knoten_t* spezifizierung, SYN_knoten_t* initialisierung)
{
    SYN_knoten_t* erg = syn_knoten(speicher, art, AST_KNOTEN_KATEGORIE_DEKLARATION, spanne);
    erg->deklaration = speicher->Anfordern(speicher, sizeof(SYN_deklaration_t));
    erg->deklaration->namen = namen;
    erg->deklaration->spezifizierung = spezifizierung;
    erg->deklaration->initialisierung = initialisierung;
    erg->deklaration->symbol = NULL;
    return erg;
}

SYN_knoten_t*
syn_deklaration_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    SYN_knoten_t* erg = syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_UNGÜLTIG,
        spanne, bis_feld_zgr(speicher, 0),
        syn_spezifizierung_ungültig(speicher, spanne),
        syn_ausdruck_ungültig(speicher, spanne));
    return erg;
}

SYN_knoten_t*
syn_deklaration_variable(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen,
    SYN_knoten_t* spezifizierung, SYN_knoten_t* initialisierung)
{
    SYN_knoten_t* erg = syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_VARIABLE,
        spanne,
        namen,
        spezifizierung,
        initialisierung);
    return erg;
}

SYN_knoten_t*
syn_deklaration_routine(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SYN_knoten_t* spezifizierung, SYN_knoten_t* ausdruck)
{
    SYN_knoten_t* erg = syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_ROUTINE,
        spanne,
        namen,
        spezifizierung,
        syn_ausdruck_ungültig(speicher, spanne));
    erg->deklaration->routine.ausdruck = ausdruck;
    return erg;
}

SYN_knoten_t*
syn_deklaration_schablone(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, BIS_Feld(SYN_knoten_t*) eigenschaften)
{
    SYN_knoten_t* erg = syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_SCHABLONE,
        spanne,
        namen,
        syn_spezifizierung_ungültig(speicher, spanne),
        syn_ausdruck_ungültig(speicher, spanne));
    erg->deklaration->schablone.eigenschaften = eigenschaften;
    return erg;
}

SYN_knoten_t*
syn_deklaration_import(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SYN_knoten_t* ausdruck)
{
    SYN_knoten_t* erg = syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_IMPORT,
        spanne,
        namen,
        syn_spezifizierung_ungültig(speicher, spanne),
        syn_ausdruck_ungültig(speicher, spanne));
    erg->deklaration->import.ausdruck = ausdruck;
    return erg;
}

SYN_knoten_t*
syn_deklaration_option(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SYN_knoten_t* ausdruck)
{
    SYN_knoten_t* erg = syn_deklaration(speicher,
        AST_KNOTEN_DEKLARATION_OPTION,
        spanne,
        namen,
        syn_spezifizierung_ungültig(speicher, spanne),
        syn_ausdruck_ungültig(speicher, spanne));
    erg->deklaration->option.ausdruck = ausdruck;
    return erg;
}
// }}}
// anweisung {{{
SYN_knoten_t*
syn_anweisung(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne)
{
    SYN_knoten_t* erg = syn_knoten(speicher, art, AST_KNOTEN_KATEGORIE_ANWEISUNG, spanne);
    erg->anweisung = speicher->Anfordern(speicher, sizeof(SYN_anweisung_t));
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
            fprintf(ausgabe, "%*.sAusdruck: ", tiefe*4, " ");
            syn_ausdruck_ausgeben(speicher, knoten, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_KATEGORIE_DEKLARATION:
        {
            fprintf(ausgabe, "%*.sDeklaration: ", tiefe*4, " ");
            syn_deklaration_ausgeben(speicher, knoten, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG:
        {
            fprintf(ausgabe, "%*.sSpezifizierung: ", tiefe*4, " ");
            syn_spezifizierung_ausgeben(speicher, knoten, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_KATEGORIE_ANWEISUNG:
        {
            fprintf(ausgabe, "%*.sAnweisung: ", tiefe*4, " ");
            syn_anweisung_ausgeben(speicher, knoten, tiefe+1, ausgabe);
        } break;

        default: assert(0);
    }
}

void
syn_ausdruck_ausgeben(BIS_speicher_t* speicher, SYN_knoten_t* knoten, g32 tiefe, FILE* ausgabe)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            fprintf(ausgabe, ": (");
            bis_text_ausgeben(ausdruck->bezeichner.wert, ausgabe);
            fprintf(ausgabe, ")");
        } break;

        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            fprintf(ausgabe, "\n");
            syn_ausdruck_ausgeben(speicher, ausdruck->unär.ausdruck, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_AUSDRUCK_BINÄR:
        {
            fprintf(ausgabe, "\n");
            syn_ausdruck_ausgeben(speicher, ausdruck->binär.links, tiefe+1, ausgabe);
            fprintf(ausgabe, "\n");
            syn_ausdruck_ausgeben(speicher, ausdruck->binär.rechts, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_AUSDRUCK_KLAMMER:
        {
            fprintf(ausgabe, "\n");
            syn_ausdruck_ausgeben(speicher, ausdruck->klammer.ausdruck, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_AUSDRUCK_AUFRUF:
        {
            fprintf(ausgabe, "\n");
            syn_ausdruck_ausgeben(speicher, ausdruck->aufruf.basis, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            fprintf(ausgabe, "\n");
            syn_ausdruck_ausgeben(speicher, ausdruck->eigenschaft.basis, tiefe+1, ausgabe);
        } break;
    }
}

void
syn_anweisung_ausgeben(BIS_speicher_t* speicher, SYN_knoten_t* knoten, g32 tiefe, FILE* ausgabe)
{
    SYN_anweisung_t* anweisung = knoten->anweisung;
    switch (knoten->art)
    {
        case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
        {
            fprintf(ausgabe, "\n");
            syn_ausdruck_ausgeben(speicher, anweisung->ausdruck.ausdruck, tiefe+1, ausgabe);
        } break;

        case AST_KNOTEN_ANWEISUNG_DEKLARATION:
        {
            fprintf(ausgabe, "\n");
            syn_deklaration_ausgeben(speicher, anweisung->deklaration.deklaration, tiefe+1, ausgabe);
        } break;
    }

    fprintf(ausgabe, "\n");
}

void
syn_deklaration_ausgeben(BIS_speicher_t* speicher, SYN_knoten_t* knoten, g32 tiefe, FILE* ausgabe)
{
    SYN_deklaration_t* deklaration = knoten->deklaration;

    fprintf(ausgabe, "\n");
    for (int i = 0; i < bis_feld_anzahl(deklaration->namen); ++i)
    {
        fprintf(ausgabe, "%*.s%s", (tiefe+1)*4, " ", i == 0 ? "" : ",");
        BIS_text_t name = *(BIS_text_t*)bis_feld_zgr_element(deklaration->namen, i);
        bis_text_ausgeben(name, ausgabe);

        if (deklaration->spezifizierung->art != AST_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG)
        {
            fprintf(ausgabe, "\n");
            syn_spezifizierung_ausgeben(speicher, deklaration->spezifizierung, tiefe+1, ausgabe);
        }

        if (deklaration->initialisierung->art != AST_KNOTEN_AUSDRUCK_UNGÜLTIG)
        {
            fprintf(ausgabe, "\n");
            syn_ausdruck_ausgeben(speicher, deklaration->initialisierung, tiefe+1, ausgabe);
        }
    }
}

void
syn_spezifizierung_ausgeben(BIS_speicher_t* speicher, SYN_knoten_t* spezifizierung, g32 tiefe, FILE* ausgabe)
{
}
/* }}} */
