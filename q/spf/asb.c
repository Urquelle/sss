#include "spf/asb.h"
#include "bis/feld.h"
#include "bis/speicher.h"
#include "bis/text.h"

g64 global_id = 0;

SPF_syn_muster_t*
spf_syn_muster(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_ausdruck_t *muster, SPF_syn_anweisung_t *anweisung)
{
    SPF_syn_muster_t* erg = speicher->Anfordern(speicher, sizeof(SPF_syn_muster_t));

    erg->spanne = spanne;
    erg->muster = muster;
    erg->anweisung = anweisung;

    return erg;
}

SPF_syn_marke_t*
spf_syn_marke(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t wert)
{
    SPF_syn_marke_t* erg = speicher->Anfordern(speicher, sizeof(SPF_syn_marke_t));

    erg->spanne = spanne;
    erg->wert = wert;

    return erg;
}

SPF_syn_knoten_t*
spf_syn_knoten(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne)
{
    SPF_syn_knoten_t* erg = speicher->Anfordern(speicher, sizeof(SPF_syn_knoten_t));

    erg->id = ++global_id;
    erg->art = art;
    erg->spanne = spanne;

    return erg;
}
// ausdruck {{{
SPF_syn_ausdruck_t*
spf_syn_ausdruck(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne)
{
    SPF_syn_ausdruck_t* erg  = speicher->Anfordern(speicher, sizeof(SPF_syn_ausdruck_t));
    erg->basis = spf_syn_knoten(speicher, art, spanne);

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_UNGÜLTIG, spanne);

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_ganzzahl(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 wert)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_GANZZAHL, spanne);

    erg->ganzzahl.wert = wert;

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_dezimalzahl(BIS_speicher_t* speicher, SPF_spanne_t spanne, d32 wert)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_DEZIMALZAHL, spanne);

    erg->dezimalzahl.wert = wert;

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_bezeichner(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t wert)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER, spanne);

    erg->bezeichner.wert = wert;

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_text(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t wert)
{
    SPF_syn_ausdruck_t *erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_TEXT, spanne);

    erg->text.wert = wert;

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_binär(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 op, SPF_syn_ausdruck_t* links, SPF_syn_ausdruck_t* rechts)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_BINÄR, spanne);

    erg->binär.op = op;
    erg->binär.links = links;
    erg->binär.rechts = rechts;

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_unär(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 op, SPF_syn_ausdruck_t* ausdruck)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_UNÄR, spanne);

    erg->unär.op = op;
    erg->unär.ausdruck = ausdruck;

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_klammer(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_ausdruck_t* ausdruck)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_KLAMMER, spanne);

    erg->klammer.ausdruck = ausdruck;

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_index(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_ausdruck_t* basis, SPF_syn_ausdruck_t* index)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_INDEX, spanne);

    erg->index.basis = basis;
    erg->index.index = index;

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_eigenschaft(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_ausdruck_t* basis, SPF_syn_ausdruck_t* eigenschaft)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_EIGENSCHAFT, spanne);

    erg->eigenschaft.basis = basis;
    erg->eigenschaft.eigenschaft = eigenschaft;

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_aufruf(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_ausdruck_t* basis, BIS_Feld(SPF_syn_ausdruck_t*) argumente)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_AUFRUF, spanne);

    erg->aufruf.basis = basis;
    erg->aufruf.argumente = argumente;

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_ausführen(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_ausdruck_t* ausdruck)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_AUSFÜHREN, spanne);

    erg->ausführen.ausdruck = ausdruck;

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_reihe(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_ausdruck_t* min, SPF_syn_ausdruck_t* max)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_REIHE, spanne);

    erg->reihe.min = min;
    erg->reihe.max = max;

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_import(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_glied_t* raute, BIS_text_t dateiname)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_IMPORT, spanne);

    erg->import.raute = raute;
    erg->import.dateiname = dateiname;

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_kompositum(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SPF_syn_ausdruck_kompositum_eigenschaft_t*) eigenschaften, w32 ist_benamt, SPF_syn_spezifizierung_t* spezifizierung)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_KOMPOSITUM, spanne);

    erg->kompositum.eigenschaften = eigenschaften;
    erg->kompositum.ist_benamt = ist_benamt;
    erg->kompositum.spezifizierung = spezifizierung;

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_routine(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SPF_syn_deklaration_t*) parameter, SPF_syn_spezifizierung_t* rückgabe, SPF_syn_anweisung_t* rumpf)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_ROUTINE, spanne);

    erg->routine.parameter = parameter;
    erg->routine.rückgabe = rückgabe;
    erg->routine.rumpf = rumpf;

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_schablone(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SPF_syn_deklaration_t*) eigenschaften)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_SCHABLONE, spanne);

    erg->schablone.eigenschaften = eigenschaften;

    return erg;
}

SPF_syn_ausdruck_t*
spf_syn_ausdruck_option(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SPF_syn_deklaration_t*) eigenschaften)
{
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck(speicher, SPF_SYN_KNOTEN_AUSDRUCK_OPTION, spanne);

    erg->option.eigenschaften = eigenschaften;

    return erg;
}
// }}}
// spezifizierung {{{
SPF_syn_spezifizierung_t*
spf_syn_spezifizierung(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne)
{
    SPF_syn_spezifizierung_t* erg = speicher->Anfordern(speicher, sizeof(SPF_syn_spezifizierung_t));
    erg->basis = spf_syn_knoten(speicher, art, spanne);
    erg->größe = 0;

    return erg;
}

SPF_syn_spezifizierung_t*
spf_syn_spezifizierung_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    SPF_syn_spezifizierung_t* erg = spf_syn_spezifizierung(speicher, SPF_SYN_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG, spanne);

    return erg;
}

SPF_syn_spezifizierung_t*
spf_syn_spezifizierung_bezeichner(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name)
{
    SPF_syn_spezifizierung_t* erg = spf_syn_spezifizierung(speicher, SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, spanne);

    erg->bezeichner.name = name;

    return erg;
}

SPF_syn_spezifizierung_t*
spf_syn_spezifizierung_feld(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_spezifizierung_t* basis, SPF_syn_ausdruck_t* index)
{
    SPF_syn_spezifizierung_t* erg = spf_syn_spezifizierung(speicher, SPF_SYN_KNOTEN_SPEZIFIZIERUNG_FELD, spanne);

    erg->feld.basis = basis;
    erg->feld.index = index;

    return erg;
}

SPF_syn_spezifizierung_t*
spf_syn_spezifizierung_zeiger(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_spezifizierung_t* basis)
{
    SPF_syn_spezifizierung_t* erg = spf_syn_spezifizierung(speicher, SPF_SYN_KNOTEN_SPEZIFIZIERUNG_ZEIGER, spanne);

    erg->zeiger.basis = basis;

    return erg;
}

SPF_syn_spezifizierung_t*
spf_syn_spezifizierung_routine(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SPF_syn_spezifizierung_t*) parameter, SPF_syn_spezifizierung_t* rückgabe)
{
    SPF_syn_spezifizierung_t* erg = spf_syn_spezifizierung(speicher, SPF_SYN_KNOTEN_SPEZIFIZIERUNG_ROUTINE, spanne);

    erg->routine.parameter = parameter;
    erg->routine.rückgabe = rückgabe;

    return erg;
}
// }}}
// deklaration {{{
SPF_syn_deklaration_t*
spf_syn_deklaration(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SPF_syn_spezifizierung_t* spezifizierung, SPF_syn_ausdruck_t* initialisierung)
{
    SPF_syn_deklaration_t* erg = speicher->Anfordern(speicher, sizeof(SPF_syn_deklaration_t));
    erg->basis = spf_syn_knoten(speicher, art, spanne);
    erg->namen = namen;
    erg->spezifizierung = spezifizierung;
    erg->initialisierung = initialisierung;
    erg->symbol = NULL;

    return erg;
}

SPF_syn_deklaration_t*
spf_syn_deklaration_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    SPF_syn_deklaration_t* erg = spf_syn_deklaration(speicher, SPF_SYN_KNOTEN_DEKLARATION_UNGÜLTIG, spanne, bis_feld_zgr(speicher, 0), spf_syn_spezifizierung_ungültig(speicher, spanne), spf_syn_ausdruck_ungültig(speicher, spanne));

    return erg;
}

SPF_syn_deklaration_t*
spf_syn_deklaration_variable(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SPF_syn_spezifizierung_t* spezifizierung, SPF_syn_ausdruck_t* initialisierung)
{
    SPF_syn_deklaration_t* erg = spf_syn_deklaration(speicher, SPF_SYN_KNOTEN_DEKLARATION_VARIABLE, spanne, namen, spezifizierung, initialisierung);

    return erg;
}

SPF_syn_deklaration_t*
spf_syn_deklaration_routine(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SPF_syn_spezifizierung_t* spezifizierung, SPF_syn_ausdruck_t* ausdruck)
{
    SPF_syn_deklaration_t* erg = spf_syn_deklaration(speicher, SPF_SYN_KNOTEN_DEKLARATION_ROUTINE, spanne, namen, spezifizierung, spf_syn_ausdruck_ungültig(speicher, spanne));

    erg->routine.ausdruck = ausdruck;

    return erg;
}

SPF_syn_deklaration_t*
spf_syn_deklaration_schablone(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, BIS_Feld(SPF_syn_deklaration_t*) eigenschaften)
{
    SPF_syn_deklaration_t* erg = spf_syn_deklaration(speicher, SPF_SYN_KNOTEN_DEKLARATION_SCHABLONE, spanne, namen, spf_syn_spezifizierung_ungültig(speicher, spanne), spf_syn_ausdruck_ungültig(speicher, spanne));

    erg->schablone.eigenschaften = eigenschaften;

    return erg;
}

SPF_syn_deklaration_t*
spf_syn_deklaration_import(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SPF_syn_ausdruck_t* ausdruck)
{
    SPF_syn_deklaration_t* erg = spf_syn_deklaration(speicher, SPF_SYN_KNOTEN_DEKLARATION_IMPORT, spanne, namen, spf_syn_spezifizierung_ungültig(speicher, spanne), spf_syn_ausdruck_ungültig(speicher, spanne));

    erg->import.ausdruck = ausdruck;

    return erg;
}

SPF_syn_deklaration_t*
spf_syn_deklaration_option(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SPF_syn_ausdruck_t* ausdruck)
{
    SPF_syn_deklaration_t* erg = spf_syn_deklaration(speicher, SPF_SYN_KNOTEN_DEKLARATION_OPTION, spanne, namen, spf_syn_spezifizierung_ungültig(speicher, spanne), spf_syn_ausdruck_ungültig(speicher, spanne));

    erg->option.ausdruck = ausdruck;

    return erg;
}
// }}}
// anweisung {{{
SPF_syn_anweisung_t*
spf_syn_anweisung(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne)
{
    SPF_syn_anweisung_t* erg = speicher->Anfordern(speicher, sizeof(SPF_syn_deklaration_t));
    erg->basis = spf_syn_knoten(speicher, art, spanne);

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_UNGÜLTIG, spanne);

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_zuweisung(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_glied_t* op, SPF_syn_ausdruck_t* links, SPF_syn_ausdruck_t* rechts)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_ZUWEISUNG, spanne);

    erg->zuweisung.op = op;
    erg->zuweisung.links = links;
    erg->zuweisung.rechts = rechts;

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_wenn(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_ausdruck_t* bedingung, SPF_syn_anweisung_t* rumpf, SPF_syn_anweisung_t* alternative)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_WENN, spanne);

    erg->wenn.bedingung = bedingung;
    erg->wenn.rumpf = rumpf;
    erg->wenn.alternative = alternative;

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_für(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_ausdruck_t* index, SPF_syn_ausdruck_t* bedingung, SPF_syn_anweisung_t* rumpf)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_FÜR, spanne);

    erg->für.index = index;
    erg->für.bedingung = bedingung;
    erg->für.rumpf = rumpf;

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_solange(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_ausdruck_t* bedingung, SPF_syn_anweisung_t* rumpf)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_SOLANGE, spanne);

    erg->solange.bedingung = bedingung;
    erg->solange.rumpf = rumpf;

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_block(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SPF_syn_anweisung_t*) anweisungen)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_BLOCK, spanne);

    erg->block.anweisungen = anweisungen;

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_deklaration(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_deklaration_t* deklaration)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_DEKLARATION, spanne);

    erg->deklaration.deklaration = deklaration;

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_import(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t dateiname)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_IMPORT, spanne);

    erg->import.dateiname = dateiname;

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_lade(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t dateiname)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_LADE, spanne);

    erg->lade.dateiname = dateiname;

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_ausdruck(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_ausdruck_t* ausdruck)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_AUSDRUCK, spanne);

    erg->ausdruck.ausdruck = ausdruck;

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_final(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_anweisung_t* anweisung)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_FINAL, spanne);

    erg->final.anweisung = anweisung;

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_weiche(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_ausdruck_t* ausdruck, BIS_Feld(SPF_syn_muster_t*) muster)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_WEICHE, spanne);

    erg->weiche.ausdruck = ausdruck;
    erg->weiche.muster = muster;

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_res(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_ausdruck_t* ausdruck)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_RES, spanne);

    erg->res.ausdruck = ausdruck;

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_weiter(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_WEITER, spanne);

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_sprung(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_ausdruck_t* markierung)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_SPRUNG, spanne);

    erg->sprung.markierung = markierung;

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_raus(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_RAUS, spanne);

    return erg;
}

SPF_syn_anweisung_t*
spf_syn_anweisung_markierung(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t markierung)
{
    SPF_syn_anweisung_t* erg = spf_syn_anweisung(speicher, SPF_SYN_KNOTEN_ANWEISUNG_MARKIERUNG, spanne);

    erg->markierung.markierung = markierung;

    return erg;
}
// }}}

SPF_syn_ausdruck_kompositum_eigenschaft_t*
spf_syn_ausdruck_kompositum_eigenschaft(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name, SPF_syn_ausdruck_t* ausdruck, w32 ist_benamt)
{
    SPF_syn_ausdruck_kompositum_eigenschaft_t* erg = speicher->Anfordern(speicher, sizeof(SPF_syn_ausdruck_kompositum_eigenschaft_t));

    erg->spanne = spanne;
    erg->name = name;
    erg->ausdruck = ausdruck;
    erg->ist_benamt = ist_benamt;

    return erg;
}
/* ausgabe {{{ */
void
spf_syn_asb_ausgeben(BIS_speicher_t* speicher, SPF_syn_asb_t* asb, FILE* ausgabe)
{
    for (g32 i = 0; i < bis_feld_anzahl(asb->anweisungen); ++i)
    {
        SPF_syn_anweisung_t* anweisung = bis_feld_zgr_element(asb->anweisungen, i);
        spf_syn_anweisung_ausgeben(speicher, anweisung, 0, ausgabe);
    }
}

void
spf_syn_knoten_ausgeben(BIS_speicher_t* speicher, SPF_syn_knoten_t* knoten, g32 tiefe, FILE* ausgabe)
{
    switch (knoten->art)
    {
#define X(N, W, B) case N: fprintf(ausgabe, "%*.s%s", tiefe*4, " ", B); break;
        Syn_Knoten_Art
#undef X
    }
}

void
spf_syn_ausdruck_ausgeben(BIS_speicher_t* speicher, SPF_syn_ausdruck_t* ausdruck, g32 tiefe, FILE* ausgabe)
{
    spf_syn_knoten_ausgeben(speicher, ausdruck->basis, tiefe, ausgabe);
    switch (ausdruck->basis->art)
    {
        case SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            fprintf(ausgabe, ": (");
            bis_text_ausgeben(ausdruck->bezeichner.wert, ausgabe);
            fprintf(ausgabe, ")");
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_UNÄR:
        {
            fprintf(ausgabe, "\n");
            spf_syn_ausdruck_ausgeben(speicher, ausdruck->unär.ausdruck, tiefe+1, ausgabe);
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_BINÄR:
        {
            fprintf(ausgabe, "\n");
            spf_syn_ausdruck_ausgeben(speicher, ausdruck->binär.links, tiefe+1, ausgabe);
            fprintf(ausgabe, "\n");
            spf_syn_ausdruck_ausgeben(speicher, ausdruck->binär.rechts, tiefe+1, ausgabe);
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_KLAMMER:
        {
            fprintf(ausgabe, "\n");
            spf_syn_ausdruck_ausgeben(speicher, ausdruck->klammer.ausdruck, tiefe+1, ausgabe);
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_AUFRUF:
        {
            fprintf(ausgabe, "\n");
            spf_syn_ausdruck_ausgeben(speicher, ausdruck->aufruf.basis, tiefe+1, ausgabe);
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            fprintf(ausgabe, "\n");
            spf_syn_ausdruck_ausgeben(speicher, ausdruck->eigenschaft.basis, tiefe+1, ausgabe);
        } break;
    }
}

void
spf_syn_anweisung_ausgeben(BIS_speicher_t* speicher, SPF_syn_anweisung_t* anweisung, g32 tiefe, FILE* ausgabe)
{
    spf_syn_knoten_ausgeben(speicher, anweisung->basis, tiefe, ausgabe);

    switch (anweisung->basis->art)
    {
        case SPF_SYN_KNOTEN_ANWEISUNG_AUSDRUCK:
        {
            fprintf(ausgabe, "\n");
            spf_syn_ausdruck_ausgeben(speicher, anweisung->ausdruck.ausdruck, tiefe+1, ausgabe);
        } break;

        case SPF_SYN_KNOTEN_ANWEISUNG_DEKLARATION:
        {
            fprintf(ausgabe, "\n");
            spf_syn_deklaration_ausgeben(speicher, anweisung->deklaration.deklaration, tiefe+1, ausgabe);
        } break;
    }

    fprintf(ausgabe, "\n");
}

void
spf_syn_deklaration_ausgeben(BIS_speicher_t* speicher, SPF_syn_deklaration_t* deklaration, g32 tiefe, FILE* ausgabe)
{
    spf_syn_knoten_ausgeben(speicher, deklaration->basis, tiefe, ausgabe);

    fprintf(ausgabe, "\n");
    for (int i = 0; i < bis_feld_anzahl(deklaration->namen); ++i)
    {
        fprintf(ausgabe, "%*.s%s", (tiefe+1)*4, " ", i == 0 ? "" : ",");
        BIS_text_t name = *(BIS_text_t*)bis_feld_zgr_element(deklaration->namen, i);
        bis_text_ausgeben(name, ausgabe);

        if (deklaration->spezifizierung->basis->art != SPF_SYN_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG)
        {
            fprintf(ausgabe, "\n");
            spf_syn_spezifizierung_ausgeben(speicher, deklaration->spezifizierung, tiefe+1, ausgabe);
        }

        if (deklaration->initialisierung->basis->art != SPF_SYN_KNOTEN_AUSDRUCK_UNGÜLTIG)
        {
            fprintf(ausgabe, "\n");
            spf_syn_ausdruck_ausgeben(speicher, deklaration->initialisierung, tiefe+1, ausgabe);
        }
    }
}

void
spf_syn_spezifizierung_ausgeben(BIS_speicher_t* speicher, SPF_syn_spezifizierung_t* spezifizierung, g32 tiefe, FILE* ausgabe)
{
    spf_syn_knoten_ausgeben(speicher, spezifizierung->basis, tiefe, ausgabe);
}
/* }}} */
