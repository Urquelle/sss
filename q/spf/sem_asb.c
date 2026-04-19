#include "spf/sem_asb.h"
#include "spf/asb.h"

g64 global_sem_asb_knoten_id = 0;

SPF_sem_knoten_t*
spf_sem_knoten(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, g32 art)
{
    SPF_sem_knoten_t* erg = speicher->Anfordern(speicher, sizeof(SPF_sem_knoten_t));
    erg->syn_knoten = syn_knoten;
    erg->id = ++global_sem_asb_knoten_id;
    erg->art = art;
    return erg;
}

SPF_sem_muster_t*
spf_sem_muster(BIS_speicher_t* speicher,
    SPF_syn_muster_t* syn_knoten,
    Spf_SemAusdruck* ausdruck,
    Spf_SemAnweisung* rumpf)
{
    SPF_sem_muster_t* erg = speicher->Anfordern(speicher, sizeof(SPF_sem_muster_t));
    erg->ausdruck = ausdruck;
    erg->rumpf = rumpf;
    return erg;
}

// ausdrücke {{{
w32
sem_ausdruck_gültig(Spf_SemAusdruck* ausdruck)
{
    w32 erg = (ausdruck != NULL) && (ausdruck->art != SPF_SYN_KNOTEN_AUSDRUCK_UNGÜLTIG);
    return erg;
}

Spf_SemAusdruck*
spf_sem_ausdruck(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    g32 art,
    SPF_sem_operand_t* operand)
{
    SPF_sem_knoten_t* erg = spf_sem_knoten(speicher, syn_knoten, art);
    erg->ausdruck = speicher->Anfordern(speicher, sizeof(SPF_sem_ausdruck_t));
    erg->ausdruck->operand = operand;
    return erg;
}

Spf_SemAusdruck*
spf_sem_knoten_ausdruck_ungültig(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten)
{
    Spf_SemAusdruck* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_UNGÜLTIG, NULL);
    return erg;
}

Spf_SemAusdruck*
spf_sem_ausdruck_bezeichner(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand)
{
    Spf_SemAusdruck* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER, operand);
    return erg;
}

Spf_SemAusdruck*
spf_sem_ausdruck_binär(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand,
    g32 op,
    Spf_SemAusdruck* links,
    Spf_SemAusdruck* rechts)
{
    Spf_SemAusdruck* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_BINÄR, operand);
    erg->ausdruck->binär.op = op;
    erg->ausdruck->binär.links = links;
    erg->ausdruck->binär.rechts = rechts;
    return erg;
}

Spf_SemAusdruck*
spf_sem_ausdruck_unär(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand,
    g32 op,
    Spf_SemAusdruck* ausdruck)
{
    Spf_SemAusdruck* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_UNÄR, operand);
    erg->ausdruck->unär.op = op;
    erg->ausdruck->unär.ausdruck = ausdruck;
    return erg;
}

Spf_SemAusdruck*
spf_sem_ausdruck_index(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand,
    Spf_SemAusdruck* basis,
    Spf_SemAusdruck* index)
{
    Spf_SemAusdruck* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_INDEX, operand);
    erg->ausdruck->index.basis = basis;
    erg->ausdruck->index.index = index;
    return erg;
}

Spf_SemAusdruck*
spf_sem_ausdruck_eigenschaft(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand,
    Spf_SemAusdruck* basis,
    SPF_sem_symbol_t* eigenschaft)
{
    Spf_SemAusdruck* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_INDEX, operand);
    erg->ausdruck->eigenschaft.basis = basis;
    erg->ausdruck->eigenschaft.eigenschaft = eigenschaft;
    return erg;
}

Spf_SemAusdruck*
spf_sem_ausdruck_aufruf(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand,
    Spf_SemAusdruck* basis,
    BIS_Feld(SPF_sem_knoten_t*) argumente)
{
    Spf_SemAusdruck* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_AUFRUF, operand);
    erg->ausdruck->aufruf.basis = basis;
    erg->ausdruck->aufruf.argumente = argumente;
    return erg;
}

Spf_SemAusdruck*
spf_sem_ausdruck_ausführen(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand,
    Spf_SemAusdruck* ausdruck)
{
    Spf_SemAusdruck* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_AUSFÜHREN, operand);
    erg->ausdruck->ausführen.ausdruck = ausdruck;
    return erg;
}

Spf_SemAusdruck*
spf_sem_ausdruck_reihe(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand,
    Spf_SemAusdruck* min,
    Spf_SemAusdruck* max)
{
    Spf_SemAusdruck* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_REIHE, operand);
    erg->ausdruck->reihe.min = min;
    erg->ausdruck->reihe.max = max;
    return erg;
}

Spf_SemAusdruck*
spf_sem_ausdruck_kompositum(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand,
    BIS_Feld(SPF_sem_eigenschaft_t*) eigenschaften)
{
    Spf_SemAusdruck* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_KOMPOSITUM, operand);
    erg->ausdruck->kompositum.eigenschaften = eigenschaften;
    return erg;
}

SPF_sem_eigenschaft_t*
spf_sem_eigenschaft(BIS_speicher_t* speicher, SPF_sem_operand_t* operand)
{
    SPF_sem_eigenschaft_t* erg = speicher->Anfordern(speicher, sizeof(SPF_sem_eigenschaft_t));
    erg->operand = operand;
    return erg;
}
// }}}
// deklarationen {{{
Spf_SemDeklaration*
spf_sem_deklaration(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    g32 art,
    BIS_Feld(SPF_sem_symbol_t*) symbole,
    struct SPF_sem_datentyp_t* datentyp,
    Spf_SemAusdruck* initialisierung)
{
    Spf_SemDeklaration* erg = spf_sem_knoten(speicher, syn_knoten, art);
    erg->deklaration = speicher->Anfordern(speicher, sizeof(SPF_sem_deklaration_t));
    erg->deklaration->deklaration = NULL;
    erg->deklaration->datentyp = datentyp;
    erg->deklaration->symbole = symbole;
    erg->deklaration->initialisierung = initialisierung;
    return erg;
}

Spf_SemDeklaration*
spf_sem_deklaration_ungültig(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten)
{
    Spf_SemDeklaration* erg = spf_sem_deklaration(speicher, syn_knoten, SPF_SYN_KNOTEN_DEKLARATION_UNGÜLTIG, (BIS_feld_t){0}, NULL, NULL);
    return erg;
}

Spf_SemDeklaration*
spf_sem_deklaration_routine(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten,
    BIS_Feld(SPF_sem_symbol_t*) symbole,
    struct SPF_sem_datentyp_t* datentyp,
    Spf_SemAnweisung* rumpf)
{
    Spf_SemDeklaration* erg = spf_sem_deklaration(speicher, syn_knoten, SPF_SYN_KNOTEN_DEKLARATION_ROUTINE, symbole, datentyp, NULL);
    erg->deklaration->routine.rumpf = rumpf;
    return erg;
}

Spf_SemDeklaration*
spf_sem_deklaration_option(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten,
    BIS_Feld(SPF_sem_symbol_t*) symbole,
    struct SPF_sem_datentyp_t* datentyp)
{
    Spf_SemDeklaration* erg = spf_sem_deklaration(speicher, syn_knoten, SPF_SYN_KNOTEN_DEKLARATION_OPTION, symbole, datentyp, NULL);
    return erg;
}

Spf_SemDeklaration*
spf_sem_deklaration_schablone(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_Feld(SPF_sem_symbol_t*) symbole, struct SPF_sem_datentyp_t* datentyp)
{
    Spf_SemDeklaration* erg = spf_sem_deklaration(speicher, syn_knoten, SPF_SYN_KNOTEN_DEKLARATION_SCHABLONE, symbole, datentyp, NULL);
    return erg;
}
// }}}
// anweisungen {{{
Spf_SemAnweisung*
spf_sem_anweisung(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, g32 art)
{
    Spf_SemAnweisung* erg = spf_sem_knoten(speicher, syn_knoten, art);;
    erg->anweisung = speicher->Anfordern(speicher, sizeof(SPF_sem_anweisung_t));
    return erg;
}

Spf_SemAnweisung*
spf_sem_anweisung_deklaration(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, Spf_SemDeklaration* deklaration)
{
    Spf_SemAnweisung* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_DEKLARATION);
    erg->anweisung->deklaration.deklaration = deklaration;
    return erg;
}

Spf_SemAnweisung*
spf_sem_anweisung_ausdruck(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, Spf_SemAusdruck* ausdruck)
{
    Spf_SemAnweisung* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_AUSDRUCK);
    erg->anweisung->ausdruck.ausdruck = ausdruck;
    return erg;
}

Spf_SemAnweisung*
spf_sem_anweisung_block(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_Feld(SPF_sem_anweisung_t*) anweisungen)
{
    Spf_SemAnweisung* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_BLOCK);
    erg->anweisung->block.anweisungen = anweisungen;
    return erg;
}

Spf_SemAnweisung*
spf_sem_anweisung_für(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    SPF_sem_symbol_t* index,
    Spf_SemAusdruck* bedingung,
    Spf_SemAnweisung* rumpf,
    BIS_text_t weiter_markierung,
    BIS_text_t raus_markierung)
{
    Spf_SemAnweisung* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_FÜR);
    erg->anweisung->für.index = index;
    erg->anweisung->für.bedingung = bedingung;
    erg->anweisung->für.rumpf = rumpf;
    return erg;
}

Spf_SemAnweisung*
spf_sem_anweisung_res(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    Spf_SemAusdruck* ausdruck)
{
    Spf_SemAnweisung* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_RES);
    erg->anweisung->res.ausdruck = ausdruck;
    return erg;
}

Spf_SemAnweisung*
spf_sem_anweisung_wenn(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    Spf_SemAusdruck* bedingung,
    Spf_SemAnweisung* rumpf,
    Spf_SemAnweisung* alternative)
{
    Spf_SemAnweisung* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_WENN);
    erg->anweisung->wenn.bedingung = bedingung;
    erg->anweisung->wenn.rumpf = rumpf;
    erg->anweisung->wenn.alternative = alternative;
    return erg;
}

Spf_SemAnweisung*
spf_sem_anweisung_sprung(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_text_t markierung)
{
    Spf_SemAnweisung* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_SPRUNG);
    erg->anweisung->sprung.markierung = markierung;
    return erg;
}

Spf_SemAnweisung*
spf_sem_anweisung_markierung(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_text_t markierung)
{
    Spf_SemAnweisung* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_MARKIERUNG);
    erg->anweisung->markierung.markierung = markierung;
    return erg;
}

Spf_SemAnweisung*
spf_sem_anweisung_solange(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten,
    Spf_SemAusdruck* bedingung,
    Spf_SemAnweisung* rumpf,
    BIS_text_t weiter_markierung,
    BIS_text_t raus_markierung)
{
    Spf_SemAnweisung* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_SOLANGE);
    erg->anweisung->solange.bedingung = bedingung;
    erg->anweisung->solange.rumpf = rumpf;
    erg->anweisung->solange.weiter_markierung = weiter_markierung;
    erg->anweisung->solange.raus_markierung = raus_markierung;
    return erg;
}

Spf_SemAnweisung*
spf_sem_anweisung_weiche(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    Spf_SemAusdruck* ausdruck,
    BIS_Feld(SPF_bestimmtes_muster_t*) muster)
{
    Spf_SemAnweisung* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_WEICHE);
    erg->anweisung->weiche.ausdruck = ausdruck;
    erg->anweisung->weiche.muster = muster;
    return erg;
}

Spf_SemAnweisung*
spf_sem_anweisung_zuweisung(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    SPF_glied_t* op,
    Spf_SemAusdruck* links,
    Spf_SemAusdruck* rechts)
{
    Spf_SemAnweisung* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_ZUWEISUNG);
    erg->anweisung->zuweisung.op = op;
    erg->anweisung->zuweisung.links = links;
    erg->anweisung->zuweisung.rechts = rechts;
    return erg;
}

Spf_SemAnweisung*
spf_sem_anweisung_final(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    Spf_SemAnweisung* anweisung)
{
    Spf_SemAnweisung* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_FINAL);
    erg->anweisung->final.anweisung = anweisung;
    return erg;
}
// }}}
// asb {{{
SPF_sem_asb_t*
spf_sem_asb(BIS_speicher_t* speicher, SPF_sem_zone_t* system, SPF_sem_zone_t* global)
{
    SPF_sem_asb_t* erg = speicher->Anfordern(speicher, sizeof(SPF_sem_asb_t));

    erg->system = system;
    erg->global = global;
    erg->anweisungen = bis_feld_zgr(speicher, sizeof(SPF_sem_knoten_t));

    return erg;
}
// }}}
