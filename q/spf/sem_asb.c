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
    struct SPF_sem_ausdruck_t* ausdruck,
    struct SPF_sem_anweisung_t* rumpf)
{
    SPF_sem_muster_t* erg = speicher->Anfordern(speicher, sizeof(SPF_sem_muster_t));
    erg->ausdruck = ausdruck;
    erg->rumpf = rumpf;
    return erg;
}

// ausdrücke {{{
SPF_sem_ausdruck_t*
spf_sem_ausdruck(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    g32 art,
    SPF_sem_operand_t* operand)
{
    SPF_sem_ausdruck_t* erg = speicher->Anfordern(speicher, sizeof(SPF_sem_ausdruck_t));
    erg->basis = spf_sem_knoten(speicher, syn_knoten, art);
    erg->operand = operand;
    return erg;
}

SPF_sem_ausdruck_t*
spf_sem_ausdruck_bezeichner(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand)
{
    SPF_sem_ausdruck_t* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER, operand);
    return erg;
}

SPF_sem_ausdruck_t*
spf_sem_ausdruck_binär(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand,
    g32 op,
    SPF_sem_ausdruck_t* links,
    SPF_sem_ausdruck_t* rechts)
{
    SPF_sem_ausdruck_t* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_BINÄR, operand);

    erg->binär.op = op;
    erg->binär.links = links;
    erg->binär.rechts = rechts;

    return erg;
}

SPF_sem_ausdruck_t*
spf_sem_ausdruck_unär(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand,
    g32 op,
    SPF_sem_ausdruck_t* ausdruck)
{
    SPF_sem_ausdruck_t* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_UNÄR, operand);

    erg->unär.op = op;
    erg->unär.ausdruck = ausdruck;

    return erg;
}

SPF_sem_ausdruck_t*
spf_sem_ausdruck_index(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand,
    SPF_sem_ausdruck_t* basis,
    SPF_sem_ausdruck_t* index)
{
    SPF_sem_ausdruck_t* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_INDEX, operand);

    erg->index.basis = basis;
    erg->index.index = index;

    return erg;
}

SPF_sem_ausdruck_t*
spf_sem_ausdruck_eigenschaft(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand,
    SPF_sem_ausdruck_t* basis,
    SPF_sem_symbol_t* eigenschaft)
{
    SPF_sem_ausdruck_t* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_INDEX, operand);

    erg->eigenschaft.basis = basis;
    erg->eigenschaft.eigenschaft = eigenschaft;

    return erg;
}

SPF_sem_ausdruck_t*
spf_sem_ausdruck_aufruf(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand,
    SPF_sem_ausdruck_t* basis,
    BIS_Feld(SPF_sem_knoten_t*) argumente)
{
    SPF_sem_ausdruck_t* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_AUFRUF, operand);

    erg->aufruf.basis = basis;
    erg->aufruf.argumente = argumente;

    return erg;
}

SPF_sem_ausdruck_t*
spf_sem_ausdruck_ausführen(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand,
    SPF_sem_ausdruck_t* ausdruck)
{
    SPF_sem_ausdruck_t* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_AUSFÜHREN, operand);

    erg->ausführen.ausdruck = ausdruck;

    return erg;
}

SPF_sem_ausdruck_t*
spf_sem_ausdruck_reihe(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand,
    SPF_sem_ausdruck_t* min, SPF_sem_ausdruck_t* max)
{
    SPF_sem_ausdruck_t* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_REIHE, operand);

    erg->reihe.min = min;
    erg->reihe.max = max;

    return erg;
}

SPF_sem_ausdruck_t*
spf_sem_ausdruck_kompositum(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand,
    BIS_Feld(SPF_sem_eigenschaft_t*) eigenschaften)
{
    SPF_sem_ausdruck_t* erg = spf_sem_ausdruck(speicher, syn_knoten, SPF_SYN_KNOTEN_AUSDRUCK_KOMPOSITUM, operand);

    erg->kompositum.eigenschaften = eigenschaften;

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
SPF_sem_deklaration_t*
spf_sem_deklaration(BIS_speicher_t* speicher,
    SPF_syn_knoten_t* syn_knoten,
    g32 art,
    BIS_Feld(SPF_sem_symbol_t*) symbole,
    struct SPF_sem_datentyp_t* datentyp,
    SPF_sem_ausdruck_t* initialisierung)
{
    SPF_sem_deklaration_t* erg = speicher->Anfordern(speicher, sizeof(SPF_sem_deklaration_t));
    erg->basis = spf_sem_knoten(speicher, syn_knoten, art);
    erg->deklaration = NULL;
    erg->datentyp = datentyp;
    erg->symbole = symbole;
    erg->initialisierung = initialisierung;

    return erg;
}

SPF_sem_deklaration_t*
spf_sem_deklaration_routine(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_Feld(SPF_sem_symbol_t*) symbole, struct SPF_sem_datentyp_t* datentyp, SPF_sem_anweisung_t* rumpf)
{
    SPF_sem_deklaration_t* erg = spf_sem_deklaration(speicher, syn_knoten, SPF_SYN_KNOTEN_DEKLARATION_ROUTINE, symbole, datentyp, NULL);

    erg->routine.rumpf = rumpf;

    return erg;
}

SPF_sem_deklaration_t*
spf_sem_deklaration_option(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_Feld(SPF_sem_symbol_t*) symbole, struct SPF_sem_datentyp_t* datentyp)
{
    SPF_sem_deklaration_t* erg = spf_sem_deklaration(speicher, syn_knoten, SPF_SYN_KNOTEN_DEKLARATION_OPTION, symbole, datentyp, NULL);

    return erg;
}

SPF_sem_deklaration_t*
spf_sem_deklaration_schablone(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_Feld(SPF_sem_symbol_t*) symbole, struct SPF_sem_datentyp_t* datentyp)
{
    SPF_sem_deklaration_t* erg = spf_sem_deklaration(speicher, syn_knoten, SPF_SYN_KNOTEN_DEKLARATION_SCHABLONE, symbole, datentyp, NULL);

    return erg;
}
// }}}
// anweisungen {{{
SPF_sem_anweisung_t*
spf_sem_anweisung(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, g32 art)
{
    SPF_sem_anweisung_t* erg = speicher->Anfordern(speicher, sizeof(SPF_sem_anweisung_t));
    erg->basis = spf_sem_knoten(speicher, syn_knoten, art);;

    return erg;
}

SPF_sem_anweisung_t*
spf_sem_anweisung_deklaration(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_deklaration_t* deklaration)
{
    SPF_sem_anweisung_t* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_DEKLARATION);

    erg->deklaration.deklaration = deklaration;

    return erg;
}

SPF_sem_anweisung_t*
spf_sem_anweisung_ausdruck(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_ausdruck_t* ausdruck)
{
    SPF_sem_anweisung_t* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_AUSDRUCK);

    erg->ausdruck.ausdruck = ausdruck;

    return erg;
}

SPF_sem_anweisung_t*
spf_sem_anweisung_block(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_Feld(SPF_sem_anweisung_t*) anweisungen)
{
    SPF_sem_anweisung_t* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_BLOCK);

    erg->block.anweisungen = anweisungen;

    return erg;
}

SPF_sem_anweisung_t*
spf_sem_anweisung_für(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_symbol_t* index, SPF_sem_ausdruck_t* bedingung, SPF_sem_anweisung_t* rumpf, BIS_text_t weiter_markierung, BIS_text_t raus_markierung)
{
    SPF_sem_anweisung_t* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_FÜR);

    erg->für.index = index;
    erg->für.bedingung = bedingung;
    erg->für.rumpf = rumpf;

    return erg;
}

SPF_sem_anweisung_t*
spf_sem_anweisung_res(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_ausdruck_t* ausdruck)
{
    SPF_sem_anweisung_t* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_RES);

    erg->res.ausdruck = ausdruck;

    return erg;
}

SPF_sem_anweisung_t*
spf_sem_anweisung_wenn(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_ausdruck_t* bedingung, SPF_sem_anweisung_t* rumpf, SPF_sem_anweisung_t* alternative)
{
    SPF_sem_anweisung_t* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_WENN);

    erg->wenn.bedingung = bedingung;
    erg->wenn.rumpf = rumpf;
    erg->wenn.alternative = alternative;

    return erg;
}

SPF_sem_anweisung_t*
spf_sem_anweisung_sprung(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_text_t markierung)
{
    SPF_sem_anweisung_t* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_SPRUNG);

    erg->sprung.markierung = markierung;

    return erg;
}

SPF_sem_anweisung_t*
spf_sem_anweisung_markierung(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_text_t markierung)
{
    SPF_sem_anweisung_t* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_MARKIERUNG);

    erg->markierung.markierung = markierung;

    return erg;
}

SPF_sem_anweisung_t*
spf_sem_anweisung_solange(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_ausdruck_t* bedingung, SPF_sem_anweisung_t* rumpf, BIS_text_t weiter_markierung, BIS_text_t raus_markierung)
{
    SPF_sem_anweisung_t* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_SOLANGE);

    erg->solange.bedingung = bedingung;
    erg->solange.rumpf = rumpf;
    erg->solange.weiter_markierung = weiter_markierung;
    erg->solange.raus_markierung = raus_markierung;

    return erg;
}

SPF_sem_anweisung_t*
spf_sem_anweisung_weiche(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_ausdruck_t* ausdruck, BIS_Feld(SPF_bestimmtes_muster_t*) muster)
{
    SPF_sem_anweisung_t* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_WEICHE);

    erg->weiche.ausdruck = ausdruck;
    erg->weiche.muster = muster;

    return erg;
}

SPF_sem_anweisung_t*
spf_sem_anweisung_zuweisung(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_glied_t* op, SPF_sem_ausdruck_t* links, SPF_sem_ausdruck_t* rechts)
{
    SPF_sem_anweisung_t* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_ZUWEISUNG);

    erg->zuweisung.op = op;
    erg->zuweisung.links = links;
    erg->zuweisung.rechts = rechts;

    return erg;
}

SPF_sem_anweisung_t*
spf_sem_anweisung_final(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_anweisung_t* anweisung)
{
    SPF_sem_anweisung_t* erg = spf_sem_anweisung(speicher, syn_knoten, SPF_SYN_KNOTEN_ANWEISUNG_FINAL);

    erg->final.anweisung = anweisung;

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

    return erg;
}
// }}}
