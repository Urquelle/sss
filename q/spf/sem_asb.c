#include "spf/sem_asb.h"

#include "spf/asb.h"
#include "spf/datentyp.h"

g64 global_sem_asb_knoten_id = 0;

SEM_knoten_t*
sem_knoten(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, g32 art)
{
    SEM_knoten_t* erg = speicher->Anfordern(speicher, sizeof(SEM_knoten_t));
    erg->syn_knoten   = syn_knoten;
    erg->id           = ++global_sem_asb_knoten_id;
    erg->art          = art;
    return erg;
}

SEM_muster_t*
sem_muster(BIS_speicher_t* speicher,
    SYN_muster_t*          syn_knoten,
    Sem_Ausdruck*          ausdruck,
    Sem_Anweisung*         rumpf)
{
    SEM_muster_t* erg = speicher->Anfordern(speicher, sizeof(SEM_muster_t));
    erg->ausdruck     = ausdruck;
    erg->rumpf        = rumpf;
    return erg;
}

// ausdrücke {{{
w32 sem_ausdruck_gültig(Sem_Ausdruck* ausdruck)
{
    w32 erg = (ausdruck != NULL) && (ausdruck->art != AST_KNOTEN_AUSDRUCK_UNGÜLTIG);
    return erg;
}

Sem_Ausdruck*
sem_ausdruck(BIS_speicher_t* speicher,
    SYN_knoten_t*            syn_knoten,
    g32                      art,
    SPF_sem_operand_t*       operand)
{
    SEM_knoten_t* erg      = sem_knoten(speicher, syn_knoten, art);
    erg->ausdruck          = speicher->Anfordern(speicher, sizeof(SEM_ausdruck_t));
    erg->ausdruck->operand = operand;
    return erg;
}

Sem_Ausdruck*
sem_ausdruck_ungültig(BIS_speicher_t* speicher,
    SYN_knoten_t*                     syn_knoten)
{
    Sem_Ausdruck* erg = sem_ausdruck(speicher, syn_knoten, AST_KNOTEN_AUSDRUCK_UNGÜLTIG, NULL);
    return erg;
}

Sem_Ausdruck*
sem_ausdruck_bezeichner(BIS_speicher_t* speicher,
    SYN_knoten_t*                       syn_knoten,
    SPF_sem_operand_t*                  operand)
{
    Sem_Ausdruck* erg = sem_ausdruck(speicher, syn_knoten, AST_KNOTEN_AUSDRUCK_BEZEICHNER, operand);
    return erg;
}

Sem_Ausdruck*
sem_ausdruck_binär(BIS_speicher_t* speicher,
    SYN_knoten_t*                  syn_knoten,
    SPF_sem_operand_t*             operand,
    g32                            op,
    Sem_Ausdruck*                  links,
    Sem_Ausdruck*                  rechts)
{
    Sem_Ausdruck* erg           = sem_ausdruck(speicher, syn_knoten, AST_KNOTEN_AUSDRUCK_BINÄR, operand);
    erg->ausdruck->binär.op     = op;
    erg->ausdruck->binär.links  = links;
    erg->ausdruck->binär.rechts = rechts;
    return erg;
}

Sem_Ausdruck*
sem_ausdruck_unär(BIS_speicher_t* speicher,
    SYN_knoten_t*                 syn_knoten,
    SPF_sem_operand_t*            operand,
    g32                           op,
    Sem_Ausdruck*                 ausdruck)
{
    Sem_Ausdruck* erg            = sem_ausdruck(speicher, syn_knoten, AST_KNOTEN_AUSDRUCK_UNÄR, operand);
    erg->ausdruck->unär.op       = op;
    erg->ausdruck->unär.ausdruck = ausdruck;
    return erg;
}

Sem_Ausdruck*
sem_ausdruck_index(BIS_speicher_t* speicher,
    SYN_knoten_t*                  syn_knoten,
    SPF_sem_operand_t*             operand,
    Sem_Ausdruck*                  basis,
    Sem_Ausdruck*                  index)
{
    Sem_Ausdruck* erg          = sem_ausdruck(speicher, syn_knoten, AST_KNOTEN_AUSDRUCK_INDEX, operand);
    erg->ausdruck->index.basis = basis;
    erg->ausdruck->index.index = index;
    return erg;
}

Sem_Ausdruck*
sem_ausdruck_eigenschaft(BIS_speicher_t* speicher,
    SYN_knoten_t*                        syn_knoten,
    SPF_sem_operand_t*                   operand,
    Sem_Ausdruck*                        basis,
    SEM_symbol_t*                        eigenschaft)
{
    Sem_Ausdruck* erg                      = sem_ausdruck(speicher, syn_knoten, AST_KNOTEN_AUSDRUCK_INDEX, operand);
    erg->ausdruck->eigenschaft.basis       = basis;
    erg->ausdruck->eigenschaft.eigenschaft = eigenschaft;
    return erg;
}

Sem_Ausdruck*
sem_ausdruck_aufruf(BIS_speicher_t* speicher,
    SYN_knoten_t*                   syn_knoten,
    SPF_sem_operand_t*              operand,
    Sem_Ausdruck*                   basis,
    BIS_Feld(SEM_knoten_t*) argumente)
{
    Sem_Ausdruck* erg               = sem_ausdruck(speicher, syn_knoten, AST_KNOTEN_AUSDRUCK_AUFRUF, operand);
    erg->ausdruck->aufruf.basis     = basis;
    erg->ausdruck->aufruf.argumente = argumente;
    return erg;
}

Sem_Ausdruck*
spf_sem_ausdruck_ausführen(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand,
    Sem_Ausdruck*      ausdruck)
{
    Sem_Ausdruck* erg                 = sem_ausdruck(speicher, syn_knoten, AST_KNOTEN_AUSDRUCK_AUSFÜHREN, operand);
    erg->ausdruck->ausführen.ausdruck = ausdruck;
    return erg;
}

Sem_Ausdruck*
sem_ausdruck_reihe(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten,
    SPF_sem_operand_t* operand,
    Sem_Ausdruck*      min,
    Sem_Ausdruck*      max)
{
    Sem_Ausdruck* erg        = sem_ausdruck(speicher, syn_knoten, AST_KNOTEN_AUSDRUCK_REIHE, operand);
    erg->ausdruck->reihe.min = min;
    erg->ausdruck->reihe.max = max;
    return erg;
}

Sem_Ausdruck*
sem_ausdruck_kompositum(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, SPF_sem_operand_t* operand,
    BIS_Feld(SEM_eigenschaft_t*) eigenschaften)
{
    Sem_Ausdruck* erg                       = sem_ausdruck(speicher, syn_knoten, AST_KNOTEN_AUSDRUCK_KOMPOSITUM, operand);
    erg->ausdruck->kompositum.eigenschaften = eigenschaften;
    return erg;
}

SEM_eigenschaft_t*
sem_eigenschaft(BIS_speicher_t* speicher, SPF_sem_operand_t* operand)
{
    SEM_eigenschaft_t* erg = speicher->Anfordern(speicher, sizeof(SEM_eigenschaft_t));
    erg->operand           = operand;
    return erg;
}

// }}}
// deklarationen {{{
Sem_Deklaration*
sem_deklaration(BIS_speicher_t* speicher,
    SYN_knoten_t*               syn_knoten,
    g32                         art,
    SEM_symbol_t*               symbol,
    struct SEM_datentyp_t*      datentyp,
    Sem_Ausdruck*               initialisierung)
{
    Sem_Deklaration* erg              = sem_knoten(speicher, syn_knoten, art);
    erg->deklaration                  = speicher->Anfordern(speicher, sizeof(SEM_deklaration_t));
    erg->deklaration->deklaration     = NULL;
    erg->deklaration->datentyp        = datentyp;
    erg->deklaration->symbol          = symbol;
    erg->deklaration->initialisierung = initialisierung;
    return erg;
}

Sem_Deklaration*
sem_deklaration_ungültig(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten)
{
    Sem_Deklaration* erg = sem_deklaration(speicher, syn_knoten, AST_KNOTEN_DEKLARATION_UNGÜLTIG, 0, NULL, NULL);
    return erg;
}

Sem_Deklaration*
sem_deklaration_routine(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, SEM_symbol_t* symbol, SEM_datentyp_t* datentyp, BIS_Feld(Sem_Anweisung*) rumpf, BIS_Feld(SEM_deklaration_t*) parameter, SEM_datentyp_t* rückgabe)
{
    Sem_Deklaration* erg                = sem_deklaration(speicher, syn_knoten, AST_KNOTEN_DEKLARATION_ROUTINE, symbol, datentyp, NULL);
    erg->deklaration->routine.rumpf     = rumpf;
    erg->deklaration->routine.parameter = parameter;
    erg->deklaration->routine.rückgabe  = rückgabe;
    return erg;
}

Sem_Deklaration*
sem_deklaration_option(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten,
    SEM_symbol_t*          symbol,
    struct SEM_datentyp_t* datentyp)
{
    Sem_Deklaration* erg = sem_deklaration(speicher, syn_knoten, AST_KNOTEN_DEKLARATION_OPTION, symbol, datentyp, NULL);
    return erg;
}

Sem_Deklaration*
sem_deklaration_schablone(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, SEM_symbol_t* symbol, struct SEM_datentyp_t* datentyp)
{
    Sem_Deklaration* erg = sem_deklaration(speicher, syn_knoten, AST_KNOTEN_DEKLARATION_SCHABLONE, symbol, datentyp, NULL);
    return erg;
}

// }}}
// anweisungen {{{
Sem_Anweisung*
sem_anweisung(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, g32 art)
{
    Sem_Anweisung* erg = sem_knoten(speicher, syn_knoten, art);
    ;
    erg->anweisung = speicher->Anfordern(speicher, sizeof(SEM_anweisung_t));
    return erg;
}

Sem_Anweisung*
sem_anweisung_deklaration(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, Sem_Deklaration* deklaration)
{
    Sem_Anweisung* erg                      = sem_anweisung(speicher, syn_knoten, AST_KNOTEN_ANWEISUNG_DEKLARATION);
    erg->anweisung->deklaration.deklaration = deklaration;
    return erg;
}

Sem_Anweisung*
sem_anweisung_ausdruck(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, Sem_Ausdruck* ausdruck)
{
    Sem_Anweisung* erg                = sem_anweisung(speicher, syn_knoten, AST_KNOTEN_ANWEISUNG_AUSDRUCK);
    erg->anweisung->ausdruck.ausdruck = ausdruck;
    return erg;
}

Sem_Anweisung*
sem_anweisung_block(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, BIS_Feld(SEM_anweisung_t*) anweisungen)
{
    Sem_Anweisung* erg                = sem_anweisung(speicher, syn_knoten, AST_KNOTEN_ANWEISUNG_BLOCK);
    erg->anweisung->block.anweisungen = anweisungen;
    return erg;
}

Sem_Anweisung*
sem_anweisung_für(BIS_speicher_t* speicher,
    SYN_knoten_t*                 syn_knoten,
    SEM_symbol_t*                 index,
    Sem_Ausdruck*                 bedingung,
    Sem_Anweisung*                rumpf,
    BIS_text_t                    weiter_markierung,
    BIS_text_t                    raus_markierung)
{
    Sem_Anweisung* erg            = sem_anweisung(speicher, syn_knoten, AST_KNOTEN_ANWEISUNG_FÜR);
    erg->anweisung->für.index     = index;
    erg->anweisung->für.bedingung = bedingung;
    erg->anweisung->für.rumpf     = rumpf;
    return erg;
}

Sem_Anweisung*
sem_anweisung_res(BIS_speicher_t* speicher,
    SYN_knoten_t*                 syn_knoten,
    Sem_Ausdruck*                 ausdruck)
{
    Sem_Anweisung* erg           = sem_anweisung(speicher, syn_knoten, AST_KNOTEN_ANWEISUNG_RES);
    erg->anweisung->res.ausdruck = ausdruck;
    return erg;
}

Sem_Anweisung*
sem_anweisung_wenn(BIS_speicher_t* speicher,
    SYN_knoten_t*                  syn_knoten,
    Sem_Ausdruck*                  bedingung,
    Sem_Anweisung*                 rumpf,
    Sem_Anweisung*                 alternative)
{
    Sem_Anweisung* erg               = sem_anweisung(speicher, syn_knoten, AST_KNOTEN_ANWEISUNG_WENN);
    erg->anweisung->wenn.bedingung   = bedingung;
    erg->anweisung->wenn.rumpf       = rumpf;
    erg->anweisung->wenn.alternative = alternative;
    return erg;
}

Sem_Anweisung*
sem_anweisung_sprung(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, BIS_text_t markierung)
{
    Sem_Anweisung* erg                = sem_anweisung(speicher, syn_knoten, AST_KNOTEN_ANWEISUNG_SPRUNG);
    erg->anweisung->sprung.markierung = markierung;
    return erg;
}

Sem_Anweisung*
spf_sem_anweisung_markierung(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, BIS_text_t markierung)
{
    Sem_Anweisung* erg                    = sem_anweisung(speicher, syn_knoten, AST_KNOTEN_ANWEISUNG_MARKIERUNG);
    erg->anweisung->markierung.markierung = markierung;
    return erg;
}

Sem_Anweisung*
sem_anweisung_solange(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten,
    Sem_Ausdruck*  bedingung,
    Sem_Anweisung* rumpf,
    BIS_text_t     weiter_markierung,
    BIS_text_t     raus_markierung)
{
    Sem_Anweisung* erg                        = sem_anweisung(speicher, syn_knoten, AST_KNOTEN_ANWEISUNG_SOLANGE);
    erg->anweisung->solange.bedingung         = bedingung;
    erg->anweisung->solange.rumpf             = rumpf;
    erg->anweisung->solange.weiter_markierung = weiter_markierung;
    erg->anweisung->solange.raus_markierung   = raus_markierung;
    return erg;
}

Sem_Anweisung*
sem_anweisung_weiche(BIS_speicher_t* speicher,
    SYN_knoten_t*                    syn_knoten,
    Sem_Ausdruck*                    ausdruck,
    BIS_Feld(SPF_bestimmtes_muster_t*) muster)
{
    Sem_Anweisung* erg              = sem_anweisung(speicher, syn_knoten, AST_KNOTEN_ANWEISUNG_WEICHE);
    erg->anweisung->weiche.ausdruck = ausdruck;
    erg->anweisung->weiche.muster   = muster;
    return erg;
}

Sem_Anweisung*
sem_anweisung_zuweisung(BIS_speicher_t* speicher,
    SYN_knoten_t*                       syn_knoten,
    SPF_glied_t*                        op,
    Sem_Ausdruck*                       links,
    Sem_Ausdruck*                       rechts)
{
    Sem_Anweisung* erg               = sem_anweisung(speicher, syn_knoten, AST_KNOTEN_ANWEISUNG_ZUWEISUNG);
    erg->anweisung->zuweisung.op     = op;
    erg->anweisung->zuweisung.links  = links;
    erg->anweisung->zuweisung.rechts = rechts;
    return erg;
}

Sem_Anweisung*
sem_anweisung_final(BIS_speicher_t* speicher,
    SYN_knoten_t*                   syn_knoten,
    Sem_Anweisung*                  anweisung)
{
    Sem_Anweisung* erg              = sem_anweisung(speicher, syn_knoten, AST_KNOTEN_ANWEISUNG_FINAL);
    erg->anweisung->final.anweisung = anweisung;
    return erg;
}

// }}}
// asb {{{
SEM_asb_t*
sem_asb(BIS_speicher_t* speicher, SEM_zone_t* system, SEM_zone_t* global)
{
    SEM_asb_t* erg   = speicher->Anfordern(speicher, sizeof(SEM_asb_t));

    erg->system      = system;
    erg->global      = global;
    erg->anweisungen = bis_feld_zgr(speicher, sizeof(SEM_knoten_t));

    return erg;
}

// }}}
