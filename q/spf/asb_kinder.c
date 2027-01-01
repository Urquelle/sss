#include "spf/asb_kinder.h"

#include "spf/backend.h"
#include "spf/quelle.h"

static void
syn_platz_einzel(
    BIS_speicher_t* sp, BIS_Feld(SYN_platz_t)* aus, SYN_knoten_t** feld,
    SYN_kontext_e kontext, w32 optional)
{
    if (feld == NULL || *feld == NULL)
    {
        return;
    }
    SYN_knoten_t* k = *feld;
    if (kontext == SYN_KONTEXT_SPEZIFIZIERUNG && !Spezifizierung_Gültig(k))
    {
        return;
    }
    if (kontext == SYN_KONTEXT_AUSDRUCK && !Ausdruck_Gültig(k))
    {
        return;
    }
    if ((kontext == SYN_KONTEXT_ANWEISUNG_BLOCK || kontext == SYN_KONTEXT_ANWEISUNG_DATEI) && !Anweisung_Gültig(k))
    {
        return;
    }
    SYN_platz_t s = {
        .kind = k,
        .ist_liste = false,
        .optional = optional,
        .liste = NULL,
        .listen_idx = -1,
        .einzelfeld = feld,
        .kontext = kontext,
    };
    bis_feld_zgr_hinzufügen(sp, aus, &s);
}

void
syn_platz_liste(
    BIS_speicher_t* sp, BIS_Feld(SYN_platz_t)* aus, BIS_feld_t* liste, SYN_kontext_e kontext)
{
    if (liste == NULL)
    {
        return;
    }
    g32 anzahl = bis_feld_anzahl(*liste);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(*liste, i);
        if (k == NULL)
        {
            continue;
        }
        SYN_platz_t s = {
            .kind = k,
            .ist_liste = true,
            .optional = false,
            .liste = liste,
            .listen_idx = i,
            .einzelfeld = NULL,
            .kontext = kontext,
        };
        bis_feld_zgr_hinzufügen(sp, aus, &s);
    }
}

// Ein Knoten einer Erweiterung mischt Ausdrücke, Anweisungen und Typen
static void
syn_eigener_kinder(BIS_speicher_t* sp, BIS_Feld(SYN_platz_t)* aus, SYN_eigener_t* eigener)
{
    g32 ab = bis_feld_anzahl(*aus);
    syn_platz_liste(sp, aus, &eigener->kinder, SYN_KONTEXT_AUSDRUCK);
    for (g32 i = ab; i < bis_feld_anzahl(*aus); ++i)
    {
        SYN_platz_t* p = bis_feld_zgr_element(*aus, i);
        if (p->kind->kategorie == AST_KNOTEN_KATEGORIE_ANWEISUNG)
        {
            p->kontext = SYN_KONTEXT_ANWEISUNG_BLOCK;
        }
        else if (p->kind->kategorie == AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG)
        {
            p->kontext = SYN_KONTEXT_SPEZIFIZIERUNG;
        }
    }
}

BIS_Feld(SYN_platz_t)
syn_kinder_sammeln(BIS_speicher_t* sp, SYN_knoten_t* k)
{
    BIS_Feld(SYN_platz_t) aus = bis_feld_zgr(sp, (g32)sizeof(SYN_platz_t));
    if (k == NULL)
    {
        return aus;
    }

    switch (k->kategorie)
    {
        case AST_KNOTEN_KATEGORIE_AUSDRUCK:
        {
            SYN_ausdruck_t* a = k->ausdruck;
            if (a == NULL) break;
            switch (k->art)
            {
                case AST_KNOTEN_AUSDRUCK_BINÄR:
                    syn_platz_einzel(sp, &aus, &a->binär.links, SYN_KONTEXT_AUSDRUCK, false);
                    syn_platz_einzel(sp, &aus, &a->binär.rechts, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_AUSDRUCK_UNÄR:
                    syn_platz_einzel(sp, &aus, &a->unär.ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_AUSDRUCK_KLAMMER:
                    syn_platz_einzel(sp, &aus, &a->klammer.ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_AUSDRUCK_INDEX:
                    syn_platz_einzel(sp, &aus, &a->index.basis, SYN_KONTEXT_AUSDRUCK, false);
                    syn_platz_einzel(sp, &aus, &a->index.index, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
                    syn_platz_einzel(sp, &aus, &a->eigenschaft.basis, SYN_KONTEXT_AUSDRUCK, false);
                    syn_platz_einzel(sp, &aus, &a->eigenschaft.eigenschaft, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_AUSDRUCK_AUFRUF:
                    syn_platz_einzel(sp, &aus, &a->aufruf.basis, SYN_KONTEXT_AUSDRUCK, false);
                    syn_platz_liste(sp, &aus, &a->aufruf.argumente, SYN_KONTEXT_AUSDRUCK);
                    break;
                case AST_KNOTEN_AUSDRUCK_AUSFÜHREN:
                    syn_platz_einzel(sp, &aus, &a->ausführen.ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_AUSDRUCK_CODE:
                    for (g32 i = 0; i < bis_feld_anzahl(a->code->lücken); ++i)
                    {
                        SYN_code_lücke_t* l = bis_feld_zgr_element(a->code->lücken, i);
                        syn_platz_einzel(sp, &aus, &l->ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    }
                    break;
                case AST_KNOTEN_AUSDRUCK_REIHE:
                    syn_platz_einzel(sp, &aus, &a->reihe.min, SYN_KONTEXT_AUSDRUCK, false);
                    syn_platz_einzel(sp, &aus, &a->reihe.max, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
                    syn_platz_einzel(sp, &aus, &a->kompositum.spezifizierung, SYN_KONTEXT_SPEZIFIZIERUNG, true);
                    for (g32 i = 0; i < bis_feld_anzahl(a->kompositum.eigenschaften); ++i)
                    {
                        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(a->kompositum.eigenschaften, i);
                        if (e != NULL)
                        {
                            syn_platz_einzel(sp, &aus, &e->ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                        }
                    }
                    break;
                case AST_KNOTEN_AUSDRUCK_ROUTINE:
                    if (a->routine.prägung_ziel != NULL)
                    {
                        syn_platz_einzel(sp, &aus, &a->routine.prägung_ziel, SYN_KONTEXT_AUSDRUCK, false);
                        for (g32 i = 0;
                             i < bis_feld_anzahl(a->routine.prägung_argumente->ausdruck->kompositum.eigenschaften); ++i)
                        {
                            SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(
                                a->routine.prägung_argumente->ausdruck->kompositum.eigenschaften, i);
                            syn_platz_einzel(sp, &aus, &e->ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                        }
                        break;
                    }
                    syn_platz_liste(sp, &aus, &a->routine.parameter, SYN_KONTEXT_PARAMETER);
                    if (bis_feld_anzahl(a->routine.rückgaben) > 0)
                    {
                        for (g32 i = 0; i < bis_feld_anzahl(a->routine.rückgaben); ++i)
                        {
                            SYN_rückgabe_eintrag_t* re = bis_feld_zgr_element(a->routine.rückgaben, i);
                            if (re != NULL)
                            {
                                syn_platz_einzel(sp, &aus, &re->spezifizierung, SYN_KONTEXT_SPEZIFIZIERUNG, false);
                                syn_platz_einzel(sp, &aus, &re->standard, SYN_KONTEXT_AUSDRUCK, true);
                            }
                        }
                    }
                    else
                    {
                        syn_platz_einzel(sp, &aus, &a->routine.rückgabe, SYN_KONTEXT_SPEZIFIZIERUNG, true);
                    }
                    for (g32 i = 0; a->routine.einfang != NULL &&
                         i < bis_feld_anzahl(a->routine.einfang->ausdruck->kompositum.eigenschaften); ++i)
                    {
                        SYN_ausdruck_kompositum_eigenschaft_t* e =
                            bis_feld_zgr_element(a->routine.einfang->ausdruck->kompositum.eigenschaften, i);
                        if (e != NULL)
                        {
                            syn_platz_einzel(sp, &aus, &e->ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                        }
                    }
                    syn_platz_einzel(sp, &aus, &a->routine.rumpf, SYN_KONTEXT_ANWEISUNG_BLOCK, false);
                    break;
                case AST_KNOTEN_AUSDRUCK_SCHABLONE:
                    syn_platz_liste(sp, &aus, &a->schablone.eigenschaften, SYN_KONTEXT_FELD);
                    break;
                case AST_KNOTEN_AUSDRUCK_VEREINIGUNG:
                    syn_platz_liste(sp, &aus, &a->vereinigung.eigenschaften, SYN_KONTEXT_FELD);
                    break;
                case AST_KNOTEN_AUSDRUCK_VARIANTE:
                    syn_platz_einzel(sp, &aus, &a->variante.tag_typ, SYN_KONTEXT_SPEZIFIZIERUNG, true);
                    for (g32 i = 0; i < bis_feld_anzahl(a->variante.einträge); ++i)
                    {
                        SYN_variante_eintrag_t* ve = bis_feld_zgr_element(a->variante.einträge, i);
                        if (ve == NULL) continue;
                        if (ve->art == SYN_VARIANTE_EINTRAG_BEDINGT)
                        {
                            syn_platz_einzel(sp, &aus, &ve->bedingt, SYN_KONTEXT_ANWEISUNG_BLOCK, false);
                        }
                        else
                        {
                            syn_platz_einzel(sp, &aus, &ve->einzel_typ, SYN_KONTEXT_SPEZIFIZIERUNG, false);
                            syn_platz_liste(sp, &aus, &ve->tupel_typen, SYN_KONTEXT_SPEZIFIZIERUNG);
                            syn_platz_liste(sp, &aus, &ve->felder, SYN_KONTEXT_FELD);
                            syn_platz_einzel(sp, &aus, &ve->diskriminante, SYN_KONTEXT_AUSDRUCK, true);
                        }
                    }
                    break;
                case AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT:
                    syn_platz_einzel(sp, &aus, &a->variante_konstrukt.basis, SYN_KONTEXT_AUSDRUCK, false);
                    syn_platz_einzel(sp, &aus, &a->variante_konstrukt.kompositum, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_AUSDRUCK_WEICHE:
                    syn_platz_einzel(sp, &aus, &a->weiche.ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    for (g32 i = 0; i < bis_feld_anzahl(a->weiche.muster); ++i)
                    {
                        SYN_muster_t* m = bis_feld_zgr_element(a->weiche.muster, i);
                        if (m != NULL)
                        {
                            syn_platz_einzel(sp, &aus, &m->wächter, SYN_KONTEXT_AUSDRUCK, true);
                            syn_platz_einzel(sp, &aus, &m->anweisung, SYN_KONTEXT_ANWEISUNG_BLOCK, false);
                        }
                    }
                    break;
                case AST_KNOTEN_AUSDRUCK_VARIADISCH:
                    syn_platz_liste(sp, &aus, &a->variadisch.elemente, SYN_KONTEXT_AUSDRUCK);
                    break;
                case AST_KNOTEN_AUSDRUCK_ODER_ERGO:
                    syn_platz_einzel(sp, &aus, &a->oder_ergo.ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_AUSDRUCK_ERWEITERUNG:
                    syn_eigener_kinder(sp, &aus, a->eigener);
                    break;
                case AST_KNOTEN_AUSDRUCK_VERTRAG:
                    syn_platz_liste(sp, &aus, &a->vertrag.super_verträge, SYN_KONTEXT_SPEZIFIZIERUNG);
                    syn_platz_liste(sp, &aus, &a->vertrag.methoden, SYN_KONTEXT_IMPL_MITGLIED);
                    syn_platz_liste(sp, &aus, &a->vertrag.assoziierte_konstanten, SYN_KONTEXT_DEKLARATION);
                    break;
                case AST_KNOTEN_AUSDRUCK_TYP_ALIAS:
                    syn_platz_einzel(sp, &aus, &a->typ_alias.ziel, SYN_KONTEXT_SPEZIFIZIERUNG, false);
                    break;
                case AST_KNOTEN_AUSDRUCK_GENERIK_INSTANZ:
                    syn_platz_einzel(sp, &aus, &a->generik_instanz.basis, SYN_KONTEXT_AUSDRUCK, false);
                    syn_platz_liste(sp, &aus, &a->generik_instanz.typ_argumente, SYN_KONTEXT_SPEZIFIZIERUNG);
                    break;
                case AST_KNOTEN_AUSDRUCK_TYP_ALS:
                    syn_platz_einzel(sp, &aus, &a->typ_als.typ_spez, SYN_KONTEXT_SPEZIFIZIERUNG, false);
                    syn_platz_einzel(sp, &aus, &a->typ_als.vertrag_spez, SYN_KONTEXT_SPEZIFIZIERUNG, false);
                    break;
                case AST_KNOTEN_AUSDRUCK_TYP:
                    syn_platz_einzel(sp, &aus, &a->typ.spezifizierung, SYN_KONTEXT_SPEZIFIZIERUNG, false);
                    break;
                case AST_KNOTEN_AUSDRUCK_IMPORT:
                    syn_platz_einzel(sp, &aus, &a->import.argumente, SYN_KONTEXT_AUSDRUCK, true);
                    break;
                default:
                    break;
            }
        } break;

        case AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG:
        {
            SYN_spezifizierung_t* s = k->spezifizierung;
            if (s == NULL) break;
            switch (k->art)
            {
                case AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER:
                    syn_platz_liste(sp, &aus, &s->bezeichner.typ_argumente, SYN_KONTEXT_SPEZIFIZIERUNG);
                    break;
                case AST_KNOTEN_SPEZIFIZIERUNG_FELD:
                    syn_platz_einzel(sp, &aus, &s->feld.basis, SYN_KONTEXT_SPEZIFIZIERUNG, false);
                    syn_platz_einzel(sp, &aus, &s->feld.index, SYN_KONTEXT_AUSDRUCK, true);
                    break;
                case AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER:
                    syn_platz_einzel(sp, &aus, &s->zeiger.basis, SYN_KONTEXT_SPEZIFIZIERUNG, false);
                    break;
                case AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE:
                    syn_platz_liste(sp, &aus, &s->routine.parameter, SYN_KONTEXT_SPEZIFIZIERUNG);
                    if (bis_feld_anzahl(s->routine.rückgaben) > 0)
                    {
                        for (g32 i = 0; i < bis_feld_anzahl(s->routine.rückgaben); ++i)
                        {
                            SYN_rückgabe_eintrag_t* re = bis_feld_zgr_element(s->routine.rückgaben, i);
                            if (re != NULL)
                            {
                                syn_platz_einzel(sp, &aus, &re->spezifizierung, SYN_KONTEXT_SPEZIFIZIERUNG, false);
                                syn_platz_einzel(sp, &aus, &re->standard, SYN_KONTEXT_AUSDRUCK, true);
                            }
                        }
                    }
                    else
                    {
                        syn_platz_einzel(sp, &aus, &s->routine.rückgabe, SYN_KONTEXT_SPEZIFIZIERUNG, true);
                    }
                    break;
                case AST_KNOTEN_SPEZIFIZIERUNG_DYN:
                    syn_platz_einzel(sp, &aus, &s->dyn.vertrag_spez, SYN_KONTEXT_SPEZIFIZIERUNG, false);
                    break;
                case AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT:
                    syn_platz_einzel(sp, &aus, &s->assoziiert.basis_spez, SYN_KONTEXT_SPEZIFIZIERUNG, false);
                    syn_platz_einzel(sp, &aus, &s->assoziiert.vertrag_spez, SYN_KONTEXT_SPEZIFIZIERUNG, true);
                    syn_platz_liste(sp, &aus, &s->assoziiert.typ_argumente, SYN_KONTEXT_SPEZIFIZIERUNG);
                    break;
                default:
                    break;
            }
        } break;

        case AST_KNOTEN_KATEGORIE_DEKLARATION:
        {
            SYN_deklaration_t* d = k->deklaration;
            if (d == NULL) break;
            if (k->art != AST_KNOTEN_DEKLARATION_IMPL)
            {
                syn_platz_liste(sp, &aus, &d->namen, SYN_KONTEXT_AUSDRUCK);
                syn_platz_einzel(sp, &aus, &d->spezifizierung, SYN_KONTEXT_SPEZIFIZIERUNG, true);
                syn_platz_einzel(sp, &aus, &d->initialisierung, SYN_KONTEXT_AUSDRUCK, true);
            }
            switch (k->art)
            {
                case AST_KNOTEN_DEKLARATION_ROUTINE:
                    syn_platz_einzel(sp, &aus, &d->routine.ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_DEKLARATION_SCHABLONE:
                    syn_platz_liste(sp, &aus, &d->schablone.eigenschaften, SYN_KONTEXT_FELD);
                    break;
                case AST_KNOTEN_DEKLARATION_VEREINIGUNG:
                    syn_platz_liste(sp, &aus, &d->vereinigung.eigenschaften, SYN_KONTEXT_FELD);
                    break;
                case AST_KNOTEN_DEKLARATION_IMPORT:
                    syn_platz_einzel(sp, &aus, &d->import.ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_DEKLARATION_VARIANTE:
                    syn_platz_einzel(sp, &aus, &d->variante.ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_DEKLARATION_VERTRAG:
                    syn_platz_einzel(sp, &aus, &d->vertrag.ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_DEKLARATION_TYP_ALIAS:
                    syn_platz_einzel(sp, &aus, &d->typ_alias.ziel, SYN_KONTEXT_SPEZIFIZIERUNG, false);
                    break;
                case AST_KNOTEN_DEKLARATION_IMPL:
                    syn_platz_einzel(sp, &aus, &d->impl.vertrag_spez, SYN_KONTEXT_SPEZIFIZIERUNG, true);
                    syn_platz_einzel(sp, &aus, &d->impl.ziel_spez, SYN_KONTEXT_SPEZIFIZIERUNG, false);
                    if (d->impl.hat_mitglieder)
                    {
                        syn_platz_liste(sp, &aus, &d->impl.mitglieder, SYN_KONTEXT_IMPL_MITGLIED);
                    }
                    else
                    {
                        syn_platz_liste(sp, &aus, &d->impl.methoden, SYN_KONTEXT_IMPL_MITGLIED);
                        syn_platz_liste(sp, &aus, &d->impl.assoziierte_typen, SYN_KONTEXT_IMPL_MITGLIED);
                        syn_platz_liste(sp, &aus, &d->impl.assoziierte_konstanten, SYN_KONTEXT_IMPL_MITGLIED);
                    }
                    break;
                default:
                    break;
            }
        } break;

        case AST_KNOTEN_KATEGORIE_ANWEISUNG:
        {
            SYN_anweisung_t* w = k->anweisung;
            if (w == NULL) break;
            switch (k->art)
            {
                case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
                    syn_platz_einzel(sp, &aus, &w->zuweisung.links, SYN_KONTEXT_AUSDRUCK, false);
                    syn_platz_einzel(sp, &aus, &w->zuweisung.rechts, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_ANWEISUNG_WENN:
                    syn_platz_einzel(sp, &aus, &w->wenn.bedingung, SYN_KONTEXT_AUSDRUCK, false);
                    syn_platz_einzel(sp, &aus, &w->wenn.rumpf, SYN_KONTEXT_ANWEISUNG_BLOCK, false);
                    syn_platz_einzel(sp, &aus, &w->wenn.alternative, SYN_KONTEXT_ANWEISUNG_BLOCK, true);
                    break;
                case AST_KNOTEN_ANWEISUNG_FÜR:
                    syn_platz_einzel(sp, &aus, &w->für.index, SYN_KONTEXT_AUSDRUCK, true);
                    syn_platz_einzel(sp, &aus, &w->für.bedingung, SYN_KONTEXT_AUSDRUCK, false);
                    syn_platz_einzel(sp, &aus, &w->für.rumpf, SYN_KONTEXT_ANWEISUNG_BLOCK, false);
                    break;
                case AST_KNOTEN_ANWEISUNG_SOLANGE:
                    syn_platz_einzel(sp, &aus, &w->solange.bedingung, SYN_KONTEXT_AUSDRUCK, false);
                    syn_platz_einzel(sp, &aus, &w->solange.rumpf, SYN_KONTEXT_ANWEISUNG_BLOCK, false);
                    break;
                case AST_KNOTEN_ANWEISUNG_IMPORT:
                    syn_platz_einzel(sp, &aus, &w->import.argumente, SYN_KONTEXT_AUSDRUCK, true);
                    break;
                case AST_KNOTEN_ANWEISUNG_BLOCK:
                    syn_platz_liste(sp, &aus, &w->block.anweisungen, SYN_KONTEXT_ANWEISUNG_BLOCK);
                    break;
                case AST_KNOTEN_ANWEISUNG_DEKLARATION:
                    syn_platz_einzel(sp, &aus, &w->deklaration.deklaration, SYN_KONTEXT_DEKLARATION, false);
                    break;
                case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
                    syn_platz_einzel(sp, &aus, &w->ausdruck.ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_ANWEISUNG_FINAL:
                    syn_platz_einzel(sp, &aus, &w->final.anweisung, SYN_KONTEXT_ANWEISUNG_BLOCK, false);
                    break;
                case AST_KNOTEN_ANWEISUNG_WEICHE:
                    syn_platz_einzel(sp, &aus, &w->weiche.ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    for (g32 i = 0; i < bis_feld_anzahl(w->weiche.muster); ++i)
                    {
                        SYN_muster_t* m = bis_feld_zgr_element(w->weiche.muster, i);
                        if (m != NULL)
                        {
                            syn_platz_einzel(sp, &aus, &m->wächter, SYN_KONTEXT_AUSDRUCK, true);
                            syn_platz_einzel(sp, &aus, &m->anweisung, SYN_KONTEXT_ANWEISUNG_BLOCK, false);
                        }
                    }
                    break;
                case AST_KNOTEN_ANWEISUNG_RES:
                    if (bis_feld_anzahl(w->res.einträge) > 0)
                    {
                        for (g32 i = 0; i < bis_feld_anzahl(w->res.einträge); ++i)
                        {
                            SYN_ergo_eintrag_t* e = bis_feld_zgr_element(w->res.einträge, i);
                            if (e != NULL)
                            {
                                syn_platz_einzel(sp, &aus, &e->ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                            }
                        }
                    }
                    else
                    {
                        syn_platz_einzel(sp, &aus, &w->res.ausdruck, SYN_KONTEXT_AUSDRUCK, true);
                    }
                    break;
                case AST_KNOTEN_ANWEISUNG_SPRUNG:
                    syn_platz_einzel(sp, &aus, &w->sprung.markierung, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_ANWEISUNG_AUSGABE:
                    syn_platz_einzel(sp, &aus, &w->ausgabe.ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_ANWEISUNG_WERT:
                    syn_platz_einzel(sp, &aus, &w->wert.ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG:
                    for (g32 i = 0; i < bis_feld_anzahl(w->mehrfach_bindung.ziele); ++i)
                    {
                        SYN_bindung_ziel_t* bz = bis_feld_zgr_element(w->mehrfach_bindung.ziele, i);
                        if (bz != NULL)
                        {
                            syn_platz_einzel(sp, &aus, &bz->ort, SYN_KONTEXT_AUSDRUCK, false);
                            syn_platz_einzel(sp, &aus, &bz->spezifizierung, SYN_KONTEXT_SPEZIFIZIERUNG, true);
                        }
                    }
                    syn_platz_einzel(sp, &aus, &w->mehrfach_bindung.ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_ANWEISUNG_ANNAHME:
                    syn_platz_einzel(sp, &aus, &w->annahme.bedingung, SYN_KONTEXT_AUSDRUCK, false);
                    break;
                case AST_KNOTEN_ANWEISUNG_MIT:
                    syn_platz_einzel(sp, &aus, &w->mit.ziel, SYN_KONTEXT_AUSDRUCK, false);
                    syn_platz_liste(sp, &aus, &w->mit.auswahl, SYN_KONTEXT_AUSDRUCK);
                    break;
                case AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG:
                    syn_platz_einzel(sp, &aus, &w->schiebe_umgebung.ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    syn_platz_einzel(sp, &aus, &w->schiebe_umgebung.rumpf, SYN_KONTEXT_ANWEISUNG_BLOCK, false);
                    break;
                case AST_KNOTEN_ANWEISUNG_ERWEITERUNG:
                    syn_eigener_kinder(sp, &aus, w->eigener);
                    break;
                case AST_KNOTEN_ANWEISUNG_MIT_RAHMEN:
                    syn_platz_einzel(sp, &aus, &w->mit_rahmen.name, SYN_KONTEXT_AUSDRUCK, true);
                    syn_platz_einzel(sp, &aus, &w->mit_rahmen.spezifizierung, SYN_KONTEXT_SPEZIFIZIERUNG, true);
                    syn_platz_einzel(sp, &aus, &w->mit_rahmen.ausdruck, SYN_KONTEXT_AUSDRUCK, false);
                    syn_platz_einzel(sp, &aus, &w->mit_rahmen.rumpf, SYN_KONTEXT_ANWEISUNG_BLOCK, false);
                    break;
                case AST_KNOTEN_ANWEISUNG_BEDINGT:
                    syn_platz_einzel(sp, &aus, &w->bedingt.bedingung, SYN_KONTEXT_AUSDRUCK, false);
                    if (!w->bedingt.varianten)
                    {
                        syn_platz_liste(sp, &aus, &w->bedingt.dann, SYN_KONTEXT_ANWEISUNG_BLOCK);
                        syn_platz_liste(sp, &aus, &w->bedingt.sonst, SYN_KONTEXT_ANWEISUNG_BLOCK);
                    }
                    break;
                default:
                    break;
            }
        } break;

        default:
            break;
    }
    return aus;
}

static BIS_text_t
syn_deklaration_name(const SYN_knoten_t* dekl)
{
    if (dekl == NULL || dekl->kategorie != AST_KNOTEN_KATEGORIE_DEKLARATION || dekl->deklaration == NULL)
    {
        return bis_text("");
    }
    if (dekl->art == AST_KNOTEN_DEKLARATION_IMPL)
    {
        SYN_knoten_t* ziel = dekl->deklaration->impl.ziel_spez;
        if (ziel != NULL && ziel->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER && ziel->spezifizierung != NULL)
        {
            return ziel->spezifizierung->bezeichner.name;
        }
        return bis_text("");
    }
    if (bis_feld_anzahl(dekl->deklaration->namen) > 0)
    {
        SYN_knoten_t* nk = bis_feld_zgr_element(dekl->deklaration->namen, 0);
        if (nk != NULL && nk->ausdruck != NULL)
        {
            return SynAusdr_Bez(nk).wert;
        }
    }
    return bis_text("");
}

BIS_text_t
syn_knoten_name(const SYN_knoten_t* k)
{
    if (k == NULL)
    {
        return bis_text("");
    }
    switch (k->kategorie)
    {
        case AST_KNOTEN_KATEGORIE_AUSDRUCK:
            if (k->ausdruck == NULL) return bis_text("");
            switch (k->art)
            {
                case AST_KNOTEN_AUSDRUCK_BEZEICHNER:    return k->ausdruck->bezeichner.wert;
                case AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ: return k->ausdruck->variante_kurz.name;
                case AST_KNOTEN_AUSDRUCK_IMPORT:        return k->ausdruck->import.dateiname;
                case AST_KNOTEN_AUSDRUCK_EINBETTEN:     return k->ausdruck->einbetten.dateiname;
                default:                                return bis_text("");
            }
        case AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG:
            if (k->spezifizierung == NULL) return bis_text("");
            switch (k->art)
            {
                case AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER: return k->spezifizierung->bezeichner.name;
                case AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT: return k->spezifizierung->assoziiert.name;
                default:                                   return bis_text("");
            }
        case AST_KNOTEN_KATEGORIE_DEKLARATION:
            return syn_deklaration_name(k);
        case AST_KNOTEN_KATEGORIE_ANWEISUNG:
            if (k->anweisung == NULL) return bis_text("");
            switch (k->art)
            {
                case AST_KNOTEN_ANWEISUNG_DEKLARATION:
                    return syn_deklaration_name(k->anweisung->deklaration.deklaration);
                case AST_KNOTEN_ANWEISUNG_MARKIERUNG:
                    return k->anweisung->markierung.markierung;
                case AST_KNOTEN_ANWEISUNG_IMPORT:
                    return k->anweisung->import.dateiname;
                case AST_KNOTEN_ANWEISUNG_LADE:
                    return k->anweisung->lade.dateiname;
                case AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG:
                    return k->anweisung->schiebe_umgebung.ist_einzelfeld
                        ? k->anweisung->schiebe_umgebung.feld_name : bis_text("");
                case AST_KNOTEN_ANWEISUNG_MIT_RAHMEN:
                    if (k->anweisung->mit_rahmen.name != NULL &&
                        k->anweisung->mit_rahmen.name->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER &&
                        k->anweisung->mit_rahmen.name->ausdruck != NULL)
                    {
                        return k->anweisung->mit_rahmen.name->ausdruck->bezeichner.wert;
                    }
                    return bis_text("");
                default:
                    return bis_text("");
            }
        default:
            return bis_text("");
    }
}

BIS_text_t
syn_knoten_zeichen(const SYN_knoten_t* k)
{
    const char* erg = "";
    if (k != NULL && k->art == AST_KNOTEN_ANWEISUNG_ZUWEISUNG)
    {
        switch (k->anweisung->zuweisung.op != NULL ? k->anweisung->zuweisung.op->art : SPF_GLIED_ZUWEISUNG)
        {
            case SPF_GLIED_ZUWEISUNG_PLUS:        erg = "+="; break;
            case SPF_GLIED_ZUWEISUNG_MINUS:       erg = "-="; break;
            case SPF_GLIED_ZUWEISUNG_STERN:       erg = "*="; break;
            case SPF_GLIED_ZUWEISUNG_DOPPELPUNKT: erg = ":="; break;
            case SPF_GLIED_ZUWEISUNG_PROZENT:     erg = "%="; break;
            default:                              erg = "="; break;
        }
    }
    else if (k != NULL && k->art == AST_KNOTEN_AUSDRUCK_UNÄR)
    {
        switch (k->ausdruck->unär.op)
        {
            case AST_AUSDRUCK_UNÄR_MINUS:        erg = "-"; break;
            case AST_AUSDRUCK_UNÄR_NEGIERUNG:    erg = "¬"; break;
            case AST_AUSDRUCK_UNÄR_INVERTIERUNG: erg = "~"; break;
            case AST_AUSDRUCK_UNÄR_ADRESSE:      erg = "&"; break;
            case AST_AUSDRUCK_UNÄR_DEREF:        erg = "*"; break;
            default: break;
        }
    }
    else if (k != NULL && k->art == AST_KNOTEN_AUSDRUCK_BINÄR)
    {
        switch (k->ausdruck->binär.op)
        {
            case AST_AUSDRUCK_BINÄR_ADDITION:           erg = "+"; break;
            case AST_AUSDRUCK_BINÄR_SUBTRAKTION:        erg = "-"; break;
            case AST_AUSDRUCK_BINÄR_MULTIPLIKATION:     erg = "*"; break;
            case AST_AUSDRUCK_BINÄR_DIVISION:           erg = ":"; break;
            case AST_AUSDRUCK_BINÄR_MODULO:             erg = "%"; break;
            case AST_AUSDRUCK_BINÄR_GLEICH:             erg = "=="; break;
            case AST_AUSDRUCK_BINÄR_UNGLEICH:           erg = "!="; break;
            case AST_AUSDRUCK_BINÄR_KLEINER:            erg = "<"; break;
            case AST_AUSDRUCK_BINÄR_KLEINER_GLEICH:     erg = "<="; break;
            case AST_AUSDRUCK_BINÄR_GRÖẞER:             erg = ">"; break;
            case AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH:      erg = ">="; break;
            case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS:  erg = "<|"; break;
            case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS: erg = "|>"; break;
            case AST_AUSDRUCK_BINÄR_LUND:               erg = "∧"; break;
            case AST_AUSDRUCK_BINÄR_LODER:              erg = "∨"; break;
            case AST_AUSDRUCK_BINÄR_ADD_UMBRUCH:        erg = "+%"; break;
            case AST_AUSDRUCK_BINÄR_SUB_UMBRUCH:        erg = "-%"; break;
            case AST_AUSDRUCK_BINÄR_MUL_UMBRUCH:        erg = "*%"; break;
            case AST_AUSDRUCK_BINÄR_ERFÜLLT:            erg = "|"; break;
            default: break;
        }
    }
    return bis_text((char*)erg);
}

BIS_text_t
syn_knoten_quelltext(const SYN_knoten_t* k)
{
    if (k == NULL || spf_stelle_text(&k->spanne.von).daten == NULL || spf_stelle_text(&k->spanne.von).größe <= 0)
    {
        return bis_text("");
    }
    g32 anfang = k->spanne.von.versatz;
    g32 ende = k->spanne.bis.versatz;
    if (anfang < 0) anfang = 0;
    if (ende < anfang) ende = anfang + (k->spanne.länge > 0 ? k->spanne.länge : 0);
    if (ende > spf_stelle_text(&k->spanne.von).größe) ende = spf_stelle_text(&k->spanne.von).größe;
    if (anfang >= ende)
    {
        return bis_text("");
    }
    return (BIS_text_t){
        .daten = spf_stelle_text(&k->spanne.von).daten + anfang,
        .größe = ende - anfang,
        .länge = ende - anfang,
    };
}

SYN_ort_t
syn_text_ort(BIS_text_t datei, BIS_text_t text)
{
    SYN_ort_t ort = { .datei = datei };
    if (text.größe > 0 && text.daten != NULL)
    {
        SPF_quelle_position_t bis = spf_quelle_position_aus_text(text, (g32)text.größe);
        ort.zeile = 1;
        ort.spalte = 1;
        ort.end_zeile = bis.zeile;
        ort.end_spalte = bis.spalte_utf8;
        ort.ende = (g32)text.größe;
    }
    return ort;
}

SYN_ort_t
syn_knoten_ort(const SYN_knoten_t* k)
{
    SYN_ort_t ort = { .datei = bis_text("") };
    if (k == NULL)
    {
        return ort;
    }
    ort.datei = spf_stelle_datei(&k->spanne.von);
    BIS_text_t quelle = spf_stelle_text(&k->spanne.von);
    if (quelle.daten != NULL && quelle.größe > 0)
    {
        g32 anfang = k->spanne.von.versatz;
        g32 ende = k->spanne.bis.versatz;
        if (anfang < 0) anfang = 0;
        if (ende < anfang) ende = anfang + (k->spanne.länge > 0 ? k->spanne.länge : 0);
        if (ende > quelle.größe) ende = (g32)quelle.größe;
        SPF_quelle_position_t von = spf_quelle_position_aus_text(quelle, anfang);
        SPF_quelle_position_t bis = spf_quelle_position_aus_text(quelle, ende);
        ort.zeile = von.zeile;
        ort.spalte = von.spalte_utf8;
        ort.end_zeile = bis.zeile;
        ort.end_spalte = bis.spalte_utf8;
        ort.anfang = anfang;
        ort.ende = ende;
    }
    return ort;
}

g32
syn_ort_zahl(const SYN_ort_t* ort, g32 feld)
{
    switch (feld)
    {
        case SPF_KNOTEN_ZAHL_ZEILE: return ort->zeile;
        case SPF_KNOTEN_ZAHL_SPALTE: return ort->spalte;
        case SPF_KNOTEN_ZAHL_END_ZEILE: return ort->end_zeile;
        case SPF_KNOTEN_ZAHL_END_SPALTE: return ort->end_spalte;
        case SPF_KNOTEN_ZAHL_ANFANG: return ort->anfang;
        case SPF_KNOTEN_ZAHL_ENDE: return ort->ende;
        default: return 0;
    }
}

g32
syn_knotenart_nummer(AST_knoten_art_e art)
{
    static const AST_knoten_art_e tabelle[] = {
#define X(N, W, ...) N,
        Syn_Knoten_Art
#undef X
    };
    for (g32 i = 0; i < (g32)(sizeof(tabelle) / sizeof(tabelle[0])); ++i)
    {
        if (tabelle[i] == art)
        {
            return i;
        }
    }
    return 0;
}
