#include "spf/syntax.h"
#include "bis/feld.h"
#include "bis/text.h"
#include "spf/asb.h"
#include "spf/fehler.h"
#include "spf/glied.h"
#include "spf/lexer.h"
#include "spf/spanne.h"
#include "spf/schlüsselwörter.h"

#include <assert.h>

SPF_syntax_t*
spf_syntax(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, BIS_Feld(SPF_glied_t*) glieder)
{
    SPF_syntax_t* erg = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, sizeof(SPF_syntax_t));

    erg->glieder = glieder;
    erg->schöpfer = schöpfer;
    erg->quelle = quelle;
    erg->glied_index = 0;
    erg->diagnostik.meldungen = bis_feld_zgr(schöpfer->pspeicher, sizeof(SPF_meldung_t));

    return erg;
}

w32
spf_syn_dateiende(SPF_syntax_t* syntax)
{
    w32 erg = spf_syn_ist(syntax, SPF_GLIED_ENDE, 0);

    return erg;
}

SYN_asb_t*
spf_syn_starten(SPF_syntax_t* syntax, g32 index)
{
    SPF_schöpfer_t* schöpfer = syntax->schöpfer;
    SYN_asb_t* erg = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, sizeof(SYN_asb_t));
    *erg = (SYN_asb_t){0};

    erg->dateiname = syntax->quelle;
    erg->anweisungen = bis_feld_zgr(schöpfer->pspeicher, sizeof(SYN_knoten_t));
    syntax->glied_index = index >= 0 ? index : 0;
    spf_schöpfer_syntax_analyse_begonnen(schöpfer, syntax->quelle);

    w32 wurzel_lade_gepusht = spf_modul_wurzel_lade_beginnen(schöpfer, syntax->quelle);

    for (;;)
    {
        if (spf_syn_dateiende(syntax))
        {
            break;
        }

        g32 vorher_index = syntax->glied_index;
        SYN_knoten_t* knoten = spf_syn_anweisung_einlesen(schöpfer->pspeicher, syntax);
        if (syntax->glied_index == vorher_index)
        {
            spf_diagnostik_melden_fehler_unbekannte_anweisung(
                schöpfer->pspeicher, &syntax->diagnostik, spf_syn_glied(syntax, 0)->spanne, knoten);
            spf_syn_synchronisieren(syntax);
            continue;
        }
        if (knoten->art == AST_KNOTEN_ANWEISUNG_LADE)
        {
            SYN_anweisung_t* anweisung = knoten->anweisung;
            BIS_text_t dateiname = anweisung->lade.dateiname;
            BIS_text_t aufgelöst = bis_text("");

            if (!spf_modul_lade_beginnen(schöpfer, syntax->quelle, dateiname, &aufgelöst))
            {
                spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(
                    schöpfer->pspeicher, &syntax->diagnostik, knoten->spanne);
                continue;
            }

            BIS_datei_t datei = {0};
            BIS_text_t geladener_pfad = aufgelöst;
            w32 gelesen = bis_speicher_datei_einlesen(schöpfer->pspeicher, &schöpfer->bs, aufgelöst, &datei);
            if (!gelesen && !bis_text_ist_gleich(aufgelöst, dateiname))
            {
                gelesen = bis_speicher_datei_einlesen(schöpfer->pspeicher, &schöpfer->bs, dateiname, &datei);
                if (gelesen)
                {
                    geladener_pfad = spf_modul_pfad_normalisieren(schöpfer->pspeicher, dateiname);
                }
            }

            if (!gelesen)
            {
                spf_diagnostik_melden_fehler_datei_einlesen(schöpfer->pspeicher, &syntax->diagnostik, dateiname);
                spf_modul_lade_beenden(schöpfer);
                continue;
            }

            SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, geladener_pfad, datei.inhalt);
            BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
            spf_diagnostik_übernehmen(schöpfer->pspeicher, &syntax->diagnostik, &lexer->diagnostik);

            SPF_syntax_t* syn_neu = spf_syntax(schöpfer, geladener_pfad, glieder);
            SYN_asb_t* asb = spf_syn_starten(syn_neu, 0);
            spf_diagnostik_übernehmen(schöpfer->pspeicher, &syntax->diagnostik, &syn_neu->diagnostik);

            g32 anzahl_elemente = bis_feld_anzahl(asb->anweisungen);
            for (g32 i = 0; i < anzahl_elemente; ++i)
            {
                SYN_anweisung_t* a = bis_feld_zgr_element(asb->anweisungen, i);
                bis_feld_zgr_hinzufügen(schöpfer->pspeicher, &erg->anweisungen, a);
            }

            spf_modul_lade_beenden(schöpfer);
            continue;
        }
        bis_feld_zgr_hinzufügen(schöpfer->pspeicher, &erg->anweisungen, knoten);
    }

    if (wurzel_lade_gepusht)
    {
        spf_modul_lade_beenden(schöpfer);
    }

    spf_schöpfer_syntax_analyse_beendet(schöpfer, syntax->quelle);

    return erg;
}

BIS_Feld(SYN_marke_t *)
spf_syn_marken_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    BIS_Feld(SYN_marke_t*) erg = bis_feld_zgr(speicher, sizeof(SYN_marke_t*));
    SPF_glied_t* anfang = spf_syn_glied(syntax, 0);
    SPF_glied_t* glied = anfang;

    if (glied->art != SPF_GLIED_RAUTE)
    {
        return erg;
    }

    SPF_glied_t* bezeichner = spf_syn_glied(syntax, 1);
    if (!spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1) ||
        !bis_text_ist_gleich(bezeichner->text, bis_text(SCHLÜSSELWORT_MARKE)))
    {
        return erg;
    }

    spf_syn_weiter(syntax, 2);

    for (;;)
    {
        SYN_knoten_t* knoten = spf_syn_ausdruck_einlesen(speicher, syntax);
        if (knoten->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
        {
            break;
        }

        SYN_ausdruck_t* ausdruck = knoten->ausdruck;
        bis_feld_zgr_hinzufügen(speicher, &erg, syn_marke(speicher, knoten->spanne, ausdruck->bezeichner.wert));

        if (!spf_syn_passt(syntax, SPF_GLIED_KOMMA))
        {
            break;
        }
    }

    return erg;
}

// anweisung {{{
SYN_knoten_t*
spf_syn_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    BIS_Feld(SYN_marke_t*) marken = spf_syn_marken_einlesen(speicher, syntax);

    SYN_knoten_t* anweisung = NULL;
    SPF_glied_t* aktuelles_glied = spf_syn_glied(syntax, 0);

    if (spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 0))
    {
        anweisung = spf_syn_block_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist(syntax, SPF_GLIED_KLEINER, 0))
    {
        anweisung = spf_syn_markierung_anweisung_einlesen(speicher, syntax);
        spf_syn_erwarte(syntax, SPF_GLIED_PUNKT);
    }

    else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0)
    &&       bis_text_ist_gleich(aktuelles_glied->text, bis_text(SCHLÜSSELWORT_WENN)))
    {
        anweisung = spf_syn_wenn_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0)
    &&       bis_text_ist_gleich(aktuelles_glied->text, bis_text(SCHLÜSSELWORT_FÜR)))
    {
        anweisung = spf_syn_für_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0)
    &&       bis_text_ist_gleich(aktuelles_glied->text, bis_text(SCHLÜSSELWORT_SOLANGE)))
    {
        anweisung = spf_syn_solange_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0)
    &&       bis_text_ist_gleich(aktuelles_glied->text, bis_text(SCHLÜSSELWORT_WEICHE)))
    {
        anweisung = spf_syn_weiche_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0)
    &&       bis_text_ist_gleich(aktuelles_glied->text, bis_text(SCHLÜSSELWORT_FINAL)))
    {
        anweisung = spf_syn_final_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0)
    &&       bis_text_ist_gleich(aktuelles_glied->text, bis_text(SCHLÜSSELWORT_ERGO)))
    {
        anweisung = spf_syn_res_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0)
    &&       bis_text_ist_gleich(aktuelles_glied->text, bis_text(SCHLÜSSELWORT_WEITER)))
    {
        anweisung = spf_syn_weiter_anweisung_einlesen(speicher, syntax);
        spf_syn_erwarte(syntax, SPF_GLIED_PUNKT);
    }

    else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0)
    &&       bis_text_ist_gleich(aktuelles_glied->text, bis_text(SCHLÜSSELWORT_SPRUNG)))
    {
        anweisung = spf_syn_sprung_anweisung_einlesen(speicher, syntax);
        spf_syn_erwarte(syntax, SPF_GLIED_PUNKT);
    }

    else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0)
    &&       bis_text_ist_gleich(aktuelles_glied->text, bis_text(SCHLÜSSELWORT_RAUS)))
    {
        anweisung = spf_syn_raus_anweisung_einlesen(speicher, syntax);
        spf_syn_erwarte(syntax, SPF_GLIED_PUNKT);
    }

    else if (spf_syn_ist_deklarations_anfang(syntax))
    {
        anweisung = spf_syn_deklaration_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist(syntax, SPF_GLIED_RAUTE, 0))
    {
        SPF_glied_t* nächstes_glied = spf_syn_glied(syntax, 1);

        if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1)
        &&  bis_text_ist_gleich(nächstes_glied->text, bis_text(SCHLÜSSELWORT_IMPORT)))
        {
            SYN_knoten_t* knoten = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            if (knoten->art != AST_KNOTEN_AUSDRUCK_IMPORT)
            {
                spf_diagnostik_melden_fehler_ungültiger_ausdruck(speicher, &syntax->diagnostik, knoten->spanne, knoten);
                anweisung = syn_anweisung_ungültig(speicher, knoten->spanne);
            }
            else
            {
                spf_syn_passt(syntax, SPF_GLIED_PUNKT);
                anweisung = syn_anweisung_import(speicher, knoten->spanne, knoten->ausdruck->import.dateiname);
            }
        }

        else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1)
        &&       bis_text_ist_gleich(nächstes_glied->text, bis_text(SCHLÜSSELWORT_LADE)))
        {
            spf_syn_weiter(syntax, 2);

            SYN_knoten_t* knoten = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            if (knoten->art != AST_KNOTEN_AUSDRUCK_TEXT)
            {
                spf_diagnostik_melden_fehler_ungültiger_ausdruck(speicher, &syntax->diagnostik, knoten->spanne, knoten);
                anweisung = syn_anweisung_ungültig(speicher, knoten->spanne);
            }
            else
            {
                spf_syn_passt(syntax, SPF_GLIED_PUNKT);
                anweisung = syn_anweisung_lade(speicher, knoten->spanne, knoten->ausdruck->text.wert);
            }
        }

        else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1)
        &&       bis_text_ist_gleich(nächstes_glied->text, bis_text(SCHLÜSSELWORT_AUSGABE)))
        {
            spf_syn_weiter(syntax, 2);
            SYN_knoten_t* knoten = spf_syn_ausdruck_einlesen(speicher, syntax);
            anweisung = syn_anweisung_ausgabe(speicher, knoten->spanne, knoten);
        }

        else if (spf_syn_ist(syntax, SPF_GLIED_AUSRUFEZEICHEN, 1))
        {
            SYN_knoten_t* knoten = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            spf_syn_erwarte(syntax, SPF_GLIED_PUNKT);
            anweisung = syn_anweisung_ausdruck(speicher, knoten->spanne, knoten);
        }
    }

    else
    {
        SYN_knoten_t* links = spf_syn_ausdruck_einlesen(speicher, syntax);

        aktuelles_glied = spf_syn_glied(syntax, 0);

        if (aktuelles_glied->art >= SPF_GLIED_ZUWEISUNG
        &&  aktuelles_glied->art <= SPF_GLIED_ZUWEISUNG_DOPPELPUNKT)
        {
            SPF_glied_t* op = spf_syn_weiter(syntax, 1);
            SYN_knoten_t* rechts = spf_syn_ausdruck_einlesen(speicher, syntax);
            spf_syn_erwarte(syntax, SPF_GLIED_PUNKT);
            SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, rechts->spanne);

            anweisung = syn_anweisung_zuweisung(
                speicher,
                spanne,
                op,
                links,
                rechts);
        }
        else
        {
            anweisung = syn_anweisung_ausdruck(speicher, links->spanne, links);
        }
    }

    if (anweisung == NULL)
    {
        anweisung = syn_anweisung_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
    }

    anweisung->anweisung->marken = marken;
    spf_schöpfer_syntax_knoten_erstellt(syntax->schöpfer, syntax->quelle, anweisung);

    return anweisung;
}

SYN_knoten_t*
spf_syn_deklaration_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SYN_knoten_t* deklaration = spf_syn_deklaration_einlesen(speicher, syntax, true);
    SYN_knoten_t* erg = syn_anweisung_deklaration(speicher, deklaration->spanne, deklaration);
    return erg;
}

SYN_knoten_t*
spf_syn_block_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* klammer_auf = spf_syn_erwarte(syntax, SPF_GLIED_GKLAMMER_AUF);

    BIS_Feld(SYN_knoten_t) anweisungen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    while (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
    {
        g32 vorher_index = syntax->glied_index;
        SYN_knoten_t* anweisung = spf_syn_anweisung_einlesen(speicher, syntax);
        spf_syn_passt(syntax, SPF_GLIED_PUNKT);
        if (syntax->glied_index == vorher_index)
        {
            spf_diagnostik_melden_fehler_unbekannte_anweisung(
                speicher, &syntax->diagnostik, spf_syn_glied(syntax, 0)->spanne, anweisung);
            spf_syn_weiter(syntax, 1);
            continue;
        }
        bis_feld_zgr_hinzufügen(speicher, &anweisungen, anweisung);
    }

    SPF_glied_t* klammer_zu = spf_syn_erwarte(syntax, SPF_GLIED_GKLAMMER_ZU);
    SPF_spanne_t anfang_spanne = klammer_auf != NULL ? klammer_auf->spanne : spf_spanne();
    SPF_spanne_t ende_spanne = klammer_zu != NULL ? klammer_zu->spanne : spf_syn_glied(syntax, 0)->spanne;

    SYN_knoten_t* erg = syn_anweisung_block(
        speicher,
        spf_spanne_bereich(anfang_spanne, ende_spanne),
        anweisungen);

    return erg;
}

SYN_knoten_t*
spf_syn_wenn_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);

    SYN_knoten_t* bedingung = spf_syn_ausdruck_einlesen(speicher, syntax);
    SYN_knoten_t* rumpf = spf_syn_anweisung_einlesen(speicher, syntax);

    SYN_knoten_t* alternative_anweisung = NULL;
    if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0) &&
        bis_text_ist_gleich(spf_syn_glied(syntax, 0)->text, bis_text(SCHLÜSSELWORT_SONST)))
    {
        SPF_glied_t* alternative = spf_syn_weiter(syntax, 1);
        if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0) &&
            bis_text_ist_gleich(spf_syn_glied(syntax, 0)->text, bis_text(SCHLÜSSELWORT_WENN)))
        {
            alternative_anweisung = spf_syn_wenn_anweisung_einlesen(speicher, syntax);
        }
        else
        {
            SYN_knoten_t* alternative_rumpf = spf_syn_anweisung_einlesen(speicher, syntax);
            SPF_spanne_t spanne = spf_spanne_bereich(alternative->spanne, alternative_rumpf->spanne);
            SYN_knoten_t* alternative_bedingung = syn_ausdruck_bezeichner(speicher, alternative->spanne, bis_text(SCHLÜSSELWORT_WAHR));
            alternative_anweisung = syn_anweisung_wenn(
                speicher,
                spanne,
                alternative_bedingung,
                alternative_rumpf,
                syn_anweisung_ungültig(speicher, spf_spanne()));
        }
    }

    SPF_spanne_t spanne = spf_spanne_bereich(
        schlüsselwort->spanne,
        alternative_anweisung
            ? alternative_anweisung->spanne
            : rumpf->spanne);

    SYN_knoten_t* erg = syn_anweisung_wenn(
        speicher,
        spanne,
        bedingung,
        rumpf,
        alternative_anweisung);

    return erg;
}

SYN_knoten_t*
spf_syn_markierung_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* kleiner_als = spf_syn_weiter(syntax, 1);

    SYN_knoten_t* markierung = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
    if (markierung->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        spf_diagnostik_melden_fehler_bezeichner_erwartet(speicher, &syntax->diagnostik, markierung->spanne);
        return syn_anweisung_ungültig(speicher, markierung->spanne);
    }

    SPF_glied_t* größer_als = spf_syn_erwarte(syntax, SPF_GLIED_GRÖẞER);
    SPF_spanne_t ende_spanne = größer_als != NULL ? größer_als->spanne : markierung->spanne;

    SYN_knoten_t* erg = syn_anweisung_markierung(
        speicher,
        spf_spanne_bereich(kleiner_als->spanne, ende_spanne),
        markierung->ausdruck->bezeichner.wert);

    return erg;
}

SYN_knoten_t*
spf_syn_für_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);

    SYN_knoten_t* index = NULL;
    SYN_knoten_t* bedingung = NULL;

    // Kanonische Syntax: `für i | 0..10 { ... }` (ohne Konflikt mit `:` = Division)
    if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0) &&
        spf_syn_ist(syntax, SPF_GLIED_BALKEN, 1))
    {
        index = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
        spf_syn_weiter(syntax, 1); // '|' konsumieren
        bedingung = spf_syn_ausdruck_einlesen(speicher, syntax);
    }
    else
    {
        bedingung = spf_syn_ausdruck_einlesen(speicher, syntax);
    }

    SYN_knoten_t* rumpf = spf_syn_anweisung_einlesen(speicher, syntax);
    SYN_knoten_t* erg = syn_anweisung_für(
        speicher,
        spf_spanne_bereich(schlüsselwort->spanne, rumpf->spanne),
        index, bedingung, rumpf);

    return erg;
}

SYN_knoten_t*
spf_syn_solange_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);

    SYN_knoten_t* bedingung = spf_syn_ausdruck_einlesen(speicher, syntax);
    SYN_knoten_t* rumpf = spf_syn_anweisung_einlesen(speicher, syntax);

    SYN_knoten_t* erg = syn_anweisung_solange(
        speicher,
        schlüsselwort->spanne,
        bedingung,
        rumpf);

    return erg;
}

SYN_knoten_t*
spf_syn_weiche_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SYN_knoten_t* erg = NULL;
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);
    SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
    SPF_spanne_t letzte_spanne = ausdruck->spanne;

    BIS_Feld(SYN_muster_t) muster = bis_feld_zgr(speicher, sizeof(SYN_muster_t));
    if (spf_syn_passt(syntax, SPF_GLIED_GKLAMMER_AUF))
    {
        for (;;)
        {
            if (spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) || spf_syn_dateiende(syntax))
            {
                break;
            }

            g32 vorher_index = syntax->glied_index;
            SYN_knoten_t* muster_ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);

            spf_syn_erwarte(syntax, SPF_GLIED_FOLGERUNG);

            SYN_knoten_t* anweisung = spf_syn_anweisung_einlesen(speicher, syntax);

            SYN_muster_t* m = syn_muster(
                speicher,
                spf_spanne_bereich(muster_ausdruck->spanne, anweisung->spanne),
                muster_ausdruck, anweisung);
            bis_feld_zgr_hinzufügen(speicher, &muster, m);

            spf_syn_passt(syntax, SPF_GLIED_PUNKT);

            if (syntax->glied_index == vorher_index)
            {
                spf_syn_weiter(syntax, 1);
                break;
            }
        }

        SPF_glied_t* zu = spf_syn_erwarte(syntax, SPF_GLIED_GKLAMMER_ZU);
        if (zu != NULL)
        {
            letzte_spanne = zu->spanne;
        }
    }

    erg = syn_anweisung_weiche(
        speicher,
        spf_spanne_bereich(schlüsselwort->spanne, letzte_spanne),
        ausdruck, muster);

    return erg;
}

SYN_knoten_t*
spf_syn_final_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);

    SYN_knoten_t* anweisung = spf_syn_anweisung_einlesen(speicher, syntax);

    SYN_knoten_t* erg = syn_anweisung_final(
        speicher,
        spf_spanne_bereich(schlüsselwort->spanne, anweisung->spanne),
        anweisung);

    return erg;
}

SYN_knoten_t*
spf_syn_res_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);

    SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);

    SYN_knoten_t* erg = syn_anweisung_res(
        speicher,
        spf_spanne_bereich(schlüsselwort->spanne, ausdruck->spanne),
        ausdruck);

    return erg;
}

SYN_knoten_t*
spf_syn_weiter_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);
    SYN_knoten_t* erg = syn_anweisung_weiter(speicher, schlüsselwort->spanne);
    return erg;
}

SYN_knoten_t*
spf_syn_sprung_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);

    SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
    if (ausdruck->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        spf_diagnostik_melden_fehler_bezeichner_erwartet(speicher, &syntax->diagnostik, ausdruck->spanne);
        return syn_anweisung_ungültig(speicher, ausdruck->spanne);
    }

    SPF_spanne_t spanne = spf_spanne_bereich(schlüsselwort->spanne, ausdruck->spanne);
    SYN_knoten_t* erg = syn_anweisung_sprung(
        speicher,
        spanne,
        ausdruck);

    return erg;
}

SYN_knoten_t*
spf_syn_raus_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);
    SYN_knoten_t* erg = syn_anweisung_raus(
        speicher,
        schlüsselwort->spanne);
    return erg;
}
// }}}
// deklaration {{{
SYN_knoten_t*
spf_syn_deklaration_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, w32 mit_abschluss)
{
    SPF_glied_t* anfang = spf_syn_glied(syntax, 0);
    BIS_Feld(Syn_Ausdruck) namen = bis_feld_zgr(speicher, sizeof(Syn_Ausdruck));

    // @INFO: namen einer deklaration einlesen
    for (;;)
    {
        Syn_Ausdruck* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
        if (ausdruck->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
        {
            break;
        }

        bis_feld_zgr_hinzufügen(speicher, &namen, ausdruck);

        if (!spf_syn_passt(syntax, SPF_GLIED_KOMMA))
        {
            break;
        }
    }

    g32 anzahl_namen = bis_feld_anzahl(namen);
    if (anzahl_namen == 0)
    {
        return syn_deklaration_ungültig(speicher, anfang->spanne);
    }

    if (!spf_syn_erwarte(syntax, SPF_GLIED_BALKEN))
    {
        return syn_deklaration_ungültig(speicher, anfang->spanne);
    }
    SYN_knoten_t* spezifizierung = spf_syn_spezifizierung_einlesen(speicher, syntax);
    if (spf_syn_passt(syntax, SPF_GLIED_ZUWEISUNG))
    {
        SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
        if (mit_abschluss)
        {
            spf_syn_erwarte(syntax, SPF_GLIED_PUNKT);
        }

        SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, ausdruck->spanne);
        SYN_knoten_t* erg = syn_deklaration_variable(
            speicher,
            spanne,
            namen,
            spezifizierung,
            ausdruck);

        return erg;
    }

    else if (spf_syn_passt(syntax, SPF_GLIED_BALKEN))
    {
        if (spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_AUF, 0))
        {
            SYN_knoten_t* knoten = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            if (knoten->art == AST_KNOTEN_AUSDRUCK_ROUTINE)
            {
                SYN_ausdruck_t* ausdruck = knoten->ausdruck;
                if (ausdruck->routine.rumpf == NULL || ausdruck->routine.rumpf->art == AST_KNOTEN_ANWEISUNG_UNGÜLTIG)
                {
                    spf_syn_erwarte(syntax, SPF_GLIED_PUNKT);
                }

                SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, knoten->spanne);
                SYN_knoten_t* erg = syn_deklaration_routine(
                    speicher,
                    spanne,
                    namen,
                    spezifizierung,
                    knoten);

                return erg;
            }
            else if (knoten->art == AST_KNOTEN_AUSDRUCK_OPTION)
            {
                SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, knoten->spanne);
                SYN_knoten_t* erg = syn_deklaration_option(
                    speicher,
                    spanne,
                    namen,
                    knoten);

                return erg;
            }
            else
            {
                return syn_deklaration_ungültig(speicher, knoten->spanne);
            }
        }
        else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0)
        &&       bis_text_ist_gleich(spf_syn_glied(syntax, 0)->text, bis_text(SCHLÜSSELWORT_OPTION)))
        {
            SYN_knoten_t* ausdruck = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, ausdruck->spanne);
            SYN_knoten_t* erg = syn_deklaration_option(
                speicher,
                spanne,
                namen,
                ausdruck);

            return erg;
        }

        else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0)
        &&       bis_text_ist_gleich(spf_syn_glied(syntax, 0)->text, bis_text(SCHLÜSSELWORT_SCHABLONE)))
        {
            SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);
            spf_syn_erwarte(syntax, SPF_GLIED_GKLAMMER_AUF);
            BIS_Feld(Syn_Deklaration*) eigenschaften = bis_feld_zgr(speicher, sizeof(Syn_Deklaration));

            for (;;)
            {
                SYN_knoten_t* eigenschaft = spf_syn_deklaration_einlesen(speicher, syntax, true);
                if (eigenschaft == NULL || eigenschaft->art == AST_KNOTEN_DEKLARATION_UNGÜLTIG)
                {
                    break;
                }

                bis_feld_zgr_hinzufügen(speicher, &eigenschaften, eigenschaft);
            }

            SPF_glied_t* klammer_zu = spf_syn_erwarte(syntax, SPF_GLIED_GKLAMMER_ZU);

            SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, klammer_zu->spanne);
            SYN_knoten_t* erg = syn_deklaration_schablone(
                speicher,
                spanne,
                namen,
                eigenschaften);

            return erg;
        }

        else if (spf_syn_ist(syntax, SPF_GLIED_RAUTE, 0))
        {
            SYN_knoten_t* ausdruck = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            if (ausdruck->art != AST_KNOTEN_AUSDRUCK_IMPORT)
            {
                SPF_spanne_t spanne = ausdruck->spanne;
                spf_diagnostik_melden_fehler_ungültiger_ausdruck(speicher, &syntax->diagnostik, spanne, ausdruck);
                return syn_deklaration_ungültig(speicher, spanne);
            }

            spf_syn_passt(syntax, SPF_GLIED_PUNKT);
            SYN_knoten_t* erg = syn_deklaration_import(
                speicher,
                spf_spanne_bereich(anfang->spanne, ausdruck->spanne),
                namen,
                ausdruck);

            return erg;
        }
    }

    if (spezifizierung == NULL)
    {
        spezifizierung = syn_spezifizierung_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
    }

    if (mit_abschluss)
    {
        spf_syn_erwarte(syntax, SPF_GLIED_PUNKT);
    }

    SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, spezifizierung->spanne);
    SYN_knoten_t* erg = syn_deklaration_variable(
        speicher,
        spanne,
        namen,
        spezifizierung,
        syn_ausdruck_ungültig(speicher, spf_spanne()));

    return erg;
}
// }}}
// ausdruck (Pratt-Parser) {{{
static g32
spf_syn_binär_bindungskraft(SPF_glied_art_e art)
{
    switch (art)
    {
        case SPF_GLIED_PUNKT_PUNKT:    return 10;
        case SPF_GLIED_LODER:          return 20;
        case SPF_GLIED_LUND:           return 30;
        case SPF_GLIED_GLEICH:
        case SPF_GLIED_UNGLEICH:       return 40;
        case SPF_GLIED_KLEINER:
        case SPF_GLIED_KLEINER_GLEICH:
        case SPF_GLIED_GRÖẞER:
        case SPF_GLIED_GRÖẞER_GLEICH:  return 50;
        case SPF_GLIED_DREIECK_LINKS:
        case SPF_GLIED_DREIECK_RECHTS: return 60;
        case SPF_GLIED_PLUS:
        case SPF_GLIED_MINUS:          return 70;
        case SPF_GLIED_STERN:
        case SPF_GLIED_DOPPELPUNKT:
        case SPF_GLIED_PROZENT:        return 80;
        default:                       return 0;
    }
}

SYN_knoten_t*
spf_syn_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    return spf_syn_pratt_ausdruck_einlesen(speicher, syntax, 0);
}

SYN_knoten_t*
spf_syn_pratt_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, g32 min_bindung)
{
    SYN_knoten_t* links = NULL;
    SPF_glied_t* aktuell = spf_syn_glied(syntax, 0);

    // Präfix-Unäroperatoren (BP 90: schwächer als Postfix, stärker als * : % + -)
    if (aktuell->art == SPF_GLIED_MINUS ||
        aktuell->art == SPF_GLIED_TILDE ||
        aktuell->art == SPF_GLIED_NEGATION ||
        aktuell->art == SPF_GLIED_KAUFMANNSUND ||
        aktuell->art == SPF_GLIED_STERN)
    {
        SPF_glied_t* op = spf_syn_weiter(syntax, 1);
        SYN_knoten_t* operand = spf_syn_pratt_ausdruck_einlesen(speicher, syntax, 90);
        SPF_spanne_t spanne = spf_spanne_bereich(op->spanne, operand->spanne);
        links = syn_ausdruck_unär(speicher, spanne, spf_syn_glied_zu_unär_op(op), operand);
    }
    else
    {
        links = spf_syn_postfix_ausdruck_einlesen(speicher, syntax);
    }

    for (;;)
    {
        SPF_glied_t* op = spf_syn_glied(syntax, 0);
        g32 bindung = spf_syn_binär_bindungskraft(op->art);
        if (bindung == 0 || bindung < min_bindung)
        {
            break;
        }

        spf_syn_weiter(syntax, 1);

        if (op->art == SPF_GLIED_PUNKT_PUNKT)
        {
            SYN_knoten_t* max = spf_syn_pratt_ausdruck_einlesen(speicher, syntax, bindung + 1);
            SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, max->spanne);
            links = syn_ausdruck_reihe(speicher, spanne, links, max);
        }
        else
        {
            SYN_knoten_t* rechts = spf_syn_pratt_ausdruck_einlesen(speicher, syntax, bindung + 1);
            SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, rechts->spanne);
            links = syn_ausdruck_binär(
                speicher,
                spanne,
                spf_syn_glied_zu_binär_op(op),
                links,
                rechts);
        }
    }

    return links;
}

SYN_knoten_t*
spf_syn_postfix_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SYN_knoten_t* links = spf_syn_basis_ausdruck_einlesen(speicher, syntax);

    for (;;)
    {
        SPF_glied_t* t = spf_syn_glied(syntax, 0);

        if (t->art == SPF_GLIED_RKLAMMER_AUF)
        {
            spf_syn_weiter(syntax, 1);

            BIS_Feld(SYN_knoten_t) argumente = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
            if (spf_syn_glied(syntax, 0)->art != SPF_GLIED_RKLAMMER_ZU && !spf_syn_dateiende(syntax))
            {
                SYN_knoten_t* argument = spf_syn_ausdruck_einlesen(speicher, syntax);
                while (argument->art != AST_KNOTEN_AUSDRUCK_UNGÜLTIG && !spf_syn_dateiende(syntax))
                {
                    bis_feld_zgr_hinzufügen(speicher, &argumente, argument);

                    if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
                    {
                        break;
                    }

                    argument = spf_syn_ausdruck_einlesen(speicher, syntax);
                }
            }

            SPF_glied_t* klammer_zu = spf_syn_erwarte(syntax, SPF_GLIED_RKLAMMER_ZU);
            SPF_spanne_t ende_spanne = klammer_zu != NULL ? klammer_zu->spanne : spf_syn_glied(syntax, 0)->spanne;
            SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, ende_spanne);
            links = syn_ausdruck_aufruf(speicher, spanne, links, argumente);
        }
        else if (t->art == SPF_GLIED_EKLAMMER_AUF)
        {
            spf_syn_weiter(syntax, 1);
            SYN_knoten_t* index = spf_syn_ausdruck_einlesen(speicher, syntax);
            SPF_glied_t* klammer_zu = spf_syn_erwarte(syntax, SPF_GLIED_EKLAMMER_ZU);
            SPF_spanne_t ende_spanne = klammer_zu != NULL ? klammer_zu->spanne : index->spanne;
            SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, ende_spanne);
            links = syn_ausdruck_index(speicher, spanne, links, index);
        }
        else if (t->art == SPF_GLIED_PISA)
        {
            spf_syn_weiter(syntax, 1);
            SYN_knoten_t* feld = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            if (feld->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
            {
                spf_diagnostik_melden_fehler_bezeichner_erwartet(speicher, &syntax->diagnostik, feld->spanne);
                return syn_ausdruck_ungültig(speicher, feld->spanne);
            }

            SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, feld->spanne);
            links = syn_ausdruck_eigenschaft(speicher, spanne, links, feld);
        }
        else
        {
            break;
        }
    }

    return links;
}

SYN_knoten_t*
spf_syn_basis_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* t = spf_syn_glied(syntax, 0);

    switch (t->art)
    {
        case SPF_GLIED_MINUS:
        case SPF_GLIED_TILDE:
        case SPF_GLIED_NEGATION:
        {
            SPF_glied_t* op = spf_syn_weiter(syntax, 1);
            SYN_knoten_t* ausdruck = spf_syn_pratt_ausdruck_einlesen(speicher, syntax, 90);
            SPF_spanne_t spanne = spf_spanne_bereich(op->spanne, ausdruck->spanne);
            return syn_ausdruck_unär(speicher, spanne, spf_syn_glied_zu_unär_op(op), ausdruck);
        } break;

        case SPF_GLIED_RAUTE:
        {
            SPF_glied_t* raute = spf_syn_weiter(syntax, 1);
            if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_BEZEICHNER &&
                bis_text_ist_gleich(spf_syn_glied(syntax, 0)->text, bis_text(SCHLÜSSELWORT_IMPORT)))
            {
                spf_syn_weiter(syntax, 1);

                SYN_knoten_t* dateiname = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
                if (dateiname->art != AST_KNOTEN_AUSDRUCK_TEXT)
                {
                    return syn_ausdruck_ungültig(speicher, dateiname->spanne);
                }

                SPF_spanne_t spanne = spf_spanne_bereich(raute->spanne, dateiname->spanne);
                SYN_knoten_t* erg = syn_ausdruck_import(
                    speicher,
                    spanne,
                    raute,
                    dateiname->ausdruck->text.wert
                );

                return erg;
            }

            else if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_AUSRUFEZEICHEN)
            {
                spf_syn_weiter(syntax, 1);

                SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
                SPF_spanne_t spanne = spf_spanne_bereich(raute->spanne, ausdruck->spanne);

                SYN_knoten_t* erg = syn_ausdruck_ausführen(
                    speicher,
                    spanne,
                    ausdruck
                );

                return erg;
            }
        } break;

        case SPF_GLIED_GANZZAHL:
        {
            spf_syn_weiter(syntax, 1);
            SYN_knoten_t* erg = syn_ausdruck_ganzzahl(
                speicher,
                t->spanne,
                t->gz.wert);

            return erg;
        } break;

        case SPF_GLIED_DEZIMALZAHL:
        {
            spf_syn_weiter(syntax, 1);
            SYN_knoten_t* erg = syn_ausdruck_dezimalzahl(
                speicher,
                t->spanne,
                t->dz.wert);

            return erg;
        } break;

        case SPF_GLIED_BEZEICHNER:
        {
            if (bis_text_ist_gleich(t->text, bis_text(SCHLÜSSELWORT_SCHABLONE)) &&
                spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 1))
            {
                SPF_glied_t* anfang = spf_syn_weiter(syntax, 1);
                SPF_glied_t* klammer_auf = spf_syn_erwarte(syntax, SPF_GLIED_GKLAMMER_AUF);

                BIS_Feld(SYN_knoten_t) eigenschaften = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
                for (;;)
                {
                    SYN_knoten_t* eigenschaft = spf_syn_deklaration_einlesen(speicher, syntax, false);
                    if (eigenschaft->art == AST_KNOTEN_DEKLARATION_UNGÜLTIG)
                    {
                        break;
                    }

                    bis_feld_zgr_hinzufügen(speicher, &eigenschaften, eigenschaft);

                    if (!spf_syn_passt(syntax, SPF_GLIED_PUNKT))
                    {
                        break;
                    }
                }

                SPF_glied_t* klammer_zu = spf_syn_erwarte(syntax, SPF_GLIED_GKLAMMER_ZU);
                SPF_spanne_t ende_spanne = klammer_zu != NULL ? klammer_zu->spanne : spf_syn_glied(syntax, 0)->spanne;

                SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, ende_spanne);
                SYN_knoten_t* erg = syn_ausdruck_schablone(
                    speicher,
                    spanne,
                    eigenschaften
                );

                return erg;
            }

            else if (bis_text_ist_gleich(t->text, bis_text(SCHLÜSSELWORT_OPTION))
            &&       spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 1))
            {
                SPF_glied_t* anfang = spf_syn_weiter(syntax, 1);
                SPF_glied_t* klammer_auf = spf_syn_erwarte(syntax, SPF_GLIED_GKLAMMER_AUF);
                BIS_Feld(SYN_knoten_t) eigenschaften = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));

                for (;;)
                {
                    if (spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) || spf_syn_dateiende(syntax))
                    {
                        break;
                    }

                    SYN_knoten_t* name = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
                    if (name->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
                    {
                        break;
                    }

                    BIS_Feld(Syn_Ausdruck) namen = bis_feld_zgr(speicher, sizeof(Syn_Ausdruck));
                    bis_feld_zgr_hinzufügen(speicher, &namen, name);

                    SYN_knoten_t* spezifizierung = syn_spezifizierung_ungültig(speicher, spf_spanne());
                    if (spf_syn_passt(syntax, SPF_GLIED_BALKEN) && !spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, 0))
                    {
                        spezifizierung = spf_syn_spezifizierung_einlesen(speicher, syntax);
                    }

                    SYN_knoten_t* init = syn_ausdruck_ungültig(speicher, spf_spanne());
                    if (spf_syn_passt(syntax, SPF_GLIED_ZUWEISUNG))
                    {
                        init = spf_syn_ausdruck_einlesen(speicher, syntax);
                    }

                    SYN_knoten_t* eigenschaft = syn_deklaration_variable(
                        speicher,
                        name->spanne,
                        namen,
                        spezifizierung,
                        init
                    );

                    bis_feld_zgr_hinzufügen(speicher, &eigenschaften, eigenschaft);

                    if (!spf_syn_passt(syntax, SPF_GLIED_PUNKT))
                    {
                        break;
                    }
                }

                SPF_glied_t* klammer_zu = spf_syn_erwarte(syntax, SPF_GLIED_GKLAMMER_ZU);
                SPF_spanne_t ende_spanne = klammer_zu != NULL ? klammer_zu->spanne : spf_syn_glied(syntax, 0)->spanne;

                SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, ende_spanne);
                SYN_knoten_t* erg = syn_ausdruck_option(
                    speicher,
                    spanne,
                    eigenschaften
                );

                return erg;
            }
            else
            {
                spf_syn_weiter(syntax, 1);
                SYN_knoten_t* erg = syn_ausdruck_bezeichner(speicher, t->spanne, t->text);

                return erg;
            }
        } break;

        case SPF_GLIED_TEXT:
        {
            spf_syn_weiter(syntax, 1);
            SYN_knoten_t* erg = syn_ausdruck_text(speicher, t->spanne, t->text);

            return erg;
        } break;

        case SPF_GLIED_RKLAMMER_AUF:
        {
            SPF_glied_t* klammer_auf = spf_syn_weiter(syntax, 1);

            BIS_Feld(Syn_Deklaration) parameter = bis_feld_zgr(speicher, sizeof(Syn_Deklaration));
            bool könnte_routine_sein = true;
            g32 vorheriger_index = syntax->glied_index;

            if (spf_syn_glied(syntax, 0)->art != SPF_GLIED_RKLAMMER_ZU)
            {
                for (;;)
                {
                    SYN_knoten_t* param = spf_syn_deklaration_einlesen(speicher, syntax, false);

                    if (param->art == AST_KNOTEN_DEKLARATION_UNGÜLTIG)
                    {
                        könnte_routine_sein = false;
                        break;
                    }

                    bis_feld_zgr_hinzufügen(speicher, &parameter, param);

                    if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
                    {
                        break;
                    }
                }
            }

            if (könnte_routine_sein
            &&  spf_syn_glied(syntax, 0)->art == SPF_GLIED_RKLAMMER_ZU)
            {
                SPF_glied_t* klammer_zu = spf_syn_weiter(syntax, 1);

                SYN_knoten_t* rückgabe = NULL;
                if (spf_syn_passt(syntax, SPF_GLIED_PFEIL))
                {
                    rückgabe = spf_syn_spezifizierung_einlesen(speicher, syntax);
                    if (rückgabe == NULL)
                    {
                        rückgabe = syn_spezifizierung_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
                    }
                }
                else
                {
                    rückgabe = syn_spezifizierung_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
                }

                if (spf_syn_glied(syntax, 0)->art != SPF_GLIED_GKLAMMER_AUF)
                {
                    SPF_spanne_t spanne = spf_spanne_bereich(klammer_auf->spanne, klammer_zu->spanne);
                    SYN_knoten_t* erg = syn_ausdruck_routine(
                        speicher,
                        spanne,
                        parameter,
                        rückgabe,
                        syn_anweisung_ungültig(speicher, spf_spanne())
                    );

                    return erg;
                }

                SYN_knoten_t* rumpf = NULL;
                if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_GKLAMMER_AUF)
                {
                    rumpf = spf_syn_anweisung_einlesen(speicher, syntax);
                }

                if (rückgabe || rumpf)
                {
                    SPF_spanne_t spanne = spf_spanne_bereich(klammer_auf->spanne, rumpf
                            ? rumpf->spanne
                            : (rückgabe
                                ? rückgabe->spanne
                                : klammer_zu->spanne));

                    SYN_knoten_t* erg = syn_ausdruck_routine(
                        speicher,
                        spanne,
                        parameter,
                        rückgabe,
                        rumpf
                    );

                    return erg;
                }
            }

            syntax->glied_index = vorheriger_index;

            SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);

            SPF_glied_t* klammer_zu = spf_syn_erwarte(syntax, SPF_GLIED_RKLAMMER_ZU);
            if (!klammer_zu)
            {
                spf_diagnostik_melden_fehler_glied_erwartet(speicher, &syntax->diagnostik, spf_syn_glied(syntax, 0)->spanne, SPF_GLIED_RKLAMMER_ZU, spf_syn_glied(syntax, 0));
            }

            SPF_spanne_t ende_spanne = klammer_zu != NULL ? klammer_zu->spanne : spf_syn_glied(syntax, 0)->spanne;
            SPF_spanne_t spanne = spf_spanne_bereich(klammer_auf->spanne, ende_spanne);
            SYN_knoten_t* erg = syn_ausdruck_klammer(
                speicher,
                spanne,
                ausdruck
            );

            return erg;
        } break;

        case SPF_GLIED_GKLAMMER_AUF:
        {
            SPF_glied_t* klammer_auf = spf_syn_weiter(syntax, 1);
            w32 ist_benamt = false;

            BIS_Feld(SYN_ausdruck_kompositum_eigenschaft_t*) eigenschaften = bis_feld_zgr(speicher, sizeof(SYN_ausdruck_kompositum_eigenschaft_t));
            if (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0))
            {
                while (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
                {
                    g32 vorher_index = syntax->glied_index;
                    if (spf_syn_passt(syntax, SPF_GLIED_PISA))
                    {
                        ist_benamt = true;

                        SYN_knoten_t* a = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
                        spf_syn_erwarte(syntax, SPF_GLIED_ZUWEISUNG);

                        SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
                        if (a->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
                        {
                            SPF_spanne_t spanne = spf_spanne_bereich(a->spanne, ausdruck->spanne);
                            SYN_ausdruck_kompositum_eigenschaft_t* eigenschaft = syn_ausdruck_kompositum_eigenschaft(
                                speicher,
                                spanne,
                                a->ausdruck->bezeichner.wert,
                                ausdruck,
                                ist_benamt);

                            bis_feld_zgr_hinzufügen(speicher, &eigenschaften, eigenschaft);
                        }
                        else
                        {
                            spf_diagnostik_melden_fehler_bezeichner_erwartet(
                                speicher, &syntax->diagnostik, a->spanne);
                        }
                    }
                    else
                    {
                        if (ist_benamt)
                        {
                            spf_diagnostik_melden_fehler_alle_benamt(
                                speicher, &syntax->diagnostik, spf_syn_glied(syntax, 0)->spanne);
                        }

                        SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
                        if (Ausdruck_Gültig(ausdruck))
                        {
                            SYN_ausdruck_kompositum_eigenschaft_t* eigenschaft = syn_ausdruck_kompositum_eigenschaft(
                                speicher,
                                ausdruck->spanne,
                                bis_text(""),
                                ausdruck,
                                ist_benamt
                            );
                            bis_feld_zgr_hinzufügen(speicher, &eigenschaften, eigenschaft);
                        }
                    }

                    if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
                    {
                        break;
                    }

                    if (syntax->glied_index == vorher_index)
                    {
                        spf_syn_weiter(syntax, 1);
                        break;
                    }
                }
            }

            SPF_glied_t* klammer_zu = spf_syn_erwarte(syntax, SPF_GLIED_GKLAMMER_ZU);

            SYN_knoten_t* spezifizierung = NULL;
            if (spf_syn_passt(syntax, SPF_GLIED_KLEINER))
            {
                spezifizierung = spf_syn_spezifizierung_einlesen(speicher, syntax);
                spf_syn_erwarte(syntax, SPF_GLIED_GRÖẞER);
            }
            else
            {
                spezifizierung = syn_spezifizierung_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
            }

            SPF_spanne_t ende_spanne = klammer_zu != NULL ? klammer_zu->spanne : spf_syn_glied(syntax, 0)->spanne;
            SPF_spanne_t spanne = spf_spanne_bereich(klammer_auf->spanne, ende_spanne);
            SYN_knoten_t* erg = syn_ausdruck_kompositum(
                speicher,
                spanne,
                eigenschaften,
                ist_benamt,
                spezifizierung);

            return erg;
        } break;
    }

    return syn_ausdruck_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
}
// }}}
// spezifizierung {{{
SYN_knoten_t*
spf_syn_spezifizierung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_STERN)
    {
        SPF_glied_t* stern = spf_syn_weiter(syntax, 1);
        SYN_knoten_t* basis = spf_syn_spezifizierung_einlesen(speicher, syntax);

        if (basis == NULL)
        {
            return syn_spezifizierung_ungültig(speicher, stern->spanne);
        }

        SPF_spanne_t spanne = spf_spanne_bereich(stern->spanne, basis->spanne);
        SYN_knoten_t* erg = syn_spezifizierung_zeiger(
            speicher,
            spanne,
            basis);

        return erg;
    }

    else if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_EKLAMMER_AUF)
    {
        SPF_glied_t* klammer_auf = spf_syn_weiter(syntax, 1);

        SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
        SPF_glied_t* klammer_zu = spf_syn_erwarte(syntax, SPF_GLIED_EKLAMMER_ZU);
        SYN_knoten_t* basis = spf_syn_spezifizierung_einlesen(speicher, syntax);

        SPF_spanne_t spanne = spf_spanne_bereich(klammer_auf->spanne, basis->spanne);
        SYN_knoten_t* erg = syn_spezifizierung_feld(
            speicher,
            spanne,
            basis,
            ausdruck
        );

        return erg;
    }

    else if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_RKLAMMER_AUF)
    {
        SPF_glied_t* klammer_auf = spf_syn_weiter(syntax, 1);

        BIS_Feld(SYN_knoten_t) parameter = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
        if (spf_syn_glied(syntax, 0)->art != SPF_GLIED_RKLAMMER_ZU)
        {
            for (;;)
            {
                if (spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_ZU, 0) || spf_syn_dateiende(syntax))
                {
                    break;
                }

                SPF_glied_t* g0 = spf_syn_glied(syntax, 0);
                SPF_glied_t* g1 = spf_syn_glied(syntax, 1);

                if (g0->art == SPF_GLIED_BEZEICHNER && g1->art == SPF_GLIED_BALKEN)
                {
                    SYN_knoten_t* bezeichner = spf_syn_ausdruck_einlesen(speicher, syntax);
                    spf_syn_erwarte(syntax, SPF_GLIED_BALKEN);
                }

                SYN_knoten_t* spez = spf_syn_spezifizierung_einlesen(speicher, syntax);
                if (spez->art != AST_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG)
                {
                    bis_feld_zgr_hinzufügen(speicher, &parameter, spez);
                }

                if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
                {
                    break;
                }
            }
        }

        SPF_glied_t* klammer_zu = spf_syn_erwarte(syntax, SPF_GLIED_RKLAMMER_ZU);
        SPF_zeichen_t bis = klammer_zu != NULL ? klammer_zu->spanne.bis : spf_syn_glied(syntax, 0)->spanne.bis;

        SYN_knoten_t* rückgabe = NULL;
        if (spf_syn_passt(syntax, SPF_GLIED_PFEIL))
        {
            rückgabe = spf_syn_spezifizierung_einlesen(speicher, syntax);
            bis = rückgabe->spanne.bis;
        }
        else
        {
            rückgabe = syn_spezifizierung_ungültig(speicher, spf_spanne());
        }

        SYN_knoten_t* erg = syn_spezifizierung_routine(
            speicher,
            spf_spanne_bereich(klammer_auf->spanne, (SPF_spanne_t){ .bis = bis }),
            parameter,
            rückgabe);

        return erg;
    }

    else if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_BEZEICHNER)
    {
        SPF_glied_t* name = spf_syn_weiter(syntax, 1);

        SYN_knoten_t* erg = syn_spezifizierung_bezeichner(
            speicher,
            name->spanne,
            name->text);

        return erg;
    }

    return syn_spezifizierung_ungültig(speicher, spf_spanne());
}
// }}}
// hilfsfunktionen {{{
SPF_glied_t*
spf_syn_erwarte(SPF_syntax_t* syntax, g32 art)
{
    if (spf_syn_glied(syntax, 0)->art == art)
    {
        SPF_glied_t* erg = spf_syn_glied(syntax, 0);
        spf_syn_weiter(syntax, 1);

        return erg;
    }

    return NULL;
}

SPF_glied_t*
spf_syn_glied(SPF_syntax_t* syntax, g32 versatz)
{
    static SPF_glied_t leer_glied = { .art = SPF_GLIED_ENDE };

    g32 anzahl_elemente = bis_feld_anzahl(syntax->glieder);
    if (anzahl_elemente <= 0)
    {
        return &leer_glied;
    }

    g32 index = syntax->glied_index + versatz;
    if (index < 0)
    {
        index = 0;
    }
    if (index >= anzahl_elemente)
    {
        index = anzahl_elemente - 1;
    }

    SPF_glied_t* erg = bis_feld_zgr_element(syntax->glieder, index);
    return erg != NULL ? erg : &leer_glied;
}

w32
spf_syn_ist_deklarations_anfang(SPF_syntax_t* syntax)
{
    g32 versatz = 0;
    if (!spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, versatz))
    {
        return false;
    }

    versatz += 1;
    while (spf_syn_ist(syntax, SPF_GLIED_KOMMA, versatz))
    {
        versatz += 1;
        if (!spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, versatz))
        {
            return false;
        }
        versatz += 1;
    }

    return spf_syn_ist(syntax, SPF_GLIED_BALKEN, versatz);
}

void
spf_syn_synchronisieren(SPF_syntax_t* syntax)
{
    // Mindestens ein Token konsumieren, um Fortschritt zu garantieren
    if (!spf_syn_dateiende(syntax))
    {
        spf_syn_weiter(syntax, 1);
    }

    while (!spf_syn_dateiende(syntax))
    {
        SPF_glied_t* g = spf_syn_glied(syntax, 0);
        if (g->art == SPF_GLIED_PUNKT)
        {
            spf_syn_weiter(syntax, 1);
            return;
        }
        if (g->art == SPF_GLIED_GKLAMMER_ZU)
        {
            return;
        }
        if (g->art == SPF_GLIED_BEZEICHNER &&
            (bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_WENN)) ||
             bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_FÜR)) ||
             bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_SOLANGE)) ||
             bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_WEICHE)) ||
             bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_ERGO)) ||
             bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_FINAL)) ||
             spf_syn_ist_deklarations_anfang(syntax)))
        {
            return;
        }

        spf_syn_weiter(syntax, 1);
    }
}

w32
spf_syn_ist(SPF_syntax_t* syntax, g32 art, g32 versatz)
{
    w32 erg = spf_syn_glied(syntax, versatz)->art == art;

    return erg;
}

SPF_glied_t*
spf_syn_weiter(SPF_syntax_t* syntax, g32 anzahl)
{
    SPF_glied_t* erg = spf_syn_glied(syntax, 0);
    syntax->glied_index += anzahl;

    return erg;
}

w32
spf_syn_passt(SPF_syntax_t* syntax, g32 art)
{
    if (spf_syn_glied(syntax, 0)->art == art)
    {
        spf_syn_weiter(syntax, 1);
        return true;
    }

    return false;
}
// }}}

g32
spf_syn_glied_zu_binär_op(SPF_glied_t* glied)
{
    switch (glied->art)
    {
        case SPF_GLIED_PLUS:           return AST_AUSDRUCK_BINÄR_ADDITION;
        case SPF_GLIED_MINUS:          return AST_AUSDRUCK_BINÄR_SUBTRAKTION;
        case SPF_GLIED_STERN:          return AST_AUSDRUCK_BINÄR_MULTIPLIKATION;
        case SPF_GLIED_DOPPELPUNKT:    return AST_AUSDRUCK_BINÄR_DIVISION;
        case SPF_GLIED_PROZENT:        return AST_AUSDRUCK_BINÄR_MODULO;
        case SPF_GLIED_KLEINER:        return AST_AUSDRUCK_BINÄR_KLEINER;
        case SPF_GLIED_KLEINER_GLEICH: return AST_AUSDRUCK_BINÄR_KLEINER_GLEICH;
        case SPF_GLIED_GLEICH:         return AST_AUSDRUCK_BINÄR_GLEICH;
        case SPF_GLIED_UNGLEICH:       return AST_AUSDRUCK_BINÄR_UNGLEICH;
        case SPF_GLIED_GRÖẞER_GLEICH:  return AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH;
        case SPF_GLIED_GRÖẞER:         return AST_AUSDRUCK_BINÄR_GRÖẞER;
        case SPF_GLIED_DREIECK_RECHTS: return AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS;
        case SPF_GLIED_DREIECK_LINKS:  return AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS;
        case SPF_GLIED_LUND:           return AST_AUSDRUCK_BINÄR_LUND;
        case SPF_GLIED_LODER:          return AST_AUSDRUCK_BINÄR_LODER;

        default:
            return AST_AUSDRUCK_BINÄR_UNBEKANNT;
    }
}

g32
spf_syn_glied_zu_unär_op(SPF_glied_t* glied)
{
    switch (glied->art)
    {
        case SPF_GLIED_MINUS:          return AST_AUSDRUCK_UNÄR_MINUS;
        case SPF_GLIED_NEGATION:       return AST_AUSDRUCK_UNÄR_NEGIERUNG;
        case SPF_GLIED_TILDE:          return AST_AUSDRUCK_UNÄR_INVERTIERUNG;
        case SPF_GLIED_KAUFMANNSUND:   return AST_AUSDRUCK_UNÄR_ADRESSE;
        case SPF_GLIED_STERN:          return AST_AUSDRUCK_UNÄR_DEREF;

        default:
            return AST_AUSDRUCK_UNÄR_UNBEKANNT;
    }
}
