#include "spf/syntax.h"
#include "bis/feld.h"
#include "spf/asb.h"
#include "spf/fehler.h"
#include "spf/glied.h"
#include "spf/lexer.h"
#include "spf/spanne.h"

#include <assert.h>

char* SCHLÜSSELWORT_FINAL     = "final";      // INFO: defer
char* SCHLÜSSELWORT_FÜR       = "für";        // INFO: for
char* SCHLÜSSELWORT_IMPORT    = "import";     // INFO: import
char* SCHLÜSSELWORT_LADE      = "lade";       // INFO: include
char* SCHLÜSSELWORT_MARKE     = "marke";      // INFO: anotation
char* SCHLÜSSELWORT_MERKMAL   = "merkmal";    // INFO: trait
char* SCHLÜSSELWORT_OPTION    = "option";     // INFO: enum
char* SCHLÜSSELWORT_RAUS      = "raus";       // INFO: break
char* SCHLÜSSELWORT_RES       = "res";        // INFO: resultat -> return
char* SCHLÜSSELWORT_SCHABLONE = "schablone";  // INFO: struct
char* SCHLÜSSELWORT_SOLANGE   = "solange";    // INFO: while
char* SCHLÜSSELWORT_SONST     = "sonst";      // INFO: else
char* SCHLÜSSELWORT_SPRUNG    = "sprung";     // INFO: goto
char* SCHLÜSSELWORT_WEICHE    = "weiche";     // INFO: match
char* SCHLÜSSELWORT_WEITER    = "weiter";     // INFO: continue
char* SCHLÜSSELWORT_WENN      = "wenn";       // INFO: if

SPF_syntax_t*
spf_syntax(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, BIS_Feld(SPF_glied_t*) glieder)
{
    SPF_syntax_t* erg = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, sizeof(SPF_syntax_t));

    erg->glieder = glieder;
    erg->schöpfer = schöpfer;
    erg->quelle = quelle;
    erg->glied_index = 0;

    return erg;
}

w32
spf_syn_dateiende(SPF_syntax_t* syntax)
{
    w32 erg = spf_syn_ist(syntax, SPF_GLIED_ENDE, 0);

    return erg;
}

SPF_syn_asb_t
spf_syn_starten(SPF_syntax_t* syntax, g32 index)
{
    SPF_syn_asb_t erg = {0};
    SPF_schöpfer_t* schöpfer = syntax->schöpfer;

    erg.anweisungen = bis_feld_zgr(schöpfer->pspeicher, sizeof(SPF_syn_anweisung_t));
    spf_ereignis_syntax_analyse_begonnen(schöpfer->pspeicher, syntax->quelle);

    for (;;)
    {
        if (spf_syn_dateiende(syntax))
        {
            break;
        }

        SPF_syn_knoten_t* knoten = spf_syn_anweisung_einlesen(schöpfer->pspeicher, syntax);
        if (knoten->art == SPF_SYN_KNOTEN_ANWEISUNG_LADE)
        {
            SPF_syn_anweisung_t* anweisung = knoten->anweisung;
            BIS_text_t dateiname = anweisung->lade.dateiname;

            BIS_datei_t datei;
            if (!schöpfer->bs.DateiEinlesen(dateiname, &datei))
            {
                SPF_fehler_t* fehler = spf_fehler(schöpfer->fspeicher, bis_text("datei konnte nicht eingelesen werden"));
                spf_diagnostik_melden_fehler(schöpfer->fspeicher, &syntax->diagnostik, knoten->spanne, fehler);
            }

            SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, dateiname, datei.inhalt);
            BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
            SPF_syntax_t* syn_neu = spf_syntax(schöpfer, dateiname, glieder);
            SPF_syn_asb_t asb = spf_syn_starten(syn_neu, 0);

            g32 anzahl_elemente = bis_feld_anzahl(asb.anweisungen);
            for (g32 i = 0; i < anzahl_elemente; ++i)
            {
                SPF_syn_anweisung_t* a = bis_feld_zgr_element(asb.anweisungen, i);
                bis_feld_zgr_hinzufügen(schöpfer->pspeicher, &erg.anweisungen, a);
            }

            continue;
        }
        bis_feld_zgr_hinzufügen(schöpfer->pspeicher, &erg.anweisungen, knoten);
    }

    spf_ereignis_syntax_analyse_beendet(schöpfer->pspeicher, syntax->quelle);

    return erg;
}

BIS_Feld(SPF_syn_marke_t *)
spf_syn_marken_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    BIS_Feld(SPF_syn_marke_t*) erg = bis_feld_zgr(speicher, sizeof(SPF_syn_marke_t*));
    SPF_glied_t* anfang = spf_syn_glied(syntax, 0);
    SPF_glied_t* glied = anfang;

    if (glied->art != SPF_GLIED_RAUTE)
    {
        return erg;
    }

    if (!spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1) ||
        !bis_text_ist_gleich(spf_syn_glied(syntax, 0)->text, bis_text(SCHLÜSSELWORT_MARKE)))
    {
        return erg;
    }

    spf_syn_weiter(syntax, 2);

    for (;;)
    {
        SPF_syn_knoten_t* knoten = spf_syn_ausdruck_einlesen(speicher, syntax);
        if (knoten->art != SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER)
        {
            break;
        }

        SPF_syn_ausdruck_t* ausdruck = knoten->ausdruck;
        bis_feld_zgr_hinzufügen(speicher, &erg, spf_syn_marke(speicher, knoten->spanne, ausdruck->bezeichner.wert));

        if (!spf_syn_passt(syntax, SPF_GLIED_KOMMA))
        {
            break;
        }
    }

    return erg;
}

// anweisung {{{
SPF_syn_knoten_t*
spf_syn_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    BIS_Feld(SPF_syn_marke_t*) marken = spf_syn_marken_einlesen(speicher, syntax);

    SPF_syn_knoten_t* anweisung = NULL;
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
    &&       bis_text_ist_gleich(aktuelles_glied->text, bis_text(SCHLÜSSELWORT_RES)))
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

    else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0)
    &&       spf_syn_ist(syntax, SPF_GLIED_BALKEN, 1))
    {
        anweisung = spf_syn_deklaration_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist(syntax, SPF_GLIED_RAUTE, 0))
    {
        SPF_glied_t* nächstes_glied = spf_syn_glied(syntax, 1);

        if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1)
        &&  bis_text_ist_gleich(nächstes_glied->text, bis_text(SCHLÜSSELWORT_IMPORT)))
        {
            SPF_syn_knoten_t* knoten = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            if (knoten->art != SPF_SYN_KNOTEN_AUSDRUCK_IMPORT)
            {
                spf_diagnostik_melden_fehler_ungültiger_ausdruck(speicher, &syntax->diagnostik, knoten->spanne, knoten);
                anweisung = spf_syn_anweisung_ungültig(speicher, knoten->spanne);
            }
            else
            {
                anweisung = spf_syn_anweisung_import(speicher, knoten->spanne, knoten->ausdruck->import.dateiname);
            }
        }

        else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1)
        &&       bis_text_ist_gleich(nächstes_glied->text, bis_text(SCHLÜSSELWORT_LADE)))
        {
            spf_syn_weiter(syntax, 2);

            SPF_syn_knoten_t* knoten = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            if (knoten->art != SPF_SYN_KNOTEN_AUSDRUCK_TEXT)
            {
                spf_diagnostik_melden_fehler_ungültiger_ausdruck(speicher, &syntax->diagnostik, knoten->spanne, knoten);
                anweisung = spf_syn_anweisung_ungültig(speicher, knoten->spanne);
            }
            else
            {
                anweisung = spf_syn_anweisung_lade(speicher, knoten->spanne, knoten->ausdruck->text.wert);
            }

        }

        else if (spf_syn_ist(syntax, SPF_GLIED_AUSRUFEZEICHEN, 1))
        {
            SPF_syn_knoten_t* knoten = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            spf_syn_erwarte(syntax, SPF_GLIED_PUNKT);
            anweisung = spf_syn_anweisung_ausdruck(speicher, knoten->spanne, knoten);
        }
    }

    else
    {
        SPF_syn_knoten_t* links = spf_syn_ausdruck_einlesen(speicher, syntax);

        aktuelles_glied = spf_syn_glied(syntax, 0);

        if (aktuelles_glied->art >= SPF_GLIED_ZUWEISUNG
        &&  aktuelles_glied->art <= SPF_GLIED_ZUWEISUNG_PROZENT)
        {
            SPF_glied_t* op = spf_syn_weiter(syntax, 1);
            SPF_syn_knoten_t* rechts = spf_syn_ausdruck_einlesen(speicher, syntax);
            SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, rechts->spanne);

            anweisung = spf_syn_anweisung_zuweisung(
                speicher,
                spanne,
                op,
                links,
                rechts);
        }
        else
        {
            anweisung = spf_syn_anweisung_ausdruck(speicher, links->spanne, links);
        }
    }

    if (anweisung == NULL)
    {
        anweisung = spf_syn_anweisung_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
    }

    anweisung->anweisung->marken = marken;
    spf_schöpfer_syntax_knoten_erstellt(syntax->schöpfer, syntax->quelle, anweisung);

    return anweisung;
}

SPF_syn_knoten_t*
spf_syn_deklaration_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_syn_knoten_t* deklaration = spf_syn_deklaration_einlesen(speicher, syntax, true);
    SPF_syn_knoten_t* erg = spf_syn_anweisung_deklaration(speicher, deklaration->spanne, deklaration);
    return erg;
}

SPF_syn_knoten_t*
spf_syn_block_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* klammer_auf = spf_syn_erwarte(syntax, SPF_GLIED_GKLAMMER_AUF);

    BIS_Feld(SPF_syn_knoten_t) anweisungen = bis_feld_zgr(speicher, sizeof(SPF_syn_anweisung_t));
    while (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0))
    {
        SPF_syn_knoten_t* anweisung = spf_syn_anweisung_einlesen(speicher, syntax);
        spf_syn_passt(syntax, SPF_GLIED_PUNKT);
        bis_feld_zgr_hinzufügen(speicher, &anweisungen, anweisung);
    }

    SPF_glied_t* klammer_zu = spf_syn_erwarte(syntax, SPF_GLIED_GKLAMMER_ZU);

    SPF_syn_knoten_t* erg = spf_syn_anweisung_block(
        speicher,
        spf_spanne_bereich(klammer_auf->spanne, klammer_zu->spanne),
        anweisungen);

    return erg;
}

SPF_syn_knoten_t*
spf_syn_wenn_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);

    SPF_syn_knoten_t* bedingung = spf_syn_ausdruck_einlesen(speicher, syntax);
    SPF_syn_knoten_t* rumpf = spf_syn_anweisung_einlesen(speicher, syntax);

    SPF_syn_knoten_t* alternative_anweisung = NULL;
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
            SPF_syn_knoten_t* alternative_rumpf = spf_syn_anweisung_einlesen(speicher, syntax);
            SPF_spanne_t spanne = spf_spanne_bereich(alternative->spanne, alternative_rumpf->spanne);
            SPF_syn_knoten_t* alternative_bedingung = spf_syn_ausdruck_ganzzahl(speicher, alternative->spanne, 1);
            alternative_anweisung = spf_syn_anweisung_wenn(
                speicher,
                spanne,
                alternative_bedingung,
                alternative_rumpf,
                spf_syn_anweisung_ungültig(speicher, spf_spanne()));
        }
    }

    SPF_spanne_t spanne = spf_spanne_bereich(
        schlüsselwort->spanne,
        alternative_anweisung
           ? alternative_anweisung->spanne
           : rumpf->spanne);

    SPF_syn_knoten_t* erg = spf_syn_anweisung_wenn(
        speicher,
        spanne,
        bedingung,
        rumpf,
        alternative_anweisung);

    return erg;
}

SPF_syn_knoten_t*
spf_syn_markierung_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* kleiner_als = spf_syn_weiter(syntax, 1);

    SPF_syn_knoten_t* markierung = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
    if (markierung->art != SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("gültigen Bezeichner erwartet."));
        spf_diagnostik_melden_fehler(speicher, &syntax->diagnostik, markierung->spanne, fehler);
        return spf_syn_anweisung_ungültig(speicher, markierung->spanne);
    }

    SPF_glied_t* größer_als = spf_syn_erwarte(syntax, SPF_GLIED_GRÖẞER);

    SPF_syn_knoten_t* erg = spf_syn_anweisung_markierung(
        speicher,
        spf_spanne_bereich(kleiner_als->spanne, größer_als->spanne),
        markierung->ausdruck->bezeichner.wert);

    return erg;
}

SPF_syn_knoten_t*
spf_syn_für_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);

    SPF_syn_knoten_t* index = NULL;
    SPF_syn_knoten_t* bedingung = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
    if (spf_syn_passt(syntax, SPF_GLIED_DOPPELPUNKT))
    {
        index = bedingung;
        bedingung = spf_syn_ausdruck_einlesen(speicher, syntax);
    }

    SPF_syn_knoten_t* rumpf = spf_syn_anweisung_einlesen(speicher, syntax);
    SPF_syn_knoten_t* erg = spf_syn_anweisung_für(
        speicher,
        spf_spanne_bereich(schlüsselwort->spanne, rumpf->spanne),
        index, bedingung, rumpf);

    return erg;
}

SPF_syn_knoten_t*
spf_syn_solange_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);

    SPF_syn_knoten_t* bedingung = spf_syn_ausdruck_einlesen(speicher, syntax);
    SPF_syn_knoten_t* rumpf = spf_syn_anweisung_einlesen(speicher, syntax);

    SPF_syn_knoten_t* erg = spf_syn_anweisung_solange(
        speicher,
        schlüsselwort->spanne,
        bedingung,
        rumpf);

    return erg;
}

SPF_syn_knoten_t*
spf_syn_weiche_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);
    SPF_syn_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);

    BIS_Feld(SPF_syn_muster_t*) muster = bis_feld_zgr(speicher, sizeof(SPF_syn_muster_t*));
    if (spf_syn_passt(syntax, SPF_GLIED_GKLAMMER_AUF))
    {
        for (;;)
        {
            SPF_syn_knoten_t* muster_ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);

            spf_syn_erwarte(syntax, SPF_GLIED_FOLGERUNG);

            SPF_syn_knoten_t* anweisung = spf_syn_anweisung_einlesen(speicher, syntax);

            SPF_syn_muster_t* m = spf_syn_muster(
                speicher,
                spf_spanne_bereich(muster_ausdruck->spanne, anweisung->spanne),
                muster_ausdruck, anweisung);
            bis_feld_zgr_hinzufügen(speicher, &muster, m);

            if (!spf_syn_passt(syntax, SPF_GLIED_PUNKT))
            {
                break;
            }
        }

        spf_syn_erwarte(syntax, SPF_GLIED_GKLAMMER_ZU);
    }

    SPF_syn_knoten_t* erg = spf_syn_anweisung_weiche(
        speicher,
        spf_spanne(), ausdruck, muster);

    return erg;
}

SPF_syn_knoten_t*
spf_syn_final_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);

    SPF_syn_knoten_t* anweisung = spf_syn_anweisung_einlesen(speicher, syntax);

    SPF_syn_knoten_t* erg = spf_syn_anweisung_final(
        speicher,
        spf_spanne_bereich(schlüsselwort->spanne, anweisung->spanne),
        anweisung);

    return erg;
}

SPF_syn_knoten_t*
spf_syn_res_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);

    SPF_syn_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);

    SPF_syn_knoten_t* erg = spf_syn_anweisung_res(
        speicher,
        spf_spanne_bereich(schlüsselwort->spanne, ausdruck->spanne),
        ausdruck);

    return erg;
}

SPF_syn_knoten_t*
spf_syn_weiter_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);
    SPF_syn_knoten_t* erg = spf_syn_anweisung_weiter(speicher, schlüsselwort->spanne);
    return erg;
}

SPF_syn_knoten_t*
spf_syn_sprung_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);

    SPF_syn_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
    if (ausdruck->art != SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Bezeichner erwartet."));
        spf_diagnostik_melden_fehler(speicher, &syntax->diagnostik, ausdruck->spanne, fehler);
    }

    SPF_spanne_t spanne = spf_spanne_bereich(schlüsselwort->spanne, ausdruck->spanne);
    SPF_syn_knoten_t* erg = spf_syn_anweisung_sprung(
        speicher,
        spanne,
        ausdruck);

    return erg;
}

SPF_syn_knoten_t*
spf_syn_raus_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);
    SPF_syn_knoten_t* erg = spf_syn_anweisung_raus(
        speicher,
        schlüsselwort->spanne);
    return erg;
}
// }}}
// deklaration {{{
SPF_syn_knoten_t*
spf_syn_deklaration_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, w32 mit_abschluss)
{
    SPF_glied_t* anfang = spf_syn_glied(syntax, 0);
    BIS_Feld(BIS_text_t) namen = bis_feld_zgr(speicher, sizeof(BIS_text_t));

    // @INFO: namen einer deklaration einlesen
    for (;;)
    {
        SPF_syn_knoten_t* knoten = spf_syn_ausdruck_einlesen(speicher, syntax);
        if (knoten->art != SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER)
        {
            break;
        }

        SPF_syn_ausdruck_t* ausdruck = knoten->ausdruck;
        bis_feld_zgr_hinzufügen(speicher, &namen, &ausdruck->bezeichner.wert);

        if (!spf_syn_passt(syntax, SPF_GLIED_KOMMA))
        {
            break;
        }
    }

    g32 anzahl_elemente = bis_feld_anzahl(namen);
    if (anzahl_elemente == 0)
    {
        return spf_syn_deklaration_ungültig(speicher, anfang->spanne);
    }

    spf_syn_erwarte(syntax, SPF_GLIED_BALKEN);
    SPF_syn_knoten_t* spezifizierung = spf_syn_spezifizierung_einlesen(speicher, syntax);
    if (spf_syn_passt(syntax, SPF_GLIED_ZUWEISUNG))
    {
        SPF_syn_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
        if (mit_abschluss)
        {
            spf_syn_erwarte(syntax, SPF_GLIED_PUNKT);
        }

        SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, ausdruck->spanne);
        SPF_syn_knoten_t* erg = spf_syn_deklaration_variable(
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
            SPF_syn_knoten_t* knoten = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            if (knoten->art == SPF_SYN_KNOTEN_AUSDRUCK_ROUTINE)
            {
                SPF_syn_ausdruck_t* ausdruck = knoten->ausdruck;
                if (ausdruck->routine.rumpf == NULL || ausdruck->routine.rumpf->art == SPF_SYN_KNOTEN_ANWEISUNG_UNGÜLTIG)
                {
                    spf_syn_erwarte(syntax, SPF_GLIED_PUNKT);
                }

                SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, knoten->spanne);
                SPF_syn_knoten_t* erg = spf_syn_deklaration_routine(
                    speicher,
                    spanne,
                    namen,
                    spezifizierung,
                    knoten);

                return erg;
            }
            else if (knoten->art == SPF_SYN_KNOTEN_AUSDRUCK_OPTION)
            {
                SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, knoten->spanne);
                SPF_syn_knoten_t* erg = spf_syn_deklaration_option(
                    speicher,
                    spanne,
                    namen,
                    knoten);

                return erg;
            }
            else
            {
                return spf_syn_deklaration_ungültig(speicher, knoten->spanne);
            }
        }
        else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0)
        &&       bis_text_ist_gleich(spf_syn_glied(syntax, 0)->text, bis_text(SCHLÜSSELWORT_OPTION)))
        {
            SPF_syn_knoten_t* ausdruck = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, ausdruck->spanne);
            SPF_syn_knoten_t* erg = spf_syn_deklaration_option(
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
            BIS_Feld(SPF_syn_deklaration_t*) eigenschaften = bis_feld_zgr(speicher, sizeof(SPF_syn_deklaration_t*));

            for (;;)
            {
                SPF_syn_knoten_t* eigenschaft = spf_syn_deklaration_einlesen(speicher, syntax, true);
                if (eigenschaft == NULL || eigenschaft->art == SPF_SYN_KNOTEN_DEKLARATION_UNGÜLTIG)
                {
                    break;
                }

                bis_feld_zgr_hinzufügen(speicher, &eigenschaften, eigenschaft);
            }

            SPF_glied_t* klammer_zu = spf_syn_erwarte(syntax, SPF_GLIED_GKLAMMER_ZU);

            SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, klammer_zu->spanne);
            SPF_syn_knoten_t* erg = spf_syn_deklaration_schablone(
                speicher,
                spanne,
                namen,
                eigenschaften);

            return erg;
        }

        else if (spf_syn_ist(syntax, SPF_GLIED_RAUTE, 0))
        {
            SPF_syn_knoten_t* ausdruck = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            if (ausdruck->art != SPF_SYN_KNOTEN_AUSDRUCK_IMPORT)
            {
                SPF_spanne_t spanne = ausdruck->spanne;
                spf_diagnostik_melden_fehler_ungültiger_ausdruck(speicher, &syntax->diagnostik, spanne, ausdruck);
                return spf_syn_deklaration_ungültig(speicher, spanne);
            }

            SPF_syn_knoten_t* erg = spf_syn_deklaration_import(
                speicher,
                spf_spanne(),
                namen,
                ausdruck);

            return erg;
        }
    }

    assert(spezifizierung != NULL);

    if (mit_abschluss)
    {
        spf_syn_erwarte(syntax, SPF_GLIED_PUNKT);
    }

    SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, spezifizierung->spanne);
    SPF_syn_knoten_t* erg = spf_syn_deklaration_variable(
        speicher,
        spanne,
        namen,
        spezifizierung,
        spf_syn_ausdruck_ungültig(speicher, spf_spanne()));

    return erg;
}
// }}}
// ausdruck {{{
SPF_syn_knoten_t*
spf_syn_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_syn_knoten_t* erg = spf_syn_reihe_ausdruck_einlesen(speicher, syntax);
    return erg;
}

SPF_syn_knoten_t*
spf_syn_reihe_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_syn_knoten_t* links = spf_syn_vergleich_ausdruck_einlesen(speicher, syntax);

    if (spf_syn_passt(syntax, SPF_GLIED_PUNKT_PUNKT))
    {
        SPF_syn_knoten_t* max = spf_syn_vergleich_ausdruck_einlesen(speicher, syntax);
        SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, max->spanne);
        links = spf_syn_ausdruck_reihe(speicher, spanne, links, max);
    }

    return links;
}

SPF_syn_knoten_t*
spf_syn_vergleich_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_syn_knoten_t* links = spf_syn_bitschieben_ausdruck_einlesen(speicher, syntax);

    if (spf_syn_glied(syntax, 0)->art >= SPF_GLIED_KLEINER && spf_syn_glied(syntax, 0)->art <= SPF_GLIED_GRÖẞER)
    {
        SPF_glied_t* op = spf_syn_weiter(syntax, 1);
        SPF_syn_knoten_t* rechts = spf_syn_bitschieben_ausdruck_einlesen(speicher, syntax);
        SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, rechts->spanne);
        links = spf_syn_ausdruck_binär(
            speicher,
            spanne,
            spf_syn_glied_zu_binär_op(op),
            links,
            rechts
        );
    }

    return links;
}

SPF_syn_knoten_t*
spf_syn_bitschieben_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_syn_knoten_t* links = spf_syn_add_ausdruck_einlesen(speicher, syntax);

    if (spf_syn_ist(syntax, SPF_GLIED_DREIECK_LINKS, 0) || spf_syn_ist(syntax, SPF_GLIED_DREIECK_RECHTS, 0))
    {
        SPF_glied_t* op = spf_syn_weiter(syntax, 1);

        SPF_syn_knoten_t* rechts = spf_syn_add_ausdruck_einlesen(speicher, syntax);
        SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, rechts->spanne);
        links = spf_syn_ausdruck_binär(
            speicher,
            spanne,
            spf_syn_glied_zu_binär_op(op),
            links,
            rechts
        );
    }

    return links;
}

SPF_syn_knoten_t*
spf_syn_add_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_syn_knoten_t* links = spf_syn_mult_ausdruck_einlesen(speicher, syntax);

    while (spf_syn_glied(syntax, 0)->art == SPF_GLIED_PLUS || spf_syn_glied(syntax, 0)->art == SPF_GLIED_MINUS)
    {
        SPF_glied_t* op = spf_syn_weiter(syntax, 1);

        SPF_syn_knoten_t* rechts = spf_syn_mult_ausdruck_einlesen(speicher, syntax);
        SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, rechts->spanne);
        links = spf_syn_ausdruck_binär(
            speicher,
            spanne,
            spf_syn_glied_zu_binär_op(op),
            links,
            rechts
        );
    }

    return links;
}

SPF_syn_knoten_t*
spf_syn_mult_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_syn_knoten_t* links = spf_syn_aufruf_ausdruck_einlesen(speicher, syntax);

    while (spf_syn_glied(syntax, 0)->art == SPF_GLIED_STERN
    ||     spf_syn_glied(syntax, 0)->art == SPF_GLIED_DOPPELPUNKT
    ||     spf_syn_glied(syntax, 0)->art == SPF_GLIED_PROZENT)
    {
        SPF_glied_t* op = spf_syn_weiter(syntax, 1);

        SPF_syn_knoten_t* rechts = spf_syn_aufruf_ausdruck_einlesen(speicher, syntax);
        SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, rechts->spanne);

        links = spf_syn_ausdruck_binär(
            speicher,
            spanne,
            spf_syn_glied_zu_binär_op(op),
            links,
            rechts
        );
    }

    return links;
}

SPF_syn_knoten_t*
spf_syn_aufruf_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_syn_knoten_t* links = spf_syn_index_ausdruck_einlesen(speicher, syntax);

    if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_RKLAMMER_AUF)
    {
        SPF_glied_t* klammer_auf = spf_syn_weiter(syntax, 1);

        BIS_Feld(SPF_syn_knoten_t) argumente = bis_feld_zgr(speicher, sizeof(SPF_syn_knoten_t));
        if (spf_syn_glied(syntax, 0)->art != SPF_GLIED_RKLAMMER_ZU)
        {
            SPF_syn_knoten_t* argument = spf_syn_ausdruck_einlesen(speicher, syntax);
            while (argument->art != SPF_SYN_KNOTEN_AUSDRUCK_UNGÜLTIG)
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
        SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, klammer_zu->spanne);

        links = spf_syn_ausdruck_aufruf(
            speicher,
            spanne,
            links,
            argumente
        );
    }

    return links;
}

SPF_syn_knoten_t*
spf_syn_index_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_syn_knoten_t* links = spf_syn_eigenschaft_ausdruck_einlesen(speicher, syntax);

    while (spf_syn_glied(syntax, 0)->art == SPF_GLIED_EKLAMMER_AUF)
    {
        SPF_glied_t* klammer_auf = spf_syn_weiter(syntax, 1);
        SPF_syn_knoten_t* index = spf_syn_ausdruck_einlesen(speicher, syntax);
        SPF_glied_t* klammer_zu = spf_syn_erwarte(syntax, SPF_GLIED_EKLAMMER_ZU);
        SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, klammer_zu->spanne);

        links = spf_syn_ausdruck_index(
            speicher,
            spanne,
            links,
            index
        );
    }

    return links;
}

SPF_syn_knoten_t*
spf_syn_eigenschaft_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_syn_knoten_t* links = spf_syn_basis_ausdruck_einlesen(speicher, syntax);

    while (spf_syn_glied(syntax, 0)->art == SPF_GLIED_PISA)
    {
        SPF_glied_t* punkt = spf_syn_weiter(syntax, 1);

        SPF_syn_knoten_t* feld = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
        if (feld->art != SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER)
        {
            return spf_syn_ausdruck_ungültig(speicher, feld->spanne);
        }

        SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, feld->spanne);
        links = spf_syn_ausdruck_eigenschaft(
            speicher,
            spanne,
            links,
            feld
        );
    }

    return links;
}

SPF_syn_knoten_t*
spf_syn_basis_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* t = spf_syn_glied(syntax, 0);

    switch (t->art)
    {
        case SPF_GLIED_MINUS:
        case SPF_GLIED_TILDE:
        case SPF_GLIED_AUSRUFEZEICHEN:
        {
            SPF_glied_t* op = spf_syn_weiter(syntax, 1);
            SPF_syn_knoten_t* ausdruck = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            SPF_spanne_t spanne = spf_spanne_bereich(op->spanne, ausdruck->spanne);
            SPF_syn_knoten_t* erg = spf_syn_ausdruck_unär(
                speicher,
                spanne,
                spf_syn_glied_zu_unär_op(op),
                ausdruck
            );

            return erg;
        } break;

        case SPF_GLIED_RAUTE:
        {
            SPF_glied_t* raute = spf_syn_weiter(syntax, 1);
            if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_BEZEICHNER &&
                bis_text_ist_gleich(spf_syn_glied(syntax, 0)->text, bis_text(SCHLÜSSELWORT_IMPORT)))
            {
                spf_syn_weiter(syntax, 1);

                SPF_syn_knoten_t* dateiname = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
                if (dateiname->art != SPF_SYN_KNOTEN_AUSDRUCK_TEXT)
                {
                    return spf_syn_ausdruck_ungültig(speicher, dateiname->spanne);
                }

                SPF_spanne_t spanne = spf_spanne_bereich(raute->spanne, dateiname->spanne);
                SPF_syn_knoten_t* erg = spf_syn_ausdruck_import(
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

                SPF_syn_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
                SPF_spanne_t spanne = spf_spanne_bereich(raute->spanne, ausdruck->spanne);

                SPF_syn_knoten_t* erg = spf_syn_ausdruck_ausführen(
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
            SPF_syn_knoten_t* erg = spf_syn_ausdruck_ganzzahl(
                speicher,
                t->spanne,
                t->gz.wert);

            return erg;
        } break;

        case SPF_GLIED_DEZIMALZAHL:
        {
            spf_syn_weiter(syntax, 1);
            SPF_syn_knoten_t* erg = spf_syn_ausdruck_dezimalzahl(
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

                BIS_Feld(SPF_syn_knoten_t) eigenschaften = bis_feld_zgr(speicher, sizeof(SPF_syn_knoten_t));
                for (;;)
                {
                    SPF_syn_knoten_t* eigenschaft = spf_syn_deklaration_einlesen(speicher, syntax, false);
                    if (eigenschaft->art == SPF_SYN_KNOTEN_DEKLARATION_UNGÜLTIG)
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

                SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, klammer_zu->spanne);
                SPF_syn_knoten_t* erg = spf_syn_ausdruck_schablone(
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
                BIS_Feld(SPF_syn_knoten_t) eigenschaften = bis_feld_zgr(speicher, sizeof(SPF_syn_knoten_t));
                BIS_Feld(BIS_text_t) namen = bis_feld_zgr(speicher, sizeof(BIS_text_t));

                for (;;)
                {
                    SPF_syn_knoten_t* name = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
                    if (name->art != SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER)
                    {
                        break;
                    }

                    bis_feld_zgr_hinzufügen(speicher, &namen, &name->ausdruck->bezeichner.wert);

                    SPF_syn_knoten_t* spezifizierung = NULL;
                    if (spf_syn_passt(syntax, SPF_GLIED_BALKEN) && !spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, 0))
                    {
                        spezifizierung = spf_syn_spezifizierung_einlesen(speicher, syntax);
                    }

                    SPF_syn_knoten_t* init = NULL;
                    if (spf_syn_passt(syntax, SPF_GLIED_ZUWEISUNG))
                    {
                        init = spf_syn_ausdruck_einlesen(speicher, syntax);
                    }

                    SPF_syn_knoten_t* eigenschaft = spf_syn_deklaration_variable(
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

                SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, klammer_zu->spanne);
                SPF_syn_knoten_t* erg = spf_syn_ausdruck_option(
                    speicher,
                    spanne,
                    eigenschaften
                );

                return erg;
            }
            else
            {
                spf_syn_weiter(syntax, 1);
                SPF_syn_knoten_t* erg = spf_syn_ausdruck_bezeichner(speicher, t->spanne, t->text);

                return erg;
            }
        } break;

        case SPF_GLIED_TEXT:
        {
            spf_syn_weiter(syntax, 1);
            SPF_syn_knoten_t* erg = spf_syn_ausdruck_text(speicher, t->spanne, t->text);

            return erg;
        } break;

        case SPF_GLIED_RKLAMMER_AUF:
        {
            SPF_glied_t* klammer_auf = spf_syn_weiter(syntax, 1);

            BIS_Feld(SPF_syn_knoten_t) parameter = bis_feld_zgr(speicher, sizeof(SPF_syn_knoten_t));
            bool könnte_funktion_sein = true;
            g32 vorheriger_index = syntax->glied_index;

            if (spf_syn_glied(syntax, 0)->art != SPF_GLIED_RKLAMMER_ZU)
            {
                for (;;)
                {
                    SPF_syn_knoten_t* param = spf_syn_deklaration_einlesen(speicher, syntax, false);

                    if (param->art == SPF_SYN_KNOTEN_DEKLARATION_UNGÜLTIG)
                    {
                        könnte_funktion_sein = false;
                        break;
                    }

                    bis_feld_zgr_hinzufügen(speicher, &parameter, param);

                    if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
                    {
                        break;
                    }
                }
            }

            if (könnte_funktion_sein
            &&  spf_syn_glied(syntax, 0)->art == SPF_GLIED_RKLAMMER_ZU)
            {
                SPF_glied_t* klammer_zu = spf_syn_weiter(syntax, 1);

                SPF_syn_knoten_t* rückgabe = NULL;
                if (spf_syn_passt(syntax, SPF_GLIED_PFEIL))
                {
                    rückgabe = spf_syn_spezifizierung_einlesen(speicher, syntax);
                    if (rückgabe == NULL)
                    {
                        assert(!"meldung erstatten");
                    }
                }
                else
                {
                    rückgabe = spf_syn_spezifizierung_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
                }

                if (spf_syn_glied(syntax, 0)->art != SPF_GLIED_GKLAMMER_AUF)
                {
                    SPF_spanne_t spanne = spf_spanne_bereich(klammer_auf->spanne, klammer_zu->spanne);
                    SPF_syn_knoten_t* erg = spf_syn_ausdruck_routine(
                        speicher,
                        spanne,
                        parameter,
                        rückgabe,
                        spf_syn_anweisung_ungültig(speicher, spf_spanne())
                    );

                    return erg;
                }

                SPF_syn_knoten_t* rumpf = NULL;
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

                    SPF_syn_knoten_t* erg = spf_syn_ausdruck_routine(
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

            SPF_syn_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);

            SPF_glied_t* klammer_zu = spf_syn_erwarte(syntax, SPF_GLIED_RKLAMMER_ZU);
            if (!klammer_zu)
            {
                spf_diagnostik_melden_fehler(speicher, &syntax->diagnostik, spf_syn_glied(syntax, 0)->spanne, spf_fehler(speicher, bis_text("')' erwartet")));
            }

            SPF_spanne_t spanne = spf_spanne_bereich(klammer_auf->spanne, klammer_zu->spanne);
            SPF_syn_knoten_t* erg = spf_syn_ausdruck_klammer(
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

            BIS_Feld(SPF_syn_ausdruck_kompositum_eigenschaft_t*) eigenschaften = bis_feld_zgr(speicher, sizeof(SPF_syn_ausdruck_kompositum_eigenschaft_t));
            if (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0))
            {
                for (;;)
                {
                    if (spf_syn_passt(syntax, SPF_GLIED_PISA))
                    {
                        ist_benamt = true;

                        SPF_syn_knoten_t* a = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
                        spf_syn_erwarte(syntax, SPF_GLIED_ZUWEISUNG);

                        SPF_syn_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
                        SPF_spanne_t spanne = spf_spanne_bereich(a->spanne, ausdruck->spanne);
                        SPF_syn_ausdruck_kompositum_eigenschaft_t* eigenschaft = spf_syn_ausdruck_kompositum_eigenschaft(
                            speicher,
                            spanne,
                            a->ausdruck->bezeichner.wert,
                            ausdruck,
                            ist_benamt);

                        bis_feld_zgr_hinzufügen(speicher, &eigenschaften, eigenschaft);
                    }
                    else
                    {
                        ist_benamt = false;

                        SPF_syn_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
                        SPF_syn_ausdruck_kompositum_eigenschaft_t* eigenschaft = spf_syn_ausdruck_kompositum_eigenschaft(
                            speicher,
                            ausdruck->spanne,
                            bis_text(""),
                            ausdruck,
                            ist_benamt
                        );
                        bis_feld_zgr_hinzufügen(speicher, &eigenschaften, eigenschaft);
                    }

                    if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
                    {
                        break;
                    }
                }
            }

            SPF_glied_t* klammer_zu = spf_syn_erwarte(syntax, SPF_GLIED_GKLAMMER_ZU);

            SPF_syn_knoten_t* spezifizierung = NULL;
            if (spf_syn_passt(syntax, SPF_GLIED_KLEINER))
            {
                spezifizierung = spf_syn_spezifizierung_einlesen(speicher, syntax);
                spf_syn_erwarte(syntax, SPF_GLIED_GRÖẞER);
            }
            else
            {
                spezifizierung = spf_syn_spezifizierung_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
            }

            SPF_spanne_t spanne = spf_spanne_bereich(klammer_auf->spanne, klammer_zu->spanne);
            SPF_syn_knoten_t* erg = spf_syn_ausdruck_kompositum(
                speicher,
                spanne,
                eigenschaften,
                ist_benamt,
                spezifizierung);

            return erg;
        } break;
    }

    return spf_syn_ausdruck_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
}
// }}}
// spezifizierung {{{
SPF_syn_knoten_t*
spf_syn_spezifizierung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_STERN)
    {
        SPF_glied_t* stern = spf_syn_weiter(syntax, 1);
        SPF_syn_knoten_t* basis = spf_syn_spezifizierung_einlesen(speicher, syntax);

        if (basis == NULL)
        {
            assert(!"meldung erstatten");
            return spf_syn_spezifizierung_ungültig(speicher, spf_spanne());
        }

        SPF_spanne_t spanne = spf_spanne_bereich(stern->spanne, basis->spanne);
        SPF_syn_knoten_t* erg = spf_syn_spezifizierung_zeiger(
            speicher,
            spanne,
            basis);

        return erg;
    }

    else if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_EKLAMMER_AUF)
    {
        SPF_glied_t* klammer_auf = spf_syn_weiter(syntax, 1);

        SPF_syn_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
        SPF_glied_t* klammer_zu = spf_syn_erwarte(syntax, SPF_GLIED_EKLAMMER_ZU);
        SPF_syn_knoten_t* basis = spf_syn_spezifizierung_einlesen(speicher, syntax);

        SPF_spanne_t spanne = spf_spanne_bereich(klammer_auf->spanne, basis->spanne);
        SPF_syn_knoten_t* erg = spf_syn_spezifizierung_feld(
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

        BIS_Feld(SPF_syn_knoten_t) parameter = bis_feld_zgr(speicher, sizeof(SPF_syn_knoten_t));
        if (spf_syn_glied(syntax, 0)->art != SPF_GLIED_RKLAMMER_AUF)
        {
            for (;;)
            {
                SPF_glied_t* g0 = spf_syn_glied(syntax, 0);
                SPF_glied_t* g1 = spf_syn_glied(syntax, 1);

                if (g0->art == SPF_GLIED_BEZEICHNER && g1->art == SPF_GLIED_BALKEN)
                {
                    SPF_syn_knoten_t* bezeichner = spf_syn_ausdruck_einlesen(speicher, syntax);
                    spf_syn_erwarte(syntax, SPF_GLIED_BALKEN);
                }

                SPF_syn_knoten_t* spez = spf_syn_spezifizierung_einlesen(speicher, syntax);
                if (spez->art != SPF_SYN_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG)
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
        SPF_zeichen_t bis = klammer_zu->spanne.bis;

        SPF_syn_knoten_t* rückgabe = NULL;
        if (spf_syn_passt(syntax, SPF_GLIED_PFEIL))
        {
            rückgabe = spf_syn_spezifizierung_einlesen(speicher, syntax);
            bis = rückgabe->spanne.bis;
        }
        else
        {
            rückgabe = spf_syn_spezifizierung_ungültig(speicher, spf_spanne());
        }

        SPF_syn_knoten_t* erg = spf_syn_spezifizierung_routine(
            speicher,
            spf_spanne_bereich(klammer_auf->spanne, (SPF_spanne_t){ .bis = bis }),
            parameter,
            rückgabe);

        return erg;
    }

    else if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_BEZEICHNER)
    {
        SPF_glied_t* name = spf_syn_weiter(syntax, 1);

        SPF_syn_knoten_t* erg = spf_syn_spezifizierung_bezeichner(
            speicher,
            name->spanne,
            name->text);

        return erg;
    }

    return spf_syn_spezifizierung_ungültig(speicher, spf_spanne());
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
    g32 index = syntax->glied_index + versatz;

    g32 anzahl_elemente = bis_feld_anzahl(syntax->glieder);
    if (anzahl_elemente <= (g64) index)
    {
        index = (g32)anzahl_elemente - 1;
    }

    SPF_glied_t* erg = bis_feld_zgr_element(syntax->glieder, index);

    return erg;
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
        case SPF_GLIED_PLUS:           return SPF_SYN_AUSDRUCK_BINÄR_ADDITION;
        case SPF_GLIED_MINUS:          return SPF_SYN_AUSDRUCK_BINÄR_SUBTRAKTION;
        case SPF_GLIED_STERN:          return SPF_SYN_AUSDRUCK_BINÄR_MULTIPLIKATION;
        case SPF_GLIED_DOPPELPUNKT:    return SPF_SYN_AUSDRUCK_BINÄR_DIVISION;
        case SPF_GLIED_PROZENT:        return SPF_SYN_AUSDRUCK_BINÄR_MODULO;
        case SPF_GLIED_KLEINER:        return SPF_SYN_AUSDRUCK_BINÄR_KLEINER;
        case SPF_GLIED_KLEINER_GLEICH: return SPF_SYN_AUSDRUCK_BINÄR_KLEINER_GLEICH;
        case SPF_GLIED_GLEICH:         return SPF_SYN_AUSDRUCK_BINÄR_GLEICH;
        case SPF_GLIED_UNGLEICH:       return SPF_SYN_AUSDRUCK_BINÄR_UNGLEICH;
        case SPF_GLIED_GRÖẞER_GLEICH:  return SPF_SYN_AUSDRUCK_BINÄR_GRÖẞER_GLEICH;
        case SPF_GLIED_GRÖẞER:         return SPF_SYN_AUSDRUCK_BINÄR_GRÖẞER;
        case SPF_GLIED_DREIECK_RECHTS: return SPF_SYN_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS;
        case SPF_GLIED_DREIECK_LINKS:  return SPF_SYN_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS;

        default:
            assert(!"unbekannter op");
            return SPF_SYN_AUSDRUCK_BINÄR_UNBEKANNT;
    }
}

g32
spf_syn_glied_zu_unär_op(SPF_glied_t* glied)
{
    switch (glied->art)
    {
        case SPF_GLIED_MINUS:          return SPF_SYN_AUSDRUCK_UNÄR_MINUS;
        case SPF_GLIED_AUSRUFEZEICHEN: return SPF_SYN_AUSDRUCK_UNÄR_NEGIERUNG;
        case SPF_GLIED_TILDE:          return SPF_SYN_AUSDRUCK_UNÄR_INVERTIERUNG;

        default:
            assert(!"unbekannter op");
            return SPF_SYN_AUSDRUCK_UNÄR_UNBEKANNT;
    }
}
