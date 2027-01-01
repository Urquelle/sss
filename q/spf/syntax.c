#include "spf/syntax.h"
#include "bis/bs.h"
#include "bis/feld.h"
#include "bis/text.h"
#include "spf/asb.h"
#include "spf/asb_kinder.h"
#include "spf/bedingt.h"
#include "spf/erweiterung.h"
#include "spf/fehler.h"
#include "spf/glied.h"
#include "spf/lexer.h"
#include "spf/spanne.h"
#include "spf/schlüsselwörter.h"

static SYN_knoten_t* spf_syn_mitglied_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, w32 mit_abschluss);

// Art einer Folge, in der `#wenn` stehen darf
typedef enum SPF_liste_e
{
    SPF_LISTE_ANWEISUNGEN,
    SPF_LISTE_DATEI,
    SPF_LISTE_SCHABLONE,
    SPF_LISTE_VEREINIGUNG,
    SPF_LISTE_FELDER,
    SPF_LISTE_VARIANTE,
    SPF_LISTE_IMPL,
    SPF_LISTE_FREMD,
    SPF_LISTE_AUSDRUCK, // `#einfügen` in einem Ausdruck: genau einer
} SPF_liste_e;

static w32 spf_syn_listen_element(BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_feld_t* liste, SPF_liste_e art);
static w32 spf_syn_hat_bedingt(BIS_Feld(SYN_knoten_t*) liste);
static void spf_syn_liste_abschließen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_liste_e art, BIS_feld_t* liste, SYN_knoten_t* dekl);
static void spf_syn_herkunft_setzen(SPF_syntax_t* syntax, SYN_knoten_t* knoten, g32 anfang);
static void spf_syn_impl_verteilen(BIS_speicher_t* speicher, BIS_Feld(SYN_knoten_t*) mitglieder, SYN_knoten_t* dekl);
static w32 spf_syn_ist_direktive(SPF_syntax_t* syntax, const char* wort);
static void spf_syn_bedingt_melden(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_spanne_t spanne, BIS_text_t nachricht);
static SYN_knoten_t* spf_syn_einfügen_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, g32 art);
static SYN_knoten_t* spf_syn_einfügen_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
static SYN_knoten_t* spf_syn_code_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
static SYN_knoten_t* spf_syn_lücke_ablehnen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
static w32 spf_syn_ist_lücke(SPF_syntax_t* syntax);
static w32 spf_syn_listen_lücke(SPF_syntax_t* syntax);
static SYN_knoten_t* spf_syn_code_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
static void spf_syn_operatoren_melden(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_spanne_t spanne);
static SYN_knoten_t* spf_syn_annahme_direktive_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, g32 art, w32 im_vertrag);
static void spf_syn_bedingt_flachlegen(
    BIS_speicher_t* speicher,
    struct SPF_auflösung_t* auflösung,
    BIS_Feld(SYN_knoten_t*) quelle,
    BIS_Feld(SYN_knoten_t*)* ziel,
    w32 dateiebene);

static w32 spf_syn_ist_mehrfach_bindung(SPF_syntax_t* syntax);
static w32 spf_syn_ist_typ_als_klammer(SPF_syntax_t* syntax);
static SYN_knoten_t* spf_syn_name_hinter_pisa_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);

#include <assert.h>

static w32
spf_syn_ist_schlüsselwort(SPF_syntax_t* syntax, const char* sw, g32 versatz)
{
    SPF_glied_t* g = spf_syn_glied(syntax, versatz);
    return g != NULL &&
           g->art == SPF_GLIED_BEZEICHNER &&
           !g->ist_eskapiert &&
           g->text.größe == (g64)strlen(sw) && // steht nach dem Einbetten beim Bau fest
           memcmp(g->text.daten, sw, (size_t)g->text.größe) == 0;
}

static w32
spf_syn_ist_muster_bedingung(SPF_syntax_t* syntax)
{
    g32 tiefe = 0;
    for (g32 k = 0; k < 256; ++k)
    {
        SPF_glied_t* g = spf_syn_glied(syntax, k);
        if (g == NULL || g->art == SPF_GLIED_ENDE)
        {
            return false;
        }
        if (tiefe == 0)
        {
            if (g->art == SPF_GLIED_ZUWEISUNG)
            {
                return true;
            }
            if (g->art == SPF_GLIED_PUNKT)
            {
                return false;
            }
            if (g->art == SPF_GLIED_GKLAMMER_AUF)
            {
                SPF_glied_t* nächste = spf_syn_glied(syntax, k + 1);
                // `{ }` ist nur vor `=`, `∨` und `als` ein Muster, sonst der leere Rumpf: Ein `=` dahinter
                // gehört dann schon zur nächsten Anweisung
                w32 leeres_muster = nächste != NULL && nächste->art == SPF_GLIED_GKLAMMER_ZU &&
                    (spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, k + 2) || spf_syn_ist(syntax, SPF_GLIED_LODER, k + 2) ||
                     spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_ALS, k + 2));
                if (nächste != NULL &&
                    (nächste->art == SPF_GLIED_PISA ||
                     nächste->art == SPF_GLIED_PUNKT_PUNKT ||
                     leeres_muster))
                {
                    tiefe += 1;
                    continue;
                }
                return false;
            }
        }
        if (g->art == SPF_GLIED_RKLAMMER_AUF ||
            g->art == SPF_GLIED_EKLAMMER_AUF ||
            g->art == SPF_GLIED_GKLAMMER_AUF)
        {
            tiefe += 1;
        }
        else if (g->art == SPF_GLIED_RKLAMMER_ZU ||
                 g->art == SPF_GLIED_EKLAMMER_ZU ||
                 g->art == SPF_GLIED_GKLAMMER_ZU)
        {
            if (tiefe > 0)
            {
                tiefe -= 1;
            }
        }
    }
    return false;
}

static w32
spf_syn_folgt_pfeil_nach_klammer(SPF_syntax_t* syntax)
{
    if (!spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_AUF, 0))
    {
        return false;
    }
    g32 tiefe = 0;
    for (g32 k = 0; k < 256; ++k)
    {
        SPF_glied_t* g = spf_syn_glied(syntax, k);
        if (g == NULL || g->art == SPF_GLIED_ENDE)
        {
            return false;
        }
        if (g->art == SPF_GLIED_RKLAMMER_AUF) tiefe += 1;
        else if (g->art == SPF_GLIED_RKLAMMER_ZU)
        {
            tiefe -= 1;
            if (tiefe == 0)
            {
                return spf_syn_ist(syntax, SPF_GLIED_PFEIL, k + 1);
            }
        }
    }
    return false;
}

// Hinter `->`: steht dort eine Liste `(T1; name | T2)`? Sonst beginnt mit der Klammer ein Typ: `(G32) -> G32`
// oder `(T als Vertrag)/Element`
static w32
spf_syn_ist_rückgabeliste(SPF_syntax_t* syntax)
{
    return spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_AUF, 0) && !spf_syn_folgt_pfeil_nach_klammer(syntax) &&
        !spf_syn_ist_typ_als_klammer(syntax);
}

// Liest die Rückgaben einer Routine oder eines Routinentyps. Liefert die einzige, sonst eine ungültige Spezifizierung
static SYN_knoten_t*
spf_syn_rückgabeliste_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_rückgabe_eintrag_t*)* rückgaben)
{
    spf_syn_weiter(syntax, 1); // '('
    while (!spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
    {
        BIS_text_t name = bis_text("");
        SPF_spanne_t anfang = spf_syn_glied(syntax, 0)->spanne;
        if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0) &&
            spf_syn_ist(syntax, SPF_GLIED_BALKEN, 1))
        {
            SPF_glied_t* ng = spf_syn_weiter(syntax, 1);
            spf_syn_weiter(syntax, 1); // '|'
            name = ng->text;
        }
        SYN_knoten_t* spez = spf_syn_spezifizierung_einlesen(speicher, syntax);
        SYN_knoten_t* standard = NULL;
        SPF_spanne_t ende = spez->spanne;
        if (spf_syn_passt(syntax, SPF_GLIED_ZUWEISUNG))
        {
            standard = spf_syn_ausdruck_einlesen(speicher, syntax);
            ende = standard->spanne;
        }
        SYN_rückgabe_eintrag_t* eintrag = syn_rückgabe_eintrag(
            speicher, spf_spanne_bereich(anfang, ende), name, spez);
        eintrag->standard = standard;
        bis_feld_zgr_hinzufügen(speicher, rückgaben, eintrag);
        if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
        {
            break;
        }
    }
    spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_ZU);
    return bis_feld_anzahl(*rückgaben) == 1
        ? ((SYN_rückgabe_eintrag_t*)bis_feld_zgr_element(*rückgaben, 0))->spezifizierung
        : syn_spezifizierung_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
}

static w32
spf_syn_ist_mehrfach_bindung(SPF_syntax_t* syntax)
{
    SPF_glied_t* g0 = spf_syn_glied(syntax, 0);
    if (g0 == NULL || (g0->art != SPF_GLIED_BEZEICHNER && g0->art != SPF_GLIED_STERN &&
                       g0->art != SPF_GLIED_RKLAMMER_AUF))
    {
        return false;
    }

    g32 tiefe = 0;
    w32 hat_strichpunkt = false;
    for (g32 k = 0; k < 256; ++k)
    {
        SPF_glied_t* g = spf_syn_glied(syntax, k);
        if (g == NULL || g->art == SPF_GLIED_ENDE)
        {
            return false;
        }
        if (tiefe == 0)
        {
            if (g->art == SPF_GLIED_STRICHPUNKT)
            {
                hat_strichpunkt = true;
            }
            else if (g->art == SPF_GLIED_ZUWEISUNG)
            {
                // `x =; y |= F().`: das '=' gehört nur zu diesem Ziel
                if (!spf_syn_ist(syntax, SPF_GLIED_STRICHPUNKT, k + 1))
                {
                    return hat_strichpunkt;
                }
            }
            else if (g->art == SPF_GLIED_PUNKT || g->art == SPF_GLIED_GKLAMMER_AUF ||
                     g->art == SPF_GLIED_GKLAMMER_ZU || g->art == SPF_GLIED_FOLGERUNG ||
                     (g->art == SPF_GLIED_BALKEN && spf_syn_ist(syntax, SPF_GLIED_BALKEN, k + 1) &&
                      !spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, k + 2)))
            {
                return false;
            }
        }
        if (g->art == SPF_GLIED_RKLAMMER_AUF || g->art == SPF_GLIED_EKLAMMER_AUF)
        {
            tiefe += 1;
        }
        else if (g->art == SPF_GLIED_RKLAMMER_ZU || g->art == SPF_GLIED_EKLAMMER_ZU)
        {
            if (tiefe > 0) tiefe -= 1;
        }
    }
    return false;
}

// Ein Schlüsselwort ohne '@'? Wörter, die nur hinter '#' eines sind (»ausgabe«, »lade«), zählen nicht.
static w32
spf_syn_ist_reserviert(const SPF_glied_t* g)
{
    if (g == NULL || g->art != SPF_GLIED_BEZEICHNER || g->ist_eskapiert)
    {
        return false;
    }
    // Läuft an jedem Anweisungsanfang: erst die Länge, die beim Bau feststeht, dann der Text
#define X(NAME, WORT, KATEGORIE, DIREKTIVE) \
    if ((KATEGORIE) != SPF_WORT_NUR_DIREKTIVE && g->text.größe == (g64)sizeof(WORT) - 1 && \
        memcmp(g->text.daten, WORT, sizeof(WORT) - 1) == 0) return true;
    SPF_SCHLÜSSELWÖRTER(X)
#undef X
    return false;
}

// Beginnt hier eine Deklaration oder Bindung, deren erster Name ein Schlüsselwort ist (`wert | G32`,
// `raus; b |= F()`)? Keine Anweisung mit Schlüsselwort geht so weiter.
static w32
spf_syn_ist_reservierte_deklaration(SPF_syntax_t* syntax)
{
    return spf_syn_ist_reserviert(spf_syn_glied(syntax, 0)) &&
           (spf_syn_ist_deklarations_anfang(syntax) ||
            ((spf_syn_ist(syntax, SPF_GLIED_STRICHPUNKT, 1) || spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, 1)) &&
             spf_syn_ist_mehrfach_bindung(syntax)));
}

// `wert = 5` oder `wert += 5`? `ego` und `umgebung` sind Werte und bleiben der Semantik überlassen.
static w32
spf_syn_ist_reservierte_zuweisung(SPF_syntax_t* syntax)
{
    SPF_glied_t* g = spf_syn_glied(syntax, 1);
    return spf_syn_ist_reserviert(spf_syn_glied(syntax, 0)) &&
           !spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_EGO, 0) &&
           !spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_UMGEBUNG, 0) &&
           g->art >= SPF_GLIED_ZUWEISUNG && g->art <= SPF_GLIED_ZUWEISUNG_DOPPELPUNKT;
}

// `fremd`-Block am Anfang; `fremd | G32` ist dagegen ein (reservierter) Name
static w32
spf_syn_ist_fremd_block(SPF_syntax_t* syntax)
{
    return spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_FREMD, 0) && !spf_syn_ist_reservierte_deklaration(syntax);
}

// Ein Name, der frei im Quelltext steht (Variable, Konstante, Parameter, Routine, Typ, Bindung, Import), darf
// kein Schlüsselwort sein, sonst entscheidet die Stelle, was gemeint ist. Mit '@' geht jedes Wort. Namen, die
// immer hinter '/' stehen (Felder, Methoden, Fälle), sind eindeutig und werden nicht geprüft.
static void
spf_syn_name_prüfen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, const SPF_glied_t* name)
{
    if (!spf_syn_ist_reserviert(name))
    {
        return;
    }

    char meldung[200];
    snprintf(meldung, sizeof(meldung),
        "'%.*s' ist reserviert: als Name hier nur '@%.*s', ohne '@' nur als Feld, Methode oder Fall hinter '/'.",
        (int)name->text.größe, name->text.daten, (int)name->text.größe, name->text.daten);
    char* kopie = (char*)speicher->Anfordern(speicher, (g64)strlen(meldung) + 1);
    strcpy(kopie, meldung);
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text(kopie), SPF_FEHLER_KENNUNG_RESERVIERTER_NAME);
    spf_diagnostik_melden_fehler(speicher, &syntax->diagnostik, name->spanne, fehler);
}

// Endet hier ein Ziel einer Mehrfachbindung (`;`, `=` oder der Anfang von `|`, `|=`, `||=`)?
static w32
spf_syn_ist_ziel_ende(SPF_syntax_t* syntax, g32 k)
{
    return spf_syn_ist(syntax, SPF_GLIED_STRICHPUNKT, k) || spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, k) ||
           spf_syn_ist(syntax, SPF_GLIED_BALKEN, k);
}

// `p/x`, `f[i]`, `*zeiger`: ein Ort, den es schon gibt. Er wird immer zugewiesen, auch unter `|=` und `||=`.
static SYN_bindung_ziel_t*
spf_syn_bindung_ort_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    // 90: Präfix und Postfix, aber kein zweistelliger Operator
    SYN_knoten_t* ort = spf_syn_pratt_ausdruck_einlesen(speicher, syntax, 90);
    SYN_bindung_ziel_t* erg = syn_bindung_ziel(speicher, ort->spanne, bis_text(""), false, SYN_BINDUNG_ZUWEISEN,
        syn_spezifizierung_ungültig(speicher, ort->spanne));
    erg->ort = ort;
    if (spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, 0) && spf_syn_ist(syntax, SPF_GLIED_STRICHPUNKT, 1))
    {
        spf_syn_weiter(syntax, 1); // `p/x =;`
    }
    else if (spf_syn_ist(syntax, SPF_GLIED_BALKEN, 0) && !spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, 1) &&
             !spf_syn_ist(syntax, SPF_GLIED_BALKEN, 1))
    {
        SPF_glied_t* balken = spf_syn_weiter(syntax, 1); // `p/x |;`, `p/x | T`
        spf_diagnostik_melden_fehler_mehrfachbindung(speicher, &syntax->diagnostik,
            spf_spanne_bereich(ort->spanne, balken->spanne),
            bis_text("Ein Feld oder Element lässt sich nicht deklarieren, nur zuweisen; lass das '|' dahinter weg."));
        if (!spf_syn_ist(syntax, SPF_GLIED_STRICHPUNKT, 0))
        {
            spf_syn_spezifizierung_einlesen(speicher, syntax);
        }
    }
    return erg;
}

// `q; r |= F().` Der Operator am Ende gilt für alle Ziele ohne eigene Markierung
static SYN_knoten_t*
spf_syn_mehrfach_bindung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* anfang = spf_syn_glied(syntax, 0);
    BIS_Feld(SYN_bindung_ziel_t*) ziele = bis_feld_zgr(speicher, sizeof(SYN_bindung_ziel_t));
    w32 hat_ort = false;

    for (;;)
    {
        SPF_glied_t* g = spf_syn_glied(syntax, 0);
        if (g->art == SPF_GLIED_RKLAMMER_AUF ||
            (g->art == SPF_GLIED_STERN && !spf_syn_ist_ziel_ende(syntax, 1)) ||
            (g->art == SPF_GLIED_BEZEICHNER &&
             (spf_syn_ist(syntax, SPF_GLIED_PISA, 1) || spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_AUF, 1) ||
              spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_AUF, 1))))
        {
            hat_ort = true;
            bis_feld_zgr_hinzufügen(speicher, &ziele, spf_syn_bindung_ort_einlesen(speicher, syntax));
        }
        else if (g->art == SPF_GLIED_STERN)
        {
            SPF_glied_t* st = spf_syn_weiter(syntax, 1);
            SYN_bindung_ziel_t* z = syn_bindung_ziel(
                speicher, st->spanne, bis_text(""), true, SYN_BINDUNG_ZUWEISEN,
                syn_spezifizierung_ungültig(speicher, st->spanne));
            bis_feld_zgr_hinzufügen(speicher, &ziele, z);
        }
        else if (g->art == SPF_GLIED_BEZEICHNER)
        {
            SPF_glied_t* bez = spf_syn_weiter(syntax, 1);
            spf_syn_name_prüfen(speicher, syntax, bez);
            SPF_spanne_t ende = bez->spanne;
            SYN_knoten_t* spez = syn_spezifizierung_ungültig(speicher, bez->spanne);
            SYN_bindung_art_e art = SYN_BINDUNG_OFFEN;
            if (spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, 0) && spf_syn_ist(syntax, SPF_GLIED_STRICHPUNKT, 1))
            {
                spf_syn_weiter(syntax, 1); // `x =;`
                art = SYN_BINDUNG_ZUWEISEN;
            }
            else if (spf_syn_ist(syntax, SPF_GLIED_BALKEN, 0) && spf_syn_ist(syntax, SPF_GLIED_STRICHPUNKT, 1))
            {
                spf_syn_weiter(syntax, 1); // `y |;`
                art = SYN_BINDUNG_NEU;
            }
            else if (spf_syn_ist(syntax, SPF_GLIED_BALKEN, 0) && !spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, 1) &&
                     !spf_syn_ist(syntax, SPF_GLIED_BALKEN, 1))
            {
                spf_syn_weiter(syntax, 1); // `y | T`
                spez = spf_syn_spezifizierung_einlesen(speicher, syntax);
                ende = spez->spanne;
                art = SYN_BINDUNG_NEU;
            }
            SYN_bindung_ziel_t* z = syn_bindung_ziel(
                speicher, spf_spanne_bereich(bez->spanne, ende), bez->text, false, art, spez);
            bis_feld_zgr_hinzufügen(speicher, &ziele, z);
        }
        else
        {
            break;
        }

        if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
        {
            break;
        }
    }

    SYN_bindung_art_e art_am_ende = SYN_BINDUNG_ZUWEISEN;
    if (spf_syn_passt(syntax, SPF_GLIED_BALKEN))
    {
        art_am_ende = spf_syn_passt(syntax, SPF_GLIED_BALKEN) ? SYN_BINDUNG_AUTOMATISCH : SYN_BINDUNG_NEU;
    }
    SPF_glied_t* gleich = spf_syn_erwarte(speicher, syntax, SPF_GLIED_ZUWEISUNG);
    w32 hat_neues = false;
    for (g32 i = 0; i < bis_feld_anzahl(ziele); ++i)
    {
        SYN_bindung_ziel_t* z = bis_feld_zgr_element(ziele, i);
        if (z->art == SYN_BINDUNG_OFFEN)
        {
            z->art = art_am_ende;
            z->ist_deklaration = art_am_ende != SYN_BINDUNG_ZUWEISEN;
        }
        hat_neues = hat_neues || z->ist_deklaration;
    }
    // Stehen auch Namen unter `||=`, prüft die Semantik, ob einer davon neu ist
    if (gleich != NULL && hat_ort && !hat_neues && art_am_ende != SYN_BINDUNG_ZUWEISEN)
    {
        spf_diagnostik_melden_fehler_mehrfachbindung(speicher, &syntax->diagnostik,
            spf_spanne_bereich(anfang->spanne, gleich->spanne),
            bis_text("Hier wird keine neue Variable eingeführt: Felder und Elemente gibt es schon. "
                     "Zum Zuweisen schreibe '='."));
    }

    SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
    SPF_glied_t* punkt = spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
    SPF_spanne_t ende = punkt != NULL ? punkt->spanne : ausdruck->spanne;

    return syn_anweisung_mehrfach_bindung(
        speicher, spf_spanne_bereich(anfang->spanne, ende), ziele, ausdruck);
}

// Folgt auf die eckige Klammer hier ein '|'? Nur dann ist `name[…]` eine Parameterliste und kein Index.
static w32
spf_syn_ist_parameterliste(SPF_syntax_t* syntax)
{
    if (!spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_AUF, 0))
    {
        return false;
    }
    g32 tiefe = 0;
    for (g32 k = 0; !spf_syn_ist(syntax, SPF_GLIED_ENDE, k); ++k)
    {
        g32 art = spf_syn_glied(syntax, k)->art;
        tiefe += art == SPF_GLIED_EKLAMMER_AUF ? 1 : art == SPF_GLIED_EKLAMMER_ZU ? -1 : 0;
        if (tiefe == 0)
        {
            return spf_syn_ist(syntax, SPF_GLIED_BALKEN, k + 1);
        }
    }
    return false;
}

static w32
spf_syn_ist_basis_konst_typ_name(BIS_text_t name)
{
    return bis_text_ist_gleich(name, bis_text("N8"))  ||
           bis_text_ist_gleich(name, bis_text("N16")) ||
           bis_text_ist_gleich(name, bis_text("N32")) ||
           bis_text_ist_gleich(name, bis_text("N64")) ||
           bis_text_ist_gleich(name, bis_text("G8"))  ||
           bis_text_ist_gleich(name, bis_text("G16")) ||
           bis_text_ist_gleich(name, bis_text("G32")) ||
           bis_text_ist_gleich(name, bis_text("G64")) ||
           bis_text_ist_gleich(name, bis_text("Bool"));
}

static BIS_Feld(SYN_generik_param_t*)
spf_syn_generik_parameter_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    BIS_Feld(SYN_generik_param_t*) erg = bis_feld_zgr(speicher, sizeof(SYN_generik_param_t));
    if (!spf_syn_passt(syntax, SPF_GLIED_EKLAMMER_AUF))
    {
        return erg;
    }

    while (!spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
    {
        SPF_glied_t* name_g = spf_syn_erwarte(speicher, syntax, SPF_GLIED_BEZEICHNER);
        if (name_g == NULL)
        {
            break;
        }
        spf_syn_name_prüfen(speicher, syntax, name_g);

        SPF_spanne_t ende = name_g->spanne;
        w32 ist_konst = false;
        SYN_knoten_t* konst_typ = NULL;
        BIS_Feld(SYN_knoten_t*) schranken = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
        SYN_knoten_t* standard_typ = NULL;

        if (spf_syn_passt(syntax, SPF_GLIED_BALKEN))
        {
            SYN_knoten_t* erste = spf_syn_spezifizierung_einlesen(speicher, syntax);
            ende = erste->spanne;
            if (!spf_syn_ist(syntax, SPF_GLIED_LUND, 0) &&
                erste->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER &&
                bis_feld_anzahl(erste->spezifizierung->bezeichner.typ_argumente) == 0 &&
                spf_syn_ist_basis_konst_typ_name(erste->spezifizierung->bezeichner.name))
            {
                ist_konst = true;
                konst_typ = erste;
            }
            else
            {
                bis_feld_zgr_hinzufügen(speicher, &schranken, erste);
                while (spf_syn_passt(syntax, SPF_GLIED_LUND))
                {
                    SYN_knoten_t* weitere = spf_syn_spezifizierung_einlesen(speicher, syntax);
                    bis_feld_zgr_hinzufügen(speicher, &schranken, weitere);
                    ende = weitere->spanne;
                }
            }
        }

        if (spf_syn_passt(syntax, SPF_GLIED_ZUWEISUNG))
        {
            standard_typ = ist_konst
                ? spf_syn_ausdruck_einlesen(speicher, syntax)
                : spf_syn_spezifizierung_einlesen(speicher, syntax);
            ende = standard_typ->spanne;
        }

        SYN_generik_param_t* gp = syn_generik_param(
            speicher, spf_spanne_bereich(name_g->spanne, ende),
            name_g->text, ist_konst, konst_typ, schranken, standard_typ);
        bis_feld_zgr_hinzufügen(speicher, &erg, gp);

        if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
        {
            break;
        }
    }

    spf_syn_erwarte(speicher, syntax, SPF_GLIED_EKLAMMER_ZU);
    return erg;
}

static void
spf_syn_generik_fehler(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_spanne_t spanne, char* nachricht)
{
    spf_diagnostik_melden_fehler_generik(speicher, &syntax->diagnostik, spanne, bis_text(nachricht));
}

// Neuer Generik-Parameter aus einer `?`-Markierung (k/polymorphism.md): jeder Name wird genau einmal markiert
static SYN_generik_param_t*
spf_syn_markierung_anlegen(
    BIS_speicher_t* speicher,
    SPF_syntax_t* syntax,
    SPF_glied_t* name,
    w32 ist_konst,
    SPF_spanne_t spanne)
{
    if (syntax->markierungen == NULL)
    {
        spf_syn_generik_fehler(speicher, syntax, spanne,
            "'?' steht nur in den Parametern einer Routine, nicht im Rückgabetyp oder an anderen Stellen.");
        return NULL;
    }
    g32 anzahl = bis_feld_anzahl(*syntax->markierungen);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_generik_param_t* gp = bis_feld_zgr_element(*syntax->markierungen, i);
        if (bis_text_ist_gleich(gp->name, name->text))
        {
            spf_syn_generik_fehler(speicher, syntax, spanne,
                "Ein Name wird je Signatur nur einmal mit '?' markiert; die anderen Stellen nennen ihn ohne '?'.");
            return NULL;
        }
    }
    spf_syn_name_prüfen(speicher, syntax, name);
    SYN_generik_param_t* gp = syn_generik_param(
        speicher, spanne, name->text, ist_konst, NULL, bis_feld_zgr(speicher, sizeof(SYN_knoten_t)), NULL);
    // Das Feld hält eine Kopie; weitere Angaben gehören dorthin
    return bis_feld_zgr_hinzufügen(speicher, syntax->markierungen, gp);
}

// `| Vertrag ∧ Vertrag` hinter der bestimmenden Stelle; ohne Parameter (nach einem Fehler) nur überlesen
static void
spf_syn_schranken_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_generik_param_t* gp)
{
    for (;;)
    {
        SYN_knoten_t* schranke = spf_syn_spezifizierung_einlesen(speicher, syntax);
        if (!Spezifizierung_Gültig(schranke))
        {
            break;
        }
        if (gp != NULL)
        {
            bis_feld_zgr_hinzufügen(speicher, &gp->schranken, schranke);
        }
        if (!spf_syn_passt(syntax, SPF_GLIED_LUND))
        {
            break;
        }
    }
}

// `?T | typ` (Typ als Argument) und `?n | G32` (Wert, der beim Erstellen feststeht): beides wird nicht zum
// Parameter der Ausprägung, sondern bindet den Namen an der Stelle `position` des Aufrufs
static void
spf_syn_erstellungszeit_parameter_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, g32 position)
{
    SPF_glied_t* zeichen = spf_syn_weiter(syntax, 1); // '?'
    SPF_glied_t* name = spf_syn_weiter(syntax, 1);
    spf_syn_weiter(syntax, 1); // '|'

    w32 ist_typ = spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_TYP, 0);
    SYN_knoten_t* konst_typ = NULL;
    if (ist_typ)
    {
        spf_syn_weiter(syntax, 1); // 'typ'
    }
    else
    {
        konst_typ = spf_syn_spezifizierung_einlesen(speicher, syntax);
    }

    SYN_generik_param_t* gp = spf_syn_markierung_anlegen(
        speicher, syntax, name, !ist_typ, spf_spanne_bereich(zeichen->spanne, name->spanne));
    if (gp != NULL)
    {
        gp->konst_typ = konst_typ;
        gp->argument_position = position;
    }
    if (spf_syn_passt(syntax, SPF_GLIED_BALKEN))
    {
        if (!ist_typ)
        {
            spf_syn_generik_fehler(speicher, syntax, name->spanne,
                "Eine Schranke gehört zu einem Typ: '?T | typ | Vertrag' oder 'x | ?T | Vertrag'.");
        }
        spf_syn_schranken_einlesen(speicher, syntax, ist_typ ? gp : NULL);
    }
    if (spf_syn_passt(syntax, SPF_GLIED_ZUWEISUNG))
    {
        spf_syn_generik_fehler(speicher, syntax, name->spanne,
            "Ein Parameter, der beim Erstellen feststeht, hat keinen Standardwert.");
        (void)spf_syn_ausdruck_einlesen(speicher, syntax);
    }
}

static void
spf_syn_alte_generik_melden(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_spanne_t spanne)
{
    spf_syn_generik_fehler(speicher, syntax, spanne,
        "Bei Routinen entfällt die Liste [T]: die bestimmende Stelle erhält '?', z. B. (a | *?T), "
        "ein Typ als Argument ist '?T | typ'.");
}

// Eine Routine darf mit `wobei` nur assoziierte Typen einschränken; der Name selbst trägt die Schranke am `?`
static void
spf_syn_routine_wobei_prüfen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_wobei_schranke_t*) wobei)
{
    for (g32 i = 0; i < bis_feld_anzahl(wobei); ++i)
    {
        SYN_wobei_schranke_t* ws = bis_feld_zgr_element(wobei, i);
        if (ws->ziel_spez->art != AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT)
        {
            spf_syn_generik_fehler(speicher, syntax, ws->spanne,
                "'wobei' schränkt bei Routinen nur assoziierte Typen (T/Element) ein; die Schranke von T steht "
                "an der Stelle: ?T | Vertrag.");
        }
    }
}

// `block`: die Parameter `[T]` des `impl` oder `vertrag` rundherum
static void
spf_syn_methode_prüfen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_knoten_t* mitglied)
{
    BIS_feld_t* block = syntax->block_parameter;
    if (mitglied->art == AST_KNOTEN_DEKLARATION_ROUTINE && block != NULL)
    {
        BIS_Feld(SYN_generik_param_t*) eigene = mitglied->deklaration->generik_parameter;
        for (g32 i = 0; i < bis_feld_anzahl(eigene); ++i)
        {
            SYN_generik_param_t* gp = bis_feld_zgr_element(eigene, i);
            for (g32 b = 0; b < bis_feld_anzahl(*block); ++b)
            {
                if (bis_text_ist_gleich(gp->name, ((SYN_generik_param_t*)bis_feld_zgr_element(*block, b))->name))
                {
                    spf_syn_generik_fehler(speicher, syntax, gp->spanne,
                        "Diesen Namen legt schon die Liste [T] des Blocks fest: ohne '?' meint er deren Typ, "
                        "ein eigener Parameter der Methode braucht einen anderen Namen.");
                }
            }
        }
    }
    if (mitglied->art == AST_KNOTEN_DEKLARATION_ROUTINE && mitglied->deklaration->routine.ausdruck != NULL &&
        mitglied->deklaration->routine.ausdruck->ausdruck->routine.prägung_ziel != NULL)
    {
        spf_syn_generik_fehler(speicher, syntax, mitglied->spanne,
            "'Name || #prägen …' steht nur auf der obersten Ebene, nicht in einem 'impl' oder 'vertrag'.");
    }
    if (mitglied->art == AST_KNOTEN_DEKLARATION_ROUTINE && mitglied->deklaration->routine.ausdruck != NULL &&
        syntax->in_vertrag && mitglied->deklaration->routine.ausdruck->ausdruck->routine.anpassen != NULL)
    {
        spf_syn_generik_fehler(speicher, syntax,
            mitglied->deklaration->routine.ausdruck->ausdruck->routine.anpassen->spanne,
            "Die Methode eines Vertrags kann kein '#anpassen' haben: Ein Aufruf über den Vertrag kennt nur dessen "
            "Signatur.");
    }
}

static BIS_Feld(SYN_wobei_schranke_t*)
spf_syn_wobei_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    BIS_Feld(SYN_wobei_schranke_t*) erg = bis_feld_zgr(speicher, sizeof(SYN_wobei_schranke_t));
    if (!spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WOBEI, 0))
    {
        return erg;
    }

    spf_syn_weiter(syntax, 1); // 'wobei'
    while (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 0) &&
           !spf_syn_ist(syntax, SPF_GLIED_PUNKT, 0) &&
           !spf_syn_dateiende(syntax))
    {
        SYN_knoten_t* ziel = spf_syn_spezifizierung_einlesen(speicher, syntax);
        if (!Spezifizierung_Gültig(ziel))
        {
            break;
        }
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_BALKEN);
        BIS_Feld(SYN_knoten_t*) schranken = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
        SPF_spanne_t ende = ziel->spanne;
        for (;;)
        {
            SYN_knoten_t* s = spf_syn_spezifizierung_einlesen(speicher, syntax);
            if (!Spezifizierung_Gültig(s))
            {
                break;
            }
            bis_feld_zgr_hinzufügen(speicher, &schranken, s);
            ende = s->spanne;
            if (!spf_syn_passt(syntax, SPF_GLIED_LUND))
            {
                break;
            }
        }
        SYN_wobei_schranke_t* ws = syn_wobei_schranke(
            speicher, spf_spanne_bereich(ziel->spanne, ende), ziel, schranken);
        bis_feld_zgr_hinzufügen(speicher, &erg, ws);

        if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
        {
            break;
        }
    }
    return erg;
}

static w32
spf_syn_ist_typ_als_klammer(SPF_syntax_t* syntax)
{
    if (!spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_AUF, 0))
    {
        return false;
    }
    g32 tiefe = 0;
    for (g32 k = 0; k < 128; ++k)
    {
        SPF_glied_t* g = spf_syn_glied(syntax, k);
        if (g == NULL || g->art == SPF_GLIED_ENDE) return false;
        if (g->art == SPF_GLIED_RKLAMMER_AUF || g->art == SPF_GLIED_EKLAMMER_AUF) tiefe += 1;
        else if (g->art == SPF_GLIED_RKLAMMER_ZU || g->art == SPF_GLIED_EKLAMMER_ZU)
        {
            tiefe -= 1;
            if (tiefe == 0) return false;
        }
        else if (tiefe == 1 && k > 1 && spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_ALS, k) &&
                 !spf_syn_ist(syntax, SPF_GLIED_PISA, k - 1) &&         // `s/als`
                 !spf_syn_ist(syntax, SPF_GLIED_STRICHPUNKT, k - 1) &&  // `(a | T; als | T)`
                 !spf_syn_ist(syntax, SPF_GLIED_KOMMA, k - 1))
        {
            return true;
        }
    }
    return false;
}

// Beginnt bei `k` ein Routinentyp: `(G32) -> G32`, `(G32; Text)`, `()`? `(G32)` allein ist ein Ausdruck in Klammern.
// Folgt ein Rumpf, ist es eine Routine; mit `vor_block` gehört die `{` nicht dazu (`#wenn T == (G32) -> G32 { … }`)
static w32
spf_syn_ist_routinentyp(SPF_syntax_t* syntax, g32 k, w32 vor_block)
{
    if (!spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_AUF, k))
    {
        return false;
    }
    w32 ist_typ = spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_ZU, k + 1);
    w32 in_parametern = true;
    g32 tiefe = 0;
    for (;; ++k)
    {
        SPF_glied_t* g = spf_syn_glied(syntax, k);
        if (g == NULL || g->art == SPF_GLIED_ENDE)
        {
            return false;
        }
        switch (g->art)
        {
            case SPF_GLIED_GKLAMMER_AUF:
                if (tiefe == 0)
                {
                    return false;
                }
                tiefe += 1;
                break;
            case SPF_GLIED_RKLAMMER_AUF:
            case SPF_GLIED_EKLAMMER_AUF: tiefe += 1; break;
            case SPF_GLIED_RKLAMMER_ZU:
            case SPF_GLIED_EKLAMMER_ZU:
            case SPF_GLIED_GKLAMMER_ZU:
                if (tiefe == 0)
                {
                    return true;
                }
                tiefe -= 1;
                if (tiefe == 0 && in_parametern)
                {
                    in_parametern = false;
                    ist_typ = ist_typ || spf_syn_ist(syntax, SPF_GLIED_PFEIL, k + 1);
                    if (!ist_typ || vor_block)
                    {
                        return ist_typ;
                    }
                }
                break;
            case SPF_GLIED_STRICHPUNKT:
                if (tiefe == 0)
                {
                    return true;
                }
                ist_typ = ist_typ || (tiefe == 1 && in_parametern);
                break;
            case SPF_GLIED_PUNKT:
            case SPF_GLIED_GLEICH:
            case SPF_GLIED_UNGLEICH:
                if (tiefe == 0)
                {
                    return true;
                }
                break;
            default: break;
        }
    }
}

static w32
spf_syn_ist_generik_instanz_klammer(SPF_syntax_t* syntax)
{
    if (!spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_AUF, 0))
    {
        return false;
    }
    // Typ-Praefixe im ersten Argument: [dyn ...], [konst ...], [[]...], [[N]...]
    if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_DYN, 1) ||
        spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_KONST, 1) ||
        spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_AUF, 1))
    {
        return true;
    }

    g32 sterne = 0;
    while (spf_syn_ist(syntax, SPF_GLIED_STERN, 1 + sterne))
    {
        sterne += 1;
    }
    if (spf_syn_ist_routinentyp(syntax, 1 + sterne, false))
    {
        return true;
    }

    g32 tiefe = 0;
    w32 hat_strichpunkt = false;
    w32 startet_mit_stern = sterne > 0;
    for (g32 k = 0; k < 128; ++k)
    {
        SPF_glied_t* g = spf_syn_glied(syntax, k);
        if (g == NULL || g->art == SPF_GLIED_ENDE) return false;
        if (g->art == SPF_GLIED_EKLAMMER_AUF || g->art == SPF_GLIED_RKLAMMER_AUF) tiefe += 1;
        else if (g->art == SPF_GLIED_EKLAMMER_ZU || g->art == SPF_GLIED_RKLAMMER_ZU)
        {
            tiefe -= 1;
            if (tiefe == 0)
            {
                if (hat_strichpunkt) return true;
                if (startet_mit_stern &&
                    (spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_AUF, k + 1) ||
                     spf_syn_ist(syntax, SPF_GLIED_PISA, k + 1)))
                {
                    return true;
                }
                return false;
            }
        }
        else if (tiefe == 1 && g->art == SPF_GLIED_STRICHPUNKT)
        {
            hat_strichpunkt = true;
        }
    }
    return false;
}

static void spf_syn_marke_melden(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_spanne_t spanne, const char* text);
static void spf_syn_marken_verboten(BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_marke_t*) marken);
static void spf_syn_marken_anhängen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_knoten_t* dekl, BIS_Feld(SYN_marke_t*) marken);

static w32 spf_syn_zeile_schon_gemeldet(const SPF_syntax_t* syntax, SPF_spanne_t spanne);

// Nach einem Fehler in einer Mitgliederliste: hinter das nächste '.' oder '{ … }', höchstens vor die schließende '}'
static void
spf_syn_mitglied_überspringen(SPF_syntax_t* syntax)
{
    g32 tiefe = 0;
    while (!spf_syn_dateiende(syntax))
    {
        g32 art = spf_syn_glied(syntax, 0)->art;
        if (art == SPF_GLIED_GKLAMMER_ZU && tiefe == 0)
        {
            return;
        }
        spf_syn_weiter(syntax, 1);
        tiefe += art == SPF_GLIED_GKLAMMER_AUF ? 1 : art == SPF_GLIED_GKLAMMER_ZU ? -1 : 0;
        if (tiefe == 0 && (art == SPF_GLIED_PUNKT || art == SPF_GLIED_GKLAMMER_ZU))
        {
            return;
        }
    }
}

// Eine Zeile, die in die Liste nicht passt: melden, falls das Einlesen es nicht schon tat, und überlesen
static void
spf_syn_mitglied_verwerfen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, g32 anfang_index, g32 meldungen, const char* erlaubt)
{
    SPF_spanne_t anfang = spf_syn_glied(syntax, anfang_index - syntax->glied_index)->spanne;
    if (bis_feld_anzahl(syntax->diagnostik.meldungen) == meldungen && !spf_syn_zeile_schon_gemeldet(syntax, anfang))
    {
        SPF_fehler_t* fehler = spf_fehler(speicher, bis_text((char*)erlaubt), SPF_FEHLER_KENNUNG_GLIED_ERWARTET);
        spf_diagnostik_melden_fehler(speicher, &syntax->diagnostik, anfang, fehler);
    }
    // Ist die Zeile schon bis zu ihrem Ende gelesen, darf die nächste nicht mit verschwinden
    g32 zuletzt = spf_syn_glied(syntax, -1)->art;
    if (syntax->glied_index == anfang_index || (zuletzt != SPF_GLIED_PUNKT && zuletzt != SPF_GLIED_GKLAMMER_ZU))
    {
        spf_syn_mitglied_überspringen(syntax);
    }
}

static SYN_knoten_t*
spf_syn_vertrag_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* anfang = spf_syn_weiter(syntax, 1); // 'vertrag'
    BIS_Feld(SYN_knoten_t*) super_verträge = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    w32 hat_ober = spf_syn_passt(syntax, SPF_GLIED_BALKEN);
    if (!hat_ober && spf_syn_ist(syntax, SPF_GLIED_DOPPELPUNKT, 0))
    {
        // trotzdem als Obervertrag lesen, damit keine Folgefehler entstehen
        SPF_fehler_t* fehler = spf_fehler(speicher,
            bis_text("Ein Obervertrag steht hinter '|', nicht hinter ':': 'vertrag | Ober'."),
            SPF_FEHLER_KENNUNG_GLIED_ERWARTET);
        spf_diagnostik_melden_fehler(speicher, &syntax->diagnostik, spf_syn_weiter(syntax, 1)->spanne, fehler);
        hat_ober = true;
    }
    if (hat_ober)
    {
        for (;;)
        {
            SYN_knoten_t* sv = spf_syn_spezifizierung_einlesen(speicher, syntax);
            if (Spezifizierung_Gültig(sv))
            {
                bis_feld_zgr_hinzufügen(speicher, &super_verträge, sv);
            }
            if (!spf_syn_passt(syntax, SPF_GLIED_LUND))
            {
                break;
            }
        }
    }

    if (spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_AUF) == NULL)
    {
        while (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 0) && !spf_syn_ist(syntax, SPF_GLIED_PUNKT, 0) &&
               !spf_syn_dateiende(syntax))
        {
            spf_syn_weiter(syntax, 1);
        }
        spf_syn_passt(syntax, SPF_GLIED_GKLAMMER_AUF);
    }
    BIS_Feld(SYN_knoten_t*) methoden = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    BIS_Feld(SYN_vertrag_typ_t*) assoz_typen = bis_feld_zgr(speicher, sizeof(SYN_vertrag_typ_t));
    BIS_Feld(SYN_knoten_t*) assoz_konst = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    BIS_Feld(SYN_knoten_t*) annahmen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));

    while (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
    {
        g32 vorher_idx = syntax->glied_index;
        if (spf_syn_listen_lücke(syntax))
        {
            continue;
        }
        BIS_Feld(SYN_marke_t*) marken = spf_syn_marken_einlesen(speicher, syntax);
        if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_ANNAHME))
        {
            spf_syn_marken_verboten(speicher, syntax, marken);
            bis_feld_zgr_hinzufügen(
                speicher, &annahmen, spf_syn_annahme_direktive_einlesen(speicher, syntax, SPF_LISTE_ANWEISUNGEN, true));
            continue;
        }
        if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_EINFÜGEN))
        {
            spf_syn_bedingt_melden(speicher, syntax, spf_syn_glied(syntax, 0)->spanne,
                bis_text("#einfügen steht nicht in einem 'vertrag'."));
            w32 nachlesen = syntax->nachlesen;
            syntax->nachlesen = true;
            spf_syn_einfügen_einlesen(speicher, syntax, SPF_LISTE_IMPL);
            syntax->nachlesen = nachlesen;
            continue;
        }
        // Assoziierter Typ: `Element | typ.` oder `Element | typ | Schranke.`
        if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0) &&
            spf_syn_ist(syntax, SPF_GLIED_BALKEN, 1) &&
            spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_TYP, 2))
        {
            spf_syn_marken_verboten(speicher, syntax, marken);
            SPF_glied_t* ng = spf_syn_weiter(syntax, 1);
            spf_syn_weiter(syntax, 2); // '|' 'typ'
            BIS_Feld(SYN_knoten_t*) schranken = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
            SPF_spanne_t ende = ng->spanne;
            if (spf_syn_passt(syntax, SPF_GLIED_BALKEN))
            {
                for (;;)
                {
                    SYN_knoten_t* sc = spf_syn_spezifizierung_einlesen(speicher, syntax);
                    if (Spezifizierung_Gültig(sc))
                    {
                        bis_feld_zgr_hinzufügen(speicher, &schranken, sc);
                        ende = sc->spanne;
                    }
                    if (!spf_syn_passt(syntax, SPF_GLIED_LUND)) break;
                }
            }
            SPF_glied_t* pkt = spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
            if (pkt != NULL) ende = pkt->spanne;
            else spf_syn_mitglied_überspringen(syntax);
            SYN_vertrag_typ_t* vt = syn_vertrag_typ(speicher, spf_spanne_bereich(ng->spanne, ende), ng->text, schranken);
            bis_feld_zgr_hinzufügen(speicher, &assoz_typen, vt);
            continue;
        }

        g32 meldungen = bis_feld_anzahl(syntax->diagnostik.meldungen);
        SYN_knoten_t* mitglied = spf_syn_mitglied_einlesen(speicher, syntax, true);
        spf_syn_methode_prüfen(speicher, syntax, mitglied);
        spf_syn_marken_anhängen(speicher, syntax, mitglied, marken);
        if (mitglied->art == AST_KNOTEN_DEKLARATION_ROUTINE)
        {
            bis_feld_zgr_hinzufügen(speicher, &methoden, mitglied);
        }
        else if (mitglied->art == AST_KNOTEN_DEKLARATION_VARIABLE)
        {
            bis_feld_zgr_hinzufügen(speicher, &assoz_konst, mitglied);
        }
        else
        {
            spf_syn_mitglied_verwerfen(speicher, syntax, vorher_idx, meldungen,
                "In einem Vertrag stehen nur Methoden, assoziierte Typen ('Name | typ.'), Konstanten ('Name | Typ.') und '#annahme'.");
        }
    }

    SPF_glied_t* zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_ZU);
    SPF_spanne_t ende = zu != NULL ? zu->spanne : spf_syn_glied(syntax, 0)->spanne;
    SYN_knoten_t* erg = syn_ausdruck_vertrag(
        speicher, spf_spanne_bereich(anfang->spanne, ende), super_verträge, methoden, assoz_typen, assoz_konst);
    erg->ausdruck->vertrag.annahmen = annahmen;
    return erg;
}

static SYN_knoten_t*
spf_syn_impl_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* anfang = spf_syn_weiter(syntax, 1); // 'impl'
    BIS_Feld(SYN_generik_param_t*) gparams = spf_syn_generik_parameter_einlesen(speicher, syntax);

    SYN_knoten_t* erste_spez = spf_syn_spezifizierung_einlesen(speicher, syntax);
    SYN_knoten_t* vertrag_spez = NULL;
    SYN_knoten_t* ziel_spez = erste_spez;

    if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_FÜR, 0))
    {
        spf_syn_weiter(syntax, 1); // 'für'
        vertrag_spez = erste_spez;
        ziel_spez = spf_syn_spezifizierung_einlesen(speicher, syntax);
    }

    BIS_Feld(SYN_wobei_schranke_t*) wobei = spf_syn_wobei_einlesen(speicher, syntax);

    spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_AUF);
    BIS_Feld(SYN_knoten_t*) methoden = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    BIS_Feld(SYN_knoten_t*) assoz_typen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    BIS_Feld(SYN_knoten_t*) assoz_konst = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));

    BIS_Feld(SYN_knoten_t*) mitglieder = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    BIS_feld_t* vorher_block = syntax->block_parameter;
    w32 vorher_vertrag = syntax->in_vertrag;
    syntax->block_parameter = &gparams;
    syntax->in_vertrag = vertrag_spez != NULL;
    while (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
    {
        if (!spf_syn_listen_element(speicher, syntax, &mitglieder, SPF_LISTE_IMPL))
        {
            break;
        }
    }
    syntax->in_vertrag = vorher_vertrag;
    syntax->block_parameter = vorher_block;

    SPF_glied_t* zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_ZU);
    SPF_spanne_t ende = zu != NULL ? zu->spanne : spf_syn_glied(syntax, 0)->spanne;
    SYN_knoten_t* dekl = syn_deklaration_impl(
        speicher, spf_spanne_bereich(anfang->spanne, ende),
        vertrag_spez, ziel_spez, methoden, assoz_typen, assoz_konst);
    dekl->deklaration->generik_parameter = gparams;
    dekl->deklaration->wobei_schranken = wobei;
    if (spf_syn_hat_bedingt(mitglieder))
    {
        dekl->deklaration->impl.mitglieder = mitglieder;
        dekl->deklaration->impl.hat_mitglieder = true;
        spf_syn_liste_abschließen(
            speicher, syntax, SPF_LISTE_IMPL, &dekl->deklaration->impl.mitglieder, dekl);
    }
    else
    {
        spf_syn_impl_verteilen(speicher, mitglieder, dekl);
    }
    return syn_anweisung_deklaration(speicher, dekl->spanne, dekl);
}

static w32
spf_syn_ist_routine_spezifizierung(SPF_syntax_t* syntax)
{
    if (!spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_AUF, 0))
    {
        return false;
    }
    g32 tiefe = 0;
    for (g32 k = 0; k < 256; ++k)
    {
        SPF_glied_t* g = spf_syn_glied(syntax, k);
        if (g == NULL || g->art == SPF_GLIED_ENDE)
        {
            return false;
        }
        if (g->art == SPF_GLIED_RKLAMMER_AUF)
        {
            tiefe += 1;
        }
        else if (g->art == SPF_GLIED_RKLAMMER_ZU)
        {
            tiefe -= 1;
            if (tiefe == 0)
            {
                return spf_syn_ist(syntax, SPF_GLIED_PFEIL, k + 1);
            }
        }
        else if (tiefe == 1 && g->art == SPF_GLIED_BALKEN)
        {
            return true;
        }
    }
    return false;
}

SPF_syntax_t*
spf_syntax(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, BIS_Feld(SPF_glied_t*) glieder)
{
    SPF_syntax_t* erg = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, sizeof(SPF_syntax_t));

    erg->glieder = glieder;
    erg->glied_block = glieder.anfang;
    erg->glied_block_ab = 0;
    erg->schöpfer = schöpfer;
    erg->quelle = quelle;
    erg->glied_index = 0;
    erg->rekursion_tiefe = 0;
    erg->tiefe_fehler_gemeldet = false;
    erg->operator_tiefe = 0;
    erg->operator_fehler_gemeldet = false;
    erg->bedingt_tiefe = 0;
    erg->hat_parameter = false;
    erg->hat_programmparameter = false;
    erg->auflösung = NULL;
    erg->nachlesen = false;
    erg->deklaration_als_anweisung = false;
    erg->deklaration_als_mitglied = false;
    erg->in_bedingung = 0;
    erg->fremd_bibliothek = bis_text("");
    erg->fremd_bereich = NULL;
    erg->export_sperre = 0;
    erg->geladene = NULL;
    erg->markierungen = NULL;
    erg->anpassbar = NULL;
    erg->in_vertrag = false;
    erg->block_parameter = NULL;
    erg->einfügung = NULL;
    erg->code = NULL;
    erg->code_tiefe = 0;
    erg->einsätze = NULL;
    erg->einsätze_benutzt = NULL;
    erg->eingesetzt = NULL;
    erg->diagnostik.meldungen = bis_feld_zgr(schöpfer->pspeicher, sizeof(SPF_meldung_t));

    return erg;
}

static w32
spf_syn_tiefe_betreten(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    if (syntax == NULL)
    {
        return false;
    }

    if (syntax->rekursion_tiefe >= SPF_SYNTAX_MAX_TIEFE)
    {
        if (!syntax->tiefe_fehler_gemeldet)
        {
            syntax->tiefe_fehler_gemeldet = true;
            SPF_fehler_t* fehler = spf_fehler(
                speicher,
                bis_text("Maximale Verschachtelungstiefe überschritten."),
                SPF_FEHLER_KENNUNG_UNGÜLTIGER_AUSDRUCK);
            spf_diagnostik_melden_fehler(
                speicher,
                &syntax->diagnostik,
                spf_syn_glied(syntax, 0)->spanne,
                fehler);
        }
        if (!spf_syn_dateiende(syntax))
        {
            spf_syn_weiter(syntax, 1);
        }
        return false;
    }

    syntax->rekursion_tiefe += 1;
    return true;
}

// `konst` gibt es nicht; die Meldung sagt, was stattdessen zu schreiben ist
static void
spf_syn_konst_melden(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher,
        bis_text("'konst' gibt es nicht; schreibe den Typ ohne 'konst'."), SPF_FEHLER_KENNUNG_UNGÜLTIGE_SPEZIFIZIERUNG);
    spf_diagnostik_melden_fehler(speicher, &syntax->diagnostik, spanne, fehler);
}

static void
spf_syn_tiefe_verlassen(SPF_syntax_t* syntax)
{
    if (syntax != NULL && syntax->rekursion_tiefe > 0)
    {
        syntax->rekursion_tiefe -= 1;
    }
}

w32
spf_syn_dateiende(SPF_syntax_t* syntax)
{
    w32 erg = spf_syn_ist(syntax, SPF_GLIED_ENDE, 0);

    return erg;
}

// Wo die mitgelieferte Bibliothek `dateiname` (z. B. »std/ea.sss«) hat, ohne sie zu lesen: neben dem Programm bzw. in ../d
w32
spf_syn_bibliothek_pfad(SPF_schöpfer_t* schöpfer, BIS_text_t dateiname, BIS_text_t* pfad)
{
    char verzeichnis[4096];
    if (bis_bs_pfad_ist_absolut(dateiname) || !bis_bs_programm_verzeichnis(verzeichnis, (g64)sizeof(verzeichnis)))
    {
        return false;
    }

    const char* orte[] = { "", "/../d" };
    for (g32 i = 0; i < 2; ++i)
    {
        char voll[8192];
        int n = snprintf(voll, sizeof(voll), "%s%s/%.*s", verzeichnis, orte[i], (int)dateiname.größe, dateiname.daten);
        if (n <= 0 || n >= (int)sizeof(voll))
        {
            continue;
        }
        BIS_text_t kandidat = spf_modul_pfad_normalisieren(schöpfer->pspeicher, bis_text(voll));
        w32 vorhanden = bis_bs_datei_existiert(&schöpfer->bs, kandidat);
        spf_schöpfer_datei_merken(
            schöpfer, kandidat, vorhanden ? SPF_GELESEN_VORHANDEN : SPF_GELESEN_FEHLT, bis_text(""));
        if (vorhanden)
        {
            *pfad = kandidat;
            return true;
        }
    }
    return false;
}

// Mitgelieferte Bibliothek (z. B. »std/ea.sss«): neben dem Programm bzw. in ../d
w32
spf_syn_aus_bibliothek_einlesen(SPF_schöpfer_t* schöpfer, BIS_text_t dateiname, BIS_datei_t* datei, BIS_text_t* pfad)
{
    char verzeichnis[4096];
    if (bis_bs_pfad_ist_absolut(dateiname) || !bis_bs_programm_verzeichnis(verzeichnis, (g64)sizeof(verzeichnis)))
    {
        return false;
    }

    const char* orte[] = { "", "/../d" };
    for (g32 i = 0; i < 2; ++i)
    {
        char voll[8192];
        int n = snprintf(voll, sizeof(voll), "%s%s/%.*s", verzeichnis, orte[i], (int)dateiname.größe, dateiname.daten);
        if (n <= 0 || n >= (int)sizeof(voll))
        {
            continue;
        }
        BIS_text_t kandidat = spf_modul_pfad_normalisieren(schöpfer->pspeicher, bis_text(voll));
        if (spf_schöpfer_datei_einlesen(schöpfer, schöpfer->pspeicher, kandidat, datei))
        {
            *pfad = kandidat;
            return true;
        }
    }
    return false;
}

// Liegt die Datei in der mitgelieferten Standardbibliothek?
static w32
spf_syn_ist_mitgeliefert(SPF_syntax_t* syntax)
{
    return spf_syn_pfad_ist_mitgeliefert(syntax->quelle);
}

w32
spf_syn_pfad_ist_mitgeliefert(BIS_text_t pfad)
{
    char verzeichnis[4096];
    char quelle[4096];
    char datei[4096];
    int n = snprintf(datei, sizeof(datei), "%.*s", (int)pfad.größe, pfad.daten);
    if (n <= 0 || n >= (int)sizeof(datei)
        || !bis_bs_vollständiger_pfad(datei, quelle, (g64)sizeof(quelle))
        || !bis_bs_programm_verzeichnis(verzeichnis, (g64)sizeof(verzeichnis)))
    {
        return false;
    }

    const char* orte[] = { "/std", "/../d/std" };
    for (g32 i = 0; i < 2; ++i)
    {
        char roh[8192];
        char ort[4096];
        n = snprintf(roh, sizeof(roh), "%s%s", verzeichnis, orte[i]);
        if (n <= 0 || n >= (int)sizeof(roh) || !bis_bs_vollständiger_pfad(roh, ort, (g64)sizeof(ort)))
        {
            continue;
        }

        size_t länge = strlen(ort);
        size_t k = 0;
        for (; k < länge; ++k)
        {
            char x = quelle[k];
            char y = ort[k];
            w32 trenner = bis_bs_pfad_ist_trenner(x) && bis_bs_pfad_ist_trenner(y);
#if defined(_WIN32) || defined(WIN32)
            // Windows unterscheidet bei Pfaden keine Groß- und Kleinschreibung
            x = (x >= 'A' && x <= 'Z') ? (char)(x - 'A' + 'a') : x;
            y = (y >= 'A' && y <= 'Z') ? (char)(y - 'A' + 'a') : y;
#endif
            if (x == '\0' || (x != y && !trenner))
            {
                break;
            }
        }
        if (k == länge && bis_bs_pfad_ist_trenner(quelle[länge]))
        {
            return true;
        }
    }
    return false;
}

BIS_text_t
spf_syn_modulname(BIS_text_t pfad)
{
    if (!spf_syn_pfad_ist_mitgeliefert(pfad))
    {
        return pfad;
    }
    for (g64 i = pfad.größe - 4; i > 0; --i)
    {
        if (memcmp(pfad.daten + i, "std", 3) == 0 && bis_bs_pfad_ist_trenner(pfad.daten[i - 1])
            && bis_bs_pfad_ist_trenner(pfad.daten[i + 3]))
        {
            pfad.daten += i;
            pfad.größe -= i;
            break;
        }
    }
    // Diese Dateien sind nur Teile eines Moduls (k/stdlib.md 1.1)
    if (pfad.größe > 12 && memcmp(pfad.daten + 4, "wieland", 7) == 0 && bis_bs_pfad_ist_trenner(pfad.daten[11]))
    {
        return bis_text("std/wieland.sss");
    }
    if (pfad.größe > 6 && memcmp(pfad.daten + 4, "c_", 2) == 0)
    {
        return bis_text("std/c.sss");
    }
    return pfad;
}

// Steht dieser Quelltext in std/bündel? Dort heißen eingebaute Routinen wie andere anderswo (»Abs«)
static w32
spf_syn_ist_bündelmodul(SPF_syntax_t* syntax)
{
    static const char datei[] = "bündel.sss";
    BIS_text_t pfad = syntax->quelle;
    g64 länge = (g64)sizeof(datei) - 1;
    return pfad.größe > länge && bis_bs_pfad_ist_trenner(pfad.daten[pfad.größe - länge - 1])
        && memcmp(pfad.daten + pfad.größe - länge, datei, (size_t)länge) == 0
        && spf_syn_ist_mitgeliefert(syntax);
}

// Die eingebauten Methoden aus std/bündel, sonst SYN_EINGEBAUT_KEINE
static SYN_eingebaut_e
spf_syn_bündelmethode(BIS_text_t name)
{
    static const char* const bekannt[] = {
        "Alle", "Lade", "LadeTeil", "Speichere", "SpeichereTeil", "Min", "Max", "Abs", "Und", "Oder", "Xoder", "Nicht",
        "AddiereGesättigt", "SubtrahiereGesättigt", "Mittel", "MalHoch", "MalPaare", "Summe", "Kleinste", "Größte",
        "Wähle", "JedeWahr", "EineWahr", "Anzahl", "Erste", "Bits", "Ordne", "VerzahneUnten", "VerzahneOben", "Tafel",
        "Von", "ErweitereUnten", "ErweitereOben", "Verenge", "Umgedeutet", "Zusammen", "UntereHälfte", "ObereHälfte",
        "Kann",
    };
    _Static_assert(sizeof(bekannt) / sizeof(bekannt[0]) ==
        SYN_EINGEBAUT_PROZESSOR_KANN - SYN_EINGEBAUT_BÜNDEL_ALLE + 1, "Namen und SYN_eingebaut_e passen nicht");
    for (g32 i = 0; i < (g32)(sizeof(bekannt) / sizeof(bekannt[0])); ++i)
    {
        if (bis_text_ist_gleich(name, bis_text((char*)bekannt[i])))
        {
            return (SYN_eingebaut_e)(SYN_EINGEBAUT_BÜNDEL_ALLE + i);
        }
    }
    return SYN_EINGEBAUT_KEINE;
}

// `#prozessor /Avx2`: liefert SPF_prozessor_stufe_e, 0 bei einem Fehler
static g32
spf_syn_prozessor_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_spanne_t* spanne)
{
    SPF_glied_t* raute = spf_syn_weiter(syntax, 2);
    *spanne = raute->spanne;
    if (!spf_syn_ist(syntax, SPF_GLIED_PISA, 0) || !spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1))
    {
        spf_diagnostik_melden_fehler_fremd(speicher, &syntax->diagnostik, raute->spanne,
            bis_text("Hinter '#prozessor' steht, was der Prozessor können muss: #prozessor /Avx2."));
        return 0;
    }
    spf_syn_weiter(syntax, 1);
    SPF_glied_t* name = spf_syn_weiter(syntax, 1);
    *spanne = spf_spanne_bereich(raute->spanne, name->spanne);
    if (bis_text_ist_gleich(name->text, bis_text("Avx2")))
    {
        return 1; // SPF_PROZESSOR_AVX2
    }
    spf_diagnostik_melden_fehler_fremd(speicher, &syntax->diagnostik, name->spanne,
        bis_text("Diese Stufe kennt '#prozessor' nicht; es gibt /Avx2."));
    return 0;
}

// `#eingebaut` hinter der Signatur einer Routine ohne Rumpf
static void
spf_syn_eingebaut_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_knoten_t* routine, BIS_Feld(Syn_Ausdruck) namen)
{
    static const char* const bekannt[] = { "Laden", "Speichern", "Addieren", "Tauschen", "TauschenWenn",
                                           "FadenAnlegen", "FadenAbwarten", "FadenLoslösen",
                                           "FaserAnlegen", "FaserNachgeben", "FasernImProgramm", "AdresseWarten", "AdresseWecken", "FaserDienst",
                                           "LeckMelden",
                                           "SpeicherKopieren", "SpeicherVerschieben", "SpeicherSetzen",
                                           "SpeicherVergleichen", "Panik", "PanikEnde", "ProtokollZeile",
                                           "ProgrammArgumente", "StapelLesen",
                                           "BitXoder", "Mische", "Wurzel", "Sin", "Kos", "Tan", "Asin", "Akos", "Atan", "Exp",
                                           "Log", "Log2", "Log10", "Boden", "Decke", "Runde", "Abs", "Atan2", "Potenz",
                                           "Info", "Dahinter", "Umdeuten",
                                           "EigenesModul", "BytesAlsZeiger", "BytesAlsMehrfach", "ZeigerAlsBytes",
                                           "TypGröße", "TypAusrichtung", "SchiebeLinks", "SchiebeRechts", "IstDahinter", "DahinterAls", "WerkbankNeu", "WerkbankZerstören", "WerkbankDatei",
                                           "WerkbankQuelltext", "WerkbankSpeiseEin",
                                           "WerkbankText", "WerkbankZahl", "WerkbankBauen",
                                           "WerkbankEreignisZahl", "WerkbankEreignisText", "WerkbankEreignisSymbol",
                                           "WerkbankDeklarationen", "WerkbankModule",
                                           "WerkbankWurzelknoten", "WerkbankKnotenText", "WerkbankKnotenZahl",
                                           "WerkbankKnotenKinder", "WerkbankKnotenSymbol",
                                           "WerkbankKnotenÄndern", "WerkbankKnotenVerschiebe",
                                           "WerkbankProgrammparameter", "WerkbankCodeKnoten", "WerkbankKnotenCode",
                                           "WerkbankSymbolRumpf", "Abonniere" };
    SPF_glied_t* raute = spf_syn_weiter(syntax, 2);
    const char* meldung = NULL;
    if (!spf_syn_ist_mitgeliefert(syntax))
    {
        meldung = "#eingebaut ist nur in den mitgelieferten Modulen erlaubt.";
    }
    else
    {
        Syn_Ausdruck* name = bis_feld_zgr_element(namen, 0);
        w32 ist_bündel = name != NULL && spf_syn_ist_bündelmodul(syntax);
        if (ist_bündel)
        {
            routine->ausdruck->routine.eingebaut = spf_syn_bündelmethode(name->ausdruck->bezeichner.wert);
        }
        for (g32 i = 0; !ist_bündel && i < (g32)(sizeof(bekannt) / sizeof(bekannt[0])); ++i)
        {
            if (name != NULL && bis_text_ist_gleich(name->ausdruck->bezeichner.wert, bis_text((char*)bekannt[i])))
            {
                routine->ausdruck->routine.eingebaut = SYN_EINGEBAUT_LADEN + i;
            }
        }
        if (routine->ausdruck->routine.eingebaut == SYN_EINGEBAUT_KEINE)
        {
            meldung = "Diese eingebaute Routine kennt der Ersteller nicht.";
        }
    }
    if (meldung != NULL)
    {
        spf_diagnostik_melden_fehler_fremd(speicher, &syntax->diagnostik, raute->spanne, bis_text((char*)meldung));
    }
}

// `schablone #eingebaut`: `Beliebig` (dann liefert sie wahr) sowie `Bündel` und `Maske`
static w32
spf_syn_eingebaute_schablone_einlesen(
    BIS_speicher_t* speicher,
    SPF_syntax_t* syntax,
    BIS_Feld(Syn_Ausdruck) namen,
    SYN_eingebaute_schablone_e* bündel_art)
{
    SPF_glied_t* raute = spf_syn_weiter(syntax, 2);
    Syn_Ausdruck* name = bis_feld_zgr_element(namen, 0);
    const char* meldung = NULL;
    if (!spf_syn_ist_mitgeliefert(syntax))
    {
        meldung = "#eingebaut ist nur in den mitgelieferten Modulen erlaubt.";
    }
    else if (name != NULL && spf_syn_ist_bündelmodul(syntax))
    {
        *bündel_art = bis_text_ist_gleich(name->ausdruck->bezeichner.wert, bis_text("Maske"))
            ? SYN_SCHABLONE_MASKE : SYN_SCHABLONE_BÜNDEL;
        return false;
    }
    else if (name == NULL || !bis_text_ist_gleich(name->ausdruck->bezeichner.wert, bis_text("Beliebig")))
    {
        meldung = "Diese eingebaute Schablone kennt der Ersteller nicht.";
    }
    if (meldung != NULL)
    {
        spf_diagnostik_melden_fehler_fremd(speicher, &syntax->diagnostik, raute->spanne, bis_text((char*)meldung));
    }
    return meldung == NULL;
}

// `Name || fremd »bibliothek« { … }`; `Name || fremd typ.` gehört nicht dazu
static w32
spf_syn_ist_fremd_bereich(SPF_syntax_t* syntax)
{
    return spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0)
        && spf_syn_ist(syntax, SPF_GLIED_BALKEN, 1)
        && spf_syn_ist(syntax, SPF_GLIED_BALKEN, 2)
        && spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_FREMD, 3)
        && !spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_TYP, 4);
}

static void
spf_syn_fremd_anweisung_anfügen(
    BIS_speicher_t* speicher,
    SPF_syntax_t* syntax,
    BIS_Feld(SYN_knoten_t*)* anweisungen,
    SYN_knoten_t* dekl)
{
    SYN_knoten_t* anweisung = syn_anweisung_deklaration(speicher, dekl->spanne, dekl);
    spf_schöpfer_syntax_knoten_erstellt(syntax->schöpfer, syntax->quelle, anweisung);
    bis_feld_zgr_hinzufügen(speicher, anweisungen, anweisung);
}

// INFO: `fremd Bibliothek { Name || (…) -> T = »symbol«. … }` wird in einzelne Routinen-Deklarationen
//       ohne Rumpf aufgelöst, damit alle späteren Stufen sie wie Routinen behandeln.
//       `Name || fremd »bibliothek« { … }` liefert zusätzlich vorab die Deklaration des Bereichs.
static void
spf_syn_fremd_block_einlesen(
    BIS_speicher_t* speicher,
    SPF_syntax_t* syntax,
    BIS_Feld(SYN_knoten_t*)* anweisungen)
{
    SPF_glied_t* bereich_name = NULL;
    if (spf_syn_ist_fremd_bereich(syntax))
    {
        spf_syn_name_prüfen(speicher, syntax, spf_syn_glied(syntax, 0));
        bereich_name = spf_syn_weiter(syntax, 3); // Name '|' '|'
    }

    SPF_glied_t* fremd_wort = spf_syn_weiter(syntax, 1); // 'fremd'
    BIS_text_t bibliothek = bis_text("");
    SYN_knoten_t* bereich = NULL;
    if (bereich_name != NULL)
    {
        SYN_knoten_t* text = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
        if (text->art == AST_KNOTEN_AUSDRUCK_TEXT && text->ausdruck->text.wert.größe > 0)
        {
            bibliothek = bereich_name->text;
            BIS_Feld(Syn_Ausdruck) namen = bis_feld_zgr(speicher, sizeof(Syn_Ausdruck));
            bis_feld_zgr_hinzufügen(
                speicher, &namen, syn_ausdruck_bezeichner(speicher, bereich_name->spanne, bereich_name->text));
            bereich = syn_deklaration_fremd(speicher, AST_KNOTEN_DEKLARATION_BIBLIOTHEK,
                spf_spanne_bereich(bereich_name->spanne, text->spanne), namen);
            bereich->deklaration->fremd_bibliothek = text->ausdruck->text.wert;
            bereich->deklaration->ist_fremd_bereich = true;
        }
    }
    else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0))
    {
        SPF_glied_t* name = spf_syn_weiter(syntax, 1);
        bibliothek = name->text;
        syntax->fremd_bibliothek_spanne = name->spanne;
    }
    if (bibliothek.größe == 0 || !spf_syn_passt(syntax, SPF_GLIED_GKLAMMER_AUF))
    {
        spf_diagnostik_melden_fehler_fremd(speicher, &syntax->diagnostik, fremd_wort->spanne,
            bis_text(bereich_name != NULL
                ? "Erwartet wird 'Name || fremd »bibliothek« { … }'."
                : "Erwartet wird 'fremd Bibliothek { … }'."));
        spf_syn_synchronisieren(syntax);
        return;
    }
    if (bereich != NULL)
    {
        spf_syn_fremd_anweisung_anfügen(speicher, syntax, anweisungen, bereich);
    }

    BIS_text_t vorher_bibliothek = syntax->fremd_bibliothek;
    SYN_knoten_t* vorher_bereich = syntax->fremd_bereich;
    syntax->fremd_bibliothek = bibliothek;
    syntax->fremd_bereich = bereich;
    while (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
    {
        spf_syn_listen_element(speicher, syntax, anweisungen, SPF_LISTE_FREMD);
    }
    syntax->fremd_bibliothek = vorher_bibliothek;
    syntax->fremd_bereich = vorher_bereich;
    if (syntax->nachlesen && spf_syn_hat_bedingt(*anweisungen))
    {
        BIS_Feld(SYN_knoten_t*) flach = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
        spf_syn_bedingt_flachlegen(speicher, NULL, *anweisungen, &flach, false);
        *anweisungen = flach;
    }
    spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_ZU);
}

// Merkt die Datei als eingebunden; `unwahr`, wenn sie es schon war.
// Verglichen wird der vollständige Pfad, damit verschiedene Schreibweisen dieselbe Datei treffen.
static w32
spf_syn_erstmals_geladen(SPF_syntax_t* syntax, BIS_text_t pfad)
{
    BIS_speicher_t* speicher = syntax->schöpfer->pspeicher;
    char roh[4096];
    char voll[4096];
    int n = snprintf(roh, sizeof(roh), "%.*s", (int)pfad.größe, pfad.daten);
    if (n <= 0 || n >= (int)sizeof(roh))
    {
        return true;
    }
    const char* quelle = bis_bs_vollständiger_pfad(roh, voll, (g64)sizeof(voll)) ? voll : roh;

    size_t länge = strlen(quelle);
    char* schlüssel = speicher->Anfordern(speicher, (g64)länge + 1);
    for (size_t i = 0; i <= länge; ++i)
    {
        char z = quelle[i];
#if defined(_WIN32) || defined(WIN32)
        // Windows unterscheidet bei Pfaden keine Groß- und Kleinschreibung
        z = (z >= 'A' && z <= 'Z') ? (char)(z - 'A' + 'a') : z;
        z = (z == '\\') ? '/' : z;
#endif
        schlüssel[i] = z;
    }

    if (bis_tabelle_suchen(syntax->geladene, bis_text(schlüssel)) != NULL)
    {
        return false;
    }
    bis_tabelle_setzen(speicher, syntax->geladene, bis_text(schlüssel), schlüssel);
    return true;
}

// Liest die Datei eines `#lade` ein und hängt ihre Anweisungen an (jede Datei nur einmal)
static void
spf_syn_lade_verarbeiten(SPF_syntax_t* syntax, SYN_knoten_t* knoten, BIS_Feld(SYN_knoten_t*)* anweisungen)
{
    SPF_schöpfer_t* schöpfer = syntax->schöpfer;
    if (spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return;
    }

    BIS_text_t dateiname = knoten->anweisung->lade.dateiname;
    BIS_text_t aufgelöst = bis_text("");

    if (!spf_modul_lade_beginnen(schöpfer, spf_syn_quelle_ursprung(syntax), dateiname, &aufgelöst))
    {
        spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(
            schöpfer->pspeicher, &syntax->diagnostik, knoten->spanne);
        return;
    }

    BIS_datei_t datei = {0};
    BIS_text_t geladener_pfad = aufgelöst;
    w32 gelesen = spf_schöpfer_datei_einlesen(schöpfer, schöpfer->pspeicher, aufgelöst, &datei);
    if (!gelesen && !bis_text_ist_gleich(aufgelöst, dateiname))
    {
        gelesen = spf_schöpfer_datei_einlesen(schöpfer, schöpfer->pspeicher, dateiname, &datei);
        if (gelesen)
        {
            geladener_pfad = spf_modul_pfad_normalisieren(schöpfer->pspeicher, dateiname);
        }
    }

    if (!gelesen)
    {
        gelesen = spf_syn_aus_bibliothek_einlesen(schöpfer, dateiname, &datei, &geladener_pfad);
    }

    if (!gelesen)
    {
        spf_diagnostik_melden_fehler_datei_einlesen(schöpfer->pspeicher, &syntax->diagnostik, dateiname);
        spf_modul_lade_beenden(schöpfer);
        return;
    }

    // Der gefundene Ort kann vom aufgelösten abweichen (Bibliothek): Zyklen daran erkennen
    if (!bis_text_ist_gleich(geladener_pfad, aufgelöst))
    {
        spf_modul_lade_beenden(schöpfer);
        if (spf_modul_stapel_enthält(&schöpfer->module->lade_stapel.basis, geladener_pfad))
        {
            spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(
                schöpfer->pspeicher, &syntax->diagnostik, knoten->spanne);
            return;
        }
        bis_sf_hinzufügen(schöpfer->pspeicher, &schöpfer->module->lade_stapel, geladener_pfad);
    }

    if (spf_syn_pfad_ist_mitgeliefert(geladener_pfad) && !spf_syn_ist_mitgeliefert(syntax))
    {
        BIS_text_t modul = spf_syn_modulname(geladener_pfad);
        BIS_text_t meldung = spf_diagnostik_formatieren(schöpfer->pspeicher,
            "#lade legt eigene Typen an, die nicht zu denen anderer Module passen. "
            "Die Standardbibliothek wird importiert: #import \"%.*s\".", (int)modul.größe, modul.daten);
        spf_diagnostik_melden_warnung(schöpfer->pspeicher, &syntax->diagnostik, knoten->spanne, meldung,
            SPF_FEHLER_KENNUNG_BIBLIOTHEK_GELADEN);
    }

    if (!spf_syn_erstmals_geladen(syntax, geladener_pfad))
    {
        spf_modul_lade_beenden(schöpfer);
        return;
    }
    spf_schöpfer_modul_geladen(schöpfer, dateiname, geladener_pfad, spf_syn_quelle_ursprung(syntax), false);

    SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, geladener_pfad, datei.inhalt);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
    spf_diagnostik_übernehmen(schöpfer->pspeicher, &syntax->diagnostik, &lexer->diagnostik);

    SPF_syntax_t* syn_neu = spf_syntax(schöpfer, geladener_pfad, glieder);
    syn_neu->geladene = syntax->geladene;
    syn_neu->auflösung = syntax->auflösung;
    SYN_asb_t* asb = spf_syn_starten(syn_neu, 0);
    spf_diagnostik_übernehmen(schöpfer->pspeicher, &syntax->diagnostik, &syn_neu->diagnostik);

    g32 anzahl_elemente = bis_feld_anzahl(asb->anweisungen);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SYN_anweisung_t* a = bis_feld_zgr_element(asb->anweisungen, i);
        bis_feld_zgr_hinzufügen(schöpfer->pspeicher, anweisungen, a);
    }

    spf_modul_lade_beenden(schöpfer);
}

static w32 spf_syn_ist_routine_spezifizierung(SPF_syntax_t* syntax);


static void
spf_syn_impl_verteilen(BIS_speicher_t* speicher, BIS_Feld(SYN_knoten_t*) mitglieder, SYN_knoten_t* dekl)
{
    BIS_Feld(SYN_knoten_t*) methoden = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    BIS_Feld(SYN_knoten_t*) typen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    BIS_Feld(SYN_knoten_t*) konstanten = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    for (g32 i = 0; i < bis_feld_anzahl(mitglieder); ++i)
    {
        SYN_knoten_t* m = bis_feld_zgr_element(mitglieder, i);
        if (m->art == AST_KNOTEN_DEKLARATION_ROUTINE)
        {
            bis_feld_zgr_hinzufügen(speicher, &methoden, m);
        }
        else if (m->art == AST_KNOTEN_DEKLARATION_TYP_ALIAS)
        {
            bis_feld_zgr_hinzufügen(speicher, &typen, m);
        }
        else if (m->art == AST_KNOTEN_DEKLARATION_VARIABLE)
        {
            bis_feld_zgr_hinzufügen(speicher, &konstanten, m);
        }
    }
    dekl->deklaration->impl.methoden = methoden;
    dekl->deklaration->impl.assoziierte_typen = typen;
    dekl->deklaration->impl.assoziierte_konstanten = konstanten;
}

// Ein Mitglied eines `impl`; `mitglieder` nimmt Routinen, Typen und Konstanten gemeinsam auf
static w32
spf_syn_impl_mitglied(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* mitglieder,
    BIS_Feld(SYN_marke_t*) marken)
{
    g32 vorher_idx = syntax->glied_index;
    // Assoziierte Typbindung: `Element | typ = g32.` oder `Element || typ = g32.`
    if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0) &&
        spf_syn_ist(syntax, SPF_GLIED_BALKEN, 1) &&
        ((spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_TYP, 2)) ||
         (spf_syn_ist(syntax, SPF_GLIED_BALKEN, 2) && spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_TYP, 3))))
    {
        spf_syn_marken_verboten(speicher, syntax, marken);
        SPF_glied_t* ng = spf_syn_weiter(syntax, 1);
        spf_syn_weiter(syntax, 1); // '|'
        spf_syn_passt(syntax, SPF_GLIED_BALKEN); // optional zweites '|'
        spf_syn_weiter(syntax, 1); // 'typ'
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_ZUWEISUNG);
        SYN_knoten_t* ziel_t = spf_syn_spezifizierung_einlesen(speicher, syntax);
        SPF_glied_t* pkt = spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
        BIS_Feld(Syn_Ausdruck) namen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
        SYN_knoten_t* nk = syn_ausdruck_bezeichner(speicher, ng->spanne, ng->text);
        bis_feld_zgr_hinzufügen(speicher, &namen, nk);
        SPF_spanne_t sp = spf_spanne_bereich(ng->spanne, pkt != NULL ? pkt->spanne : ziel_t->spanne);
        SYN_knoten_t* alias = syn_deklaration_typ_alias(speicher, sp, namen, ziel_t);
        bis_feld_zgr_hinzufügen(speicher, mitglieder, alias);
        return true;
    }

    g32 meldungen = bis_feld_anzahl(syntax->diagnostik.meldungen);
    SYN_knoten_t* mitglied = spf_syn_mitglied_einlesen(speicher, syntax, true);
    spf_syn_methode_prüfen(speicher, syntax, mitglied);
    if (mitglied->art == AST_KNOTEN_DEKLARATION_ROUTINE || mitglied->art == AST_KNOTEN_DEKLARATION_TYP_ALIAS
        || mitglied->art == AST_KNOTEN_DEKLARATION_VARIABLE)
    {
        spf_syn_marken_anhängen(speicher, syntax, mitglied, marken);
        // Die Herkunft sagt, in welcher Methode ein `#wenn` steht
        spf_syn_herkunft_setzen(syntax, mitglied, vorher_idx);
        bis_feld_zgr_hinzufügen(speicher, mitglieder, mitglied);
    }
    else
    {
        spf_syn_mitglied_verwerfen(speicher, syntax, vorher_idx, meldungen,
            "In 'impl' stehen nur Methoden, Typbindungen ('Name | typ = T.') und Konstanten.");
    }
    return true;
}

// `mit name | Typ`, als Feld oder Parameter
static w32
spf_syn_ist_einbettung(SPF_syntax_t* syntax)
{
    return spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_MIT, 0) && !spf_syn_ist(syntax, SPF_GLIED_BALKEN, 1) &&
           !spf_syn_ist(syntax, SPF_GLIED_KOMMA, 1);
}

// Ein Feld einer `schablone` oder `vereinigung`; `unwahr` am Ende der Liste
static w32
spf_syn_schablone_mitglied(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* eigenschaften,
    BIS_Feld(SYN_marke_t*) marken, w32 ist_vereinigung)
{
    g32 anfang_index = syntax->glied_index;
    // `mit basis | Basis.` bettet eine Schablone oder Vereinigung ein; `mit | G32.` ist ein Feld namens »mit«
    SPF_glied_t* mit_wort = spf_syn_ist_einbettung(syntax)
        ? spf_syn_weiter(syntax, 1)
        : NULL;
    g32 meldungen = bis_feld_anzahl(syntax->diagnostik.meldungen);
    SYN_knoten_t* eigenschaft = spf_syn_mitglied_einlesen(speicher, syntax, true);
    if (eigenschaft == NULL || eigenschaft->art == AST_KNOTEN_DEKLARATION_UNGÜLTIG)
    {
        spf_syn_mitglied_verwerfen(speicher, syntax, anfang_index, meldungen,
            ist_vereinigung
                ? "In einer Vereinigung stehen Felder: 'name | Typ.'."
                : "In einer Schablone stehen Felder: 'name | Typ.'.");
        return true;
    }

    if (mit_wort != NULL)
    {
        eigenschaft->deklaration->ist_eingebettet = true;
        if (eigenschaft->art != AST_KNOTEN_DEKLARATION_VARIABLE ||
            bis_feld_anzahl(eigenschaft->deklaration->namen) != 1)
        {
            spf_diagnostik_melden_fehler_mit(
                speicher, &syntax->diagnostik, mit_wort->spanne,
                bis_text("Eine Einbettung hat die Form 'mit name | Typ.'."));
        }
    }

    eigenschaft->deklaration->marken = marken;
    spf_syn_herkunft_setzen(syntax, eigenschaft, anfang_index);
    bis_feld_zgr_hinzufügen(speicher, eigenschaften, eigenschaft);
    return true;
}

// Ein Feld einer Variante mit Feldern; `unwahr` am Ende der Liste
static w32
spf_syn_feld_mitglied(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* felder, BIS_Feld(SYN_marke_t*) marken)
{
    if (spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) || spf_syn_dateiende(syntax))
    {
        return false;
    }
    g32 vorher = syntax->glied_index;
    g32 meldungen = bis_feld_anzahl(syntax->diagnostik.meldungen);
    syntax->deklaration_als_mitglied = true;
    SYN_knoten_t* feld = spf_syn_deklaration_einlesen(speicher, syntax, true);
    if (feld == NULL || feld->art == AST_KNOTEN_DEKLARATION_UNGÜLTIG)
    {
        spf_syn_mitglied_verwerfen(speicher, syntax, vorher, meldungen,
            "Ein Eintrag mit Feldern enthält nur Felder: 'name | Typ.'.");
        return true;
    }
    feld->deklaration->marken = marken;
    bis_feld_zgr_hinzufügen(speicher, felder, feld);
    return true;
}

// Ein Eintrag einer `variante`; `unwahr` am Ende der Liste
static w32
spf_syn_variante_mitglied(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_variante_eintrag_t*)* einträge,
    BIS_Feld(SYN_marke_t*) marken)
{
    if (spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) || spf_syn_dateiende(syntax))
    {
        return false;
    }

    g32 vorher_idx = syntax->glied_index;
    SPF_glied_t* name_g = spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0) ? spf_syn_weiter(syntax, 1) : NULL;
    if (name_g == NULL)
    {
        spf_syn_mitglied_verwerfen(speicher, syntax, vorher_idx, bis_feld_anzahl(syntax->diagnostik.meldungen),
            "In einer Variante stehen Einträge: 'Name.' oder 'Name | Typ.'.");
        return true;
    }

    SYN_variante_eintrag_t* eintrag = syn_variante_eintrag(
        speicher, name_g->spanne, name_g->text, SYN_VARIANTE_EINTRAG_EINHEIT);
    eintrag->marken = marken;
    SPF_spanne_t ende_sp = name_g->spanne;

    if (spf_syn_passt(syntax, SPF_GLIED_BALKEN))
    {
        if (spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 0))
        {
            eintrag->art = SYN_VARIANTE_EINTRAG_FELDER;
            eintrag->felder = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
            spf_syn_weiter(syntax, 1); // '{'
            while (spf_syn_listen_element(speicher, syntax, &eintrag->felder, SPF_LISTE_FELDER))
            {
            }
            SPF_glied_t* fzu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_ZU);
            if (fzu != NULL)
            {
                ende_sp = fzu->spanne;
            }
        }
        else if (spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_AUF, 0) &&
                 !spf_syn_ist_routine_spezifizierung(syntax))
        {
            eintrag->art = SYN_VARIANTE_EINTRAG_TUPEL;
            eintrag->tupel_typen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
            spf_syn_weiter(syntax, 1); // '('
            while (!spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
            {
                SYN_knoten_t* spez = spf_syn_spezifizierung_einlesen(speicher, syntax);
                if (Spezifizierung_Gültig(spez))
                {
                    bis_feld_zgr_hinzufügen(speicher, &eintrag->tupel_typen, spez);
                }
                if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
                {
                    break;
                }
            }
            SPF_glied_t* tzu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_ZU);
            if (tzu != NULL)
            {
                ende_sp = tzu->spanne;
            }
        }
        else
        {
            eintrag->art = SYN_VARIANTE_EINTRAG_EINZEL;
            eintrag->einzel_typ = spf_syn_spezifizierung_einlesen(speicher, syntax);
            ende_sp = eintrag->einzel_typ->spanne;
        }

        if (spf_syn_passt(syntax, SPF_GLIED_ZUWEISUNG))
        {
            // Payload-Standardwerte sind nicht erlaubt (eindeutig fuer Diskriminanten)
            SYN_knoten_t* ungültig_init = spf_syn_ausdruck_einlesen(speicher, syntax);
            eintrag->hat_ungültige_init = true;
            ende_sp = ungültig_init->spanne;
        }
    }
    else if (spf_syn_passt(syntax, SPF_GLIED_ZUWEISUNG))
    {
        eintrag->diskriminante = spf_syn_ausdruck_einlesen(speicher, syntax);
        ende_sp = eintrag->diskriminante->spanne;
    }

    eintrag->spanne = spf_spanne_bereich(name_g->spanne, ende_sp);
    bis_feld_zgr_hinzufügen(speicher, einträge, eintrag);

    // hinter `Name | { … }` darf der Punkt fehlen, wie hinter einem Rumpf
    if (spf_syn_glied(syntax, -1)->art != SPF_GLIED_GKLAMMER_ZU)
    {
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
    }
    else
    {
        spf_syn_passt(syntax, SPF_GLIED_PUNKT);
    }
    return true;
}

// Eine Routine eines `fremd`-Blocks; Bibliothek und Bereich stehen in `syntax`
static w32
spf_syn_fremd_mitglied(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* anweisungen,
    BIS_Feld(SYN_marke_t*) marken)
{
    BIS_text_t bibliothek = syntax->fremd_bibliothek;
    SYN_knoten_t* bereich = syntax->fremd_bereich;
    g32 vorher_index = syntax->glied_index;
    SPF_glied_t* anfang = spf_syn_glied(syntax, 0);
    SYN_knoten_t* dekl = NULL;

    if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0)
    &&  spf_syn_ist(syntax, SPF_GLIED_BALKEN, 1)
    &&  spf_syn_ist(syntax, SPF_GLIED_BALKEN, 2)
    &&  spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_AUF, 3))
    {
        SPF_glied_t* name = spf_syn_weiter(syntax, 3);
        if (bereich == NULL) // im Bereich heißt sie `Bereich/Name`
        {
            spf_syn_name_prüfen(speicher, syntax, name);
        }
        SYN_knoten_t* routine = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
        if (routine->art == AST_KNOTEN_AUSDRUCK_ROUTINE &&
            (routine->ausdruck->routine.rumpf == NULL ||
             routine->ausdruck->routine.rumpf->art == AST_KNOTEN_ANWEISUNG_UNGÜLTIG))
        {
            BIS_text_t symbol = name->text;
            w32 symbol_ausdrücklich = false;
            if (spf_syn_passt(syntax, SPF_GLIED_ZUWEISUNG))
            {
                SYN_knoten_t* text = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
                if (text->art == AST_KNOTEN_AUSDRUCK_TEXT && text->ausdruck->text.wert.größe > 0)
                {
                    symbol = text->ausdruck->text.wert;
                    symbol_ausdrücklich = true;
                }
                else
                {
                    spf_diagnostik_melden_fehler_fremd(speicher, &syntax->diagnostik, text->spanne,
                        bis_text("Nach '=' steht der C-Name als Text, z. B. = »strlen«."));
                }
            }
            const SPF_glied_t* ende = bis_feld_zgr_element(syntax->glieder, syntax->glied_index - 1);
            spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);

            BIS_Feld(Syn_Ausdruck) namen = bis_feld_zgr(speicher, sizeof(Syn_Ausdruck));
            bis_feld_zgr_hinzufügen(speicher, &namen, syn_ausdruck_bezeichner(speicher, name->spanne, name->text));
            dekl = syn_deklaration_routine(
                speicher, spf_spanne_bereich(anfang->spanne, ende->spanne), namen,
                syn_spezifizierung_ungültig(speicher, name->spanne), routine);
            dekl->deklaration->ist_fremd = true;
            dekl->deklaration->fremd_bibliothek = bibliothek;
            dekl->deklaration->fremd_bibliothek_spanne = syntax->fremd_bibliothek_spanne;
            dekl->deklaration->fremd_symbol = symbol;
            dekl->deklaration->fremd_symbol_ausdrücklich = symbol_ausdrücklich;
            dekl->deklaration->ist_fremd_bereich = bereich != NULL;
            dekl->deklaration->fremd_bibliothek_knoten = bereich;
            dekl->deklaration->marken = marken;
        }
    }

    if (dekl == NULL)
    {
        spf_diagnostik_melden_fehler_fremd(speicher, &syntax->diagnostik, anfang->spanne,
            bis_text("In einem fremd-Block stehen nur Routinen ohne Rumpf: 'Name || (…) -> T.'."));
        if (syntax->glied_index == vorher_index)
        {
            spf_syn_weiter(syntax, 1);
        }
        while (!spf_syn_dateiende(syntax) && !spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0)
            && !spf_syn_passt(syntax, SPF_GLIED_PUNKT))
        {
            spf_syn_weiter(syntax, 1);
        }
        return true;
    }

    spf_syn_fremd_anweisung_anfügen(speicher, syntax, anweisungen, dekl);
    return true;
}

static SYN_knoten_t* spf_syn_kompositum_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
#include "spf/syntax_bedingt.c"
#include "spf/syntax_code.c"

// `#erweiterung "name".` am Anfang der Datei. Geladen hat sie schon der Lexer; hat er eine nicht bekommen, ist das
// gemeldet und der Rest der Datei nicht zu verstehen
static void
spf_syn_kopf_einlesen(SPF_syntax_t* syntax)
{
    BIS_speicher_t* speicher = syntax->schöpfer->pspeicher;
    // Eine Datei eines Frontends hat keinen Kopf
    w32 kopf = spf_erweiterung_endung(speicher, syntax->quelle).größe == 0;
    while (kopf && spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_ERWEITERUNG))
    {
        spf_syn_weiter(syntax, 2);
        if (spf_syn_erwarte(speicher, syntax, SPF_GLIED_TEXT) != NULL)
        {
            spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
        }
        else if (spf_syn_passt(syntax, SPF_GLIED_BEZEICHNER))
        {
            spf_syn_passt(syntax, SPF_GLIED_PUNKT); // `#erweiterung name.`: eine Meldung genügt
        }
    }
    if (spf_erweiterung_fehlt(syntax->schöpfer, syntax->quelle))
    {
        spf_diagnostik_meldungen_löschen(&syntax->diagnostik);
        syntax->glied_index = bis_feld_anzahl(syntax->glieder) - 1;
    }
}

SYN_asb_t*
spf_syn_starten(SPF_syntax_t* syntax, g32 index)
{
    SPF_schöpfer_t* schöpfer = syntax->schöpfer;
    SYN_asb_t* erg = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, sizeof(SYN_asb_t));
    *erg = (SYN_asb_t){0};

    erg->dateiname = syntax->quelle;
    erg->anweisungen = bis_feld_zgr(schöpfer->pspeicher, sizeof(SYN_knoten_t));
    if (syntax->geladene == NULL)
    {
        syntax->geladene = bis_tabelle_erstellen(schöpfer->pspeicher);
        bis_tabelle_init(schöpfer->pspeicher, syntax->geladene, 16);
    }
    erg->geladene = syntax->geladene;
    syntax->glied_index = index >= 0 ? index : 0;
    if (spf_schöpfer_syntax_analyse_begonnen(schöpfer, syntax->quelle) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
        spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return erg;
    }

    w32 wurzel_lade_gepusht = spf_modul_wurzel_lade_beginnen(schöpfer, syntax->quelle);
    if (syntax->auflösung == NULL)
    {
        syntax->auflösung = spf_auflösung(schöpfer->pspeicher);
    }
    erg->auflösung = syntax->auflösung;

    // Erst die ganze Datei einlesen, dann `#lade` ausführen; `#wenn` entscheidet erst die Auflösung
    BIS_Feld(SYN_knoten_t*) eingelesen = bis_feld_zgr(schöpfer->pspeicher, sizeof(SYN_knoten_t));
    if (index <= 0)
    {
        spf_syn_kopf_einlesen(syntax);
    }
    for (;;)
    {
        if (spf_syn_dateiende(syntax) || spf_schöpfer_ist_abgebrochen(schöpfer))
        {
            break;
        }

        if (spf_syn_ist_fremd_block(syntax) || spf_syn_ist_fremd_bereich(syntax)
        ||  spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_WENN) || spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_FEHLER)
        ||  spf_syn_ist_parameter_direktive(syntax) || spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_ANNAHME)
        ||  spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_LOKAL) || spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_EINFÜGEN))
        {
            spf_syn_element_einlesen(schöpfer->pspeicher, syntax, &eingelesen, true);
            continue;
        }

        if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_ERWEITERUNG) && schöpfer->wachsende_quelle.größe > 0 &&
            bis_text_ist_gleich(schöpfer->wachsende_quelle, syntax->quelle))
        {
            spf_syn_kopf_einlesen(syntax);
            continue;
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
        spf_syn_herkunft_setzen(syntax, knoten, vorher_index);
        bis_feld_zgr_hinzufügen(schöpfer->pspeicher, &eingelesen, knoten);
    }

    SPF_syntax_t* vorher_meldungen = syntax->auflösung->syntax_für_meldungen;
    syntax->auflösung->syntax_für_meldungen = syntax;
    spf_syn_bedingt_flachlegen(schöpfer->pspeicher, syntax->auflösung, eingelesen, &erg->anweisungen, true);
    syntax->auflösung->syntax_für_meldungen = vorher_meldungen;

    if (wurzel_lade_gepusht)
    {
        spf_modul_lade_beenden(schöpfer);
    }

    spf_schöpfer_syntax_analyse_beendet(schöpfer, syntax->quelle, erg, &syntax->diagnostik);

    // Falls Hooks waehrend Syntaxanalyse neuen Quelltext eingespeist haben
    if (wurzel_lade_gepusht && !spf_schöpfer_ist_abgebrochen(schöpfer) &&
        spf_schöpfer_hat_offene_einspeisungen(schöpfer))
    {
        spf_schöpfer_eingespeiste_quelltexte_verarbeiten(schöpfer, erg, &syntax->diagnostik);
    }

    return erg;
}

// `#marke a, b`, auch über mehrere Zeilen; ohne Marke ein leeres Feld
BIS_Feld(SYN_marke_t *)
spf_syn_marken_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    BIS_Feld(SYN_marke_t*) erg = bis_feld_zgr(speicher, sizeof(SYN_marke_t)); // die Liste kopiert ihre Elemente
    while (spf_syn_ist(syntax, SPF_GLIED_RAUTE, 0) && spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1) &&
           bis_text_ist_gleich(spf_syn_glied(syntax, 1)->text, bis_text(SCHLÜSSELWORT_MARKE)))
    {
        SPF_glied_t* raute = spf_syn_weiter(syntax, 2);
        for (;;)
        {
            if (!spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0))
            {
                spf_syn_marke_melden(speicher, syntax, raute->spanne, "Nach '#marke' steht ein Name.");
                break;
            }
            SPF_glied_t* name = spf_syn_weiter(syntax, 1);
            bis_feld_zgr_hinzufügen(speicher, &erg, syn_marke(speicher, name->spanne, name->text));
            if (!spf_syn_passt(syntax, SPF_GLIED_KOMMA))
            {
                break;
            }
        }
    }
    return erg;
}

static void
spf_syn_marke_melden(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_spanne_t spanne, const char* text)
{
    spf_diagnostik_melden_fehler(speicher, &syntax->diagnostik, spanne,
        spf_fehler(speicher, bis_text((char*)text), SPF_FEHLER_KENNUNG_UNGÜLTIGE_DEKLARATION));
}

// Marken an einer Stelle, an der es keine gibt
static void
spf_syn_marken_verboten(BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_marke_t*) marken)
{
    if (bis_feld_anzahl(marken) > 0)
    {
        SYN_marke_t* erste = bis_feld_zgr_element(marken, 0);
        spf_syn_marke_melden(speicher, syntax, erste->spanne,
            "'#marke' steht nur vor schablone, vereinigung, variante, vertrag, Routinen, Feldern, Einträgen und Parametern; "
            "eine Sprungmarke wird '<name>.' geschrieben.");
    }
}

// Marken an die Deklaration `dekl` hängen
static void
spf_syn_marken_anhängen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_knoten_t* dekl, BIS_Feld(SYN_marke_t*) marken)
{
    if (bis_feld_anzahl(marken) == 0)
    {
        return;
    }
    if (dekl != NULL && dekl->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION &&
        (dekl->art == AST_KNOTEN_DEKLARATION_ROUTINE || dekl->art == AST_KNOTEN_DEKLARATION_SCHABLONE ||
         dekl->art == AST_KNOTEN_DEKLARATION_VEREINIGUNG ||
         dekl->art == AST_KNOTEN_DEKLARATION_VARIANTE || dekl->art == AST_KNOTEN_DEKLARATION_VERTRAG))
    {
        dekl->deklaration->marken = marken;
        return;
    }
    spf_syn_marken_verboten(speicher, syntax, marken);
}

// anweisung {{{
static SYN_knoten_t*
spf_syn_anweisung_einlesen_kern(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
static void
spf_syn_fremd_block_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* anweisungen);
static w32
spf_syn_ist_fremd_bereich(SPF_syntax_t* syntax);
static void spf_syn_element_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* liste, w32 dateiebene);
static SYN_knoten_t* spf_syn_bedingt_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, g32 art, g32 anfang_glieder);
static void spf_syn_fehler_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* liste, g32 art);
static void spf_syn_parameter_melden(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_spanne_t spanne, const char* text);
static void spf_syn_lokal_melden(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_spanne_t spanne, const char* text);
static void spf_syn_parameter_liste_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* liste);
static SYN_knoten_t* spf_syn_import_argumente_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_text_t dateiname);
static SYN_knoten_t* spf_syn_prägen_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_glied_t* raute);
static const SYN_generik_param_t* spf_syn_anpassbar_suchen(const SPF_syntax_t* syntax, const SYN_knoten_t* ziel);
static SYN_knoten_t* spf_syn_anpassung_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, const SYN_generik_param_t* gp, SPF_glied_t* op, SYN_knoten_t** links);

// Folgt hinter `||` eine Routine, ein Typ oder eine Direktive? Alles andere ist eine Konstante.
static w32
spf_syn_ist_typ_form(SPF_syntax_t* syntax)
{
    return spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_AUF, 0)
        || spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_AUF, 0)
        || (spf_syn_ist(syntax, SPF_GLIED_RAUTE, 0)
            && !spf_syn_ist(syntax, SPF_GLIED_AUSRUFEZEICHEN, 1)
            && !spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_EINBETTEN)
            && !spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_EINFÜGEN)
            && !spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_CODE)
            && !spf_syn_ist_lücke(syntax))
        || spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_VARIANTE, 0)
        || spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_VERTRAG, 0)
        || spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_TYP, 0)
        || spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_SCHABLONE, 0)
        || spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_VEREINIGUNG, 0)
        || spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_FREMD, 0);
}

// `Name || Ausdruck.`: der Ausdruck steht in einem »#!«-Knoten und wird bei der Auflösung ausgewertet
static SYN_knoten_t*
spf_syn_konstante_einlesen(
    BIS_speicher_t* speicher,
    SPF_syntax_t* syntax,
    SPF_glied_t* anfang,
    g32 anfang_index,
    BIS_Feld(Syn_Ausdruck) namen)
{
    SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
    w32 ist_code = ausdruck->art == AST_KNOTEN_AUSDRUCK_CODE;
    if (ausdruck->art != AST_KNOTEN_AUSDRUCK_AUSFÜHREN && ausdruck->art != AST_KNOTEN_AUSDRUCK_EINBETTEN)
    {
        ausdruck = syn_ausdruck_ausführen(speicher, ausdruck->spanne, ausdruck);
    }
    if (ist_code) // endet mit '}' wie eine Routine oder Schablone
    {
        spf_syn_passt(syntax, SPF_GLIED_PUNKT);
    }
    else
    {
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
    }

    SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, ausdruck->spanne);
    if (bis_feld_anzahl(namen) != 1)
    {
        spf_syn_bedingt_melden(speicher, syntax, spanne, bis_text("Eine Konstante hat genau einen Namen."));
        return syn_deklaration_ungültig(speicher, spanne);
    }
    SYN_knoten_t* erg = syn_deklaration(speicher, AST_KNOTEN_DEKLARATION_KONSTANTE, spanne, namen,
        syn_spezifizierung_ungültig(speicher, spanne), ausdruck);
    erg->herkunft = syntax;
    erg->glied_anfang = anfang_index;
    erg->glied_ende = syntax->glied_index;
    spf_auflösung_konstante_merken(speicher, syntax, erg);
    return erg;
}

// Beginnt der Pfad bei `umgebung`?
static w32
spf_syn_beginnt_mit_umgebung(const SYN_knoten_t* pfad)
{
    while (pfad->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        pfad = pfad->ausdruck->eigenschaft.basis;
    }
    return !pfad->ausdruck->bezeichner.ist_eskapiert &&
        bis_text_ist_gleich(pfad->ausdruck->bezeichner.wert, bis_text(SCHLÜSSELWORT_UMGEBUNG));
}

// Wert und Rumpf hinter `mit umgebung[/feld] =`
static SYN_knoten_t*
spf_syn_umgebung_ersetzen_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_spanne_t anfang, w32 ist_einzelfeld, BIS_text_t feld_name)
{
    SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
    SYN_knoten_t* rumpf = spf_syn_anweisung_einlesen(speicher, syntax);
    SPF_spanne_t ende = rumpf != NULL ? rumpf->spanne : ausdruck->spanne;
    return syn_anweisung_schiebe_umgebung(
        speicher, spf_spanne_bereich(anfang, ende), ist_einzelfeld, feld_name, ausdruck, rumpf);
}

// `mit pfad.` oder `mit pfad/{a; b}.` — Ziel ist ein Name oder Pfad.
// `mit umgebung = neue { }` und `mit umgebung/feld = wert { }` ersetzen die Umgebung für den Rumpf.
// `mit <ausdruck> { }`, `mit <name> |= <ausdruck> { }` und `mit <name> | <Typ> = <ausdruck> { }` öffnen einen Rahmen.
static SYN_knoten_t*
spf_syn_mit_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* sw = spf_syn_weiter(syntax, 1);

    // 1. Gebundener `mit`-Block: `mit <name> |= <ausdruck> { … }` oder `mit <name> | <Typ> = <ausdruck> { … }`
    if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0) && spf_syn_ist(syntax, SPF_GLIED_BALKEN, 1))
    {
        SPF_glied_t* name_g = spf_syn_weiter(syntax, 1);
        spf_syn_name_prüfen(speicher, syntax, name_g);
        SYN_knoten_t* name = syn_ausdruck_bezeichner(speicher, name_g->spanne, name_g->text);
        name->ausdruck->bezeichner.ist_eskapiert = name_g->ist_eskapiert;

        spf_syn_weiter(syntax, 1); // '|' konsumieren
        SYN_knoten_t* spez = NULL;
        if (!spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, 0))
        {
            spez = spf_syn_spezifizierung_einlesen(speicher, syntax);
        }
        if (spf_syn_erwarte(speicher, syntax, SPF_GLIED_ZUWEISUNG) == NULL)
        {
            while (!spf_syn_dateiende(syntax) &&
                   !spf_syn_ist(syntax, SPF_GLIED_PUNKT, 0) &&
                   !spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 0) &&
                   !spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0))
            {
                spf_syn_weiter(syntax, 1);
            }
            spf_syn_passt(syntax, SPF_GLIED_PUNKT);
            return syn_anweisung_ungültig(speicher, sw->spanne);
        }
        SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
        if (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 0))
        {
            spf_diagnostik_melden_fehler_mit(
                speicher, &syntax->diagnostik, spf_syn_glied(syntax, 0)->spanne,
                bis_text("Ein 'mit'-Block erwartet einen Block '{ ... }'."));
            return syn_anweisung_ungültig(speicher, sw->spanne);
        }
        SYN_knoten_t* rumpf = spf_syn_block_anweisung_einlesen(speicher, syntax);
        SPF_spanne_t ende = rumpf != NULL ? rumpf->spanne : ausdruck->spanne;
        return syn_anweisung_mit_rahmen(
            speicher, spf_spanne_bereich(sw->spanne, ende), name, spez, ausdruck, rumpf);
    }

    // 2. Vorausschau: `mit pfad.`, `mit pfad/{a; b}.` oder `mit umgebung[/feld] = wert { … }`
    w32 ist_pfad_oder_umgebung = false;
    if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0))
    {
        g32 k = 1;
        while (spf_syn_ist(syntax, SPF_GLIED_PISA, k) && spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, k + 1))
        {
            k += 2;
        }
        SPF_glied_t* g0 = spf_syn_glied(syntax, 0);
        w32 beginnt_umgebung = g0 != NULL && !g0->ist_eskapiert &&
            bis_text_ist_gleich(g0->text, bis_text(SCHLÜSSELWORT_UMGEBUNG));
        if (spf_syn_ist(syntax, SPF_GLIED_PUNKT, k) ||
            (spf_syn_ist(syntax, SPF_GLIED_PISA, k) && spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, k + 1)) ||
            (beginnt_umgebung && spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, k)))
        {
            ist_pfad_oder_umgebung = true;
        }
    }

    if (ist_pfad_oder_umgebung)
    {
        BIS_Feld(SYN_knoten_t*) auswahl = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));

        SPF_glied_t* g = spf_syn_erwarte(speicher, syntax, SPF_GLIED_BEZEICHNER);
        if (g == NULL)
        {
            return syn_anweisung_ungültig(speicher, sw->spanne);
        }
        SYN_knoten_t* ziel = syn_ausdruck_bezeichner(speicher, g->spanne, g->text);
        ziel->ausdruck->bezeichner.ist_eskapiert = g->ist_eskapiert;

        while (spf_syn_passt(syntax, SPF_GLIED_PISA))
        {
            if (spf_syn_passt(syntax, SPF_GLIED_GKLAMMER_AUF))
            {
                while (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0))
                {
                    SPF_glied_t* n = spf_syn_weiter(syntax, 1);
                    bis_feld_zgr_hinzufügen(speicher, &auswahl, syn_ausdruck_bezeichner(speicher, n->spanne, n->text));
                    if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
                    {
                        break;
                    }
                }
                if (!spf_syn_passt(syntax, SPF_GLIED_GKLAMMER_ZU) || bis_feld_anzahl(auswahl) == 0)
                {
                    spf_diagnostik_melden_fehler_mit(
                        speicher, &syntax->diagnostik, sw->spanne,
                        bis_text("Die Auswahl hat die Form 'mit pfad/{a; b}.' und nennt mindestens einen Namen."));
                }
                break;
            }

            SPF_glied_t* teil = spf_syn_erwarte(speicher, syntax, SPF_GLIED_BEZEICHNER);
            if (teil == NULL)
            {
                return syn_anweisung_ungültig(speicher, sw->spanne);
            }
            SYN_knoten_t* eig = syn_ausdruck_bezeichner(speicher, teil->spanne, teil->text);
            ziel = syn_ausdruck_eigenschaft(speicher, spf_spanne_bereich(ziel->spanne, teil->spanne), ziel, eig);
        }

        if (spf_syn_beginnt_mit_umgebung(ziel) && bis_feld_anzahl(auswahl) == 0 &&
            spf_syn_passt(syntax, SPF_GLIED_ZUWEISUNG))
        {
            if (ziel->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
            {
                return spf_syn_umgebung_ersetzen_einlesen(speicher, syntax, sw->spanne, false, bis_text(""));
            }
            if (ziel->ausdruck->eigenschaft.basis->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
            {
                spf_diagnostik_melden_fehler_mit(
                    speicher, &syntax->diagnostik, ziel->spanne,
                    bis_text("mit: Ersetzt werden nur 'umgebung' oder ein einzelnes Feld 'umgebung/feld'."));
            }
            return spf_syn_umgebung_ersetzen_einlesen(
                speicher, syntax, sw->spanne, true,
                ziel->ausdruck->eigenschaft.eigenschaft->ausdruck->bezeichner.wert);
        }

        if (!spf_syn_ist(syntax, SPF_GLIED_PUNKT, 0))
        {
            spf_diagnostik_melden_fehler_mit(
                speicher, &syntax->diagnostik, spf_syn_glied(syntax, 0)->spanne,
                bis_text("Hinter 'mit' steht nur ein Name oder Pfad, abgeschlossen mit '.'."));
            while (!spf_syn_dateiende(syntax) &&
                   !spf_syn_ist(syntax, SPF_GLIED_PUNKT, 0) &&
                   !spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0))
            {
                spf_syn_weiter(syntax, 1);
            }
            spf_syn_passt(syntax, SPF_GLIED_PUNKT);
            return syn_anweisung_ungültig(speicher, sw->spanne);
        }

        SPF_glied_t* pkt = spf_syn_weiter(syntax, 1);
        SPF_spanne_t ende = pkt != NULL ? pkt->spanne : ziel->spanne;
        return syn_anweisung_mit(speicher, spf_spanne_bereich(sw->spanne, ende), ziel, auswahl);
    }

    // 3. Anonymer `mit`-Block: `mit <ausdruck> { … }`
    SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
    if (spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 0))
    {
        SYN_knoten_t* rumpf = spf_syn_block_anweisung_einlesen(speicher, syntax);
        SPF_spanne_t ende = rumpf != NULL ? rumpf->spanne : ausdruck->spanne;
        return syn_anweisung_mit_rahmen(
            speicher, spf_spanne_bereich(sw->spanne, ende), NULL, NULL, ausdruck, rumpf);
    }

    if (spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, 0))
    {
        spf_diagnostik_melden_fehler_mit(
            speicher, &syntax->diagnostik, spf_syn_glied(syntax, 0)->spanne,
            bis_text("Ein gebundener 'mit'-Block verwendet '|=' oder '| Typ =' (z. B. 'mit r |= ausdruck { ... }')."));
    }
    else
    {
        spf_diagnostik_melden_fehler_mit(
            speicher, &syntax->diagnostik, spf_syn_glied(syntax, 0)->spanne,
            bis_text("Hinter 'mit' steht ein Name/Pfad mit '.', 'mit umgebung = ... { ... }' oder ein 'mit'-Block 'mit <ausdruck> { ... }'."));
    }
    // Rest der Anweisung überspringen, um Folgefehler zu vermeiden
    while (!spf_syn_dateiende(syntax) &&
           !spf_syn_ist(syntax, SPF_GLIED_PUNKT, 0) &&
           !spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0))
    {
        spf_syn_weiter(syntax, 1);
    }
    spf_syn_passt(syntax, SPF_GLIED_PUNKT);
    return syn_anweisung_ungültig(speicher, sw->spanne);
}

SYN_knoten_t*
spf_syn_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    if (!spf_syn_tiefe_betreten(speicher, syntax))
    {
        return syn_anweisung_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
    }

    SYN_knoten_t* erg = spf_syn_anweisung_einlesen_kern(speicher, syntax);
    spf_syn_tiefe_verlassen(syntax);
    return erg;
}

static SYN_knoten_t*
spf_syn_anweisung_einlesen_kern(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    BIS_Feld(SYN_marke_t*) marken = spf_syn_marken_einlesen(speicher, syntax);

    // Am Ende einer Folge und vor `fremd`, `#wenn` und `#fehler` steht nichts, das eine Marke trägt;
    // was folgt, liest die Folge im nächsten Schritt
    if (bis_feld_anzahl(marken) > 0 &&
        (spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) || spf_syn_dateiende(syntax) ||
         spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_WENN) || spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_FEHLER) ||
         spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_ANNAHME) ||
         spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_EINFÜGEN) ||
         spf_syn_ist_fremd_block(syntax) || spf_syn_ist_fremd_bereich(syntax)))
    {
        spf_syn_marken_verboten(speicher, syntax, marken);
        return syn_anweisung_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
    }

    SYN_knoten_t* anweisung = NULL;
    SPF_glied_t* aktuelles_glied = spf_syn_glied(syntax, 0);

    if (spf_syn_ist(syntax, SPF_GLIED_EIGEN, 0) || spf_syn_ist(syntax, SPF_GLIED_EINSATZ, 0))
    {
        anweisung = aktuelles_glied->art == SPF_GLIED_EIGEN
            ? spf_erweiterung_lesen(syntax, SSS_ORT_ANWEISUNG, NULL)
            : spf_erweiterung_einsatz(syntax, AST_KNOTEN_KATEGORIE_ANWEISUNG);
        if (anweisung != NULL)
        {
            spf_syn_marken_verboten(speicher, syntax, marken);
            spf_syn_passt(syntax, SPF_GLIED_PUNKT);
            return anweisung;
        }
        aktuelles_glied = spf_syn_glied(syntax, 0);
    }

    if (spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 0))
    {
        anweisung = spf_syn_block_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist(syntax, SPF_GLIED_KLEINER, 0))
    {
        anweisung = spf_syn_markierung_anweisung_einlesen(speicher, syntax);
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
    }

    else if (spf_syn_ist_reservierte_deklaration(syntax))
    {
        // Einlesen wie mit einem erlaubten Namen: das meldet ihn verständlich und ohne Folgefehler
        anweisung = spf_syn_ist_mehrfach_bindung(syntax)
            ? spf_syn_mehrfach_bindung_einlesen(speicher, syntax)
            : spf_syn_deklaration_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist_reservierte_zuweisung(syntax))
    {
        // `wert = 5.`: mit '@' wäre es eine Zuweisung
        spf_syn_name_prüfen(speicher, syntax, aktuelles_glied);
        spf_syn_weiter(syntax, 2);
        spf_syn_ausdruck_einlesen(speicher, syntax);
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
        anweisung = syn_anweisung_ungültig(speicher, aktuelles_glied->spanne);
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WENN, 0))
    {
        anweisung = spf_syn_wenn_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_FÜR, 0))
    {
        anweisung = spf_syn_für_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_SOLANGE, 0))
    {
        anweisung = spf_syn_solange_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WEICHE, 0))
    {
        anweisung = spf_syn_weiche_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_FINAL, 0))
    {
        anweisung = spf_syn_final_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_ERGO, 0))
    {
        anweisung = spf_syn_res_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WERT, 0))
    {
        anweisung = spf_syn_wert_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WEITER, 0))
    {
        anweisung = spf_syn_weiter_anweisung_einlesen(speicher, syntax);
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_SPRUNG, 0))
    {
        anweisung = spf_syn_sprung_anweisung_einlesen(speicher, syntax);
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_RAUS, 0))
    {
        anweisung = spf_syn_raus_anweisung_einlesen(speicher, syntax);
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_IMPL, 0))
    {
        anweisung = spf_syn_impl_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_ANNAHME, 0))
    {
        SPF_glied_t* sw = spf_syn_weiter(syntax, 1);
        SYN_knoten_t* bed = spf_syn_ausdruck_einlesen(speicher, syntax);
        SPF_glied_t* pkt = spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
        SPF_spanne_t ende = pkt != NULL ? pkt->spanne : bed->spanne;
        anweisung = syn_anweisung_annahme(speicher, spf_spanne_bereich(sw->spanne, ende), bed);
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_UNERREICHBAR, 0))
    {
        SPF_glied_t* sw = spf_syn_weiter(syntax, 1);
        SPF_glied_t* pkt = spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
        SPF_spanne_t ende = pkt != NULL ? pkt->spanne : sw->spanne;
        anweisung = syn_anweisung_unerreichbar(speicher, spf_spanne_bereich(sw->spanne, ende));
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_MIT, 0))
    {
        anweisung = spf_syn_mit_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist_fremd_block(syntax) || spf_syn_ist_fremd_bereich(syntax))
    {
        spf_diagnostik_melden_fehler_fremd(speicher, &syntax->diagnostik, aktuelles_glied->spanne,
            bis_text("fremd-Blöcke sind nur auf Dateiebene erlaubt."));
        BIS_Feld(SYN_knoten_t*) verworfen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
        spf_syn_fremd_block_einlesen(speicher, syntax, &verworfen);
        anweisung = syn_anweisung_ungültig(speicher, aktuelles_glied->spanne);
    }

    else if (spf_syn_ist_schlüsselwort(syntax, "schiebe_umgebung", 0) &&
             (spf_syn_ist(syntax, SPF_GLIED_PISA, 1) || spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1)))
    {
        // Abgelöst durch `mit umgebung …`; eingelesen wird nur, um Folgefehler zu vermeiden
        SPF_glied_t* sw = spf_syn_weiter(syntax, 1);
        spf_diagnostik_melden_fehler_mit(
            speicher, &syntax->diagnostik, sw->spanne,
            bis_text("'schiebe_umgebung' gibt es nicht mehr; schreibe 'mit umgebung/feld = wert { }' "
                     "oder 'mit umgebung = neue { }'."));
        w32 ist_einzelfeld = false;
        BIS_text_t feld_name = bis_text("");
        if (spf_syn_passt(syntax, SPF_GLIED_PISA))
        {
            ist_einzelfeld = true;
            SPF_glied_t* fg = spf_syn_erwarte(speicher, syntax, SPF_GLIED_BEZEICHNER);
            if (fg != NULL)
            {
                feld_name = fg->text;
            }
            spf_syn_erwarte(speicher, syntax, SPF_GLIED_ZUWEISUNG);
        }
        anweisung = spf_syn_umgebung_ersetzen_einlesen(speicher, syntax, sw->spanne, ist_einzelfeld, feld_name);
    }

    else if (spf_syn_ist_mehrfach_bindung(syntax))
    {
        anweisung = spf_syn_mehrfach_bindung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0) && spf_syn_ist(syntax, SPF_GLIED_BALKEN, 1) &&
             spf_syn_ist(syntax, SPF_GLIED_BALKEN, 2) && spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, 3))
    {
        spf_diagnostik_melden_fehler_mehrfachbindung(speicher, &syntax->diagnostik,
            spf_spanne_bereich(aktuelles_glied->spanne, spf_syn_glied(syntax, 3)->spanne),
            bis_text("'||=' gilt nur für mehrere Ziele (q; r ||= F().). Ein einzelnes deklariert '|=', '=' weist zu."));
        spf_syn_weiter(syntax, 4);
        spf_syn_ausdruck_einlesen(speicher, syntax);
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
        anweisung = syn_anweisung_ungültig(speicher, aktuelles_glied->spanne);
    }

    else if (spf_syn_ist_deklarations_anfang(syntax))
    {
        anweisung = spf_syn_deklaration_anweisung_einlesen(speicher, syntax);
    }

    else if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_WENN) || spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_FEHLER)
             || spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_ANNAHME)
             || spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_EINFÜGEN))
    {
        SPF_spanne_t spanne = spf_syn_glied(syntax, 0)->spanne;
        spf_syn_bedingt_melden(speicher, syntax, spanne, bis_text(
            "#wenn, #annahme, #fehler und #einfügen stehen nur in einer Folge von Anweisungen, z. B. zwischen '{' und '}'."));
        if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_WENN))
        {
            w32 nachlesen = syntax->nachlesen;
            syntax->nachlesen = true;
            spf_syn_bedingt_einlesen(speicher, syntax, false, 2);
            syntax->nachlesen = nachlesen;
        }
        else if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_ANNAHME))
        {
            spf_syn_annahme_direktive_einlesen(speicher, syntax, SPF_LISTE_ANWEISUNGEN, true);
        }
        else if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_EINFÜGEN))
        {
            w32 nachlesen = syntax->nachlesen;
            syntax->nachlesen = true;
            spf_syn_einfügen_einlesen(speicher, syntax, SPF_LISTE_ANWEISUNGEN);
            syntax->nachlesen = nachlesen;
        }
        else
        {
            spf_syn_fehler_einlesen(speicher, syntax, NULL, 0);
        }
        anweisung = syn_anweisung_ungültig(speicher, spanne);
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
                anweisung->anweisung->import.argumente = knoten->ausdruck->import.argumente;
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
                if (spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 0))
                {
                    SYN_knoten_t* argumente = spf_syn_kompositum_ausdruck_einlesen(speicher, syntax);
                    spf_syn_parameter_melden(speicher, syntax, argumente->spanne,
                        "#lade nimmt keine Modulparameter entgegen; einstellen lässt sich ein Modul nur mit "
                        "#import \"…\" { /Name = Wert }.");
                }
                spf_syn_passt(syntax, SPF_GLIED_PUNKT);
                anweisung = syn_anweisung_lade(speicher, knoten->spanne, knoten->ausdruck->text.wert);
            }
        }

        else if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_ERWEITERUNG))
        {
            SPF_spanne_t spanne = spf_syn_glied(syntax, 0)->spanne;
            spf_diagnostik_melden_fehler(speicher, &syntax->diagnostik,
                spf_spanne_bereich(spanne, nächstes_glied->spanne), spf_fehler(speicher,
                    bis_text("#erweiterung steht am Anfang einer SSS-Datei, vor allem anderen."),
                    SPF_FEHLER_KENNUNG_ERWEITERUNG));
            spf_syn_weiter(syntax, 2);
            spf_syn_passt(syntax, SPF_GLIED_TEXT);
            spf_syn_passt(syntax, SPF_GLIED_PUNKT);
            anweisung = syn_anweisung_ungültig(speicher, spanne);
            anweisung->fehler_gemeldet = true;
        }

        else if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_LOKAL))
        {
            spf_syn_lokal_melden(speicher, syntax, spf_syn_weiter(syntax, 2)->spanne,
                "#lokal steht nur auf Dateiebene, vor der ganzen Deklaration (auch vor '#marke').");
            return spf_syn_anweisung_einlesen(speicher, syntax);
        }

        else if (spf_syn_ist_parameter_direktive(syntax))
        {
            SPF_spanne_t spanne = spf_syn_glied(syntax, 0)->spanne;
            spf_syn_parameter_liste_einlesen(speicher, syntax, NULL);
            anweisung = syn_anweisung_ungültig(speicher, spanne);
        }

        else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1)
        &&       bis_text_ist_gleich(nächstes_glied->text, bis_text(SCHLÜSSELWORT_AUSGABE)))
        {
            spf_syn_weiter(syntax, 2);
            SYN_knoten_t* knoten = spf_syn_ausdruck_einlesen(speicher, syntax);
            anweisung = syn_anweisung_ausgabe(speicher, knoten->spanne, knoten);
        }

        else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1)
        &&       (bis_text_ist_gleich(nächstes_glied->text, bis_text("roh_ausgabe"))
        ||        bis_text_ist_gleich(nächstes_glied->text, bis_text("dezimal_bytes"))))
        {
            g32 art = bis_text_ist_gleich(nächstes_glied->text, bis_text("roh_ausgabe"))
                ? SYN_AUSGABE_ROH : SYN_AUSGABE_DEZIMAL_BYTES;
            spf_syn_weiter(syntax, 2);
            SYN_knoten_t* knoten = spf_syn_ausdruck_einlesen(speicher, syntax);
            spf_syn_passt(syntax, SPF_GLIED_PUNKT);
            anweisung = syn_anweisung_ausgabe(speicher, knoten->spanne, knoten);
            anweisung->anweisung->ausgabe.art = art;
        }

        else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1)
        &&       bis_text_ist_gleich(nächstes_glied->text, bis_text(SCHLÜSSELWORT_UMGEBUNG)))
        {
            SPF_glied_t* raute = spf_syn_weiter(syntax, 2); // '#' 'umgebung'
            syntax->deklaration_als_mitglied = true; // `umgebung/name`
            SYN_knoten_t* var_dekl = spf_syn_deklaration_einlesen(speicher, syntax, true);
            if (var_dekl != NULL && var_dekl->art == AST_KNOTEN_DEKLARATION_VARIABLE)
            {
                var_dekl->art = AST_KNOTEN_DEKLARATION_UMGEBUNG_FELD;
                var_dekl->spanne = spf_spanne_bereich(raute->spanne, var_dekl->spanne);
                anweisung = syn_anweisung_deklaration(speicher, var_dekl->spanne, var_dekl);
            }
            else
            {
                anweisung = syn_anweisung_ungültig(speicher, raute->spanne);
            }
        }

        else if (spf_syn_ist(syntax, SPF_GLIED_AUSRUFEZEICHEN, 1))
        {
            SYN_knoten_t* knoten = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
            anweisung = syn_anweisung_ausdruck(speicher, knoten->spanne, knoten);
        }

        else if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1)
        &&       bis_text_ist_gleich(nächstes_glied->text, bis_text(SCHLÜSSELWORT_EINBETTEN)))
        {
            SYN_knoten_t* knoten = spf_syn_ausdruck_einlesen(speicher, syntax);
            spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
            anweisung = syn_anweisung_ausdruck(speicher, knoten->spanne, knoten);
        }

        else if (spf_syn_ist_lücke(syntax) || spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_CODE))
        {
            anweisung = spf_syn_code_anweisung_einlesen(speicher, syntax);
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
            const SYN_generik_param_t* angepasst = spf_syn_anpassbar_suchen(syntax, links);
            SYN_knoten_t* rechts = angepasst != NULL
                ? spf_syn_anpassung_einlesen(speicher, syntax, angepasst, op, &links)
                : spf_syn_ausdruck_einlesen(speicher, syntax);
            spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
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

    spf_syn_marken_anhängen(speicher, syntax,
        anweisung->art == AST_KNOTEN_ANWEISUNG_DEKLARATION ? anweisung->anweisung->deklaration.deklaration : NULL,
        marken);
    spf_schöpfer_syntax_knoten_erstellt(syntax->schöpfer, syntax->quelle, anweisung);

    return anweisung;
}

SYN_knoten_t*
spf_syn_deklaration_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    syntax->deklaration_als_anweisung = true;
    SYN_knoten_t* deklaration = spf_syn_deklaration_einlesen(speicher, syntax, true);
    SYN_knoten_t* erg = syn_anweisung_deklaration(speicher, deklaration->spanne, deklaration);
    return erg;
}

SYN_knoten_t*
spf_syn_block_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* klammer_auf = spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_AUF);

    BIS_Feld(SYN_knoten_t) anweisungen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    while (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
    {
        spf_syn_element_einlesen(speicher, syntax, &anweisungen, false);
    }

    SPF_glied_t* klammer_zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_ZU);
    SPF_spanne_t anfang_spanne = klammer_auf != NULL ? klammer_auf->spanne : spf_spanne();
    SPF_spanne_t ende_spanne = klammer_zu != NULL ? klammer_zu->spanne : spf_syn_glied(syntax, 0)->spanne;

    SYN_knoten_t* erg = syn_anweisung_block(
        speicher,
        spf_spanne_bereich(anfang_spanne, ende_spanne),
        anweisungen);
    if (spf_syn_hat_bedingt(erg->anweisung->block.anweisungen))
    {
        spf_syn_liste_abschließen(
            speicher, syntax, SPF_LISTE_ANWEISUNGEN, &erg->anweisung->block.anweisungen, NULL);
    }

    return erg;
}

SYN_knoten_t*
spf_syn_wenn_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);

    SYN_muster_knoten_t* muster = NULL;
    SYN_knoten_t* bedingung = NULL;
    if (spf_syn_ist_muster_bedingung(syntax))
    {
        muster = spf_syn_muster_einlesen(speicher, syntax);
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_ZUWEISUNG);
        bedingung = spf_syn_ausdruck_einlesen(speicher, syntax);
    }
    else
    {
        bedingung = spf_syn_ausdruck_einlesen(speicher, syntax);
    }
    SYN_knoten_t* rumpf = spf_syn_anweisung_einlesen(speicher, syntax);

    SYN_knoten_t* alternative_anweisung = NULL;
    if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_SONST, 0))
    {
        SPF_glied_t* alternative = spf_syn_weiter(syntax, 1);
        if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WENN, 0))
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
    erg->anweisung->wenn.muster = muster;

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

    SPF_glied_t* größer_als = spf_syn_erwarte(speicher, syntax, SPF_GLIED_GRÖẞER);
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
        spf_syn_name_prüfen(speicher, syntax, spf_syn_glied(syntax, 0));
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

    SYN_muster_knoten_t* muster = NULL;
    SYN_knoten_t* bedingung = NULL;
    if (spf_syn_ist_muster_bedingung(syntax))
    {
        muster = spf_syn_muster_einlesen(speicher, syntax);
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_ZUWEISUNG);
        bedingung = spf_syn_ausdruck_einlesen(speicher, syntax);
    }
    else
    {
        bedingung = spf_syn_ausdruck_einlesen(speicher, syntax);
    }
    SYN_knoten_t* rumpf = spf_syn_anweisung_einlesen(speicher, syntax);

    SYN_knoten_t* erg = syn_anweisung_solange(
        speicher,
        schlüsselwort->spanne,
        bedingung,
        rumpf);
    erg->anweisung->solange.muster = muster;

    return erg;
}

static SYN_knoten_t*
spf_syn_muster_literal_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* g = spf_syn_glied(syntax, 0);
    if (g->art == SPF_GLIED_MINUS &&
        (spf_syn_ist(syntax, SPF_GLIED_GANZZAHL, 1) || spf_syn_ist(syntax, SPF_GLIED_DEZIMALZAHL, 1)))
    {
        SPF_glied_t* op = spf_syn_weiter(syntax, 1);
        SYN_knoten_t* zahl = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
        return syn_ausdruck_unär(speicher, spf_spanne_bereich(op->spanne, zahl->spanne), AST_AUSDRUCK_UNÄR_MINUS, zahl);
    }
    if (g->art == SPF_GLIED_GANZZAHL || g->art == SPF_GLIED_DEZIMALZAHL || g->art == SPF_GLIED_TEXT)
    {
        return spf_syn_basis_ausdruck_einlesen(speicher, syntax);
    }
    if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WAHR, 0) ||
        spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_UNWAHR, 0))
    {
        return spf_syn_basis_ausdruck_einlesen(speicher, syntax);
    }
    if (g->art == SPF_GLIED_BEZEICHNER &&
        spf_syn_ist(syntax, SPF_GLIED_PISA, 1) &&
        spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 2))
    {
        SPF_glied_t* basis = spf_syn_weiter(syntax, 1);
        spf_syn_weiter(syntax, 1); // '/'
        SPF_glied_t* eig = spf_syn_weiter(syntax, 1);
        SYN_knoten_t* b_k = syn_ausdruck_bezeichner(speicher, basis->spanne, basis->text);
        SYN_knoten_t* e_k = syn_ausdruck_bezeichner(speicher, eig->spanne, eig->text);
        return syn_ausdruck_eigenschaft(speicher, spf_spanne_bereich(basis->spanne, eig->spanne), b_k, e_k);
    }
    return NULL;
}

static void
spf_syn_muster_felder_einlesen(
    BIS_speicher_t* speicher,
    SPF_syntax_t* syntax,
    BIS_Feld(SYN_muster_feld_t*)* felder,
    w32* hat_rest,
    SPF_spanne_t* ende_spanne)
{
    spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_AUF);
    while (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
    {
        g32 vorher = syntax->glied_index;
        if (spf_syn_passt(syntax, SPF_GLIED_PUNKT_PUNKT))
        {
            *hat_rest = true;
            spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT);
            break;
        }
        if (spf_syn_passt(syntax, SPF_GLIED_PISA))
        {
            SPF_glied_t* name_g = spf_syn_erwarte(speicher, syntax, SPF_GLIED_BEZEICHNER);
            if (name_g == NULL)
            {
                break;
            }
            SYN_muster_knoten_t* sub = NULL;
            if (spf_syn_passt(syntax, SPF_GLIED_ZUWEISUNG))
            {
                sub = spf_syn_muster_einlesen(speicher, syntax);
            }
            else
            {
                spf_syn_name_prüfen(speicher, syntax, name_g);
                sub = syn_muster_knoten(speicher, SYN_MUSTER_BINDUNG, name_g->spanne);
                sub->bindung.name = name_g->text;
                sub->bindung.ist_eskapiert = name_g->ist_eskapiert;
                sub->bindung.ist_feldname = true;
            }
            SPF_spanne_t fsp = spf_spanne_bereich(name_g->spanne, sub->spanne);
            SYN_muster_feld_t* feld = syn_muster_feld(speicher, fsp, name_g->text, sub);
            bis_feld_zgr_hinzufügen(speicher, felder, feld);
        }
        else
        {
            spf_diagnostik_melden_fehler_glied_erwartet(
                speicher, &syntax->diagnostik, spf_syn_glied(syntax, 0)->spanne, SPF_GLIED_PISA, spf_syn_glied(syntax, 0));
            spf_syn_weiter(syntax, 1);
        }

        if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
        {
            if (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) && syntax->glied_index == vorher)
            {
                spf_syn_weiter(syntax, 1);
            }
            break;
        }
    }
    SPF_glied_t* zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_ZU);
    if (zu != NULL && ende_spanne != NULL)
    {
        *ende_spanne = zu->spanne;
    }
}

static SYN_muster_knoten_t*
spf_syn_muster_basis_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* g = spf_syn_glied(syntax, 0);

    // 1. sonst (Top-Level Auffangmuster)
    if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_SONST, 0))
    {
        SPF_glied_t* sw = spf_syn_weiter(syntax, 1);
        return syn_muster_knoten(speicher, SYN_MUSTER_SONST, sw->spanne);
    }

    // 2. * (verschachtelte Wildcard)
    if (g->art == SPF_GLIED_STERN)
    {
        SPF_glied_t* st = spf_syn_weiter(syntax, 1);
        return syn_muster_knoten(speicher, SYN_MUSTER_PLATZHALTER, st->spanne);
    }

    // 3. Halb-offener Bereich ..b oder ..=b
    if (g->art == SPF_GLIED_PUNKT_PUNKT || g->art == SPF_GLIED_PUNKT_PUNKT_GLEICH)
    {
        w32 inklusiv = (g->art == SPF_GLIED_PUNKT_PUNKT_GLEICH);
        SPF_glied_t* op = spf_syn_weiter(syntax, 1);
        SYN_knoten_t* max = spf_syn_muster_literal_ausdruck_einlesen(speicher, syntax);
        SPF_spanne_t sp = max != NULL ? spf_spanne_bereich(op->spanne, max->spanne) : op->spanne;
        SYN_muster_knoten_t* erg = syn_muster_knoten(speicher, SYN_MUSTER_BEREICH, sp);
        erg->bereich.min = NULL;
        erg->bereich.max = max;
        erg->bereich.inklusiv = inklusiv;
        return erg;
    }

    // 4. Literale (und ggf. Bereich a..b, a..=b, a..)
    if (g->art == SPF_GLIED_GANZZAHL ||
        g->art == SPF_GLIED_DEZIMALZAHL ||
        g->art == SPF_GLIED_TEXT ||
        (g->art == SPF_GLIED_MINUS &&
         (spf_syn_ist(syntax, SPF_GLIED_GANZZAHL, 1) || spf_syn_ist(syntax, SPF_GLIED_DEZIMALZAHL, 1))) ||
        spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WAHR, 0) ||
        spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_UNWAHR, 0))
    {
        SYN_knoten_t* lit = spf_syn_muster_literal_ausdruck_einlesen(speicher, syntax);
        SPF_glied_t* nächste = spf_syn_glied(syntax, 0);
        if (nächste->art == SPF_GLIED_PUNKT_PUNKT || nächste->art == SPF_GLIED_PUNKT_PUNKT_GLEICH)
        {
            w32 inklusiv = (nächste->art == SPF_GLIED_PUNKT_PUNKT_GLEICH);
            SPF_glied_t* op = spf_syn_weiter(syntax, 1);
            SYN_knoten_t* max = NULL;
            SPF_glied_t* danach = spf_syn_glied(syntax, 0);
            if (danach->art == SPF_GLIED_GANZZAHL ||
                danach->art == SPF_GLIED_DEZIMALZAHL ||
                (danach->art == SPF_GLIED_MINUS &&
                 (spf_syn_ist(syntax, SPF_GLIED_GANZZAHL, 1) || spf_syn_ist(syntax, SPF_GLIED_DEZIMALZAHL, 1))) ||
                (danach->art == SPF_GLIED_BEZEICHNER &&
                 spf_syn_ist(syntax, SPF_GLIED_PISA, 1) &&
                 spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 2)))
            {
                max = spf_syn_muster_literal_ausdruck_einlesen(speicher, syntax);
            }
            SPF_spanne_t sp = max != NULL
                ? spf_spanne_bereich(lit->spanne, max->spanne)
                : spf_spanne_bereich(lit->spanne, op->spanne);
            SYN_muster_knoten_t* erg = syn_muster_knoten(speicher, SYN_MUSTER_BEREICH, sp);
            erg->bereich.min = lit;
            erg->bereich.max = max;
            erg->bereich.inklusiv = inklusiv;
            return erg;
        }
        SYN_muster_knoten_t* erg = syn_muster_knoten(speicher, SYN_MUSTER_LITERAL, lit->spanne);
        erg->literal.ausdruck = lit;
        return erg;
    }

    // 5. Kurzform-Variante: /Kreis(r), /Rechteck { /breite; .. }, /Leer
    if (g->art == SPF_GLIED_PISA && spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1))
    {
        SPF_glied_t* schräg = spf_syn_weiter(syntax, 1);
        SPF_glied_t* vname = spf_syn_weiter(syntax, 1);
        SPF_spanne_t ende = vname->spanne;

        SYN_muster_knoten_t* erg = syn_muster_knoten(speicher, SYN_MUSTER_VARIANTE, spf_spanne_bereich(schräg->spanne, ende));
        erg->variante.typ_name = bis_text("");
        erg->variante.variante_name = vname->text;
        erg->variante.ist_kurzform = true;
        erg->variante.positionale = bis_feld_zgr(speicher, sizeof(SYN_muster_knoten_t));
        erg->variante.felder = bis_feld_zgr(speicher, sizeof(SYN_muster_feld_t));

        if (spf_syn_passt(syntax, SPF_GLIED_RKLAMMER_AUF))
        {
            erg->variante.hat_klammern = true;
            while (!spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
            {
                SYN_muster_knoten_t* sub = spf_syn_muster_einlesen(speicher, syntax);
                bis_feld_zgr_hinzufügen(speicher, &erg->variante.positionale, sub);
                if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
                {
                    break;
                }
            }
            SPF_glied_t* zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_ZU);
            if (zu != NULL)
            {
                ende = zu->spanne;
            }
        }
        else if (spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 0))
        {
            erg->variante.hat_felder = true;
            spf_syn_muster_felder_einlesen(speicher, syntax, &erg->variante.felder, &erg->variante.hat_rest, &ende);
        }

        erg->spanne = spf_spanne_bereich(schräg->spanne, ende);
        return erg;
    }

    // 6. Anonymes Schablonen-Muster: { /x = 0; /y; .. }
    if (g->art == SPF_GLIED_GKLAMMER_AUF)
    {
        SPF_spanne_t anfang = g->spanne;
        SPF_spanne_t ende = g->spanne;
        SYN_muster_knoten_t* erg = syn_muster_knoten(speicher, SYN_MUSTER_SCHABLONE, anfang);
        erg->schablone.typ_name = bis_text("");
        erg->schablone.felder = bis_feld_zgr(speicher, sizeof(SYN_muster_feld_t));
        spf_syn_muster_felder_einlesen(speicher, syntax, &erg->schablone.felder, &erg->schablone.hat_rest, &ende);
        erg->spanne = spf_spanne_bereich(anfang, ende);
        return erg;
    }

    // 7. Tupel-Muster: (a; b)
    if (g->art == SPF_GLIED_RKLAMMER_AUF)
    {
        SPF_glied_t* auf = spf_syn_weiter(syntax, 1);
        SYN_muster_knoten_t* erg = syn_muster_knoten(speicher, SYN_MUSTER_TUPEL, auf->spanne);
        erg->sammlung.elemente = bis_feld_zgr(speicher, sizeof(SYN_muster_knoten_t));
        while (!spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
        {
            if (spf_syn_passt(syntax, SPF_GLIED_PUNKT_PUNKT))
            {
                erg->sammlung.hat_rest = true;
                spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT);
                break;
            }
            SYN_muster_knoten_t* sub = spf_syn_muster_einlesen(speicher, syntax);
            bis_feld_zgr_hinzufügen(speicher, &erg->sammlung.elemente, sub);
            if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
            {
                break;
            }
        }
        SPF_glied_t* zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_ZU);
        erg->spanne = spf_spanne_bereich(auf->spanne, zu != NULL ? zu->spanne : auf->spanne);
        return erg;
    }

    // 8. Feld-Muster: [a; b; ..]
    if (g->art == SPF_GLIED_EKLAMMER_AUF)
    {
        SPF_glied_t* auf = spf_syn_weiter(syntax, 1);
        SYN_muster_knoten_t* erg = syn_muster_knoten(speicher, SYN_MUSTER_FELD, auf->spanne);
        erg->sammlung.elemente = bis_feld_zgr(speicher, sizeof(SYN_muster_knoten_t));
        while (!spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
        {
            if (spf_syn_passt(syntax, SPF_GLIED_PUNKT_PUNKT))
            {
                erg->sammlung.hat_rest = true;
                spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT);
                break;
            }
            SYN_muster_knoten_t* sub = spf_syn_muster_einlesen(speicher, syntax);
            bis_feld_zgr_hinzufügen(speicher, &erg->sammlung.elemente, sub);
            if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
            {
                break;
            }
        }
        SPF_glied_t* zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_EKLAMMER_ZU);
        erg->spanne = spf_spanne_bereich(auf->spanne, zu != NULL ? zu->spanne : auf->spanne);
        return erg;
    }

    // 9. Bezeichner: Typ/Variante..., Typ { ... }, oder Bindung
    if (g->art == SPF_GLIED_BEZEICHNER)
    {
        SPF_glied_t* bez = spf_syn_weiter(syntax, 1);

        // 9a. Voll qualifizierte Variante (`Form/Kreis(r)`) oder Bereich ab Typkonstante (`G32/MIN..0`)
        if (spf_syn_ist(syntax, SPF_GLIED_PISA, 0) && spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1))
        {
            spf_syn_weiter(syntax, 1); // '/'
            SPF_glied_t* vname = spf_syn_weiter(syntax, 1);
            SPF_spanne_t ende = vname->spanne;

            if (spf_syn_ist(syntax, SPF_GLIED_PUNKT_PUNKT, 0) || spf_syn_ist(syntax, SPF_GLIED_PUNKT_PUNKT_GLEICH, 0))
            {
                w32 inklusiv = spf_syn_ist(syntax, SPF_GLIED_PUNKT_PUNKT_GLEICH, 0);
                SPF_glied_t* op = spf_syn_weiter(syntax, 1);
                SYN_knoten_t* b_k = syn_ausdruck_bezeichner(speicher, bez->spanne, bez->text);
                SYN_knoten_t* e_k = syn_ausdruck_bezeichner(speicher, vname->spanne, vname->text);
                SYN_knoten_t* lit = syn_ausdruck_eigenschaft(speicher, spf_spanne_bereich(bez->spanne, ende), b_k, e_k);
                SYN_knoten_t* max = NULL;
                SPF_glied_t* danach = spf_syn_glied(syntax, 0);
                if (danach->art == SPF_GLIED_GANZZAHL ||
                    danach->art == SPF_GLIED_DEZIMALZAHL ||
                    (danach->art == SPF_GLIED_MINUS &&
                     (spf_syn_ist(syntax, SPF_GLIED_GANZZAHL, 1) || spf_syn_ist(syntax, SPF_GLIED_DEZIMALZAHL, 1))) ||
                    (danach->art == SPF_GLIED_BEZEICHNER &&
                     spf_syn_ist(syntax, SPF_GLIED_PISA, 1) &&
                     spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 2)))
                {
                    max = spf_syn_muster_literal_ausdruck_einlesen(speicher, syntax);
                }
                SPF_spanne_t sp = max != NULL
                    ? spf_spanne_bereich(lit->spanne, max->spanne)
                    : spf_spanne_bereich(lit->spanne, op->spanne);
                SYN_muster_knoten_t* erg = syn_muster_knoten(speicher, SYN_MUSTER_BEREICH, sp);
                erg->bereich.min = lit;
                erg->bereich.max = max;
                erg->bereich.inklusiv = inklusiv;
                return erg;
            }

            SYN_muster_knoten_t* erg = syn_muster_knoten(speicher, SYN_MUSTER_VARIANTE, spf_spanne_bereich(bez->spanne, ende));
            erg->variante.typ_name = bez->text;
            erg->variante.variante_name = vname->text;
            erg->variante.ist_kurzform = false;
            erg->variante.positionale = bis_feld_zgr(speicher, sizeof(SYN_muster_knoten_t));
            erg->variante.felder = bis_feld_zgr(speicher, sizeof(SYN_muster_feld_t));

            if (spf_syn_passt(syntax, SPF_GLIED_RKLAMMER_AUF))
            {
                erg->variante.hat_klammern = true;
                while (!spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
                {
                    SYN_muster_knoten_t* sub = spf_syn_muster_einlesen(speicher, syntax);
                    bis_feld_zgr_hinzufügen(speicher, &erg->variante.positionale, sub);
                    if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
                    {
                        break;
                    }
                }
                SPF_glied_t* zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_ZU);
                if (zu != NULL)
                {
                    ende = zu->spanne;
                }
            }
            else if (spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 0))
            {
                erg->variante.hat_felder = true;
                spf_syn_muster_felder_einlesen(speicher, syntax, &erg->variante.felder, &erg->variante.hat_rest, &ende);
            }

            erg->spanne = spf_spanne_bereich(bez->spanne, ende);
            return erg;
        }

        // 9b. Benannte Schablone: Vektor { /x = 0; /y; .. }
        if (spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 0))
        {
            SPF_spanne_t ende = bez->spanne;
            SYN_muster_knoten_t* erg = syn_muster_knoten(speicher, SYN_MUSTER_SCHABLONE, bez->spanne);
            erg->schablone.typ_name = bez->text;
            erg->schablone.felder = bis_feld_zgr(speicher, sizeof(SYN_muster_feld_t));
            spf_syn_muster_felder_einlesen(speicher, syntax, &erg->schablone.felder, &erg->schablone.hat_rest, &ende);
            erg->spanne = spf_spanne_bereich(bez->spanne, ende);
            return erg;
        }

        // 9c. Einfache Variablen-Bindung
        spf_syn_name_prüfen(speicher, syntax, bez);
        SYN_muster_knoten_t* erg = syn_muster_knoten(speicher, SYN_MUSTER_BINDUNG, bez->spanne);
        erg->bindung.name = bez->text;
        erg->bindung.ist_eskapiert = bez->ist_eskapiert;
        return erg;
    }

    return syn_muster_knoten(speicher, SYN_MUSTER_UNGÜLTIG, g->spanne);
}

static SYN_muster_knoten_t*
spf_syn_muster_als_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SYN_muster_knoten_t* innen = spf_syn_muster_basis_einlesen(speicher, syntax);
    if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_ALS, 0))
    {
        spf_syn_weiter(syntax, 1);
        SPF_glied_t* name_g = spf_syn_erwarte(speicher, syntax, SPF_GLIED_BEZEICHNER);
        if (name_g != NULL)
        {
            spf_syn_name_prüfen(speicher, syntax, name_g);
            SYN_muster_knoten_t* als = syn_muster_knoten(
                speicher, SYN_MUSTER_ALS, spf_spanne_bereich(innen->spanne, name_g->spanne));
            als->als.innen = innen;
            als->als.name = name_g->text;
            als->als.ist_eskapiert = name_g->ist_eskapiert;
            return als;
        }
    }
    return innen;
}

static SYN_muster_knoten_t*
spf_syn_muster_einlesen_kern(BIS_speicher_t* speicher, SPF_syntax_t* syntax);

SYN_muster_knoten_t*
spf_syn_muster_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    if (!spf_syn_tiefe_betreten(speicher, syntax))
    {
        return syn_muster_knoten(speicher, SYN_MUSTER_UNGÜLTIG, spf_syn_glied(syntax, 0)->spanne);
    }

    SYN_muster_knoten_t* erg = spf_syn_muster_einlesen_kern(speicher, syntax);
    spf_syn_tiefe_verlassen(syntax);
    return erg;
}

static SYN_muster_knoten_t*
spf_syn_muster_einlesen_kern(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SYN_muster_knoten_t* erstes = spf_syn_muster_als_einlesen(speicher, syntax);
    if (!spf_syn_ist(syntax, SPF_GLIED_LODER, 0))
    {
        return erstes;
    }

    SYN_muster_knoten_t* oder = syn_muster_knoten(speicher, SYN_MUSTER_ODER, erstes->spanne);
    oder->oder.alternativen = bis_feld_zgr(speicher, sizeof(SYN_muster_knoten_t));
    oder->oder.gemeinsame_symbole = bis_feld_zgr(speicher, sizeof(SEM_symbol_t*));
    bis_feld_zgr_hinzufügen(speicher, &oder->oder.alternativen, erstes);

    SPF_spanne_t ende = erstes->spanne;
    while (spf_syn_passt(syntax, SPF_GLIED_LODER))
    {
        SYN_muster_knoten_t* nächste = spf_syn_muster_als_einlesen(speicher, syntax);
        bis_feld_zgr_hinzufügen(speicher, &oder->oder.alternativen, nächste);
        ende = nächste->spanne;
    }
    oder->spanne = spf_spanne_bereich(erstes->spanne, ende);

    // Optionales aeussere `als` nach OR-Muster: `1 ∨ 2 als n`
    if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_ALS, 0))
    {
        spf_syn_weiter(syntax, 1);
        SPF_glied_t* name_g = spf_syn_erwarte(speicher, syntax, SPF_GLIED_BEZEICHNER);
        if (name_g != NULL)
        {
            spf_syn_name_prüfen(speicher, syntax, name_g);
            SYN_muster_knoten_t* als = syn_muster_knoten(
                speicher, SYN_MUSTER_ALS, spf_spanne_bereich(oder->spanne, name_g->spanne));
            als->als.innen = oder;
            als->als.name = name_g->text;
            als->als.ist_eskapiert = name_g->ist_eskapiert;
            return als;
        }
    }

    return oder;
}

SYN_knoten_t*
spf_syn_weiche_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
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
            SYN_muster_knoten_t* muster_knoten = spf_syn_muster_einlesen(speicher, syntax);

            SYN_knoten_t* wächter = NULL;
            if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WENN, 0))
            {
                spf_syn_weiter(syntax, 1);
                wächter = spf_syn_ausdruck_einlesen(speicher, syntax);
            }

            spf_syn_erwarte(speicher, syntax, SPF_GLIED_FOLGERUNG);

            SYN_knoten_t* anweisung = spf_syn_anweisung_einlesen(speicher, syntax);

            SYN_muster_t* m = syn_muster(
                speicher,
                spf_spanne_bereich(muster_knoten->spanne, anweisung->spanne),
                muster_knoten, wächter, anweisung);
            bis_feld_zgr_hinzufügen(speicher, &muster, m);

            spf_syn_passt(syntax, SPF_GLIED_PUNKT);

            if (syntax->glied_index == vorher_index)
            {
                spf_syn_weiter(syntax, 1);
                break;
            }
        }

        SPF_glied_t* zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_ZU);
        if (zu != NULL)
        {
            letzte_spanne = zu->spanne;
        }
    }

    return syn_ausdruck_weiche(
        speicher,
        spf_spanne_bereich(schlüsselwort->spanne, letzte_spanne),
        ausdruck, muster);
}

// Ein Arm `=> weiche …` ist in einem Ausdruck selbst ein Wert; eingelesen wurde er als Anweisung (sss-g623)
static void
spf_syn_weiche_arme_als_werte(BIS_speicher_t* speicher, BIS_Feld(SYN_muster_t*) muster)
{
    g32 anzahl = bis_feld_anzahl(muster);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_muster_t* arm = bis_feld_zgr_element(muster, i);
        SYN_knoten_t* anweisung = arm->anweisung;
        if (anweisung == NULL || anweisung->art != AST_KNOTEN_ANWEISUNG_WEICHE)
        {
            continue;
        }
        BIS_Feld(SYN_muster_t*) innen = anweisung->anweisung->weiche.muster;
        spf_syn_weiche_arme_als_werte(speicher, innen);
        SYN_knoten_t* wert = syn_ausdruck_weiche(
            speicher, anweisung->spanne, anweisung->anweisung->weiche.ausdruck, innen);
        arm->anweisung = syn_anweisung_ausdruck(speicher, anweisung->spanne, wert);
    }
}

SYN_knoten_t*
spf_syn_weiche_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SYN_knoten_t* w = spf_syn_weiche_ausdruck_einlesen(speicher, syntax);
    return syn_anweisung_weiche(
        speicher,
        w->spanne,
        w->ausdruck->weiche.ausdruck,
        w->ausdruck->weiche.muster);
}

SYN_knoten_t*
spf_syn_wert_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);
    SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
    SPF_glied_t* punkt = spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
    SPF_spanne_t ende = punkt != NULL ? punkt->spanne : ausdruck->spanne;
    return syn_anweisung_wert(speicher, spf_spanne_bereich(schlüsselwort->spanne, ende), ausdruck);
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
    BIS_Feld(SYN_ergo_eintrag_t*) einträge = bis_feld_zgr(speicher, sizeof(SYN_ergo_eintrag_t));
    SPF_spanne_t ende = schlüsselwort->spanne;
    SYN_knoten_t* einzel_ausdruck = syn_ausdruck_ungültig(speicher, schlüsselwort->spanne);

    if (!spf_syn_ist(syntax, SPF_GLIED_PUNKT, 0) &&
        !spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) &&
        !spf_syn_dateiende(syntax))
    {
        for (;;)
        {
            if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0) &&
                spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, 1))
            {
                SPF_glied_t* name_g = spf_syn_weiter(syntax, 1);
                spf_syn_weiter(syntax, 1); // '='
                SYN_knoten_t* wert = spf_syn_ausdruck_einlesen(speicher, syntax);
                SPF_spanne_t sp = spf_spanne_bereich(name_g->spanne, wert->spanne);
                SYN_ergo_eintrag_t* e = syn_ergo_eintrag(speicher, sp, name_g->text, true, wert);
                bis_feld_zgr_hinzufügen(speicher, &einträge, e);
                ende = wert->spanne;
            }
            else
            {
                SYN_knoten_t* wert = spf_syn_ausdruck_einlesen(speicher, syntax);
                SYN_ergo_eintrag_t* e = syn_ergo_eintrag(speicher, wert->spanne, bis_text(""), false, wert);
                bis_feld_zgr_hinzufügen(speicher, &einträge, e);
                ende = wert->spanne;
            }

            if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
            {
                break;
            }
        }
    }

    if (syntax->anpassbar != NULL && bis_feld_anzahl(einträge) == 0)
    {
        // `#anpassen` nimmt an: ein leerer Text ist keine Ablehnung
        bis_feld_zgr_hinzufügen(speicher, &einträge, syn_ergo_eintrag(speicher, schlüsselwort->spanne, bis_text(""),
            false, syn_ausdruck_text(speicher, schlüsselwort->spanne, bis_text(""))));
    }
    if (bis_feld_anzahl(einträge) == 1)
    {
        SYN_ergo_eintrag_t* e0 = bis_feld_zgr_element(einträge, 0);
        if (e0 != NULL && !e0->ist_benamt)
        {
            einzel_ausdruck = e0->ausdruck;
        }
    }

    SYN_knoten_t* erg = syn_anweisung_res(
        speicher,
        spf_spanne_bereich(schlüsselwort->spanne, ende),
        einzel_ausdruck);
    erg->anweisung->res.einträge = einträge;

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
// Mitglied einer impl, Schablone, eines Vertrags oder einer Variante: `#export` gilt dort nicht
static SYN_knoten_t*
spf_syn_mitglied_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, w32 mit_abschluss)
{
    syntax->export_sperre += 1;
    syntax->deklaration_als_mitglied = true;
    SYN_knoten_t* erg = spf_syn_deklaration_einlesen(speicher, syntax, mit_abschluss);
    syntax->export_sperre -= 1;
    return erg;
}

SYN_knoten_t*
spf_syn_deklaration_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, w32 mit_abschluss)
{
    SPF_glied_t* anfang = spf_syn_glied(syntax, 0);
    g32 anfang_index = syntax->glied_index;
    // Nur eine Deklaration als Anweisung kann eine Konstante sein (kein Mitglied, kein Parameter)
    w32 ist_anweisung = syntax->deklaration_als_anweisung;
    syntax->deklaration_als_anweisung = false;
    w32 ist_mitglied = syntax->deklaration_als_mitglied;
    syntax->deklaration_als_mitglied = false;
    BIS_Feld(Syn_Ausdruck) namen = bis_feld_zgr(speicher, sizeof(Syn_Ausdruck));
    BIS_Feld(SYN_generik_param_t*) gparams = bis_feld_zgr(speicher, sizeof(SYN_generik_param_t));

    // @INFO: namen einer deklaration einlesen
    for (;;)
    {
        SPF_glied_t* g = spf_syn_glied(syntax, 0);
        if (g->art != SPF_GLIED_BEZEICHNER)
        {
            break;
        }
        spf_syn_weiter(syntax, 1);
        Syn_Ausdruck* ausdruck = syn_ausdruck_bezeichner(speicher, g->spanne, g->text);
        ausdruck->ausdruck->bezeichner.ist_eskapiert = g->ist_eskapiert;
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

    // Optionale Generik-Parameter direkt am Deklarationsnamen: `Liste[T] || schablone`, `Option[T] || variante`
    if (anzahl_namen == 1 && spf_syn_ist_parameterliste(syntax))
    {
        gparams = spf_syn_generik_parameter_einlesen(speicher, syntax);
    }

    if (!spf_syn_passt(syntax, SPF_GLIED_BALKEN))
    {
        return syn_deklaration_ungültig(speicher, anfang->spanne);
    }
    // Erst jetzt steht fest, dass es eine Deklaration ist
    for (g32 i = 0; !ist_mitglied && i < anzahl_namen; ++i)
    {
        SYN_knoten_t* name = bis_feld_zgr_element(namen, i);
        // `ego` benennt auch den Empfänger mit ausdrücklichem Typ: `(ego | *Datei)`
        if (!mit_abschluss && bis_text_ist_gleich(name->ausdruck->bezeichner.wert, bis_text(SCHLÜSSELWORT_EGO)))
        {
            continue;
        }
        SPF_glied_t glied = {
            .art = SPF_GLIED_BEZEICHNER,
            .spanne = name->spanne,
            .text = name->ausdruck->bezeichner.wert,
            .ist_eskapiert = name->ausdruck->bezeichner.ist_eskapiert,
        };
        spf_syn_name_prüfen(speicher, syntax, &glied);
    }
    // `..T` (nur ohne Abschluss, also für Parameter): variable Argumentzahl, Typ `[]T`
    SPF_glied_t* punkte = (!mit_abschluss && spf_syn_ist(syntax, SPF_GLIED_PUNKT_PUNKT, 0))
        ? spf_syn_weiter(syntax, 1)
        : NULL;
    SYN_knoten_t* spezifizierung = NULL;
    if (punkte != NULL && spf_syn_ist(syntax, SPF_GLIED_PUNKT, 0))
    {
        // `name | ...`: variable Argumentzahl einer fremden C-Routine, ohne Typ
        SPF_glied_t* dritter = spf_syn_weiter(syntax, 1);
        spezifizierung = syn_spezifizierung_ungültig(speicher, spf_spanne_bereich(punkte->spanne, dritter->spanne));
        spezifizierung->spezifizierung->ist_c_variadisch = true;
        punkte = NULL;
    }
    else
    {
        spezifizierung = spf_syn_spezifizierung_einlesen(speicher, syntax);
    }
    if (punkte != NULL && Spezifizierung_Gültig(spezifizierung))
    {
        SPF_spanne_t sp = spf_spanne_bereich(punkte->spanne, spezifizierung->spanne);
        spezifizierung = syn_spezifizierung_feld(
            speicher, sp, spezifizierung, syn_ausdruck_ungültig(speicher, sp));
        spezifizierung->spezifizierung->ist_variadisch = true;
    }
    if (spf_syn_passt(syntax, SPF_GLIED_ZUWEISUNG))
    {
        SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
        if (mit_abschluss)
        {
            spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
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
        // Alte Schreibweise `Tausche || [T](…)`: einlesen, damit die Meldung an der Liste steht
        if (spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_AUF, 0))
        {
            gparams = spf_syn_generik_parameter_einlesen(speicher, syntax);
        }

        if (ist_anweisung && !spf_syn_ist_typ_form(syntax))
        {
            return spf_syn_konstante_einlesen(speicher, syntax, anfang, anfang_index, namen);
        }

        if (spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_AUF, 0))
        {
            g32 vor_klammer = syntax->glied_index;
            SYN_knoten_t* knoten = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            // `(1 + 2) * 3` ist ein Wert, keine Routine
            if (ist_anweisung && knoten->art != AST_KNOTEN_AUSDRUCK_ROUTINE && knoten->art != AST_KNOTEN_AUSDRUCK_VARIANTE)
            {
                syntax->glied_index = vor_klammer;
                return spf_syn_konstante_einlesen(speicher, syntax, anfang, anfang_index, namen);
            }
            if (knoten->art == AST_KNOTEN_AUSDRUCK_ROUTINE)
            {
                SYN_ausdruck_t* ausdruck = knoten->ausdruck;
                if (bis_feld_anzahl(gparams) > 0)
                {
                    spf_syn_alte_generik_melden(speicher, syntax, anfang->spanne);
                }
                if (ausdruck->routine.einfang != NULL)
                {
                    spf_diagnostik_melden_fehler_routinenwert(
                        speicher, &syntax->diagnostik, ausdruck->routine.einfang->spanne,
                        bis_text("Nur eine Closure fängt mit 'mit (…)' etwas ein, eine benannte Routine nicht."));
                    ausdruck->routine.einfang = NULL;
                }
                gparams = ausdruck->routine.generik_parameter;
                spf_syn_routine_wobei_prüfen(speicher, syntax, ausdruck->routine.wobei_schranken);
                if (ausdruck->routine.rumpf == NULL || ausdruck->routine.rumpf->art == AST_KNOTEN_ANWEISUNG_UNGÜLTIG)
                {
                    if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_EINGEBAUT))
                    {
                        spf_syn_eingebaut_einlesen(speicher, syntax, knoten, namen);
                    }
                    spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
                }

                SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, knoten->spanne);
                SYN_knoten_t* erg = syn_deklaration_routine(
                    speicher,
                    spanne,
                    namen,
                    spezifizierung,
                    knoten);
                erg->deklaration->generik_parameter = gparams;
                erg->deklaration->wobei_schranken = ausdruck->routine.wobei_schranken;

                return erg;
            }
            else if (knoten->art == AST_KNOTEN_AUSDRUCK_VARIANTE)
            {
                SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, knoten->spanne);
                SYN_knoten_t* erg = syn_deklaration_variante(
                    speicher,
                    spanne,
                    namen,
                    knoten);
                erg->deklaration->generik_parameter = gparams;

                return erg;
            }
            else
            {
                return syn_deklaration_ungültig(speicher, knoten->spanne);
            }
        }
        else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_VARIANTE, 0))
        {
            SYN_knoten_t* ausdruck = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            if (ausdruck == NULL || ausdruck->art != AST_KNOTEN_AUSDRUCK_VARIANTE)
            {
                SPF_spanne_t spanne = ausdruck != NULL ? ausdruck->spanne : anfang->spanne;
                spf_diagnostik_melden_fehler_ungültiger_ausdruck(speicher, &syntax->diagnostik, spanne, ausdruck);
                return syn_deklaration_ungültig(speicher, spanne);
            }
            SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, ausdruck->spanne);
            SYN_knoten_t* erg = syn_deklaration_variante(
                speicher,
                spanne,
                namen,
                ausdruck);
            erg->deklaration->generik_parameter = gparams;

            return erg;
        }
        else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_VERTRAG, 0))
        {
            BIS_feld_t* vorher_block = syntax->block_parameter;
            w32 vorher_vertrag = syntax->in_vertrag;
            syntax->block_parameter = &gparams;
            syntax->in_vertrag = true;
            SYN_knoten_t* ausdruck = spf_syn_vertrag_ausdruck_einlesen(speicher, syntax);
            syntax->in_vertrag = vorher_vertrag;
            syntax->block_parameter = vorher_block;
            SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, ausdruck->spanne);
            SYN_knoten_t* erg = syn_deklaration_vertrag(speicher, spanne, namen, ausdruck);
            erg->deklaration->generik_parameter = gparams;
            return erg;
        }
        else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_TYP, 0))
        {
            spf_syn_weiter(syntax, 1); // 'typ'
            spf_syn_erwarte(speicher, syntax, SPF_GLIED_ZUWEISUNG);
            SYN_knoten_t* ziel = spf_syn_spezifizierung_einlesen(speicher, syntax);
            SPF_glied_t* pkt = mit_abschluss ? spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT) : NULL;
            SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, pkt != NULL ? pkt->spanne : ziel->spanne);
            SYN_knoten_t* erg = syn_deklaration_typ_alias(speicher, spanne, namen, ziel);
            erg->deklaration->generik_parameter = gparams;
            return erg;
        }

        else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_SCHABLONE, 0))
        {
            SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);
            (void)schlüsselwort;
            BIS_Feld(SYN_wobei_schranke_t*) wobei = spf_syn_wobei_einlesen(speicher, syntax);
            SYN_eingebaute_schablone_e bündel_art = SYN_SCHABLONE_GEWÖHNLICH;
            w32 ist_beliebig = spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_EINGEBAUT)
                && spf_syn_eingebaute_schablone_einlesen(speicher, syntax, namen, &bündel_art);
            spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_AUF);
            BIS_Feld(Syn_Deklaration*) eigenschaften = bis_feld_zgr(speicher, sizeof(Syn_Deklaration));

            while (spf_syn_listen_element(speicher, syntax, &eigenschaften, SPF_LISTE_SCHABLONE))
            {
            }

            SPF_glied_t* klammer_zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_ZU);

            SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, klammer_zu != NULL ? klammer_zu->spanne : anfang->spanne);
            SYN_knoten_t* erg = syn_deklaration_schablone(
                speicher,
                spanne,
                namen,
                eigenschaften);
            erg->deklaration->generik_parameter = gparams;
            erg->deklaration->wobei_schranken = wobei;
            erg->deklaration->ist_beliebig = ist_beliebig;
            erg->deklaration->bündel_art = bündel_art;
            if (spf_syn_hat_bedingt(erg->deklaration->schablone.eigenschaften))
            {
                spf_syn_liste_abschließen(speicher, syntax, SPF_LISTE_SCHABLONE,
                    &erg->deklaration->schablone.eigenschaften, NULL);
            }

            return erg;
        }

        else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_VEREINIGUNG, 0))
        {
            SPF_glied_t* schlüsselwort = spf_syn_weiter(syntax, 1);
            (void)schlüsselwort;
            BIS_Feld(SYN_wobei_schranke_t*) wobei = spf_syn_wobei_einlesen(speicher, syntax);
            spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_AUF);
            BIS_Feld(Syn_Deklaration*) eigenschaften = bis_feld_zgr(speicher, sizeof(Syn_Deklaration));

            while (spf_syn_listen_element(speicher, syntax, &eigenschaften, SPF_LISTE_VEREINIGUNG))
            {
            }

            SPF_glied_t* klammer_zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_ZU);

            SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, klammer_zu != NULL ? klammer_zu->spanne : anfang->spanne);
            SYN_knoten_t* erg = syn_deklaration_vereinigung(
                speicher,
                spanne,
                namen,
                eigenschaften);
            erg->deklaration->generik_parameter = gparams;
            erg->deklaration->wobei_schranken = wobei;
            if (spf_syn_hat_bedingt(erg->deklaration->vereinigung.eigenschaften))
            {
                spf_syn_liste_abschließen(speicher, syntax, SPF_LISTE_VEREINIGUNG,
                    &erg->deklaration->vereinigung.eigenschaften, NULL);
            }

            return erg;
        }

        else if (spf_syn_ist(syntax, SPF_GLIED_RAUTE, 0)
        &&       spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1)
        &&       bis_text_ist_gleich(spf_syn_glied(syntax, 1)->text, bis_text(SCHLÜSSELWORT_BIBLIOTHEK)))
        {
            spf_syn_weiter(syntax, 2); // '#' 'bibliothek'
            SYN_knoten_t* text = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            if (text->art != AST_KNOTEN_AUSDRUCK_TEXT || text->ausdruck->text.wert.größe == 0 || anzahl_namen != 1)
            {
                spf_diagnostik_melden_fehler_fremd(speicher, &syntax->diagnostik, text->spanne,
                    bis_text("Erwartet wird 'Name || #bibliothek »grundname«.'."));
                spf_syn_passt(syntax, SPF_GLIED_PUNKT);
                return syn_deklaration_ungültig(speicher, text->spanne);
            }
            spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
            SYN_knoten_t* erg = syn_deklaration_fremd(
                speicher, AST_KNOTEN_DEKLARATION_BIBLIOTHEK, spf_spanne_bereich(anfang->spanne, text->spanne), namen);
            erg->deklaration->fremd_bibliothek = text->ausdruck->text.wert;
            return erg;
        }
        else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_FREMD, 0)
        &&       spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_TYP, 1))
        {
            SPF_glied_t* fremd_wort = spf_syn_weiter(syntax, 2); // 'fremd' 'typ'
            SPF_glied_t* pkt = spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
            SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, pkt != NULL ? pkt->spanne : fremd_wort->spanne);
            if (anzahl_namen != 1 || bis_feld_anzahl(gparams) > 0)
            {
                spf_diagnostik_melden_fehler_fremd(speicher, &syntax->diagnostik, spanne,
                    bis_text("Erwartet wird 'Name || fremd typ.' ohne Typparameter."));
                return syn_deklaration_ungültig(speicher, spanne);
            }
            return syn_deklaration_fremd(speicher, AST_KNOTEN_DEKLARATION_FREMD_TYP, spanne, namen);
        }

        else if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_PRÄGEN))
        {
            if (bis_feld_anzahl(gparams) > 0)
            {
                spf_syn_alte_generik_melden(speicher, syntax, anfang->spanne);
            }
            SYN_knoten_t* ausdruck = spf_syn_prägen_einlesen(speicher, syntax, spf_syn_weiter(syntax, 1));
            SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, ausdruck->spanne);
            spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
            if (ausdruck->art != AST_KNOTEN_AUSDRUCK_ROUTINE)
            {
                return syn_deklaration_ungültig(speicher, spanne); // gemeldet
            }
            if (anzahl_namen != 1)
            {
                spf_syn_generik_fehler(speicher, syntax, spanne, "'#prägen' ergibt eine Routine mit genau einem Namen.");
                return syn_deklaration_ungültig(speicher, spanne);
            }
            ausdruck->ausdruck->routine.prägung_benannt = true;
            return syn_deklaration_routine(
                speicher, spanne, namen, syn_spezifizierung_ungültig(speicher, ausdruck->spanne), ausdruck);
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
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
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
        case SPF_GLIED_PUNKT_PUNKT:
        case SPF_GLIED_PUNKT_PUNKT_GLEICH: return 10;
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
        case SPF_GLIED_MINUS:
        case SPF_GLIED_PLUS_PROZENT:
        case SPF_GLIED_MINUS_PROZENT:  return 70;
        case SPF_GLIED_STERN:
        case SPF_GLIED_STERN_PROZENT:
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

static SYN_knoten_t*
spf_syn_pratt_ausdruck_einlesen_kern(BIS_speicher_t* speicher, SPF_syntax_t* syntax, g32 min_bindung);

SYN_knoten_t*
spf_syn_pratt_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, g32 min_bindung)
{
    if (!spf_syn_tiefe_betreten(speicher, syntax))
    {
        return syn_ausdruck_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
    }

    SYN_knoten_t* erg = spf_syn_pratt_ausdruck_einlesen_kern(speicher, syntax, min_bindung);
    spf_syn_tiefe_verlassen(syntax);
    return erg;
}

// Beginnt hier eine Typschreibweise, die kein Ausdruck ist (`[4]G32`, `konst T`, `*[*]T`, `(G32) -> G32`)?
static w32
spf_syn_ist_nur_typ(SPF_syntax_t* syntax, w32 vor_block)
{
    g32 k = 0;
    while (spf_syn_ist(syntax, SPF_GLIED_STERN, k))
    {
        k += 1;
    }
    return spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_AUF, k) ||
           spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_KONST, k) ||
           spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_DYN, k) ||
           spf_syn_ist_routinentyp(syntax, k, vor_block);
}

static SYN_knoten_t*
spf_syn_nur_typ_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SYN_knoten_t* spez = spf_syn_spezifizierung_einlesen(speicher, syntax);
    return Spezifizierung_Gültig(spez)
        ? syn_ausdruck_typ(speicher, spez->spanne, spez)
        : syn_ausdruck_ungültig(speicher, spez->spanne);
}

// Aufrufargument: Ausdruck, Typ (für `?T | typ`) oder `..folge` (an einen variadischen Parameter weiterreichen)
static SYN_knoten_t*
spf_syn_argument_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    if (spf_syn_ist_nur_typ(syntax, false))
    {
        return spf_syn_nur_typ_einlesen(speicher, syntax);
    }
    if (!spf_syn_ist(syntax, SPF_GLIED_PUNKT_PUNKT, 0))
    {
        return spf_syn_ausdruck_einlesen(speicher, syntax);
    }

    SPF_glied_t* punkte = spf_syn_weiter(syntax, 1);
    SYN_knoten_t* folge = spf_syn_ausdruck_einlesen(speicher, syntax);
    if (folge->art == AST_KNOTEN_AUSDRUCK_UNGÜLTIG)
    {
        return folge;
    }

    BIS_Feld(SYN_knoten_t) elemente = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    bis_feld_zgr_hinzufügen(speicher, &elemente, folge);
    return syn_ausdruck_variadisch(speicher, spf_spanne_bereich(punkte->spanne, folge->spanne), elemente, true);
}

// `#prägen Ziel(name = wert; …)` ab dem Wort hinter `raute` (k/baked-arguments.md)
static SYN_knoten_t*
spf_syn_prägen_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_glied_t* raute)
{
    SPF_glied_t* wort = spf_syn_weiter(syntax, 1);
    SPF_spanne_t kopf = spf_spanne_bereich(raute->spanne, wort->spanne);
    if (!spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0))
    {
        spf_syn_generik_fehler(speicher, syntax, kopf,
            "Hinter '#prägen' steht eine Routine mit ihren festen Argumenten: #prägen Addiere(a = 5).");
        SYN_knoten_t* erg = syn_ausdruck_ungültig(speicher, kopf);
        erg->fehler_gemeldet = true;
        return erg;
    }
    SPF_glied_t* name = spf_syn_weiter(syntax, 1);
    SYN_knoten_t* ziel = syn_ausdruck_bezeichner(speicher, name->spanne, name->text);
    ziel->ausdruck->bezeichner.ist_eskapiert = name->ist_eskapiert;
    while (spf_syn_ist(syntax, SPF_GLIED_PISA, 0) && spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1))
    {
        spf_syn_weiter(syntax, 1); // '/'
        SPF_glied_t* glied = spf_syn_weiter(syntax, 1);
        ziel = syn_ausdruck_eigenschaft(speicher, spf_spanne_bereich(ziel->spanne, glied->spanne), ziel,
            syn_ausdruck_bezeichner(speicher, glied->spanne, glied->text));
    }

    BIS_Feld(SYN_ausdruck_kompositum_eigenschaft_t*) argumente =
        bis_feld_zgr(speicher, sizeof(SYN_ausdruck_kompositum_eigenschaft_t));
    w32 fehlerhaft = spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_AUF) == NULL;
    while (!fehlerhaft && !spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
    {
        SPF_glied_t* parameter = NULL;
        if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0) && spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, 1))
        {
            parameter = spf_syn_weiter(syntax, 2);
        }
        g32 vorher = syntax->glied_index;
        SYN_knoten_t* wert = spf_syn_argument_einlesen(speicher, syntax);
        if (parameter == NULL)
        {
            spf_syn_generik_fehler(speicher, syntax, wert->spanne,
                "Bei '#prägen' steht vor jedem Wert der Name seines Parameters: #prägen Addiere(a = 5).");
            fehlerhaft = true;
        }
        else
        {
            bis_feld_zgr_hinzufügen(speicher, &argumente, syn_ausdruck_kompositum_eigenschaft(
                speicher, parameter->spanne, parameter->text, wert, true));
        }
        if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT) || (parameter == NULL && syntax->glied_index == vorher))
        {
            break;
        }
    }
    SPF_glied_t* zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_ZU);
    SPF_spanne_t spanne = spf_spanne_bereich(raute->spanne, zu != NULL ? zu->spanne : ziel->spanne);
    if (!fehlerhaft && zu != NULL && bis_feld_anzahl(argumente) == 0)
    {
        spf_syn_generik_fehler(speicher, syntax, spanne,
            "'#prägen' braucht mindestens ein festes Argument: #prägen Addiere(a = 5).");
        fehlerhaft = true;
    }
    if (fehlerhaft || zu == NULL)
    {
        SYN_knoten_t* erg = syn_ausdruck_ungültig(speicher, spanne);
        erg->fehler_gemeldet = true;
        return erg;
    }

    SYN_knoten_t* erg = syn_ausdruck_routine(speicher, spanne, bis_feld_zgr(speicher, sizeof(Syn_Deklaration)),
        syn_spezifizierung_ungültig(speicher, spanne), syn_anweisung_ungültig(speicher, spanne));
    erg->ausdruck->routine.rückgaben = bis_feld_zgr(speicher, sizeof(SYN_rückgabe_eintrag_t));
    erg->ausdruck->routine.generik_parameter = bis_feld_zgr(speicher, sizeof(SYN_generik_param_t));
    erg->ausdruck->routine.wobei_schranken = bis_feld_zgr(speicher, sizeof(SYN_wobei_schranke_t));
    erg->ausdruck->routine.eingeprägt = bis_feld_zgr(speicher, sizeof(Syn_Deklaration));
    erg->ausdruck->routine.prägung_ziel = ziel;
    erg->ausdruck->routine.prägung_argumente =
        syn_ausdruck_kompositum(speicher, spanne, argumente, true, NULL);
    return erg;
}

// Inhalt von `b[…]`: ein Index oder der Bereich einer Teilsicht (`a..c`, `a..=c`, `a..`, `..c`, `..`)
static SYN_knoten_t*
spf_syn_index_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    g32 über_bereich = spf_syn_binär_bindungskraft(SPF_GLIED_PUNKT_PUNKT) + 1;
    SYN_knoten_t* min = NULL;
    if (!spf_syn_ist(syntax, SPF_GLIED_PUNKT_PUNKT, 0) && !spf_syn_ist(syntax, SPF_GLIED_PUNKT_PUNKT_GLEICH, 0))
    {
        min = spf_syn_pratt_ausdruck_einlesen(speicher, syntax, über_bereich);
        if (!spf_syn_ist(syntax, SPF_GLIED_PUNKT_PUNKT, 0) && !spf_syn_ist(syntax, SPF_GLIED_PUNKT_PUNKT_GLEICH, 0))
        {
            return min;
        }
    }

    SPF_glied_t* punkte = spf_syn_weiter(syntax, 1);
    w32 inklusiv = punkte->art == SPF_GLIED_PUNKT_PUNKT_GLEICH;
    SYN_knoten_t* max = NULL;
    // `..=` verlangt ein Ende
    if (inklusiv || !spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_ZU, 0))
    {
        max = spf_syn_pratt_ausdruck_einlesen(speicher, syntax, über_bereich);
    }
    SPF_spanne_t spanne = spf_spanne_bereich(
        min != NULL ? min->spanne : punkte->spanne, max != NULL ? max->spanne : punkte->spanne);
    SYN_knoten_t* erg = syn_ausdruck_reihe(speicher, spanne, min, max);
    erg->ausdruck->reihe.inklusiv = inklusiv;
    return erg;
}

// `a <| b` und `a |> b` gab es einmal: sagen, was an ihre Stelle getreten ist
static void
spf_syn_schiebeoperator_melden(
    BIS_speicher_t* speicher,
    SPF_syntax_t* syntax,
    const SPF_glied_t* op,
    const SYN_knoten_t* links,
    const SYN_knoten_t* rechts)
{
    w32 nach_links = op->art == SPF_GLIED_DREIECK_LINKS;
    spf_diagnostik_melden_fehler(speicher, &syntax->diagnostik, op->spanne,
        spf_fehler(speicher,
            bis_text(nach_links
                ? "Den Operator »<|« gibt es nicht; »Bit/SchiebeLinks(zahl; weite)« aus std/bit schiebt nach links."
                : "Den Operator »|>« gibt es nicht; »Bit/SchiebeRechts(zahl; weite)« aus std/bit schiebt nach rechts."),
            SPF_FEHLER_KENNUNG_SCHIEBEOPERATOR));
    SPF_korrektur_t* k = spf_diagnostik_korrektur(speicher, &syntax->diagnostik, SPF_KORREKTUR_SCHIEBEN);
    if (k != NULL)
    {
        k->name = bis_text(nach_links ? "SchiebeLinks" : "SchiebeRechts");
        k->links = links->spanne;
        k->rechts = rechts->spanne;
        k->links_geklammert = links->art == AST_KNOTEN_AUSDRUCK_KLAMMER && links->ausdruck->klammer.einfügung == NULL;
        k->rechts_geklammert = rechts->art == AST_KNOTEN_AUSDRUCK_KLAMMER && rechts->ausdruck->klammer.einfügung == NULL;
    }
}

// `(a <| b)`: Um den Aufruf braucht es die Klammer nicht mehr. Gemeldet hat ihn die letzte Meldung
static void
spf_syn_schieben_klammer_merken(SPF_syntax_t* syntax, const SYN_knoten_t* ausdruck, SPF_spanne_t klammer)
{
    g32 anzahl = bis_feld_anzahl(syntax->diagnostik.meldungen);
    if (anzahl < 1 || ausdruck == NULL || ausdruck->art != AST_KNOTEN_AUSDRUCK_BINÄR)
    {
        return;
    }
    SPF_korrektur_t* k = ((SPF_meldung_t*)bis_feld_zgr_element(syntax->diagnostik.meldungen, anzahl - 1))->korrektur;
    if (k != NULL && k->art == SPF_KORREKTUR_SCHIEBEN &&
        k->links.von.versatz == ausdruck->spanne.von.versatz && k->rechts.bis.versatz == ausdruck->spanne.bis.versatz)
    {
        k->außen = klammer;
    }
}

static void
spf_syn_operatoren_melden(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_spanne_t spanne)
{
    if (syntax->operator_fehler_gemeldet)
    {
        return;
    }
    syntax->operator_fehler_gemeldet = true;
    char text[160];
    snprintf(text, sizeof(text),
        "Zu viele Operatoren in einem Ausdruck (höchstens %d; in Zwischenschritte aufteilen).",
        SPF_SYNTAX_MAX_OPERATOREN);
    char* kopie = speicher->Anfordern(speicher, (g64)strlen(text) + 1);
    memcpy(kopie, text, strlen(text) + 1);
    spf_diagnostik_melden_fehler(speicher, &syntax->diagnostik, spanne,
        spf_fehler(speicher, bis_text(kopie), SPF_FEHLER_KENNUNG_UNGÜLTIGER_AUSDRUCK));
}

static SYN_knoten_t*
spf_syn_pratt_ausdruck_einlesen_kern(BIS_speicher_t* speicher, SPF_syntax_t* syntax, g32 min_bindung)
{
    // Jeder Teilausdruck hebt `operator_tiefe` auf seine eigene Tiefe an
    g32 tiefe_daneben = syntax->operator_tiefe;
    syntax->operator_tiefe = 0;
    SYN_knoten_t* links = NULL;
    SPF_glied_t* aktuell = spf_syn_glied(syntax, 0);

    // `[]G32 == T` in einer Bedingung
    if (syntax->in_bedingung > 0 && spf_syn_ist_nur_typ(syntax, false))
    {
        links = spf_syn_nur_typ_einlesen(speicher, syntax);
    }
    // Präfix-Unäroperatoren (BP 90: schwächer als Postfix, stärker als * : % + -)
    else if (aktuell->art == SPF_GLIED_MINUS ||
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

    g32 tiefe = syntax->operator_tiefe;
    for (;;)
    {
        SPF_glied_t* op = spf_syn_glied(syntax, 0);
        g32 bindung = spf_syn_binär_bindungskraft(op->art);
        // `T | Vertrag` bindet stärker als Vergleiche und ∧
        if (syntax->in_bedingung > 0 && op->art == SPF_GLIED_BALKEN)
        {
            bindung = 65;
        }
        if (op->art == SPF_GLIED_EIGEN)
        {
            bindung = (g32)op->eigen->stärke;
        }
        if (bindung == 0 || bindung < min_bindung)
        {
            break;
        }

        if (op->art == SPF_GLIED_EIGEN)
        {
            if (tiefe >= SPF_SYNTAX_MAX_OPERATOREN)
            {
                spf_syn_operatoren_melden(speicher, syntax, op->spanne);
                spf_syn_weiter(syntax, 1);
                spf_syn_pratt_ausdruck_einlesen(speicher, syntax, bindung + 1);
                continue;
            }
            syntax->operator_tiefe = 0;
            links = spf_erweiterung_lesen(syntax, SSS_ORT_OPERATOR, links);
            tiefe = 1 + (syntax->operator_tiefe > tiefe ? syntax->operator_tiefe : tiefe);
            continue;
        }

        spf_syn_weiter(syntax, 1);
        syntax->operator_tiefe = 0;

        if (op->art == SPF_GLIED_PUNKT_PUNKT || op->art == SPF_GLIED_PUNKT_PUNKT_GLEICH)
        {
            SYN_knoten_t* max = spf_syn_pratt_ausdruck_einlesen(speicher, syntax, bindung + 1);
            SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, max->spanne);
            links = syn_ausdruck_reihe(speicher, spanne, links, max);
            links->ausdruck->reihe.inklusiv = (op->art == SPF_GLIED_PUNKT_PUNKT_GLEICH);
            tiefe = syntax->operator_tiefe > tiefe ? syntax->operator_tiefe : tiefe;
        }
        else
        {
            // `T == []G32`: eine Typschreibweise, die kein Ausdruck ist
            SYN_knoten_t* rechts =
                syntax->in_bedingung > 0
                && (op->art == SPF_GLIED_GLEICH || op->art == SPF_GLIED_UNGLEICH) && spf_syn_ist_nur_typ(syntax, true)
                    ? spf_syn_nur_typ_einlesen(speicher, syntax)
                    : spf_syn_pratt_ausdruck_einlesen(speicher, syntax, bindung + 1);
            g32 neue_tiefe = 1 + (syntax->operator_tiefe > tiefe ? syntax->operator_tiefe : tiefe);
            if (neue_tiefe > SPF_SYNTAX_MAX_OPERATOREN)
            {
                // Den Rest nur überlesen: tiefer darf der Baum nicht werden
                spf_syn_operatoren_melden(speicher, syntax, op->spanne);
                continue;
            }
            tiefe = neue_tiefe;
            SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, rechts->spanne);
            if (op->art == SPF_GLIED_DREIECK_LINKS || op->art == SPF_GLIED_DREIECK_RECHTS)
            {
                // Der Knoten entsteht trotzdem, damit keine Folgefehler dazukommen
                spf_syn_schiebeoperator_melden(speicher, syntax, op, links, rechts);
            }
            links = syn_ausdruck_binär(
                speicher,
                spanne,
                spf_syn_glied_zu_binär_op(op),
                links,
                rechts);
        }
    }

    syntax->operator_tiefe = tiefe > tiefe_daneben ? tiefe : tiefe_daneben;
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
                SYN_knoten_t* argument = spf_syn_argument_einlesen(speicher, syntax);
                while (argument->art != AST_KNOTEN_AUSDRUCK_UNGÜLTIG && !spf_syn_dateiende(syntax))
                {
                    bis_feld_zgr_hinzufügen(speicher, &argumente, argument);

                    if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
                    {
                        break;
                    }

                    argument = spf_syn_argument_einlesen(speicher, syntax);
                }
            }

            SPF_glied_t* klammer_zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_ZU);
            SPF_spanne_t ende_spanne = klammer_zu != NULL ? klammer_zu->spanne : spf_syn_glied(syntax, 0)->spanne;
            SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, ende_spanne);
            links = syn_ausdruck_aufruf(speicher, spanne, links, argumente);
        }
        else if (t->art == SPF_GLIED_EKLAMMER_AUF)
        {
            if (spf_syn_ist_generik_instanz_klammer(syntax))
            {
                spf_syn_weiter(syntax, 1); // '['
                BIS_Feld(SYN_knoten_t*) targs = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
                while (!spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
                {
                    SYN_knoten_t* arg = NULL;
                    SPF_glied_t* g0 = spf_syn_glied(syntax, 0);
                    if (g0->art == SPF_GLIED_GANZZAHL || g0->art == SPF_GLIED_MINUS ||
                        spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WAHR, 0) ||
                        spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_UNWAHR, 0))
                    {
                        arg = spf_syn_ausdruck_einlesen(speicher, syntax);
                    }
                    else
                    {
                        arg = spf_syn_spezifizierung_einlesen(speicher, syntax);
                    }
                    bis_feld_zgr_hinzufügen(speicher, &targs, arg);
                    if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
                    {
                        break;
                    }
                }
                SPF_glied_t* klammer_zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_EKLAMMER_ZU);
                SPF_spanne_t ende_spanne = klammer_zu != NULL ? klammer_zu->spanne : links->spanne;
                links = syn_ausdruck_generik_instanz(speicher, spf_spanne_bereich(links->spanne, ende_spanne), links, targs);
            }
            else
            {
                spf_syn_weiter(syntax, 1);
                SYN_knoten_t* index = spf_syn_index_einlesen(speicher, syntax);
                SPF_glied_t* klammer_zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_EKLAMMER_ZU);
                SPF_spanne_t ende_spanne = klammer_zu != NULL ? klammer_zu->spanne : index->spanne;
                SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, ende_spanne);
                links = syn_ausdruck_index(speicher, spanne, links, index);
            }
        }
        else if (t->art == SPF_GLIED_PISA)
        {
            spf_syn_weiter(syntax, 1);
            SYN_knoten_t* feld = spf_syn_name_hinter_pisa_einlesen(speicher, syntax);
            if (feld->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
            {
                spf_diagnostik_melden_fehler_bezeichner_erwartet(speicher, &syntax->diagnostik, feld->spanne);
                return syn_ausdruck_ungültig(speicher, feld->spanne);
            }

            SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, feld->spanne);
            links = syn_ausdruck_eigenschaft(speicher, spanne, links, feld);
        }
        else if (t->art == SPF_GLIED_GKLAMMER_AUF &&
                 (links->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT ||
                  links->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER || // `Rechteck { … }` nach `mit Form.`
                  links->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ) &&
                 spf_syn_ist(syntax, SPF_GLIED_PISA, 1) &&
                 spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 2) &&
                 spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, 3))
        {
            SYN_knoten_t* komp = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
            SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, komp->spanne);
            links = syn_ausdruck_variante_konstrukt(speicher, spanne, links, komp);
        }
        else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_ODER_ERGO, 0))
        {
            SPF_glied_t* sw = spf_syn_weiter(syntax, 1);
            SPF_spanne_t spanne = spf_spanne_bereich(links->spanne, sw->spanne);
            links = syn_ausdruck_oder_ergo(speicher, spanne, links);
        }
        else
        {
            break;
        }
    }

    return links;
}

// Einfangliste einer Closure: `mit (n; &summe; ego; breite = Breite())`, als Kompositum mit Namen.
// NULL, wenn hier keine steht.
static SYN_knoten_t*
spf_syn_einfang_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    if (!spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_MIT, 0) || !spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_AUF, 1))
    {
        return NULL;
    }
    SPF_glied_t* mit = spf_syn_weiter(syntax, 2);
    BIS_Feld(SYN_ausdruck_kompositum_eigenschaft_t*) namen =
        bis_feld_zgr(speicher, sizeof(SYN_ausdruck_kompositum_eigenschaft_t));
    while (!spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
    {
        BIS_text_t name = bis_text("");
        SPF_spanne_t anfang = spf_syn_glied(syntax, 0)->spanne;
        g32 vorher_index = syntax->glied_index;
        if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0) && spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, 1))
        {
            spf_syn_name_prüfen(speicher, syntax, spf_syn_glied(syntax, 0));
            name = spf_syn_weiter(syntax, 2)->text;
        }
        SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
        if (name.größe == 0)
        {
            const SYN_knoten_t* k = ausdruck;
            if (k->art == AST_KNOTEN_AUSDRUCK_UNÄR && k->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_ADRESSE)
            {
                k = k->ausdruck->unär.ausdruck;
            }
            if (k->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
            {
                name = k->ausdruck->bezeichner.wert;
            }
            else if (Ausdruck_Gültig(ausdruck))
            {
                spf_diagnostik_melden_fehler_routinenwert(speicher, &syntax->diagnostik, ausdruck->spanne,
                    bis_text("In 'mit (…)' einer Closure steht ein Name: n, &n oder name = ausdruck."));
            }
        }
        for (g32 i = 0; name.größe > 0 && i < bis_feld_anzahl(namen); ++i)
        {
            SYN_ausdruck_kompositum_eigenschaft_t* da = bis_feld_zgr_element(namen, i);
            if (bis_text_ist_gleich(da->name, name))
            {
                spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                    speicher, &syntax->diagnostik, anfang, name);
                name = bis_text("");
            }
        }
        if (name.größe > 0)
        {
            bis_feld_zgr_hinzufügen(speicher, &namen, syn_ausdruck_kompositum_eigenschaft(
                speicher, spf_spanne_bereich(anfang, ausdruck->spanne), name, ausdruck, true));
        }
        if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT) || syntax->glied_index == vorher_index)
        {
            break;
        }
    }
    SPF_glied_t* zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_ZU);
    return syn_ausdruck_kompositum(speicher, spf_spanne_bereich(mit->spanne, zu != NULL ? zu->spanne : mit->spanne),
        namen, true, NULL);
}

// Ein aufgezählter Name, den der Rumpf (Glieder ab `von` bis vor `bis`) nicht nennt, ist ein Fehler. Die Glieder
// zählen und nicht der geprüfte Baum: auch der weggefallene Zweig eines `#wenn` benutzt den Namen.
static void
spf_syn_einfang_benutzung_prüfen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, const SYN_knoten_t* einfang, g32 von, g32 bis)
{
    for (g32 i = 0; i < bis_feld_anzahl(einfang->ausdruck->kompositum.eigenschaften); ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e =
            bis_feld_zgr_element(einfang->ausdruck->kompositum.eigenschaften, i);
        w32 benutzt = false;
        for (g32 g = von; g < bis && !benutzt; ++g)
        {
            SPF_glied_t* glied = spf_syn_glied(syntax, g - syntax->glied_index);
            w32 ist_feld = g > von && spf_syn_glied(syntax, g - 1 - syntax->glied_index)->art == SPF_GLIED_PISA;
            benutzt = !ist_feld && glied->text.daten != NULL && bis_text_ist_gleich(glied->text, e->name);
        }
        if (!benutzt)
        {
            char text[320];
            snprintf(text, sizeof(text), "Die Closure fängt »%.*s« ein, benutzt den Namen aber nicht.",
                (int)(e->name.größe < 200 ? e->name.größe : 200), e->name.daten);
            char* kopie = speicher->Anfordern(speicher, (g64)strlen(text) + 1);
            memcpy(kopie, text, strlen(text) + 1);
            spf_diagnostik_melden_fehler_routinenwert(speicher, &syntax->diagnostik, e->spanne, bis_text(kopie));
        }
    }
}

// Der Generik-Parameter, den eine Zuweisung an `ziel` im Block von `#anpassen` neu setzt, sonst NULL
static const SYN_generik_param_t*
spf_syn_anpassbar_suchen(const SPF_syntax_t* syntax, const SYN_knoten_t* ziel)
{
    if (syntax->anpassbar == NULL || ziel->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        return NULL;
    }
    for (g32 i = 0; i < bis_feld_anzahl(*syntax->anpassbar); ++i)
    {
        const SYN_generik_param_t* gp = bis_feld_zgr_element(*syntax->anpassbar, i);
        if (bis_text_ist_gleich(gp->name, ziel->ausdruck->bezeichner.wert))
        {
            return gp;
        }
    }
    return NULL;
}

// Liest X in `T = X.` und schreibt die Zuweisung um: `__neu/T = __Setze_T(X).` Was die Namen meinen, steht
// in spf/anpassen.c
static SYN_knoten_t*
spf_syn_anpassung_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, const SYN_generik_param_t* gp, SPF_glied_t* op, SYN_knoten_t** links)
{
    if (op->art != SPF_GLIED_ZUWEISUNG)
    {
        spf_syn_generik_fehler(speicher, syntax, op->spanne,
            "In '#anpassen' setzt nur '=' einen Parameter neu: n = n + 1.");
    }
    SPF_spanne_t spanne = (*links)->spanne;
    *links = syn_ausdruck_eigenschaft(speicher, spanne,
        syn_ausdruck_bezeichner(speicher, spanne, bis_text("__neu")), syn_ausdruck_bezeichner(speicher, spanne, gp->name));

    SYN_knoten_t* wert = spf_syn_argument_einlesen(speicher, syntax);
    if (wert->art == AST_KNOTEN_AUSDRUCK_UNGÜLTIG)
    {
        return wert;
    }
    char* setzer = speicher->Anfordern(speicher, (g64)gp->name.größe + 16);
    snprintf(setzer, (size_t)gp->name.größe + 16, "__Setze_%.*s", (int)gp->name.größe, gp->name.daten);
    BIS_Feld(SYN_knoten_t*) argumente = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    bis_feld_zgr_hinzufügen(speicher, &argumente, wert);
    return syn_ausdruck_aufruf(speicher, wert->spanne,
        syn_ausdruck_bezeichner(speicher, wert->spanne, bis_text(setzer)), argumente);
}

// `#anpassen { … }` vor dem Rumpf. `markiert`: die `?`-Parameter der Routine. Liefert den Block
static SYN_knoten_t*
spf_syn_anpassen_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_generik_param_t*)* markiert)
{
    SPF_glied_t* raute = spf_syn_weiter(syntax, 1);
    SPF_spanne_t kopf = spf_spanne_bereich(raute->spanne, spf_syn_weiter(syntax, 1)->spanne);
    if (bis_feld_anzahl(*markiert) == 0)
    {
        spf_syn_generik_fehler(speicher, syntax, kopf,
            "'#anpassen' prüft oder ändert die '?'-Parameter einer Routine; diese hat keinen.");
    }
    if (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 0))
    {
        spf_syn_generik_fehler(speicher, syntax, kopf,
            "Hinter '#anpassen' steht ein Block: #anpassen { wenn … { T = G64. } }.");
        return NULL;
    }

    g32 anfang = syntax->glied_index;
    BIS_feld_t* vorher_anpassbar = syntax->anpassbar;
    syntax->anpassbar = markiert;
    syntax->export_sperre += 1;
    SYN_knoten_t* erg = spf_syn_block_anweisung_einlesen(speicher, syntax);
    syntax->export_sperre -= 1;
    syntax->anpassbar = vorher_anpassbar;
    erg->herkunft = syntax;
    erg->glied_anfang = anfang;
    erg->glied_ende = syntax->glied_index;
    return erg;
}

// `a, b | T` als Parameter: Jeder Name wird ein eigener Parameter mit demselben Typ, Standardwert und denselben Marken.
// Variadische Parameter bleiben ganz, sie dürfen nur einen Namen haben (Meldung in spf_syn_routine_kern).
static g32
spf_syn_parameter_aufteilen(BIS_speicher_t* speicher, BIS_Feld(Syn_Deklaration)* parameter, g32 index)
{
    SYN_knoten_t* erster = bis_feld_zgr_element(*parameter, index);
    BIS_Feld(Syn_Ausdruck) namen = erster->deklaration->namen;
    g32 anzahl = bis_feld_anzahl(namen);
    if (anzahl < 2 || syn_parameter_ist_variadisch(erster) || syn_parameter_ist_c_variadisch(erster))
    {
        return 1;
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* name = bis_feld_zgr_element(namen, i);
        BIS_Feld(Syn_Ausdruck) einer = bis_feld_zgr(speicher, sizeof(Syn_Ausdruck));
        bis_feld_zgr_hinzufügen(speicher, &einer, name);
        if (i == 0)
        {
            erster->deklaration->namen = einer;
            continue;
        }
        // Das Feld kann beim Hinzufügen umziehen
        SYN_knoten_t* weiterer = syn_knoten_klonen(speicher, bis_feld_zgr_element(*parameter, index));
        weiterer->spanne = spf_spanne_bereich(name->spanne, weiterer->spanne);
        weiterer->deklaration->namen = einer;
        weiterer->deklaration->ist_weiterer_name = true;
        bis_feld_zgr_hinzufügen(speicher, parameter, weiterer);
    }
    return anzahl;
}

static SYN_knoten_t*
spf_syn_routine_kern(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_glied_t* klammer_auf)
{
    BIS_Feld(SYN_generik_param_t*) markiert = bis_feld_zgr(speicher, sizeof(SYN_generik_param_t));
    syntax->markierungen = &markiert;
    g32 stellen = 0; // Parameter im Aufruf, auch die, die nur beim Erstellen existieren
    BIS_Feld(Syn_Deklaration) parameter = bis_feld_zgr(speicher, sizeof(Syn_Deklaration));
    bool könnte_routine_sein = true;
    w32 ist_methode = false;
    w32 ego_ist_zeiger = false;
    g32 vorheriger_index = syntax->glied_index;
    BIS_Feld(SYN_knoten_t*) mit_anweisungen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));

    if (spf_syn_glied(syntax, 0)->art != SPF_GLIED_RKLAMMER_ZU)
    {
        for (;;)
        {
            BIS_Feld(SYN_marke_t*) marken = spf_syn_marken_einlesen(speicher, syntax);
            g32 vor_marken = bis_feld_anzahl(parameter);
            // Empfaenger-Kurzformen: `(*ego)`, `(*konst ego)` oder `(ego)` als erster Parameter
            if (bis_feld_anzahl(parameter) == 0 &&
                spf_syn_ist(syntax, SPF_GLIED_STERN, 0) &&
                spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_KONST, 1) &&
                spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_EGO, 2) &&
                (spf_syn_ist(syntax, SPF_GLIED_STRICHPUNKT, 3) ||
                 spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_ZU, 3)))
            {
                SPF_glied_t* st = spf_syn_weiter(syntax, 1);
                spf_syn_konst_melden(speicher, syntax, spf_syn_weiter(syntax, 1)->spanne);
                SPF_glied_t* eg = spf_syn_weiter(syntax, 1);
                SPF_spanne_t sp = spf_spanne_bereich(st->spanne, eg->spanne);
                BIS_Feld(Syn_Ausdruck) enamen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
                bis_feld_zgr_hinzufügen(speicher, &enamen, syn_ausdruck_bezeichner(speicher, eg->spanne, eg->text));
                SYN_knoten_t* ego_basis = syn_spezifizierung_bezeichner(speicher, eg->spanne, bis_text(SCHLÜSSELWORT_EGO_TYP));
                SYN_knoten_t* espez = syn_spezifizierung_zeiger(speicher, sp, ego_basis);
                SYN_knoten_t* param = syn_deklaration_variable(speicher, sp, enamen, espez, syn_ausdruck_ungültig(speicher, sp));
                bis_feld_zgr_hinzufügen(speicher, &parameter, param);
                ist_methode = true;
                ego_ist_zeiger = true;
            }
            else if (bis_feld_anzahl(parameter) == 0 &&
                spf_syn_ist(syntax, SPF_GLIED_STERN, 0) &&
                spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_EGO, 1) &&
                (spf_syn_ist(syntax, SPF_GLIED_STRICHPUNKT, 2) ||
                 spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_ZU, 2)))
            {
                SPF_glied_t* st = spf_syn_weiter(syntax, 1);
                SPF_glied_t* eg = spf_syn_weiter(syntax, 1);
                SPF_spanne_t sp = spf_spanne_bereich(st->spanne, eg->spanne);
                BIS_Feld(Syn_Ausdruck) enamen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
                bis_feld_zgr_hinzufügen(speicher, &enamen, syn_ausdruck_bezeichner(speicher, eg->spanne, eg->text));
                SYN_knoten_t* espez = syn_spezifizierung_zeiger(speicher, sp,
                    syn_spezifizierung_bezeichner(speicher, eg->spanne, bis_text(SCHLÜSSELWORT_EGO_TYP)));
                SYN_knoten_t* param = syn_deklaration_variable(speicher, sp, enamen, espez, syn_ausdruck_ungültig(speicher, sp));
                bis_feld_zgr_hinzufügen(speicher, &parameter, param);
                ist_methode = true;
                ego_ist_zeiger = true;
            }
            else if (bis_feld_anzahl(parameter) == 0 &&
                     spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_EGO, 0) &&
                     (spf_syn_ist(syntax, SPF_GLIED_STRICHPUNKT, 1) ||
                      spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_ZU, 1)))
            {
                SPF_glied_t* eg = spf_syn_weiter(syntax, 1);
                BIS_Feld(Syn_Ausdruck) enamen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
                bis_feld_zgr_hinzufügen(speicher, &enamen, syn_ausdruck_bezeichner(speicher, eg->spanne, eg->text));
                SYN_knoten_t* espez = syn_spezifizierung_bezeichner(speicher, eg->spanne, bis_text(SCHLÜSSELWORT_EGO_TYP));
                SYN_knoten_t* param = syn_deklaration_variable(speicher, eg->spanne, enamen, espez, syn_ausdruck_ungültig(speicher, eg->spanne));
                bis_feld_zgr_hinzufügen(speicher, &parameter, param);
                ist_methode = true;
                ego_ist_zeiger = false;
            }
            else if (spf_syn_ist(syntax, SPF_GLIED_FRAGEZEICHEN, 0) &&
                     spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1) &&
                     spf_syn_ist(syntax, SPF_GLIED_BALKEN, 2))
            {
                g32 vorhanden = bis_feld_anzahl(parameter);
                if (vorhanden > 0 && syn_parameter_ist_variadisch(bis_feld_zgr_element(parameter, vorhanden - 1)))
                {
                    spf_syn_generik_fehler(speicher, syntax, spf_syn_glied(syntax, 0)->spanne,
                        "Hinter einem variadischen Parameter '..T' steht kein weiterer Parameter.");
                }
                spf_syn_erstellungszeit_parameter_einlesen(speicher, syntax, stellen);
                stellen += 1;
            }
            else
            {
                SPF_glied_t* mit_wort = spf_syn_ist_einbettung(syntax)
                    ? spf_syn_weiter(syntax, 1)
                    : NULL;
                SYN_knoten_t* param = spf_syn_deklaration_einlesen(speicher, syntax, false);

                if (param->art == AST_KNOTEN_DEKLARATION_UNGÜLTIG)
                {
                    könnte_routine_sein = false;
                    break;
                }

                bis_feld_zgr_hinzufügen(speicher, &parameter, param);
                stellen += 1;
                SYN_knoten_t* spez = param->deklaration->spezifizierung;
                if (Spezifizierung_Gültig(spez) && spez->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER &&
                    bis_text_ist_gleich(spez->spezifizierung->bezeichner.name, bis_text(SCHLÜSSELWORT_TYP)))
                {
                    spf_syn_generik_fehler(speicher, syntax, spez->spanne,
                        "Ein Typ als Parameter wird '?T | typ' geschrieben.");
                }

                if (mit_wort != NULL)
                {
                    g32 namen_anzahl = bis_feld_anzahl(param->deklaration->namen);
                    for (g32 i = 0; i < namen_anzahl; ++i)
                    {
                        SYN_knoten_t* name = bis_feld_zgr_element(param->deklaration->namen, i);
                        SYN_knoten_t* ziel = syn_ausdruck_bezeichner(speicher, name->spanne, name->ausdruck->bezeichner.wert);
                        ziel->ausdruck->bezeichner.ist_eskapiert = name->ausdruck->bezeichner.ist_eskapiert;
                        SYN_knoten_t* mit = syn_anweisung_mit(
                            speicher, spf_spanne_bereich(mit_wort->spanne, name->spanne), ziel,
                            bis_feld_zgr(speicher, sizeof(SYN_knoten_t)));
                        bis_feld_zgr_hinzufügen(speicher, &mit_anweisungen, mit);
                    }
                }
            }

            if (bis_feld_anzahl(parameter) > vor_marken)
            {
                SYN_knoten_t* letzter = bis_feld_zgr_element(parameter, vor_marken);
                letzter->deklaration->marken = marken;
                stellen += spf_syn_parameter_aufteilen(speicher, &parameter, vor_marken) - 1;
            }
            else
            {
                spf_syn_marken_verboten(speicher, syntax, marken); // `?T | typ` gibt es zur Laufzeit nicht
            }

            if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
            {
                break;
            }
        }
    }
    syntax->markierungen = NULL; // Rückgabetyp und Rumpf markieren nichts

    if (könnte_routine_sein
    &&  spf_syn_glied(syntax, 0)->art == SPF_GLIED_RKLAMMER_ZU)
    {
        SPF_glied_t* klammer_zu = spf_syn_weiter(syntax, 1);

        for (g32 i = 0; i < bis_feld_anzahl(parameter); ++i)
        {
            SYN_knoten_t* param = bis_feld_zgr_element(parameter, i);
            if (syn_parameter_ist_c_variadisch(param))
            {
                if (i + 1 < bis_feld_anzahl(parameter) || bis_feld_anzahl(param->deklaration->namen) > 1 ||
                    Ausdruck_Gültig(param->deklaration->initialisierung))
                {
                    spf_diagnostik_melden_fehler_variadisch(
                        speicher, &syntax->diagnostik, param->spanne,
                        bis_text("Ein C-variadischer Parameter 'name | ...' muss der letzte sein, genau einen Namen haben und darf keinen Standardwert besitzen."));
                }
                continue;
            }
            if (!syn_parameter_ist_variadisch(param))
            {
                continue;
            }
            if (i + 1 < bis_feld_anzahl(parameter) || bis_feld_anzahl(param->deklaration->namen) > 1 ||
                Ausdruck_Gültig(param->deklaration->initialisierung))
            {
                spf_diagnostik_melden_fehler_variadisch(
                    speicher, &syntax->diagnostik, param->spanne,
                    bis_text("Ein variadischer Parameter '..T' muss der letzte sein, genau einen Namen haben und darf keinen Standardwert besitzen."));
            }
        }

        SYN_knoten_t* rückgabe = NULL;
        BIS_Feld(SYN_rückgabe_eintrag_t*) rückgaben = bis_feld_zgr(speicher, sizeof(SYN_rückgabe_eintrag_t));
        if (spf_syn_passt(syntax, SPF_GLIED_PFEIL))
        {
            if (spf_syn_ist_rückgabeliste(syntax))
            {
                rückgabe = spf_syn_rückgabeliste_einlesen(speicher, syntax, &rückgaben);
            }
            else
            {
                rückgabe = spf_syn_spezifizierung_einlesen(speicher, syntax);
                if (rückgabe == NULL)
                {
                    rückgabe = syn_spezifizierung_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
                }
                else if (Spezifizierung_Gültig(rückgabe))
                {
                    SYN_rückgabe_eintrag_t* re = syn_rückgabe_eintrag(
                        speicher, rückgabe->spanne, bis_text(""), rückgabe);
                    bis_feld_zgr_hinzufügen(speicher, &rückgaben, re);
                }
            }
        }
        else
        {
            rückgabe = syn_spezifizierung_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
        }

        SYN_knoten_t* einfang = spf_syn_einfang_einlesen(speicher, syntax);
        BIS_Feld(SYN_wobei_schranke_t*) wobei = spf_syn_wobei_einlesen(speicher, syntax);

        // `#export` oder `#export »name«` hinter der Signatur (k/ffi.md 5.6)
        w32 ist_export = false;
        BIS_text_t export_name = bis_text("");
        SPF_spanne_t export_spanne = spf_spanne();
        if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_EXPORT))
        {
            SPF_glied_t* raute = spf_syn_weiter(syntax, 2);
            ist_export = true;
            export_spanne = raute->spanne;
            if (syntax->export_sperre > 0)
            {
                spf_diagnostik_melden_fehler_fremd(speicher, &syntax->diagnostik, raute->spanne,
                    bis_text("'#export' gilt nur für eine Routine auf der obersten Ebene."));
            }
            if (spf_syn_ist(syntax, SPF_GLIED_TEXT, 0))
            {
                SYN_knoten_t* text = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
                if (text->art == AST_KNOTEN_AUSDRUCK_TEXT && text->ausdruck->text.wert.größe > 0)
                {
                    export_name = text->ausdruck->text.wert;
                }
                else
                {
                    spf_diagnostik_melden_fehler_fremd(speicher, &syntax->diagnostik, text->spanne,
                        bis_text("Nach '#export' steht der C-Name als Text, z. B. #export »addiere«."));
                }
            }
        }

        // `#prozessor /Avx2` hinter der Signatur (k/bündel.md 6.3)
        g32 prozessor = 0;
        SPF_spanne_t prozessor_spanne = spf_spanne();
        if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_PROZESSOR))
        {
            prozessor = spf_syn_prozessor_einlesen(speicher, syntax, &prozessor_spanne);
        }

        SYN_knoten_t* anpassen = NULL;
        if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_ANPASSEN))
        {
            anpassen = spf_syn_anpassen_einlesen(speicher, syntax, &markiert);
        }

        if (spf_syn_glied(syntax, 0)->art != SPF_GLIED_GKLAMMER_AUF)
        {
            if (anpassen != NULL)
            {
                spf_syn_generik_fehler(speicher, syntax, anpassen->spanne,
                    "Hinter dem Block von '#anpassen' folgt der Rumpf der Routine: F || (x | ?T) #anpassen { … } { … }.");
            }
            if (prozessor != 0)
            {
                spf_diagnostik_melden_fehler_fremd(speicher, &syntax->diagnostik, prozessor_spanne,
                    bis_text("'#prozessor' braucht eine Routine mit Rumpf: Es bestimmt, mit welchen Befehlen der übersetzt wird."));
            }
            if (bis_feld_anzahl(mit_anweisungen) > 0)
            {
                spf_diagnostik_melden_fehler_mit(
                    speicher, &syntax->diagnostik, klammer_auf->spanne,
                    bis_text("'mit' vor einem Parameter erfordert eine Routine mit Rumpf."));
            }
            if (einfang != NULL)
            {
                spf_diagnostik_melden_fehler_routinenwert(speicher, &syntax->diagnostik, einfang->spanne,
                    bis_text("Hinter 'mit (…)' folgt der Rumpf der Closure: (x | G32) -> G32 mit (n) { … }."));
            }
            // Bis zum letzten Glied der Signatur: Ergebnis, Schranken, `#export`
            const SPF_glied_t* ende = bis_feld_zgr_element(syntax->glieder, syntax->glied_index - 1);
            SPF_spanne_t spanne = spf_spanne_bereich(klammer_auf->spanne, ende->spanne);
            SYN_knoten_t* erg = syn_ausdruck_routine(
                speicher,
                spanne,
                parameter,
                rückgabe,
                syn_anweisung_ungültig(speicher, spf_spanne())
            );
            erg->ausdruck->routine.rückgaben = rückgaben;
            erg->ausdruck->routine.wobei_schranken = wobei;
            erg->ausdruck->routine.generik_parameter = markiert;
            erg->ausdruck->routine.ist_methode = ist_methode;
            erg->ausdruck->routine.ego_ist_zeiger = ego_ist_zeiger;
            erg->ausdruck->routine.ist_export = ist_export;
            erg->ausdruck->routine.export_name = export_name;
            erg->ausdruck->routine.export_spanne = export_spanne;

            return erg;
        }

        SYN_knoten_t* rumpf = NULL;
        if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_GKLAMMER_AUF)
        {
            syntax->export_sperre += 1; // Routinen im Rumpf sind nicht auf der obersten Ebene
            g32 rumpf_anfang = syntax->glied_index;
            rumpf = spf_syn_anweisung_einlesen(speicher, syntax);
            syntax->export_sperre -= 1;
            if (einfang != NULL)
            {
                spf_syn_einfang_benutzung_prüfen(speicher, syntax, einfang, rumpf_anfang, syntax->glied_index);
            }
        }

        if (bis_feld_anzahl(mit_anweisungen) > 0 && rumpf != NULL && rumpf->art == AST_KNOTEN_ANWEISUNG_BLOCK)
        {
            g32 anz = bis_feld_anzahl(rumpf->anweisung->block.anweisungen);
            for (g32 i = 0; i < anz; ++i)
            {
                bis_feld_zgr_hinzufügen(
                    speicher, &mit_anweisungen, bis_feld_zgr_element(rumpf->anweisung->block.anweisungen, i));
            }
            rumpf->anweisung->block.anweisungen = mit_anweisungen;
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
            erg->ausdruck->routine.prozessor = prozessor;
            erg->ausdruck->routine.prozessor_spanne = prozessor_spanne;
            erg->ausdruck->routine.anpassen = anpassen;
            erg->ausdruck->routine.einfang = einfang;
            erg->ausdruck->routine.rückgaben = rückgaben;
            erg->ausdruck->routine.wobei_schranken = wobei;
            erg->ausdruck->routine.generik_parameter = markiert;
            erg->ausdruck->routine.ist_methode = ist_methode;
            erg->ausdruck->routine.ego_ist_zeiger = ego_ist_zeiger;
            erg->ausdruck->routine.ist_export = ist_export;
            erg->ausdruck->routine.export_name = export_name;
            erg->ausdruck->routine.export_spanne = export_spanne;

            return erg;
        }
    }

    syntax->glied_index = vorheriger_index;
    return NULL;
}

static SYN_knoten_t*
spf_syn_routine_versuchen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_glied_t* klammer_auf)
{
    BIS_feld_t* vorher = syntax->markierungen;
    BIS_feld_t* vorher_anpassbar = syntax->anpassbar;
    syntax->anpassbar = NULL; // ein Lambda im Block von `#anpassen` hat sein eigenes `ergo`
    SYN_knoten_t* erg = spf_syn_routine_kern(speicher, syntax, klammer_auf);
    syntax->anpassbar = vorher_anpassbar;
    syntax->markierungen = vorher;
    return erg;
}

// Hinter '/' ist jedes Wort ein Name, auch ein Schlüsselwort: `s/wert`, `v/weiche()`, `{ /mit = 3 }`
static SYN_knoten_t*
spf_syn_name_hinter_pisa_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    if (!spf_syn_ist_reserviert(spf_syn_glied(syntax, 0)))
    {
        return spf_syn_basis_ausdruck_einlesen(speicher, syntax);
    }
    SPF_glied_t* name = spf_syn_weiter(syntax, 1);
    return syn_ausdruck_bezeichner(speicher, name->spanne, name->text);
}

// Steht in `{ … }` hier ein Feld `/name = …` und nicht der Fall einer variante (`/Sonne`, `/Etwas(3)`)?
// Folgt ohne '=' gleich ein Wert (`/x 3`, `/x: 3`), ist auch ein Feld gemeint: Dann fehlt das '='.
static w32
spf_syn_ist_feldzuweisung(SPF_syntax_t* syntax)
{
    return spf_syn_ist(syntax, SPF_GLIED_PISA, 0) &&
           (!spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1) ||
            spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, 2) ||
            spf_syn_ist(syntax, SPF_GLIED_DOPPELPUNKT, 2) ||
            spf_syn_ist(syntax, SPF_GLIED_GANZZAHL, 2) ||
            spf_syn_ist(syntax, SPF_GLIED_DEZIMALZAHL, 2) ||
            spf_syn_ist(syntax, SPF_GLIED_TEXT, 2));
}

static SYN_knoten_t*
spf_syn_kompositum_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* klammer_auf = spf_syn_weiter(syntax, 1);
    w32 ist_benamt = false;
    w32 import_argumente = syntax->in_import_argumenten;
    syntax->in_import_argumenten = false;

    BIS_Feld(SYN_ausdruck_kompositum_eigenschaft_t*) eigenschaften = bis_feld_zgr(speicher, sizeof(SYN_ausdruck_kompositum_eigenschaft_t));
    if (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0))
    {
        while (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
        {
            g32 vorher_index = syntax->glied_index;
            // Nach einem Feld und beim Import folgen nur Felder, dort fehlt sonst das '='
            w32 ist_feld = spf_syn_ist_feldzuweisung(syntax) ||
                ((ist_benamt || import_argumente) && spf_syn_ist(syntax, SPF_GLIED_PISA, 0));
            if (ist_feld)
            {
                spf_syn_weiter(syntax, 1);
                ist_benamt = true;

                SYN_knoten_t* a = spf_syn_name_hinter_pisa_einlesen(speicher, syntax);
                spf_syn_erwarte(speicher, syntax, SPF_GLIED_ZUWEISUNG);

                g32 wert_anfang = syntax->glied_index;
                SYN_knoten_t* ausdruck = import_argumente
                    ? spf_syn_argument_einlesen(speicher, syntax)
                    : spf_syn_ausdruck_einlesen(speicher, syntax);
                if (a->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
                {
                    SPF_spanne_t spanne = spf_spanne_bereich(a->spanne, ausdruck->spanne);
                    SYN_ausdruck_kompositum_eigenschaft_t* eigenschaft = syn_ausdruck_kompositum_eigenschaft(
                        speicher,
                        spanne,
                        a->ausdruck->bezeichner.wert,
                        ausdruck,
                        ist_benamt);
                    eigenschaft->glied_anfang = wert_anfang;
                    eigenschaft->glied_ende = syntax->glied_index;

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

    SPF_glied_t* klammer_zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_ZU);

    SYN_knoten_t* spezifizierung = NULL;
    if (spf_syn_passt(syntax, SPF_GLIED_KLEINER))
    {
        spezifizierung = spf_syn_spezifizierung_einlesen(speicher, syntax);
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_GRÖẞER);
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
}

static SYN_knoten_t*
spf_syn_bezeichner_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_glied_t* t)
{
    if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_UNDEFINIERT, 0))
    {
        SPF_glied_t* sw = spf_syn_weiter(syntax, 1);
        return syn_ausdruck_undefiniert(speicher, sw->spanne);
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WEICHE, 0))
    {
        SYN_knoten_t* weiche = spf_syn_weiche_ausdruck_einlesen(speicher, syntax);
        spf_syn_weiche_arme_als_werte(speicher, weiche->ausdruck->weiche.muster);
        return weiche;
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_SCHABLONE, 0) &&
        spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 1))
    {
        SPF_glied_t* anfang = spf_syn_weiter(syntax, 1);
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_AUF);

        BIS_Feld(SYN_knoten_t) eigenschaften = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
        for (;;)
        {
            SYN_knoten_t* eigenschaft = spf_syn_mitglied_einlesen(speicher, syntax, false);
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

        SPF_glied_t* klammer_zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_ZU);
        SPF_spanne_t ende_spanne = klammer_zu != NULL ? klammer_zu->spanne : spf_syn_glied(syntax, 0)->spanne;

        SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, ende_spanne);
        SYN_knoten_t* erg = syn_ausdruck_schablone(
            speicher,
            spanne,
            eigenschaften
        );

        return erg;
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_VEREINIGUNG, 0) &&
        spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 1))
    {
        SPF_glied_t* anfang = spf_syn_weiter(syntax, 1);
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_AUF);

        BIS_Feld(SYN_knoten_t) eigenschaften = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
        for (;;)
        {
            SYN_knoten_t* eigenschaft = spf_syn_mitglied_einlesen(speicher, syntax, false);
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

        SPF_glied_t* klammer_zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_ZU);
        SPF_spanne_t ende_spanne = klammer_zu != NULL ? klammer_zu->spanne : spf_syn_glied(syntax, 0)->spanne;

        SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, ende_spanne);
        SYN_knoten_t* erg = syn_ausdruck_vereinigung(
            speicher,
            spanne,
            eigenschaften
        );

        return erg;
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_VARIANTE, 0) &&
             (spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 1) ||
              spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_AUF, 1)))
    {
        SPF_glied_t* anfang = spf_syn_weiter(syntax, 1);
        SYN_knoten_t* tag_typ = NULL;
        if (spf_syn_passt(syntax, SPF_GLIED_RKLAMMER_AUF))
        {
            tag_typ = spf_syn_spezifizierung_einlesen(speicher, syntax);
            spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_ZU);
        }

        spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_AUF);
        BIS_Feld(SYN_variante_eintrag_t*) einträge = bis_feld_zgr(speicher, sizeof(SYN_variante_eintrag_t));

        while (spf_syn_listen_element(speicher, syntax, &einträge, SPF_LISTE_VARIANTE))
        {
        }

        SPF_glied_t* klammer_zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_ZU);
        SPF_spanne_t ende_spanne = klammer_zu != NULL ? klammer_zu->spanne : spf_syn_glied(syntax, 0)->spanne;
        SPF_spanne_t spanne = spf_spanne_bereich(anfang->spanne, ende_spanne);
        SYN_knoten_t* erg = syn_ausdruck_variante(speicher, spanne, tag_typ, einträge);
        w32 hat_bedingt = false;
        for (g32 i = 0; i < bis_feld_anzahl(einträge); ++i)
        {
            SYN_variante_eintrag_t* e = bis_feld_zgr_element(einträge, i);
            hat_bedingt = hat_bedingt || e->art == SYN_VARIANTE_EINTRAG_BEDINGT
                || (e->art == SYN_VARIANTE_EINTRAG_FELDER && spf_syn_hat_bedingt(e->felder));
        }
        if (hat_bedingt)
        {
            spf_syn_liste_abschließen(
                speicher, syntax, SPF_LISTE_VARIANTE, &erg->ausdruck->variante.einträge, NULL);
        }
        return erg;
    }
    else
    {
        spf_syn_weiter(syntax, 1);
        SYN_knoten_t* erg = syn_ausdruck_bezeichner(speicher, t->spanne, t->text);
        erg->ausdruck->bezeichner.ist_eskapiert = t->ist_eskapiert;

        return erg;
    }
}

// Steht in der Zeile von `spanne` schon ein Fehler? Beim Aufsetzen nach einem Fehler liest der Parser
// Glied für Glied weiter; ein weiteres »Ausdruck erwartet« sagt dort nichts Neues.
static w32
spf_syn_zeile_schon_gemeldet(const SPF_syntax_t* syntax, SPF_spanne_t spanne)
{
    g32 anzahl = bis_feld_anzahl(syntax->diagnostik.meldungen);
    if (anzahl < 1 || spf_stelle_text(&spanne.von).daten == NULL)
    {
        return false;
    }
    SPF_meldung_t* letzte = bis_feld_zgr_element(syntax->diagnostik.meldungen, anzahl - 1);
    if (letzte->fehler->schwere != SPF_DIAGNOSTIK_SCHWERE_FEHLER ||
        letzte->spanne.von.versatz > spanne.von.versatz)
    {
        return false;
    }
    for (g32 i = letzte->spanne.von.versatz; i < spanne.von.versatz; ++i)
    {
        if (spf_stelle_text(&spanne.von).daten[i] == '\n')
        {
            return false;
        }
    }
    return true;
}

SYN_knoten_t*
spf_syn_basis_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* t = spf_syn_glied(syntax, 0);
    if (t->art == SPF_GLIED_EIGEN)
    {
        return spf_erweiterung_lesen(syntax, SSS_ORT_AUSDRUCK, NULL);
    }
    if (t->art == SPF_GLIED_EINSATZ)
    {
        SYN_knoten_t* einsatz = spf_erweiterung_einsatz(syntax, AST_KNOTEN_KATEGORIE_AUSDRUCK);
        if (einsatz != NULL)
        {
            return einsatz;
        }
    }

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
            if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_EINFÜGEN))
            {
                return spf_syn_einfügen_ausdruck_einlesen(speicher, syntax);
            }
            if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_CODE))
            {
                return spf_syn_code_einlesen(speicher, syntax);
            }
            if (spf_syn_ist_lücke(syntax))
            {
                return spf_syn_lücke_ablehnen(speicher, syntax);
            }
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

                SYN_knoten_t* argumente =
                    spf_syn_import_argumente_einlesen(speicher, syntax, dateiname->ausdruck->text.wert);
                SPF_spanne_t spanne = spf_spanne_bereich(
                    raute->spanne, argumente != NULL ? argumente->spanne : dateiname->spanne);
                SYN_knoten_t* erg = syn_ausdruck_import(
                    speicher,
                    spanne,
                    raute,
                    dateiname->ausdruck->text.wert
                );
                erg->ausdruck->import.argumente = argumente;

                return erg;
            }

            else if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_BEZEICHNER &&
                bis_text_ist_gleich(spf_syn_glied(syntax, 0)->text, bis_text(SCHLÜSSELWORT_EINBETTEN)))
            {
                spf_syn_weiter(syntax, 1);

                SYN_knoten_t* dateiname = spf_syn_basis_ausdruck_einlesen(speicher, syntax);
                SPF_spanne_t spanne = spf_spanne_bereich(raute->spanne, dateiname->spanne);
                if (dateiname->art != AST_KNOTEN_AUSDRUCK_TEXT || dateiname->ausdruck->text.wert.größe == 0)
                {
                    spf_diagnostik_melden_fehler(speicher, &syntax->diagnostik, spanne,
                        spf_fehler(speicher,
                            bis_text("#einbetten erwartet ein nicht-leeres Textliteral als Dateipfad."),
                            SPF_FEHLER_KENNUNG_DATEI_EINLESEN));
                    return syn_ausdruck_ungültig(speicher, spanne);
                }

                return syn_ausdruck_einbetten(
                    speicher,
                    spanne,
                    dateiname->ausdruck->text.wert,
                    syntax->quelle);
            }

            else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_PRÄGEN, 0))
            {
                return spf_syn_prägen_einlesen(speicher, syntax, raute);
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
            erg->ausdruck->ganzzahl.bitmuster = t->gz.basis != 10;
            erg->ausdruck->ganzzahl.hoch = t->gz.hoch;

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

        case SPF_GLIED_PISA:
        {
            if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1))
            {
                SPF_glied_t* schräg = spf_syn_weiter(syntax, 1);
                SPF_glied_t* name = spf_syn_weiter(syntax, 1);
                SPF_spanne_t spanne = spf_spanne_bereich(schräg->spanne, name->spanne);
                return syn_ausdruck_variante_kurz(speicher, spanne, name->text);
            }
        } break;

        case SPF_GLIED_BEZEICHNER:
        {
            return spf_syn_bezeichner_ausdruck_einlesen(speicher, syntax, t);
        } break;

        case SPF_GLIED_TEXT:
        {
            spf_syn_weiter(syntax, 1);
            SYN_knoten_t* erg = syn_ausdruck_text(speicher, t->spanne, t->text);

            return erg;
        } break;

        case SPF_GLIED_RKLAMMER_AUF:
        {
            // UFCS / Assoziierter Typ-Ausdruck: `(Typ als Vertrag)`
            if (spf_syn_ist_typ_als_klammer(syntax))
            {
                SPF_glied_t* k_auf = spf_syn_weiter(syntax, 1);
                SYN_knoten_t* typ_spez = spf_syn_spezifizierung_einlesen(speicher, syntax);
                spf_syn_weiter(syntax, 1); // 'als'
                SYN_knoten_t* vertrag_spez = spf_syn_spezifizierung_einlesen(speicher, syntax);
                SPF_glied_t* k_zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_ZU);
                SPF_spanne_t ende = k_zu != NULL ? k_zu->spanne : vertrag_spez->spanne;
                return syn_ausdruck_typ_als(speicher, spf_spanne_bereich(k_auf->spanne, ende), typ_spez, vertrag_spez);
            }

            SPF_glied_t* klammer_auf = spf_syn_weiter(syntax, 1);

            SYN_knoten_t* routine = spf_syn_routine_versuchen(speicher, syntax, klammer_auf);
            if (routine != NULL)
            {
                return routine;
            }

            SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);

            SPF_glied_t* klammer_zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_ZU);

            SPF_spanne_t ende_spanne = klammer_zu != NULL ? klammer_zu->spanne : spf_syn_glied(syntax, 0)->spanne;
            SPF_spanne_t spanne = spf_spanne_bereich(klammer_auf->spanne, ende_spanne);
            SYN_knoten_t* erg = syn_ausdruck_klammer(
                speicher,
                spanne,
                ausdruck
            );
            spf_syn_schieben_klammer_merken(syntax, ausdruck, spanne);

            return erg;
        } break;

        case SPF_GLIED_GKLAMMER_AUF:
        {
            return spf_syn_kompositum_ausdruck_einlesen(speicher, syntax);
        } break;

        default:
        {
            // Nicht-Ausdruck-Glieder liefern unten ungültigen Ausdruck
        } break;
    }

    // Hier muss ein Ausdruck stehen: sofort melden, sonst gälte etwa ein fehlender Anfangswert als keiner
    SPF_glied_t* statt = spf_syn_glied(syntax, 0);
    if (!spf_syn_zeile_schon_gemeldet(syntax, statt->spanne))
    {
        spf_diagnostik_melden_fehler_ausdruck_erwartet(speicher, &syntax->diagnostik, statt->spanne, statt);
    }
    SYN_knoten_t* ungültig = syn_ausdruck_ungültig(speicher, statt->spanne);
    ungültig->fehler_gemeldet = true;
    return ungültig;
}
// }}}
// spezifizierung {{{
static SYN_knoten_t*
spf_syn_spezifizierung_einlesen_kern(BIS_speicher_t* speicher, SPF_syntax_t* syntax);

SYN_knoten_t*
spf_syn_spezifizierung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    if (!spf_syn_tiefe_betreten(speicher, syntax))
    {
        return syn_spezifizierung_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
    }

    SYN_knoten_t* erg = spf_syn_spezifizierung_einlesen_kern(speicher, syntax);
    spf_syn_tiefe_verlassen(syntax);
    return erg;
}

static void
spf_syn_spezifizierung_typ_argumente_einlesen(
    BIS_speicher_t* speicher,
    SPF_syntax_t* syntax,
    SYN_knoten_t* vorlage,
    BIS_text_t vorlage_name,
    BIS_Feld(SYN_knoten_t*)* typ_argumente)
{
    if (!spf_syn_passt(syntax, SPF_GLIED_EKLAMMER_AUF))
    {
        return;
    }
    while (!spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
    {
        SYN_knoten_t* arg = NULL;
        SPF_glied_t* g0 = spf_syn_glied(syntax, 0);
        if (g0->art == SPF_GLIED_GANZZAHL || g0->art == SPF_GLIED_MINUS ||
            spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WAHR, 0) ||
            spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_UNWAHR, 0))
        {
            arg = spf_syn_ausdruck_einlesen(speicher, syntax);
        }
        else
        {
            // `Name[?X]` bzw. `Modul/Name[?X]` ohne Schranke: ob X Typ oder Konstante ist, steht erst in der Vorlage
            w32 offen = spf_syn_ist(syntax, SPF_GLIED_FRAGEZEICHEN, 0) &&
                        spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1) &&
                        (spf_syn_ist(syntax, SPF_GLIED_STRICHPUNKT, 2) ||
                         spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_ZU, 2));
            arg = spf_syn_spezifizierung_einlesen(speicher, syntax);
            if (offen && syntax->markierungen != NULL)
            {
                for (g32 i = 0; i < bis_feld_anzahl(*syntax->markierungen); ++i)
                {
                    SYN_generik_param_t* gp = bis_feld_zgr_element(*syntax->markierungen, i);
                    if (arg->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER &&
                        bis_text_ist_gleich(gp->name, arg->spezifizierung->bezeichner.name))
                    {
                        gp->vorlage_name = vorlage_name;
                        gp->vorlage_spez = vorlage;
                        gp->vorlage_index = bis_feld_anzahl(*typ_argumente);
                    }
                }
            }
        }
        bis_feld_zgr_hinzufügen(speicher, typ_argumente, arg);
        if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
        {
            break;
        }
    }
    SPF_glied_t* zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_EKLAMMER_ZU);
    if (zu != NULL)
    {
        vorlage->spanne = spf_spanne_bereich(vorlage->spanne, zu->spanne);
    }
}

static SYN_knoten_t*
spf_syn_spezifizierung_einlesen_kern(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    if (spf_syn_ist(syntax, SPF_GLIED_EIGEN, 0))
    {
        return spf_erweiterung_lesen(syntax, SSS_ORT_TYP, NULL);
    }
    if (spf_syn_ist(syntax, SPF_GLIED_EINSATZ, 0))
    {
        SYN_knoten_t* einsatz = spf_erweiterung_einsatz(syntax, AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG);
        if (einsatz != NULL)
        {
            return einsatz;
        }
    }

    if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_EINFÜGEN))
    {
        spf_syn_bedingt_melden(speicher, syntax, spf_spanne_bereich(
            spf_syn_glied(syntax, 0)->spanne, spf_syn_glied(syntax, 1)->spanne),
            bis_text("#einfügen steht nicht an der Stelle eines Typs."));
        w32 nachlesen = syntax->nachlesen;
        syntax->nachlesen = true;
        SYN_knoten_t* gelesen = spf_syn_einfügen_ausdruck_einlesen(speicher, syntax);
        syntax->nachlesen = nachlesen;
        return syn_spezifizierung_ungültig(speicher, gelesen->spanne);
    }

    // `?T`: diese Stelle bestimmt T; `| Vertrag` dahinter schränkt ein
    if (spf_syn_ist(syntax, SPF_GLIED_FRAGEZEICHEN, 0))
    {
        SPF_glied_t* zeichen = spf_syn_weiter(syntax, 1);
        SPF_glied_t* name = spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0) ? spf_syn_weiter(syntax, 1) : NULL;
        if (name == NULL)
        {
            spf_syn_generik_fehler(speicher, syntax, zeichen->spanne, "Hinter '?' steht ein Name, z. B. ?T.");
            return syn_spezifizierung_ungültig(speicher, zeichen->spanne);
        }
        SYN_knoten_t* erg = syn_spezifizierung_bezeichner(speicher, name->spanne, name->text);
        erg->spezifizierung->bezeichner.typ_argumente = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
        erg->spezifizierung->ist_bestimmend = true;
        SYN_generik_param_t* gp = spf_syn_markierung_anlegen(
            speicher, syntax, name, false, spf_spanne_bereich(zeichen->spanne, name->spanne));
        if (spf_syn_passt(syntax, SPF_GLIED_BALKEN))
        {
            spf_syn_schranken_einlesen(speicher, syntax, gp);
        }
        return erg;
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_KONST, 0))
    {
        SPF_glied_t* sw = spf_syn_weiter(syntax, 1);
        SYN_knoten_t* basis = spf_syn_spezifizierung_einlesen(speicher, syntax);
        if (!Spezifizierung_Gültig(basis))
        {
            return syn_spezifizierung_ungültig(speicher, sw->spanne);
        }
        spf_syn_konst_melden(speicher, syntax, sw->spanne);
        return basis;
    }

    else if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_STERN)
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

        if (spf_syn_ist(syntax, SPF_GLIED_STERN, 0) && spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_ZU, 1))
        {
            spf_syn_weiter(syntax, 2); // '*' ']'
            SYN_knoten_t* basis = spf_syn_spezifizierung_einlesen(speicher, syntax);
            if (!Spezifizierung_Gültig(basis))
            {
                return syn_spezifizierung_ungültig(speicher, klammer_auf->spanne);
            }
            SPF_spanne_t spanne = spf_spanne_bereich(klammer_auf->spanne, basis->spanne);
            SYN_knoten_t* erg = syn_spezifizierung_zeiger(speicher, spanne, basis);
            erg->spezifizierung->zeiger.ist_mehrfach = true;
            return erg;
        }

        SYN_knoten_t* ausdruck = NULL;
        w32 bestimmt_länge = spf_syn_ist(syntax, SPF_GLIED_FRAGEZEICHEN, 0) &&
                             spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1) &&
                             spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_ZU, 2);
        if (bestimmt_länge) // `[?N]T`
        {
            SPF_glied_t* zeichen = spf_syn_weiter(syntax, 1);
            SPF_glied_t* name = spf_syn_weiter(syntax, 1);
            spf_syn_markierung_anlegen(speicher, syntax, name, true, spf_spanne_bereich(zeichen->spanne, name->spanne));
            ausdruck = syn_ausdruck_bezeichner(speicher, name->spanne, name->text);
        }
        else if (spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_ZU, 0))
        {
            // `[]T`: eine Sicht, die Länge fehlt mit Absicht
            ausdruck = syn_ausdruck_ungültig(speicher, spf_syn_glied(syntax, 0)->spanne);
        }
        else
        {
            ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
        }
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_EKLAMMER_ZU);
        SYN_knoten_t* basis = spf_syn_spezifizierung_einlesen(speicher, syntax);

        SPF_spanne_t spanne = spf_spanne_bereich(klammer_auf->spanne, basis->spanne);
        SYN_knoten_t* erg = syn_spezifizierung_feld(
            speicher,
            spanne,
            basis,
            ausdruck
        );
        erg->spezifizierung->index_bestimmend = bestimmt_länge;

        return erg;
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_DYN, 0))
    {
        SPF_glied_t* sw = spf_syn_weiter(syntax, 1);
        SYN_knoten_t* vspez = spf_syn_spezifizierung_einlesen(speicher, syntax);
        return syn_spezifizierung_dyn(speicher, spf_spanne_bereich(sw->spanne, vspez->spanne), vspez);
    }

    else if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_FREMD, 0) &&
             spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_AUF, 1))
    {
        // `fremd (…) -> R`: ein C-Funktionszeiger (k/ffi.md 5.7)
        SPF_glied_t* sw = spf_syn_weiter(syntax, 1);
        SYN_knoten_t* erg = spf_syn_spezifizierung_einlesen(speicher, syntax);
        if (erg->art == AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE)
        {
            erg->spezifizierung->routine.ist_fremd = true;
            erg->spanne = spf_spanne_bereich(sw->spanne, erg->spanne);
        }
        else
        {
            spf_diagnostik_melden_fehler_fremd(speicher, &syntax->diagnostik,
                spf_spanne_bereich(sw->spanne, erg->spanne),
                bis_text("Nach 'fremd' steht in einem Typ eine Signatur '(…) -> R'."));
        }
        return erg;
    }

    else if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_RKLAMMER_AUF && spf_syn_ist_typ_als_klammer(syntax))
    {
        SPF_glied_t* k_auf = spf_syn_weiter(syntax, 1);
        SYN_knoten_t* typ_spez = spf_syn_spezifizierung_einlesen(speicher, syntax);
        spf_syn_weiter(syntax, 1); // 'als'
        SYN_knoten_t* vertrag_spez = spf_syn_spezifizierung_einlesen(speicher, syntax);
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_ZU);
        if (spf_syn_passt(syntax, SPF_GLIED_PISA))
        {
            SPF_glied_t* feld = spf_syn_erwarte(speicher, syntax, SPF_GLIED_BEZEICHNER);
            if (feld != NULL)
            {
                return syn_spezifizierung_assoziiert(
                    speicher, spf_spanne_bereich(k_auf->spanne, feld->spanne),
                    typ_spez, vertrag_spez, feld->text);
            }
        }
        return typ_spez;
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

                // `x | T` und `x, y | T`: Der Typ kennt nur, wie viele es sind
                g32 namen = 0;
                while (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 2 * namen) &&
                       spf_syn_ist(syntax, SPF_GLIED_KOMMA, 2 * namen + 1))
                {
                    namen += 1;
                }
                if (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 2 * namen) &&
                    spf_syn_ist(syntax, SPF_GLIED_BALKEN, 2 * namen + 1))
                {
                    namen += 1;
                    spf_syn_weiter(syntax, 2 * namen);
                }
                else
                {
                    namen = 1; // nur der Typ
                }

                SYN_knoten_t* spez = spf_syn_spezifizierung_einlesen(speicher, syntax);
                for (g32 i = 0; i < namen && spez->art != AST_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG; ++i)
                {
                    bis_feld_zgr_hinzufügen(speicher, &parameter, i == 0 ? spez : syn_knoten_klonen(speicher, spez));
                }

                if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
                {
                    break;
                }
            }
        }

        SPF_glied_t* klammer_zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_ZU);
        SPF_spanne_t bis = klammer_zu != NULL ? klammer_zu->spanne : spf_syn_glied(syntax, 0)->spanne;

        SYN_knoten_t* rückgabe = NULL;
        BIS_Feld(SYN_rückgabe_eintrag_t*) rückgaben = bis_feld_zgr(speicher, sizeof(SYN_rückgabe_eintrag_t));
        if (spf_syn_passt(syntax, SPF_GLIED_PFEIL))
        {
            if (spf_syn_ist_rückgabeliste(syntax))
            {
                rückgabe = spf_syn_rückgabeliste_einlesen(speicher, syntax, &rückgaben);
                bis = spf_syn_glied(syntax, -1)->spanne;
                for (g32 i = 0; i < bis_feld_anzahl(rückgaben); ++i)
                {
                    SYN_rückgabe_eintrag_t* r = bis_feld_zgr_element(rückgaben, i);
                    if (r->standard != NULL)
                    {
                        spf_diagnostik_melden_fehler_routinenwert(speicher, &syntax->diagnostik, r->standard->spanne,
                            bis_text("Ein Standardwert steht an der Routine, nicht in einem Routinentyp."));
                        r->standard = NULL;
                    }
                }
            }
            else
            {
                rückgabe = spf_syn_spezifizierung_einlesen(speicher, syntax);
                bis = rückgabe->spanne;
            }
        }
        else
        {
            rückgabe = syn_spezifizierung_ungültig(speicher, spf_spanne());
        }

        SYN_knoten_t* erg = syn_spezifizierung_routine(
            speicher,
            spf_spanne_bereich(klammer_auf->spanne, bis),
            parameter,
            rückgabe);
        erg->spezifizierung->routine.rückgaben = rückgaben;

        return erg;
    }

    else if (spf_syn_glied(syntax, 0)->art == SPF_GLIED_BEZEICHNER)
    {
        SPF_glied_t* name = spf_syn_weiter(syntax, 1);

        SYN_knoten_t* erg = syn_spezifizierung_bezeichner(
            speicher,
            name->spanne,
            name->text);
        erg->spezifizierung->bezeichner.typ_argumente = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));

        // Optionale Generik-Argumente: `Liste[T]`, `Option[g32]`, `Matrix[d32; 4]`
        spf_syn_spezifizierung_typ_argumente_einlesen(
            speicher, syntax, erg, name->text, &erg->spezifizierung->bezeichner.typ_argumente);

        // Optionaler assoziierter Typ oder Modultyp: `Ego/Element`, `T/Element`, `Modul/Typ`, `Modul/Typ[T; N]`
        while (spf_syn_ist(syntax, SPF_GLIED_PISA, 0) && spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1))
        {
            spf_syn_weiter(syntax, 1); // '/'
            SPF_glied_t* feld = spf_syn_weiter(syntax, 1);
            erg = syn_spezifizierung_assoziiert(
                speicher, spf_spanne_bereich(erg->spanne, feld->spanne), erg, NULL, feld->text);
            spf_syn_spezifizierung_typ_argumente_einlesen(
                speicher, syntax, erg, feld->text, &erg->spezifizierung->assoziiert.typ_argumente);
        }

        return erg;
    }

    return syn_spezifizierung_ungültig(speicher, spf_spanne());
}
// }}}
// hilfsfunktionen {{{
// Liest das verlangte Glied; fehlt es, wird das gemeldet (je Zeile einmal). Wer nur probiert, nimmt `spf_syn_passt`.
SPF_glied_t*
spf_syn_erwarte(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_glied_art_e art)
{
    if (spf_syn_glied(syntax, 0)->art == art)
    {
        SPF_glied_t* erg = spf_syn_glied(syntax, 0);
        spf_syn_weiter(syntax, 1);

        return erg;
    }

    SPF_glied_t* g = spf_syn_glied(syntax, 0);
    // Ein fehlender Punkt steht hinter dem letzten gelesenen Glied, oft eine Zeile darüber
    SPF_spanne_t spanne = art == SPF_GLIED_PUNKT && syntax->glied_index > 0
        ? spf_syn_glied(syntax, -1)->spanne
        : g->spanne;
    if (!spf_syn_zeile_schon_gemeldet(syntax, g->spanne) && !spf_syn_zeile_schon_gemeldet(syntax, spanne))
    {
        spf_diagnostik_melden_fehler_glied_erwartet(speicher, &syntax->diagnostik, spanne, art, g);
    }
    return NULL;
}

SPF_glied_t*
spf_syn_glied_an(const SPF_syntax_t* syntax, g32 index)
{
    if (index < 0 || index >= bis_feld_anzahl(syntax->glieder))
    {
        return NULL;
    }

    BIS_feld_block_t* block = syntax->glied_block;
    g32 ab = syntax->glied_block_ab;
    if (block == NULL)
    {
        block = syntax->glieder.anfang;
        ab = 0;
    }
    if (index < ab || index >= ab + block->anzahl)
    {
        while (index < ab)
        {
            block = block->vorgänger;
            ab -= block->anzahl;
        }
        while (index >= ab + block->anzahl)
        {
            ab += block->anzahl;
            block = block->nachfolger;
        }
        // Nur ein Merker: Für den Aufrufer bleibt die Analyse unverändert
        SPF_syntax_t* merker = (SPF_syntax_t*)syntax;
        merker->glied_block = block;
        merker->glied_block_ab = ab;
    }
    return (SPF_glied_t*)block->daten + (index - ab);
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

    SPF_glied_t* erg = spf_syn_glied_an(syntax, index);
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
    // Optionale Generik-Parameter: `Liste[T] || schablone`, `Option[T] || variante`
    if (spf_syn_ist(syntax, SPF_GLIED_EKLAMMER_AUF, versatz))
    {
        g32 tiefe = 0;
        for (g32 k = versatz; k < versatz + 128; ++k)
        {
            SPF_glied_t* g = spf_syn_glied(syntax, k);
            if (g == NULL || g->art == SPF_GLIED_ENDE) return false;
            if (g->art == SPF_GLIED_EKLAMMER_AUF) tiefe += 1;
            else if (g->art == SPF_GLIED_EKLAMMER_ZU)
            {
                tiefe -= 1;
                if (tiefe == 0)
                {
                    versatz = k + 1;
                    break;
                }
            }
        }
        return spf_syn_ist(syntax, SPF_GLIED_BALKEN, versatz);
    }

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
            (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WENN, 0) ||
             spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_FÜR, 0) ||
             spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_SOLANGE, 0) ||
             spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WEICHE, 0) ||
             spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_ERGO, 0) ||
             spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WERT, 0) ||
             spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_FINAL, 0) ||
             spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_IMPL, 0) ||
             spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_MIT, 0) ||
             spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_ANNAHME, 0) ||
             spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_UNERREICHBAR, 0) ||
             spf_syn_ist_deklarations_anfang(syntax)))
        {
            return;
        }

        spf_syn_weiter(syntax, 1);
    }
}

w32
spf_syn_ist(SPF_syntax_t* syntax, SPF_glied_art_e art, g32 versatz)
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
spf_syn_passt(SPF_syntax_t* syntax, SPF_glied_art_e art)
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
        case SPF_GLIED_BALKEN:         return AST_AUSDRUCK_BINÄR_ERFÜLLT;
        case SPF_GLIED_PLUS:           return AST_AUSDRUCK_BINÄR_ADDITION;
        case SPF_GLIED_MINUS:          return AST_AUSDRUCK_BINÄR_SUBTRAKTION;
        case SPF_GLIED_STERN:          return AST_AUSDRUCK_BINÄR_MULTIPLIKATION;
        case SPF_GLIED_PLUS_PROZENT:   return AST_AUSDRUCK_BINÄR_ADD_UMBRUCH;
        case SPF_GLIED_MINUS_PROZENT:  return AST_AUSDRUCK_BINÄR_SUB_UMBRUCH;
        case SPF_GLIED_STERN_PROZENT:  return AST_AUSDRUCK_BINÄR_MUL_UMBRUCH;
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
