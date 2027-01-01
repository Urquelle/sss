// Auflösung von `#wenn` und Übersetzungszeit-Konstanten (k/conditional-compilation.md Abschnitte 3 und 5).
//
// Jede Bedingung und jede Konstante wird in einem eigenen Teilprogramm ausgewertet: die dafür
// benötigten Deklarationen (über die Namen in ihren Gliedern bestimmt) werden erneut eingelesen,
// semantisch geprüft und der Ausdruck wie ein »#!« in der VM ausgeführt. Fremder Code ist dabei nie
// erlaubt. So bleibt der eigentliche Syntaxbaum unberührt, bis alle Entscheidungen feststehen.
//
// `#wenn` wird in Runden entschieden: eine Bedingung wartet, solange ein anderes offenes `#wenn`
// einen Namen deklarieren kann, den sie braucht. Entschieden wird erst am Ende einer Runde, darum
// hängt das Ergebnis nicht von der Reihenfolge im Quelltext ab.
//
// `#einfügen` (k/code-generation.md) kommt in denselben Runden dran. Was sein Text deklariert, weiß vorher niemand.
// Solange noch eines offen ist, zählt darum nur, was gelingt: Scheitert eine Auswertung, versucht es die nächste
// Runde noch einmal, und erst wenn gar nichts mehr vorangeht, wird der Fehler gemeldet. Steht es in einem Ausdruck,
// deklariert es nichts: Dann wartet nur, wozu dieser Ausdruck gehört.
//
// Wird nach comptime.c eingebunden (nutzt den Parser, die Semantik und die VM).

#include "spf/bedingt.h"

#include "spf/comptime.h"
#include "spf/einfügung.h"
#include "spf/modul.h"
#include "spf/semantik.h"
#include "spf/syntax.h"

#include <stdio.h>
#include <string.h>

// Eine Endlosschleife fällt damit nach unter 0,1 s auf, rein interpretiert nach etwa zwei Sekunden (gerechnet)
#define BED_MAX_SCHRITTE 50000000ULL
// Mindestens so viele für den Text eines `#einfügen`, auch im Sprachserver
#define BED_MAX_SCHRITTE_EINFÜGEN 1000000ULL

typedef enum BED_ergebnis_e
{
    BED_OK,
    BED_BLOCKIERT, // wartet auf ein anderes `#wenn`
    BED_FEHLER,    // gemeldet
} BED_ergebnis_e;

typedef struct BED_name_t
{
    BIS_text_t name;
    w32 direkt; // steht in der Bedingung bzw. im Ausdruck selbst
    w32 ohne_impl; // `TypGröße(Name)`: die `impl` des Typs spielen keine Rolle
    w32 nur_impl;  // Name eines übergebenen Typs: im Modul kann er etwas anderes bedeuten
} BED_name_t;

typedef BIS_SegmentFeld(BED_name_t) BED_namen_t;
typedef BIS_SegmentFeld(SYN_knoten_t*) BED_knoten_t;
typedef BIS_SegmentFeld(BIS_text_t) BED_texte_t;

typedef struct BED_benutzt_t
{
    BIS_text_t name;
    const SYN_knoten_t* eigentümer; // Deklaration der Dateiebene, in der die Entscheidung fiel, oder NULL
} BED_benutzt_t;

// Der Lauf eines `#anpassen` (anpassen.c)
typedef struct BED_anpassung_t
{
    SYN_knoten_t* block;
    BIS_text_t rahmen; // Quelltext der Deklarationen um den Block herum
    const SPF_teilprogramm_t* teil; // danach: das Teilprogramm
} BED_anpassung_t;

// Eine Auswertung mit aufgebautem Importeur (bedingt_geber.c), über alle ihre Anläufe
typedef struct BED_ruf_t
{
    BED_texte_t namen;    // alles hinter '/'
    BED_texte_t verlangt; // Rümpfe, an denen ein Anlauf hielt
    BED_texte_t gründe;   // warum es Rümpfe nicht gibt: Meldungen, die mehr sagen als die des ersten Laufs
    BIS_tabelle_t* werte;
} BED_ruf_t;

typedef struct BED_t
{
    SPF_schöpfer_t* schöpfer;
    BIS_speicher_t* speicher;
    SEM_t* semantik;
    SPF_auflösung_t* auflösung;
    BIS_SegmentFeld(BED_benutzt_t) benutzt; // Namen, von denen eine Entscheidung abhängt
    w32 nur_eigenständige; // was etwas aus dem Programm braucht, wartet (bed_programmparameter_vorziehen)
    w32 vorlauf;           // bestimmt nur die Werte von `#programmparameter`
    BED_anpassung_t* anpassung; // NULL bei `#wenn` und Konstanten
    BIS_text_t fehlender_name;  // der erste unbekannte Name im zuletzt gescheiterten Teilprogramm
    w32 fehlt_eigenschaft;      // dort fehlte eine Methode oder ein Feld (E0023)
    w32 einfügen;               // gerade entsteht der Text eines `#einfügen`
    // Methoden übergebener Typen (bedingt_geber.c)
    SEM_t* aufrufer;            // abhängiges `#wenn`: wer die Routine ausprägt
    w32 fehlt_rumpf;            // das letzte Teilprogramm rief eine, deren Rumpf noch ungeprüft ist
    w32 passt_nicht;            // dort passten zwei Typen oder Typ und Schranke nicht zusammen
    w32 mit_geber;              // das nächste bekommt den Importeur samt Rümpfen
    struct BED_rümpfe_t* rümpfe; // nur beim Aufbau des Importeurs: seine Methodenrümpfe
    const BED_texte_t* stapel;  // dabei: der Import-Stapel des Programms
    BED_ruf_t* ruf;             // und was gerufen wird
} BED_t;

typedef struct BED_rümpfe_t BED_rümpfe_t;

// Ein `#einfügen`, das für einen Ausdruck steht
static w32
bed_ist_im_ausdruck(const SYN_knoten_t* knoten)
{
    const SPF_einfügung_t* e = knoten->anweisung->bedingt.einfügung;
    return e != NULL && e->art == SPF_LISTE_AUSDRUCK;
}

static void anpassen_deklarationen_einlesen(BED_t* b, BIS_Feld(SYN_knoten_t*)* anweisungen);

SPF_auflösung_t*
spf_auflösung(BIS_speicher_t* speicher)
{
    SPF_auflösung_t* erg = speicher->Anfordern(speicher, sizeof(SPF_auflösung_t));
    *erg = (SPF_auflösung_t){0};
    bis_sf_init(&erg->bedingte);
    bis_sf_init(&erg->konstanten);
    bis_sf_init(&erg->importe);
    bis_sf_init(&erg->listen);
    bis_sf_init(&erg->ausgelassene);
    return erg;
}

w32
spf_auflösung_ist_leer(const SPF_auflösung_t* auflösung)
{
    return bis_sf_anzahl(&auflösung->bedingte) == 0 && bis_sf_anzahl(&auflösung->konstanten) == 0 &&
        bis_sf_anzahl(&auflösung->importe) == 0;
}

w32
spf_auflösung_ist_ausgelassen(const SPF_auflösung_t* auflösung, const SPF_syntax_t* datei)
{
    for (n64 i = 0; auflösung != NULL && i < bis_sf_anzahl(&auflösung->ausgelassene); ++i)
    {
        if (bis_sf_wert(&auflösung->ausgelassene, i) == datei)
        {
            return true;
        }
    }
    return false;
}

void
spf_auflösung_bedingt_merken(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_knoten_t* knoten)
{
    SPF_auflösung_t* a = syntax->auflösung;
    if (a == NULL)
    {
        return;
    }
    // `K || (#einfügen …) * 2` liest der Parser zweimal: Es zählt der Knoten, der im Baum bleibt
    for (n64 i = bis_sf_anzahl(&a->bedingte); bed_ist_im_ausdruck(knoten) && i > 0; --i)
    {
        SPF_auflösung_eintrag_t* alt = bis_sf_element(&a->bedingte, i - 1);
        if (alt->knoten->herkunft == syntax && alt->knoten->glied_anfang == knoten->glied_anfang)
        {
            alt->knoten = knoten;
            return;
        }
    }
    SPF_auflösung_eintrag_t eintrag = { .knoten = knoten };
    bis_sf_hinzufügen(speicher, &a->bedingte, eintrag);
}

void
spf_auflösung_entscheidung_übernehmen(SPF_syntax_t* syntax, SYN_knoten_t* knoten)
{
    SPF_auflösung_t* a = syntax->auflösung;
    for (n64 i = 0; a != NULL && i < bis_sf_anzahl(&a->bedingte); ++i)
    {
        SYN_knoten_t* alt = bis_sf_element(&a->bedingte, i)->knoten;
        if (alt->herkunft == syntax && alt->glied_anfang == knoten->glied_anfang)
        {
            knoten->anweisung->bedingt.entschieden = alt->anweisung->bedingt.entschieden;
            knoten->anweisung->bedingt.wahr = alt->anweisung->bedingt.wahr;
            knoten->anweisung->bedingt.abhängig = alt->anweisung->bedingt.abhängig;
            if (knoten->anweisung->bedingt.einfügung != NULL && alt->anweisung->bedingt.einfügung != NULL)
            {
                knoten->anweisung->bedingt.einfügung->syntax = alt->anweisung->bedingt.einfügung->syntax;
            }
            return;
        }
    }
}

void
spf_auflösung_liste_merken(
    BIS_speicher_t* speicher, SPF_auflösung_t* auflösung, g32 art, BIS_feld_t* liste, SYN_knoten_t* dekl)
{
    if (auflösung != NULL)
    {
        SPF_auflösung_liste_t eintrag = { .art = art, .liste = liste, .dekl = dekl };
        bis_sf_hinzufügen(speicher, &auflösung->listen, eintrag);
    }
}

void
spf_auflösung_konstante_merken(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_knoten_t* knoten)
{
    SPF_auflösung_t* a = syntax->auflösung;
    if (a == NULL)
    {
        return;
    }
    if (!syntax->nachlesen)
    {
        SPF_auflösung_eintrag_t eintrag = { .knoten = knoten };
        bis_sf_hinzufügen(speicher, &a->konstanten, eintrag);
        return;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&a->konstanten); ++i)
    {
        SYN_knoten_t* alt = bis_sf_element(&a->konstanten, i)->knoten;
        if (alt->herkunft == syntax && alt->glied_anfang == knoten->glied_anfang)
        {
            if (alt->art == AST_KNOTEN_DEKLARATION_TYP_ALIAS)
            {
                knoten->deklaration->parameter_gesetzt = alt->deklaration->parameter_gesetzt;
                knoten->deklaration->parameter_typ = alt->deklaration->parameter_typ;
                knoten->deklaration->parameter_spanne = alt->deklaration->parameter_spanne;
                return;
            }
            SYN_knoten_t* wert = alt->deklaration->initialisierung;
            knoten->deklaration->ist_programmweit = alt->deklaration->ist_programmweit;
            if (alt->deklaration->parameter_gesetzt)
            {
                knoten->deklaration->parameter_gesetzt = true;
                knoten->deklaration->initialisierung = syn_knoten_klonen(speicher, wert);
            }
            knoten->deklaration->initialisierung->wert = wert->wert;
            knoten->deklaration->initialisierung->datentyp = wert->datentyp;
            return;
        }
    }
}

void
spf_auflösung_import_merken(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_knoten_t* argumente, BIS_text_t dateiname)
{
    SPF_auflösung_t* a = syntax->auflösung;
    if (a == NULL)
    {
        return;
    }
    if (!syntax->nachlesen)
    {
        SPF_auflösung_eintrag_t eintrag = { .knoten = argumente, .dateiname = dateiname };
        bis_sf_hinzufügen(speicher, &a->importe, eintrag);
        return;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&a->importe); ++i)
    {
        SYN_knoten_t* alt = bis_sf_element(&a->importe, i)->knoten;
        if (alt->herkunft != syntax || alt->glied_anfang != argumente->glied_anfang)
        {
            continue;
        }
        BIS_feld_t von = alt->ausdruck->kompositum.eigenschaften;
        BIS_feld_t nach = argumente->ausdruck->kompositum.eigenschaften;
        for (g32 j = 0; j < bis_feld_anzahl(von) && j < bis_feld_anzahl(nach); ++j)
        {
            // Der Typ eines Typarguments bleibt offen: jedes Teilprogramm löst ihn mit seinen Modulen auf
            SYN_ausdruck_kompositum_eigenschaft_t* q = bis_feld_zgr_element(von, j);
            SYN_ausdruck_kompositum_eigenschaft_t* z = bis_feld_zgr_element(nach, j);
            z->ist_typ = q->ist_typ;
            z->ist_programmweit = q->ist_programmweit;
            z->ausdruck->wert = q->ausdruck->wert;
            z->ausdruck->datentyp = q->ausdruck->datentyp;
        }
        return;
    }
}

w32
spf_auflösung_ist_parameter(const SPF_syntax_t* syntax, g32 glied_index)
{
    const SPF_auflösung_t* a = syntax->auflösung;
    for (n64 i = 0; a != NULL && i < bis_sf_anzahl(&a->konstanten); ++i)
    {
        const SYN_knoten_t* k = bis_sf_element(&a->konstanten, i)->knoten;
        if (k->herkunft == syntax && k->glied_anfang == glied_index)
        {
            return k->deklaration->ist_parameter;
        }
    }
    return false;
}

// --- Lage der Knoten ----------------------------------------------------------------------------

// Eingefügter Code liegt dort, wo sein `#einfügen` steht
static w32
bed_im_bereich(const SPF_syntax_t* datei, g32 anfang, g32 ende, const SYN_knoten_t* knoten)
{
    while (knoten->herkunft != datei && knoten->herkunft != NULL && knoten->herkunft->einfügung != NULL)
    {
        knoten = knoten->herkunft->einfügung->knoten;
    }
    return knoten->herkunft == datei && knoten->glied_anfang >= anfang && knoten->glied_anfang < ende;
}

static w32 bed_abhängig(BED_t* b, SYN_knoten_t* knoten);

// Liegt der Knoten in keinem verworfenen oder noch offenen Zweig? Abhängige `#wenn` verwerfen hier
// nichts: sie entscheidet erst jede Ausprägung.
static w32
bed_lebt(BED_t* b, const SYN_knoten_t* knoten)
{
    if (spf_auflösung_ist_ausgelassen(b->auflösung, knoten->herkunft))
    {
        return false;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
    {
        SYN_knoten_t* w = bis_sf_element(&b->auflösung->bedingte, i)->knoten;
        if (w == knoten)
        {
            continue;
        }
        w32 entschieden = w->anweisung->bedingt.entschieden;
        w32 wahr = w->anweisung->bedingt.wahr;
        w32 im_dann = bed_im_bereich(
            w->herkunft, w->anweisung->bedingt.dann_anfang, w->anweisung->bedingt.dann_ende, knoten);
        w32 im_sonst = bed_im_bereich(
            w->herkunft, w->anweisung->bedingt.sonst_anfang, w->anweisung->bedingt.sonst_ende, knoten);
        if (((im_dann && !(entschieden && wahr)) || (im_sonst && !(entschieden && !wahr))) && !bed_abhängig(b, w))
        {
            return false;
        }
    }
    return true;
}

static w32
bed_offen(BED_t* b, SPF_auflösung_eintrag_t* e)
{
    return e->zustand == SPF_AUFLÖSUNG_OFFEN && !e->knoten->anweisung->bedingt.entschieden
        && bed_lebt(b, e->knoten) && !bed_abhängig(b, e->knoten);
}

// Die Deklaration einer Anweisung, sonst NULL
static SYN_knoten_t*
bed_deklaration(SYN_knoten_t* knoten)
{
    return knoten->art == AST_KNOTEN_ANWEISUNG_DEKLARATION ? knoten->anweisung->deklaration.deklaration : NULL;
}

static SPF_glied_t*
bed_glied(const SPF_syntax_t* datei, g32 index)
{
    SPF_glied_t* glied = spf_syn_glied_an(datei, index);
    return glied->im_code != NULL ? glied->im_code : glied;
}

// Nennt der Kopf eines `impl` den Zieltyp `name`? Bei `impl Vertrag für Typ` zählt nur der Typ:
// wer ihn nicht nennt, braucht seine Methoden nicht.
static w32
bed_impl_nennt(const SYN_knoten_t* knoten, BIS_text_t name)
{
    g32 anzahl = bis_feld_anzahl(knoten->herkunft->glieder);
    g32 anfang = knoten->glied_anfang;
    for (g32 i = anfang; i < knoten->glied_ende && i < anzahl; ++i)
    {
        SPF_glied_t* g = bed_glied(knoten->herkunft, i);
        if (g->art == SPF_GLIED_GKLAMMER_AUF)
        {
            break;
        }
        // Auch `impl` zählt nicht: Sonst holte jedes aufgenommene `impl` über dieses Wort alle anderen
        if (g->art == SPF_GLIED_BEZEICHNER && !g->ist_eskapiert
            && (bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_FÜR))
                || bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_IMPL))))
        {
            anfang = i + 1;
        }
    }
    for (g32 i = anfang; i < knoten->glied_ende && i < anzahl; ++i)
    {
        SPF_glied_t* g = bed_glied(knoten->herkunft, i);
        if (g->art == SPF_GLIED_GKLAMMER_AUF)
        {
            break;
        }
        if (g->art == SPF_GLIED_BEZEICHNER && bis_text_ist_gleich(g->text, name))
        {
            return true;
        }
    }
    return false;
}

// Deklariert die Anweisung den Namen? Ein `impl` zählt für die Typen und Verträge in seinem Kopf.
static w32
bed_deklariert(SYN_knoten_t* knoten, BIS_text_t name)
{
    SYN_knoten_t* dekl = bed_deklaration(knoten);
    if (dekl == NULL)
    {
        return false;
    }
    if (dekl->art == AST_KNOTEN_DEKLARATION_IMPL)
    {
        return knoten->herkunft != NULL && bed_impl_nennt(knoten, name);
    }
    for (g32 i = 0; i < bis_feld_anzahl(dekl->deklaration->namen); ++i)
    {
        SYN_knoten_t* n = bis_feld_zgr_element(dekl->deklaration->namen, i);
        if (n->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER && bis_text_ist_gleich(n->ausdruck->bezeichner.wert, name))
        {
            return true;
        }
    }
    return false;
}

// Kann einer der Zweige `name` deklarieren? `lädt` wird gesetzt, wenn ein `#lade` oder `#import` darin steht.
static w32
bed_zweig_deklariert(BIS_Feld(SYN_knoten_t*) zweig, BIS_text_t name, w32* lädt)
{
    w32 erg = false;
    for (g32 i = 0; i < bis_feld_anzahl(zweig); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(zweig, i);
        if (k->art == AST_KNOTEN_ANWEISUNG_BEDINGT)
        {
            if (k->anweisung->bedingt.varianten)
            {
                continue;
            }
            w32 dann = bed_zweig_deklariert(k->anweisung->bedingt.dann, name, lädt);
            w32 sonst = bed_zweig_deklariert(k->anweisung->bedingt.sonst, name, lädt);
            erg = erg || dann || sonst;
        }
        else if (k->art == AST_KNOTEN_ANWEISUNG_LADE || k->art == AST_KNOTEN_ANWEISUNG_IMPORT)
        {
            *lädt = true;
        }
        else
        {
            erg = erg || bed_deklariert(k, name);
        }
    }
    return erg;
}

// --- Lokale Namen -------------------------------------------------------------------------------

// Ein Name, den eine Routine, ein Typ oder ein `impl` selbst einführt, verweist nicht auf die Dateiebene. Der
// Syntaxbaum kennt die Gültigkeitsbereiche; vermerkt wird an den Gliedern, und zwar die Stelle der Einführung:
// von außen gesehen ist `K` in `{ K || 3. … K … }` lokal, für ein `#wenn K == 3` im selben Block nicht.
// Was der Gang nicht kennt, bleibt unvermerkt und zählt wie bisher als Abhängigkeit.

static void bed_lokale_im_knoten(const SPF_syntax_t* datei, const SYN_knoten_t* knoten);

// Index des ersten Glieds ab der Stelle `versatz`
static g32
bed_glied_ab(const SPF_syntax_t* datei, g32 versatz)
{
    g32 von = 0;
    g32 bis = bis_feld_anzahl(datei->glieder);
    while (von < bis)
    {
        g32 mitte = von + (bis - von) / 2;
        if (bed_glied(datei, mitte)->spanne.von.versatz < versatz)
        {
            von = mitte + 1;
        }
        else
        {
            bis = mitte;
        }
    }
    return von;
}

// Führt das Glied `stelle` den Namen ein? Dann gilt er dort und zwischen den Versätzen `von` und `bis`.
static void
bed_lokal_vermerken(const SPF_syntax_t* datei, BIS_text_t name, g32 stelle, g32 von, g32 bis)
{
    g32 anzahl = bis_feld_anzahl(datei->glieder);
    if (stelle < 0 || stelle >= anzahl)
    {
        return;
    }
    SPF_glied_t* eigenes = bed_glied(datei, stelle);
    if (eigenes->art == SPF_GLIED_BEZEICHNER && bis_text_ist_gleich(eigenes->text, name))
    {
        eigenes->lokal_ab = stelle + 1;
    }
    for (g32 i = bed_glied_ab(datei, von); i < anzahl; ++i)
    {
        SPF_glied_t* g = bed_glied(datei, i);
        if (g->spanne.von.versatz >= bis)
        {
            break;
        }
        // Die innerste Deklaration steht am weitesten hinten
        if (g->art == SPF_GLIED_BEZEICHNER && g->lokal_ab < stelle + 1 && bis_text_ist_gleich(g->text, name))
        {
            g->lokal_ab = stelle + 1;
        }
    }
}

// Ein Name, den eingefügter Code in `von` ab dem Versatz `ab` einführt, gilt auch hinter dem `#einfügen`, bis zum Versatz
// `ende` in `datei`
static void
bed_lokal_nach_außen(const SPF_syntax_t* von, const SPF_syntax_t* datei, BIS_text_t name, g32 ende)
{
    while (von != datei && von->einfügung != NULL)
    {
        const SYN_knoten_t* direktive = von->einfügung->knoten;
        von = direktive->herkunft;
        g32 stelle = direktive->glied_ende;
        g32 bis = von == datei ? ende : INT32_MAX;
        if (stelle < bis_feld_anzahl(von->glieder))
        {
            bed_lokal_vermerken(von, name, stelle, bed_glied(von, stelle)->spanne.von.versatz, bis);
        }
    }
}

// Führt das Glied `i` einen Namen, der erst ab `anfang` (Index) eingeführt wird?
static w32
bed_ist_lokal(const SPF_syntax_t* datei, g32 i, g32 anfang)
{
    return bed_glied(datei, i)->lokal_ab > anfang;
}

static void
bed_lokale_namen(const SPF_syntax_t* datei, const SYN_knoten_t* dekl, g32 von, g32 bis)
{
    for (g32 i = 0; i < bis_feld_anzahl(dekl->deklaration->namen); ++i)
    {
        const SYN_knoten_t* n = bis_feld_zgr_element(dekl->deklaration->namen, i);
        if (n->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
        {
            bed_lokal_vermerken(
                datei, n->ausdruck->bezeichner.wert, bed_glied_ab(datei, n->spanne.von.versatz), von, bis);
        }
    }
}

static void
bed_lokale_typparameter(
    const SPF_syntax_t* datei, BIS_Feld(SYN_generik_param_t*) parameter, SPF_spanne_t bereich)
{
    for (g32 i = 0; i < bis_feld_anzahl(parameter); ++i)
    {
        const SYN_generik_param_t* p = bis_feld_zgr_element(parameter, i);
        bed_lokal_vermerken(datei, p->name, bed_glied_ab(datei, p->spanne.von.versatz),
            bereich.von.versatz, bereich.bis.versatz);
    }
}

// Die Namen eines Musters gelten im Wächter und in der Anweisung dahinter
static void
bed_lokale_im_muster(const SPF_syntax_t* datei, const SYN_muster_knoten_t* m, g32 von, g32 bis)
{
    if (m == NULL)
    {
        return;
    }
    BIS_feld_t teile = {0};
    BIS_feld_t felder = {0};
    switch (m->art)
    {
        case SYN_MUSTER_BINDUNG:
        {
            bed_lokal_vermerken(datei, m->bindung.name, bed_glied_ab(datei, m->spanne.von.versatz), von, bis);
        } break;
        case SYN_MUSTER_ALS:
        {
            bed_lokale_im_muster(datei, m->als.innen, von, bis);
            // Der Name ist das letzte Glied des Musters
            bed_lokal_vermerken(datei, m->als.name, bed_glied_ab(datei, m->spanne.bis.versatz) - 1, von, bis);
        } break;
        case SYN_MUSTER_VARIANTE:
        {
            teile = m->variante.positionale;
            felder = m->variante.felder;
        } break;
        case SYN_MUSTER_SCHABLONE: felder = m->schablone.felder; break;
        case SYN_MUSTER_TUPEL:
        case SYN_MUSTER_FELD: teile = m->sammlung.elemente; break;
        case SYN_MUSTER_ODER: teile = m->oder.alternativen; break;
        default: break;
    }
    for (g32 i = 0; i < bis_feld_anzahl(teile); ++i)
    {
        bed_lokale_im_muster(datei, bis_feld_zgr_element(teile, i), von, bis);
    }
    for (g32 i = 0; i < bis_feld_anzahl(felder); ++i)
    {
        const SYN_muster_feld_t* f = bis_feld_zgr_element(felder, i);
        bed_lokale_im_muster(datei, f->muster, von, bis);
    }
}

static void
bed_lokale_in_armen(const SPF_syntax_t* datei, BIS_Feld(SYN_muster_t*) arme)
{
    for (g32 i = 0; i < bis_feld_anzahl(arme); ++i)
    {
        const SYN_muster_t* arm = bis_feld_zgr_element(arme, i);
        if (arm->anweisung != NULL)
        {
            const SYN_knoten_t* erstes = arm->wächter != NULL ? arm->wächter : arm->anweisung;
            bed_lokale_im_muster(datei, arm->muster, erstes->spanne.von.versatz, arm->anweisung->spanne.bis.versatz);
        }
        bed_lokale_im_knoten(datei, arm->wächter);
        bed_lokale_im_knoten(datei, arm->anweisung);
    }
}

// Anweisungen eines Blocks oder Mitglieder eines Typs. Eine Variable oder Konstante gilt ab der nächsten
// Anweisung bis zum Versatz `ende`; ein Mitglied nur hinter '/', also bloß an seiner eigenen Stelle.
static void
bed_lokale_in_liste(const SPF_syntax_t* datei, BIS_Feld(SYN_knoten_t*) liste, g32 ende)
{
    g32 anzahl = bis_feld_anzahl(liste);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(liste, i);
        // Dazwischen kann Eingefügtes stehen: Es hat eigene Glieder
        const SPF_syntax_t* hier = k->herkunft != NULL ? k->herkunft : datei;
        bed_lokale_im_knoten(hier, k);
        if (k->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION)
        {
            bed_lokale_namen(hier, k, 0, 0);
            continue;
        }

        g32 bis = hier == datei ? ende : INT32_MAX;
        g32 ab = hier == datei ? ende : k->spanne.bis.versatz;
        const SYN_knoten_t* nächste = i + 1 < anzahl ? bis_feld_zgr_element(liste, i + 1) : NULL;
        if (nächste != NULL && nächste->herkunft == k->herkunft)
        {
            ab = nächste->spanne.von.versatz > k->spanne.bis.versatz
                ? nächste->spanne.von.versatz : k->spanne.bis.versatz;
        }
        SYN_knoten_t* dekl = bed_deklaration(k);
        if (dekl != NULL)
        {
            bed_lokale_namen(hier, dekl, ab, bis);
            for (g32 n = 0; hier != datei && n < bis_feld_anzahl(dekl->deklaration->namen); ++n)
            {
                const SYN_knoten_t* name = bis_feld_zgr_element(dekl->deklaration->namen, n);
                if (name->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
                {
                    bed_lokal_nach_außen(hier, datei, name->ausdruck->bezeichner.wert, ende);
                }
            }
        }
        else if (k->art == AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG)
        {
            BIS_feld_t ziele = k->anweisung->mehrfach_bindung.ziele;
            for (g32 z = 0; z < bis_feld_anzahl(ziele); ++z)
            {
                const SYN_bindung_ziel_t* ziel = bis_feld_zgr_element(ziele, z);
                if (!ziel->ist_platzhalter && ziel->art != SYN_BINDUNG_ZUWEISEN)
                {
                    bed_lokal_vermerken(
                        hier, ziel->name, bed_glied_ab(hier, ziel->spanne.von.versatz), ab, bis);
                    bed_lokal_nach_außen(hier, datei, ziel->name, ende);
                }
            }
        }
    }
}

static void
bed_lokale_in_einträgen(const SPF_syntax_t* datei, BIS_Feld(SYN_variante_eintrag_t*) einträge)
{
    for (g32 i = 0; i < bis_feld_anzahl(einträge); ++i)
    {
        const SYN_variante_eintrag_t* e = bis_feld_zgr_element(einträge, i);
        bed_lokale_in_liste(datei, e->felder, 0);
        bed_lokale_im_knoten(datei, e->bedingt);
    }
}

// Beide Zweige eines `#wenn`. Was der gewählte Zweig dahinter noch einführt, steht nach dem Flachlegen im Block.
static void
bed_lokale_in_zweigen(const SPF_syntax_t* datei, const SYN_knoten_t* wenn)
{
    if (wenn->anweisung->bedingt.einfügung != NULL)
    {
        const SPF_syntax_t* text = wenn->anweisung->bedingt.einfügung->syntax;
        if (text != NULL && wenn->anweisung->bedingt.varianten)
        {
            bed_lokale_in_einträgen(text, wenn->anweisung->bedingt.dann);
        }
        else if (text != NULL)
        {
            bed_lokale_in_liste(text, wenn->anweisung->bedingt.dann, INT32_MAX);
        }
        return;
    }
    BIS_feld_t zweige[2] = { wenn->anweisung->bedingt.dann, wenn->anweisung->bedingt.sonst };
    g32 enden[2] = { wenn->anweisung->bedingt.dann_ende, wenn->anweisung->bedingt.sonst_ende };
    for (g32 z = 0; z < 2; ++z)
    {
        if (wenn->anweisung->bedingt.varianten)
        {
            bed_lokale_in_einträgen(datei, zweige[z]);
        }
        else if (enden[z] > 0 && enden[z] < bis_feld_anzahl(datei->glieder))
        {
            bed_lokale_in_liste(datei, zweige[z], bed_glied(datei, enden[z])->spanne.von.versatz);
        }
    }
}

static void
bed_lokale_in_routine(const SPF_syntax_t* datei, const SYN_knoten_t* knoten)
{
    const SYN_ausdruck_t* a = knoten->ausdruck;
    const SYN_knoten_t* rumpf = a->routine.rumpf;
    w32 hat_rumpf = Anweisung_Gültig(rumpf);
    g32 von = hat_rumpf ? rumpf->spanne.von.versatz : 0;
    g32 bis = hat_rumpf ? rumpf->spanne.bis.versatz : 0;
    bed_lokale_typparameter(datei, a->routine.generik_parameter, knoten->spanne);
    for (g32 i = 0; i < bis_feld_anzahl(a->routine.parameter); ++i)
    {
        bed_lokale_namen(datei, bis_feld_zgr_element(a->routine.parameter, i), von, bis);
    }
    // Der Name eines Rückgabewerts ist keine Variable, er steht nur noch in `ergo name = …`
    for (g32 i = 0; i < bis_feld_anzahl(a->routine.rückgaben); ++i)
    {
        const SYN_rückgabe_eintrag_t* r = bis_feld_zgr_element(a->routine.rückgaben, i);
        if (r->name.größe > 0)
        {
            bed_lokal_vermerken(datei, r->name, bed_glied_ab(datei, r->spanne.von.versatz), 0, 0);
        }
    }
    // `#prägen Ziel(name = wert)`: der Name meint einen Parameter des Ziels
    const SYN_knoten_t* geprägt = a->routine.prägung_argumente;
    for (g32 i = 0; geprägt != NULL && i < bis_feld_anzahl(geprägt->ausdruck->kompositum.eigenschaften); ++i)
    {
        const SYN_ausdruck_kompositum_eigenschaft_t* e =
            bis_feld_zgr_element(geprägt->ausdruck->kompositum.eigenschaften, i);
        bed_lokal_vermerken(datei, e->name, bed_glied_ab(datei, e->spanne.von.versatz), 0, 0);
        bed_lokale_im_knoten(datei, e->ausdruck);
    }
    const SYN_knoten_t* einfang = a->routine.einfang;
    for (g32 i = 0; einfang != NULL && i < bis_feld_anzahl(einfang->ausdruck->kompositum.eigenschaften); ++i)
    {
        const SYN_ausdruck_kompositum_eigenschaft_t* e =
            bis_feld_zgr_element(einfang->ausdruck->kompositum.eigenschaften, i);
        bed_lokal_vermerken(datei, e->name, bed_glied_ab(datei, e->spanne.von.versatz), von, bis);
        bed_lokale_im_knoten(datei, e->ausdruck);
    }
    if (a->routine.anpassen != NULL)
    {
        bed_lokale_im_knoten(datei, a->routine.anpassen);
    }
    bed_lokale_im_knoten(datei, rumpf);
}

static void
bed_lokale_in_jedem(const SPF_syntax_t* datei, BIS_Feld(SYN_knoten_t*) knoten)
{
    for (g32 i = 0; i < bis_feld_anzahl(knoten); ++i)
    {
        bed_lokale_im_knoten(datei, bis_feld_zgr_element(knoten, i));
    }
}

static void
bed_lokale_in_deklaration(const SPF_syntax_t* datei, const SYN_knoten_t* knoten)
{
    const SYN_deklaration_t* d = knoten->deklaration;
    bed_lokale_typparameter(datei, d->generik_parameter, knoten->spanne);
    switch (knoten->art)
    {
        case AST_KNOTEN_DEKLARATION_ROUTINE: bed_lokale_im_knoten(datei, d->routine.ausdruck); break;
        case AST_KNOTEN_DEKLARATION_VARIANTE: bed_lokale_im_knoten(datei, d->variante.ausdruck); break;
        case AST_KNOTEN_DEKLARATION_VERTRAG: bed_lokale_im_knoten(datei, d->vertrag.ausdruck); break;
        case AST_KNOTEN_DEKLARATION_SCHABLONE: bed_lokale_in_liste(datei, d->schablone.eigenschaften, 0); break;
        case AST_KNOTEN_DEKLARATION_VEREINIGUNG: bed_lokale_in_liste(datei, d->vereinigung.eigenschaften, 0); break;
        case AST_KNOTEN_DEKLARATION_IMPL:
        {
            bed_lokale_in_liste(datei, d->impl.hat_mitglieder ? d->impl.mitglieder : d->impl.methoden, 0);
        } break;
        default: bed_lokale_im_knoten(datei, d->initialisierung); break;
    }
}

static void
bed_lokale_im_knoten(const SPF_syntax_t* datei, const SYN_knoten_t* knoten)
{
    // Lange Ketten (`a + b + …`, `sonst wenn`) laufen in der Schleife weiter, nicht in die Tiefe
    while (knoten != NULL)
    {
        const SYN_knoten_t* weiter = NULL;
        const SYN_ausdruck_t* a = knoten->kategorie == AST_KNOTEN_KATEGORIE_AUSDRUCK ? knoten->ausdruck : NULL;
        const SYN_anweisung_t* w = knoten->kategorie == AST_KNOTEN_KATEGORIE_ANWEISUNG ? knoten->anweisung : NULL;
        switch (knoten->art)
        {
            // Ausdrücke: Anweisungen stehen darin nur in `weiche` und in Routinen
            case AST_KNOTEN_AUSDRUCK_KLAMMER:
            {
                // Was eingefügt ist, steht in anderen Gliedern und kommt mit bed_lokale_in_zweigen dran
                weiter = a->klammer.einfügung != NULL
                    ? a->klammer.einfügung->anweisung->bedingt.bedingung : a->klammer.ausdruck;
            } break;
            case AST_KNOTEN_AUSDRUCK_UNÄR: weiter = a->unär.ausdruck; break;
            case AST_KNOTEN_AUSDRUCK_AUSFÜHREN: weiter = a->ausführen.ausdruck; break;
            case AST_KNOTEN_AUSDRUCK_ODER_ERGO: weiter = a->oder_ergo.ausdruck; break;
            case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT: weiter = a->eigenschaft.basis; break;
            case AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT: weiter = a->variante_konstrukt.kompositum; break;
            case AST_KNOTEN_AUSDRUCK_VARIADISCH: bed_lokale_in_jedem(datei, a->variadisch.elemente); break;
            case AST_KNOTEN_AUSDRUCK_ERWEITERUNG: bed_lokale_in_jedem(datei, a->eigener->kinder); break;
            case AST_KNOTEN_AUSDRUCK_CODE:
            {
                for (g32 i = 0; i < bis_feld_anzahl(a->code->lücken); ++i)
                {
                    const SYN_code_lücke_t* l = bis_feld_zgr_element(a->code->lücken, i);
                    bed_lokale_im_knoten(datei, l->ausdruck);
                }
            } break;
            case AST_KNOTEN_ANWEISUNG_ERWEITERUNG: bed_lokale_in_jedem(datei, w->eigener->kinder); break;
            case AST_KNOTEN_AUSDRUCK_ROUTINE: bed_lokale_in_routine(datei, knoten); break;
            case AST_KNOTEN_AUSDRUCK_VERTRAG: bed_lokale_in_liste(datei, a->vertrag.methoden, 0); break;
            case AST_KNOTEN_AUSDRUCK_VARIANTE: bed_lokale_in_einträgen(datei, a->variante.einträge); break;
            case AST_KNOTEN_AUSDRUCK_BINÄR:
            {
                bed_lokale_im_knoten(datei, a->binär.rechts);
                weiter = a->binär.links;
            } break;
            case AST_KNOTEN_AUSDRUCK_INDEX:
            {
                bed_lokale_im_knoten(datei, a->index.index);
                weiter = a->index.basis;
            } break;
            case AST_KNOTEN_AUSDRUCK_REIHE:
            {
                bed_lokale_im_knoten(datei, a->reihe.max);
                weiter = a->reihe.min;
            } break;
            case AST_KNOTEN_AUSDRUCK_AUFRUF:
            {
                bed_lokale_in_jedem(datei, a->aufruf.argumente);
                weiter = a->aufruf.basis;
            } break;
            case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
            {
                for (g32 i = 0; i < bis_feld_anzahl(a->kompositum.eigenschaften); ++i)
                {
                    const SYN_ausdruck_kompositum_eigenschaft_t* e =
                        bis_feld_zgr_element(a->kompositum.eigenschaften, i);
                    bed_lokale_im_knoten(datei, e->ausdruck);
                }
            } break;
            case AST_KNOTEN_AUSDRUCK_WEICHE:
            {
                bed_lokale_in_armen(datei, a->weiche.muster);
                weiter = a->weiche.ausdruck;
            } break;

            case AST_KNOTEN_ANWEISUNG_BLOCK:
            {
                bed_lokale_in_liste(datei, w->block.anweisungen, knoten->spanne.bis.versatz);
            } break;
            case AST_KNOTEN_ANWEISUNG_BEDINGT: bed_lokale_in_zweigen(datei, knoten); break;
            case AST_KNOTEN_ANWEISUNG_DEKLARATION: weiter = w->deklaration.deklaration; break;
            case AST_KNOTEN_ANWEISUNG_AUSDRUCK: weiter = w->ausdruck.ausdruck; break;
            case AST_KNOTEN_ANWEISUNG_AUSGABE: weiter = w->ausgabe.ausdruck; break;
            case AST_KNOTEN_ANWEISUNG_WERT: weiter = w->wert.ausdruck; break;
            case AST_KNOTEN_ANWEISUNG_ANNAHME: weiter = w->annahme.bedingung; break;
            case AST_KNOTEN_ANWEISUNG_FINAL: weiter = w->final.anweisung; break;
            case AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG:
            {
                for (g32 i = 0; i < bis_feld_anzahl(w->mehrfach_bindung.ziele); ++i)
                {
                    const SYN_bindung_ziel_t* z = bis_feld_zgr_element(w->mehrfach_bindung.ziele, i);
                    bed_lokale_im_knoten(datei, z->ort);
                }
                weiter = w->mehrfach_bindung.ausdruck;
            } break;
            case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
            {
                bed_lokale_im_knoten(datei, w->zuweisung.links);
                weiter = w->zuweisung.rechts;
            } break;
            case AST_KNOTEN_ANWEISUNG_WENN:
            {
                const SYN_knoten_t* rumpf = w->wenn.rumpf;
                bed_lokale_im_muster(datei, w->wenn.muster, rumpf->spanne.von.versatz, rumpf->spanne.bis.versatz);
                bed_lokale_im_knoten(datei, w->wenn.bedingung);
                bed_lokale_im_knoten(datei, rumpf);
                weiter = w->wenn.alternative;
            } break;
            case AST_KNOTEN_ANWEISUNG_SOLANGE:
            {
                const SYN_knoten_t* rumpf = w->solange.rumpf;
                bed_lokale_im_muster(datei, w->solange.muster, rumpf->spanne.von.versatz, rumpf->spanne.bis.versatz);
                bed_lokale_im_knoten(datei, w->solange.bedingung);
                weiter = rumpf;
            } break;
            case AST_KNOTEN_ANWEISUNG_FÜR:
            {
                // Ohne eigenen Namen heißt das Element `es`
                const SYN_knoten_t* index = w->für.index;
                w32 benannt = index != NULL && index->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER;
                bed_lokal_vermerken(datei, benannt ? index->ausdruck->bezeichner.wert : bis_text("es"),
                    bed_glied_ab(datei, (benannt ? index : knoten)->spanne.von.versatz),
                    w->für.rumpf->spanne.von.versatz, w->für.rumpf->spanne.bis.versatz);
                bed_lokale_im_knoten(datei, w->für.bedingung);
                weiter = w->für.rumpf;
            } break;
            case AST_KNOTEN_ANWEISUNG_WEICHE:
            {
                bed_lokale_in_armen(datei, w->weiche.muster);
                weiter = w->weiche.ausdruck;
            } break;
            case AST_KNOTEN_ANWEISUNG_RES:
            {
                for (g32 i = 0; i < bis_feld_anzahl(w->res.einträge); ++i)
                {
                    const SYN_ergo_eintrag_t* e = bis_feld_zgr_element(w->res.einträge, i);
                    if (e->ist_benamt)
                    {
                        bed_lokal_vermerken(datei, e->name, bed_glied_ab(datei, e->spanne.von.versatz), 0, 0);
                    }
                    bed_lokale_im_knoten(datei, e->ausdruck);
                }
            } break;
            case AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG:
            {
                bed_lokale_im_knoten(datei, w->schiebe_umgebung.ausdruck);
                weiter = w->schiebe_umgebung.rumpf;
            } break;
            case AST_KNOTEN_ANWEISUNG_MIT_RAHMEN:
            {
                const SYN_knoten_t* name = w->mit_rahmen.name;
                const SYN_knoten_t* rumpf = w->mit_rahmen.rumpf;
                if (name != NULL && name->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER && rumpf != NULL)
                {
                    bed_lokal_vermerken(datei, name->ausdruck->bezeichner.wert,
                        bed_glied_ab(datei, name->spanne.von.versatz),
                        rumpf->spanne.von.versatz, rumpf->spanne.bis.versatz);
                }
                bed_lokale_im_knoten(datei, w->mit_rahmen.ausdruck);
                weiter = rumpf;
            } break;

            default:
            {
                if (knoten->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION)
                {
                    bed_lokale_in_deklaration(datei, knoten);
                }
            } break;
        }
        knoten = weiter;
    }
}

// Vermerkt die lokalen Namen in den Gliedern des Knotens, einmal je Knoten
static void
bed_lokale_vermerken(BED_t* b, SYN_knoten_t* knoten)
{
    if (knoten->herkunft == NULL || knoten->lokale_vermerkt)
    {
        return;
    }
    knoten->lokale_vermerkt = true;
    if (knoten->art == AST_KNOTEN_ANWEISUNG_BEDINGT)
    {
        bed_lokale_im_knoten(knoten->herkunft, knoten->anweisung->bedingt.bedingung); // die Zweige gehören nicht dazu
        return;
    }
    bed_lokale_im_knoten(knoten->herkunft, knoten);
    // Verworfene Zweige fehlen im Baum, ihre Glieder nicht
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
    {
        const SYN_knoten_t* w = bis_sf_element(&b->auflösung->bedingte, i)->knoten;
        if (bed_im_bereich(knoten->herkunft, knoten->glied_anfang, knoten->glied_ende, w))
        {
            bed_lokale_in_zweigen(w->herkunft, w);
        }
    }
}

// --- Namen aus Gliedern -------------------------------------------------------------------------

static void
bed_name_merken(BED_t* b, BED_namen_t* namen, BIS_text_t name, w32 direkt, w32 ohne_impl)
{
    for (n64 i = 0; i < bis_sf_anzahl(namen); ++i)
    {
        // Werden die `impl` doch noch gebraucht, kommt der Name ein zweites Mal dran
        BED_name_t* n = bis_sf_element(namen, i);
        if (bis_text_ist_gleich(n->name, name) && !n->nur_impl && (!n->ohne_impl || ohne_impl))
        {
            return;
        }
    }
    BED_name_t neu = { .name = name, .direkt = direkt, .ohne_impl = ohne_impl };
    bis_sf_hinzufügen(b->speicher, namen, neu);
}

static w32
bed_ist_eingebauter_typ(BED_t* b, BIS_text_t name)
{
    SEM_symbol_t* sys = spf_sem_zone_symbol_suchen(b->semantik->system, name, false);
    return sys != NULL && sys->art == SYM_DATENTYP;
}

// Steht an `i` das Argument von `TypGröße(…)` oder `TypAusrichtung(…)`?
static w32
bed_ist_typabfrage(const SPF_syntax_t* datei, g32 i)
{
    if (i < 2 || bed_glied(datei, i - 1)->art != SPF_GLIED_RKLAMMER_AUF)
    {
        return false;
    }
    BIS_text_t name = bed_glied(datei, i - 2)->text;
    return bis_text_ist_gleich(name, bis_text("TypGröße")) || bis_text_ist_gleich(name, bis_text("TypAusrichtung"));
}

// Namen hinter '/' sind Felder, Methoden oder Varianten und bleiben außen vor, ebenso lokale Namen, die erst
// zwischen `grenze` und `ende` eingeführt werden
static void
bed_namen_sammeln_ab(
    BED_t* b, BED_namen_t* namen, const SPF_syntax_t* datei, g32 anfang, g32 ende, g32 grenze, w32 direkt)
{
    g32 anzahl = bis_feld_anzahl(datei->glieder);
    // Was die Eingriffe einer Erweiterung benutzen, nennt sie beim Anmelden
    for (g32 i = 0; anfang < ende && anfang < anzahl; ++i)
    {
        const SPF_datei_erweiterung_t* da = spf_erweiterung_der_datei(
            datei->schöpfer, datei->quelle, bed_glied(datei, anfang)->spanne.von.versatz, i);
        if (da == NULL)
        {
            break;
        }
        for (n64 k = 0; k < bis_sf_anzahl(&da->erweiterung->namen); ++k)
        {
            BIS_text_t name = bis_sf_wert(&da->erweiterung->namen, k);
            if (!bed_ist_eingebauter_typ(b, name))
            {
                bed_name_merken(b, namen, name, direkt, false);
            }
        }
    }
    for (g32 i = anfang; i < ende && i < anzahl; ++i)
    {
        SPF_glied_t* g = bed_glied(datei, i);
        // Was der Ersatz einer Erweiterung benutzt, steht nicht im Quelltext
        for (n64 k = 0; g->art == SPF_GLIED_EIGEN && k < bis_sf_anzahl(&g->eigen->namen); ++k)
        {
            BIS_text_t name = bis_sf_wert(&g->eigen->namen, k);
            if (!bed_ist_eingebauter_typ(b, name))
            {
                bed_name_merken(b, namen, name, direkt, false);
            }
        }
        // Das Wort einer Direktive (`#import`) ist kein Name; sonst gälte es als einer aus einem Modul
        if (g->art == SPF_GLIED_BEZEICHNER
            && (i == 0 || (bed_glied(datei, i - 1)->art != SPF_GLIED_PISA && bed_glied(datei, i - 1)->art != SPF_GLIED_RAUTE))
            && !bed_ist_lokal(datei, i, grenze))
        {
            // Eingebaute Typkonstanten (`N32/MAX`, `D64/EPSILON`, ...) brauchen keine Deklarationen oder `impl`s
            if (i + 2 < ende && i + 2 < anzahl &&
                bed_glied(datei, i + 1)->art == SPF_GLIED_PISA &&
                bed_glied(datei, i + 2)->art == SPF_GLIED_BEZEICHNER)
            {
                SEM_symbol_t* sys = spf_sem_zone_symbol_suchen(b->semantik->system, g->text, false);
                if (sys != NULL && sys->art == SYM_DATENTYP &&
                    sem_typkonstante_suchen(sys->datentyp, bed_glied(datei, i + 2)->text, NULL))
                {
                    continue;
                }
            }
            // Ebenso die Umwandlung `N64(x)` und der Typ eines Modulparameters `Name | N64 = …`: sonst hinge
            // jede solche Konstante an allen `impl … für N64` des Programms
            w32 nur_typ = (i + 1 < anzahl && bed_glied(datei, i + 1)->art == SPF_GLIED_RKLAMMER_AUF)
                || (i >= 2 && bed_glied(datei, i - 1)->art == SPF_GLIED_BALKEN
                    && spf_auflösung_ist_parameter(datei, i - 2));
            if (nur_typ && bed_ist_eingebauter_typ(b, g->text))
            {
                continue;
            }
            bed_name_merken(b, namen, g->text, direkt, bed_ist_typabfrage(datei, i));
        }
    }
}

static void
bed_namen_sammeln(BED_t* b, BED_namen_t* namen, const SPF_syntax_t* datei, g32 anfang, g32 ende, w32 direkt)
{
    bed_namen_sammeln_ab(b, namen, datei, anfang, ende, anfang, direkt);
}

// Der eingelesene Text eines `#einfügen` (NULL: keiner), das zwischen `anfang` und `ende` in `datei` steht, auch in
// anderem Eingefügten dort
static const SPF_syntax_t*
bed_eingefügter_text(BED_t* b, n64 eintrag, const SPF_syntax_t* datei, g32 anfang, g32 ende)
{
    const SYN_knoten_t* w = bis_sf_element(&b->auflösung->bedingte, eintrag)->knoten;
    const SPF_einfügung_t* e = w->anweisung->bedingt.einfügung;
    return e != NULL && e->syntax != NULL && bed_im_bereich(datei, anfang, ende, w) ? e->syntax : NULL;
}

// Was dort eingefügt ist, steht in anderen Gliedern
static void
bed_eingefügte_namen_sammeln(
    BED_t* b, BED_namen_t* namen, const SPF_syntax_t* datei, g32 anfang, g32 ende, w32 direkt)
{
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
    {
        const SPF_syntax_t* text = bed_eingefügter_text(b, i, datei, anfang, ende);
        if (text != NULL && bed_lebt(b, bis_sf_element(&b->auflösung->bedingte, i)->knoten))
        {
            bed_namen_sammeln(b, namen, text, 0, bis_feld_anzahl(text->glieder), direkt);
        }
    }
}

// In einer `variante`-Deklaration sind die Namen der Einträge selbst (`Fläche.`, `Fehler = 1.`)
// eigene Deklarationen und keine Verweise auf gleichnamige Symbole der Dateiebene.
static void
bed_variante_namen_sammeln(BED_t* b, BED_namen_t* namen, const SPF_syntax_t* datei, g32 anfang, g32 ende)
{
    g32 anzahl = bis_feld_anzahl(datei->glieder);
    g32 i = anfang;
    // Kopf bis `{`: z. B. `|| variante(N8)` oder Generik-Schranken
    while (i < ende && i < anzahl && bed_glied(datei, i)->art != SPF_GLIED_GKLAMMER_AUF)
    {
        SPF_glied_t* g = bed_glied(datei, i);
        if (g->art == SPF_GLIED_BEZEICHNER && (i == 0 || bed_glied(datei, i - 1)->art != SPF_GLIED_PISA)
            && !bed_ist_eingebauter_typ(b, g->text) && !bed_ist_lokal(datei, i, anfang)
            && (g->ist_eskapiert || !bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_VARIANTE))))
        {
            bed_name_merken(b, namen, g->text, false, false);
        }
        ++i;
    }
    if (i >= ende || i >= anzahl)
    {
        return;
    }

    w32 ist_eintrag_block[64] = {0};
    g32 tiefe = 1;
    g32 klammer = 0;
    ist_eintrag_block[1] = true;
    w32 erwartet_eintrag = true;
    w32 in_wenn_kopf = false;
    ++i; // hinter öffnende `{`

    for (; i < ende && i < anzahl && tiefe > 0; ++i)
    {
        SPF_glied_t* g = bed_glied(datei, i);
        if (g->art == SPF_GLIED_RKLAMMER_AUF || g->art == SPF_GLIED_EKLAMMER_AUF)
        {
            ++klammer;
            continue;
        }
        if (g->art == SPF_GLIED_RKLAMMER_ZU || g->art == SPF_GLIED_EKLAMMER_ZU)
        {
            if (klammer > 0) --klammer;
            continue;
        }
        if (g->art == SPF_GLIED_GKLAMMER_AUF)
        {
            w32 einträge_hier = in_wenn_kopf || (erwartet_eintrag && tiefe < 64 && ist_eintrag_block[tiefe]);
            ++tiefe;
            if (tiefe < 64) ist_eintrag_block[tiefe] = einträge_hier;
            in_wenn_kopf = false;
            erwartet_eintrag = einträge_hier;
            continue;
        }
        if (g->art == SPF_GLIED_GKLAMMER_ZU)
        {
            --tiefe;
            erwartet_eintrag = (tiefe > 0 && tiefe < 64 && ist_eintrag_block[tiefe]);
            continue;
        }
        if (g->art == SPF_GLIED_PUNKT && klammer == 0 && tiefe < 64 && ist_eintrag_block[tiefe])
        {
            erwartet_eintrag = true;
            continue;
        }
        if (g->art == SPF_GLIED_RAUTE && i + 1 < ende && i + 1 < anzahl)
        {
            SPF_glied_t* dir = bed_glied(datei, i + 1);
            if (dir->art == SPF_GLIED_BEZEICHNER && bis_text_ist_gleich(dir->text, bis_text(SCHLÜSSELWORT_WENN)))
            {
                in_wenn_kopf = true;
                erwartet_eintrag = false;
                ++i;
                continue;
            }
            if (dir->art == SPF_GLIED_BEZEICHNER && bis_text_ist_gleich(dir->text, bis_text(SCHLÜSSELWORT_ANNAHME)))
            {
                erwartet_eintrag = false; // bis zum Punkt folgt eine Bedingung
                ++i;
                continue;
            }
            if (dir->art == SPF_GLIED_BEZEICHNER && bis_text_ist_gleich(dir->text, bis_text(SCHLÜSSELWORT_MARKE)))
            {
                i += 2; // `#`, `marke` und Markenname übergehen
                continue;
            }
        }
        if (g->art == SPF_GLIED_BEZEICHNER)
        {
            if (erwartet_eintrag && !in_wenn_kopf)
            {
                if (bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_SONST)))
                {
                    continue;
                }
                erwartet_eintrag = false;
                continue;
            }
            if ((i == 0 || bed_glied(datei, i - 1)->art != SPF_GLIED_PISA) && !bed_ist_eingebauter_typ(b, g->text)
                && !bed_ist_lokal(datei, i, anfang))
            {
                bed_name_merken(b, namen, g->text, false, false);
            }
        }
    }
}

// Wird `name` zwischen `anfang` und `ende` als Variable oder Parameter eingeführt (`name |` oder `a, name |`)?
static w32
bed_ist_lokale_variable(const SPF_syntax_t* datei, g32 anfang, g32 ende, BIS_text_t name)
{
    g32 anzahl = bis_feld_anzahl(datei->glieder);
    for (g32 i = anfang; i < ende && i + 1 < anzahl; ++i)
    {
        SPF_glied_t* g = bed_glied(datei, i);
        if (g->art != SPF_GLIED_BEZEICHNER || !bis_text_ist_gleich(g->text, name)
            || (i > 0 && bed_glied(datei, i - 1)->art == SPF_GLIED_PISA)) // `y; p/x |= F().` führt nur y ein
        {
            continue;
        }
        g32 k = i + 1;
        while (k + 2 < anzahl && bed_glied(datei, k)->art == SPF_GLIED_KOMMA
               && bed_glied(datei, k + 1)->art == SPF_GLIED_BEZEICHNER)
        {
            k += 2;
        }
        if (bed_glied(datei, k)->art == SPF_GLIED_BALKEN
            && (!(k + 1 < anzahl && bed_glied(datei, k + 1)->art == SPF_GLIED_BALKEN)
                || (k + 2 < anzahl && bed_glied(datei, k + 2)->art == SPF_GLIED_ZUWEISUNG))) // `r ||= F().`
        {
            return true;
        }
    }
    return false;
}

// Dasselbe für eine Deklaration der Dateiebene samt dem Code, der darin eingefügt ist
static w32
bed_hat_lokale_variable(BED_t* b, const SYN_knoten_t* eigentümer, BIS_text_t name)
{
    if (bed_ist_lokale_variable(eigentümer->herkunft, eigentümer->glied_anfang, eigentümer->glied_ende, name))
    {
        return true;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
    {
        const SPF_syntax_t* text = bed_eingefügter_text(
            b, i, eigentümer->herkunft, eigentümer->glied_anfang, eigentümer->glied_ende);
        if (text != NULL && bed_ist_lokale_variable(text, 0, bis_feld_anzahl(text->glieder), name))
        {
            return true;
        }
    }
    return false;
}

// Steht das Glied `i` in den Klammern eines `Info(…)`?
static w32
bed_ist_in_info(const SPF_syntax_t* datei, g32 anfang, g32 i)
{
    g32 tiefe = 0;
    for (g32 k = i - 1; k > anfang; --k)
    {
        SPF_glied_art_e art = bed_glied(datei, k)->art;
        if (art == SPF_GLIED_RKLAMMER_ZU)
        {
            tiefe += 1;
        }
        else if (art == SPF_GLIED_RKLAMMER_AUF && tiefe > 0)
        {
            tiefe -= 1;
        }
        else if (art == SPF_GLIED_RKLAMMER_AUF && bis_text_ist_gleich(bed_glied(datei, k - 1)->text, bis_text("Info")))
        {
            return true;
        }
    }
    return false;
}

typedef enum BED_nennung_e
{
    BED_NENNT_NICHT,
    BED_NENNT_FÜR_TYP, // nur in `Info(…)`
    BED_NENNT_WERT,
} BED_nennung_e;

static BED_nennung_e
bed_nennung(const SPF_syntax_t* datei, g32 anfang, g32 ende, BIS_text_t name)
{
    BED_nennung_e erg = BED_NENNT_NICHT;
    for (g32 i = anfang; i < ende && i < bis_feld_anzahl(datei->glieder); ++i)
    {
        SPF_glied_t* g = bed_glied(datei, i);
        if (g->art != SPF_GLIED_BEZEICHNER || !bis_text_ist_gleich(g->text, name)
            || (i > 0 && bed_glied(datei, i - 1)->art == SPF_GLIED_PISA))
        {
            continue;
        }
        if (!bed_ist_in_info(datei, anfang, i))
        {
            return BED_NENNT_WERT;
        }
        erg = BED_NENNT_FÜR_TYP;
    }
    return erg;
}

// Steht `name` zwischen `anfang` und `ende` und dort nur in `Info(…)`, wie `Info(name)` oder `Info(name/feld)`?
// Das fragt nach dem Typ und liest den Wert nicht; der darf also erst zur Laufzeit feststehen
static w32
bed_fragt_nur_typ(const SPF_syntax_t* datei, g32 anfang, g32 ende, BIS_text_t name)
{
    return bed_nennung(datei, anfang, ende, name) == BED_NENNT_FÜR_TYP;
}

// Dasselbe samt dem Code, der dort eingefügt ist
static w32
bed_fragt_überall_nur_typ(BED_t* b, const SPF_syntax_t* datei, g32 anfang, g32 ende, BIS_text_t name)
{
    BED_nennung_e erg = bed_nennung(datei, anfang, ende, name);
    for (n64 i = 0; erg != BED_NENNT_WERT && i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
    {
        const SPF_syntax_t* text = bed_eingefügter_text(b, i, datei, anfang, ende);
        BED_nennung_e dort = text != NULL
            ? bed_nennung(text, 0, bis_feld_anzahl(text->glieder), name) : BED_NENNT_NICHT;
        erg = dort > erg ? dort : erg;
    }
    return erg == BED_NENNT_FÜR_TYP;
}

// --- Eigentümer und Parameter -------------------------------------------------------------------

// Anweisung der Dateiebene, in der der Knoten steht; Teile eines `fremd`-Blocks zählen nicht
static SYN_knoten_t*
bed_eigentümer(BED_t* b, const SYN_knoten_t* knoten)
{
    BIS_Feld(SYN_knoten_t*) anweisungen = b->semantik->asb->anweisungen;
    for (g32 i = 0; i < bis_feld_anzahl(anweisungen); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(anweisungen, i);
        SYN_knoten_t* dekl = k->art == AST_KNOTEN_ANWEISUNG_DEKLARATION
            ? k->anweisung->deklaration.deklaration : NULL;
        if (dekl != NULL && !dekl->deklaration->ist_fremd && dekl->art != AST_KNOTEN_DEKLARATION_BIBLIOTHEK
            && k->herkunft != NULL && bed_im_bereich(k->herkunft, k->glied_anfang, k->glied_ende, knoten))
        {
            return k;
        }
    }
    return NULL;
}

static w32
bed_nennt_parameter(const SYN_deklaration_t* dekl, BIS_text_t name)
{
    for (g32 i = 0; i < bis_feld_anzahl(dekl->generik_parameter); ++i)
    {
        SYN_generik_param_t* p = bis_feld_zgr_element(dekl->generik_parameter, i);
        if (bis_text_ist_gleich(p->name, name))
        {
            return true;
        }
    }
    return false;
}

// Ist `name` ein Typ- oder Wertparameter der Deklaration (oder Methode), in der `knoten` steht?
static w32
bed_ist_parameter(const SYN_knoten_t* eigentümer, const SYN_knoten_t* knoten, BIS_text_t name)
{
    if (eigentümer == NULL || eigentümer->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
    {
        return false;
    }
    SYN_knoten_t* dekl = eigentümer->anweisung->deklaration.deklaration;
    if (bed_nennt_parameter(dekl->deklaration, name))
    {
        return true;
    }
    BIS_Feld(SYN_knoten_t*) mitglieder = {0};
    if (dekl->art == AST_KNOTEN_DEKLARATION_IMPL)
    {
        mitglieder = dekl->deklaration->impl.hat_mitglieder
            ? dekl->deklaration->impl.mitglieder : dekl->deklaration->impl.methoden;
    }
    else if (dekl->art == AST_KNOTEN_DEKLARATION_SCHABLONE)
    {
        mitglieder = dekl->deklaration->schablone.eigenschaften;
    }
    else if (dekl->art == AST_KNOTEN_DEKLARATION_VEREINIGUNG)
    {
        mitglieder = dekl->deklaration->vereinigung.eigenschaften;
    }
    for (g32 i = 0; i < bis_feld_anzahl(mitglieder); ++i)
    {
        SYN_knoten_t* m = bis_feld_zgr_element(mitglieder, i);
        if (m->art != AST_KNOTEN_ANWEISUNG_BEDINGT && m->herkunft != NULL
            && bed_im_bereich(m->herkunft, m->glied_anfang, m->glied_ende, knoten)
            && bed_nennt_parameter(m->deklaration, name))
        {
            return true;
        }
    }
    return false;
}

// Fragt die Bedingung mit `Info(name)` nach dem Typ einer Variable oder eines Parameters der umgebenden Routine?
// Der steht erst fest, wenn die Semantik an dieser Stelle ankommt
static w32
bed_fragt_lokalen_typ(BED_t* b, const SYN_knoten_t* eigentümer, const SPF_syntax_t* datei, g32 anfang, g32 ende)
{
    SYN_knoten_t* dekl = bed_deklaration((SYN_knoten_t*)eigentümer);
    if (dekl == NULL || (dekl->art != AST_KNOTEN_DEKLARATION_ROUTINE && dekl->art != AST_KNOTEN_DEKLARATION_IMPL))
    {
        return false;
    }
    for (g32 i = anfang; i < ende; ++i)
    {
        SPF_glied_t* g = bed_glied(datei, i);
        if (g->art == SPF_GLIED_BEZEICHNER
            && bed_fragt_nur_typ(datei, anfang, ende, g->text)
            && (bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_EGO))
                || bed_hat_lokale_variable(b, eigentümer, g->text)))
        {
            return true;
        }
    }
    return false;
}

// Nennen die Glieder einen Typ- oder Wertparameter der Deklaration, in der `knoten` steht, oder einen lokalen Typ?
static w32
bed_glieder_abhängig(
    BED_t* b, const SYN_knoten_t* eigentümer, const SYN_knoten_t* knoten, const SPF_syntax_t* datei, g32 anfang, g32 ende)
{
    if (bed_fragt_lokalen_typ(b, eigentümer, datei, anfang, ende))
    {
        return true;
    }
    for (g32 i = anfang; i < ende; ++i)
    {
        SPF_glied_t* g = bed_glied(datei, i);
        if (g->art == SPF_GLIED_BEZEICHNER && (i == 0 || bed_glied(datei, i - 1)->art != SPF_GLIED_PISA)
            && bed_ist_parameter(eigentümer, knoten, g->text))
        {
            return true;
        }
    }
    return false;
}

// Hängt die Bedingung (oder eine umgebende) von einem Typ- oder Wertparameter ab?
static w32
bed_abhängig(BED_t* b, SYN_knoten_t* knoten)
{
    if (knoten->anweisung->bedingt.abhängig)
    {
        return true;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
    {
        SYN_knoten_t* w = bis_sf_element(&b->auflösung->bedingte, i)->knoten;
        if (w != knoten
            && (bed_im_bereich(w->herkunft, w->anweisung->bedingt.dann_anfang, w->anweisung->bedingt.dann_ende, knoten)
                || bed_im_bereich(
                    w->herkunft, w->anweisung->bedingt.sonst_anfang, w->anweisung->bedingt.sonst_ende, knoten))
            && bed_abhängig(b, w))
        {
            knoten->anweisung->bedingt.abhängig = true;
            return true;
        }
    }
    SYN_knoten_t* eigentümer = bed_eigentümer(b, knoten);
    if (eigentümer == NULL)
    {
        return false;
    }
    w32 abhängig = bed_glieder_abhängig(
        b, eigentümer, knoten, knoten->herkunft, knoten->glied_anfang, knoten->glied_ende);
    // `#wenn #einfügen »T == G32«`: Auch der eingefügte Teil der Bedingung zählt, solange er offen ist, sie selbst
    for (n64 i = 0; !abhängig && i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
    {
        SYN_knoten_t* w = bis_sf_element(&b->auflösung->bedingte, i)->knoten;
        if (w == knoten || !bed_ist_im_ausdruck(w)
            || !bed_im_bereich(knoten->herkunft, knoten->glied_anfang, knoten->glied_ende, w))
        {
            continue;
        }
        const SPF_syntax_t* text = w->anweisung->bedingt.einfügung->syntax;
        abhängig = text != NULL
            ? bed_glieder_abhängig(b, eigentümer, w, text, 0, bis_feld_anzahl(text->glieder))
            : bed_abhängig(b, w);
    }
    knoten->anweisung->bedingt.abhängig = abhängig;
    return abhängig;
}

// Gilt die Konstante für `von` nicht, weil sie in einem anderen Zweig eines abhängigen `#wenn` steht?
static w32
bed_in_fremdem_zweig(BED_t* b, const SYN_knoten_t* konstante, const SYN_knoten_t* von)
{
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
    {
        SYN_knoten_t* w = bis_sf_element(&b->auflösung->bedingte, i)->knoten;
        g32 anfänge[2] = { w->anweisung->bedingt.dann_anfang, w->anweisung->bedingt.sonst_anfang };
        g32 enden[2] = { w->anweisung->bedingt.dann_ende, w->anweisung->bedingt.sonst_ende };
        for (g32 z = 0; z < 2; ++z)
        {
            if (bed_im_bereich(w->herkunft, anfänge[z], enden[z], konstante)
                && !bed_im_bereich(w->herkunft, anfänge[z], enden[z], von) && bed_abhängig(b, w))
            {
                return true;
            }
        }
    }
    return false;
}

// --- Meldungen ----------------------------------------------------------------------------------

// Wie die übrigen Meldungen abhängiger Bedingungen: Definitionsprüfung und Ausprägung melden nur einmal
static void
bed_melden_semantik(SEM_t* semantik, SPF_spanne_t spanne, const char* format, BIS_text_t name)
{
    BIS_speicher_t* sp = semantik->schöpfer->pspeicher;
    char puffer[512];
    snprintf(puffer, sizeof(puffer), format, (int)name.größe, name.größe > 0 ? name.daten : "");
    char* kopie = sp->Anfordern(sp, (g64)strlen(puffer) + 1);
    strcpy(kopie, puffer);
    sem_bedingt_melden(sp, semantik, spanne, kopie);
}

static void
bed_parameter_melden(BED_t* b, SPF_spanne_t spanne, const char* format, BIS_text_t name)
{
    char puffer[512];
    snprintf(puffer, sizeof(puffer), format, (int)name.größe, name.daten != NULL ? name.daten : "");
    modul_parameter_melden(b->speicher, b->semantik->diagnostik, spanne, puffer, SPF_DIAGNOSTIK_SCHWERE_FEHLER);
}

static void
bed_melden(BED_t* b, SPF_spanne_t spanne, const char* format, BIS_text_t name)
{
    char puffer[512];
    snprintf(puffer, sizeof(puffer), format, (int)name.größe, name.daten != NULL ? name.daten : "");
    g64 länge = (g64)strlen(puffer);
    char* kopie = b->speicher->Anfordern(b->speicher, länge + 1);
    memcpy(kopie, puffer, (size_t)länge + 1);
    spf_diagnostik_melden_fehler(b->speicher, b->semantik->diagnostik, spanne,
        spf_fehler(b->speicher, bis_text(kopie), SPF_FEHLER_KENNUNG_BEDINGT_FEHLER));
}

// --- Erneutes Einlesen --------------------------------------------------------------------------

typedef struct BED_lesestand_t
{
    g32 glied_index;
    g32 bedingt_tiefe;
    g32 rekursion_tiefe;
    w32 nachlesen;
    SPF_diagnostik_t diagnostik;
} BED_lesestand_t;

static BED_lesestand_t
bed_lesen_beginnen(BED_t* b, SPF_syntax_t* datei, g32 anfang)
{
    BED_lesestand_t stand = {
        .glied_index = datei->glied_index,
        .bedingt_tiefe = datei->bedingt_tiefe,
        .rekursion_tiefe = datei->rekursion_tiefe,
        .nachlesen = datei->nachlesen,
        .diagnostik = datei->diagnostik,
    };
    // Die Meldungen sind beim ersten Einlesen schon erfasst worden
    datei->diagnostik.meldungen = bis_feld_zgr(b->speicher, sizeof(SPF_meldung_t));
    datei->glied_index = anfang;
    datei->bedingt_tiefe = 0;
    datei->rekursion_tiefe = 0;
    datei->nachlesen = true;
    return stand;
}

static void
bed_lesen_beenden(SPF_syntax_t* datei, BED_lesestand_t stand)
{
    datei->glied_index = stand.glied_index;
    datei->bedingt_tiefe = stand.bedingt_tiefe;
    datei->rekursion_tiefe = stand.rekursion_tiefe;
    datei->nachlesen = stand.nachlesen;
    datei->diagnostik = stand.diagnostik;
}

// --- Abhängigkeiten -----------------------------------------------------------------------------

typedef struct BED_abschluss_t
{
    BED_namen_t namen;
    BED_knoten_t elemente; // benötigte Anweisungen der Dateiebene
    BED_knoten_t lokale;   // benötigte Konstanten aus der umgebenden Routine
    const SPF_syntax_t* datei; // der Ausdruck selbst: seine Glieder von `anfang` bis `ende`
    g32 anfang;
    g32 ende;
    BED_texte_t rufe;    // alle `x/Name(…)` darin und im Aufgenommenen
    n64 rufe_elemente;   // so viele Elemente und lokale Konstanten sind dafür schon gelesen
    n64 rufe_lokale;
    w32 rufe_begonnen;
} BED_abschluss_t;

static BED_ergebnis_e bed_konstante_auswerten(BED_t* b, SPF_auflösung_eintrag_t* e);
static BED_ergebnis_e bed_import_auswerten(BED_t* b, SPF_auflösung_eintrag_t* e);
static void bed_impl_aufnehmen(BED_t* b, BED_abschluss_t* a, SYN_knoten_t* knoten);
static w32 bed_wartet_auf_import(BED_t* b, const SYN_knoten_t* knoten);

static w32
bed_enthält(BED_knoten_t* liste, const SYN_knoten_t* knoten)
{
    for (n64 i = 0; i < bis_sf_anzahl(liste); ++i)
    {
        if (bis_sf_wert(liste, i) == knoten)
        {
            return true;
        }
    }
    return false;
}

static SPF_auflösung_eintrag_t*
bed_konstante_suchen(BED_t* b, const SYN_knoten_t* dekl)
{
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->konstanten); ++i)
    {
        SPF_auflösung_eintrag_t* e = bis_sf_element(&b->auflösung->konstanten, i);
        if (e->knoten == dekl)
        {
            return e;
        }
    }
    return NULL;
}

// Die Argumente, die ein `#import` (mit oder ohne Namen) übergibt; NULL ohne Argumente
static SPF_auflösung_eintrag_t*
bed_import_suchen(BED_t* b, SYN_knoten_t* knoten)
{
    SYN_knoten_t* dekl = bed_deklaration(knoten);
    const SYN_knoten_t* argumente = NULL;
    if (knoten->art == AST_KNOTEN_ANWEISUNG_IMPORT)
    {
        argumente = knoten->anweisung->import.argumente;
    }
    else if (dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_IMPORT)
    {
        argumente = dekl->deklaration->import.ausdruck->ausdruck->import.argumente;
    }
    for (n64 i = 0; argumente != NULL && i < bis_sf_anzahl(&b->auflösung->importe); ++i)
    {
        SPF_auflösung_eintrag_t* e = bis_sf_element(&b->auflösung->importe, i);
        if (e->knoten == argumente)
        {
            return e;
        }
    }
    return NULL;
}

static w32
bed_ist_auf_dateiebene(BED_t* b, const SYN_knoten_t* dekl)
{
    BIS_Feld(SYN_knoten_t*) anweisungen = b->semantik->asb->anweisungen;
    for (g32 i = 0; i < bis_feld_anzahl(anweisungen); ++i)
    {
        if (bed_deklaration(bis_feld_zgr_element(anweisungen, i)) == dekl)
        {
            return true;
        }
    }
    return false;
}

// Nimmt eine Anweisung der Dateiebene samt ihren Namen auf
static BED_ergebnis_e
bed_element_aufnehmen(BED_t* b, BED_abschluss_t* a, SYN_knoten_t* knoten)
{
    if (knoten->herkunft == NULL || bed_enthält(&a->elemente, knoten))
    {
        return BED_OK;
    }

    // Unvollständig, solange darin ein `#wenn` offen ist
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
    {
        SPF_auflösung_eintrag_t* w = bis_sf_element(&b->auflösung->bedingte, i);
        if (w->knoten->anweisung->bedingt.ist_annahme)
        {
            continue; // deklariert nichts und darf nach der Routine fragen, in der es steht
        }
        if (bed_im_bereich(knoten->herkunft, knoten->glied_anfang, knoten->glied_ende, w->knoten) && bed_offen(b, w))
        {
            return BED_BLOCKIERT;
        }
    }

    SYN_knoten_t* dekl = bed_deklaration(knoten);
    if (dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_KONSTANTE)
    {
        SPF_auflösung_eintrag_t* e = bed_konstante_suchen(b, dekl);
        if (e != NULL)
        {
            BED_ergebnis_e erg = bed_konstante_auswerten(b, e);
            if (erg != BED_OK)
            {
                return erg;
            }
        }
    }
    SPF_auflösung_eintrag_t* argumente = bed_import_suchen(b, knoten);
    if (argumente != NULL)
    {
        BED_ergebnis_e erg = bed_import_auswerten(b, argumente);
        if (erg != BED_OK)
        {
            return erg;
        }
    }

    bis_sf_hinzufügen(b->speicher, &a->elemente, knoten);
    if (dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_TYP_ALIAS && dekl->deklaration->parameter_gesetzt)
    {
        // Standard und Schranken zählen nicht mehr; eigene `impl` für den übergebenen Typ schon
        SEM_datentyp_t* typ = dekl->deklaration->parameter_typ;
        if (typ->symbol != NULL)
        {
            BED_name_t name = { .name = typ->symbol->name, .nur_impl = true };
            bis_sf_hinzufügen(b->speicher, &a->namen, name);
        }
        return BED_OK;
    }
    bed_lokale_vermerken(b, knoten);
    if (b->rümpfe != NULL && dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_IMPL)
    {
        bed_impl_aufnehmen(b, a, knoten);
        return BED_OK;
    }
    bed_eingefügte_namen_sammeln(b, &a->namen, knoten->herkunft, knoten->glied_anfang, knoten->glied_ende, false);
    // Der eigene Name eines Typs holte sonst dessen `impl` dazu, auch wenn nur `TypGröße(Name)` fragt
    if (dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_VARIANTE)
    {
        bed_variante_namen_sammeln(b, &a->namen, knoten->herkunft, knoten->glied_anfang + 1, knoten->glied_ende);
        return BED_OK;
    }
    w32 ist_typ = dekl != NULL && (dekl->art == AST_KNOTEN_DEKLARATION_TYP_ALIAS
        || dekl->art == AST_KNOTEN_DEKLARATION_SCHABLONE || dekl->art == AST_KNOTEN_DEKLARATION_VEREINIGUNG);
    bed_namen_sammeln(
        b, &a->namen, knoten->herkunft, knoten->glied_anfang + (ist_typ ? 1 : 0), knoten->glied_ende, false);
    return BED_OK;
}

// Nennt die Anweisung ein Modul, dessen Argumente gerade ausgewertet werden?
static w32
bed_nennt_laufenden_import(BED_t* b, const SYN_knoten_t* knoten)
{
    BIS_Feld(SYN_knoten_t*) anweisungen = b->semantik->asb->anweisungen;
    for (g32 i = 0; knoten->herkunft != NULL && i < bis_feld_anzahl(anweisungen); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(anweisungen, i);
        const SPF_auflösung_eintrag_t* argumente = bed_import_suchen(b, k);
        if (argumente == NULL || argumente->zustand != SPF_AUFLÖSUNG_LÄUFT)
        {
            continue;
        }
        for (g32 g = knoten->glied_anfang; g < knoten->glied_ende && g < bis_feld_anzahl(knoten->herkunft->glieder); ++g)
        {
            const SPF_glied_t* glied = bed_glied(knoten->herkunft, g);
            if (glied->art == SPF_GLIED_BEZEICHNER && bed_deklariert(k, glied->text))
            {
                return true;
            }
        }
    }
    return false;
}

// Steht bei `i` das Modul in `Bit/SchiebeLinks(…)`? Dessen Routinen rechnen nur mit eingebauten Zahlen, ein `impl` aus
// einem anderen Modul brauchen sie nie. Gälten sie als Methoden, übersetzte jede Maske alle Importe ohne Namen noch einmal
static w32
bed_ist_bit_modul(BED_t* b, const SPF_syntax_t* datei, g32 i, g32 grenze)
{
    if (i < grenze || bed_glied(datei, i)->art != SPF_GLIED_BEZEICHNER
        || (i > 0 && bed_glied(datei, i - 1)->art == SPF_GLIED_PISA) || bed_ist_lokal(datei, i, grenze))
    {
        return false;
    }
    w32 erg = false;
    BIS_Feld(SYN_knoten_t*) anweisungen = b->semantik->asb->anweisungen;
    for (g32 k = 0; k < bis_feld_anzahl(anweisungen); ++k)
    {
        SYN_knoten_t* knoten = bis_feld_zgr_element(anweisungen, k);
        if (!bed_deklariert(knoten, bed_glied(datei, i)->text))
        {
            continue;
        }
        const SYN_knoten_t* dekl = bed_deklaration(knoten);
        if (dekl->art != AST_KNOTEN_DEKLARATION_IMPORT || !bis_text_ist_gleich(
                dekl->deklaration->import.ausdruck->ausdruck->import.dateiname, bis_text(SPF_MODUL_BIT)))
        {
            return false;
        }
        erg = true;
    }
    return erg;
}

// `name`: ein bestimmtes Mitglied, leer für irgendeins
static w32
bed_glieder_rufen_mitglied(BED_t* b, const SPF_syntax_t* datei, g32 anfang, g32 ende, BIS_text_t name)
{
    for (g32 i = anfang; i + 2 < ende; ++i)
    {
        if (bed_glied(datei, i)->art == SPF_GLIED_PISA
            && bed_glied(datei, i + 1)->art == SPF_GLIED_BEZEICHNER
            && (name.größe == 0 || bis_text_ist_gleich(bed_glied(datei, i + 1)->text, name))
            && bed_glied(datei, i + 2)->art == SPF_GLIED_RKLAMMER_AUF
            && !bed_ist_bit_modul(b, datei, i - 1, anfang))
        {
            return true;
        }
    }
    return false;
}

// Steht in den Gliedern des Knotens oder dem dort Eingefügten ein Aufruf `x/Name(…)`? Ohne bekannte Glieder gilt das
// als möglich
static w32
bed_ruft_mitglied(BED_t* b, const SYN_knoten_t* knoten, BIS_text_t name)
{
    if (knoten->herkunft == NULL || knoten->glied_ende <= knoten->glied_anfang)
    {
        return true;
    }
    w32 erg = bed_glieder_rufen_mitglied(b, knoten->herkunft, knoten->glied_anfang, knoten->glied_ende, name);
    for (n64 i = 0; !erg && i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
    {
        const SPF_syntax_t* text =
            bed_eingefügter_text(b, i, knoten->herkunft, knoten->glied_anfang, knoten->glied_ende);
        erg = text != NULL && bed_glieder_rufen_mitglied(b, text, 0, bis_feld_anzahl(text->glieder), name);
    }
    return erg;
}

static w32
bed_abschluss_ruft_mitglied(BED_t* b, BED_abschluss_t* a, const SPF_auflösung_eintrag_t* selbst, BIS_text_t name)
{
    w32 erg = bed_ruft_mitglied(b, selbst->knoten, name);
    for (n64 i = 0; !erg && i < bis_sf_anzahl(&a->elemente); ++i)
    {
        erg = bed_ruft_mitglied(b, bis_sf_wert(&a->elemente, i), name);
    }
    for (n64 i = 0; !erg && i < bis_sf_anzahl(&a->lokale); ++i)
    {
        erg = bed_ruft_mitglied(b, bis_sf_wert(&a->lokale, i), name);
    }
    return erg;
}

// `code/Knoten()`: Die Methode steht in std/ersteller.sss, und nichts davon muss sonst genannt sein
static w32
bed_abschluss_liest_knoten(BED_t* b, BED_abschluss_t* a, const SPF_auflösung_eintrag_t* selbst)
{
    for (n64 i = 0; i < bis_sf_anzahl(&a->namen); ++i)
    {
        if (bis_text_ist_gleich(bis_sf_wert(&a->namen, i).name, bis_text("Code")))
        {
            return bed_abschluss_ruft_mitglied(b, a, selbst, bis_text("Knoten"));
        }
    }
    return false;
}

static w32
bed_importiert_ersteller(const SYN_knoten_t* dekl)
{
    return dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_IMPORT
        && bis_text_ist_gleich(
            dekl->deklaration->import.ausdruck->ausdruck->import.dateiname, bis_text("std/ersteller.sss"));
}

// Kann der Wert von einem `#import` ohne Namen abhängen? Nur wenn ein Name weder eingebaut noch in dieser
// Einheit deklariert ist oder eine Methode gerufen wird, deren `impl` aus einem Modul kommen kann.
// Sonst übersetzte jede Konstante wie `ANZAHL || N64(Art/Letzte) + 1` alle importierten Module noch einmal.
static w32
bed_braucht_importe(BED_t* b, BED_abschluss_t* a, const SPF_auflösung_eintrag_t* selbst)
{
    if (bed_abschluss_ruft_mitglied(b, a, selbst, bis_text("")))
    {
        return true;
    }
    for (n64 n = 0; n < bis_sf_anzahl(&a->namen); ++n)
    {
        BED_name_t name = bis_sf_wert(&a->namen, n);
        w32 bekannt = name.nur_impl
            || spf_sem_zone_symbol_suchen(b->semantik->system, name.name, false) != NULL;
        for (n64 i = 0; !bekannt && i < bis_sf_anzahl(&a->elemente); ++i)
        {
            SYN_knoten_t* k = bis_sf_wert(&a->elemente, i);
            SYN_knoten_t* dekl = bed_deklaration(k);
            // Ein `impl` erweitert den Typ nur
            bekannt = dekl != NULL && dekl->art != AST_KNOTEN_DEKLARATION_IMPL && bed_deklariert(k, name.name);
        }
        for (n64 i = 0; !bekannt && i < bis_sf_anzahl(&a->lokale); ++i)
        {
            SYN_knoten_t* n0 = bis_feld_zgr_element(bis_sf_wert(&a->lokale, i)->deklaration->namen, 0);
            bekannt = bis_text_ist_gleich(n0->ausdruck->bezeichner.wert, name.name);
        }
        if (!bekannt)
        {
            return true;
        }
    }
    return false;
}

// --- `impl` von Grundtypen ----------------------------------------------------------------------

// Ein Literal nennt seinen Typ nicht: `"abcd"/Lang()` braucht `impl Text`, ohne dass »Text« irgendwo steht. Alle
// `impl` der Grundtypen aufzunehmen hinge jede Konstante an ihnen, darum zählen nur die mit einer gerufenen Methode
// oder einem genannten Vertrag

static w32
bed_text_enthalten(const BED_texte_t* liste, BIS_text_t text)
{
    for (n64 i = 0; i < bis_sf_anzahl(liste); ++i)
    {
        BIS_text_t anderer = bis_sf_wert(liste, i);
        if (bis_text_ist_gleich(anderer, text))
        {
            return true;
        }
    }
    return false;
}

static void
bed_rufe_in_gliedern(BED_t* b, BED_abschluss_t* a, const SPF_syntax_t* datei, g32 anfang, g32 ende)
{
    g32 anzahl = bis_feld_anzahl(datei->glieder);
    for (g32 i = anfang; i + 2 < ende && i + 2 < anzahl; ++i)
    {
        if (bed_glied(datei, i)->art != SPF_GLIED_PISA || bed_glied(datei, i + 1)->art != SPF_GLIED_BEZEICHNER)
        {
            continue;
        }
        g32 danach = bed_glied(datei, i + 2)->art;
        BIS_text_t name = bed_glied(datei, i + 1)->text;
        if ((danach == SPF_GLIED_RKLAMMER_AUF || danach == SPF_GLIED_EKLAMMER_AUF)
            && !bed_text_enthalten(&a->rufe, name))
        {
            bis_sf_hinzufügen(b->speicher, &a->rufe, name);
        }
    }
}

static void
bed_rufe_im_bereich(BED_t* b, BED_abschluss_t* a, const SPF_syntax_t* datei, g32 anfang, g32 ende)
{
    if (datei == NULL)
    {
        return;
    }
    bed_rufe_in_gliedern(b, a, datei, anfang, ende);
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
    {
        const SPF_syntax_t* text = bed_eingefügter_text(b, i, datei, anfang, ende);
        if (text != NULL)
        {
            bed_rufe_in_gliedern(b, a, text, 0, bis_feld_anzahl(text->glieder));
        }
    }
}

// Liest, was seit dem letzten Mal dazukam
static void
bed_rufe_nachtragen(BED_t* b, BED_abschluss_t* a)
{
    if (!a->rufe_begonnen)
    {
        a->rufe_begonnen = true;
        bed_rufe_im_bereich(b, a, a->datei, a->anfang, a->ende);
    }
    for (; a->rufe_elemente < bis_sf_anzahl(&a->elemente); ++a->rufe_elemente)
    {
        const SYN_knoten_t* k = bis_sf_wert(&a->elemente, a->rufe_elemente);
        bed_rufe_im_bereich(b, a, k->herkunft, k->glied_anfang, k->glied_ende);
    }
    for (; a->rufe_lokale < bis_sf_anzahl(&a->lokale); ++a->rufe_lokale)
    {
        const SYN_knoten_t* k = bis_sf_wert(&a->lokale, a->rufe_lokale);
        bed_rufe_im_bereich(b, a, k->herkunft, k->glied_anfang, k->glied_ende);
    }
}

// Deklariert der Knoten (`impl` oder Vertrag) etwas, das gerufen wird: `Name || …`?
static w32
bed_deklariert_gerufenes(const BED_abschluss_t* a, const SYN_knoten_t* knoten)
{
    g32 anzahl = bis_feld_anzahl(knoten->herkunft->glieder);
    for (g32 i = knoten->glied_anfang; i + 2 < knoten->glied_ende && i + 2 < anzahl; ++i)
    {
        if (bed_glied(knoten->herkunft, i)->art == SPF_GLIED_BEZEICHNER
            && bed_glied(knoten->herkunft, i + 1)->art == SPF_GLIED_BALKEN
            && bed_glied(knoten->herkunft, i + 2)->art == SPF_GLIED_BALKEN
            && bed_text_enthalten(&a->rufe, bed_glied(knoten->herkunft, i)->text))
        {
            return true;
        }
    }
    return false;
}

// Ist `knoten` ein `impl` für einen Grundtyp, das der Ausdruck brauchen kann?
static w32
bed_grundtyp_impl_gebraucht(BED_t* b, BED_abschluss_t* a, SYN_knoten_t* knoten)
{
    SYN_knoten_t* dekl = bed_deklaration(knoten);
    if (dekl == NULL || dekl->art != AST_KNOTEN_DEKLARATION_IMPL || knoten->herkunft == NULL)
    {
        return false;
    }
    const SPF_syntax_t* datei = knoten->herkunft;
    g32 anzahl = bis_feld_anzahl(datei->glieder);
    g32 kopf = -1; // hinter `impl`
    g32 ziel = -1; // hinter `für`
    g32 ende = knoten->glied_anfang;
    for (; ende < knoten->glied_ende && ende < anzahl && bed_glied(datei, ende)->art != SPF_GLIED_GKLAMMER_AUF; ++ende)
    {
        const SPF_glied_t* g = bed_glied(datei, ende);
        if (g->art != SPF_GLIED_BEZEICHNER)
        {
            continue;
        }
        if (kopf < 0 && bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_IMPL)))
        {
            kopf = ende + 1;
        }
        else if (ziel < 0 && bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_FÜR)))
        {
            ziel = ende + 1;
        }
    }
    g32 erster = ziel >= 0 ? ziel : kopf;
    while (erster >= 0 && erster < ende && bed_glied(datei, erster)->art != SPF_GLIED_BEZEICHNER)
    {
        ++erster;
    }
    if (erster < 0 || erster >= ende || !bed_ist_eingebauter_typ(b, bed_glied(datei, erster)->text))
    {
        return false;
    }

    bed_rufe_nachtragen(b, a);
    if (bed_deklariert_gerufenes(a, knoten))
    {
        return true;
    }
    for (g32 i = kopf; ziel >= 0 && i < ziel - 1; ++i)
    {
        const SPF_glied_t* g = bed_glied(datei, i);
        if (g->art != SPF_GLIED_BEZEICHNER || bed_glied(datei, i - 1)->art == SPF_GLIED_PISA
            || bed_ist_eingebauter_typ(b, g->text))
        {
            continue;
        }
        for (n64 n = 0; n < bis_sf_anzahl(&a->namen); ++n)
        {
            BED_name_t name = bis_sf_wert(&a->namen, n);
            if (!name.nur_impl && bis_text_ist_gleich(name.name, g->text))
            {
                return true;
            }
        }
        // Eine Methode mit Rumpf steht nur im Vertrag
        BIS_Feld(SYN_knoten_t*) anweisungen = b->semantik->asb->anweisungen;
        for (g32 k = 0; k < bis_feld_anzahl(anweisungen); ++k)
        {
            SYN_knoten_t* vertrag = bis_feld_zgr_element(anweisungen, k);
            SYN_knoten_t* vd = bed_deklaration(vertrag);
            if (vd != NULL && vd->art != AST_KNOTEN_DEKLARATION_IMPL && vertrag->herkunft != NULL
                && bed_deklariert(vertrag, g->text) && bed_deklariert_gerufenes(a, vertrag))
            {
                return true;
            }
        }
    }
    return false;
}

static w32
bed_zweig_hat_grundtyp_impl(BED_t* b, BED_abschluss_t* a, BIS_Feld(SYN_knoten_t*) zweig)
{
    for (g32 i = 0; i < bis_feld_anzahl(zweig); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(zweig, i);
        if (k->art == AST_KNOTEN_ANWEISUNG_BEDINGT
            ? !k->anweisung->bedingt.varianten
                && (bed_zweig_hat_grundtyp_impl(b, a, k->anweisung->bedingt.dann)
                    || bed_zweig_hat_grundtyp_impl(b, a, k->anweisung->bedingt.sonst))
            : bed_grundtyp_impl_gebraucht(b, a, k))
        {
            return true;
        }
    }
    return false;
}

static BED_ergebnis_e
bed_grundtyp_impl_aufnehmen(BED_t* b, BED_abschluss_t* a, const SPF_auflösung_eintrag_t* selbst)
{
    BIS_Feld(SYN_knoten_t*) anweisungen = b->semantik->asb->anweisungen;
    n64 vorher = 0;
    do // ein Rumpf kann weitere rufen
    {
        vorher = bis_sf_anzahl(&a->elemente);
        for (g32 i = 0; i < bis_feld_anzahl(anweisungen); ++i)
        {
            SYN_knoten_t* k = bis_feld_zgr_element(anweisungen, i);
            if (bed_grundtyp_impl_gebraucht(b, a, k))
            {
                BED_ergebnis_e erg = bed_element_aufnehmen(b, a, k);
                if (erg != BED_OK)
                {
                    return erg;
                }
            }
        }
    } while (bis_sf_anzahl(&a->elemente) > vorher);

    // Ein offenes `#wenn` der Dateiebene kann noch eines bringen
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
    {
        SPF_auflösung_eintrag_t* w = bis_sf_element(&b->auflösung->bedingte, i);
        if (w == selbst || !bed_offen(b, w) || bed_eigentümer(b, w->knoten) != NULL)
        {
            continue;
        }
        if (bed_zweig_hat_grundtyp_impl(b, a, w->knoten->anweisung->bedingt.dann)
            || bed_zweig_hat_grundtyp_impl(b, a, w->knoten->anweisung->bedingt.sonst))
        {
            return BED_BLOCKIERT;
        }
    }
    return BED_OK;
}

// `eigentümer`: die Anweisung der Dateiebene, in der die Bedingung bzw. lokale Konstante steht, oder NULL
static BED_ergebnis_e
bed_abschluss_bilden(BED_t* b, BED_abschluss_t* a, const SPF_auflösung_eintrag_t* selbst, SYN_knoten_t* eigentümer)
{
    BIS_Feld(SYN_knoten_t*) anweisungen = b->semantik->asb->anweisungen;
    g32 anzahl = bis_feld_anzahl(anweisungen);

    // `mit`, `#import` und `#umgebung` wirken ohne eigenen Namen. Sie kommen dazu, sobald überhaupt
    // etwas aus dem Programm gebraucht wird; `BETRIEBSSYSTEM == /Linux` braucht nichts davon.
    // `#import` kommt zuletzt, wenn die Namen aus `mit` und `#umgebung` feststehen.
    w32 mit_umfeld = false;
    w32 mit_importen = false;
    if (!a->rufe_begonnen) // sonst kommt nach einem Fehlschlag nur etwas dazu
    {
        bis_sf_init(&a->rufe);
    }
    // Die Methode eines Literals kann aus einem `#import` kommen, auch wenn sonst nichts genannt ist
    bed_rufe_nachtragen(b, a);
    w32 ruft_methode = bis_sf_anzahl(&a->rufe) > 0;
    for (n64 n = 0;; ++n)
    {
        if (n >= bis_sf_anzahl(&a->namen))
        {
            BED_ergebnis_e impl = bed_grundtyp_impl_aufnehmen(b, a, selbst);
            if (impl != BED_OK)
            {
                return impl;
            }
        }
        if (n >= bis_sf_anzahl(&a->namen))
        {
            w32 knoten = bed_abschluss_liest_knoten(b, a, selbst);
            w32 gebraucht = knoten || ruft_methode || bis_sf_anzahl(&a->elemente) > 0;
            for (n64 i = 0; !gebraucht && i < bis_sf_anzahl(&a->namen); ++i)
            {
                BED_name_t offener = bis_sf_wert(&a->namen, i);
                gebraucht = offener.direkt
                    && spf_sem_zone_symbol_suchen(b->semantik->system, offener.name, false) == NULL;
            }
            if (mit_importen || !gebraucht || (mit_umfeld && !bed_braucht_importe(b, a, selbst)))
            {
                break;
            }
            mit_importen = mit_umfeld;
            mit_umfeld = true;
            for (g32 i = 0; i < anzahl; ++i)
            {
                SYN_knoten_t* k = bis_feld_zgr_element(anweisungen, i);
                SYN_knoten_t* dekl = bed_deklaration(k);
                // Ein `#import` ohne Namen, dessen eigene Argumente gerade ausgewertet werden, zählt nicht mit
                SPF_auflösung_eintrag_t* argumente = bed_import_suchen(b, k);
                if (k->art == AST_KNOTEN_ANWEISUNG_IMPORT && argumente != NULL
                    && argumente->zustand == SPF_AUFLÖSUNG_LÄUFT)
                {
                    continue;
                }
                // Ebenso ein Feld der `umgebung` mit einem Typ aus diesem Modul
                w32 gehört_dazu = mit_importen
                    ? k->art == AST_KNOTEN_ANWEISUNG_IMPORT || (knoten && bed_importiert_ersteller(dekl))
                    : k->art == AST_KNOTEN_ANWEISUNG_MIT
                        || (dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_UMGEBUNG_FELD
                            && !bed_nennt_laufenden_import(b, k));
                if (gehört_dazu && !bed_wartet_auf_import(b, k))
                {
                    BED_ergebnis_e erg = bed_element_aufnehmen(b, a, k);
                    if (erg != BED_OK)
                    {
                        return erg;
                    }
                }
            }
            if (n >= bis_sf_anzahl(&a->namen))
            {
                --n; // nichts Neues: gleich zur nächsten Stufe
                continue;
            }
        }

        BED_name_t name = bis_sf_wert(&a->namen, n);
        w32 gefunden = false;

        for (n64 i = 0; eigentümer != NULL && !name.nur_impl && i < bis_sf_anzahl(&b->auflösung->konstanten); ++i)
        {
            SPF_auflösung_eintrag_t* e = bis_sf_element(&b->auflösung->konstanten, i);
            SYN_knoten_t* dekl = e->knoten;
            SYN_knoten_t* n0 = bis_feld_zgr_element(dekl->deklaration->namen, 0);
            if (e == selbst
                || !bed_im_bereich(eigentümer->herkunft, eigentümer->glied_anfang, eigentümer->glied_ende, dekl)
                || !bis_text_ist_gleich(n0->ausdruck->bezeichner.wert, name.name)
                || !bed_lebt(b, dekl) || bed_ist_auf_dateiebene(b, dekl)
                || bed_in_fremdem_zweig(b, dekl, selbst->knoten))
            {
                continue;
            }
            gefunden = true;
            if (!bed_enthält(&a->lokale, dekl))
            {
                BED_ergebnis_e erg = bed_konstante_auswerten(b, e);
                if (erg != BED_OK)
                {
                    return erg;
                }
                bis_sf_hinzufügen(b->speicher, &a->lokale, dekl);
                bed_namen_sammeln(b, &a->namen, dekl->herkunft, dekl->glied_anfang, dekl->glied_ende, false);
                bed_eingefügte_namen_sammeln(
                    b, &a->namen, dekl->herkunft, dekl->glied_anfang, dekl->glied_ende, false);
            }
            break;
        }
        if (gefunden)
        {
            continue;
        }

        for (g32 i = 0; i < anzahl; ++i)
        {
            SYN_knoten_t* k = bis_feld_zgr_element(anweisungen, i);
            if (!bed_deklariert(k, name.name)
                || (bed_deklaration(k)->art == AST_KNOTEN_DEKLARATION_IMPL ? name.ohne_impl : name.nur_impl))
            {
                continue;
            }
            gefunden = true;
            BED_ergebnis_e erg = bed_element_aufnehmen(b, a, k);
            if (erg != BED_OK)
            {
                return erg;
            }
        }

        if (name.nur_impl)
        {
            continue;
        }

        // Deklariert erst der eigene Zweig den Namen, den die Bedingung braucht?
        if (!gefunden && name.direkt && selbst->knoten->art == AST_KNOTEN_ANWEISUNG_BEDINGT
            && spf_sem_zone_symbol_suchen(b->semantik->system, name.name, false) == NULL)
        {
            w32 lädt = false;
            SYN_anweisung_t* eigene = selbst->knoten->anweisung;
            w32 dann = bed_zweig_deklariert(eigene->bedingt.dann, name.name, &lädt);
            w32 sonst = bed_zweig_deklariert(eigene->bedingt.sonst, name.name, &lädt);
            if (dann || sonst)
            {
                bed_melden(b, selbst->knoten->spanne,
                    "Zyklus in #wenn: die Bedingung verwendet »%.*s«, das erst ihr eigener Zweig deklariert.",
                    name.name);
                return BED_FEHLER;
            }
        }

        // Kann ein anderes offenes `#wenn` den Namen noch deklarieren?
        for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
        {
            SPF_auflösung_eintrag_t* w = bis_sf_element(&b->auflösung->bedingte, i);
            if (w == selbst || !bed_offen(b, w))
            {
                continue;
            }
            // Ein Zweig in einer Routine oder einem Typ deklariert nur dort etwas
            const SYN_knoten_t* umgebend = bed_eigentümer(b, w->knoten);
            if (umgebend != NULL && umgebend != eigentümer)
            {
                continue;
            }
            w32 lädt = false;
            w32 dann = bed_zweig_deklariert(w->knoten->anweisung->bedingt.dann, name.name, &lädt);
            w32 sonst = bed_zweig_deklariert(w->knoten->anweisung->bedingt.sonst, name.name, &lädt);
            if (dann || sonst
                || (lädt && !gefunden && name.direkt
                    && spf_sem_zone_symbol_suchen(b->semantik->system, name.name, false) == NULL))
            {
                return BED_BLOCKIERT;
            }
        }
    }
    return BED_OK;
}

// --- Auswerten ----------------------------------------------------------------------------------

static w32
bed_einfacher_typ(const SEM_datentyp_t* dt)
{
    return dt != NULL
        && (dt->art == SPF_DATENTYP_ART_BOOL || dt->art == SPF_DATENTYP_ART_GANZE_ZAHL
            || dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL || dt->art == SPF_DATENTYP_ART_TEXT
            || dt->art == SPF_DATENTYP_ART_CODE
            || (dt->art == SPF_DATENTYP_ART_VARIANTE && !dt->variante.hat_payload));
}

// Überträgt die Fehler im Ausdruck; liefert, ob das Teilprogramm überhaupt Fehler hatte
static w32
bed_fehler_übertragen(BED_t* b, SPF_diagnostik_t* quelle, SPF_spanne_t ziel, w32* im_ausdruck)
{
    w32 fehler = false;
    for (g32 i = 0; i < bis_feld_anzahl(quelle->meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(quelle->meldungen, i);
        if (m->fehler == NULL || m->fehler->schwere != SPF_DIAGNOSTIK_SCHWERE_FEHLER)
        {
            continue;
        }
        fehler = true;
        // Ein Fehler in eingefügtem Code liegt im Ausdruck, wenn dessen `#einfügen` darin steht
        for (const SPF_spanne_t* s = &m->spanne; s != NULL; s = spf_stelle_eingefügt(&s->von))
        {
            if (bis_text_ist_gleich(spf_stelle_datei(&s->von), spf_stelle_datei(&ziel.von))
                && s->von.versatz >= ziel.von.versatz && s->von.versatz <= ziel.bis.versatz)
            {
                bis_feld_zgr_hinzufügen(b->speicher, &b->semantik->diagnostik->meldungen, m);
                *im_ausdruck = true;
                break;
            }
        }
    }
    return fehler;
}

// Hielt der Lauf an einer Methode an, deren Rumpf im Teilprogramm fehlt?
static w32
bed_ist_ohne_rumpf_meldung(BIS_text_t text)
{
    static const char meldung[] = SENKER_MELDUNG_OHNE_RUMPF;
    g64 länge = (g64)sizeof(meldung) - 1;
    for (g64 i = 0; i + länge <= (g64)text.größe; ++i)
    {
        if (memcmp(text.daten + i, meldung, (size_t)länge) == 0)
        {
            return true;
        }
    }
    return false;
}

// Bringt den Wert eines Modulparameters in dessen Typ: eine Ganzzahl kann für eine Dezimalzahl stehen,
// und ein Bitmuster (`-1` an N32) soll mit derselben Zahl ohne Vorzeichen übereinstimmen
static void
bed_wert_anpassen(BIS_speicher_t* speicher, SYN_knoten_t* ziel, SEM_datentyp_t* typ)
{
    if (typ->art == SPF_DATENTYP_ART_GANZE_ZAHL && typ->größe == 16 && ziel->datentyp->größe <= 8)
    {
        w32 negativ = !sem_datentyp_ist_vorzeichenlos(ziel->datentyp) && ziel->wert->wert_g64 < 0;
        ziel->wert->wert_128.oben = negativ ? -1 : 0;
    }
    ziel->datentyp = typ;
    if (typ->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL && ziel->wert->art == BIS_WERT_ART_GANZZAHL)
    {
        ziel->wert = bis_wert_d64(speicher, (d64)ziel->wert->wert_g64);
    }
    if (typ->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL && typ->größe == 4)
    {
        ziel->wert = bis_wert_d64(speicher, (d64)(d32)ziel->wert->wert_d64);
    }
    if (typ->art == SPF_DATENTYP_ART_GANZE_ZAHL && typ->größe < 8 && sem_datentyp_ist_vorzeichenlos(typ))
    {
        n64 maske = ((n64)1 << (typ->größe * 8)) - 1;
        ziel->wert = bis_wert_g64(speicher, (g64)((n64)ziel->wert->wert_g64 & maske));
    }
}

static w32
bed_ist_typ(BED_t* b, SEM_t* sem, SYN_knoten_t* ausdruck)
{
    if (ausdruck->art == AST_KNOTEN_AUSDRUCK_TYP)
    {
        return true;
    }
    if (ausdruck->art == AST_KNOTEN_AUSDRUCK_UNÄR)
    {
        return ausdruck->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_DEREF
            && bed_ist_typ(b, sem, ausdruck->ausdruck->unär.ausdruck);
    }
    SYN_knoten_t* spez = sem_ausdruck_als_typ(b->speicher, ausdruck);
    SEM_symbol_t* symbol = spez != NULL ? sem_spezifizierung_symbol_suchen(sem, sem->zone, spez) : NULL;
    return symbol != NULL && symbol->art == SYM_DATENTYP;
}

static SYN_knoten_t*
bed_wahrheitswert(BED_t* b, SPF_spanne_t spanne, w32 wahr)
{
    return syn_ausdruck_bezeichner(b->speicher, spanne, bis_text(wahr ? SCHLÜSSELWORT_WAHR : SCHLÜSSELWORT_UNWAHR));
}

// Die VM kennt keine Typen: `T == G32` und `T | Vertrag ∧ Vertrag` mit einem Typparameter des Moduls (oder
// einem anderen festen Typ) werden vorher zu `wahr` oder `unwahr`. `subjekt`: der Typ, für den `∧ Vertrag`
// weiterfragt
static SYN_knoten_t*
bed_typfragen_beantworten(BED_t* b, SEM_t* sem, SYN_knoten_t* k, SEM_datentyp_t** subjekt)
{
    SYN_ausdruck_t* a = k->ausdruck;
    SEM_datentyp_t* innen = NULL;
    switch (k->art)
    {
        case AST_KNOTEN_AUSDRUCK_KLAMMER:
            a->klammer.ausdruck = bed_typfragen_beantworten(b, sem, a->klammer.ausdruck, &innen);
            return k;
        case AST_KNOTEN_AUSDRUCK_UNÄR:
            if (a->unär.op == AST_AUSDRUCK_UNÄR_NEGIERUNG)
            {
                a->unär.ausdruck = bed_typfragen_beantworten(b, sem, a->unär.ausdruck, &innen);
            }
            return k;
        case AST_KNOTEN_AUSDRUCK_BINÄR: break;
        default: return k;
    }

    g32 op = a->binär.op;
    SEM_bedingt_wert_t wert = {0};
    if (op == AST_AUSDRUCK_BINÄR_LUND || op == AST_AUSDRUCK_BINÄR_LODER)
    {
        a->binär.links = bed_typfragen_beantworten(b, sem, a->binär.links, subjekt);
        if (op == AST_AUSDRUCK_BINÄR_LUND && *subjekt != NULL && bed_ist_typ(b, sem, a->binär.rechts))
        {
            SEM_bedingt_wert_t vertrag = {
                .art = SEM_BEDINGT_TYP, .typ = sem_generik_typ_argument(b->speicher, sem, a->binär.rechts) };
            if (Datentyp_Gültig(vertrag.typ))
            {
                sem_bedingt_vertrag(b->speicher, sem, k, *subjekt, vertrag, &wert);
            }
            a->binär.rechts = bed_wahrheitswert(b, a->binär.rechts->spanne, wert.zahl != 0);
            return k;
        }
        a->binär.rechts = bed_typfragen_beantworten(b, sem, a->binär.rechts, &innen);
        return k;
    }
    w32 vergleich = op == AST_AUSDRUCK_BINÄR_GLEICH || op == AST_AUSDRUCK_BINÄR_UNGLEICH;
    if (op != AST_AUSDRUCK_BINÄR_ERFÜLLT
        && (!vergleich || !bed_ist_typ(b, sem, a->binär.links) || !bed_ist_typ(b, sem, a->binär.rechts)))
    {
        return k;
    }
    SEM_datentyp_t* links = sem_generik_typ_argument(b->speicher, sem, a->binär.links);
    SEM_datentyp_t* rechts = sem_generik_typ_argument(b->speicher, sem, a->binär.rechts);
    if (!Datentyp_Gültig(links) || !Datentyp_Gültig(rechts))
    {
        return bed_wahrheitswert(b, k->spanne, false); // gemeldet
    }
    if (vergleich)
    {
        w32 gleich = sem_bedingt_typ_gleich(sem, links, rechts);
        return bed_wahrheitswert(b, k->spanne, op == AST_AUSDRUCK_BINÄR_GLEICH ? gleich : !gleich);
    }
    SEM_bedingt_wert_t vertrag = { .art = SEM_BEDINGT_TYP, .typ = rechts };
    sem_bedingt_vertrag(b->speicher, sem, k, links, vertrag, &wert);
    *subjekt = links;
    return bed_wahrheitswert(b, k->spanne, wert.zahl != 0);
}

// Liest die aufgenommenen Anweisungen in der Reihenfolge des Programms noch einmal ein. Ein `fremd`-Block liefert mehrere
// auf einmal
static void
bed_elemente_einlesen(BED_t* b, BED_abschluss_t* a, SYN_asb_t* asb)
{
    BIS_Feld(SYN_knoten_t*) anweisungen = b->semantik->asb->anweisungen;
    const SPF_syntax_t* letzte_datei = NULL;
    g32 letzter_anfang = -1;
    for (g32 i = 0; i < bis_feld_anzahl(anweisungen); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(anweisungen, i);
        if (!bed_enthält(&a->elemente, k) || (k->herkunft == letzte_datei && k->glied_anfang == letzter_anfang))
        {
            continue;
        }
        letzte_datei = k->herkunft;
        letzter_anfang = k->glied_anfang;

        w32 überdeckt = false;
        for (n64 j = 0; j < bis_sf_anzahl(&a->lokale) && !überdeckt; ++j)
        {
            SYN_knoten_t* lokal = bis_sf_wert(&a->lokale, j);
            SYN_knoten_t* n = bis_feld_zgr_element(lokal->deklaration->namen, 0);
            überdeckt = bed_deklariert(k, n->ausdruck->bezeichner.wert);
        }
        if (überdeckt)
        {
            continue;
        }

        BED_lesestand_t stand = bed_lesen_beginnen(b, k->herkunft, k->glied_anfang);
        spf_syn_element_einlesen(b->speicher, k->herkunft, &asb->anweisungen, true);
        bed_lesen_beenden(k->herkunft, stand);
    }
}

// Die unteren `tiefe` Einträge aus `b->stapel`
static void
bed_stapel_setzen(BED_t* b, SPF_modul_speicher_t* module, n64 tiefe)
{
    bis_sf_leeren(&module->import_stapel);
    for (n64 i = 0; i < tiefe; ++i)
    {
        BIS_text_t pfad = bis_sf_wert(b->stapel, i);
        bis_sf_hinzufügen(b->speicher, &module->import_stapel, pfad);
    }
}

#include "spf/bedingt_vorrat.c"

#include "spf/bedingt_geber.c"

// Baut das Teilprogramm, prüft `ziel` und führt es aus. Bei Erfolg trägt `ziel` Wert und Typ.
// `spezifizierung` (oder NULL): Typ eines Modulparameters, in dem der Wert stehen soll.
// `bindungen` (oder NULL): Typ- und Wertparameter eines abhängigen `#wenn`, für `ziel` sichtbar
// Code zu erzeugen kostet weit mehr als eine Bedingung: über 2500 Schritte je Zeile mit zwei Lücken. Die Grenze soll nur
// Endlosschleifen fangen. Texte stehen oft erst in einer Konstanten, darum gilt sie für alles, was die Runden auswerten
static n64
bed_schrittgrenze(const BED_t* b)
{
    n64 gesetzt = b->schöpfer->max_schritte;
    if (gesetzt == 0)
    {
        return BED_MAX_SCHRITTE;
    }
    // Der Sprachserver ist sonst sparsamer; ohne den Text fehlte ihm aber jeder Name darin
    return b->einfügen && gesetzt < BED_MAX_SCHRITTE_EINFÜGEN ? BED_MAX_SCHRITTE_EINFÜGEN : gesetzt;
}

static BED_ergebnis_e
bed_teilprogramm_lauf(
    BED_t* b, BED_abschluss_t* a, SYN_knoten_t* ziel, SYN_knoten_t* spezifizierung, SEM_zone_t* bindungen)
{
    BIS_speicher_t* sp = b->speicher;
    SPF_schöpfer_t* sch = b->schöpfer;

    SYN_asb_t* asb = sp->Anfordern(sp, sizeof(SYN_asb_t));
    *asb = (SYN_asb_t){0};
    asb->dateiname = b->semantik->asb->dateiname;
    asb->geladene = b->semantik->asb->geladene;
    asb->anweisungen = bis_feld_zgr(sp, sizeof(SYN_knoten_t));

    // Lokale Konstanten zuerst: sie überdecken gleichnamige der Dateiebene
    for (n64 i = 0; i < bis_sf_anzahl(&a->lokale); ++i)
    {
        SYN_knoten_t* k = bis_sf_wert(&a->lokale, i);
        BED_lesestand_t stand = bed_lesen_beginnen(b, k->herkunft, k->glied_anfang);
        spf_syn_element_einlesen(sp, k->herkunft, &asb->anweisungen, false);
        bed_lesen_beenden(k->herkunft, stand);
    }

    bed_elemente_einlesen(b, a, asb);

    // Eigener Modul-Zwischenspeicher: Meldungen aus Modulen dürfen hier nicht verbraucht werden.
    // Der Import-Stapel bleibt, damit zirkuläre Importe erkannt werden.
    SPF_modul_speicher_t* vorher_module = sch->module;
    SPF_modul_speicher_t* module = spf_modul_speicher_erstellen(sp);
    spf_modul_speicher_init(sp, module);
    for (n64 i = 0; i < bis_sf_anzahl(&vorher_module->import_stapel); ++i)
    {
        BIS_text_t pfad = bis_sf_wert(&vorher_module->import_stapel, i);
        bis_sf_hinzufügen(sp, &module->import_stapel, pfad);
    }
    if (vorher_module->geber_werte == NULL)
    {
        vorher_module->geber_werte = bis_tabelle_erstellen(sp);
        bis_tabelle_init(sp, vorher_module->geber_werte, 32);
    }
    module->geber_werte = vorher_module->geber_werte;
    sch->module = module;
    BIS_kette_eintrag_t* vorher_empfänger = sch->empfänger.stamm;
    sch->empfänger.stamm = NULL;
    if (b->anpassung != NULL)
    {
        anpassen_deklarationen_einlesen(b, &asb->anweisungen);
    }

    SPF_modul_t* geber = NULL;
    SPF_modul_t* aufrufer = NULL;
    if (b->mit_geber)
    {
        BED_texte_t stapel = {0};
        bis_sf_init(&stapel);
        for (n64 i = 0; i < bis_sf_anzahl(&vorher_module->import_stapel); ++i)
        {
            BIS_text_t pfad = bis_sf_wert(&vorher_module->import_stapel, i);
            bis_sf_hinzufügen(sp, &stapel, pfad);
        }
        b->stapel = &stapel;
        b->ruf->werte = module->geber_werte;
        bed_gerufene_merken(b, a->datei, a->anfang, a->ende);
        for (n64 i = 0; i < bis_sf_anzahl(&a->elemente); ++i)
        {
            const SYN_knoten_t* k = bis_sf_wert(&a->elemente, i);
            bed_gerufene_merken(b, k->herkunft, k->glied_anfang, k->glied_ende);
        }
        SEM_t* importeur = b->semantik->typgeber;
        BED_auftrag_t auftrag = { .geber = importeur, .argumente = b->semantik->typgeber_argumente,
            .anweisungen = asb->anweisungen, .seine_module = vorher_module, .tiefe = b->semantik->geber_tiefe };
        w32 gelungen = true;
        w32 mit_importeur = importeur != NULL && (bindungen == NULL || bed_hat_übergebene_typen(asb->anweisungen));
        const SEM_zone_t* gebunden = bindungen;
        bindungen = gebunden != NULL ? bed_bindungen_kopieren(b, gebunden) : NULL;
        if (mit_importeur)
        {
            auftrag.bindungen = importeur == b->aufrufer ? gebunden : NULL;
            auftrag.ersetzt = bindungen;
            geber = bed_geber_bauen(b, &auftrag, module);
            gelungen = geber != NULL;
        }
        if (gelungen && gebunden != NULL && auftrag.bindungen == NULL)
        {
            BED_auftrag_t zweiter = { .geber = b->aufrufer, .bindungen = gebunden, .ersetzt = bindungen,
                .seine_module = vorher_module, .tiefe = b->semantik->geber_tiefe, .behalten = bis_sf_anzahl(&module->module) };
            aufrufer = bed_geber_bauen(b, &zweiter, module);
            gelungen = aufrufer != NULL || (zweiter.leer && geber != NULL);
        }
        geber = geber != NULL ? geber : aufrufer;
        bed_stapel_setzen(b, module, bis_sf_anzahl(&stapel));
        b->stapel = NULL;
        if (!gelungen)
        {
            bed_vorratsstand_zurückgeben(module);
            sch->empfänger.stamm = vorher_empfänger;
            sch->module = vorher_module;
            return BED_BLOCKIERT;
        }
    }

    SEM_zone_t* global = spf_sem_zone(sp, bis_text("global"), b->semantik->system);
    global->modulkennung = spf_sem_zone_modulkennung(b->semantik->global); // dieselben Typen wie im Programm darum herum
    SEM_t* sem = sem_neu(sp, asb, b->semantik->system, global);
    sem->verzeichnis = b->semantik->verzeichnis; // Konstanten und Bedingungen liest nur dieser Lauf
    sem->ist_teilprogramm = true;
    sem->typgeber = b->semantik->typgeber;
    sem->typgeber_argumente = b->semantik->typgeber_argumente;
    sem->urbild = b->semantik->urbild != NULL ? b->semantik->urbild : b->semantik;
    w32 ist_importeur = geber != NULL && geber != aufrufer;
    sem->geber_tiefe = b->semantik->geber_tiefe + (geber != NULL ? 1 : 0);
    if (geber != NULL)
    {
        sem->typgeber = ist_importeur ? geber->semantik : sem->typgeber;
        sem->monomorph_typen_cache = geber->semantik->monomorph_typen_cache;
        sem->umgebung_plan = geber->semantik->umgebung_plan;
    }
    sem->haupt = bindungen != NULL ? b->semantik : NULL;
    sem->aufrufer = b->aufrufer;
    sem->bedingt_tiefe = b->semantik->bedingt_tiefe + 1;
    SPF_teilprogramm_t* teil = sp->Anfordern(sp, sizeof(SPF_teilprogramm_t));
    *teil = (SPF_teilprogramm_t){ .semantik = sem, .module = module, .haupt = b->semantik,
        .haupt_module = vorher_module, .aufrufer = b->aufrufer, .spanne = ziel->spanne };
    module->teilprogramm = teil;
    if (b->anpassung != NULL)
    {
        b->anpassung->teil = teil;
        sem->ergebnis_mit_typen = true;
    }
    bed_vorrat_einsetzen(b, module, sem);
    sem_starten(sch, sem, false);
    sem->zone = sem->global;
    if (bindungen != NULL)
    {
        bindungen->über = sem->global;
        sem->zone = bindungen;
        // Die Bedingung ruft Methoden der gebundenen Typen, die nichts sonst im Teilprogramm nennt
        sem_import_impls_übernehmen(sp, sem, geber);
        sem_import_impls_übernehmen(sp, sem, aufrufer);
    }
    SEM_datentyp_t* typ = NULL;
    if (spezifizierung != NULL)
    {
        typ = sem_spezifizierung_analysieren(sp, sem, spezifizierung);
        if (Datentyp_Gültig(typ) && typ->symbol != NULL)
        {
            sem_datentyp_abschließen(sp, sem, typ->symbol, typ, false);
        }
    }
    // Den Wert des Importeurs stellt ein Literal dar; dessen Typ, falls er feststand, muss trotzdem passen
    SEM_datentyp_t* übergeben = ziel->ausdruck->ausführen.ausdruck->datentyp;
    if (typ == NULL || Datentyp_Gültig(typ))
    {
        SEM_datentyp_t* subjekt = NULL;
        ziel->ausdruck->ausführen.ausdruck =
            bed_typfragen_beantworten(b, sem, ziel->ausdruck->ausführen.ausdruck, &subjekt);
        sem_ausdruck_analysieren(sp, sem, ziel, typ);
    }
    if (typ != NULL && Datentyp_Gültig(typ) && Datentyp_Gültig(ziel->datentyp)
        && (!sem_typ_kompatibel_mit_dyn(sem, typ, ziel->datentyp, false)
            || (übergeben != NULL && (übergeben->art == SPF_DATENTYP_ART_VARIANTE
                ? !sem_gleiche_deklaration(typ, übergeben)
                : !sem_typ_kompatibel_mit_dyn(sem, typ, übergeben, false)))))
    {
        spf_diagnostik_melden_fehler_datentypen_inkompatibel(
            sp, sem->diagnostik, ziel->spanne, typ, übergeben != NULL ? übergeben : ziel->datentyp);
    }

    BED_ergebnis_e erg = BED_OK;
    w32 im_ausdruck = false;
    w32 fehler = bed_fehler_übertragen(b, sem->diagnostik, ziel->spanne, &im_ausdruck);
    if (spezifizierung != NULL)
    {
        bed_fehler_übertragen(b, sem->diagnostik, spezifizierung->spanne, &im_ausdruck);
    }

    if (!fehler && typ != NULL && !bed_einfacher_typ(typ))
    {
        bed_melden(b, spezifizierung->spanne,
            "Ein Modulparameter hat einen einfachen Typ (Bool, Zahl, Text, Variante ohne Nutzdaten).%.*s",
            bis_text(""));
        erg = BED_FEHLER;
    }
    else if (!fehler && b->anpassung == NULL && !bed_einfacher_typ(ziel->datentyp))
    {
        bed_melden(b, ziel->spanne,
            "Zur Übersetzungszeit sind nur einfache Werte möglich (Bool, Zahl, Text, Variante ohne Nutzdaten).%.*s",
            bis_text(""));
        erg = BED_FEHLER;
    }
    else if (!fehler)
    {
        n64 übersprungen = 0;
        SPF_ausgabe_puffer_t ausgabe = {0};
        bis_sf_init(&ausgabe);
        SPF_comptime_optionen_t optionen = {
            .max_schritte = bed_schrittgrenze(b),
            .ausgabe_puffer = &ausgabe,
            .nur = ziel,
            .übersprungen = &übersprungen,
        };
        if (geber != NULL)
        {
            // Erst jetzt: übersetzen muss das Teilprogramm alles vom Importeur, sehen darf es davon weniger
            sem_import_impls_übernehmen(sp, sem, geber);
        }
        g32 vorher = bis_feld_anzahl(sem->diagnostik->meldungen);
        w32 gelaufen = spf_comptime_ausführen(sp, sch, asb, sem, optionen);

        SPF_diagnostik_t neue = { .meldungen = bis_feld_zgr(sp, sizeof(SPF_meldung_t)) };
        for (g32 i = vorher; i < bis_feld_anzahl(sem->diagnostik->meldungen); ++i)
        {
            bis_feld_zgr_hinzufügen(sp, &neue.meldungen, bis_feld_zgr_element(sem->diagnostik->meldungen, i));
        }
        bed_fehler_übertragen(b, &neue, ziel->spanne, &im_ausdruck);

        if (übersprungen > 0)
        {
            bed_melden(b, ziel->spanne, b->anpassung != NULL
                ? "'#anpassen' darf keinen fremden Code erreichen.%.*s"
                : "Bedingungen von #wenn, Konstanten und #einfügen dürfen keinen fremden Code erreichen.%.*s", bis_text(""));
            erg = BED_FEHLER;
        }
        else if (!gelaufen || (b->anpassung != NULL ? !ziel->ist_konstante_bekannt : ziel->wert == NULL))
        {
            fehler = true;
        }
        else if (typ != NULL)
        {
            bed_wert_anpassen(sp, ziel, typ);
        }
    }

    b->fehlender_name = bis_text("");
    b->fehlt_eigenschaft = false;
    b->fehlt_rumpf = false;
    b->passt_nicht = false;
    for (g32 i = 0; fehler && i < bis_feld_anzahl(sem->diagnostik->meldungen); ++i)
    {
        const SPF_meldung_t* m = bis_feld_zgr_element(sem->diagnostik->meldungen, i);
        b->fehlt_eigenschaft = b->fehlt_eigenschaft
            || (m->fehler != NULL && m->fehler->kennung == SPF_FEHLER_KENNUNG_EIGENSCHAFT_NICHT_GEFUNDEN);
        b->passt_nicht = b->passt_nicht
            || (m->fehler != NULL && (m->fehler->kennung == SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL
                || m->fehler->kennung == SPF_FEHLER_KENNUNG_GENERIK_FEHLER));
        b->fehlt_rumpf = b->fehlt_rumpf || (m->fehler != NULL && bed_ist_ohne_rumpf_meldung(m->fehler->text));
        if (b->fehlender_name.größe == 0 && m->korrektur != NULL && m->korrektur->art == SPF_KORREKTUR_NAME)
        {
            b->fehlender_name = m->korrektur->name;
        }
    }
    if (fehler)
    {
        if (!im_ausdruck)
        {
            bed_melden(b, ziel->spanne,
                "Nicht auswertbar, weil eine dafür benötigte Deklaration fehlerhaft ist.%.*s", bis_text(""));
        }
        erg = BED_FEHLER;
    }

    if (b->anpassung == NULL || erg != BED_OK)
    {
        bed_vorratsstand_zurückgeben(module); // sonst braucht anpassen.c die Typen darin noch
    }
    sch->empfänger.stamm = vorher_empfänger;
    sch->module = vorher_module;
    return erg;
}

// --- `impl` aus Modulen mit Namen ---------------------------------------------------------------

// Braucht die Anweisung (oder Bedingung) `knoten` etwas, das gerade erst entsteht: eine laufende Konstante, einen
// laufenden `#import` oder einen Namen aus den Zweigen von `selbst`? Über Namen, also eher zu oft
static w32
bed_wartet_auf_laufendes(BED_t* b, const SPF_auflösung_eintrag_t* selbst, const SYN_knoten_t* knoten)
{
    if (knoten->herkunft == NULL)
    {
        return false;
    }
    BIS_Feld(SYN_knoten_t*) anweisungen = b->semantik->asb->anweisungen;
    BED_namen_t namen = {0};
    bis_sf_init(&namen);
    bed_namen_sammeln(b, &namen, knoten->herkunft, knoten->glied_anfang, knoten->glied_ende, true);
    BED_knoten_t gelesen = {0};
    bis_sf_init(&gelesen);
    for (n64 n = 0; n < bis_sf_anzahl(&namen); ++n)
    {
        BIS_text_t name = bis_sf_wert(&namen, n).name;
        w32 lädt = false;
        if (selbst->knoten->art == AST_KNOTEN_ANWEISUNG_BEDINGT
            && (bed_zweig_deklariert(selbst->knoten->anweisung->bedingt.dann, name, &lädt)
                || bed_zweig_deklariert(selbst->knoten->anweisung->bedingt.sonst, name, &lädt)))
        {
            return true;
        }
        for (g32 i = 0; i < bis_feld_anzahl(anweisungen); ++i)
        {
            SYN_knoten_t* k = bis_feld_zgr_element(anweisungen, i);
            SYN_knoten_t* dekl = bed_deklaration(k);
            if (k->herkunft == NULL || dekl == NULL || dekl->art == AST_KNOTEN_DEKLARATION_IMPL
                || !bed_deklariert(k, name) || bed_enthält(&gelesen, k))
            {
                continue;
            }
            const SPF_auflösung_eintrag_t* e = dekl->art == AST_KNOTEN_DEKLARATION_KONSTANTE
                ? bed_konstante_suchen(b, dekl) : bed_import_suchen(b, k);
            if (e != NULL && e->zustand == SPF_AUFLÖSUNG_LÄUFT)
            {
                return true;
            }
            bis_sf_hinzufügen(b->speicher, &gelesen, k);
            bed_namen_sammeln(b, &namen, k->herkunft, k->glied_anfang, k->glied_ende, true);
        }
    }
    return false;
}

static w32
bed_zweig_lädt(BIS_Feld(SYN_knoten_t*) zweig)
{
    for (g32 i = 0; i < bis_feld_anzahl(zweig); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(zweig, i);
        const SYN_knoten_t* dekl = bed_deklaration(k);
        if (k->art == AST_KNOTEN_ANWEISUNG_LADE || k->art == AST_KNOTEN_ANWEISUNG_IMPORT
            || (dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_IMPORT)
            || (k->art == AST_KNOTEN_ANWEISUNG_BEDINGT && !k->anweisung->bedingt.varianten
                && (bed_zweig_lädt(k->anweisung->bedingt.dann) || bed_zweig_lädt(k->anweisung->bedingt.sonst))))
        {
            return true;
        }
    }
    return false;
}

// Nimmt die Module mit Namen auf, die noch fehlen. BED_BLOCKIERT: ein offenes `#wenn` kann noch eines bringen
static BED_ergebnis_e
bed_module_aufnehmen(BED_t* b, BED_abschluss_t* a, const SPF_auflösung_eintrag_t* selbst)
{
    BIS_Feld(SYN_knoten_t*) anweisungen = b->semantik->asb->anweisungen;
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
    {
        SPF_auflösung_eintrag_t* w = bis_sf_element(&b->auflösung->bedingte, i);
        if (w != selbst && bed_offen(b, w) && bed_eigentümer(b, w->knoten) == NULL
            && (bed_zweig_lädt(w->knoten->anweisung->bedingt.dann)
                || bed_zweig_lädt(w->knoten->anweisung->bedingt.sonst))
            && !bed_wartet_auf_laufendes(b, selbst, w->knoten))
        {
            return BED_BLOCKIERT;
        }
    }
    for (g32 i = 0; i < bis_feld_anzahl(anweisungen); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(anweisungen, i);
        const SYN_knoten_t* dekl = bed_deklaration(k);
        if (dekl == NULL || dekl->art != AST_KNOTEN_DEKLARATION_IMPORT || bed_enthält(&a->elemente, k))
        {
            continue;
        }
        // Seine Argumente dürfen von dem abhängen, was hier entsteht; dann kommt das `impl` nicht von dort
        const SPF_auflösung_eintrag_t* argumente = bed_import_suchen(b, k);
        if (argumente != NULL && argumente->zustand != SPF_AUFLÖSUNG_FERTIG
            && (argumente->zustand == SPF_AUFLÖSUNG_LÄUFT || bed_wartet_auf_laufendes(b, selbst, k)))
        {
            continue;
        }
        BED_ergebnis_e erg = bed_element_aufnehmen(b, a, k);
        if (erg != BED_OK)
        {
            return erg;
        }
    }
    return BED_OK;
}

// Ein `impl` aus `M || #import …` gilt auch ohne »M/«, nur nennt dann nichts das Modul. Alle Module mit Namen zu laden,
// sobald eine Methode gerufen wird, wäre teuer. Darum kommen sie erst dazu, wenn eine fehlt, in einem zweiten Versuch
static BED_ergebnis_e
bed_teilprogramm_mit_modulen(
    BED_t* b,
    BED_abschluss_t* a,
    const SPF_auflösung_eintrag_t* selbst,
    SYN_knoten_t* eigentümer,
    SYN_knoten_t* ziel,
    SYN_knoten_t* spezifizierung,
    SEM_zone_t* bindungen)
{
    bed_rufe_nachtragen(b, a);
    if (bis_sf_anzahl(&a->rufe) == 0)
    {
        return bed_teilprogramm_lauf(b, a, ziel, spezifizierung, bindungen);
    }
    // Die Semantik schreibt in die Knoten: der zweite Versuch braucht unberührte
    BIS_feld_t* meldungen = &b->semantik->diagnostik->meldungen;
    g32 gemeldet = bis_feld_anzahl(*meldungen);
    SYN_knoten_t knoten = *ziel;
    SYN_knoten_t* ausdruck = syn_knoten_klonen(b->speicher, ziel->ausdruck->ausführen.ausdruck);
    ausdruck->datentyp = ziel->ausdruck->ausführen.ausdruck->datentyp; // der Typ, den ein Importeur übergibt
    SYN_knoten_t* spez = spezifizierung != NULL ? syn_knoten_klonen(b->speicher, spezifizierung) : NULL;

    BED_ergebnis_e erg = bed_teilprogramm_lauf(b, a, ziel, spezifizierung, bindungen);
    if (erg != BED_FEHLER || !b->fehlt_eigenschaft)
    {
        return erg;
    }
    n64 elemente = bis_sf_anzahl(&a->elemente);
    BIS_Feld(SPF_meldung_t*) erste = bis_feld_zgr(b->speicher, sizeof(SPF_meldung_t));
    for (g32 i = gemeldet; i < bis_feld_anzahl(*meldungen); ++i)
    {
        bis_feld_zgr_hinzufügen(b->speicher, &erste, bis_feld_zgr_element(*meldungen, i));
    }
    bis_feld_kürzen(meldungen, gemeldet);
    erg = bed_module_aufnehmen(b, a, selbst);
    if (erg == BED_OK && bis_sf_anzahl(&a->elemente) == elemente)
    {
        for (g32 i = 0; i < bis_feld_anzahl(erste); ++i)
        {
            bis_feld_zgr_hinzufügen(b->speicher, meldungen, bis_feld_zgr_element(erste, i));
        }
        return BED_FEHLER;
    }
    if (erg == BED_OK)
    {
        erg = b->nur_eigenständige ? BED_BLOCKIERT : bed_abschluss_bilden(b, a, selbst, eigentümer);
    }
    if (erg != BED_OK)
    {
        return erg;
    }
    SYN_ausdruck_t* inhalt = ziel->ausdruck;
    *ziel = knoten;
    ziel->ausdruck = inhalt;
    inhalt->ausführen.ausdruck = ausdruck;
    return bed_teilprogramm_lauf(b, a, ziel, spez, bindungen);
}

// Ruft der Ausdruck eine Methode eines übergebenen Typs, läuft er ein zweites Mal, mit dem Importeur samt Rümpfen. Ebenso,
// wenn zwei Typen oder Typ und Schranke nicht zusammenpassen: was der Typ aus einem gemeinsamen Modul mitbringt, etwa
// seinen Vertrag, ist erst dann dasselbe wie das, was das Teilprogramm von dort lädt
static BED_ergebnis_e
bed_teilprogramm_ausführen(
    BED_t* b,
    BED_abschluss_t* a,
    const SPF_auflösung_eintrag_t* selbst,
    SYN_knoten_t* eigentümer,
    SYN_knoten_t* ziel,
    SYN_knoten_t* spezifizierung,
    SEM_zone_t* bindungen)
{
    w32 mit_bindungen = bindungen != NULL && b->aufrufer != NULL && bis_feld_anzahl(bindungen->symbole) > 0;
    if (b->semantik->typgeber == NULL && !mit_bindungen)
    {
        return bed_teilprogramm_mit_modulen(b, a, selbst, eigentümer, ziel, spezifizierung, bindungen);
    }
    BIS_text_t schlüssel = bed_geber_schlüssel(b, ziel, bindungen);
    BIS_text_t fehlschlüssel = bed_geber_fehlschlüssel(b, schlüssel);
    BIS_tabelle_t* werte = b->schöpfer->module->geber_werte;
    BIS_feld_t* meldungen = &b->semantik->diagnostik->meldungen;
    const BED_geber_wert_t* bekannt =
        schlüssel.größe > 0 && werte != NULL ? bis_tabelle_suchen(werte, schlüssel) : NULL;
    if (bekannt != NULL)
    {
        ziel->wert = bekannt->wert;
        ziel->datentyp = bekannt->datentyp;
        return BED_OK;
    }
    bekannt = schlüssel.größe > 0 && werte != NULL ? bis_tabelle_suchen(werte, fehlschlüssel) : NULL;
    if (bekannt != NULL)
    {
        for (g32 i = 0; i < bis_feld_anzahl(bekannt->meldungen); ++i)
        {
            bis_feld_zgr_hinzufügen(b->speicher, meldungen, bis_feld_zgr_element(bekannt->meldungen, i));
        }
        return BED_FEHLER;
    }
    if (bed_geber_läuft(b, schlüssel))
    {
        bed_melden(b, ziel->spanne, b->anpassung != NULL
            ? "Dieses '#anpassen' braucht sein eigenes Ergebnis.%.*s"
            : "Diese Bedingung braucht ihr eigenes Ergebnis.%.*s", bis_text(""));
        return BED_FEHLER;
    }
    g32 gemeldet = bis_feld_anzahl(*meldungen);
    SYN_knoten_t knoten = *ziel;
    SYN_knoten_t* ausdruck = syn_knoten_klonen(b->speicher, ziel->ausdruck->ausführen.ausdruck);
    ausdruck->datentyp = ziel->ausdruck->ausführen.ausdruck->datentyp;
    SYN_knoten_t* spez = spezifizierung != NULL ? syn_knoten_klonen(b->speicher, spezifizierung) : NULL;

    b->fehlt_rumpf = false;
    b->passt_nicht = false;
    b->fehlt_eigenschaft = false;
    BED_ergebnis_e erg = bed_teilprogramm_mit_modulen(b, a, selbst, eigentümer, ziel, spezifizierung, bindungen);
    w32 fehlt_rumpf = b->fehlt_rumpf;
    w32 fehlte_eigenschaft = mit_bindungen && b->fehlt_eigenschaft;
    w32 zweiter = fehlt_rumpf || b->passt_nicht || fehlte_eigenschaft;
    // Ohne Schlüssel fällt ein Kreis nicht auf, dann endet er an der Tiefe
    if (erg != BED_FEHLER || !zweiter || (schlüssel.größe == 0 && b->semantik->geber_tiefe >= 3))
    {
        if (erg == BED_OK && b->semantik->typgeber != NULL && b->anpassung == NULL)
        {
            bed_geber_wert_merken(b, schlüssel, ziel, bis_feld_anzahl(*meldungen));
        }
        return erg;
    }
    BIS_Feld(SPF_meldung_t*) erste = bis_feld_zgr(b->speicher, sizeof(SPF_meldung_t));
    for (g32 i = gemeldet; i < bis_feld_anzahl(*meldungen); ++i)
    {
        bis_feld_zgr_hinzufügen(b->speicher, &erste, bis_feld_zgr_element(*meldungen, i));
    }
    bis_feld_kürzen(meldungen, gemeldet);
    BED_ruf_t ruf = {0};
    bis_sf_init(&ruf.namen);
    bis_sf_init(&ruf.verlangt);
    bis_sf_init(&ruf.gründe);
    b->ruf = &ruf;
    bed_geber_lauf_merken(b, schlüssel, true);
    b->mit_geber = true;
    for (;;)
    {
        SYN_ausdruck_t* inhalt = ziel->ausdruck;
        *ziel = knoten;
        ziel->ausdruck = inhalt;
        inhalt->ausführen.ausdruck = syn_knoten_klonen(b->speicher, ausdruck);
        inhalt->ausführen.ausdruck->datentyp = ausdruck->datentyp;
        erg = bed_teilprogramm_mit_modulen(b, a, selbst, eigentümer, ziel,
            spez != NULL ? syn_knoten_klonen(b->speicher, spez) : NULL, bindungen);
        BIS_text_t verlangt = erg == BED_FEHLER ? bed_verlangter_rumpf(b, meldungen, gemeldet) : bis_text("");
        if (verlangt.größe == 0 || bed_text_enthalten(&ruf.verlangt, verlangt))
        {
            break;
        }
        bis_sf_hinzufügen(b->speicher, &ruf.verlangt, verlangt);
        bis_feld_kürzen(meldungen, gemeldet);
    }
    b->mit_geber = false;
    b->ruf = NULL;
    bed_geber_lauf_merken(b, schlüssel, false);
    // Fand er die Methode, die zuerst fehlte, liegt es an etwas anderem, etwa an fremdem Code darin
    w32 sagt_mehr = fehlt_rumpf || bed_nennt_grund(&ruf, meldungen, gemeldet)
        || (fehlte_eigenschaft && !b->fehlt_eigenschaft && !b->passt_nicht);
    if (erg == BED_OK && b->anpassung == NULL) // die Typen daraus gehören diesem Teilprogramm
    {
        bed_geber_wert_merken(b, schlüssel, ziel, bis_feld_anzahl(*meldungen));
    }
    if (erg == BED_OK || (erg == BED_FEHLER && sagt_mehr))
    {
        if (erg == BED_FEHLER)
        {
            bed_geber_wert_merken(b, fehlschlüssel, ziel, gemeldet);
        }
        return erg;
    }
    // Der Importeur ließ sich nicht aufbauen oder half nicht: es bleibt bei der ersten Meldung
    bis_feld_kürzen(meldungen, gemeldet);
    for (g32 i = 0; i < bis_feld_anzahl(erste); ++i)
    {
        bis_feld_zgr_hinzufügen(b->speicher, meldungen, bis_feld_zgr_element(erste, i));
    }
    bed_geber_wert_merken(b, fehlschlüssel, ziel, gemeldet);
    return BED_FEHLER;
}

// Sind alle `#einfügen` in diesem Ausdruck ausgewertet? Gescheiterte sind schon gemeldet; abhängige kommen erst dran,
// wenn die Semantik den Ausdruck prüft
static BED_ergebnis_e
bed_einfügungen_fertig(BED_t* b, const SPF_auflösung_eintrag_t* selbst, const SPF_syntax_t* datei, g32 anfang, g32 ende)
{
    BED_ergebnis_e erg = BED_OK;
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
    {
        SPF_auflösung_eintrag_t* w = bis_sf_element(&b->auflösung->bedingte, i);
        if (w->knoten == selbst->knoten || !bed_ist_im_ausdruck(w->knoten)
            || !bed_im_bereich(datei, anfang, ende, w->knoten) || !bed_lebt(b, w->knoten))
        {
            continue;
        }
        const SYN_anweisung_t* a = w->knoten->anweisung;
        if (w->zustand == SPF_AUFLÖSUNG_FEHLER || (a->bedingt.entschieden && bis_feld_anzahl(a->bedingt.dann) == 0))
        {
            return BED_FEHLER;
        }
        if (bed_offen(b, w))
        {
            erg = BED_BLOCKIERT;
        }
    }
    return erg;
}

// `anfang`/`ende`: Glieder, deren Namen gebraucht werden; `spezifizierung` wie beim Teilprogramm
static BED_ergebnis_e
bed_auswerten(
    BED_t* b,
    const SPF_auflösung_eintrag_t* selbst,
    SPF_syntax_t* datei,
    g32 anfang,
    g32 ende,
    SYN_knoten_t* eigentümer,
    SYN_knoten_t* ziel,
    SYN_knoten_t* spezifizierung)
{
    BED_ergebnis_e erg = bed_einfügungen_fertig(b, selbst, datei, anfang, ende);
    if (erg != BED_OK)
    {
        return erg;
    }
    BED_abschluss_t a = {0};
    bis_sf_init(&a.namen);
    bis_sf_init(&a.elemente);
    bis_sf_init(&a.lokale);
    a.datei = datei;
    a.anfang = anfang;
    a.ende = ende;
    bed_lokale_vermerken(b, selbst->knoten);
    bed_namen_sammeln(b, &a.namen, datei, anfang, ende, true);
    bed_eingefügte_namen_sammeln(b, &a.namen, datei, anfang, ende, true);
    n64 direkte = bis_sf_anzahl(&a.namen);

    erg = bed_abschluss_bilden(b, &a, selbst, eigentümer);
    if (erg != BED_OK)
    {
        return erg;
    }

    // Laufzeitwerte: lokale Variablen und Parameter der Routine sowie globale Variablen
    for (n64 i = 0; i < direkte; ++i)
    {
        BIS_text_t name = bis_sf_wert(&a.namen, i).name;
        if (bed_ist_parameter(eigentümer, selbst->knoten, name))
        {
            bed_melden(b, ziel->spanne,
                "Eine Konstante darf nicht von Typ- oder Wertparametern abhängen (»%.*s«).", name);
            return BED_FEHLER;
        }
        if (bed_fragt_überall_nur_typ(b, datei, anfang, ende, name))
        {
            continue;
        }
        // Nur Routinen haben Variablen; Felder einer `schablone` sehen gleich aus
        SYN_knoten_t* eigene = eigentümer != NULL ? bed_deklaration(eigentümer) : NULL;
        w32 laufzeit = eigene != NULL
            && (eigene->art == AST_KNOTEN_DEKLARATION_ROUTINE || eigene->art == AST_KNOTEN_DEKLARATION_IMPL)
            && bed_hat_lokale_variable(b, eigentümer, name);
        for (n64 j = 0; j < bis_sf_anzahl(&a.elemente); ++j)
        {
            SYN_knoten_t* k = bis_sf_wert(&a.elemente, j);
            SYN_knoten_t* dekl = bed_deklaration(k);
            laufzeit = laufzeit
                || (dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_VARIABLE && bed_deklariert(k, name));
        }
        for (n64 j = 0; j < bis_sf_anzahl(&a.lokale); ++j)
        {
            SYN_knoten_t* n = bis_feld_zgr_element(bis_sf_wert(&a.lokale, j)->deklaration->namen, 0);
            laufzeit = laufzeit && !bis_text_ist_gleich(n->ausdruck->bezeichner.wert, name);
        }
        if (laufzeit)
        {
            bed_melden(b, ziel->spanne,
                "Der Wert muss zur Übersetzungszeit feststehen; »%.*s« steht erst zur Laufzeit fest.", name);
            return BED_FEHLER;
        }
    }

    if (b->nur_eigenständige && bis_sf_anzahl(&a.elemente) > 0)
    {
        return BED_BLOCKIERT;
    }
    erg = bed_teilprogramm_ausführen(b, &a, selbst, eigentümer, ziel, spezifizierung, NULL);
    if (erg == BED_OK)
    {
        for (n64 i = 0; i < bis_sf_anzahl(&a.namen); ++i)
        {
            BED_name_t name = bis_sf_wert(&a.namen, i);
            w32 abhängig = name.direkt;
            for (n64 j = 0; j < bis_sf_anzahl(&a.elemente) && !abhängig; ++j)
            {
                abhängig = bed_deklariert(bis_sf_wert(&a.elemente, j), name.name);
            }
            if (abhängig)
            {
                BED_benutzt_t benutzt = { .name = name.name, .eigentümer = eigentümer };
                bis_sf_hinzufügen(b->speicher, &b->benutzt, benutzt);
            }
        }
    }
    return erg;
}

static BED_ergebnis_e
bed_konstante_auswerten(BED_t* b, SPF_auflösung_eintrag_t* e)
{
    SYN_knoten_t* dekl = e->knoten;
    SYN_knoten_t* name = bis_feld_zgr_element(dekl->deklaration->namen, 0);
    if (dekl->art == AST_KNOTEN_DEKLARATION_TYP_ALIAS)
    {
        return BED_OK; // ein Typparameter: ihn löst die Semantik auf (semantik_import.c)
    }
    switch (e->zustand)
    {
        case SPF_AUFLÖSUNG_FERTIG: return BED_OK;
        case SPF_AUFLÖSUNG_FEHLER: return BED_FEHLER;
        case SPF_AUFLÖSUNG_LÄUFT:
        {
            bed_melden(b, dekl->spanne, "Zyklus: die Konstante »%.*s« hängt von sich selbst ab.",
                name->ausdruck->bezeichner.wert);
            e->zustand = SPF_AUFLÖSUNG_FEHLER;
            return BED_FEHLER;
        }
        case SPF_AUFLÖSUNG_OFFEN: break;
    }
    e->zustand = SPF_AUFLÖSUNG_LÄUFT;
    if (dekl->deklaration->ist_programmweit)
    {
        spf_programmparameter_anwenden(b->schöpfer, dekl);
    }

    // Die Deklaration erneut einlesen: ihr Ausdruck wird im Teilprogramm geprüft
    BIS_Feld(SYN_knoten_t*) liste = bis_feld_zgr(b->speicher, sizeof(SYN_knoten_t));
    BED_lesestand_t stand = bed_lesen_beginnen(b, dekl->herkunft, dekl->glied_anfang);
    spf_syn_element_einlesen(b->speicher, dekl->herkunft, &liste, false);
    bed_lesen_beenden(dekl->herkunft, stand);
    SYN_knoten_t* neu = bis_feld_anzahl(liste) > 0 ? bed_deklaration(bis_feld_zgr_element(liste, 0)) : NULL;

    BED_ergebnis_e erg = BED_FEHLER;
    if (neu != NULL && neu->art == AST_KNOTEN_DEKLARATION_KONSTANTE)
    {
        SYN_knoten_t* ziel = neu->deklaration->initialisierung;
        w32 ist_parameter = dekl->deklaration->ist_parameter;
        if (ziel != NULL && ziel->art == AST_KNOTEN_AUSDRUCK_EINBETTEN)
        {
            // #einbetten wird erst in der Semantik aufgelöst (nachdem alle #wenn entschieden sind)
            erg = BED_OK;
        }
        else
        {
            ziel->wert = NULL;
            ziel->datentyp = NULL;
            if (dekl->deklaration->parameter_gesetzt)
            {
                ziel->ausdruck->ausführen.ausdruck->datentyp =
                    dekl->deklaration->initialisierung->ausdruck->ausführen.ausdruck->datentyp;
            }
            // Der Name selbst ist keine Abhängigkeit: `Name || …` bzw. `Name | Typ = …`. Setzt der Importeur
            // den Parameter, wird vom Modul nur noch der Typ gebraucht
            SYN_knoten_t* eigentümer = bed_ist_auf_dateiebene(b, dekl) ? NULL : bed_eigentümer(b, dekl);
            erg = bed_auswerten(b, e, dekl->herkunft,
                dekl->glied_anfang + (ist_parameter ? 2 : 3),
                dekl->deklaration->parameter_gesetzt ? dekl->deklaration->parameter_zuweisung : dekl->glied_ende,
                eigentümer, ziel, ist_parameter ? neu->deklaration->spezifizierung : NULL);
            if (erg == BED_OK)
            {
                dekl->deklaration->initialisierung->wert = ziel->wert;
                dekl->deklaration->initialisierung->datentyp = ziel->datentyp;
                if (dekl->deklaration->ist_programmweit)
                {
                    spf_programmparameter_gelesen(b->schöpfer, dekl);
                }
            }
        }
    }

    if (e->zustand == SPF_AUFLÖSUNG_LÄUFT)
    {
        e->zustand = erg == BED_OK ? SPF_AUFLÖSUNG_FERTIG
                   : erg == BED_BLOCKIERT ? SPF_AUFLÖSUNG_OFFEN
                   : SPF_AUFLÖSUNG_FEHLER;
    }
    return erg;
}

static BED_ergebnis_e
bed_argument_auswerten(BED_t* b, SPF_auflösung_eintrag_t* e, SYN_ausdruck_kompositum_eigenschaft_t* argument)
{
    SYN_knoten_t* ausdruck = argument->ausdruck;
    if (argument->ist_typ || ausdruck->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ || ausdruck->wert != NULL)
    {
        return BED_OK;
    }
    SYN_knoten_t* ziel = syn_knoten_klonen(b->speicher, ausdruck);
    if (ziel->art != AST_KNOTEN_AUSDRUCK_AUSFÜHREN)
    {
        ziel = syn_ausdruck_ausführen(b->speicher, ausdruck->spanne, ziel);
    }
    BIS_feld_t* meldungen = &b->semantik->diagnostik->meldungen;
    g32 gemeldet = bis_feld_anzahl(*meldungen);
    BED_ergebnis_e erg = bed_auswerten(
        b, e, e->knoten->herkunft, argument->glied_anfang, argument->glied_ende, NULL, ziel, NULL);
    if (erg == BED_OK)
    {
        ausdruck->wert = ziel->wert;
        ausdruck->datentyp = ziel->datentyp;
    }
    // `{ /Tippfehler = G32 }`: Vielleicht war ein Typparameter gemeint. Den falschen Namen meldet der Import
    if (argument->ist_unbekannt && bis_feld_anzahl(*meldungen) == gemeldet + 1 &&
        ((SPF_meldung_t*)bis_feld_zgr_element(*meldungen, gemeldet))->fehler->kennung == SPF_FEHLER_KENNUNG_KEIN_WERT)
    {
        bis_feld_kürzen(meldungen, gemeldet);
    }
    return erg;
}

// Wertet die Argumente eines `#import` beim Importeur aus. Wert und Typ stehen danach am Ausdruck jedes
// Arguments; `/Eintrag` bleibt offen, weil erst das Modul den Typ kennt, und Typen löst die Semantik auf
static BED_ergebnis_e
bed_import_auswerten(BED_t* b, SPF_auflösung_eintrag_t* e)
{
    SYN_knoten_t* argumente = e->knoten;
    switch (e->zustand)
    {
        case SPF_AUFLÖSUNG_FERTIG: return BED_OK;
        case SPF_AUFLÖSUNG_FEHLER: return BED_FEHLER;
        case SPF_AUFLÖSUNG_LÄUFT:
        {
            bed_melden(b, argumente->spanne,
                "Zyklus: ein Modulparameter dieses #import hängt vom importierten Modul selbst ab.%.*s", bis_text(""));
            e->zustand = SPF_AUFLÖSUNG_FEHLER;
            return BED_FEHLER;
        }
        case SPF_AUFLÖSUNG_OFFEN: break;
    }
    e->zustand = SPF_AUFLÖSUNG_LÄUFT;
    e->pfad = spf_modul_argumente_kennzeichnen(b->schöpfer, b->semantik->asb->dateiname, e->dateiname, argumente);

    BED_ergebnis_e erg = BED_OK;
    BIS_feld_t werte = argumente->ausdruck->kompositum.eigenschaften;
    for (g32 i = 0; i < bis_feld_anzahl(werte) && erg != BED_BLOCKIERT; ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* argument = bis_feld_zgr_element(werte, i);
        if (argument->ist_programmweit && b->semantik->ist_modul)
        {
            bed_parameter_melden(b, argument->spanne,
                "»%.*s« ist ein Programmparameter: ihn setzt nur das Hauptprogramm, kein importiertes Modul.",
                argument->name);
            erg = BED_FEHLER;
            continue;
        }
        BED_ergebnis_e teil = bed_argument_auswerten(b, e, argument);
        if (teil != BED_OK)
        {
            erg = teil;
        }
        else if (argument->ist_programmweit
            && !spf_programmparameter_setzen(b->schöpfer, b->semantik->diagnostik, e->pfad, argument, b->vorlauf))
        {
            erg = BED_FEHLER;
        }
    }

    if (e->zustand == SPF_AUFLÖSUNG_LÄUFT)
    {
        e->zustand = erg == BED_OK ? SPF_AUFLÖSUNG_FERTIG
                   : erg == BED_BLOCKIERT ? SPF_AUFLÖSUNG_OFFEN
                   : SPF_AUFLÖSUNG_FEHLER;
    }
    return e->zustand == SPF_AUFLÖSUNG_FEHLER ? BED_FEHLER : erg;
}

// `text` erhält das Ergebnis eines `#einfügen`, `wahr` das jeder anderen Bedingung
static BED_ergebnis_e
bed_bedingung_auswerten(BED_t* b, SPF_auflösung_eintrag_t* e, w32* wahr, BIS_text_t* text)
{
    SYN_knoten_t* knoten = e->knoten;
    SPF_syntax_t* datei = knoten->herkunft;
    w32 einfügen = knoten->anweisung->bedingt.einfügung != NULL;

    BED_lesestand_t stand = bed_lesen_beginnen(b, datei, knoten->glied_anfang);
    datei->in_bedingung += einfügen ? 0 : 1;
    b->einfügen = einfügen;
    SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(b->speicher, datei);
    datei->in_bedingung -= einfügen ? 0 : 1;
    bed_lesen_beenden(datei, stand);
    SYN_knoten_t* ziel = ausdruck->art == AST_KNOTEN_AUSDRUCK_AUSFÜHREN
        ? ausdruck
        : syn_ausdruck_ausführen(b->speicher, ausdruck->spanne, ausdruck);

    BED_ergebnis_e erg = bed_auswerten(
        b, e, datei, knoten->glied_anfang, knoten->glied_ende, bed_eigentümer(b, knoten), ziel, NULL);
    if (erg != BED_OK)
    {
        return erg;
    }
    if (einfügen)
    {
        if ((ziel->datentyp->art != SPF_DATENTYP_ART_TEXT && ziel->datentyp->art != SPF_DATENTYP_ART_CODE)
            || ziel->wert->art != BIS_WERT_ART_TEXT)
        {
            bed_melden(b, ziel->spanne, "#einfügen erwartet einen Text oder Code.%.*s", bis_text(""));
            return BED_FEHLER;
        }
        *text = ziel->wert->wert_txt;
        *wahr = true;
        return BED_OK;
    }
    if (ziel->datentyp->art != SPF_DATENTYP_ART_BOOL)
    {
        bed_melden(b, ziel->spanne, knoten->anweisung->bedingt.ist_annahme
            ? "Die Bedingung von #annahme muss Bool sein.%.*s" : "Die Bedingung von #wenn muss Bool sein.%.*s", bis_text(""));
        return BED_FEHLER;
    }
    *wahr = ziel->wert->art == BIS_WERT_ART_WAHRHEITSWERT ? ziel->wert->wert_w32 != 0 : ziel->wert->wert_g64 != 0;
    return BED_OK;
}

// --- Programmparameter --------------------------------------------------------------------------
//
// Ein `#programmparameter` gilt in jedem Modul, auch in solchen, die vor dem `#import` mit dem Wert geladen
// werden. Darum bestimmt ein Vorlauf die Werte, bevor das erste Modul entsteht. Ein Wert wie `{ /LAUT = STUFE > 1 }`
// kann beim Rechnen selbst Module laden, die den Parameter lesen: dann wird mit dem neuen Wert wiederholt, bis er
// sich nicht mehr ändert.

#define BED_MAX_DURCHLÄUFE 4

typedef struct BED_argumentstand_t
{
    SYN_knoten_t* ausdruck;
    BIS_wert_t* wert;
    SEM_datentyp_t* datentyp;
} BED_argumentstand_t;

typedef struct BED_konstantenstand_t
{
    SPF_auflösung_zustand_e zustand;
    SYN_knoten_t* initialisierung;
    BIS_wert_t* wert;
    SEM_datentyp_t* datentyp;
    w32 gesetzt;
} BED_konstantenstand_t;

typedef struct BED_stand_t
{
    BIS_SegmentFeld(BED_konstantenstand_t) konstanten;
    BIS_SegmentFeld(SPF_auflösung_zustand_e) importe;
    BIS_SegmentFeld(BED_argumentstand_t) argumente;
    n64 ausgelassene;
} BED_stand_t;

static void
bed_stand_merken(BED_t* b, BED_stand_t* stand)
{
    *stand = (BED_stand_t){0};
    bis_sf_init(&stand->konstanten);
    bis_sf_init(&stand->importe);
    bis_sf_init(&stand->argumente);
    stand->ausgelassene = bis_sf_anzahl(&b->auflösung->ausgelassene);
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->konstanten); ++i)
    {
        const SPF_auflösung_eintrag_t* e = bis_sf_element(&b->auflösung->konstanten, i);
        SYN_knoten_t* init = e->knoten->deklaration->initialisierung;
        BED_konstantenstand_t k = {
            .zustand = e->zustand,
            .initialisierung = init,
            .wert = init != NULL ? init->wert : NULL,
            .datentyp = init != NULL ? init->datentyp : NULL,
            .gesetzt = e->knoten->deklaration->parameter_gesetzt,
        };
        bis_sf_hinzufügen(b->speicher, &stand->konstanten, k);
    }
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->importe); ++i)
    {
        const SPF_auflösung_eintrag_t* e = bis_sf_element(&b->auflösung->importe, i);
        bis_sf_hinzufügen(b->speicher, &stand->importe, e->zustand);
        BIS_feld_t werte = e->knoten->ausdruck->kompositum.eigenschaften;
        for (g32 k = 0; k < bis_feld_anzahl(werte); ++k)
        {
            SYN_ausdruck_kompositum_eigenschaft_t* argument = bis_feld_zgr_element(werte, k);
            BED_argumentstand_t a = {
                .ausdruck = argument->ausdruck,
                .wert = argument->ausdruck->wert,
                .datentyp = argument->ausdruck->datentyp,
            };
            bis_sf_hinzufügen(b->speicher, &stand->argumente, a);
        }
    }
}

static void
bed_stand_herstellen(BED_t* b, BED_stand_t* stand)
{
    for (n64 i = 0; i < bis_sf_anzahl(&stand->konstanten); ++i)
    {
        const BED_konstantenstand_t* k = bis_sf_element(&stand->konstanten, i);
        SPF_auflösung_eintrag_t* e = bis_sf_element(&b->auflösung->konstanten, i);
        e->zustand = k->zustand;
        e->knoten->deklaration->initialisierung = k->initialisierung;
        e->knoten->deklaration->parameter_gesetzt = k->gesetzt;
        if (k->initialisierung != NULL)
        {
            k->initialisierung->wert = k->wert;
            k->initialisierung->datentyp = k->datentyp;
        }
    }
    for (n64 i = 0; i < bis_sf_anzahl(&stand->importe); ++i)
    {
        SPF_auflösung_eintrag_t* e = bis_sf_element(&b->auflösung->importe, i);
        e->zustand = bis_sf_wert(&stand->importe, i);
    }
    for (n64 i = 0; i < bis_sf_anzahl(&stand->argumente); ++i)
    {
        const BED_argumentstand_t* a = bis_sf_element(&stand->argumente, i);
        a->ausdruck->wert = a->wert;
        a->ausdruck->datentyp = a->datentyp;
    }
    while (bis_sf_anzahl(&b->auflösung->ausgelassene) > stand->ausgelassene)
    {
        bis_sf_entfernen_ende(&b->auflösung->ausgelassene);
    }
}

// Braucht das Argument nichts aus dem Programm?
static w32
bed_ist_literal(const SYN_knoten_t* k)
{
    switch (k->art)
    {
        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
        case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
        case AST_KNOTEN_AUSDRUCK_TEXT:
        case AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ: return true;
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
            return bis_text_ist_gleich(k->ausdruck->bezeichner.wert, bis_text(SCHLÜSSELWORT_WAHR))
                || bis_text_ist_gleich(k->ausdruck->bezeichner.wert, bis_text(SCHLÜSSELWORT_UNWAHR));
        case AST_KNOTEN_AUSDRUCK_KLAMMER: return bed_ist_literal(k->ausdruck->klammer.ausdruck);
        case AST_KNOTEN_AUSDRUCK_UNÄR:
            return k->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_MINUS && bed_ist_literal(k->ausdruck->unär.ausdruck);
        default: return false;
    }
}

// Ein Durchlauf mit eigenen Modulen, eigener Semantik und eigenen Meldungen: es bleiben nur die Werte im Schöpfer.
// `unwahr`: ein Wert wartet noch auf ein `#wenn`
static w32
bed_vorlauf(BED_t* b, w32 rechnet)
{
    SPF_schöpfer_t* sch = b->schöpfer;
    BIS_speicher_t* sp = b->speicher;
    BED_stand_t stand;
    bed_stand_merken(b, &stand);
    SPF_modul_speicher_t* module = sch->module;
    BIS_kette_eintrag_t* empfänger = sch->empfänger.stamm;
    sch->empfänger.stamm = NULL;
    sch->module = spf_modul_speicher_erstellen(sp);
    spf_modul_speicher_init(sp, sch->module);

    SYN_asb_t* asb = sp->Anfordern(sp, sizeof(SYN_asb_t));
    *asb = *b->semantik->asb;
    SEM_t* sem = sem_neu(sp, asb, b->semantik->system, spf_sem_zone(sp, bis_text("global"), b->semantik->system));
    sem->schöpfer = sch;
    BED_t lauf = { .schöpfer = sch, .speicher = sp, .semantik = sem, .auflösung = b->auflösung, .vorlauf = true };
    bis_sf_init(&lauf.benutzt);
    if (rechnet)
    {
        sem_importierte_dateien_auslassen(sch, sem);
    }

    w32 erg = true;
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->importe); ++i)
    {
        SPF_auflösung_eintrag_t* e = bis_sf_element(&b->auflösung->importe, i);
        if (e->vorgezogen || !bed_lebt(b, e->knoten))
        {
            continue;
        }
        BIS_feld_t werte = e->knoten->ausdruck->kompositum.eigenschaften;
        SPF_auflösung_zustand_e vorher = e->zustand;
        e->zustand = SPF_AUFLÖSUNG_LÄUFT;
        for (g32 k = 0; k < bis_feld_anzahl(werte); ++k)
        {
            SYN_ausdruck_kompositum_eigenschaft_t* argument = bis_feld_zgr_element(werte, k);
            if (!argument->ist_programmweit)
            {
                continue;
            }
            BED_ergebnis_e teil = bed_argument_auswerten(&lauf, e, argument);
            erg = erg && teil != BED_BLOCKIERT;
            if (teil == BED_OK)
            {
                spf_programmparameter_setzen(sch, sem->diagnostik, e->pfad, argument, true);
            }
        }
        e->zustand = vorher;
    }

    bed_stand_herstellen(b, &stand);
    sch->module = module;
    sch->empfänger.stamm = empfänger;
    return erg;
}

static void
bed_programmparameter_vorziehen(BED_t* b)
{
    if (b->semantik->ist_modul)
    {
        return; // meldet bed_import_auswerten
    }
    w32 etwas = false;
    w32 rechnet = false;
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->importe); ++i)
    {
        SPF_auflösung_eintrag_t* e = bis_sf_element(&b->auflösung->importe, i);
        if (e->vorgezogen || !bed_lebt(b, e->knoten))
        {
            continue;
        }
        e->pfad = spf_modul_argumente_kennzeichnen(
            b->schöpfer, b->semantik->asb->dateiname, e->dateiname, e->knoten);
        BIS_feld_t werte = e->knoten->ausdruck->kompositum.eigenschaften;
        w32 programmweit = false;
        for (g32 k = 0; k < bis_feld_anzahl(werte); ++k)
        {
            const SYN_ausdruck_kompositum_eigenschaft_t* argument = bis_feld_zgr_element(werte, k);
            programmweit = programmweit || argument->ist_programmweit;
            rechnet = rechnet || (argument->ist_programmweit && !bed_ist_literal(argument->ausdruck));
        }
        e->vorgezogen = !programmweit;
        etwas = etwas || programmweit;
    }
    if (!etwas)
    {
        return;
    }

    SPF_programmparameter_liste_t* liste = &b->schöpfer->programmparameter;
    for (n64 i = 0; i < bis_sf_anzahl(liste); ++i)
    {
        SPF_programmparameter_t* p = bis_sf_element(liste, i);
        p->endgültig = p->gelesen;
    }
    w32 vollständig = false;
    w32 stabil = false;
    for (g32 lauf = 0; lauf < BED_MAX_DURCHLÄUFE && !stabil; ++lauf)
    {
        vollständig = bed_vorlauf(b, rechnet);
        stabil = true;
        for (n64 i = 0; i < bis_sf_anzahl(liste); ++i)
        {
            SPF_programmparameter_t* p = bis_sf_element(liste, i);
            if (!p->endgültig)
            {
                stabil = stabil && !modul_programmparameter_überholt(p);
                p->gelesen = false;
            }
        }
    }
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->importe); ++i)
    {
        SPF_auflösung_eintrag_t* e = bis_sf_element(&b->auflösung->importe, i);
        if (e->vorgezogen || !bed_lebt(b, e->knoten))
        {
            continue;
        }
        e->vorgezogen = vollständig;
        if (!stabil)
        {
            bed_parameter_melden(b, e->knoten->spanne,
                "Zyklus: der Wert eines Programmparameters hängt von einem Modul ab, das ihn selbst verwendet.%.*s",
                bis_text(""));
            e->zustand = SPF_AUFLÖSUNG_FEHLER;
            e->vorgezogen = true;
        }
    }
}

// Steht in einem offenen Zweig noch ein `#import`, das einen Programmparameter setzen könnte, oder fehlt einem noch
// der Wert aus einem `#einfügen`?
static w32
bed_erwartet_programmparameter(BED_t* b)
{
    for (n64 i = 0; !b->semantik->ist_modul && i < bis_sf_anzahl(&b->auflösung->importe); ++i)
    {
        const SPF_auflösung_eintrag_t* e = bis_sf_element(&b->auflösung->importe, i);
        for (n64 k = 0; k < bis_sf_anzahl(&b->auflösung->bedingte) && !e->vorgezogen; ++k)
        {
            SPF_auflösung_eintrag_t* w = bis_sf_element(&b->auflösung->bedingte, k);
            if (bed_offen(b, w)
                && (bed_im_bereich(w->knoten->herkunft, w->knoten->anweisung->bedingt.dann_anfang,
                        w->knoten->anweisung->bedingt.dann_ende, e->knoten)
                    || bed_im_bereich(w->knoten->herkunft, w->knoten->anweisung->bedingt.sonst_anfang,
                        w->knoten->anweisung->bedingt.sonst_ende, e->knoten)
                    || (bed_ist_im_ausdruck(w->knoten) && bed_im_bereich(
                        e->knoten->herkunft, e->knoten->glied_anfang, e->knoten->glied_ende, w->knoten))))
            {
                return true;
            }
        }
    }
    return false;
}

// --- Runden -------------------------------------------------------------------------------------

// Darf der gewählte Zweig von `wenn` diese Namen noch einführen? In einer Routine oder einem Typ berührt er nur
// Entscheidungen, die ebenfalls dort fielen.
static void
bed_änderung_prüfen(BED_t* b, const SYN_knoten_t* wenn)
{
    BIS_Feld(SYN_knoten_t*) zweig =
        wenn->anweisung->bedingt.wahr ? wenn->anweisung->bedingt.dann : wenn->anweisung->bedingt.sonst;
    const SYN_knoten_t* umgebend = bed_eigentümer(b, wenn);
    for (g32 i = 0; i < bis_feld_anzahl(zweig); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(zweig, i);
        if (bed_deklaration(k) == NULL)
        {
            continue;
        }
        for (n64 j = 0; j < bis_sf_anzahl(&b->benutzt); ++j)
        {
            BED_benutzt_t benutzt = bis_sf_wert(&b->benutzt, j);
            BIS_text_t name = benutzt.name;
            if ((umgebend == NULL || umgebend == benutzt.eigentümer) && bed_deklariert(k, name))
            {
                bed_melden(b, k->spanne, wenn->anweisung->bedingt.einfügung != NULL
                    ? "Zyklus in #einfügen: der Text deklariert »%.*s«, wovon eine schon getroffene Entscheidung abhängt."
                    : "Zyklus in #wenn: der Zweig deklariert »%.*s«, wovon eine schon getroffene Entscheidung abhängt.",
                    name);
                break;
            }
        }
    }
}

// Legt entschiedene `#wenn` der Dateiebene und der Blöcke flach
static void
bed_flachlegen(BED_t* b)
{
    SYN_asb_t* asb = b->semantik->asb;
    SPF_syntax_t meldungen = {0};
    meldungen.schöpfer = b->schöpfer;
    meldungen.diagnostik.meldungen = bis_feld_zgr(b->speicher, sizeof(SPF_meldung_t));
    b->auflösung->syntax_für_meldungen = &meldungen;

    BIS_Feld(SYN_knoten_t*) ziel = bis_feld_zgr(b->speicher, sizeof(SYN_knoten_t));
    spf_syn_bedingt_flachlegen(b->speicher, b->auflösung, asb->anweisungen, &ziel, true);
    asb->anweisungen = ziel;

    // Die Liste kann beim Flachlegen wachsen (per `#lade` eingelesene Dateien)
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->listen); ++i)
    {
        SPF_auflösung_liste_t l = bis_sf_wert(&b->auflösung->listen, i);
        spf_syn_liste_flachlegen(b->speicher, b->auflösung, (SPF_liste_e)l.art, l.liste, l.dekl);
    }

    b->auflösung->syntax_für_meldungen = NULL;
    spf_diagnostik_übernehmen(b->speicher, b->semantik->diagnostik, &meldungen.diagnostik);
}

// Liegt der Knoten in einem Zweig, der schon ausgeschieden ist?
static w32
bed_verworfen(BED_t* b, const SYN_knoten_t* knoten)
{
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
    {
        const SYN_knoten_t* w = bis_sf_element(&b->auflösung->bedingte, i)->knoten;
        w32 wahr = w->anweisung->bedingt.wahr;
        if (w != knoten && w->anweisung->bedingt.entschieden
            && bed_im_bereich(w->herkunft, wahr ? w->anweisung->bedingt.sonst_anfang : w->anweisung->bedingt.dann_anfang,
                wahr ? w->anweisung->bedingt.sonst_ende : w->anweisung->bedingt.dann_ende, knoten))
        {
            return true;
        }
    }
    return false;
}

// Kann ein anderes `#einfügen` noch etwas deklarieren, das `selbst` braucht?
static w32
bed_kommt_noch_code(BED_t* b, const SPF_auflösung_eintrag_t* selbst)
{
    const SYN_knoten_t* eigentümer = bed_eigentümer(b, selbst->knoten);
    for (n64 i = 0; i < bis_sf_anzahl(&b->auflösung->bedingte); ++i)
    {
        SPF_auflösung_eintrag_t* w = bis_sf_element(&b->auflösung->bedingte, i);
        if (w == selbst || w->knoten->anweisung->bedingt.einfügung == NULL || bed_ist_im_ausdruck(w->knoten)
            || w->zustand != SPF_AUFLÖSUNG_OFFEN
            || w->knoten->anweisung->bedingt.entschieden || bed_abhängig(b, w->knoten) || bed_verworfen(b, w->knoten))
        {
            continue;
        }
        const SYN_knoten_t* umgebend = bed_eigentümer(b, w->knoten);
        if (umgebend == NULL || umgebend == eigentümer)
        {
            return true;
        }
    }
    return false;
}

// Liest den Text eines ausgewerteten `#einfügen` an dessen Stelle ein
static void
bed_einfügen(BED_t* b, SYN_knoten_t* knoten, BIS_text_t text)
{
    SPF_syntax_t* syntax =
        spf_einfügung_vorbereiten(b->schöpfer, knoten, text, bis_text(""), b->semantik->diagnostik);
    if (syntax == NULL)
    {
        return;
    }
    syntax->auflösung = b->auflösung;
    spf_syn_einfügung_einlesen(b->speicher, knoten, false);
    spf_diagnostik_übernehmen(b->speicher, b->semantik->diagnostik, &syntax->diagnostik);
    if (bed_ist_im_ausdruck(knoten) && bis_feld_anzahl(knoten->anweisung->bedingt.dann) > 0)
    {
        SYN_knoten_t* klammer = knoten->anweisung->bedingt.einfügung->klammer;
        klammer->ausdruck->klammer.ausdruck = bis_feld_zgr_element(knoten->anweisung->bedingt.dann, 0);
    }
}

// Eine Auswertung, die gescheitert ist, solange noch ein `#einfügen` offen war
typedef struct BED_versuch_t
{
    SPF_auflösung_eintrag_t* eintrag;
    BIS_feld_t meldungen;
    BIS_text_t fehlender_name;
} BED_versuch_t;

static BED_ergebnis_e
bed_versuchen(BED_t* b, SPF_auflösung_eintrag_t* e, w32* wahr, BIS_text_t* text, BED_versuch_t* versuch)
{
    if (!bed_kommt_noch_code(b, e))
    {
        return bed_bedingung_auswerten(b, e, wahr, text);
    }
    BIS_feld_t* meldungen = &b->semantik->diagnostik->meldungen;
    g32 vorher = bis_feld_anzahl(*meldungen);
    BED_stand_t stand;
    bed_stand_merken(b, &stand);
    b->fehlender_name = bis_text("");
    BED_ergebnis_e erg = bed_bedingung_auswerten(b, e, wahr, text);
    if (erg != BED_FEHLER)
    {
        return erg;
    }
    *versuch = (BED_versuch_t){ .eintrag = e, .fehlender_name = b->fehlender_name };
    versuch->meldungen = bis_feld_zgr(b->speicher, sizeof(SPF_meldung_t));
    for (g32 i = vorher; i < bis_feld_anzahl(*meldungen); ++i)
    {
        bis_feld_zgr_hinzufügen(b->speicher, &versuch->meldungen, bis_feld_zgr_element(*meldungen, i));
    }
    bis_feld_kürzen(meldungen, vorher);
    bed_stand_herstellen(b, &stand);
    return erg;
}

static void
bed_versuch_melden(BED_t* b, const BED_versuch_t* v)
{
    if (v->fehlender_name.größe > 0)
    {
        bed_melden(b, v->eintrag->knoten->spanne,
            "Zyklus in #einfügen: »%.*s« ist nirgends deklariert. Höchstens ein anderes #einfügen könnte es noch liefern, "
            "und das wartet ebenfalls.", v->fehlender_name);
        return;
    }
    for (g32 i = 0; i < bis_feld_anzahl(v->meldungen); ++i)
    {
        bis_feld_zgr_hinzufügen(
            b->speicher, &b->semantik->diagnostik->meldungen, bis_feld_zgr_element(v->meldungen, i));
    }
}

static void
bed_runden(BED_t* b)
{
    w32 stockt = false; // eine Runde nur mit eigenständigen Bedingungen brachte nichts
    for (;;)
    {
        // Jede Runde kann `#lade` und `#import` freilegen. Ein Teilprogramm soll Namen aus einem Modul nicht ein
        // zweites Mal geladen vorfinden. Module lädt sie erst, wenn die Programmparameter feststehen
        bed_programmparameter_vorziehen(b);
        b->nur_eigenständige = !stockt && bed_erwartet_programmparameter(b);
        if (!b->nur_eigenständige)
        {
            sem_importierte_dateien_auslassen(b->schöpfer, b->semantik);
        }
        BIS_SegmentFeld(SPF_auflösung_eintrag_t*) entschieden = {0};
        BIS_SegmentFeld(w32) werte = {0};
        BIS_SegmentFeld(BIS_text_t) texte = {0};
        BIS_SegmentFeld(BED_versuch_t) versuche = {0};
        bis_sf_init(&entschieden);
        bis_sf_init(&werte);
        bis_sf_init(&texte);
        bis_sf_init(&versuche);
        n64 offen = 0;
        n64 gescheitert = 0;

        n64 anzahl = bis_sf_anzahl(&b->auflösung->bedingte);
        for (n64 i = 0; i < anzahl; ++i)
        {
            SPF_auflösung_eintrag_t* e = bis_sf_element(&b->auflösung->bedingte, i);
            if (!bed_offen(b, e))
            {
                continue;
            }
            offen += 1;
            w32 wahr = false;
            BIS_text_t text = bis_text("");
            BED_versuch_t versuch = {0};
            BED_ergebnis_e erg = bed_versuchen(b, e, &wahr, &text, &versuch);
            if (erg == BED_OK)
            {
                bis_sf_hinzufügen(b->speicher, &entschieden, e);
                bis_sf_hinzufügen(b->speicher, &werte, wahr);
                bis_sf_hinzufügen(b->speicher, &texte, text);
            }
            else if (versuch.eintrag != NULL)
            {
                bis_sf_hinzufügen(b->speicher, &versuche, versuch);
            }
            else if (erg == BED_FEHLER)
            {
                e->zustand = SPF_AUFLÖSUNG_FEHLER;
                gescheitert += 1;
            }
        }

        if (offen == 0)
        {
            return;
        }

        for (n64 i = 0; i < bis_sf_anzahl(&entschieden); ++i)
        {
            SPF_auflösung_eintrag_t* e = bis_sf_wert(&entschieden, i);
            e->zustand = SPF_AUFLÖSUNG_FERTIG;
            SYN_knoten_t* k = e->knoten;
            k->anweisung->bedingt.entschieden = true;
            k->anweisung->bedingt.wahr = bis_sf_wert(&werte, i);
        }
        for (n64 i = 0; i < bis_sf_anzahl(&entschieden); ++i)
        {
            SYN_knoten_t* k = bis_sf_wert(&entschieden, i)->knoten;
            if (k->anweisung->bedingt.einfügung != NULL)
            {
                bed_einfügen(b, k, bis_sf_wert(&texte, i));
            }
        }
        for (n64 i = 0; i < bis_sf_anzahl(&entschieden); ++i)
        {
            SYN_knoten_t* k = bis_sf_wert(&entschieden, i)->knoten;
            if (!k->anweisung->bedingt.varianten)
            {
                bed_änderung_prüfen(b, k);
            }
        }
        if (bis_sf_anzahl(&entschieden) > 0)
        {
            bed_flachlegen(b);
            stockt = false;
            continue;
        }
        if (b->nur_eigenständige)
        {
            stockt = true;
            b->nur_eigenständige = false;
            continue;
        }
        for (n64 i = 0; i < bis_sf_anzahl(&versuche); ++i)
        {
            const BED_versuch_t* v = bis_sf_element(&versuche, i);
            bed_versuch_melden(b, v);
            v->eintrag->zustand = SPF_AUFLÖSUNG_FEHLER;
            gescheitert += 1;
        }
        if (gescheitert > 0)
        {
            continue;
        }

        // Nichts ging voran: die offenen Bedingungen warten aufeinander
        for (n64 i = 0; i < anzahl; ++i)
        {
            SPF_auflösung_eintrag_t* e = bis_sf_element(&b->auflösung->bedingte, i);
            if (bed_offen(b, e))
            {
                bed_melden(b, e->knoten->spanne, e->knoten->anweisung->bedingt.einfügung != NULL
                    ? "Zyklus in #einfügen: der Text hängt von Code ab, den erst ein #einfügen oder #wenn festlegt.%.*s"
                    : "Zyklus in #wenn: die Bedingung hängt von Namen ab, die erst ein #wenn oder #einfügen festlegt.%.*s",
                    bis_text(""));
                if (bed_ist_im_ausdruck(e->knoten))
                {
                    e->zustand = SPF_AUFLÖSUNG_FEHLER; // was den Ausdruck braucht, scheitert ohne eigene Meldung
                }
            }
        }
        return;
    }
}

// In abhängigen Zweigen wird je Ausprägung gewählt: dafür ist das Laden von Dateien zu spät
static void
bed_laden_verbieten(BED_t* b, BIS_Feld(SYN_knoten_t*) zweig)
{
    for (g32 i = 0; i < bis_feld_anzahl(zweig); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(zweig, i);
        SYN_knoten_t* dekl = bed_deklaration(k);
        if (k->art == AST_KNOTEN_ANWEISUNG_LADE || k->art == AST_KNOTEN_ANWEISUNG_IMPORT
            || (dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_IMPORT))
        {
            bed_melden(b, k->spanne,
                "#lade und #import stehen nicht in einem vom Parameter abhängigen Zweig.%.*s", bis_text(""));
        }
    }
}

void
spf_bedingt_auflösen(SPF_schöpfer_t* schöpfer, SEM_t* semantik)
{
    if (semantik->asb == NULL || semantik->asb->auflösung == NULL)
    {
        return;
    }
    SPF_auflösung_t* auflösung = semantik->asb->auflösung;
    if (bis_sf_anzahl(&auflösung->bedingte) == 0 && bis_sf_anzahl(&auflösung->konstanten) == 0
        && bis_sf_anzahl(&auflösung->importe) == 0)
    {
        return;
    }
    if (schöpfer->auflösung_tiefe >= SPF_AUFLÖSUNG_MAX_TIEFE)
    {
        BED_t zu_tief = { .speicher = schöpfer->pspeicher, .semantik = semantik };
        bed_melden(&zu_tief, spf_spanne(), "#wenn und Konstanten sind zu tief ineinander verschachtelt.%.*s",
            bis_text(""));
        return;
    }
    schöpfer->auflösung_tiefe += 1;

    BED_t b = {
        .schöpfer = schöpfer,
        .speicher = schöpfer->pspeicher,
        .semantik = semantik,
        .auflösung = auflösung,
    };
    bis_sf_init(&b.benutzt);

    bed_runden(&b);

    // Übrige Konstanten; die Liste enthält auch solche aus verworfenen Zweigen
    for (n64 i = 0; i < bis_sf_anzahl(&auflösung->konstanten); ++i)
    {
        SPF_auflösung_eintrag_t* e = bis_sf_element(&auflösung->konstanten, i);
        if (bed_lebt(&b, e->knoten) && bed_konstante_auswerten(&b, e) == BED_BLOCKIERT)
        {
            bed_melden(&b, e->knoten->spanne, "Die Konstante hängt von einem nicht entschiedenen #wenn ab.%.*s",
                bis_text(""));
        }
    }

    for (n64 i = 0; i < bis_sf_anzahl(&auflösung->importe); ++i)
    {
        SPF_auflösung_eintrag_t* e = bis_sf_element(&auflösung->importe, i);
        if (bed_lebt(&b, e->knoten) && bed_import_auswerten(&b, e) == BED_BLOCKIERT)
        {
            bed_melden(&b, e->knoten->spanne,
                "Ein Modulparameter dieses #import hängt von einem nicht entschiedenen #wenn ab.%.*s", bis_text(""));
        }
    }

    for (n64 i = 0; i < bis_sf_anzahl(&auflösung->bedingte); ++i)
    {
        SYN_knoten_t* k = bis_sf_element(&auflösung->bedingte, i)->knoten;
        if (bed_abhängig(&b, k) && !k->anweisung->bedingt.varianten)
        {
            bed_laden_verbieten(&b, k->anweisung->bedingt.dann);
            bed_laden_verbieten(&b, k->anweisung->bedingt.sonst);
        }
    }

    // Nach Fehlern unentschiedene `#wenn` entfallen; abhängige bleiben für die Ausprägungen
    for (n64 i = 0; i < bis_sf_anzahl(&auflösung->bedingte); ++i)
    {
        SYN_knoten_t* k = bis_sf_element(&auflösung->bedingte, i)->knoten;
        if (!k->anweisung->bedingt.entschieden && !bed_abhängig(&b, k))
        {
            k->anweisung->bedingt.entschieden = true;
            k->anweisung->bedingt.wahr = false;
            k->anweisung->bedingt.sonst = bis_feld_zgr(b.speicher, sizeof(SYN_knoten_t));
        }
    }
    bed_flachlegen(&b);

    schöpfer->auflösung_tiefe -= 1;
}

// --- Abhängige Bedingungen mit Aufrufen ---------------------------------------------------------

static w32
bed_fragt_nur_typ_in(const SYN_knoten_t* wenn, BIS_text_t name)
{
    return bed_fragt_nur_typ(wenn->herkunft, wenn->glied_anfang, wenn->glied_ende, name);
}

// Was in den Zonen zwischen `semantik->zone` und der globalen Zone des Moduls steht, sind die Parameter
// der Ausprägung und lokale Namen: Typen und Konstanten gehen in `bindungen`, Variablen nicht
static w32
bed_parameter_binden(
    SEM_t* semantik, SEM_zone_t* modul, SEM_zone_t* bindungen, BED_namen_t* namen, SYN_knoten_t* ausdruck,
    BED_texte_t* lokale)
{
    BIS_speicher_t* sp = semantik->schöpfer->pspeicher;
    for (SEM_zone_t* z = semantik->zone; z != NULL && z != modul && z != semantik->system; z = z->über)
    {
        for (g32 i = 0; i < bis_feld_anzahl(z->symbole); ++i)
        {
            SEM_symbol_t* symbol = spf_sem_zone_symbol(z, i);
            for (n64 n = 0; n < bis_sf_anzahl(namen); ++n)
            {
                if (bis_text_ist_gleich(((BED_name_t*)bis_sf_element(namen, n))->name, symbol->name) &&
                    (symbol->ist_platzhalter || (Datentyp_Gültig(symbol->datentyp) &&
                        (symbol->art == SYM_DATENTYP || bed_fragt_nur_typ_in(semantik->bedingt_wenn, symbol->name)) &&
                        sem_enthält_generik_param(symbol->datentyp, 0))))
                {
                    semantik->unentschieden = true;
                    return false;
                }
            }
        }
    }
    for (SEM_zone_t* z = semantik->zone; z != NULL && z != modul && z != semantik->system; z = z->über)
    {
        for (g32 i = 0; i < bis_feld_anzahl(z->symbole); ++i)
        {
            SEM_symbol_t* symbol = spf_sem_zone_symbol(z, i);
            if (spf_sem_zone_symbol_suchen(bindungen, symbol->name, false) != NULL)
            {
                continue; // die innere Zone verdeckt
            }
            bis_sf_hinzufügen(sp, lokale, symbol->name);
            w32 gefragt = false;
            for (n64 n = 0; n < bis_sf_anzahl(namen) && !gefragt; ++n)
            {
                gefragt = bis_text_ist_gleich(((BED_name_t*)bis_sf_element(namen, n))->name, symbol->name);
            }
            if (symbol->art == SYM_DATENTYP && Datentyp_Gültig(symbol->datentyp))
            {
                if (sem_enthält_generik_param(symbol->datentyp, 0))
                {
                    continue; // nicht gefragt, sonst oben offen gelassen
                }
                if (symbol->datentyp->symbol != NULL)
                {
                    sem_datentyp_abschließen(sp, semantik, symbol->datentyp->symbol, symbol->datentyp, false);
                }
                if (symbol->datentyp->generik_vorlage != NULL)
                {
                    sem_impl_für_typ_instanziieren(sp, semantik, symbol->datentyp);
                }
            }
            else if (!symbol->hat_konst_wert && symbol->konst_ausdruck == NULL)
            {
                if (gefragt && Datentyp_Gültig(symbol->datentyp) &&
                    bed_fragt_nur_typ_in(semantik->bedingt_wenn, symbol->name))
                {
                    if (symbol->datentyp->symbol != NULL)
                    {
                        sem_datentyp_abschließen(sp, semantik, symbol->datentyp->symbol, symbol->datentyp, false);
                    }
                    SEM_symbol_t nur_typ = *symbol;
                    spf_sem_zone_symbol_registrieren(sp, bindungen, nur_typ.name, &nur_typ);
                    continue;
                }
                if (gefragt)
                {
                    bed_melden_semantik(semantik, ausdruck->spanne,
                        "Der Wert muss zur Übersetzungszeit feststehen; »%.*s« steht erst zur Laufzeit fest.",
                        symbol->name);
                    return false;
                }
                continue;
            }
            SEM_symbol_t kopie = *symbol;
            spf_sem_zone_symbol_registrieren(sp, bindungen, kopie.name, &kopie);
        }
    }
    return true;
}

// Beginnt den Abschluss mit den Namen, die nicht `lokale` der Ausprägung sind. Sie stammen aus `knoten`
static void
bed_abschluss_ohne_lokale(
    BED_t* b, BED_abschluss_t* a, BED_namen_t* namen, BED_texte_t* lokale, const SYN_knoten_t* knoten)
{
    a->datei = knoten->herkunft;
    a->anfang = knoten->glied_anfang;
    a->ende = knoten->glied_ende;
    bis_sf_init(&a->namen);
    bis_sf_init(&a->elemente);
    bis_sf_init(&a->lokale);
    for (n64 n = 0; n < bis_sf_anzahl(namen); ++n)
    {
        BED_name_t name = bis_sf_wert(namen, n);
        w32 lokal = false;
        for (n64 i = 0; i < bis_sf_anzahl(lokale) && !lokal; ++i)
        {
            BIS_text_t anderer = bis_sf_wert(lokale, i);
            lokal = bis_text_ist_gleich(anderer, name.name);
        }
        if (!lokal)
        {
            bis_sf_hinzufügen(b->speicher, &a->namen, name);
        }
    }
}

// Setzt in `knoten` ein, was `#einfügen` noch offen lässt, und sammelt die Namen aus den Texten. `unwahr`: gemeldet
// oder mit offenen Parametern
static w32
bed_einfügungen_im_baum(BED_t* b, SEM_t* semantik, SYN_knoten_t* knoten, BED_namen_t* namen)
{
    if (!b->schöpfer->einfügen_im_ausdruck)
    {
        return true;
    }
    if (knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER && knoten->ausdruck->klammer.einfügung != NULL)
    {
        if (!sem_einfügung_einsetzen(b->speicher, semantik, knoten))
        {
            return false;
        }
        const SPF_syntax_t* text = knoten->ausdruck->klammer.einfügung->anweisung->bedingt.einfügung->syntax;
        bed_namen_sammeln(b, namen, text, 0, bis_feld_anzahl(text->glieder), true);
    }
    BIS_Feld(SYN_platz_t) plätze = syn_kinder_sammeln(b->speicher, knoten);
    for (g32 i = 0; i < bis_feld_anzahl(plätze); ++i)
    {
        const SYN_platz_t* p = bis_feld_zgr_element(plätze, i);
        if (!bed_einfügungen_im_baum(b, semantik, p->kind, namen))
        {
            return false;
        }
    }
    return true;
}

// Die Semantik des Moduls mit dieser Dateiebene
static SEM_t*
bed_semantik_zu_zone(SEM_t* semantik, const SEM_zone_t* zone)
{
    const SPF_modul_speicher_t* ms = semantik->schöpfer->module;
    for (n64 i = 0; zone != semantik->global && ms != NULL && i < bis_sf_anzahl(&ms->module); ++i)
    {
        const SPF_modul_t* m = bis_sf_element(&ms->module, i);
        if (m->zone == zone && m->semantik != NULL)
        {
            return m->semantik;
        }
    }
    return semantik;
}

// Die Typparameter des Moduls kommen von dessen Importeur, nicht von dem, der die Routine ausprägt
static void
bed_sicht_des_moduls(SEM_t* semantik, SEM_t* sicht)
{
    const SEM_t* seine = bed_semantik_zu_zone(semantik, sicht->global);
    sicht->urbild = seine->urbild != NULL ? seine->urbild : (SEM_t*)seine;
    sicht->modul = seine->modul;
    sicht->typgeber = seine->typgeber;
    sicht->typgeber_argumente = seine->typgeber_argumente;
}

static SYN_knoten_t*
spf_bedingt_abhängig_ausführen(SEM_t* semantik, SYN_knoten_t* ausdruck)
{
    SYN_knoten_t* wenn = semantik->bedingt_wenn;
    SPF_schöpfer_t* sch = semantik->schöpfer;
    if (wenn == NULL || wenn->herkunft == NULL || sch == NULL || semantik->bedingt_tiefe >= 8)
    {
        bed_melden_semantik(semantik, ausdruck->spanne,
            "Diese Bedingung ruft sich selbst auf oder lässt sich hier nicht ausführen.%.*s", bis_text(""));
        return NULL;
    }
    BIS_speicher_t* sp = sch->pspeicher;

    SYN_asb_t* asb = NULL;
    SEM_zone_t* modul = NULL;
    sem_selbst_modul_zu_datei(semantik, &wenn->spanne.von, semantik->zone, &asb, &modul);
    SEM_t sicht = *semantik;
    sicht.asb = asb;
    sicht.global = modul;
    bed_sicht_des_moduls(semantik, &sicht);

    SPF_auflösung_t auflösung = {0};
    bis_sf_init(&auflösung.konstanten);
    bis_sf_init(&auflösung.bedingte);
    bis_sf_init(&auflösung.importe);
    BED_t b = { .schöpfer = sch, .speicher = sp, .semantik = &sicht, .auflösung = &auflösung, .aufrufer = semantik };
    b.einfügen = wenn->anweisung->bedingt.einfügung != NULL;
    bis_sf_init(&b.benutzt);

    // Alle Namen der Bedingung; die Parameter bindet die Ausprägung, den Rest liefern die Deklarationen
    BED_namen_t namen = {0};
    bis_sf_init(&namen);
    bed_namen_sammeln(&b, &namen, wenn->herkunft, wenn->glied_anfang, wenn->glied_ende, true);
    if (!bed_einfügungen_im_baum(&b, semantik, ausdruck, &namen))
    {
        return NULL;
    }

    SEM_zone_t* bindungen = spf_sem_zone(sp, bis_text("abhängig"), NULL);
    BED_texte_t lokale = {0};
    bis_sf_init(&lokale);
    if (!bed_parameter_binden(semantik, modul, bindungen, &namen, ausdruck, &lokale))
    {
        return NULL;
    }
    b.aufrufer = bed_aufrufer_wählen(&b, semantik, bindungen);
    // Beschreibungen, die das Teilprogramm aus dem Hauptprogramm braucht
    sem_selbst_verträge_im_baum(sp, semantik, asb, modul);

    BED_abschluss_t a = {0};
    bed_abschluss_ohne_lokale(&b, &a, &namen, &lokale, wenn);

    SPF_auflösung_eintrag_t selbst = { .knoten = ausdruck };
    SYN_knoten_t* ziel = syn_ausdruck_ausführen(sp, ausdruck->spanne, syn_knoten_klonen(sp, ausdruck));
    if (bed_abschluss_bilden(&b, &a, &selbst, NULL) != BED_OK ||
        bed_teilprogramm_ausführen(&b, &a, &selbst, NULL, ziel, NULL, bindungen) != BED_OK ||
        ziel->wert == NULL || ziel->datentyp == NULL)
    {
        return NULL;
    }
    return ziel;
}

// --- Abhängiges `#einfügen` ----------------------------------------------------------------------

// Die Typen und Werte, mit denen die Parameter der Ausprägung belegt sind, als Teil eines Dateinamens: `G32-Text`
static BIS_text_t
bed_ausprägung_name(SEM_t* semantik, const SEM_zone_t* modul)
{
    BIS_speicher_t* sp = semantik->schöpfer->pspeicher;
    char puffer[96];
    size_t n = 0;
    for (SEM_zone_t* z = semantik->zone; z != NULL && z != modul && z != semantik->system; z = z->über)
    {
        for (g32 i = 0; i < bis_feld_anzahl(z->symbole); ++i)
        {
            const SEM_symbol_t* symbol = spf_sem_zone_symbol(z, i);
            if (symbol->art != SYM_DATENTYP || !Datentyp_Gültig(symbol->datentyp))
            {
                continue;
            }
            BIS_text_t name = sem_typ_kurzname(sp, symbol->datentyp);
            // Ein lokaler Typ heißt wie sein Symbol, ein Parameter wie das, womit er belegt ist
            if (bis_text_ist_gleich(name, symbol->name) || n + (size_t)name.größe + 2 > sizeof(puffer))
            {
                continue;
            }
            if (n > 0)
            {
                puffer[n++] = '-';
            }
            for (g64 k = 0; k < name.größe; ++k)
            {
                char c = name.daten[k];
                w32 erlaubt = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (n8)c >= 0x80;
                puffer[n++] = erlaubt ? c : '-';
            }
        }
    }
    char* kopie = sp->Anfordern(sp, (g64)n + 1);
    memcpy(kopie, puffer, n);
    kopie[n] = '\0';
    return bis_text(kopie);
}

// Steht das `#einfügen` im Ausdruck einer der Konstanten ab `erste`?
static w32
bed_ist_in_konstante(BED_t* b, n64 erste, const SYN_knoten_t* knoten)
{
    for (n64 i = erste; bed_ist_im_ausdruck(knoten) && i < bis_sf_anzahl(&b->auflösung->konstanten); ++i)
    {
        const SYN_knoten_t* k = bis_sf_element(&b->auflösung->konstanten, i)->knoten;
        if (bed_im_bereich(k->herkunft, k->glied_anfang, k->glied_ende, knoten))
        {
            return true;
        }
    }
    return false;
}

// Der Text gilt nur für diese Ausprägung und wird für sie eingelesen. Seine Konstanten kommen gleich dran, denn die
// Runden sind vorbei; `#wenn` und `#einfügen` darin entscheidet die Semantik wie alle abhängigen
static w32
spf_bedingt_abhängig_einfügen(SEM_t* semantik, SYN_knoten_t* knoten, BIS_text_t text, BIS_feld_t* zweig)
{
    SPF_schöpfer_t* sch = semantik->schöpfer;
    BIS_speicher_t* sp = sch->pspeicher;
    SYN_asb_t* asb = NULL;
    SEM_zone_t* modul = NULL;
    sem_selbst_modul_zu_datei(semantik, &knoten->spanne.von, semantik->zone, &asb, &modul);
    SEM_t sicht = *semantik;
    sicht.asb = asb;
    sicht.global = modul;

    // Die geklonten Ausprägungen teilen sich, was beim Einlesen der Vorlage entstand
    SPF_einfügung_t* eigene = sp->Anfordern(sp, sizeof(SPF_einfügung_t));
    *eigene = *knoten->anweisung->bedingt.einfügung;
    knoten->anweisung->bedingt.einfügung = eigene;
    SPF_syntax_t* syntax = spf_einfügung_vorbereiten(
        sch, knoten, text, bed_ausprägung_name(semantik, modul), semantik->diagnostik);
    if (syntax == NULL)
    {
        return false;
    }

    SPF_auflösung_t* auflösung = spf_auflösung(sp);
    const SPF_auflösung_t* außen = knoten->herkunft->auflösung;
    for (n64 i = 0; außen != NULL && i < bis_sf_anzahl(&außen->konstanten); ++i)
    {
        SPF_auflösung_eintrag_t e = bis_sf_wert(&außen->konstanten, i);
        if (e.zustand == SPF_AUFLÖSUNG_FERTIG)
        {
            bis_sf_hinzufügen(sp, &auflösung->konstanten, e);
        }
    }
    n64 bekannt = bis_sf_anzahl(&auflösung->konstanten);
    syntax->auflösung = auflösung;
    spf_syn_einfügung_einlesen(sp, knoten, false);
    spf_diagnostik_übernehmen(sp, semantik->diagnostik, &syntax->diagnostik);

    BED_t b = { .schöpfer = sch, .speicher = sp, .semantik = &sicht, .auflösung = auflösung };
    bis_sf_init(&b.benutzt);
    // Konstanten brauchen ihre `#einfügen` jetzt; die Liste wächst um das, was in deren Texten steht
    for (n64 i = 0; i < bis_sf_anzahl(&auflösung->bedingte); ++i)
    {
        SPF_auflösung_eintrag_t* e = bis_sf_element(&auflösung->bedingte, i);
        if (bed_ist_in_konstante(&b, bekannt, e->knoten) && !bed_abhängig(&b, e->knoten))
        {
            w32 wahr = false;
            BIS_text_t innen = bis_text("");
            w32 gelungen = bed_bedingung_auswerten(&b, e, &wahr, &innen) == BED_OK;
            e->zustand = gelungen ? SPF_AUFLÖSUNG_FERTIG : SPF_AUFLÖSUNG_FEHLER;
            e->knoten->anweisung->bedingt.entschieden = true;
            e->knoten->anweisung->bedingt.wahr = gelungen;
            if (gelungen)
            {
                bed_einfügen(&b, e->knoten, innen);
            }
        }
        else
        {
            e->knoten->anweisung->bedingt.abhängig = true;
        }
    }
    for (n64 i = bekannt; i < bis_sf_anzahl(&auflösung->konstanten); ++i)
    {
        bed_konstante_auswerten(&b, bis_sf_element(&auflösung->konstanten, i));
    }
    *zweig = knoten->anweisung->bedingt.dann;
    if (!knoten->anweisung->bedingt.varianten)
    {
        bed_laden_verbieten(&b, *zweig);
    }
    return true;
}
