#include "spf/diagnostik.h"
#include "spf/datentyp.h"
#include "spf/glied.h"
#include "spf/quelle.h"
#include "spf/symbol.h"
#include "bis/bs.h"
#include "bis/feld.h"

#include <stdarg.h>
#include <stdlib.h>
#include <string.h>

// Escape-Sequenzen für verschiedene Terminal-Typen
#define ANSI_HYPERLINK_START "\x1b]8;;"
#define ANSI_HYPERLINK_END "\x1b]8;;\a"
#define ANSI_HYPERLINK_MID "\a"

static BIS_text_t
spf_diagnostik_formatieren(BIS_speicher_t* speicher, const char* format, ...)
{
    char puffer[1024];
    va_list args;
    va_start(args, format);
    int geschrieben = vsnprintf(puffer, sizeof(puffer), format, args);
    va_end(args);

    if (geschrieben < 0)
    {
        geschrieben = 0;
    }
    else if (geschrieben >= (int)sizeof(puffer))
    {
        geschrieben = (int)sizeof(puffer) - 1;
    }

    char* daten = speicher->Anfordern(speicher, (g64)geschrieben + 1);
    if (daten == NULL)
    {
        return (BIS_text_t){ .daten = "", .größe = 0, .länge = 0 };
    }

    memcpy(daten, puffer, (size_t)geschrieben);
    daten[geschrieben] = '\0';

    BIS_text_t erg = { .daten = daten, .größe = geschrieben, .länge = 0 };
    erg.länge = bis_text_länge(erg);
    return erg;
}

static const char*
spf_diagnostik_schwere_name(SPF_diagnostik_schwere_e schwere)
{
    switch (schwere)
    {
        case SPF_DIAGNOSTIK_SCHWERE_WARNUNG: return "warnung";
        case SPF_DIAGNOSTIK_SCHWERE_HINWEIS: return "hinweis";
        default:                             return "fehler";
    }
}

SPF_diagnostik_t*
spf_diagnostik(BIS_speicher_t* speicher)
{
    SPF_diagnostik_t* erg = speicher->Anfordern(speicher, sizeof(SPF_diagnostik_t));
    if (erg == NULL)
    {
        return NULL;
    }

    erg->meldungen = bis_feld_zgr(speicher, sizeof(SPF_meldung_t));
    return erg;
}

SPF_meldung_t*
spf_meldung(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_fehler_t* fehler)
{
    SPF_meldung_t* erg = speicher->Anfordern(speicher, sizeof(SPF_meldung_t));
    if (erg == NULL)
    {
        return NULL;
    }

    erg->spanne = spanne;
    erg->fehler = fehler;
    erg->korrektur = NULL;

    return erg;
}

SPF_korrektur_t*
spf_diagnostik_korrektur(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, g32 art)
{
    if (speicher == NULL || diagnostik == NULL || bis_feld_anzahl(diagnostik->meldungen) < 1)
    {
        return NULL;
    }
    SPF_meldung_t* meldung = bis_feld_zgr_element(
        diagnostik->meldungen, bis_feld_anzahl(diagnostik->meldungen) - 1);
    SPF_korrektur_t* erg = speicher->Anfordern(speicher, sizeof(SPF_korrektur_t));
    if (meldung == NULL || erg == NULL)
    {
        return NULL;
    }
    *erg = (SPF_korrektur_t){ .art = art };
    meldung->korrektur = erg;
    return erg;
}

w32
spf_diagnostik_hat_meldungen(SPF_diagnostik_t diagnostik)
{
    return bis_feld_anzahl(diagnostik.meldungen) > 0;
}

w32
spf_diagnostik_hat_abbruchgrund(SPF_diagnostik_t diagnostik)
{
    g32 anzahl = bis_feld_anzahl(diagnostik.meldungen);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(diagnostik.meldungen, i);
        if (m != NULL && m->fehler != NULL && m->fehler->schwere != SPF_DIAGNOSTIK_SCHWERE_WARNUNG)
        {
            return true;
        }
    }
    return false;
}

w32
spf_diagnostik_hat_fehler(SPF_diagnostik_t diagnostik)
{
    g32 anzahl = bis_feld_anzahl(diagnostik.meldungen);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(diagnostik.meldungen, i);
        if (m != NULL && m->fehler != NULL && m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_FEHLER)
        {
            return true;
        }
    }
    return false;
}

void
spf_diagnostik_melden_warnung(
    BIS_speicher_t* speicher,
    SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne,
    BIS_text_t nachricht,
    g32 kennung)
{
    if (speicher == NULL || diagnostik == NULL)
    {
        return;
    }

    SPF_fehler_t* warnung = spf_fehler_mit_schwere(
        speicher,
        nachricht,
        kennung,
        SPF_DIAGNOSTIK_SCHWERE_WARNUNG);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, warnung);
}

void
spf_diagnostik_melden_warnung_einmal(
    BIS_speicher_t* speicher,
    SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne,
    BIS_text_t nachricht,
    g32 kennung)
{
    if (speicher == NULL || diagnostik == NULL)
    {
        return;
    }
    for (g32 i = 0; i < bis_feld_anzahl(diagnostik->meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(diagnostik->meldungen, i);
        if (m->fehler != NULL && m->fehler->kennung == kennung && m->spanne.von.versatz == spanne.von.versatz &&
            bis_text_ist_gleich(spf_stelle_datei(&m->spanne.von), spf_stelle_datei(&spanne.von)))
        {
            return;
        }
    }
    spf_diagnostik_melden_warnung(speicher, diagnostik, spanne, nachricht, kennung);
}

w32
spf_diagnostik_hat_meldung(SPF_diagnostik_t diagnostik, g32 kennung)
{
    if (!spf_diagnostik_hat_meldungen(diagnostik))
    {
        return false;
    }

    for (g32 i = 0; i < bis_feld_anzahl(diagnostik.meldungen); ++i)
    {
        SPF_meldung_t* meldung = bis_feld_zgr_element(diagnostik.meldungen, i);
        if (meldung != NULL && meldung->fehler != NULL && meldung->fehler->kennung == kennung)
        {
            return true;
        }
    }
    return false;
}

void
spf_diagnostik_melden(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_meldung_t* meldung)
{
    if (speicher == NULL || diagnostik == NULL || meldung == NULL)
    {
        return;
    }
    bis_feld_zgr_hinzufügen(speicher, &diagnostik->meldungen, meldung);
}

void
spf_diagnostik_übernehmen(BIS_speicher_t* speicher, SPF_diagnostik_t* ziel, SPF_diagnostik_t* quelle)
{
    if (speicher == NULL || ziel == NULL || quelle == NULL || ziel == quelle)
    {
        return;
    }

    g32 anzahl = bis_feld_anzahl(quelle->meldungen);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SPF_meldung_t* meldung = bis_feld_zgr_element(quelle->meldungen, i);
        if (meldung != NULL)
        {
            bis_feld_zgr_hinzufügen(speicher, &ziel->meldungen, meldung);
        }
    }
}

void
spf_diagnostik_melden_fehler(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, SPF_fehler_t* fehler)
{
    if (speicher == NULL || diagnostik == NULL || fehler == NULL)
    {
        return;
    }
    SPF_meldung_t* meldung = spf_meldung(speicher, spanne, fehler);
    bis_feld_zgr_hinzufügen(speicher, &diagnostik->meldungen, meldung);
}

void
spf_diagnostik_melden_fehler_ungültiger_ausdruck(BIS_speicher_t* speicher,
    SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SYN_knoten_t* ausdruck)
{
    (void)ausdruck;
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Ungültiger Ausdruck."), SPF_FEHLER_KENNUNG_UNGÜLTIGER_AUSDRUCK);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_hauptmethode_fehlt(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, BIS_text_t name)
{
    BIS_text_t text = (name.daten != NULL && name.größe > 0)
        ? spf_diagnostik_formatieren(speicher, "Die Hauptmethode '%.*s' muss im Programm vorhanden sein.", (int)name.größe, name.daten)
        : bis_text("Die Hauptmethode muss im Programm vorhanden sein.");
    SPF_fehler_t* fehler = spf_fehler(speicher, text, SPF_FEHLER_KENNUNG_HAUPTMETHODE_FEHLT);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spf_spanne(), fehler);
}

void
spf_diagnostik_melden_fehler_kreis(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t text)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, text, SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    spf_diagnostik_melden_fehler_kreis(speicher, diagnostik, spanne, bis_text("Zirkuläre Abhängigkeit erkannt."));
}

void
spf_diagnostik_melden_fehler_datentyp_ermitteln(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Datentyp konnte nicht ermittelt oder abgeleitet werden."), SPF_FEHLER_KENNUNG_DATENTYP_ERMITTELN);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_rückgabe_fehlt(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Nicht alle Codepfade geben einen Wert zurück."), SPF_FEHLER_KENNUNG_RÜCKGABE_FEHLT);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(BIS_speicher_t* speicher,
    SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne,
    BIS_text_t name)
{
    BIS_text_t text = (name.daten != NULL && name.größe > 0)
        ? spf_diagnostik_formatieren(speicher, "Eigenschaft '%.*s' ist bereits vorhanden.", (int)name.größe, name.daten)
        : bis_text("Eigenschaft bereits vorhanden.");
    SPF_fehler_t* fehler = spf_fehler(speicher, text, SPF_FEHLER_KENNUNG_EIGENSCHAFT_VORHANDEN);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_kompositum_ohne_schablone(BIS_speicher_t* speicher,
    SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne,
    struct SEM_datentyp_t* datentyp,
    struct SYN_knoten_t* muster)
{
    (void)datentyp;
    (void)muster;
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Kompositum-Ausdruck kann nur bei einer Schablone angewendet werden."), SPF_FEHLER_KENNUNG_KOMPOSITUM_OHNE_SCHABLONE);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(BIS_speicher_t* speicher,
    SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne,
    struct SEM_symbol_t* schablone,
    BIS_text_t eigenschaft)
{
    BIS_text_t text = (eigenschaft.daten != NULL && eigenschaft.größe > 0)
        ? spf_diagnostik_formatieren(speicher, "Eigenschaft '%.*s' wurde in der Schablone nicht gefunden.", (int)eigenschaft.größe, eigenschaft.daten)
        : bis_text("Eigenschaft konnte in der Schablone nicht gefunden werden.");
    SPF_fehler_t* fehler = spf_fehler(speicher, text, SPF_FEHLER_KENNUNG_EIGENSCHAFT_NICHT_GEFUNDEN);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);

    if (schablone != NULL && schablone->zone != NULL)
    {
        SPF_korrektur_t* k = spf_diagnostik_korrektur(speicher, diagnostik, SPF_KORREKTUR_NAME);
        if (k != NULL)
        {
            k->name = eigenschaft;
            k->zone = schablone->zone;
            k->datentyp = schablone->datentyp;
            k->nur_zone = true;
        }
    }
}

void
spf_diagnostik_melden_fehler_unbekannter_datentyp(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t name)
{
    BIS_text_t text = (name.daten != NULL && name.größe > 0)
        ? spf_diagnostik_formatieren(speicher, "Unbekannter Datentyp '%.*s'.", (int)name.größe, name.daten)
        : bis_text("Unbekannter Datentyp.");
    SPF_fehler_t* fehler = spf_fehler(speicher, text, SPF_FEHLER_KENNUNG_UNBEKANNTER_DATENTYP);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Arithmetischen Operanden erwartet."), SPF_FEHLER_KENNUNG_ARITHMETISCHEN_DATENTYP_ERWARTET);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_unbekannte_marke(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t name)
{
    BIS_text_t text = spf_diagnostik_formatieren(speicher, "Unbekannte Sprungmarke '%.*s'; eine Marke wird als <name>. in derselben Routine deklariert.", (int)name.größe, name.daten);
    SPF_fehler_t* fehler = spf_fehler(speicher, text, SPF_FEHLER_KENNUNG_UNBEKANNTE_MARKE);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_sicht_aus_liste(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Eine Sicht ([]T) kann nicht aus einer Elementliste gebildet werden; verwende ein Feld oder { daten = ..., länge = ... }."), SPF_FEHLER_KENNUNG_SICHT_AUS_LISTE);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_benamte_eigenschaft(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Benamte Eigenschaften können nur mit Schablonen verwendet werden."), SPF_FEHLER_KENNUNG_BENAMTE_EIGENSCHAFT);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_alle_benamt(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Wenn eine Eigenschaft benamt wird, müssen alle Eigenschaften benamt werden."), SPF_FEHLER_KENNUNG_ALLE_BENAMT);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_ungültiger_bereich_anweisung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Kein gültiger Bereich für diese Anweisung."), SPF_FEHLER_KENNUNG_UNGÜLTIGER_BEREICH_ANWEISUNG);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_ausdruck_konnte_nicht_aufgelöst_werden(
    BIS_speicher_t* speicher,
    SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne,
    struct SYN_knoten_t* ausdruck)
{
    (void)ausdruck;
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Ausdruck konnte nicht aufgelöst werden."), SPF_FEHLER_KENNUNG_AUSDRUCK_NICHT_AUFGELÖST);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_glied_erwartet(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, g32 erwartet, struct SPF_glied_t* glied)
{
    const char* erw_name = spf_glied_art_name(erwartet);
    BIS_text_t text = glied != NULL
        ? spf_diagnostik_formatieren(speicher, "Glied '%s' erwartet, aber '%s' erhalten.", erw_name, spf_glied_art_name(glied->art))
        : spf_diagnostik_formatieren(speicher, "Glied '%s' erwartet.", erw_name);
    SPF_fehler_t* fehler = spf_fehler(speicher, text, SPF_FEHLER_KENNUNG_GLIED_ERWARTET);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_ausdruck_erwartet(
    BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SPF_glied_t* glied)
{
    BIS_text_t text = glied != NULL
        ? spf_diagnostik_formatieren(speicher, "Ausdruck erwartet, aber '%s' erhalten.", spf_glied_art_name(glied->art))
        : bis_text("Ausdruck erwartet.");
    SPF_fehler_t* fehler = spf_fehler(speicher, text, SPF_FEHLER_KENNUNG_UNGÜLTIGER_AUSDRUCK);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, BIS_text_t bezeichner)
{
    BIS_text_t text = (bezeichner.daten != NULL && bezeichner.größe > 0)
        ? spf_diagnostik_formatieren(speicher, "Bezeichner '%.*s' ist bereits vorhanden.", (int)bezeichner.größe, bezeichner.daten)
        : bis_text("Bezeichner bereits vorhanden.");
    SPF_fehler_t* fehler = spf_fehler(speicher, text, SPF_FEHLER_KENNUNG_BEZEICHNER_BEREITS_VORHANDEN);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

static BIS_text_t sem_typ_kurzname(BIS_speicher_t* speicher, SEM_datentyp_t* dt); // spf/semantik_generik.c

void
spf_diagnostik_melden_fehler_datentypen_inkompatibel(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, struct SEM_datentyp_t* dt1, struct SEM_datentyp_t* dt2)
{
    BIS_text_t text = bis_text("Datentypen sind nicht kompatibel.");
    if (dt1 != NULL && dt1->art == SPF_DATENTYP_ART_BOOL && sem_datentyp_ist_maske(dt2))
    {
        text = bis_text("Eine Maske ist kein Bool, sie hat einen Wahrheitswert je Bahn: »JedeWahr()« oder »EineWahr()« fragt sie ab.");
    }
    else if (dt2 != NULL && sem_datentyp_ist_bündel(dt1) && sem_datentyp_ist_arithmetisch(dt2))
    {
        text = bis_text("Eine Zahl verteilt sich nur in einem Operator auf alle Bahnen, sonst mit »Alle«: 'D32x4/Alle(2,5)'.");
    }
    else if (dt1 != NULL && dt2 != NULL && sem_datentyp_ist_dyn_zeiger(dt1) && dt1->zeiger.basis->dyn.vertrag != NULL &&
        dt2->art == SPF_DATENTYP_ART_ZEIGER && dt2->zeiger.basis != NULL &&
        dt2->zeiger.basis->art == SPF_DATENTYP_ART_SCHABLONE)
    {
        BIS_feld_t felder = dt2->zeiger.basis->schablone.eigenschaften;
        g32 basen = 0;
        for (g32 i = 0; i < bis_feld_anzahl(felder); ++i)
        {
            const SEM_datentyp_schablone_eigenschaft_t* feld = bis_feld_zgr_element(felder, i);
            basen += feld->ist_eingebettet ? 1 : 0;
        }
        if (basen > 1)
        {
            BIS_text_t t = sem_typ_kurzname(speicher, dt2->zeiger.basis);
            BIS_text_t v = sem_typ_kurzname(speicher, dt1->zeiger.basis->dyn.vertrag);
            text = spf_diagnostik_formatieren(speicher, "»%.*s« passt nicht hinter »*dyn %.*s«. Erfüllen mehrere "
                "eingebettete Schablonen diesen Vertrag oder einen seiner Oberverträge, braucht es dafür ein eigenes 'impl'.",
                (int)t.größe, (const char*)t.daten, (int)v.größe, (const char*)v.daten);
        }
    }
    SPF_fehler_t* fehler = spf_fehler(speicher, text, SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_unbekannte_deklaration(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, struct SYN_knoten_t* deklaration)
{
    (void)deklaration;
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Unbekannte Deklaration."), SPF_FEHLER_KENNUNG_UNBEKANNTE_DEKLARATION);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_unbekannter_ausdruck(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, struct SYN_knoten_t* ausdruck)
{
    (void)ausdruck;
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Unbekannter Ausdruck."), SPF_FEHLER_KENNUNG_UNBEKANNTER_AUSDRUCK);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_unbekannte_spezifizierung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, struct SYN_knoten_t* spezifizierung)
{
    (void)spezifizierung;
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Unbekannte Spezifizierung."), SPF_FEHLER_KENNUNG_UNBEKANNTE_SPEZIFIZIERUNG);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_unbekannte_anweisung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, struct SYN_knoten_t* anweisung)
{
    (void)anweisung;
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Unbekannte Anweisung."), SPF_FEHLER_KENNUNG_UNBEKANNTE_ANWEISUNG);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_unbekannter_bezeichner(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t bezeichner)
{
    BIS_text_t text = (bezeichner.daten != NULL && bezeichner.größe > 0)
        ? spf_diagnostik_formatieren(speicher, "Unbekannter Bezeichner '%.*s'.", (int)bezeichner.größe, bezeichner.daten)
        : bis_text("Unbekannter Bezeichner.");
    SPF_fehler_t* fehler = spf_fehler(speicher, text, SPF_FEHLER_KENNUNG_UNBEKANNTER_BEZEICHNER);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_datei_einlesen(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, BIS_text_t dateiname)
{
    BIS_text_t text = (dateiname.daten != NULL && dateiname.größe > 0)
        ? spf_diagnostik_formatieren(speicher, "Datei '%.*s' konnte nicht eingelesen werden.", (int)dateiname.größe, dateiname.daten)
        : bis_text("Datei konnte nicht eingelesen werden.");
    SPF_fehler_t* fehler = spf_fehler(speicher, text, SPF_FEHLER_KENNUNG_DATEI_EINLESEN);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spf_spanne(), fehler);
}

void
spf_diagnostik_melden_fehler_bezeichner_erwartet(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Gültigen Bezeichner erwartet."), SPF_FEHLER_KENNUNG_BEZEICHNER_ERWARTET);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_nicht_benamte_eigenschaft_im_anonymen_kompositum(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Unbenamte Eigenschaft im anonymen Kompositum-Ausdruck nicht erlaubt."), SPF_FEHLER_KENNUNG_NICHT_BENAMTE_EIGENSCHAFT_IM_ANONYMEN_KOMPOSITUM);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_weiche_nicht_erschöpfend(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t detail)
{
    BIS_text_t text = (detail.daten != NULL && detail.größe > 0)
        ? spf_diagnostik_formatieren(speicher, "Weiche ist nicht erschöpfend: %.*s.", (int)detail.größe, detail.daten)
        : bis_text("Weiche ist nicht erschöpfend (unbehandelte Fälle).");
    SPF_fehler_t* fehler = spf_fehler(speicher, text, SPF_FEHLER_KENNUNG_WEICHE_NICHT_ERSCHÖPFEND);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_muster_oder_bindung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t name)
{
    BIS_text_t text = (name.daten != NULL && name.größe > 0)
        ? spf_diagnostik_formatieren(speicher, "Alle Zweige eines ∨-Musters müssen dieselben Bindungen mit kompatiblen Typen enthalten ('%.*s').", (int)name.größe, name.daten)
        : bis_text("Alle Zweige eines ∨-Musters müssen dieselben Bindungen mit kompatiblen Typen enthalten.");
    SPF_fehler_t* fehler = spf_fehler(speicher, text, SPF_FEHLER_KENNUNG_MUSTER_ODER_BINDUNG);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_variante(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, nachricht, SPF_FEHLER_KENNUNG_VARIANTE_FEHLER);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_vertrag(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, nachricht, SPF_FEHLER_KENNUNG_VERTRAG_FEHLER);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_generik(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, nachricht, SPF_FEHLER_KENNUNG_GENERIK_FEHLER);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_speicher_sicherheit(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, nachricht, SPF_FEHLER_KENNUNG_SPEICHER_SICHERHEIT);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_feldstandard(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher,
        bis_text("Ein Feldstandard muss zur Erstellungszeit feststehen: Literal, daraus zusammengesetzter Wert oder '#!'."),
        SPF_FEHLER_KENNUNG_FELDSTANDARD);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_mit(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, nachricht, SPF_FEHLER_KENNUNG_MIT_FEHLER);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_variadisch(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, nachricht, SPF_FEHLER_KENNUNG_VARIADISCH_FEHLER);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_fremd(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, nachricht, SPF_FEHLER_KENNUNG_FREMD_FEHLER);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_argumentzahl(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, nachricht, SPF_FEHLER_KENNUNG_ARGUMENTZAHL);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_kein_wert(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, nachricht, SPF_FEHLER_KENNUNG_KEIN_WERT);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_nicht_aufrufbar(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, nachricht, SPF_FEHLER_KENNUNG_NICHT_AUFRUFBAR);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_routinenwert(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, nachricht, SPF_FEHLER_KENNUNG_ROUTINENWERT_FEHLER);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_mehrfachbindung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, nachricht, SPF_FEHLER_KENNUNG_MEHRFACHBINDUNG);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_comptime_ergebnis(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, nachricht, SPF_FEHLER_KENNUNG_COMPTIME_ERGEBNIS_FEHLER);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_meldungen_löschen(SPF_diagnostik_t* diagnostik)
{
    if (diagnostik == NULL)
    {
        return;
    }
    bis_feld_leeren(&diagnostik->meldungen);
}

static int
spf_diagnostik_meldung_vergleichen(const SPF_meldung_t* a, const SPF_meldung_t* b)
{
    const char* da = spf_stelle_datei(&a->spanne.von).daten != NULL ? spf_stelle_datei(&a->spanne.von).daten : "";
    const char* db = spf_stelle_datei(&b->spanne.von).daten != NULL ? spf_stelle_datei(&b->spanne.von).daten : "";
    int cmp = strcmp(da, db);
    if (cmp != 0)
    {
        return cmp;
    }

    if (a->spanne.von.versatz != b->spanne.von.versatz)
    {
        return a->spanne.von.versatz < b->spanne.von.versatz ? -1 : 1;
    }

    g32 ka = a->fehler != NULL ? a->fehler->kennung : 0;
    g32 kb = b->fehler != NULL ? b->fehler->kennung : 0;
    if (ka != kb)
    {
        return ka < kb ? -1 : 1;
    }

    return 0;
}

void
spf_diagnostik_sortieren(SPF_diagnostik_t* diagnostik)
{
    if (diagnostik == NULL)
    {
        return;
    }

    g32 n = bis_feld_anzahl(diagnostik->meldungen);
    // Stabiler Insertion-Sort (optimal fuer typische Diagnosezahlen & deterministisch)
    for (g32 i = 1; i < n; ++i)
    {
        SPF_meldung_t schlüssel = *(SPF_meldung_t*)bis_feld_zgr_element(diagnostik->meldungen, i);
        g32 j = i - 1;
        while (j >= 0)
        {
            SPF_meldung_t* aktuell = (SPF_meldung_t*)bis_feld_zgr_element(diagnostik->meldungen, j);
            if (spf_diagnostik_meldung_vergleichen(aktuell, &schlüssel) <= 0)
            {
                break;
            }
            SPF_meldung_t* ziel = (SPF_meldung_t*)bis_feld_zgr_element(diagnostik->meldungen, j + 1);
            *ziel = *aktuell;
            j -= 1;
        }
        SPF_meldung_t* einsatz = (SPF_meldung_t*)bis_feld_zgr_element(diagnostik->meldungen, j + 1);
        *einsatz = schlüssel;
    }
}

void
spf_diagnostik_meldung_ausgeben(SPF_meldung_t m, FILE* ausgabe)
{
    if (ausgabe == NULL)
    {
        return;
    }

    SPF_quelle_position_t pos = {0};
    w32 hat_quelle = (spf_stelle_text(&m.spanne.von).daten != NULL && spf_stelle_text(&m.spanne.von).größe > 0);
    if (hat_quelle)
    {
        pos = spf_quelle_position_aus_text(spf_stelle_text(&m.spanne.von), m.spanne.von.versatz);
    }

    if (spf_stelle_datei(&m.spanne.von).daten != NULL)
    {
        spf_diagnostik_datei_verknüpfung_ausgeben(spf_stelle_datei(&m.spanne.von).daten, m.spanne.von.versatz, ausgabe);
        if (hat_quelle)
        {
            fprintf(ausgabe, ":%d:%d", pos.zeile, pos.spalte_utf8);
        }
    }

    g32 kennung = m.fehler != NULL ? m.fehler->kennung : 0;
    const char* schwere = m.fehler != NULL ? spf_diagnostik_schwere_name(m.fehler->schwere) : "fehler";
    const char* text = (m.fehler != NULL && m.fehler->text.daten != NULL)
        ? m.fehler->text.daten
        : "unbekannter fehler";

    fprintf(ausgabe, " [E%04d] %s: %s\n", kennung, schwere, text);

    if (hat_quelle && pos.zeilen_ende_byte >= pos.zeilen_anfang_byte)
    {
        g32 zeilen_länge = pos.zeilen_ende_byte - pos.zeilen_anfang_byte;
        fprintf(ausgabe, "  %4d | %.*s\n",
            pos.zeile,
            zeilen_länge,
            spf_stelle_text(&m.spanne.von).daten + pos.zeilen_anfang_byte);

        fprintf(ausgabe, "       | ");
        for (g32 s = 1; s < pos.spalte_utf8; ++s)
        {
            fputc(' ', ausgabe);
        }

        g32 markierung_länge = 1;
        if (m.spanne.länge > 0)
        {
            g32 rest_zeile = pos.zeilen_ende_byte - m.spanne.von.versatz;
            g32 begrenzt = m.spanne.länge < rest_zeile ? m.spanne.länge : rest_zeile;
            if (begrenzt > 0)
            {
                BIS_text_t mark_slice = {
                    .daten = spf_stelle_text(&m.spanne.von).daten + m.spanne.von.versatz,
                    .größe = begrenzt,
                    .länge = 0,
                };
                g64 cp_anzahl = bis_text_länge(mark_slice);
                if (cp_anzahl > 0)
                {
                    markierung_länge = (g32)cp_anzahl;
                }
            }
        }

        for (g32 c = 0; c < markierung_länge; ++c)
        {
            fputc('^', ausgabe);
        }
        fputc('\n', ausgabe);
    }

    // Bei tiefer Schachtelung genügen die inneren
    const SPF_spanne_t* eingefügt = spf_stelle_eingefügt(&m.spanne.von);
    for (g32 i = 0; eingefügt != NULL && i < 4; ++i)
    {
        SPF_quelle_position_t ort = spf_quelle_position_aus_text(spf_stelle_text(&eingefügt->von), eingefügt->von.versatz);
        fprintf(ausgabe, "       = eingefügt von ");
        spf_diagnostik_datei_verknüpfung_ausgeben(spf_stelle_datei(&eingefügt->von).daten, eingefügt->von.versatz, ausgabe);
        fprintf(ausgabe, ":%d:%d\n", ort.zeile, ort.spalte_utf8);
        eingefügt = spf_stelle_eingefügt(&eingefügt->von);
    }
}

void
spf_diagnostik_datei_verknüpfung_ausgeben(char* dateiname, g32 versatz, FILE* ausgabe)
{
    if (dateiname == NULL || ausgabe == NULL)
    {
        return;
    }

    char pfad[1024];
    if (!bis_bs_hat_verknüpfungen() || !bis_bs_vollständiger_pfad(dateiname, pfad, (g64)sizeof(pfad)))
    {
        fprintf(ausgabe, "%s", dateiname);
        return;
    }

    // Konvertiere Backslashes zu Forward Slashes
    for (char* p = pfad; *p; p++)
    {
        if (*p == '\\') *p = '/';
    }

    // Erstelle den file://-URL mit Byte-Offset
    // Format: file:///path/to/file#byte=N
    fprintf(ausgabe, "%sfile://%s#byte=%d%s%s%s",
           ANSI_HYPERLINK_START,
           pfad,
           versatz,
           ANSI_HYPERLINK_MID,
           dateiname,
           ANSI_HYPERLINK_END);
}
