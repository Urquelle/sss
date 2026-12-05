#include "spf/diagnostik.h"
#include "bis/feld.h"

#include <stdlib.h>

// Escape-Sequenzen für verschiedene Terminal-Typen
#define ANSI_HYPERLINK_START "\x1b]8;;"
#define ANSI_HYPERLINK_END "\x1b]8;;\a"
#define ANSI_HYPERLINK_MID "\a"

SPF_diagnostik_t*
spf_diagnostik(BIS_speicher_t* speicher)
{
    SPF_diagnostik_t* erg = speicher->Anfordern(speicher, sizeof(SPF_diagnostik_t));
    erg->meldungen = bis_feld_zgr(speicher, sizeof(SPF_meldung_t));
    return erg;
}

SPF_meldung_t*
spf_meldung(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_fehler_t* fehler)
{
    SPF_meldung_t* erg = speicher->Anfordern(speicher, sizeof(SPF_meldung_t));

    erg->spanne = spanne;
    erg->fehler = fehler;

    return erg;
}

w32
spf_diagnostik_hat_meldungen(SPF_diagnostik_t diagnostik)
{
    w32 erg = bis_feld_anzahl(diagnostik.meldungen) > 0;
    return erg;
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
        if (meldung->fehler && meldung->fehler->kennung == kennung)
        {
            return true;
        }
    }
    return false;
}

void
spf_diagnostik_melden(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_meldung_t *meldung)
{
    bis_feld_zgr_hinzufügen(speicher, &diagnostik->meldungen, meldung);
}

void
spf_diagnostik_melden_fehler(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, SPF_fehler_t* fehler)
{
    SPF_meldung_t* meldung = spf_meldung(speicher, spanne, fehler);
    bis_feld_zgr_hinzufügen(speicher, &diagnostik->meldungen, meldung);
}

void
spf_diagnostik_melden_fehler_ungültiger_ausdruck(BIS_speicher_t* speicher,
    SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SYN_knoten_t* ausdruck)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("ungültiger ausdruck"), SPF_FEHLER_KENNUNG_UNGÜLTIGER_AUSDRUCK);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_hauptmethode_fehlt(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, BIS_text_t name)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Die Hauptmethode muss im Programm vorhanden sein."), SPF_FEHLER_KENNUNG_HAUPTMETHODE_FEHLT);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spf_spanne(), fehler);
}

void
spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Zirkuläre Abhängigkeit"), SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_datentyp_ermitteln(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("datentyp konnte nicht ermittelt oder abgeleitet werden."), SPF_FEHLER_KENNUNG_DATENTYP_ERMITTELN);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_rückgabe_fehlt(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("nicht alle codepfade geben einen wert zurück."), SPF_FEHLER_KENNUNG_RÜCKGABE_FEHLT);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(BIS_speicher_t* speicher,
    SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne,
    BIS_text_t name)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("eigenschaft bereits vorhanden."), SPF_FEHLER_KENNUNG_EIGENSCHAFT_VORHANDEN);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_kompositum_ohne_schablone(BIS_speicher_t* speicher,
    SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne,
    struct SEM_datentyp_t* datentyp,
    struct SYN_knoten_t* muster)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("kompositum ausdruck kann nur bei einer schablone angewendet werden"), SPF_FEHLER_KENNUNG_KOMPOSITUM_OHNE_SCHABLONE);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(BIS_speicher_t* speicher,
    SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne,
    struct SEM_symbol_t* schablone,
    BIS_text_t eigenschaft)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("eigenschaft konnte in der schablone nicht gefunden werden."), SPF_FEHLER_KENNUNG_EIGENSCHAFT_NICHT_GEFUNDEN);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_unbekannter_datentyp(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t name)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Kein bekannter Datentyp."), SPF_FEHLER_KENNUNG_UNBEKANNTER_DATENTYP);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("arithmetischen operanden erwartet"), SPF_FEHLER_KENNUNG_ARITHMETISCHEN_DATENTYP_ERWARTET);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_benamte_eigenschaft(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("benamte eigenschaften können nur mit schablonen verwendet werden"), SPF_FEHLER_KENNUNG_BENAMTE_EIGENSCHAFT);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_alle_benamt(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("wenn eine eigenschaft benamt wird, müssen alle eigenschaften benamt werden."), SPF_FEHLER_KENNUNG_ALLE_BENAMT);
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
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Ausdruck konnte nicht aufgelöst werden."), SPF_FEHLER_KENNUNG_AUSDRUCK_NICHT_AUFGELÖST);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_glied_erwartet(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, g32 erwartet, struct SPF_glied_t* glied)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("glied erwartet"), SPF_FEHLER_KENNUNG_GLIED_ERWARTET); \
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, BIS_text_t bezeichner)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("bezeichner bereits vorhanden."), SPF_FEHLER_KENNUNG_BEZEICHNER_BEREITS_VORHANDEN);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_datentypen_inkompatibel(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, struct SEM_datentyp_t* dt1, struct SEM_datentyp_t* dt2)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("datentypen sind nicht kompatibel."), SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_unbekannte_deklaration(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, struct SYN_knoten_t* deklaration)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("unbekannte deklaration."), SPF_FEHLER_KENNUNG_UNBEKANNTE_DEKLARATION);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_unbekannter_ausdruck(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, struct SYN_knoten_t* ausdruck)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("unbekannter ausdruck."), SPF_FEHLER_KENNUNG_UNBEKANNTER_AUSDRUCK);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_unbekannte_spezifizierung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, struct SYN_knoten_t* spezifizierung)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("unbekannte spezifizierung."), SPF_FEHLER_KENNUNG_UNBEKANNTE_SPEZIFIZIERUNG);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_unbekannte_anweisung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, struct SYN_knoten_t* anweisung)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("unbekannte anweisung."), SPF_FEHLER_KENNUNG_UNBEKANNTE_ANWEISUNG);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_unbekannter_bezeichner(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t bezeichner)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("unbekannter bezeichner."), SPF_FEHLER_KENNUNG_UNBEKANNTER_BEZEICHNER);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_datei_einlesen(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, BIS_text_t dateiname)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("datei konnte nicht eingelesen werden"), SPF_FEHLER_KENNUNG_DATEI_EINLESEN);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spf_spanne(), fehler);
}

void
spf_diagnostik_melden_fehler_bezeichner_erwartet(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("gültigen Bezeichner erwartet."), SPF_FEHLER_KENNUNG_BEZEICHNER_ERWARTET);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_nicht_benamte_eigenschaft_im_anonymen_kompositum(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("unbenamte eigenschaft im anonymen kompositum ausdruck nicht erlaubt"), SPF_FEHLER_KENNUNG_NICHT_BENAMTE_EIGENSCHAFT_IM_ANONYMEN_KOMPOSITUM);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_meldungen_löschen(SPF_diagnostik_t *diagnostik)
{
    bis_feld_leeren(&diagnostik->meldungen);
}

void
spf_diagnostik_meldung_ausgeben(SPF_meldung_t m, FILE *ausgabe)
{
    if (m.spanne.von.quelldatei.daten != NULL)
    {
        spf_diagnostik_datei_verknüpfung_ausgeben(m.spanne.von.quelldatei.daten, m.spanne.von.versatz, ausgabe);
    }
    const char* text = (m.fehler != NULL && m.fehler->text.daten != NULL)
        ? m.fehler->text.daten
        : "unbekannter fehler";
    fprintf(ausgabe, " fehler: %s\n", text);
    if (!spf_spanne_ist_leer(m.spanne))
    {
        fprintf(ausgabe, "\t");
        spf_spanne_ausgeben(m.spanne, ausgabe);
        fprintf(ausgabe, "\n");
    }
}

void
spf_diagnostik_datei_verknüpfung_ausgeben(char* dateiname, g32 versatz, FILE *ausgabe)
{
    if (dateiname == NULL)
    {
        return;
    }

    char pfad[1024];
    if (_fullpath(pfad, dateiname, sizeof(pfad)) == NULL)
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

