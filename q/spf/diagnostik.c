#include "spf/diagnostik.h"
#include "bis/feld.h"

#include <stdlib.h>

// Escape-Sequenzen für verschiedene Terminal-Typen
#define ANSI_HYPERLINK_START "\x1b]8;;"
#define ANSI_HYPERLINK_END "\x1b]8;;\a"
#define ANSI_HYPERLINK_MID "\a"

SPF_diagnostik_t
spf_diagnostik(BIS_speicher_t* speicher)
{
    SPF_diagnostik_t erg = {};

    erg.meldungen = bis_feld_zgr(speicher, sizeof(SPF_meldung_t));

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
    SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SPF_syn_knoten_t* ausdruck)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("ungültiger ausdruck"));
    bis_feld_zgr_hinzufügen(speicher, &diagnostik->meldungen, fehler);
}

void
spf_diagnostik_melden_fehler_bezeichner(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, BIS_text_t bezeichner)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("bezeichner bereits vorhanden."));
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_datentypen_inkompatibel(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, struct SPF_sem_datentyp_t* dt1, struct SPF_sem_datentyp_t* dt2)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("datentypen sind nicht kompatibel."));
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_unbekannte_deklaration(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, struct SPF_syn_knoten_t* deklaration)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("unbekannte deklaration."));
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_unbekannter_ausdruck(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, struct SPF_syn_knoten_t* ausdruck)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("unbekannter ausdruck."));
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_unbekannte_spezifizierung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, struct SPF_syn_knoten_t* spezifizierung)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("unbekannte spezifizierung."));
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne, fehler);
}

void
spf_diagnostik_melden_fehler_unbekannte_anweisung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik,
    SPF_spanne_t spanne, struct SPF_syn_knoten_t* anweisung)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("unbekannte anweisung."));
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
    spf_diagnostik_datei_verknüpfung_ausgeben(m.spanne.von.quelldatei.daten, m.spanne.von.versatz, ausgabe);
    fprintf(ausgabe, " fehler: %s\n\t", m.fehler->text.daten);
    spf_spanne_ausgeben(m.spanne, ausgabe);
}

void
spf_diagnostik_datei_verknüpfung_ausgeben(char* dateiname, g32 versatz, FILE *ausgabe)
{
    char pfad[1024];
    _fullpath(pfad, dateiname, sizeof(pfad));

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

