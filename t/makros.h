#ifndef __MAKROS_H__
#define __MAKROS_H__

#include "bis/text.h"

#include <stdio.h>
#include <string.h>

#define ANSI_GRÜN   "\x1b[32m"
#define ANSI_ROT    "\x1b[31m"
#define ANSI_RESET  "\x1b[0m"

static char qs_letzte_meldung[1024];

// Was eine Prüfung neben sich verträgt (t/verteiler.c)
typedef enum QS_anspruch_e
{
    QS_ANSPRUCH_NORMAL = 0,
    QS_ANSPRUCH_MITTEL = 1,     // um 1 GiB Speicher
    QS_ANSPRUCH_GROẞ = 2,       // um 3 GiB Speicher; mit MITTEL zusammen die Summe
    QS_ANSPRUCH_BILDSCHIRM = 4, // Fenster, Zwischenablage oder Grafikgerät: nie zwei zugleich
} QS_anspruch_e;

// Welche Prüfungen dieser Prozess ausführt; gesetzt in t/verteiler.c
#define QS_TEXT_TRENNER '\x1f'
typedef struct QS_auswahl_t QS_auswahl_t;
struct QS_auswahl_t
{
    int nummer;           // laufende Nummer der nächsten Prüfung im Abschnitt, ab 0
    int nur_nummer;       // -1: alle
    const char* nur_text; // NULL: alle, sonst nur Namen, die einen der Texte enthalten (getrennt mit QS_TEXT_TRENNER)
    int anspruch;         // QS_anspruch_e (kombinierbar) der gerade gemeldeten Prüfung
    // Wenn gesetzt, wird nichts ausgeführt, sondern jede gewählte Prüfung gemeldet
    void (*Auflisten)(void* kontext, const char* name, int nummer, int anspruch);
    void* kontext;
};

static QS_auswahl_t qs_auswahl = { .nur_nummer = -1 };

// Enthält `name` einen der Texte? `texte` NULL: ja
static inline int
qs_enthält_einen(const char* name, const char* texte)
{
    if (texte == NULL)
    {
        return 1;
    }
    size_t länge = strlen(name);
    for (;;)
    {
        size_t n = strcspn(texte, (const char[]){ QS_TEXT_TRENNER, '\0' });
        for (size_t i = 0; i + n <= länge; ++i)
        {
            if (memcmp(name + i, texte, n) == 0)
            {
                return 1;
            }
        }
        if (texte[n] == '\0')
        {
            return 0;
        }
        texte += n + 1;
    }
}

static inline int
qs_prüfung_gewählt(const char* name)
{
    int nummer = qs_auswahl.nummer++;
    if ((qs_auswahl.nur_nummer >= 0 && nummer != qs_auswahl.nur_nummer) ||
        !qs_enthält_einen(name, qs_auswahl.nur_text))
    {
        return 0;
    }
    if (qs_auswahl.Auflisten != NULL)
    {
        qs_auswahl.Auflisten(qs_auswahl.kontext, name, nummer, qs_auswahl.anspruch);
        return 0;
    }
    return 1;
}

static inline void
qs_zwischenüberschrift(FILE* ausgabe, const char* titel)
{
    if (qs_auswahl.Auflisten == NULL)
    {
        fprintf(ausgabe, "\n--- %s ---\n", titel);
    }
}

#define QS_AUSGABE(Ausdruck) \
    do { \
        if (!qs_prüfung_gewählt(name.daten)) \
        { \
            break; \
        } \
        int ist_konsole = (ausgabe == stdout); \
        prüfer->prüfungen_ausgeführt += 1; \
        fprintf(ausgabe, "Prüfung läuft: %s ... ", name.daten); \
        /* Vor der Prüfung leeren: stürzt sie ab, nennt das Protokoll sie trotzdem (Ausgabe in eine Pipe ist vollgepuffert) */ \
        fflush(ausgabe); \
        Prüfung_Ergebnis _qs_erg = (Ausdruck); \
        if (_qs_erg.erfolg == SSS_ERFOLG) \
        { \
            prüfer->prüfungen_bestanden += 1; \
            fprintf(ausgabe, "%sERFOLG%s\n", \
                    ist_konsole ? ANSI_GRÜN : "", \
                    ist_konsole ? ANSI_RESET : ""); \
        } \
        else \
        { \
            fprintf(ausgabe, "%sFEHLSCHLAG%s (%s:%d: %s)\n", \
                    ist_konsole ? ANSI_ROT : "", \
                    ist_konsole ? ANSI_RESET : "", \
                    _qs_erg.quelle.daten != NULL ? _qs_erg.quelle.daten : "?", \
                    _qs_erg.zeile, \
                    _qs_erg.meldung.daten != NULL ? _qs_erg.meldung.daten : ""); \
        } \
        fflush(ausgabe); \
    } while (0)

typedef struct Prüfung_Ergebnis Prüfung_Ergebnis;
struct Prüfung_Ergebnis
{
    int erfolg;
    BIS_text_t quelle;
    int zeile;
    BIS_text_t meldung;
};

Prüfung_Ergebnis
prüfung_ergebnis_fehlschlag(char* quelle, int zeile, BIS_text_t meldung)
{
    Prüfung_Ergebnis erg = {
        .erfolg = 0,
        .quelle = bis_text(quelle),
        .zeile = zeile,
        .meldung = meldung,
    };

    return erg;
}

Prüfung_Ergebnis
prüfung_ergebnis_erfolg(void)
{
    Prüfung_Ergebnis erg = {
        .erfolg = 1,
        .quelle = bis_text(""),
        .zeile = 0,
        .meldung = bis_text("erfolg")
    };

    return erg;
}

#define SSS_ERFOLG 1

#define ERG(I) ((SPF_glied_t*)bis_feld_zgr_element(erg, (I)))

#define TEST_ANNAHME(bedingung, meldung) \
    do { \
        if (!(bedingung)) { \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text(meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_NULL(bedingung, meldung) \
    do { \
        if (!(bedingung)) { \
            return NULL; \
        } \
    } while (false)

#define TEST_ANNAHME_IST_NULL(bedingung, meldung) \
    do { \
        if ((bedingung) != NULL) { \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text(meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_IST_NICHT_NULL(bedingung, meldung) \
    do { \
        if ((bedingung) == NULL) { \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text(meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_GL_ZGR(erwartet, erhalten, meldung) \
    do { \
        const void* _erw = (const void*)(erwartet); \
        const void* _erh = (const void*)(erhalten); \
        if (_erw != _erh) { \
            snprintf(qs_letzte_meldung, sizeof(qs_letzte_meldung), "%s (Erwartet: %p, Erhalten: %p)", (meldung), _erw, _erh); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text(qs_letzte_meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_GL_TEXT(erwartet, erhalten, meldung) \
    do { \
        const char* _erw = (erwartet); \
        const char* _erh = (erhalten); \
        if (_erw == NULL || _erh == NULL || strcmp(_erw, _erh) != 0) { \
            snprintf(qs_letzte_meldung, sizeof(qs_letzte_meldung), "%s (Erwartet: '%s', Erhalten: '%s')", (meldung), _erw ? _erw : "NULL", _erh ? _erh : "NULL"); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text(qs_letzte_meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_GL_G32(erwartet, erhalten, meldung) \
    do { \
        g64 _erw = (g64)(erwartet); \
        g64 _erh = (g64)(erhalten); \
        if (_erw != _erh) { \
            snprintf(qs_letzte_meldung, sizeof(qs_letzte_meldung), "%s (Erwartet: %lld, Erhalten: %lld)", (meldung), (long long)_erw, (long long)_erh); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text(qs_letzte_meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_UNGL_G32(erwartet, erhalten, meldung) \
    do { \
        g64 _erw = (g64)(erwartet); \
        g64 _erh = (g64)(erhalten); \
        if (_erw == _erh) { \
            snprintf(qs_letzte_meldung, sizeof(qs_letzte_meldung), "%s (Unerwarteter Wert: %lld)", (meldung), (long long)_erh); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text(qs_letzte_meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_GL_G32_NULL(erwartet, erhalten, meldung) \
    do { \
        if ((erwartet) != (erhalten)) { \
            return NULL; \
        } \
    } while (false)

#define TEST_ANNAHME_UNGL(erwartet, erhalten, meldung) \
    do { \
        if ((erwartet) == (erhalten)) { \
            snprintf(qs_letzte_meldung, sizeof(qs_letzte_meldung), "%s", (meldung)); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text(qs_letzte_meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_TXTGL(erwartet, erhalten, meldung) \
    do { \
        if (!bis_text_ist_gleich(bis_text(erwartet), bis_text(erhalten))) { \
            snprintf(qs_letzte_meldung, sizeof(qs_letzte_meldung), "%s (Erwartet: '%s', Erhalten: '%s')", (meldung), (erwartet) ? (erwartet) : "NULL", (erhalten) ? (erhalten) : "NULL"); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text(qs_letzte_meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_TXT_UNGL(erwartet, erhalten, meldung) \
    do { \
        if (bis_text_ist_gleich(bis_text(erwartet), bis_text(erhalten))) { \
            snprintf(qs_letzte_meldung, sizeof(qs_letzte_meldung), "%s (Beide gleich: '%s')", (meldung), (erwartet) ? (erwartet) : "NULL"); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text(qs_letzte_meldung)); \
        } \
    } while (false)

#endif

