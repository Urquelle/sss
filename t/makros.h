#ifndef __MAKROS_H__
#define __MAKROS_H__

#include "bis/text.h"

#define ANSI_GRÜN   "\x1b[32m"
#define ANSI_ROT    "\x1b[31m"
#define ANSI_RESET  "\x1b[0m"

#define QS_AUSGABE(Ausdruck) \
    do { \
        int ist_konsole = (ausgabe == stdout);\
        prüfer->prüfungen_ausgeführt += 1; \
        fprintf(ausgabe, "Prüfung läuft: %s ... ", name.daten); \
        if ((Ausdruck).erfolg == SSS_ERFOLG) \
        { \
            prüfer->prüfungen_bestanden += 1; \
            fprintf(ausgabe, "%sERFOLG%s\n", \
                    ist_konsole ? ANSI_GRÜN : "", \
                    ist_konsole ? ANSI_RESET : ""); \
        } \
        else \
        {\
            fprintf(ausgabe, "%sFEHLSCHLAG%s\n", \
                    ist_konsole ? ANSI_ROT : "", \
                    ist_konsole ? ANSI_RESET : ""); \
        }\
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
prüfung_ergebnis_erfolg()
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

#define TEST_ANNAHME_GL_TEXT(erwartet, erhalten, meldung) \
    do { \
        if ((erwartet) != (erhalten)) { \
            char meldung_text[1024]; \
            sprintf_s(meldung_text, 1024, "%s: %d %s Erwartet %s, Erhalten: %s", __FILE__, __LINE__, (meldung), (erwartet), (erhalten)); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text(meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_GL_G32(erwartet, erhalten, meldung) \
    do { \
        if ((erwartet) != (erhalten)) { \
            char meldung_text[1024]; \
            sprintf_s(meldung_text, 1024, "%s: %d %s Erwartet %d, Erhalten: %ld", __FILE__, __LINE__, (meldung), (erwartet), (erhalten)); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text(meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_UNGL_G32(erwartet, erhalten, meldung) \
    do { \
        if ((erwartet) == (erhalten)) { \
            char meldung_text[1024]; \
            sprintf_s(meldung_text, 1024, "%s: %d %s Erwartet %d, Erhalten: %d", __FILE__, __LINE__, (meldung), (erwartet), (erhalten)); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text(meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_GL_G32_NULL(erwartet, erhalten, meldung) \
    do { \
        if ((erwartet) != (erhalten)) { \
            char meldung_text[1024]; \
            sprintf_s(meldung_text, 1024, "%s: %d %s Erwartet %d, Erhalten: %d", __FILE__, __LINE__, (meldung), (erwartet), (erhalten)); \
            return NULL; \
        } \
    } while (false)

#define TEST_ANNAHME_UNGL(erwartet, erhalten, meldung) \
    do { \
        if ((erwartet) == (erhalten)) { \
            char meldung_text[1024]; \
            sprintf_s(meldung_text, 1024, "%s: %d %s Erwartet %s, Erhalten: %s", __FILE__, __LINE__, (meldung), (erwartet != NULL) ? (#erwartet) : "NULL", (erhalten) != NULL ? (#erhalten) : "NULL"); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text(meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_TXTGL(erwartet, erhalten, meldung) \
    do { \
        if (!bis_text_ist_gleich(bis_text(erwartet), bis_text(erhalten))) {\
            char meldung_text[1024]; \
            sprintf_s(meldung_text, 1024, "%s: %d %s Erwartet %s, Erhalten: %s", __FILE__, __LINE__, (meldung), (erwartet), (erhalten)); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text(meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_TXT_UNGL(erwartet, erhalten, meldung) \
    do { \
        if (bis_text_ist_gleich(bis_text(erwartet), bis_text(erhalten))) {\
            char meldung_text[1024]; \
            sprintf_s(meldung_text, 1024, "%s: %d %s Erwartet %s, Erhalten: %s", __FILE__, __LINE__, (meldung), (erwartet), (erhalten)); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text(meldung)); \
        } \
    } while (false)

#endif

