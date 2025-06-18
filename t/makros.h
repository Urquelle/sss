#ifndef __MAKROS_H__
#define __MAKROS_H__

#include "basis/text.h"

typedef struct Prüfung_Ergebnis Prüfung_Ergebnis;
struct Prüfung_Ergebnis
{
    int erfolg;
    BSS_text_t quelle;
    int zeile;
    BSS_text_t meldung;
};

Prüfung_Ergebnis
prüfung_ergebnis_fehlschlag(char* quelle, int zeile, BSS_text_t meldung)
{
    Prüfung_Ergebnis erg = {
        .erfolg = 0,
        .quelle = bss_text(quelle),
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
        .quelle = bss_text(""),
        .zeile = 0,
        .meldung = bss_text("erfolg")
    };

    return erg;
}

#define SSS_ERFOLG 1

#define ERG(I) ((KMP_glied_t*)bss_feld_zgr_element(erg, (I)))

#define TEST_ANNAHME(bedingung, meldung) \
    do { \
        if (!(bedingung)) { \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bss_text(meldung)); \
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
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bss_text(meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_IST_NICHT_NULL(bedingung, meldung) \
    do { \
        if ((bedingung) == NULL) { \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bss_text(meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_GL_TEXT(erwartet, erhalten, meldung) \
    do { \
        if ((erwartet) != (erhalten)) { \
            char meldung_text[1024]; \
            sprintf_s(meldung_text, 1024, "%s: %d %s Erwartet %s, Erhalten: %s", __FILE__, __LINE__, (meldung), (erwartet), (erhalten)); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bss_text(meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_GL_G32(erwartet, erhalten, meldung) \
    do { \
        if ((erwartet) != (erhalten)) { \
            char meldung_text[1024]; \
            sprintf_s(meldung_text, 1024, "%s: %d %s Erwartet %d, Erhalten: %ld", __FILE__, __LINE__, (meldung), (erwartet), (erhalten)); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bss_text(meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_UNGL_G32(erwartet, erhalten, meldung) \
    do { \
        if ((erwartet) == (erhalten)) { \
            char meldung_text[1024]; \
            sprintf_s(meldung_text, 1024, "%s: %d %s Erwartet %d, Erhalten: %d", __FILE__, __LINE__, (meldung), (erwartet), (erhalten)); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bss_text(meldung)); \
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
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bss_text(meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_TXTGL(erwartet, erhalten, meldung) \
    do { \
        if (!bss_text_ist_gleich(bss_text(erwartet), bss_text(erhalten))) {\
            char meldung_text[1024]; \
            sprintf_s(meldung_text, 1024, "%s: %d %s Erwartet %s, Erhalten: %s", __FILE__, __LINE__, (meldung), (erwartet), (erhalten)); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bss_text(meldung)); \
        } \
    } while (false)

#define TEST_ANNAHME_TXT_UNGL(erwartet, erhalten, meldung) \
    do { \
        if (bss_text_ist_gleich(bss_text(erwartet), bss_text(erhalten))) {\
            char meldung_text[1024]; \
            sprintf_s(meldung_text, 1024, "%s: %d %s Erwartet %s, Erhalten: %s", __FILE__, __LINE__, (meldung), (erwartet), (erhalten)); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bss_text(meldung)); \
        } \
    } while (false)

#endif

