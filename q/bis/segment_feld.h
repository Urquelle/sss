/* =====================================================================
 * segment_feld.h — Ein-Datei-Bibliothek (STB-Stil)
 *
 * Wachsendes Array mit stabilen Zeigern und konstanter Zugriffszeit,
 * inspiriert von: https://danielchasehooper.com/posts/segment_array/
 *
 * Die Idee: Statt eines einzelnen, bei Wachstum umkopierten Blocks
 * verwaltet die Struktur ein festes Array aus Zeigern auf "Segmente".
 * Jedes neue Segment ist doppelt so groß wie das vorherige. Bereits
 * ausgegebene Zeiger auf Elemente bleiben dadurch für immer gültig.
 *
 * VERWENDUNG
 * ----------
 *   #define SEGMENT_FELD_IMPLEMENTATION
 *   #define SF_SpeicherAnfordern malloc
 *   #include "segment_feld.h"
 *
 *   typedef struct { int x, y; } entität;
 *
 *   segment_feld(entität) entitäten = {0};
 *   sf_hinzufügen(&entitäten, ((entität){1, 2}));
 *   entität *e = sf_holen(&entitäten, 0);
 *
 *   sf_iter(&entitäten) {
 *       printf("%d\n", es->x); // es, es_index
 *   }
 *
 * ===================================================================*/

#ifndef SF_T
#error "SF_T muss definiert sein"
#endif

#ifndef SF_STDLIB
#define SF_STLIB
#include <stddef.h>
#include <stdint.h>

#if defined(_MSC_VER)
#include <intrin.h>
#endif
#endif

#ifdef __cplusplus
extern "C" {
#endif

/* ---------------------------------------------------------------------
 * Speicherverwaltung (austauschbarer Allokator)
 * ------------------------------------------------------------------- */

#ifndef SF_SpeicherAnfordern
#define SF_SpeicherAnfordern malloc
#endif

/* ---------------------------------------------------------------------
 * Interner Aufbau
 * ------------------------------------------------------------------- */

#define SF_SEGMENT_VERSATZ 6
#define SF_MAX_SEGMENTE 26 /* fasst knapp UINT32_MAX Elemente */

typedef struct {
    uint32_t anzahl;
    int benutzte_segmente;
    char* segmente[SF_MAX_SEGMENTE];
} Segment_Feld_Intern;


uint32_t sf_kapazität_für_segment_anzahl(int segment_anzahl);
void *_sf_holen(Segment_Feld_Intern* sf, uint32_t index, size_t element_größe);
void *_sf_anfordern(Segment_Feld_Intern* sf, size_t element_größe);

/* ---------------------------------------------------------------------
 * Generische, typsichere Schnittstelle (Makros)
 * ------------------------------------------------------------------- */

#define Segment_Feld(T) \
    union { \
        Segment_Feld_Intern intern; \
        SF_T* nutzdaten; \
    }

#define sf_holen(sf, index) \
    ((__typeof__((sf)->nutzdaten))_sf_holen(&(sf)->intern, (uint32_t)(index), \
                                       sizeof(*(sf)->nutzdaten)))

#define sf_anfordern(sf) \
    ((__typeof__((sf)->nutzdaten))_sf_anfordern(&(sf)->intern, sizeof(*(sf)->nutzdaten)))

#define sf_hinzufügen(sf, wert) \
    (*sf_anfordern(sf) = (wert))

#define sf_anzahl(sf) ((sf)->intern.anzahl)

/* Iteration über alle Elemente: liefert 'es' (Zeiger auf Element)
 * und 'es_index' (Index) im Schleifenrumpf. */
#define sf_iter(sf) \
    for (uint32_t es_index = 0; es_index < sf_anzahl(sf); es_index++) \
        for (__typeof__((sf)->nutzdaten) es = sf_holen(sf, es_index); \
             es != NULL; es = NULL)

#ifdef __cplusplus
}
#endif

/* =====================================================================
 * Implementierung
 * ===================================================================*/
#ifdef SEGMENT_FELD_UMSETZUNG

#include <stdlib.h>

#ifdef __cplusplus
extern "C" {
#endif

static uint32_t sf_log2_ganzzahl(uint32_t wert) {
#if defined(__GNUC__) || defined(__clang__)
    return 31u - (uint32_t)__builtin_clz(wert);
#elif defined(_MSC_VER)
    unsigned long ergebnis;
    _BitScanReverse(&ergebnis, wert);
    return (uint32_t)ergebnis;
#else
    uint32_t ergebnis = 0;
    while (wert >>= 1) {
        ergebnis++;
    }
    return ergebnis;
#endif
}

uint32_t sf_kapazität_für_segment_anzahl(int segment_anzahl) {
    return (((uint32_t)1 << SF_SEGMENT_VERSATZ) << segment_anzahl)
         - ((uint32_t)1 << SF_SEGMENT_VERSATZ);
}

void* _sf_holen(Segment_Feld_Intern* sf, uint32_t index, size_t element_größe) {
    int segment = (int)sf_log2_ganzzahl((index >> SF_SEGMENT_VERSATZ) + 1);
    uint32_t platz = index - sf_kapazität_für_segment_anzahl(segment);
    return sf->segmente[segment] + element_größe * platz;
}

void* _sf_anfordern(Segment_Feld_Intern* sf, size_t element_größe) {
    if (sf->anzahl >= sf_kapazität_für_segment_anzahl(sf->benutzte_segmente)) {
        size_t plätze_im_segment = ((size_t)1 << SF_SEGMENT_VERSATZ) << sf->benutzte_segmente;
        size_t segment_größe = element_größe * plätze_im_segment;

        sf->segmente[sf->benutzte_segmente] =
            (char *)SF_SpeicherAnfordern(segment_größe);
        sf->benutzte_segmente++;
    }

    sf->anzahl++;
    return _sf_holen(sf, sf->anzahl - 1, element_größe);
}

#ifdef __cplusplus
}
#endif
#endif
