#ifndef __SPF_SPANNE_H__
#define __SPF_SPANNE_H__

#include <stdio.h>

#include "bis/definitionen.h"
#include "bis/speicher.h"
#include "spf/quelle.h"
#include "spf/zeichen.h"

// Eine Stelle im Quelltext. Jeder Knoten und jedes Glied trägt eine Spanne, darum steht Gemeinsames in der Quelle:
// spf_stelle_datei, spf_stelle_text und spf_stelle_eingefügt lesen es, auch ohne Quelle
typedef struct SPF_stelle_t SPF_stelle_t;
struct SPF_spanne_t;
struct SPF_stelle_t
{
    const SPF_quelle_t* quelle; // NULL: nirgends
    g32                 versatz;
    // Aus der Vorlage einer Erweiterung: Die Spanne ist die des ersetzten Knotens, der Name steht dort nicht
    w32                 erzeugt;
};

typedef struct SPF_spanne_t SPF_spanne_t;
struct SPF_spanne_t
{
    SPF_stelle_t von;
    struct
    {
        g32 versatz;
    } bis; // in derselben Datei
    g32 länge;
};
_Static_assert(sizeof(SPF_spanne_t) <= 24, "Jedes Glied und jeder Knoten trägt eine Spanne");

static inline BIS_text_t
spf_stelle_datei(const SPF_stelle_t* stelle)
{
    return stelle->quelle != NULL ? stelle->quelle->name : (BIS_text_t){0};
}

// Ganzer Quelltext der Datei; die Bytes ab der Stelle sind `daten + versatz`
static inline BIS_text_t
spf_stelle_text(const SPF_stelle_t* stelle)
{
    return stelle->quelle != NULL ? stelle->quelle->inhalt : (BIS_text_t){0};
}

// Im Text eines `#einfügen`: die Direktive; sonst NULL
static inline const SPF_spanne_t*
spf_stelle_eingefügt(const SPF_stelle_t* stelle)
{
    return stelle->quelle != NULL ? stelle->quelle->eingefügt : NULL;
}

SPF_spanne_t spf_spanne(void);
SPF_spanne_t spf_spanne_zeichen(SPF_zeichen_t von, SPF_zeichen_t bis);
SPF_spanne_t spf_spanne_kopie(SPF_spanne_t original);
SPF_spanne_t spf_spanne_bereich(SPF_spanne_t von, SPF_spanne_t bis);
// Die Stelle, die jemand geschrieben hat: bei eingefügtem Code das äußerste `#einfügen`, sonst sie selbst
const SPF_stelle_t* spf_stelle_ursprung(const SPF_stelle_t* stelle);
void         spf_spanne_länge_berechnen(SPF_spanne_t *spanne);
const char*  spf_spanne_daten(SPF_spanne_t spanne); // erstes Byte im Quelltext oder NULL
int          spf_spanne_ist_leer(SPF_spanne_t spanne);
void         spf_spanne_ausgeben(SPF_spanne_t spanne, FILE *ausgabe);
BIS_text_t   spf_spanne_text_kopieren(BIS_speicher_t *speicher, SPF_spanne_t spanne);

#endif

