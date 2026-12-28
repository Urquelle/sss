#ifndef __SPF_SPANNE_H__
#define __SPF_SPANNE_H__

#include <stdio.h>

#include "bis/definitionen.h"
#include "bis/speicher.h"
#include "spf/zeichen.h"

// Eine Stelle im Quelltext. Jeder Knoten und jedes Glied trägt eine Spanne, darum steht hier nur, was gebraucht wird:
// die Bytes ab der Stelle sind `text.daten + versatz`
typedef struct SPF_stelle_t SPF_stelle_t;
struct SPF_spanne_t;
struct SPF_stelle_t
{
    BIS_text_t quelldatei;
    BIS_text_t text; // ganzer Quelltext der Datei
    g32        versatz;
    const struct SPF_spanne_t* eingefügt; // im Text eines `#einfügen`: die Direktive; sonst NULL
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
    // Aus der Vorlage einer Erweiterung: Die Spanne ist die des ersetzten Knotens, der Name steht dort nicht
    w32 erzeugt;
};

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

