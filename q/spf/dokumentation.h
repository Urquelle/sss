#ifndef __SPF_DOKUMENTATION_H__
#define __SPF_DOKUMENTATION_H__

// Dokumentationskommentare: »##* Zeile« und »##(* Block ##)«. Sie stehen unmittelbar vor der
// Deklaration (ohne Leerzeile) oder in deren Zeile dahinter; der Inhalt ist Markdown.

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/text.h"

typedef struct SPF_dok_kommentar_t
{
    g32 von, bis;       // Bytes, `bis` hinter dem Kommentar
    w32 eigene_zeile;   // vor ihm steht in seiner ersten Zeile kein Code
    w32 ist_block;
} SPF_dok_kommentar_t;

typedef struct SPF_dok_datei_t
{
    BIS_text_t inhalt;
    BIS_SegmentFeld(SPF_dok_kommentar_t) kommentare; // aufsteigend nach `von`
} SPF_dok_datei_t;

// Sammelt die Dokumentationskommentare; `inhalt` muss so lange gelten wie das Ergebnis
void spf_dokumentation_lesen(BIS_speicher_t* speicher, SPF_dok_datei_t* datei, BIS_text_t inhalt);

// Text zu dem Namen, der bei `name_von` deklariert wird; leer, wenn er keinen hat
BIS_text_t spf_dokumentation_zu(BIS_speicher_t* speicher, const SPF_dok_datei_t* datei, g32 name_von);

#endif
