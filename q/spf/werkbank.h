#ifndef __SPF_WERKBANK_H__
#define __SPF_WERKBANK_H__

#include "bis/bs.h"
#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "spf/asb.h"
#include "spf/backend.h"

#include <stdio.h>

// Werkbänke (k/workbench.md): der Dienst hinter std/ersteller.sss. Ein Dienst gehört zu einer laufenden
// Übersetzung und hält deren Werkbänke; jede Werkbank baut mit einem eigenen Schöpfer und Dienst.

// So tief dürfen Werkbänke ineinander liegen
#define SPF_WERKBANK_MAX_TIEFE 8

typedef struct SPF_werkbank_t SPF_werkbank_t;

typedef struct SPF_werkbank_dienst_t SPF_werkbank_dienst_t;
struct SPF_werkbank_dienst_t
{
    SPF_vm_dienst_t dienst; // gehört in die Backend- und Comptime-Optionen
    BIS_speicher_t* speicher;
    BIS_betriebssystem_t bs;
    FILE* ausgabe;          // Ausgaben der Programme in den Werkbänken
    FILE* fehler_ausgabe;   // Diagnosen der Werkbänke
    struct SPF_erweiterungen_t* erweiterungen; // NULL: keine laden; gehört dem Aufrufer
    g32 tiefe;              // 0: der Dienst der Standardwerkbank
    BIS_SegmentFeld(SPF_werkbank_t*) bänke;
};

SPF_werkbank_dienst_t* spf_werkbank_dienst_erstellen(BIS_speicher_t* speicher);
// `speicher` muss mindestens so lange leben wie der Dienst
void spf_werkbank_dienst_init(
    BIS_speicher_t* speicher, SPF_werkbank_dienst_t* dienst, BIS_betriebssystem_t bs, FILE* ausgabe,
    FILE* fehler_ausgabe);
// Gibt alle nicht zerstörten Werkbänke frei
void spf_werkbank_dienst_freigeben(SPF_werkbank_dienst_t* dienst);
// 1:1-Mapping von AST_knoten_art_e auf den Tag in `variante Knotenart` (std/ersteller.sss)
g32 spf_werkbank_knotenart_zu_tag(AST_knoten_art_e art);

#endif
