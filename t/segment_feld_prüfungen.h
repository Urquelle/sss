#ifndef __QS_SEGMENT_FELD_PRÜFUNGEN_H__
#define __QS_SEGMENT_FELD_PRÜFUNGEN_H__

#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "makros.h"

#include <stdio.h>

typedef struct SegmentFeld_Prüfer SegmentFeld_Prüfer;
typedef Prüfung_Ergebnis (SegmentFeld_Prüfung)(BIS_speicher_t* speicher, SegmentFeld_Prüfer* prüfer);

struct SegmentFeld_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

SegmentFeld_Prüfer segment_feld_prüfer(void);
void segment_feld_prüfer_alle_prüfungen_ausführen(BIS_speicher_t* speicher, SegmentFeld_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis segment_feld_prüfer_grundlagen_und_typen_prüfen(BIS_speicher_t* speicher, SegmentFeld_Prüfer* prüfer);
Prüfung_Ergebnis segment_feld_prüfer_segmentgrenzen_und_grosse_menge_prüfen(BIS_speicher_t* speicher, SegmentFeld_Prüfer* prüfer);
Prüfung_Ergebnis segment_feld_prüfer_zeiger_stabilität_prüfen(BIS_speicher_t* speicher, SegmentFeld_Prüfer* prüfer);
Prüfung_Ergebnis segment_feld_prüfer_leeren_recycling_und_grenzen_prüfen(BIS_speicher_t* speicher, SegmentFeld_Prüfer* prüfer);

#endif
