#ifndef __QS_TEXT_H__
#define __QS_TEXT_H__

#include "basis/text.h"
#include "basis/speicher.h"

#include "makros.h"

typedef struct Text_Prüfer Text_Prüfer;
typedef Prüfung_Ergebnis (Text_Prüfung)(BSS_speicher_t* speicher, Text_Prüfer* prüfer);

struct Text_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Text_Prüfer text_prüfer(void);
void text_prüfer_prüfung_ausführen(BSS_speicher_t* speicher, Text_Prüfer* prüfer, BSS_text_t name, Text_Prüfung* prüfung, FILE* ausgabe);
void text_prüfer_alle_prüfungen_ausführen(BSS_speicher_t* speicher, Text_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis text_prüfer_initialisierung_prüfen(BSS_speicher_t* speicher, Text_Prüfer* prüfer);
Prüfung_Ergebnis text_prüfer_vergleich_prüfen(BSS_speicher_t* speicher, Text_Prüfer* prüfer);

#endif

