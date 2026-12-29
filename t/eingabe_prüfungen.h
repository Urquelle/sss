#ifndef __QS_EINGABE_PRÜFUNGEN_H__
#define __QS_EINGABE_PRÜFUNGEN_H__

#include "bis/bs.h"
#include "bis/speicher.h"
#include "dst/eingabe.h"
#include "makros.h"

typedef struct Eingabe_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
} Eingabe_Prüfer;

typedef Prüfung_Ergebnis (Eingabe_Prüfung)(BIS_betriebssystem_t* bs);

Eingabe_Prüfer eingabe_prüfer(void);
void eingabe_prüfer_alle_prüfungen_ausführen(BIS_betriebssystem_t* bs, Eingabe_Prüfer* prüfer, FILE* ausgabe);

#endif
