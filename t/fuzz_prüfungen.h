#ifndef __QS_FUZZ_H__
#define __QS_FUZZ_H__

#include "bis/bs.h"
#include "bis/speicher.h"

#include "makros.h"

typedef struct Fuzz_Prüfer Fuzz_Prüfer;
typedef Prüfung_Ergebnis (Fuzz_Prüfung)(BIS_speicher_t* speicher, BIS_betriebssystem_t* bs, Fuzz_Prüfer* prüfer);

struct Fuzz_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Fuzz_Prüfer fuzz_prüfer(void);
void fuzz_prüfer_prüfung_ausführen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    Fuzz_Prüfer* prüfer,
    BIS_text_t name,
    Fuzz_Prüfung* prüfung,
    FILE* ausgabe);
void fuzz_prüfer_alle_prüfungen_ausführen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    Fuzz_Prüfer* prüfer,
    FILE* ausgabe);

Prüfung_Ergebnis fuzz_prüfer_corpus_replay_prüfen(BIS_speicher_t* speicher, BIS_betriebssystem_t* bs, Fuzz_Prüfer* prüfer);
Prüfung_Ergebnis fuzz_prüfer_pathologische_eingaben_prüfen(BIS_speicher_t* speicher, BIS_betriebssystem_t* bs, Fuzz_Prüfer* prüfer);
Prüfung_Ergebnis fuzz_prüfer_deterministische_mutationen_prüfen(BIS_speicher_t* speicher, BIS_betriebssystem_t* bs, Fuzz_Prüfer* prüfer);

#endif
