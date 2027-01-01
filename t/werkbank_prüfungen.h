#ifndef __QS_WERKBANK_PRÜFUNGEN_H__
#define __QS_WERKBANK_PRÜFUNGEN_H__

#include "bis/bs.h"
#include "makros.h"

#include <stdio.h>

typedef struct Werkbank_Prüfer Werkbank_Prüfer;
typedef Prüfung_Ergebnis (Werkbank_Prüfung)(BIS_betriebssystem_t* bs);

struct Werkbank_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Werkbank_Prüfer werkbank_prüfer(void);
void werkbank_prüfer_alle_prüfungen_ausführen(BIS_betriebssystem_t* bs, Werkbank_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis werkbank_prüfer_ereignisse_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis werkbank_prüfer_exe_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis werkbank_prüfer_antworten_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis werkbank_prüfer_grenzen_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis werkbank_prüfer_statistik_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis werkbank_prüfer_fäden_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis werkbank_prüfer_profil_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis werkbank_prüfer_profil_fäden_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis werkbank_prüfer_profil_fasern_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis werkbank_prüfer_profil_ereignisse_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis werkbank_prüfer_deklarationen_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis werkbank_prüfer_einspeisen_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis werkbank_prüfer_knotenart_spiegel_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis werkbank_prüfer_syntaxbaum_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis werkbank_prüfer_programmparameter_prüfen(BIS_betriebssystem_t* bs);

#endif
