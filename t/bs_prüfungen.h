#ifndef __QS_BS_H__
#define __QS_BS_H__

#include "bis/bs.h"
#include "bis/speicher.h"

#include "makros.h"

typedef struct BS_Prüfer BS_Prüfer;
typedef Prüfung_Ergebnis (BS_Prüfung)(BIS_speicher_t* speicher, BIS_betriebssystem_t* bs, BS_Prüfer* prüfer);

struct BS_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

BS_Prüfer bs_prüfer(void);
void bs_prüfer_prüfung_ausführen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    BS_Prüfer* prüfer,
    BIS_text_t name,
    BS_Prüfung* prüfung,
    FILE* ausgabe);
void bs_prüfer_alle_prüfungen_ausführen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    BS_Prüfer* prüfer,
    FILE* ausgabe);

Prüfung_Ergebnis bs_prüfer_speicher_anfordern_und_freigeben_prüfen(BIS_speicher_t* speicher, BIS_betriebssystem_t* bs, BS_Prüfer* prüfer);
Prüfung_Ergebnis bs_prüfer_datei_schreiben_lesen_und_freigeben_prüfen(BIS_speicher_t* speicher, BIS_betriebssystem_t* bs, BS_Prüfer* prüfer);
Prüfung_Ergebnis bs_prüfer_pfad_normalisierung_und_auflösung_prüfen(BIS_speicher_t* speicher, BIS_betriebssystem_t* bs, BS_Prüfer* prüfer);
Prüfung_Ergebnis bs_prüfer_konsole_kapselung_prüfen(BIS_speicher_t* speicher, BIS_betriebssystem_t* bs, BS_Prüfer* prüfer);
Prüfung_Ergebnis bs_prüfer_zeitmessung_prüfen(BIS_speicher_t* speicher, BIS_betriebssystem_t* bs, BS_Prüfer* prüfer);
Prüfung_Ergebnis bs_prüfer_umlaute_in_kommandozeile_prüfen(BIS_speicher_t* speicher, BIS_betriebssystem_t* bs, BS_Prüfer* prüfer);
Prüfung_Ergebnis bs_prüfer_prozess_ausführen_prüfen(BIS_speicher_t* speicher, BIS_betriebssystem_t* bs, BS_Prüfer* prüfer);

#endif
