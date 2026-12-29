#ifndef __QS_ERWEITERUNG_PRÜFUNGEN_H__
#define __QS_ERWEITERUNG_PRÜFUNGEN_H__

#include "bis/bs.h"
#include "makros.h"

#include <stdio.h>

typedef struct Erweiterung_Prüfer Erweiterung_Prüfer;
typedef Prüfung_Ergebnis (Erweiterung_Prüfung)(BIS_betriebssystem_t* bs);

struct Erweiterung_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Erweiterung_Prüfer erweiterung_prüfer(void);
void erweiterung_prüfer_alle_prüfungen_ausführen(BIS_betriebssystem_t* bs, Erweiterung_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis erweiterung_prüfer_nummern_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_beispiele_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_baum_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_fehlende_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_kopf_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_dienste_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_syntax_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_falsche_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_auslöser_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_editor_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_eingaben_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_eingriffe_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_einfügen_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_code_knoten_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_eingriffsfehler_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_reihenfolge_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_modul_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_backend_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_backendfehler_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_frontend_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_frontendfehler_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_editordienste_prüfen(BIS_betriebssystem_t* bs);
Prüfung_Ergebnis erweiterung_prüfer_dienstfehler_prüfen(BIS_betriebssystem_t* bs);

#endif
