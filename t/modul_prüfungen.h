#ifndef __QS_MODUL_PRÜFUNGEN_H__
#define __QS_MODUL_PRÜFUNGEN_H__

#include "spf/schöpfer.h"
#include "makros.h"

#include <stdio.h>

typedef struct Modul_Prüfer Modul_Prüfer;
typedef Prüfung_Ergebnis (Modul_Prüfung)(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);

struct Modul_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Modul_Prüfer modul_prüfer(void);
void modul_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis modul_prüfer_pfad_normalisierung_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_benannter_und_unbenannter_import_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_diamant_cache_und_typ_identität_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_import_zyklen_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_lade_relativ_und_zyklen_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_lade_und_import_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_fehler_propagation_und_fehlende_datei_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_generische_typen_aus_modulen_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_gleichnamige_typargumente_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_parameter_ausprägungen_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_parameter_fehler_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_typparameter_ausprägungen_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_programmparameter_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_programmparameter_fehler_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_vorrat_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_lokaler_zugriff_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_lokaler_import_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_schieben_ohne_typ_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_überladung_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_lokale_typen_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);
Prüfung_Ergebnis modul_prüfer_typparameter_fehler_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer);

#endif
