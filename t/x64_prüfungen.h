#ifndef __QS_X64_PRÜFUNGEN_H__
#define __QS_X64_PRÜFUNGEN_H__

#include "spf/schöpfer.h"
#include "makros.h"

#include <stdio.h>

typedef struct X64_Prüfer X64_Prüfer;
typedef Prüfung_Ergebnis (X64_Prüfung)(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);

struct X64_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

X64_Prüfer x64_prüfer(void);
void x64_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis x64_prüfer_schleifen_speicher_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_kodierer_und_marken_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_speicheroperanden_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_kurze_sprünge_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_schleifen_ausrichten_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_schleifen_beisammen_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_rahmen_alloka_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_auslagern_nach_tiefe_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_feste_register_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_teilen_durch_konstanten_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_auswahl_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_linear_scan_regalloc_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_coff_und_elf64_objekt_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_inspektion_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_darstellung_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_nativ_e2e_und_abi_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_nativ_sicherheit_und_fallen_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_eingebettete_laufzeit_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_laufzeit_zwischenspeicher_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_text_ordnung_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_ausgabe_ohne_verzeichnis_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_alle_beispiele_parität_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_nativ_128_bit_registerpaare_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_d32_genauigkeit_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_debug_ausgabe_parität_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_stdlib_stufe1_parität_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_mit_block_parität_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_einbettung_parität_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_vereinigung_parität_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_typkonstanten_parität_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_wählen_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);
Prüfung_Ergebnis x64_prüfer_wählen_mit_überlauf_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer);

#endif
