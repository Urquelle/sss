#ifndef __QS_LSP_H__
#define __QS_LSP_H__

#include "spf/lsp.h"
#include "spf/schöpfer.h"

#include "makros.h"

typedef struct LSP_Prüfer LSP_Prüfer;
typedef Prüfung_Ergebnis (LSP_Prüfung)(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);

struct LSP_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

LSP_Prüfer lsp_prüfer(void);
void lsp_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    LSP_Prüfer* prüfer,
    BIS_text_t name,
    LSP_Prüfung* prüfung,
    FILE* ausgabe);
void lsp_prüfer_alle_prüfungen_ausführen(
    SPF_schöpfer_t* schöpfer,
    LSP_Prüfer* prüfer,
    FILE* ausgabe);

Prüfung_Ergebnis lsp_prüfer_lebenszyklus_und_uri_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_overlay_und_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_hover_und_document_symbol_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_definition_inkl_import_und_lade_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_completion_kontext_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_comptime_sandbox_fuel_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_namensverzeichnis_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_referenzen_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_umbenennen_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_hervorhebung_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_korrekturen_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_dokumentation_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_umbauten_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_generik_wenn_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_inaktive_wenn_zweige_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_mit_block_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_einbetten_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_modulparameter_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_vereinigung_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_typkonstanten_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);
Prüfung_Ergebnis lsp_prüfer_globale_kreise_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer);

#endif
