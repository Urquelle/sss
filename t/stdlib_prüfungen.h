#ifndef __QS_STDLIB_PRÜFUNGEN_H__
#define __QS_STDLIB_PRÜFUNGEN_H__

#include "spf/schöpfer.h"
#include "makros.h"

#include <stdio.h>

typedef struct Stdlib_Prüfer Stdlib_Prüfer;
typedef Prüfung_Ergebnis (Stdlib_Prüfung)(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);

struct Stdlib_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Stdlib_Prüfer stdlib_prüfer(void);
void stdlib_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis stdlib_prüfer_text_werte_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_sammlungen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_text_modul_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_diff_syntax_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_fasern_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_abbruch_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_ergo_weiterreichen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_final_rückgabe_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_generik_signatur_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_generik_grenzen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_generik_impl_tiefe_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_lange_ausdrücke_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_fenster_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_schrift_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_flexarena_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_zeichnen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_komponenten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_segmente_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_eingaben_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_datum_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_datum_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_kalenderebenen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_farbe_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_regler_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_kuerzel_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_menue_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_palette_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_navigation_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_einblendung_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_tour_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_lecks_navigation_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_daten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_kacheln_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_lade_und_import_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_raster_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_baum_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_quer_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_baum_ziehen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_dateien_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_dateierkunder_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_lecks_daten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_code_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_diff_md_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_konsole_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_lecks_code_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_anwendung_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_anwendung_text_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_systemschriften_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_wieland_lecks_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_hlsl_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_d3d12_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_bündel_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_bündel_breit_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_bündel_nutzung_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_bündel_shader_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_bündel_jit_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_bündel_jit_fallen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);
Prüfung_Ergebnis stdlib_prüfer_hlsl_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer);

#endif
