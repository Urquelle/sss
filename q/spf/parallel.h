#ifndef __SPF_PARALLEL_H__
#define __SPF_PARALLEL_H__

#include "bis/definitionen.h"
#include "bis/feld.h"
#include "bis/pool.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/asb.h"
#include "spf/diagnostik.h"
#include "spf/ereignis.h"
#include "spf/glied.h"
#include "spf/schöpfer.h"

typedef struct SPF_datei_eingabe_t  SPF_datei_eingabe_t;
typedef struct SPF_datei_ergebnis_t SPF_datei_ergebnis_t;

struct SPF_datei_eingabe_t
{
    BIS_text_t dateiname;
    BIS_text_t inhalt;
    w32 hat_inhalt;
};

struct SPF_datei_ergebnis_t
{
    BIS_text_t dateiname;
    BIS_speicher_t arena;
    w32 arena_aktiv;
    BIS_Feld(SPF_glied_t*) glieder;
    SYN_asb_t* asb;
    SPF_diagnostik_t* diagnostik;
    SPF_ereignis_puffer_t ereignisse;
    g32 arbeiter_index;
    w32 erfolgreich;
};

// Stufe 1: Paralleles Lexen & Parsen mehrerer Dateien in isolierten Arenen
// mit deterministischer Diagnose-Sortierung und geordneter Ereignis-Auslieferung.
w32 spf_parallel_dateien_parsen(
    BIS_speicher_t* ziel_speicher,
    SPF_schöpfer_t* schöpfer,
    BIS_pool_t* pool,
    const SPF_datei_eingabe_t* dateien,
    g32 anzahl,
    SPF_datei_ergebnis_t* ergebnisse_erg,
    SPF_diagnostik_t* gesamt_diagnostik);

void spf_parallel_datei_ergebnisse_freigeben(
    SPF_datei_ergebnis_t* ergebnisse,
    g32 anzahl);

#endif
