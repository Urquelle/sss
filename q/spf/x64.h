#ifndef __SPF_X64_H__
#define __SPF_X64_H__

#include "bis/bs.h"
#include "bis/definitionen.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/backend.h"
#include "spf/diagnostik.h"
#include "spf/ir.h"
#include "spf/x64_kodierer.h"
#include "spf/x64_objekt.h"
#include "spf/x64_regalloc.h"

typedef struct SPF_x64_statistik_t SPF_x64_statistik_t;
struct SPF_x64_statistik_t
{
    n32 routinen_übersetzt;
    n32 code_bytes;
    n32 rodata_bytes;
    n32 relro_bytes;
    n32 bss_bytes;
    n32 relok_anzahl;
    n32 gpr_zugewiesen;
    n32 xmm_zugewiesen;
    n32 spill_anzahl;
};

typedef struct SPF_x64_artefakt_t SPF_x64_artefakt_t;
struct SPF_x64_artefakt_t
{
    SPF_x64_ziel_e ziel;
    SPF_x64_objekt_puffer_t objekt;
    SPF_x64_statistik_t statistik;
    w32 hat_einstieg;
    n32 export_anzahl;
    g32 haupt_routine_id;
    SPF_ir_modul_t* modul; // für die beim Verknüpfen nötigen Bibliotheken
    BIS_text_t natvis;     // Windows mit --inspektion: Darstellung in Visual Studio, kommt in die PDB
};

SPF_x64_artefakt_t* spf_x64_artefakt_erstellen(BIS_speicher_t* speicher);
void spf_x64_artefakt_init(SPF_x64_artefakt_t* artefakt, SPF_x64_ziel_e ziel);

void* spf_x64_übersetzen_ziel(
    BIS_speicher_t* speicher,
    SPF_ir_modul_t* modul,
    SPF_x64_ziel_e ziel,
    SPF_diagnostik_t* diagnostik);

void* spf_x64_übersetzen(
    BIS_speicher_t* speicher,
    SPF_ir_modul_t* modul,
    SPF_diagnostik_t* diagnostik);

SPF_backend_ergebnis_t spf_x64_ausführen(
    BIS_speicher_t* speicher,
    void* artefakt,
    BIS_text_t start_routine,
    SPF_backend_optionen_t optionen);

SPF_backend_t spf_x64_backend(void);
SPF_backend_t spf_x64_backend_für_ziel(SPF_x64_ziel_e ziel);

w32 spf_x64_objekt_schreiben(
    BIS_betriebssystem_t* bs,
    const SPF_x64_artefakt_t* artefakt,
    BIS_text_t objekt_pfad);

w32 spf_x64_verknüpfen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    const SPF_x64_artefakt_t* artefakt,
    BIS_text_t ausgabe_pfad,
    SPF_diagnostik_t* diagnostik);

w32 spf_x64_bibliothek_verknüpfen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    const SPF_x64_artefakt_t* artefakt,
    BIS_text_t ausgabe_pfad,
    SPF_diagnostik_t* diagnostik);

#endif
