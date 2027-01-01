#ifndef __SPF_X64_OBJEKT_H__
#define __SPF_X64_OBJEKT_H__

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/x64_kodierer.h"

typedef enum SPF_x64_sektion_e
{
    SPF_X64_SEKT_EXTERN  = 0, // Undefiniertes externes Symbol (z. B. sss_rt_*)
    SPF_X64_SEKT_TEXT    = 1, // Ausführbarer Maschinencode (.text)
    SPF_X64_SEKT_RODATA  = 2, // Konstante Daten: Texte & Gleitkommakonstanten (.rdata / .rodata)
    SPF_X64_SEKT_RELRO   = 3, // Relokierbare Tabellen: VTables & Textzeiger (.rdata$r / .data.rel.ro)
    SPF_X64_SEKT_BSS     = 4, // Null-initialisierte globale Variablen (.bss)
} SPF_x64_sektion_e;

typedef struct SPF_x64_symbol_t SPF_x64_symbol_t;
struct SPF_x64_symbol_t
{
    BIS_text_t name;
    SPF_x64_sektion_e sektion;
    n32 versatz;
    w32 ist_global;
    w32 ist_funktion;
    w32 ist_fadenlokal; // setzt nur der Schreiber für ELF
};

// Weiterer Abschnitt, etwa für Abwicklungsdaten; `symbol` der Relokationen ist ein Symbol oder ein Abschnittsname
typedef struct SPF_x64_zusatz_t SPF_x64_zusatz_t;
struct SPF_x64_zusatz_t
{
    const char* name;  // COFF: höchstens 8 Zeichen
    w32 wird_geladen;  // unwahr: nur für Werkzeuge, nicht im Speicher des Programms
    n32 ausrichtung;
    const n8* bytes;   // COFF: mit eingetragenen Addenden
    n32 größe;
    const SPF_x64_relok_t* reloks;
    n32 relok_anzahl;
};

#define SPF_X64_MAX_ZUSÄTZE 8

typedef struct SPF_x64_objekt_eingabe_t SPF_x64_objekt_eingabe_t;
struct SPF_x64_objekt_eingabe_t
{
    const n8* text_bytes;
    n32 text_größe;
    const SPF_x64_relok_t* text_reloks;
    n32 text_relok_anzahl;

    const n8* rodata_bytes;
    n32 rodata_größe;

    const n8* relro_bytes;
    n32 relro_größe;
    const SPF_x64_relok_t* relro_reloks;
    n32 relro_relok_anzahl;

    n32 bss_größe;

    const SPF_x64_symbol_t* symbole;
    n32 symbol_anzahl;

    SPF_x64_zusatz_t zusätze[SPF_X64_MAX_ZUSÄTZE];
    n32 zusatz_anzahl;
};

typedef struct SPF_x64_objekt_puffer_t SPF_x64_objekt_puffer_t;
struct SPF_x64_objekt_puffer_t
{
    n8* daten;
    n64 größe;
};

w32 spf_x64_objekt_coff_erzeugen(
    BIS_speicher_t* speicher,
    const SPF_x64_objekt_eingabe_t* eingabe,
    SPF_x64_objekt_puffer_t* erg);

w32 spf_x64_objekt_elf64_erzeugen(
    BIS_speicher_t* speicher,
    const SPF_x64_objekt_eingabe_t* eingabe,
    SPF_x64_objekt_puffer_t* erg);

w32 spf_x64_objekt_erzeugen(
    BIS_speicher_t* speicher,
    SPF_x64_ziel_e ziel,
    const SPF_x64_objekt_eingabe_t* eingabe,
    SPF_x64_objekt_puffer_t* erg);

#endif
