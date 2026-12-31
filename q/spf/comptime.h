#ifndef __SPF_COMPTIME_H__
#define __SPF_COMPTIME_H__

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/wert.h"
#include "spf/asb.h"
#include "spf/backend.h"
#include "spf/schöpfer.h"
#include "spf/semantik.h"

#define SPF_COMPTIME_STANDARD_FUEL 100000ULL
// Beginn der Meldung, wenn ein »#!« anhält
#define SPF_COMPTIME_FEHLGESCHLAGEN "Erstellungszeit-Ausführung (#!) fehlgeschlagen: "

// `#!` in einem Programm, das stückweise wächst (REPL): Es rechnet im laufenden Programm, und was schon gelaufen ist,
// läuft beim nächsten Übersetzen nicht noch einmal
typedef struct SPF_comptime_ergebnis_t
{
    BIS_text_t schlüssel; // Datei, Stelle und Quelltext
    BIS_wert_t* wert;
    SYN_konstante_t* konstanten;
    g32 konstanten_anzahl;
    w32 ist_konstante_bekannt;
} SPF_comptime_ergebnis_t;

typedef struct SPF_comptime_gedächtnis_t
{
    BIS_speicher_t* speicher;
    struct SPF_vm_sitzung_t* sitzung;
    BIS_SegmentFeld(SPF_comptime_ergebnis_t) ergebnisse;
} SPF_comptime_gedächtnis_t;

typedef struct SPF_comptime_optionen_t SPF_comptime_optionen_t;
struct SPF_comptime_optionen_t
{
    n64 max_schritte;
    FILE* ausgabe;
    SPF_ausgabe_puffer_t* ausgabe_puffer;
    // NULL (Standard): »#!«, das fremden Code erreicht, bleibt unausgewertet und wird als Hinweis gemeldet
    struct SPF_fremd_t* fremd;
    // NULL (Standard): »#!«, das eine Werkbank erreicht, bleibt ebenso unausgewertet
    SPF_vm_dienst_t* werkbank;
    SPF_comptime_gedächtnis_t* gedächtnis; // NULL (Standard): jedes »#!« läuft
    n64* übersprungen; // optional: erhält die Anzahl der unausgewerteten »#!«
    SYN_knoten_t* nur; // optional: nur dieses »#!« (und die darin liegenden) auswerten
    w32 ohne_module;   // »#!« in Modulen und Ausprägungen bleiben liegen (Language-Server)
};

w32 spf_comptime_ausführen(
    BIS_speicher_t* speicher,
    SPF_schöpfer_t* schöpfer,
    SYN_asb_t* asb,
    SEM_t* semantik,
    SPF_comptime_optionen_t optionen);

#endif
