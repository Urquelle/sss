#ifndef __SPF_COMPTIME_H__
#define __SPF_COMPTIME_H__

#include "bis/definitionen.h"
#include "bis/speicher.h"
#include "spf/asb.h"
#include "spf/backend.h"
#include "spf/schöpfer.h"
#include "spf/semantik.h"

#define SPF_COMPTIME_STANDARD_FUEL 100000ULL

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
    n64* übersprungen; // optional: erhält die Anzahl der unausgewerteten »#!«
    SYN_knoten_t* nur; // optional: nur dieses »#!« (und die darin liegenden) auswerten
};

w32 spf_comptime_ausführen(
    BIS_speicher_t* speicher,
    SPF_schöpfer_t* schöpfer,
    SYN_asb_t* asb,
    SEM_t* semantik,
    SPF_comptime_optionen_t optionen);

#endif
