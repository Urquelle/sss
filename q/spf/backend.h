#ifndef __SPF_BACKEND_H__
#define __SPF_BACKEND_H__

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/diagnostik.h"
#include "spf/ir.h"

#include <stdio.h>

typedef struct SPF_backend_optionen_t SPF_backend_optionen_t;
typedef struct SPF_backend_ergebnis_t SPF_backend_ergebnis_t;
typedef struct SPF_backend_t          SPF_backend_t;

typedef BIS_SegmentFeld(char) SPF_ausgabe_puffer_t;

struct SPF_backend_optionen_t
{
    n64 max_schritte;
    n64 speicher_größe;
    FILE* ausgabe;
    SPF_ausgabe_puffer_t* ausgabe_puffer;
};

struct SPF_backend_ergebnis_t
{
    w32 erfolgreich;
    SPF_ir_typ_e rückgabe_typ;
    g64 rückgabe_ganz;
    g64 rückgabe_hoch; // obere 64 Bit bei G128/N128
    d64 rückgabe_dezimal;
    BIS_text_t rückgabe_text;
    n64 schritte_ausgeführt;
    BIS_text_t fehler_text;
};

struct SPF_backend_t
{
    BIS_text_t name;
    void* (*Übersetzen)(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, SPF_diagnostik_t* diagnostik);
    SPF_backend_ergebnis_t (*Ausführen)(
        BIS_speicher_t* speicher,
        void* artefakt,
        BIS_text_t start_routine,
        SPF_backend_optionen_t optionen);
};

#endif
