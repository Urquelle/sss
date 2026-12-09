#ifndef __SPF_C_DEKL_H__
#define __SPF_C_DEKL_H__

#include "bis/definitionen.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/diagnostik.h"
#include "spf/semantik.h"

// Erzeugt aus den mit `#export` markierten Routinen der obersten Ebene einen C-Header
// mit <stdint.h>-Typen, struct-Definitionen für Zeigerziele und Funktionsprototypen (k/ffi.md 5.6).
// Gibt false (mit Diagnose) zurück, wenn keine Export-Routinen vorhanden sind.
w32 spf_c_dekl_erzeugen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    BIS_text_t header_pfad,
    BIS_text_t* ausgabe,
    SPF_diagnostik_t* diagnostik);

#endif
