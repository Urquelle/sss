#ifndef SPF_HLSL_H
#define SPF_HLSL_H

// Übersetzer von Shadern (`impl Shader`) nach HLSL, Shader Model 5.1 (k/stdlib.md 7.5). Er arbeitet auf
// dem typisierten Syntaxbaum; welche Routine ein Aufruf meint, hat der Senker schon aufgelöst.

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/asb.h"
#include "spf/datentyp.h"
#include "spf/diagnostik.h"

// Eine Routine mit Rumpf, die der Senker gesenkt hat
typedef struct SPF_hlsl_routine_t
{
    g32 id; // IR-Routine
    SYN_knoten_t* dekl;
    SEM_datentyp_t* datentyp;
} SPF_hlsl_routine_t;

// Ziel eines Aufrufs (auch eines überladenen Operators) in einer Routine
typedef struct SPF_hlsl_aufruf_t
{
    g32 aufrufer;
    const SYN_knoten_t* knoten;
    g32 ziel;
} SPF_hlsl_aufruf_t;

typedef BIS_SegmentFeld(SPF_hlsl_routine_t) SPF_hlsl_routinen_t;
typedef BIS_SegmentFeld(SPF_hlsl_aufruf_t) SPF_hlsl_aufrufe_t;

typedef struct SPF_hlsl_auftrag_t
{
    BIS_speicher_t* speicher;
    SPF_diagnostik_t* diagnostik;
    const SEM_symbol_t* symbol_wahr;
    const SEM_symbol_t* symbol_unwahr;
    SPF_hlsl_routinen_t* routinen;
    SPF_hlsl_aufrufe_t* aufrufe;
    SEM_datentyp_t* shader; // die Schablone mit den Uniforms
    g32 scheitel;           // IR-Routinen der beiden Methoden
    g32 fragment;
    SPF_spanne_t spanne;    // Ort des `impl`, für Meldungen ohne eigenen Ort
} SPF_hlsl_auftrag_t;

// Die HLSL-Quelle mit den Einstiegen `sss_vs` und `sss_ps`; leer, wenn sich etwas nicht übersetzen lässt
// (dann steht es in der Diagnostik).
BIS_text_t spf_hlsl_übersetzen(const SPF_hlsl_auftrag_t* auftrag);

#endif
