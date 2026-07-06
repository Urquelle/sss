#ifndef __SPF_TREIBER_H__
#define __SPF_TREIBER_H__

#include "bis/feld.h"
#include "bis/text.h"
#include "spf/transformator.h"

typedef struct IR_treiber_t IR_treiber_t;
typedef struct IR_treiber_markierung_t IR_treiber_markierung_t;
typedef struct IR_treiber_variable_t IR_treiber_variable_t;

struct IR_treiber_markierung_t
{
    BIS_text_t name;
    g32 index;
};

struct IR_treiber_variable_t
{
    BIS_text_t name;
    g32 wert;
    BIS_text_t text_wert;
    w32 ist_text;
    w32 definiert;
};

struct IR_treiber_t
{
    BIS_speicher_t* speicher;
    BIS_feld_t anweisungen;
    IR_knoten_t* hauptmethode;
    BIS_Feld(IR_treiber_variable_t) variablen;
    g32 ip;
    w32 läuft;
    g32 rückgabe;
};

IR_treiber_t* ir_treiber(BIS_speicher_t* speicher);
g32 ir_treiber_starten(IR_treiber_t* treiber, BIS_feld_t anweisungen);

#endif
