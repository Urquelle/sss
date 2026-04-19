#ifndef __SPF_ZONE_H__
#define __SPF_ZONE_H__

#include "bis/definitionen.h"
#include "bis/text.h"
#include "bis/feld.h"

struct SPF_sem_symbol_t;

typedef struct SPF_sem_zone_t SPF_sem_zone_t;
struct SPF_sem_zone_t
{
    BIS_Feld(SPF_sem_symbol_t) symbole;
    BIS_text_t name;
    SPF_sem_zone_t* über;
};

SPF_sem_zone_t* spf_sem_zone(BIS_speicher_t* speicher, BIS_text_t name, SPF_sem_zone_t* über);
struct SPF_sem_symbol_t* spf_sem_zone_symbol_registrieren(BIS_speicher_t* speicher, SPF_sem_zone_t* zone, BIS_text_t name, struct SPF_sem_symbol_t* symbol);
w32 spf_sem_zone_symbol_ist_registriert(SPF_sem_zone_t* zone, BIS_text_t name);
struct SPF_sem_symbol_t* spf_sem_zone_symbol_suchen(SPF_sem_zone_t* zone, BIS_text_t name, w32 über_suche);
struct SPF_sem_symbol_t* spf_sem_zone_symbol(SPF_sem_zone_t* zone, g32 index);

#endif

