#ifndef __DIENSTE_KMD_H__
#define __DIENSTE_KMD_H__

#include "bis/definitionen.h"

#define MAX_PARAM_LAENGE 512
#define MAX_PARAMS 64
#define MAX_FREIE_WERTE 32

typedef struct DST_kmd_param_t DST_kmd_param_t;
typedef struct DST_kmd_t       DST_kmd_t;

struct DST_kmd_param_t
{
    char name[MAX_PARAM_LAENGE];
    char wert[MAX_PARAM_LAENGE];
    char standard_wert[MAX_PARAM_LAENGE];
    w32 ist_gesetzt;
    w32 ist_flag;
};

struct DST_kmd_t
{
    DST_kmd_param_t params[MAX_PARAMS];
    g32 param_anzahl;
    char freie_werte[MAX_FREIE_WERTE][MAX_PARAM_LAENGE];
    g32 freie_werte_anzahl;
};

void dst_kmd_init(DST_kmd_t* kmd);
w32 dst_kmd_param(DST_kmd_t* kmd, char* param_name, char* standard_wert);
w32 dst_kmd_marke(DST_kmd_t* kmd, char* param_name);
w32 dst_kmd_einlesen(DST_kmd_t* kmd, int argc, char* argv[]);
char* dst_kmd_wert(DST_kmd_t* kmd, char* param_name);
w32 dst_kmd_gesetzt(DST_kmd_t* kmd, char* param_name);
char* dst_kmd_freier_wert(DST_kmd_t* kmd, g32 index);
g32 dst_kmd_freie_werte_anzahl(DST_kmd_t *kmd);
void dst_kmd_freigeben(DST_kmd_t* kmd);

#endif

