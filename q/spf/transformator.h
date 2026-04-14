#ifndef __SPF_TRANSFORMATOR_H__
#define __SPF_TRANSFORMATOR_H__

#include "spf/sem_asb.h"

typedef struct SPF_transformator_t SPF_transformator_t;
typedef struct SPF_bytecode_t      SPF_bytecode_t;

enum SPF_bytecode_art_e
{
    SPF_BYTECODE_ART_0 = 0,
    SPF_BYTECODE_ART_ANWEISUNG = 1,
};

struct SPF_transformator_t
{
    BIS_Feld(SPF_sem_anweisung_t*) sem_anweisungen;
};

struct SPF_bytecode_t
{
    g32 art;
};

SPF_transformator_t* spf_transformator(BIS_speicher_t* speicher, BIS_Feld(SPF_sem_anweisung_t*) anweisungen);

#endif

