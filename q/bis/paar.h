#ifndef __BIS_PAAR_H__
#define __BIS_PAAR_H__

#include "bis/text.h"

typedef struct BIS_paar_t BIS_paar_t;
struct BIS_paar_t
{
    void* eins;
    void* zwei;
};

typedef struct BIS_paar_text_t BIS_paar_text_t;
struct BIS_paar_text_t
{
    BIS_text_t eins;
    BIS_text_t zwei;
};

BIS_paar_t bis_paar(void* eins, void* zwei);
BIS_paar_text_t bis_paar_text(BIS_text_t eins, BIS_text_t zwei);

#endif

