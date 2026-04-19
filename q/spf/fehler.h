#ifndef __SPF_FEHLER_H__
#define __SPF_FEHLER_H__

#include "bis/speicher.h"
#include "bis/definitionen.h"
#include "bis/text.h"

typedef struct SPF_fehler_t SPF_fehler_t;
struct SPF_fehler_t
{
    BIS_text_t text;
    g32 kennung;
};

SPF_fehler_t * spf_fehler(BIS_speicher_t *speicher, BIS_text_t text, g32 kennung);

#endif

