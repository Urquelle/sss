#ifndef __SPF_ZEICHEN_H__
#define __SPF_ZEICHEN_H__

#include <stdint.h>

#include "bis/definitionen.h"
#include "bis/text.h"
#include "spf/quelle.h"

typedef struct SPF_zeichen_t SPF_zeichen_t;
struct SPF_zeichen_t
{
    const SPF_quelle_t* quelle;
    n32                 codepunkt;
    g32                 versatz;
    g8                  byte_länge;
};

SPF_zeichen_t spf_zeichen_mit_daten(BIS_text_t utf8, g32 versatz, g8 byte_länge, const SPF_quelle_t* quelle);
w32 spf_zeichen_ist_ascii(SPF_zeichen_t zeichen);
w32 spf_zeichen_ist_letter(SPF_zeichen_t zeichen);
w32 spf_zeichen_ist_emoji(SPF_zeichen_t zeichen);
w32 spf_zeichen_ist_ziffer(SPF_zeichen_t zeichen);
w32 spf_zeichen_ist_zwj(SPF_zeichen_t zeichen);
w32 spf_zeichen_ist_kombo(SPF_zeichen_t zeichen);

#endif

