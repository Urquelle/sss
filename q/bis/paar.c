#include "bis/paar.h"

BIS_paar_t
bis_paar(void* eins, void* zwei)
{
    BIS_paar_t erg = {
        .eins = eins,
        .zwei = zwei
    };

    return erg;
}

BIS_paar_text_t
bis_paar_text(BIS_text_t eins, BIS_text_t zwei)
{
    BIS_paar_text_t erg = {
        .eins = eins,
        .zwei = zwei
    };

    return erg;
}
