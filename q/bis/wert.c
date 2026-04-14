#include "bis/wert.h"

BIS_wert_t*
bis_wert_g32(BIS_speicher_t* speicher, g32 wert)
{
    BIS_wert_t* erg = speicher->Anfordern(speicher, sizeof(BIS_wert_t));

    erg->wert_g32 = wert;

    return erg;
}

BIS_wert_t*
bis_wert_d32(BIS_speicher_t* speicher, d32 wert)
{
    BIS_wert_t* erg = speicher->Anfordern(speicher, sizeof(BIS_wert_t));

    erg->wert_d32 = wert;

    return erg;
}

BIS_wert_t*
bis_wert_w32(BIS_speicher_t* speicher, w32 wert)
{
    BIS_wert_t* erg = speicher->Anfordern(speicher, sizeof(BIS_wert_t));

    erg->wert_w32 = wert;

    return erg;
}

BIS_wert_t*
bis_wert_text(BIS_speicher_t* speicher, BIS_text_t wert)
{
    BIS_wert_t* erg = speicher->Anfordern(speicher, sizeof(BIS_wert_t));

    erg->wert_txt = wert;

    return erg;
}
