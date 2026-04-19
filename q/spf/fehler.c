#include "spf/fehler.h"

SPF_fehler_t *
spf_fehler(BIS_speicher_t *speicher, BIS_text_t text, g32 kennung)
{
    SPF_fehler_t *erg = speicher->Anfordern(speicher, sizeof(SPF_fehler_t));

    erg->text = text;
    erg->kennung = kennung;

    return erg;
}

