#include "spf/fehler.h"

SPF_fehler_t *
spf_fehler(BIS_speicher_t *speicher, BIS_text_t text)
{
    SPF_fehler_t *erg = speicher->Anfordern(speicher, sizeof(SPF_fehler_t));

    erg->text = text;
    erg->kennung = 0;

    return erg;
}

