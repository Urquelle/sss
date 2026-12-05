#include "spf/fehler.h"

SPF_fehler_t*
spf_fehler(BIS_speicher_t* speicher, BIS_text_t text, g32 kennung)
{
    return spf_fehler_mit_schwere(speicher, text, kennung, SPF_DIAGNOSTIK_SCHWERE_FEHLER);
}

SPF_fehler_t*
spf_fehler_mit_schwere(BIS_speicher_t* speicher, BIS_text_t text, g32 kennung, SPF_diagnostik_schwere_e schwere)
{
    SPF_fehler_t* erg = speicher->Anfordern(speicher, sizeof(SPF_fehler_t));
    if (erg == NULL)
    {
        return NULL;
    }

    erg->text = text;
    erg->kennung = kennung;
    erg->schwere = schwere;

    return erg;
}

