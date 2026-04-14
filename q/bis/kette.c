#include "bis/kette.h"

void
bis_kette_init(BIS_kette_t* kette)
{
    kette->anzahl_elemente = 0;
    kette->stamm = NULL;
    kette->ende = NULL;
}

n32
bis_kette_anzahl_elemente(BIS_kette_t kette)
{
    n32 erg = kette.anzahl_elemente;
    return erg;
}

w32
bis_kette_element_hinzufügen(BIS_speicher_t* speicher, BIS_kette_t* kette, void* daten)
{
    BIS_kette_eintrag_t* eintrag = speicher->Anfordern(speicher, sizeof(BIS_kette_eintrag_t));
    eintrag->daten = daten;

    if (kette->stamm == NULL)
    {
        kette->stamm = eintrag;
        kette->ende = kette->stamm;
        return true;
    }

    eintrag->vorgänger = kette->ende;
    kette->ende->nachfolger = eintrag;
    kette->ende = eintrag;

    return true;
}