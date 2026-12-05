#include "bis/kette.h"

void
bis_kette_init(BIS_kette_t* kette)
{
    if (kette == NULL)
    {
        return;
    }

    kette->anzahl_elemente = 0;
    kette->stamm = NULL;
    kette->ende = NULL;
}

n32
bis_kette_anzahl_elemente(BIS_kette_t kette)
{
    return kette.anzahl_elemente;
}

w32
bis_kette_element_hinzufügen(BIS_speicher_t* speicher, BIS_kette_t* kette, void* daten)
{
    if (speicher == NULL || kette == NULL)
    {
        return false;
    }

    BIS_kette_eintrag_t* eintrag = speicher->Anfordern(speicher, sizeof(BIS_kette_eintrag_t));
    if (eintrag == NULL)
    {
        return false;
    }

    eintrag->daten = daten;
    eintrag->vorgänger = NULL;
    eintrag->nachfolger = NULL;

    if (kette->stamm == NULL)
    {
        kette->stamm = eintrag;
        kette->ende = eintrag;
        kette->anzahl_elemente = 1;
        return true;
    }

    eintrag->vorgänger = kette->ende;
    kette->ende->nachfolger = eintrag;
    kette->ende = eintrag;
    kette->anzahl_elemente += 1;

    return true;
}