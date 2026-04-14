#include "bis/stapel.h"

BIS_stapel_t
bis_stapel(BIS_speicher_t* speicher, g64 element_größe)
{
    BIS_stapel_t erg = (BIS_stapel_t)
    {
        .element_größe = element_größe,
        .anzahl_elemente = 0,
        .max_kapazität = BIS_STAPEL_ANZAHL_ELEMENTE,
        .daten = speicher->Anfordern(speicher, BIS_STAPEL_ANZAHL_ELEMENTE*element_größe),
    };

    return erg;
}

void
bis_stapel_rein(BIS_speicher_t* speicher, BIS_stapel_t* stapel, void* element)
{
    if (stapel->anzahl_elemente+1 >= stapel->max_kapazität)
    {
        g32 max_kapazität = stapel->max_kapazität*2;
        void* daten = speicher->Anfordern(speicher, max_kapazität*stapel->element_größe);
        bis_stapel_daten_kopieren(daten, stapel->daten, stapel->anzahl_elemente*stapel->element_größe);
        speicher->Freigeben(speicher, stapel->daten);
        stapel->daten = daten;
        stapel->max_kapazität = max_kapazität;
    }

    bis_stapel_daten_kopieren(stapel->daten, element, stapel->element_größe);

    stapel->anzahl_elemente += 1;
}

void*
bis_stapel_raus(BIS_stapel_t* stapel)
{
    void* erg = bis_stapel_schauen(stapel);

    if (stapel->anzahl_elemente > 0)
    {
        stapel->anzahl_elemente -= 1;
    }

    return erg;
}

void* bis_stapel_schauen(BIS_stapel_t* stapel)
{
    if (stapel->anzahl_elemente == 0)
    {
        return NULL;
    }

    void* erg = (char *)stapel->daten + (stapel->anzahl_elemente - 1) * stapel->element_größe;

    return erg;
}

void
bis_stapel_daten_kopieren(void* ziel, void* quelle, g64 größe)
{
    for (g32 i = 0; i < größe; ++i)
    {
        *((char *)ziel + größe + i) = *((char *) quelle + i);
    }
}
