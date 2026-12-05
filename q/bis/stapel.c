#include "bis/stapel.h"

#include <string.h>

BIS_stapel_t
bis_stapel(BIS_speicher_t* speicher, g64 element_größe)
{
    BIS_stapel_t erg = (BIS_stapel_t)
    {
        .element_größe = element_größe,
        .anzahl_elemente = 0,
        .max_kapazität = BIS_STAPEL_ANZAHL_ELEMENTE,
        .daten = speicher != NULL && element_größe > 0
            ? speicher->Anfordern(speicher, (g64)BIS_STAPEL_ANZAHL_ELEMENTE * element_größe)
            : NULL,
    };

    return erg;
}

void
bis_stapel_rein(BIS_speicher_t* speicher, BIS_stapel_t* stapel, void* element)
{
    if (speicher == NULL || stapel == NULL || element == NULL || stapel->element_größe <= 0)
    {
        return;
    }

    if (stapel->anzahl_elemente >= stapel->max_kapazität)
    {
        if (stapel->max_kapazität > (INT32_MAX / 2))
        {
            return;
        }

        g32 max_kapazität = stapel->max_kapazität > 0
            ? stapel->max_kapazität * 2
            : BIS_STAPEL_ANZAHL_ELEMENTE;
        void* daten = speicher->Anfordern(speicher, (g64)max_kapazität * stapel->element_größe);
        if (daten == NULL)
        {
            return;
        }

        if (stapel->daten != NULL && stapel->anzahl_elemente > 0)
        {
            bis_stapel_daten_kopieren(daten, stapel->daten, (g64)stapel->anzahl_elemente * stapel->element_größe);
            speicher->Freigeben(speicher, stapel->daten);
        }

        stapel->daten = daten;
        stapel->max_kapazität = max_kapazität;
    }

    if (stapel->daten == NULL)
    {
        return;
    }

    void* ziel = (char*)stapel->daten + ((g64)stapel->anzahl_elemente * stapel->element_größe);
    bis_stapel_daten_kopieren(ziel, element, stapel->element_größe);

    stapel->anzahl_elemente += 1;
}

void*
bis_stapel_raus(BIS_stapel_t* stapel)
{
    if (stapel == NULL || stapel->anzahl_elemente <= 0)
    {
        return NULL;
    }

    void* erg = bis_stapel_schauen(stapel);
    stapel->anzahl_elemente -= 1;

    return erg;
}

void*
bis_stapel_schauen(BIS_stapel_t* stapel)
{
    if (stapel == NULL || stapel->daten == NULL || stapel->anzahl_elemente <= 0)
    {
        return NULL;
    }

    void* erg = (char*)stapel->daten + ((g64)(stapel->anzahl_elemente - 1) * stapel->element_größe);
    return erg;
}

void
bis_stapel_daten_kopieren(void* ziel, void* quelle, g64 größe)
{
    if (ziel == NULL || quelle == NULL || größe <= 0)
    {
        return;
    }

    memcpy(ziel, quelle, (size_t)größe);
}
