#include "bis/intern.h"

#include <string.h>

BIS_intern_t*
bis_intern_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }

    return speicher->Anfordern(speicher, sizeof(BIS_intern_t));
}

void
bis_intern_init(BIS_speicher_t* speicher, BIS_intern_t* intern, g32 anfangs_kapazität)
{
    if (speicher == NULL || intern == NULL)
    {
        return;
    }

    bis_tabelle_init(speicher, &intern->tabelle, anfangs_kapazität > 0 ? anfangs_kapazität : 256);
}

BIS_text_t
bis_intern_bereich(BIS_speicher_t* speicher, BIS_intern_t* intern, const char* daten, g64 größe)
{
    BIS_text_t leer = { .daten = "", .größe = 0, .länge = 0 };
    if (speicher == NULL || intern == NULL || daten == NULL || größe <= 0)
    {
        return leer;
    }

    BIS_text_t such_slice = {
        .daten = (char*)daten,
        .größe = größe,
        .länge = 0,
    };

    BIS_text_t* vorhanden = (BIS_text_t*)bis_tabelle_suchen(&intern->tabelle, such_slice);
    if (vorhanden != NULL)
    {
        return *vorhanden;
    }

    char* kopie = speicher->Anfordern(speicher, größe + 1);
    if (kopie == NULL)
    {
        return leer;
    }

    memcpy(kopie, daten, (size_t)größe);
    kopie[größe] = '\0';

    BIS_text_t* gespeichert = speicher->Anfordern(speicher, sizeof(BIS_text_t));
    if (gespeichert == NULL)
    {
        return leer;
    }

    gespeichert->daten = kopie;
    gespeichert->größe = größe;
    gespeichert->länge = bis_text_länge(*gespeichert);

    bis_tabelle_setzen(speicher, &intern->tabelle, *gespeichert, gespeichert);
    return *gespeichert;
}

BIS_text_t
bis_intern_text(BIS_speicher_t* speicher, BIS_intern_t* intern, BIS_text_t text)
{
    return bis_intern_bereich(speicher, intern, text.daten, text.größe);
}

BIS_text_t
bis_intern_cstr(BIS_speicher_t* speicher, BIS_intern_t* intern, const char* text)
{
    if (text == NULL)
    {
        return (BIS_text_t){ .daten = "", .größe = 0, .länge = 0 };
    }

    return bis_intern_bereich(speicher, intern, text, (g64)strlen(text));
}
