#include "spf/zone.h"
#include "bis/feld.h"
#include "spf/datentyp.h"

SEM_zone_t*
spf_sem_zone(BIS_speicher_t* speicher, BIS_text_t name, SEM_zone_t* über)
{
    SEM_zone_t* erg = speicher->Anfordern(speicher, sizeof(SEM_zone_t));

    if (erg)
    {
        erg->name = name;
        erg->über = über;
        erg->symbole = bis_feld_zgr(speicher, sizeof(SEM_symbol_t));
    }

    return erg;
}

SEM_symbol_t *
spf_sem_zone_symbol(SEM_zone_t* zone, g32 index)
{
    SEM_symbol_t* sym = bis_feld_zgr_element(zone->symbole, index);
    return sym;
}

struct SEM_symbol_t*
spf_sem_zone_symbol_registrieren(BIS_speicher_t* speicher, SEM_zone_t* zone, BIS_text_t name, struct SEM_symbol_t* symbol)
{
    if (spf_sem_zone_symbol_ist_registriert(zone, name))
    {
        return NULL;
    }

    SEM_symbol_t* erg = bis_feld_zgr_hinzufügen(speicher, &zone->symbole, symbol);
    return erg;
}

w32
spf_sem_zone_symbol_ist_registriert(SEM_zone_t* zone, BIS_text_t name)
{
    g32 anzahl_elemente = bis_feld_anzahl(zone->symbole);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SEM_symbol_t* sym = spf_sem_zone_symbol(zone, i);
        if (bis_text_ist_gleich(sym->name, name))
        {
            return true;
        }
    }

    return false;
}

SEM_symbol_t*
spf_sem_zone_symbol_suchen(SEM_zone_t* zone, BIS_text_t name, w32 über_suche)
{
    SEM_zone_t* z = zone;

    while (z != NULL)
    {
        g32 anzahl_elemente = bis_feld_anzahl(z->symbole);
        for (g32 i = 0; i < anzahl_elemente; ++i)
        {
            SEM_symbol_t* sym = spf_sem_zone_symbol(z, i);
            if (bis_text_ist_gleich(sym->name, name))
            {
                return sym;
            }
        }

        z = z->über;
    }

    return NULL;
}

