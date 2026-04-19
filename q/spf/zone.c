#include "spf/zone.h"
#include "bis/feld.h"
#include "spf/datentyp.h"

SPF_sem_zone_t*
spf_sem_zone(BIS_speicher_t* speicher, BIS_text_t name, SPF_sem_zone_t* über)
{
    SPF_sem_zone_t* erg = speicher->Anfordern(speicher, sizeof(SPF_sem_zone_t));

    if (erg)
    {
        erg->name = name;
        erg->über = über;
        erg->symbole = bis_feld_zgr(speicher, sizeof(SPF_sem_symbol_t));
    }

    return erg;
}

SPF_sem_symbol_t *
spf_sem_zone_symbol(SPF_sem_zone_t* zone, g32 index)
{
    SPF_sem_symbol_t* sym = bis_feld_zgr_element(zone->symbole, index);
    return sym;
}

struct SPF_sem_symbol_t*
spf_sem_zone_symbol_registrieren(BIS_speicher_t* speicher, SPF_sem_zone_t* zone, BIS_text_t name, struct SPF_sem_symbol_t* symbol)
{
    if (spf_sem_zone_symbol_ist_registriert(zone, name))
    {
        return NULL;
    }

    SPF_sem_symbol_t* erg = bis_feld_zgr_hinzufügen(speicher, &zone->symbole, symbol);
    return erg;
}

w32
spf_sem_zone_symbol_ist_registriert(SPF_sem_zone_t* zone, BIS_text_t name)
{
    g32 anzahl_elemente = bis_feld_anzahl(zone->symbole);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SPF_sem_symbol_t* sym = spf_sem_zone_symbol(zone, i);
        if (bis_text_ist_gleich(sym->name, name))
        {
            return true;
        }
    }

    return false;
}

SPF_sem_symbol_t*
spf_sem_zone_symbol_suchen(SPF_sem_zone_t* zone, BIS_text_t name, w32 über_suche)
{
    SPF_sem_zone_t* z = zone;

    while (z != NULL)
    {
        g32 anzahl_elemente = bis_feld_anzahl(z->symbole);
        for (g32 i = 0; i < anzahl_elemente; ++i)
        {
            SPF_sem_symbol_t* sym = spf_sem_zone_symbol(z, i);
            if (bis_text_ist_gleich(sym->name, name))
            {
                return sym;
            }
        }

        z = z->über;
    }

    return NULL;
}

