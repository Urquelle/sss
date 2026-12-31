#include "spf/zone.h"
#include "bis/feld.h"
#include "spf/datentyp.h"
#include "spf/symbol.h"

SEM_zone_t*
spf_sem_zone(BIS_speicher_t* speicher, BIS_text_t name, SEM_zone_t* über)
{
    if (speicher == NULL)
    {
        return NULL;
    }

    SEM_zone_t* erg = speicher->Anfordern(speicher, sizeof(SEM_zone_t));
    if (erg != NULL)
    {
        erg->name = name;
        erg->modulkennung = bis_text("");
        erg->über = über;
        erg->ist_routine = false;
        erg->ist_lambda = false;
        erg->nur_mitglieder = false;
        erg->symbole = bis_feld_zgr(speicher, sizeof(SEM_symbol_t));
        erg->schranken = bis_feld_zgr(speicher, sizeof(SEM_schranke_t));
        erg->index = bis_tabelle_erstellen(speicher);
        bis_tabelle_init(speicher, erg->index, 16);
    }

    return erg;
}

BIS_text_t
spf_sem_zone_modulkennung(const SEM_zone_t* zone)
{
    while (zone != NULL && zone->modulkennung.größe == 0)
    {
        zone = zone->über;
    }
    return zone != NULL ? zone->modulkennung : bis_text("");
}

SEM_symbol_t*
spf_sem_zone_symbol(SEM_zone_t* zone, g32 index)
{
    if (zone == NULL)
    {
        return NULL;
    }

    return (SEM_symbol_t*)bis_feld_zgr_element(zone->symbole, index);
}

struct SEM_symbol_t*
spf_sem_zone_symbol_registrieren(BIS_speicher_t* speicher, SEM_zone_t* zone, BIS_text_t name, struct SEM_symbol_t* symbol)
{
    if (speicher == NULL || zone == NULL || symbol == NULL)
    {
        return NULL;
    }

    if (spf_sem_zone_symbol_ist_registriert(zone, name))
    {
        return NULL;
    }

    SEM_symbol_t* erg = (SEM_symbol_t*)bis_feld_zgr_hinzufügen(speicher, &zone->symbole, symbol);
    if (erg != NULL && zone->index != NULL)
    {
        bis_tabelle_setzen(speicher, zone->index, name, erg);
    }

    return erg;
}

void
spf_sem_zone_symbol_voranstellen(BIS_speicher_t* speicher, SEM_zone_t* zone, struct SEM_symbol_t* symbol)
{
    if (speicher != NULL && zone != NULL && zone->index != NULL && symbol != NULL)
    {
        bis_tabelle_setzen(speicher, zone->index, symbol->name, symbol);
    }
}

w32
spf_sem_zone_symbol_ist_registriert(SEM_zone_t* zone, BIS_text_t name)
{
    if (zone == NULL || zone->index == NULL)
    {
        return false;
    }

    return bis_tabelle_enthält(zone->index, name);
}

SEM_symbol_t*
spf_sem_zone_symbol_suchen(SEM_zone_t* zone, BIS_text_t name, w32 über_suche)
{
    SEM_zone_t* z = zone;

    while (z != NULL)
    {
        if (z->index != NULL && !(über_suche && z->nur_mitglieder))
        {
            SEM_symbol_t* gefunden = (SEM_symbol_t*)bis_tabelle_suchen(z->index, name);
            if (gefunden != NULL)
            {
                return gefunden;
            }
        }

        if (!über_suche)
        {
            break;
        }

        z = z->über;
    }

    return NULL;
}
