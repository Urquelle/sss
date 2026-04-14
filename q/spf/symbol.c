#include "spf/symbol.h"
#include "spf/datentyp.h"
#include "spf/zone.h"

SPF_sem_symbol_t*
spf_sem_symbol_datentyp(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 art, g32 status, BIS_text_t name, SPF_sem_datentyp_t* datentyp)
{
    SPF_sem_symbol_t *erg = speicher->Anfordern(speicher, sizeof(SPF_sem_symbol_t));

    erg->art      = art;
    erg->status   = status;
    erg->name     = name;
    erg->datentyp = datentyp;
    erg->zone     = spf_sem_zone(speicher, name, NULL);
    erg->spanne   = spanne;

    return erg;
}

SPF_sem_symbol_t *
spf_sem_symbol_zone(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 art, g32 status, BIS_text_t name, SPF_sem_zone_t* zone)
{
    SPF_sem_symbol_t *erg = speicher->Anfordern(speicher, sizeof(SPF_sem_symbol_t));

    erg->art      = art;
    erg->status   = status;
    erg->name     = name;
    erg->datentyp = NULL;
    erg->zone     = zone;
    erg->spanne   = spanne;

    return erg;
}

