#include "spf/symbol.h"
#include "spf/datentyp.h"
#include "spf/zone.h"

w32
spf_symbol_gültig(SPF_sem_symbol_t* symbol)
{
    w32 erg = (symbol != NULL) && (symbol->art != SPF_SYM_UNGÜLTIG);
    return erg;
}

SPF_sem_symbol_t*
spf_sem_symbol_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 art)
{
    SPF_sem_symbol_t *erg = speicher->Anfordern(speicher, sizeof(SPF_sem_symbol_t));

    erg->art      = art;
    erg->status   = SPF_SYM_BEHANDELT;
    erg->name     = bis_text("<ungültig>");
    erg->datentyp = NULL;
    erg->spanne   = spanne;

    return erg;
}

SPF_sem_symbol_t
spf_sem_symbol_datentyp(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 art, g32 status, BIS_text_t name, SPF_sem_datentyp_t* datentyp)
{
    SPF_sem_symbol_t erg = (SPF_sem_symbol_t)
    {
        .art      = art,
        .status   = status,
        .name     = name,
        .datentyp = datentyp,
        .zone     = spf_sem_zone(speicher, name, NULL),
        .spanne   = spanne,
    };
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

