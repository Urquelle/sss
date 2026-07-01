#include "spf/symbol.h"

#include "spf/datentyp.h"
#include "spf/zone.h"

SEM_symbol_t*
sem_symbol_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 art)
{
    SEM_symbol_t* erg = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));

    erg->art          = art;
    erg->status       = SYM_BEHANDELT;
    erg->name         = bis_text("<ungültig>");
    erg->datentyp     = NULL;
    erg->spanne       = spanne;
    erg->knoten = NULL;

    return erg;
}

SEM_symbol_t
sem_symbol_datentyp(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 art, g32 status, BIS_text_t name, SEM_datentyp_t* datentyp)
{
    SEM_symbol_t erg = (SEM_symbol_t) {
        .art      = art,
        .status   = status,
        .name     = name,
        .datentyp = datentyp,
        .zone     = spf_sem_zone(speicher, name, NULL),
        .spanne   = spanne,
        .knoten = NULL
    };
    return erg;
}

SEM_symbol_t*
sem_symbol_zone(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 art, g32 status, BIS_text_t name, SEM_zone_t* zone)
{
    SEM_symbol_t* erg = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));

    erg->art          = art;
    erg->status       = status;
    erg->name         = name;
    erg->datentyp     = NULL;
    erg->zone         = zone;
    erg->spanne       = spanne;

    return erg;
}
