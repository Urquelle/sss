#include "spf/symbol.h"

#include "spf/datentyp.h"
#include "spf/zone.h"

SEM_symbol_t*
spf_sem_symbol_eigenes(SEM_symbol_t* symbol)
{
    while (symbol != NULL && symbol->ist_lokal_eingebunden)
    {
        symbol = symbol->überladung_nächste;
    }
    return symbol;
}

SEM_symbol_t*
sem_symbol_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 art)
{
    SEM_symbol_t* erg = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
    if (erg == NULL)
    {
        return NULL;
    }

    erg->art      = art;
    erg->status   = SYM_BEHANDELT;
    erg->name     = bis_text("<ungültig>");
    erg->datentyp = NULL;
    erg->zone     = NULL;
    erg->spanne   = spanne;
    erg->knoten   = NULL;
    erg->hat_konst_wert = false;
    erg->konst_ganz_wert = 0;
    erg->ist_platzhalter = false;
    erg->konst_ausdruck = NULL;

    return erg;
}

SEM_symbol_t
sem_symbol_datentyp(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 art, g32 status, BIS_text_t name, SEM_datentyp_t* datentyp)
{
    // Nur Typen mit eigenem Namensraum (Schablone, Variante, Vertrag) erhalten eine Zone — spart ~40 KB pro Variable!
    SEM_zone_t* symbol_zone = NULL;
    if (art == SYM_DATENTYP && datentyp != NULL &&
        (datentyp->art == SPF_DATENTYP_ART_SCHABLONE ||
         datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG ||
         datentyp->art == SPF_DATENTYP_ART_VARIANTE ||
         datentyp->art == SPF_DATENTYP_ART_VERTRAG))
    {
        symbol_zone = spf_sem_zone(speicher, name, NULL);
    }

    SEM_symbol_t erg = (SEM_symbol_t)
    {
        .art      = art,
        .status   = status,
        .name     = name,
        .datentyp = datentyp,
        .zone     = symbol_zone,
        .spanne   = spanne,
        .knoten   = NULL,
    };

    return erg;
}

SEM_symbol_t*
sem_symbol_zone(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 art, g32 status, BIS_text_t name, SEM_zone_t* zone)
{
    SEM_symbol_t* erg = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
    if (erg == NULL)
    {
        return NULL;
    }

    erg->art      = art;
    erg->status   = status;
    erg->name     = name;
    erg->datentyp = NULL;
    erg->zone     = zone;
    erg->spanne   = spanne;
    erg->knoten   = NULL;
    erg->hat_konst_wert = false;
    erg->konst_ganz_wert = 0;
    erg->ist_platzhalter = false;
    erg->konst_ausdruck = NULL;

    return erg;
}
