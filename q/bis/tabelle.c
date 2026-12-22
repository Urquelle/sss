#include "bis/tabelle.h"

#define BIS_TABELLE_STANDARD_KAPAZITÄT 64

static g32
bis_tabelle_nächste_zweierpotenz(g32 wert)
{
    g32 erg = 16;
    while (erg < wert && erg < (1 << 29))
    {
        erg <<= 1;
    }
    return erg;
}

n64
bis_tabelle_hash_bytes(const void* daten, g64 größe)
{
    // FNV-1a 64-Bit
    n64 hash = 14695981039346656037ULL;
    const n8* bytes = (const n8*)daten;
    if (bytes == NULL || größe <= 0)
    {
        return hash;
    }

    for (g64 i = 0; i < größe; ++i)
    {
        hash ^= (n64)bytes[i];
        hash *= 1099511628211ULL;
    }

    return hash;
}

n64
bis_tabelle_hash_text(BIS_text_t schlüssel)
{
    return bis_tabelle_hash_bytes(schlüssel.daten, schlüssel.größe);
}

BIS_tabelle_t*
bis_tabelle_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }

    BIS_tabelle_t* erg = speicher->Anfordern(speicher, sizeof(BIS_tabelle_t));
    return erg;
}

void
bis_tabelle_init(BIS_speicher_t* speicher, BIS_tabelle_t* tabelle, g32 anfangs_kapazität)
{
    if (speicher == NULL || tabelle == NULL)
    {
        return;
    }

    g32 kap = anfangs_kapazität > 0
        ? bis_tabelle_nächste_zweierpotenz(anfangs_kapazität)
        : BIS_TABELLE_STANDARD_KAPAZITÄT;

    tabelle->einträge = NULL;
    tabelle->kapazität = 0;
    tabelle->anzahl = 0;
    tabelle->anfangs_kapazität = kap;
}

static w32
bis_tabelle_vergrößern(BIS_speicher_t* speicher, BIS_tabelle_t* tabelle)
{
    if (speicher == NULL || tabelle == NULL || tabelle->kapazität >= (1 << 29))
    {
        return false;
    }

    g32 erste = tabelle->anfangs_kapazität > 0 ? tabelle->anfangs_kapazität : BIS_TABELLE_STANDARD_KAPAZITÄT;
    g32 neue_kap = tabelle->kapazität > 0 ? tabelle->kapazität * 2 : erste;
    BIS_tabelle_eintrag_t* neue_einträge = speicher->Anfordern(
        speicher,
        (g64)neue_kap * (g64)sizeof(BIS_tabelle_eintrag_t));
    if (neue_einträge == NULL)
    {
        return false;
    }

    n64 maske = (n64)(neue_kap - 1);
    for (g32 i = 0; i < tabelle->kapazität; ++i)
    {
        if (!tabelle->einträge[i].belegt)
        {
            continue;
        }

        n64 idx = tabelle->einträge[i].hash & maske;
        while (neue_einträge[idx].belegt)
        {
            idx = (idx + 1) & maske;
        }
        neue_einträge[idx] = tabelle->einträge[i];
    }

    tabelle->einträge = neue_einträge;
    tabelle->kapazität = neue_kap;
    return true;
}

w32
bis_tabelle_setzen(BIS_speicher_t* speicher, BIS_tabelle_t* tabelle, BIS_text_t schlüssel, void* wert)
{
    if (speicher == NULL || tabelle == NULL)
    {
        return false;
    }

    if (tabelle->kapazität == 0 || (tabelle->anzahl + 1) * 10 >= tabelle->kapazität * 7)
    {
        if (!bis_tabelle_vergrößern(speicher, tabelle))
        {
            return false;
        }
    }

    n64 hash = bis_tabelle_hash_text(schlüssel);
    n64 maske = (n64)(tabelle->kapazität - 1);
    n64 idx = hash & maske;

    for (;;)
    {
        BIS_tabelle_eintrag_t* e = &tabelle->einträge[idx];
        if (!e->belegt)
        {
            e->schlüssel = schlüssel;
            e->hash = hash;
            e->wert = wert;
            e->belegt = true;
            tabelle->anzahl += 1;
            return true;
        }

        if (e->hash == hash && bis_text_ist_gleich(e->schlüssel, schlüssel))
        {
            e->wert = wert;
            return true;
        }

        idx = (idx + 1) & maske;
    }
}

void*
bis_tabelle_suchen(BIS_tabelle_t* tabelle, BIS_text_t schlüssel)
{
    if (tabelle == NULL || tabelle->einträge == NULL || tabelle->kapazität <= 0 || tabelle->anzahl == 0)
    {
        return NULL;
    }

    n64 hash = bis_tabelle_hash_text(schlüssel);
    n64 maske = (n64)(tabelle->kapazität - 1);
    n64 idx = hash & maske;

    for (g32 schritte = 0; schritte < tabelle->kapazität; ++schritte)
    {
        BIS_tabelle_eintrag_t* e = &tabelle->einträge[idx];
        if (!e->belegt)
        {
            return NULL;
        }

        if (e->hash == hash && bis_text_ist_gleich(e->schlüssel, schlüssel))
        {
            return e->wert;
        }

        idx = (idx + 1) & maske;
    }

    return NULL;
}

w32
bis_tabelle_enthält(BIS_tabelle_t* tabelle, BIS_text_t schlüssel)
{
    if (tabelle == NULL || tabelle->einträge == NULL || tabelle->kapazität <= 0 || tabelle->anzahl == 0)
    {
        return false;
    }

    n64 hash = bis_tabelle_hash_text(schlüssel);
    n64 maske = (n64)(tabelle->kapazität - 1);
    n64 idx = hash & maske;

    for (g32 schritte = 0; schritte < tabelle->kapazität; ++schritte)
    {
        BIS_tabelle_eintrag_t* e = &tabelle->einträge[idx];
        if (!e->belegt)
        {
            return false;
        }

        if (e->hash == hash && bis_text_ist_gleich(e->schlüssel, schlüssel))
        {
            return true;
        }

        idx = (idx + 1) & maske;
    }

    return false;
}
