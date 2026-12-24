#include "bis/segment_feld.h"

#include <string.h>

static n32
bis_sf_höchstes_bit_n64(n64 wert)
{
#if defined(__clang__) || defined(__GNUC__)
    return 63u - (n32)__builtin_clzll((unsigned long long)wert);
#else
    n32 bit = 0;
    while (wert > 1)
    {
        wert >>= 1;
        bit += 1;
    }
    return bit;
#endif
}

static void
bis_sf_index_auflösen(n64 index, n32* segment_idx, n64* lokaler_idx)
{
    n64 verschoben = index + BIS_SEGMENT_FELD_BASIS_GRÖSSE;
    n32 höchstes_bit = bis_sf_höchstes_bit_n64(verschoben);
    *segment_idx = höchstes_bit - BIS_SEGMENT_FELD_BASIS_POTENZ;
    *lokaler_idx = verschoben - (1ULL << höchstes_bit);
}

static n64
bis_sf_segment_kapazität(n32 segment_idx)
{
    return 1ULL << (segment_idx + BIS_SEGMENT_FELD_BASIS_POTENZ);
}

static w32
bis_sf_segment_anlegen(BIS_speicher_t* speicher, BIS_segment_feld_basis_t* feld)
{
    if (speicher == NULL || feld == NULL || feld->element_größe == 0)
    {
        return false;
    }

    if (feld->anzahl_segmente >= BIS_SEGMENT_FELD_MAX_SEGMENTE)
    {
        return false;
    }

    n32 seg_idx = feld->anzahl_segmente;
    n64 seg_elemente = bis_sf_segment_kapazität(seg_idx);
    n64 byte_größe = seg_elemente * (n64)feld->element_größe;

    void* speicher_block = speicher->Anfordern(speicher, (g64)byte_größe);
    if (speicher_block == NULL)
    {
        return false;
    }

    feld->segmente[seg_idx] = speicher_block;
    feld->anzahl_segmente += 1;
    feld->kapazität += seg_elemente;

    return true;
}

BIS_segment_feld_basis_t*
bis_segment_feld_basis_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }

    BIS_segment_feld_basis_t* erg = (BIS_segment_feld_basis_t*)speicher->Anfordern(
        speicher, (g64)sizeof(BIS_segment_feld_basis_t));
    if (erg != NULL)
    {
        memset(erg, 0, sizeof(BIS_segment_feld_basis_t));
    }
    return erg;
}

void
bis_segment_feld_basis_init(BIS_segment_feld_basis_t* feld, n32 element_größe)
{
    if (feld == NULL)
    {
        return;
    }

    memset(feld, 0, sizeof(BIS_segment_feld_basis_t));
    feld->element_größe = element_größe;
}

// Platz für ein weiteres Element, noch mit altem Inhalt
static void*
bis_sf_platz_anfügen(BIS_speicher_t* speicher, BIS_segment_feld_basis_t* feld, n32 element_größe)
{
    if (speicher == NULL || feld == NULL || element_größe == 0)
    {
        return NULL;
    }

    if (feld->element_größe == 0)
    {
        feld->element_größe = element_größe;
    }
    else if (feld->element_größe != element_größe)
    {
        return NULL;
    }

    if (feld->anzahl >= feld->kapazität)
    {
        if (!bis_sf_segment_anlegen(speicher, feld))
        {
            return NULL;
        }
    }

    n32 seg_idx = 0;
    n64 lokaler_idx = 0;
    bis_sf_index_auflösen(feld->anzahl, &seg_idx, &lokaler_idx);

    feld->anzahl += 1;
    return (n8*)feld->segmente[seg_idx] + lokaler_idx * (n64)feld->element_größe;
}

void*
bis_segment_feld_basis_anfügen(
    BIS_speicher_t* speicher,
    BIS_segment_feld_basis_t* feld,
    n32 element_größe)
{
    void* ziel = bis_sf_platz_anfügen(speicher, feld, element_größe);
    if (ziel != NULL)
    {
        memset(ziel, 0, element_größe);
    }
    return ziel;
}

void*
bis_segment_feld_basis_hinzufügen(
    BIS_speicher_t* speicher,
    BIS_segment_feld_basis_t* feld,
    n32 element_größe,
    const void* element)
{
    if (element == NULL)
    {
        return NULL;
    }

    void* ziel = bis_sf_platz_anfügen(speicher, feld, element_größe);
    if (ziel == NULL)
    {
        return NULL;
    }

    memcpy(ziel, element, element_größe);
    return ziel;
}

void*
bis_segment_feld_basis_element(const BIS_segment_feld_basis_t* feld, n64 index)
{
    if (feld == NULL || index >= feld->anzahl || feld->element_größe == 0)
    {
        return NULL;
    }

    n32 seg_idx = 0;
    n64 lokaler_idx = 0;
    bis_sf_index_auflösen(index, &seg_idx, &lokaler_idx);

    if (seg_idx >= feld->anzahl_segmente || feld->segmente[seg_idx] == NULL)
    {
        return NULL;
    }

    return (n8*)feld->segmente[seg_idx] + lokaler_idx * (n64)feld->element_größe;
}

w32
bis_segment_feld_basis_entfernen_ende(BIS_segment_feld_basis_t* feld)
{
    if (feld == NULL || feld->anzahl == 0)
    {
        return false;
    }

    feld->anzahl -= 1;
    return true;
}

w32
bis_segment_feld_basis_reservieren(
    BIS_speicher_t* speicher,
    BIS_segment_feld_basis_t* feld,
    n32 element_größe,
    n64 ziel_kapazität)
{
    if (speicher == NULL || feld == NULL || element_größe == 0)
    {
        return false;
    }

    if (feld->element_größe == 0)
    {
        feld->element_größe = element_größe;
    }
    else if (feld->element_größe != element_größe)
    {
        return false;
    }

    while (feld->kapazität < ziel_kapazität)
    {
        if (!bis_sf_segment_anlegen(speicher, feld))
        {
            return false;
        }
    }

    return true;
}

void
bis_segment_feld_basis_leeren(BIS_segment_feld_basis_t* feld)
{
    if (feld == NULL)
    {
        return;
    }

    feld->anzahl = 0;
}

n64
bis_segment_feld_basis_anzahl(const BIS_segment_feld_basis_t* feld)
{
    if (feld == NULL)
    {
        return 0;
    }

    return feld->anzahl;
}
