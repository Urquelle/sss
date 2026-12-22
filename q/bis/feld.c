#include "bis/feld.h"
#include "bis/speicher.h"

#include <string.h>

static BIS_feld_block_t*
bis_feld_block_mit_anzahl(BIS_speicher_t* speicher, g32 element_größe, g32 max_anzahl)
{
    if (speicher == NULL || element_größe <= 0)
    {
        return NULL;
    }

    BIS_feld_block_t* erg = speicher->Anfordern(speicher, sizeof(BIS_feld_block_t));
    if (erg == NULL)
    {
        return NULL;
    }

    erg->element_größe = element_größe;
    erg->anzahl = 0;
    erg->max_anzahl = max_anzahl;
    erg->daten = NULL;
    erg->vorgänger = NULL;
    erg->nachfolger = NULL;

    return erg;
}

// Holt den Platz für die Elemente, falls der Block noch keinen hat
static w32
bis_feld_block_belegen(BIS_speicher_t* speicher, BIS_feld_block_t* block)
{
    if (block->daten == NULL && speicher != NULL)
    {
        block->daten = speicher->Anfordern(speicher, (g64)block->element_größe * (g64)block->max_anzahl);
    }
    return block->daten != NULL;
}

BIS_feld_block_t*
bis_feld_block(BIS_speicher_t* speicher, g32 element_größe)
{
    return bis_feld_block_mit_anzahl(speicher, element_größe, BIS_FELD_BLOCK_START_ANZAHL);
}

// Nachbar eines vollen Blocks
static BIS_feld_block_t*
bis_feld_block_folge(BIS_speicher_t* speicher, const BIS_feld_block_t* voll)
{
    g32 anzahl = voll->max_anzahl < BIS_FELD_BLOCK_MAX_ANZAHL / 2
        ? voll->max_anzahl * 2
        : BIS_FELD_BLOCK_MAX_ANZAHL;
    return bis_feld_block_mit_anzahl(speicher, voll->element_größe, anzahl);
}

void*
bis_feld_block_zgr_hinzufügen(BIS_speicher_t* speicher, BIS_feld_block_t* block, void* element)
{
    if (block == NULL || block->anzahl >= block->max_anzahl || !bis_feld_block_belegen(speicher, block))
    {
        return NULL;
    }

    void* ziel = (g8*)block->daten + ((g64)block->anzahl * (g64)block->element_größe);
    bis_speicher_kopieren(ziel, element, block->element_größe);
    block->anzahl += 1;

    return ziel;
}

void
bis_feld_block_g32_hinzufügen(BIS_speicher_t* speicher, BIS_feld_block_t* block, g32 element)
{
    if (block == NULL || block->anzahl >= block->max_anzahl || !bis_feld_block_belegen(speicher, block))
    {
        return;
    }

    void* ziel = (g32*)block->daten + block->anzahl;
    bis_speicher_kopieren(ziel, &element, block->element_größe);
    block->anzahl += 1;
}

BIS_feld_t
bis_feld_zgr(BIS_speicher_t* speicher, g32 element_größe)
{
    BIS_feld_t erg = {0};

    erg.anzahl = 0;
    erg.anfang = bis_feld_block(speicher, element_größe);
    erg.ende = erg.anfang;
    erg.anzahl_blöcke = erg.anfang != NULL ? 1 : 0;

    return erg;
}

BIS_feld_t
bis_feld_g32(BIS_speicher_t* speicher)
{
    BIS_feld_t erg = {0};

    erg.anzahl = 0;
    erg.anfang = bis_feld_block(speicher, (g32)sizeof(g32));
    erg.ende = erg.anfang;
    erg.anzahl_blöcke = erg.anfang != NULL ? 1 : 0;

    return erg;
}

void*
bis_feld_zgr_am_anfang_hinzufügen(BIS_speicher_t* speicher, BIS_feld_t* feld, void* element)
{
    if (feld == NULL || feld->anfang == NULL)
    {
        return NULL;
    }

    BIS_feld_block_t* block = feld->anfang;
    if (block->anzahl >= block->max_anzahl)
    {
        block = bis_feld_block_folge(speicher, block);
        if (block == NULL)
        {
            return NULL;
        }
        block->nachfolger = feld->anfang;
        feld->anfang->vorgänger = block;
        feld->anfang = block;
        feld->anzahl_blöcke += 1;
    }

    if (!bis_feld_block_belegen(speicher, block))
    {
        return NULL;
    }
    if (block->anzahl > 0)
    {
        memmove(
            (g8*)block->daten + block->element_größe,
            block->daten,
            (size_t)block->anzahl * (size_t)block->element_größe);
    }
    bis_speicher_kopieren(block->daten, element, block->element_größe);
    block->anzahl += 1;
    feld->anzahl += 1;

    return block->daten;
}

void*
bis_feld_zgr_hinzufügen(BIS_speicher_t* speicher, BIS_feld_t* feld, void* element)
{
    if (feld == NULL || feld->ende == NULL)
    {
        return NULL;
    }

    BIS_feld_block_t* block = bis_feld_anpassen_falls_nötig(speicher, feld);
    if (block == NULL)
    {
        return NULL;
    }

    void* erg = bis_feld_block_zgr_hinzufügen(speicher, block, element);
    if (erg != NULL)
    {
        feld->anzahl += 1;
    }
    return erg;
}

void
bis_feld_g32_hinzufügen(BIS_speicher_t* speicher, BIS_feld_t* feld, g32 element)
{
    if (feld == NULL || feld->ende == NULL)
    {
        return;
    }

    BIS_feld_block_t* block = bis_feld_anpassen_falls_nötig(speicher, feld);
    if (block == NULL)
    {
        return;
    }

    bis_feld_block_g32_hinzufügen(speicher, block, element);
    feld->anzahl += 1;
}

BIS_feld_block_t*
bis_feld_anpassen_falls_nötig(BIS_speicher_t* speicher, BIS_feld_t* feld)
{
    if (feld == NULL || feld->ende == NULL)
    {
        return NULL;
    }

    BIS_feld_block_t* block = feld->ende;
    if (block->anzahl >= block->max_anzahl)
    {
        if (block->nachfolger != NULL)
        {
            block = block->nachfolger;
            feld->ende = block;
        }
        else
        {
            block = bis_feld_block_folge(speicher, block);
            if (block == NULL)
            {
                return NULL;
            }
            block->vorgänger = feld->ende;
            feld->ende->nachfolger = block;
            feld->ende = block;
            feld->anzahl_blöcke += 1;
        }
    }

    return block;
}

void*
bis_feld_zgr_element(BIS_feld_t feld, g32 index)
{
    if (index < 0 || index >= feld.anzahl || feld.anfang == NULL)
    {
        return NULL;
    }

    BIS_feld_block_t* block = feld.anfang;
    g32 rest_index = index;

    while (block != NULL && rest_index >= block->anzahl)
    {
        rest_index -= block->anzahl;
        block = block->nachfolger;
    }

    if (block == NULL || block->daten == NULL)
    {
        return NULL;
    }

    return (g8*)block->daten + ((g64)rest_index * (g64)block->element_größe);
}

g32
bis_feld_g32_element(BIS_feld_t feld, g32 index)
{
    void* element = bis_feld_zgr_element(feld, index);
    if (element == NULL)
    {
        return 0;
    }

    return *((g32*)element);
}

g32
bis_feld_anzahl(BIS_feld_t feld)
{
    return feld.anzahl;
}

void
bis_feld_leeren(BIS_feld_t* feld)
{
    if (feld == NULL)
    {
        return;
    }

    BIS_feld_block_t* block = feld->anfang;
    while (block != NULL)
    {
        block->anzahl = 0;
        block = block->nachfolger;
    }

    feld->anzahl = 0;
    feld->ende = feld->anfang;
}

void
bis_feld_kürzen(BIS_feld_t* feld, g32 anzahl)
{
    if (feld == NULL || anzahl < 0)
    {
        return;
    }

    // Die Blöcke bleiben hängen und werden beim nächsten Anfügen wiederverwendet (wie bei `bis_feld_leeren`)
    while (feld->anzahl > anzahl && feld->ende != NULL)
    {
        BIS_feld_block_t* block = feld->ende;
        if (block->anzahl == 0)
        {
            if (block->vorgänger == NULL)
            {
                break;
            }
            feld->ende = block->vorgänger;
            continue;
        }
        block->anzahl -= 1;
        feld->anzahl -= 1;
    }
}

void
bis_feld_ausgeben(BIS_speicher_t* speicher, BIS_feld_t* feld, FILE* ausgabe, Feld_Element_Ausgabe* element_ausgabe)
{
    fprintf(ausgabe, "\n----- Feld Ausgabe -----\n");
    fprintf(ausgabe, "Anzahl Elemente: %d\n", feld->anzahl);
    fprintf(ausgabe, "Anzahl Blöcke: %d\n", feld->anzahl_blöcke);
    fprintf(ausgabe, "\n----- Feld Ausgabe: Elemente -----\n");

    for (g32 i = 0; i < feld->anzahl; i++)
    {
        void* element = bis_feld_zgr_element(*feld, i);
        if (element != NULL)
        {
            element_ausgabe(speicher, element);
            fprintf(ausgabe, "\n");
        }
    }
}

