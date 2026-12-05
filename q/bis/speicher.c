#include "bis/speicher.h"

#include <string.h>

#define BIS_SPEICHER_AUSRICHTUNG 16

BIS_speicher_block_t*
bis_speicher_block_arena(BIS_betriebssystem_t* bs, g64 größe)
{
    if (bs == NULL || bs->Anfordern == NULL)
    {
        return NULL;
    }

    BIS_speicher_block_t* erg = bs->Anfordern(sizeof(BIS_speicher_block_t));
    if (erg == NULL)
    {
        return NULL;
    }

    erg->verfügbar = größe > BIS_SPEICHER_BLOCK_GRÖSSE
        ? größe
        : BIS_SPEICHER_BLOCK_GRÖSSE;

    erg->daten = bs->Anfordern(erg->verfügbar);
    if (erg->daten == NULL)
    {
        bs->Freigeben(erg);
        return NULL;
    }

    erg->verwendet = 0;
    erg->vorgänger = NULL;
    erg->nachfolger = NULL;

    return erg;
}

void*
bis_speicher_block_anfordern_arena(BIS_speicher_t* speicher, g64 größe)
{
    if (speicher == NULL || speicher->ende == NULL || größe < 0)
    {
        return NULL;
    }

    if (größe == 0)
    {
        größe = 1;
    }

    g64 größe_ausgerichtet = bis_speicher_größe_ausgerichtet(größe);
    BIS_speicher_block_t* block = speicher->ende;

    if ((block->verwendet + größe_ausgerichtet) > block->verfügbar)
    {
        // Vorhandene leere Folgeblöcke nach einem Zurücksetzen wiederverwenden
        BIS_speicher_block_t* kandidat = block->nachfolger;
        while (kandidat != NULL && kandidat->verfügbar < größe_ausgerichtet)
        {
            kandidat = kandidat->nachfolger;
        }

        if (kandidat != NULL)
        {
            block = kandidat;
            speicher->ende = block;
        }
        else
        {
            BIS_speicher_block_t* neuer_block = bis_speicher_block_arena(&speicher->bs, größe_ausgerichtet);
            if (neuer_block == NULL)
            {
                return NULL;
            }

            // Am tatsächlichen Kettenende anhängen
            BIS_speicher_block_t* letzter = block;
            while (letzter->nachfolger != NULL)
            {
                letzter = letzter->nachfolger;
            }

            neuer_block->vorgänger = letzter;
            letzter->nachfolger = neuer_block;
            speicher->ende = neuer_block;
            speicher->anzahl_blöcke += 1;
            block = neuer_block;
        }
    }

    void* erg = (g8*)block->daten + block->verwendet;
    memset(erg, 0, (size_t)größe_ausgerichtet);
    block->verwendet += größe_ausgerichtet;

    return erg;
}

BIS_speicher_t
bis_speicher_arena(g64 merkmale)
{
    BIS_speicher_t erg = {0};
    bis_speicher_arena_init(&erg, merkmale);
    return erg;
}

void
bis_speicher_arena_init(BIS_speicher_t* speicher, g64 merkmale)
{
    if (speicher == NULL)
    {
        return;
    }

    speicher->bs = bis_bs();
    speicher->merkmale = merkmale;
    speicher->ende = bis_speicher_block_arena(&speicher->bs, 0);
    speicher->anfang = speicher->ende;
    speicher->anzahl_blöcke = speicher->anfang != NULL ? 1 : 0;
    speicher->Anfordern = BIS_speicher_anfordern_arena;
    speicher->Freigeben = BIS_speicher_freigeben_arena;
    speicher->Zurücksetzen = BIS_speicher_zurücksetzen_arena;
}

void
bis_speicher_arena_zerstören(BIS_speicher_t* speicher)
{
    if (speicher == NULL || speicher->bs.Freigeben == NULL)
    {
        return;
    }

    BIS_speicher_block_t* block = speicher->anfang;
    while (block != NULL)
    {
        BIS_speicher_block_t* nächster = block->nachfolger;
        if (block->daten != NULL)
        {
            speicher->bs.Freigeben(block->daten);
        }
        speicher->bs.Freigeben(block);
        block = nächster;
    }

    speicher->anfang = NULL;
    speicher->ende = NULL;
    speicher->anzahl_blöcke = 0;
}

BIS_speicher_marke_t
bis_speicher_marke(BIS_speicher_t* speicher)
{
    BIS_speicher_marke_t erg = {0};
    if (speicher != NULL && speicher->ende != NULL)
    {
        erg.block = speicher->ende;
        erg.verwendet = speicher->ende->verwendet;
    }
    return erg;
}

void
bis_speicher_bis_marke_zurücksetzen(BIS_speicher_t* speicher, BIS_speicher_marke_t marke)
{
    if (speicher == NULL || marke.block == NULL)
    {
        return;
    }

    // Sicherheitsprüfung: Marke muss zu dieser Arena gehören
    BIS_speicher_block_t* prüf = speicher->anfang;
    w32 gefunden = false;
    while (prüf != NULL)
    {
        if (prüf == marke.block)
        {
            gefunden = true;
            break;
        }
        prüf = prüf->nachfolger;
    }

    if (!gefunden || marke.verwendet < 0 || marke.verwendet > marke.block->verfügbar)
    {
        return;
    }

    marke.block->verwendet = marke.verwendet;
    BIS_speicher_block_t* danach = marke.block->nachfolger;
    while (danach != NULL)
    {
        danach->verwendet = 0;
        danach = danach->nachfolger;
    }

    speicher->ende = marke.block;
}

BIS_SPEICHER_ANFORDERN_FN(BIS_speicher_anfordern_arena)
{
    return bis_speicher_block_anfordern_arena(speicher, größe);
}

BIS_SPEICHER_FREIGEBEN_FN(BIS_speicher_freigeben_arena)
{
    // INFO: arena gibt einzelne allokationen nicht frei
}

BIS_SPEICHER_ZURÜCKSETZEN_FN(BIS_speicher_zurücksetzen_arena)
{
    if (speicher == NULL)
    {
        return;
    }

    BIS_speicher_block_t* block = speicher->anfang;
    while (block != NULL)
    {
        block->verwendet = 0;
        block = block->nachfolger;
    }

    speicher->ende = speicher->anfang;
}

void*
bis_speicher_kopieren(void* ziel_zgr, void* quelle_zgr, g32 anzahl_bytes)
{
    if (ziel_zgr == NULL || quelle_zgr == NULL || anzahl_bytes <= 0)
    {
        return ziel_zgr;
    }

    memcpy(ziel_zgr, quelle_zgr, (size_t)anzahl_bytes);
    return ziel_zgr;
}

g64
bis_speicher_größe_ausgerichtet(g64 größe)
{
    if (größe <= 0)
    {
        return 0;
    }

    g64 erg = (größe + (BIS_SPEICHER_AUSRICHTUNG - 1)) & ~((g64)BIS_SPEICHER_AUSRICHTUNG - 1);
    return erg;
}

