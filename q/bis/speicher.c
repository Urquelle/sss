#include "bis/speicher.h"

#include <memory.h>
#include <windows.h>
#include <assert.h>

#define BIS_SPEICHER_AUSRICHTUNG 16

BIS_speicher_block_t*
bis_speicher_block_arena(BIS_betriebisystem_t* bs, g64 größe)
{
    BIS_speicher_block_t* erg = bs->Anfordern(sizeof(BIS_speicher_block_t));
    if (erg == NULL)
    {
        assert(!"speicher konnte nicht angefordert werden");
    }

    erg->verfügbar = größe > BIS_SPEICHER_BLOCK_GRÖSSE
        ? größe
        : BIS_SPEICHER_BLOCK_GRÖSSE;

    erg->daten = bs->Anfordern(erg->verfügbar);
    if (erg->daten == NULL)
    {
        assert(!"speicher konnte nicht angefordert werden");
    }

    erg->verwendet = 0;
    erg->vorgänger = NULL;
    erg->nachfolger = NULL;

    return erg;
}

void*
bis_speicher_block_anfordern_arena(BIS_speicher_t* speicher, g64 größe)
{
    g64 größe_ausgerichtet = bis_speicher_größe_ausgerichtet(größe);

    BIS_speicher_block_t* block = speicher->ende;
    if ((block->verwendet + größe_ausgerichtet) >= block->verfügbar)
    {
        block = bis_speicher_block_arena(&speicher->bs, größe_ausgerichtet);
        block->vorgänger = speicher->ende;
        speicher->ende->nachfolger = block;
        speicher->ende = block;
        speicher->anzahl_blöcke += 1;
    }

    void* erg = (g8*)block->daten + block->verwendet;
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
    speicher->bs = bis_bs();
    speicher->merkmale = merkmale;
    speicher->ende = bis_speicher_block_arena(&speicher->bs, 0);
    speicher->anfang = speicher->ende;
    speicher->anzahl_blöcke = 1;
    speicher->Anfordern = BIS_speicher_anfordern_arena;
    speicher->AnfordernId = BIS_speicher_anfordern_id_arena;
    speicher->Freigeben = BIS_speicher_freigeben_arena;
    speicher->Zurücksetzen = BIS_speicher_zurücksetzen_arena;
}

BIS_SPEICHER_ANFORDERN_ID_FN(BIS_speicher_anfordern_id_arena)
{
    n64 block_index = speicher->anzahl_blöcke - 1;
    n64 versatz = speicher->ende->verwendet;

    // @ÜBERLEGUNG: vielleicht sollten wir auch den speicher auch
    // zurückgeben?
    void* s = speicher->Anfordern(speicher, größe);

    n64 erg = (block_index << 32) | (versatz + 16);
    return erg;
}

BIS_SPEICHER_ANFORDERN_FN(BIS_speicher_anfordern_arena)
{
    void* erg = bis_speicher_block_anfordern_arena(speicher, größe);

    if (erg == NULL)
    {
        assert(!"speicher konnte nicht angefordert werden.");
    }

    return erg;
}

BIS_SPEICHER_FREIGEBEN_FN(BIS_speicher_freigeben_arena)
{
    // INFO: arena gibt nichts frei
}

BIS_SPEICHER_ZURÜCKSETZEN_FN(BIS_speicher_zurücksetzen_arena)
{
    BIS_speicher_block_t* block = speicher->ende;
    while (block)
    {
        block->verwendet = 0;
        block = block->vorgänger;
    }
}

BIS_SPEICHER_ZU_ID_FN(BIS_speicher_zu_id_arena)
{
    n64 block_index = id >> 32;
    n64 versatz = id & 0xFFFFFFFF;

    if (block_index >= speicher->anzahl_blöcke)
    {
        return NULL;
    }

    BIS_speicher_block_t* b = speicher->anfang;

    for (n64 i = 0; i < block_index && b != NULL; i++)
    {
        b = b->nachfolger;
    }

    if (b == NULL)
    {
        return NULL;
    }

    if (versatz >= b->verfügbar)
    {
        return NULL;
    }

    void* erg = (char*)b->daten + versatz;
    return erg;
}

void*
bis_speicher_kopieren(void* ziel_zgr, void* quelle_zgr, g32 anzahl_bytes)
{
    g8* ziel = (g8*)ziel_zgr;
    g8* quelle = (g8*)quelle_zgr;

    if (ziel_zgr == 0 || quelle_zgr == 0)
    {
        return ziel_zgr;
    }

    // Prüfen ob Adressen word-aligned sind (4-Byte Grenze)
    if (((n32)ziel % sizeof(n32)) == 0 &&
        ((n32)quelle % sizeof(n32)) == 0 &&
        anzahl_bytes >= sizeof(n32))
    {
        // Word-weise kopieren für bessere Performance
        n32* ziel_words = (n32*)ziel;
        n32* quelle_words = (n32*)quelle;
        n32 anzahl_words = anzahl_bytes / sizeof(n32);

        for (n32 i = 0; i < anzahl_words; i++)
        {
            ziel_words[i] = quelle_words[i];
        }

        // Restliche Bytes kopieren
        n32 restliche_bytes = anzahl_bytes % sizeof(n32);
        n32 offset = anzahl_words * sizeof(n32);

        for (n32 i = 0; i < restliche_bytes; i++)
        {
            ziel[offset + i] = quelle[offset + i];
        }
    }
    else
    {
        // Fallback: byte-weise kopieren
        for (g32 i = 0; i < anzahl_bytes; i++)
        {
            ziel[i] = quelle[i];
        }
    }

    return ziel_zgr;
}

g64
bis_speicher_größe_ausgerichtet(g64 größe)
{
    g64 erg = (größe + BIS_SPEICHER_AUSRICHTUNG - 1) & ~(BIS_SPEICHER_AUSRICHTUNG - 1);

    return erg;
}

