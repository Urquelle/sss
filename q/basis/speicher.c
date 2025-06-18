#include "basis/speicher.h"

#include <memory.h>
#include <windows.h>
#include <assert.h>

#define BKK_SPEICHER_AUSRICHTUNG 16

BSS_speicher_block_t*
bss_speicher_block_arena(void)
{
    BSS_speicher_block_t* erg = VirtualAlloc(NULL, sizeof(BSS_speicher_block_t), MEM_RESERVE|MEM_COMMIT, PAGE_READWRITE);

    if (erg == NULL)
    {
        assert(!"speicher konnte nicht angefordert werden");
    }

    erg->verfügbar = BSS_SPEICHER_BLOCK_GRÖSSE;

    erg->daten = VirtualAlloc(NULL, erg->verfügbar, MEM_RESERVE|MEM_COMMIT, PAGE_READWRITE);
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
bss_speicher_block_anfordern_arena(BSS_speicher_t* speicher, g64 größe)
{
    g64 größe_ausgerichtet = (größe + BKK_SPEICHER_AUSRICHTUNG - 1) & ~(BKK_SPEICHER_AUSRICHTUNG - 1);

    BSS_speicher_block_t* block = speicher->ende;
    if ((block->verwendet + größe_ausgerichtet) >= block->verfügbar)
    {
        block = bss_speicher_block_arena();
        block->vorgänger = speicher->ende;
        speicher->ende->nachfolger = block;
        speicher->ende = block;
    }

    void* erg = (g8*)block->daten + block->verwendet;
    block->verwendet += größe_ausgerichtet;

    return erg;
}

BSS_speicher_t
bss_speicher_arena(void)
{
    BSS_speicher_t erg = {};

    erg.ende = bss_speicher_block_arena();
    erg.anfang = erg.ende;
    erg.anfordern = BSS_speicher_anfordern_arena;
    erg.freigeben = BSS_speicher_freigeben_arena;
    erg.zurücksetzen = BSS_speicher_zurücksetzen_arena;

    return erg;
}

void*
BSS_speicher_anfordern_arena(BSS_speicher_t* speicher, g64 größe)
{
    void* erg = bss_speicher_block_anfordern_arena(speicher, größe);

    if (erg == NULL)
    {
        assert(!"speicher konnte nicht angefordert werden.");
    }

    return erg;
}

void
BSS_speicher_freigeben_arena(BSS_speicher_t* speicher)
{
    // INFO: arena gibt nichts frei
}

void
BSS_speicher_zurücksetzen_arena(BSS_speicher_t* speicher)
{
    BSS_speicher_block_t* block = speicher->ende;
    while (block)
    {
        block->verwendet = 0;
        block = block->vorgänger;
    }
}

void*
bss_speicher_kopieren(void* ziel_zgr, void* quelle_zgr, g32 anzahl_bytes)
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
