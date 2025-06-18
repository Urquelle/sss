#include "basis/feld.h"
#include "basis/speicher.h"

#include <memory.h>
#include <assert.h>

BSS_feld_block_t*
bss_feld_block(BSS_speicher_t* speicher, g32 element_größe)
{
    BSS_feld_block_t* erg = speicher->anfordern(speicher, sizeof(BSS_feld_block_t));

    erg->element_größe = element_größe;
    erg->anzahl = 0;
    erg->max_anzahl = BSS_FELD_BLOCK_MAX_ANZAHL;
    erg->daten = speicher->anfordern(speicher, erg->element_größe*erg->max_anzahl);

    return erg;
}

#if 0
int lib_feld_add_int(LIB_feld* feld, int element)
{
    lib_feld_größe_anpassen_falls_notwendig(feld);

    void* ziel = (int*)feld->daten + feld->anzahl_elemente*feld->element_gr;
    memcpy(ziel, &element, feld->element_gr);
    feld->anzahl_elemente += 1;

    return *(int*)ziel;
}
#endif
void
bss_feld_block_zgr_hinzufügen(BSS_speicher_t* speicher, BSS_feld_block_t* block, void* element)
{
    if (block->anzahl >= block->max_anzahl)
    {
        // INFO: sollte nicht vorkommen, da wir in bss_feld_hinzufügen bereits auf überlauf prüfen
        // und bei bedarf neuen block anlegen.
        assert(!"speicher überlauf");
    }

    void* ziel = (g8*)block->daten + (block->anzahl * block->element_größe);
    bss_speicher_kopieren(ziel, element, block->element_größe);

    block->anzahl += 1;
}

void
bss_feld_block_g32_hinzufügen(BSS_speicher_t* speicher, BSS_feld_block_t* block, g32 element)
{
    if (block->anzahl >= block->max_anzahl)
    {
        // INFO: sollte nicht vorkommen, da wir in bss_feld_hinzufügen bereits auf überlauf prüfen
        // und bei bedarf neuen block anlegen.
        assert(!"speicher überlauf");
    }

    void* ziel = (g32*)block->daten + block->anzahl;
    bss_speicher_kopieren(ziel, &element, block->element_größe);

    block->anzahl += 1;
}

BSS_feld_t
bss_feld_zgr(BSS_speicher_t* speicher, g32 element_größe)
{
    BSS_feld_t erg = {};

    erg.anzahl = 0;
    erg.anzahl_blöcke = 1;
    erg.anfang = bss_feld_block(speicher, element_größe);
    erg.ende = erg.anfang;

    return erg;
}

BSS_feld_t
bss_feld_g32(BSS_speicher_t* speicher)
{
    BSS_feld_t erg = {};

    erg.anzahl = 0;
    erg.anzahl_blöcke = 1;
    erg.anfang = bss_feld_block(speicher, sizeof(g32));
    erg.ende = erg.anfang;

    return erg;
}

void
bss_feld_zgr_hinzufügen(BSS_speicher_t* speicher, BSS_feld_t* feld, void* element)
{
    BSS_feld_block_t* block = bss_feld_anpassen_falls_nötig(speicher, feld);
    bss_feld_block_zgr_hinzufügen(speicher, block, element);
    feld->anzahl += 1;
}

void
bss_feld_g32_hinzufügen(BSS_speicher_t* speicher, BSS_feld_t* feld, g32 element)
{
    BSS_feld_block_t* block = feld->ende;
    bss_feld_block_g32_hinzufügen(speicher, block, element);
    feld->anzahl += 1;
}

BSS_feld_block_t*
bss_feld_anpassen_falls_nötig(BSS_speicher_t* speicher, BSS_feld_t* feld)
{
    BSS_feld_block_t* block = feld->ende;
    if (block->anzahl >= block->max_anzahl)
    {
        block = bss_feld_block(speicher, block->element_größe);
        block->vorgänger = feld->ende;
        feld->ende->nachfolger = block;
        feld->ende = block;
        feld->anzahl_blöcke += 1;
    }

    return block;
}

void*
bss_feld_zgr_element(BSS_feld_t feld, g32 index)
{
    g32 block_index = (g32)((index+feld.ende->max_anzahl-1) / feld.ende->max_anzahl);
    BSS_feld_block_t* block = feld.anfang;

    for (g32 i = 1; i < block_index; ++i)
    {
        block = block->nachfolger;
        if (block == NULL)
        {
            return NULL;
        }
    }

    void *erg = (g8*) block->daten + index*block->element_größe;

    return erg;
}

g32
bss_feld_g32_element(BSS_feld_t feld, g32 index)
{
    g32 block_index = (g32)((index+feld.ende->max_anzahl-1) / feld.ende->max_anzahl);
    BSS_feld_block_t* block = feld.anfang;

    for (g32 i = 1; i < block_index; ++i)
    {
        block = block->nachfolger;
        if (block == NULL)
        {
            return 0;
        }
    }

    g32 erg = *((g32*)block->daten + index);

    return erg;
}

g32
bss_feld_anzahl(BSS_feld_t feld)
{
    g32 erg = feld.anzahl;

    return erg;
}

void
bss_feld_leeren(BSS_feld_t* feld)
{
}

void
bss_feld_ausgeben(BSS_speicher_t* speicher, BSS_feld_t* feld, FILE* ausgabe, Feld_Element_Ausgabe* element_ausgabe)
{
    fprintf(ausgabe, "\n----- Feld Ausgabe -----\n");
    fprintf(ausgabe, "Anzahl Elemente: %d\n", feld->anzahl);
    fprintf(ausgabe, "Anzahl Blöcke: %d\n", feld->anzahl_blöcke);
    fprintf(ausgabe, "\n----- Feld Ausgabe: Elemente -----\n");

    for (g32 i = 0; i < feld->anzahl; i++)
    {
        void* element = bss_feld_zgr_element(*feld, i);
        if (element != NULL)
        {
            element_ausgabe(speicher, element);
            fprintf(ausgabe, "\n");
        }
    }
}

