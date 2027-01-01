#include "bis/speicher.h"

#include <limits.h>
#include <string.h>

#define BIS_SPEICHER_AUSRICHTUNG 16
#define BIS_SPEICHER_STÜCK_MAX_GRÖSSE KB(256) // größere Stücke verschenkten den Rest eines Blocks

#if defined(__SANITIZE_ADDRESS__)
#define BIS_HAT_ASAN 1
#elif defined(__has_feature)
#if __has_feature(address_sanitizer)
#define BIS_HAT_ASAN 1
#endif
#endif

#if defined(BIS_HAT_ASAN)
#if defined(__has_include)
#if __has_include(<sanitizer/asan_interface.h>)
#include <sanitizer/asan_interface.h>
#define BIS_HAT_ASAN_HEADER 1
#endif
#endif
#if !defined(BIS_HAT_ASAN_HEADER)
#if defined(_WIN32)
#define BIS_ASAN_CDECL __cdecl
#else
#define BIS_ASAN_CDECL
#endif
void BIS_ASAN_CDECL __asan_poison_memory_region(void const volatile* adresse, size_t größe);
void BIS_ASAN_CDECL __asan_unpoison_memory_region(void const volatile* adresse, size_t größe);
int BIS_ASAN_CDECL __asan_address_is_poisoned(void const volatile* adresse);
#define ASAN_POISON_MEMORY_REGION(Adr, Größe)   __asan_poison_memory_region((Adr), (Größe))
#define ASAN_UNPOISON_MEMORY_REGION(Adr, Größe) __asan_unpoison_memory_region((Adr), (Größe))
#endif
#define BIS_ASAN_VERGIFTEN(Adr, Größe)    ASAN_POISON_MEMORY_REGION((Adr), (size_t)(Größe))
#define BIS_ASAN_ENTGIFTEN(Adr, Größe)    ASAN_UNPOISON_MEMORY_REGION((Adr), (size_t)(Größe))
#else
#define BIS_ASAN_VERGIFTEN(Adr, Größe)    ((void)0)
#define BIS_ASAN_ENTGIFTEN(Adr, Größe)    ((void)0)
#endif

static g64
bis_speicher_verwendet_berechnen(const BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return 0;
    }

    g64 summe = 0;
    const BIS_speicher_block_t* b = speicher->anfang;
    while (b != NULL)
    {
        summe += b->verwendet;
        b = b->nachfolger;
    }
    return summe;
}

BIS_speicher_block_t*
bis_speicher_block_arena(BIS_betriebssystem_t* bs, g64 größe)
{
    if (bs == NULL || bs->Anfordern == NULL)
    {
        return NULL;
    }

    g64 ziel_größe = größe > 0 ? größe : BIS_SPEICHER_BLOCK_START_GRÖSSE;
    ziel_größe = bis_speicher_größe_ausgerichtet(ziel_größe);
    if (ziel_größe <= 0)
    {
        return NULL;
    }

    BIS_speicher_block_t* erg = bs->Anfordern((g64)sizeof(BIS_speicher_block_t));
    if (erg == NULL)
    {
        return NULL;
    }

    erg->verfügbar = ziel_größe;
    erg->daten = bs->Anfordern(erg->verfügbar);
    if (erg->daten == NULL)
    {
        bs->Freigeben(erg);
        return NULL;
    }

    erg->verwendet = 0;
    erg->benutzt_bis = 0;
    erg->vorgänger = NULL;
    erg->nachfolger = NULL;

    // Gesamten noch ungenutzten Block unter ASan vergiften (erkennt OOB & Use-After-Reset)
    BIS_ASAN_VERGIFTEN(erg->daten, erg->verfügbar);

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
    if (größe_ausgerichtet <= 0)
    {
        return NULL; // Ueberlauf abgefangen
    }

    BIS_speicher_block_t* block = speicher->ende;

    if (größe_ausgerichtet > (block->verfügbar - block->verwendet))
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
            if ((speicher->merkmale & BIS_SPEICHER_MERKMAL_FESTE_GRÖẞE) != 0)
            {
                return NULL;
            }

            g64 block_wunsch = speicher->nächste_block_größe > 0
                ? speicher->nächste_block_größe
                : BIS_SPEICHER_BLOCK_START_GRÖSSE;
            if (größe_ausgerichtet > block_wunsch)
            {
                block_wunsch = größe_ausgerichtet;
            }

            BIS_speicher_block_t* neuer_block = bis_speicher_block_arena(&speicher->bs, block_wunsch);
            if (neuer_block == NULL)
            {
                return NULL;
            }

            // Exponentielles Wachstum bis BIS_SPEICHER_BLOCK_GRÖSSE (10 MB)
            if (speicher->nächste_block_größe < BIS_SPEICHER_BLOCK_GRÖSSE)
            {
                g64 verdoppelt = speicher->nächste_block_größe * 2;
                speicher->nächste_block_größe = verdoppelt > BIS_SPEICHER_BLOCK_GRÖSSE
                    ? BIS_SPEICHER_BLOCK_GRÖSSE
                    : verdoppelt;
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
            speicher->gesamt_reserviert += neuer_block->verfügbar;
            block = neuer_block;
        }
    }

    void* erg = (g8*)block->daten + block->verwendet;

    // Nur den tatsaechlich angeforderten Bereich entgiften; Alignment-Padding bleibt vergiftet!
    BIS_ASAN_ENTGIFTEN(erg, größe);
    // Frischen Speicher liefert das Betriebssystem genullt; nur wiederverwendeten nullen
    g64 schmutzig = block->benutzt_bis - block->verwendet;
    if (schmutzig > 0)
    {
        memset(erg, 0, (size_t)(schmutzig < größe ? schmutzig : größe));
    }
    if (größe_ausgerichtet > größe)
    {
        BIS_ASAN_VERGIFTEN((g8*)erg + größe, größe_ausgerichtet - größe);
    }

    block->verwendet += größe_ausgerichtet;
    if (block->verwendet > block->benutzt_bis)
    {
        block->benutzt_bis = block->verwendet;
    }
    speicher->aktuell_verwendet += größe_ausgerichtet;
    if (speicher->aktuell_verwendet > speicher->spitze_verwendet)
    {
        speicher->spitze_verwendet = speicher->aktuell_verwendet;
    }
    speicher->anzahl_allokationen += 1;

    return erg;
}

BIS_speicher_t
bis_speicher_arena(g64 merkmale)
{
    BIS_speicher_t erg = {0};
    bis_speicher_arena_init(&erg, merkmale);
    return erg;
}

BIS_speicher_t
bis_speicher_arena_mit_größe(g64 merkmale, g64 block_größe)
{
    BIS_speicher_t erg = {0};
    bis_speicher_arena_init_mit_größe(&erg, merkmale, block_größe);
    return erg;
}

void
bis_speicher_arena_init(BIS_speicher_t* speicher, g64 merkmale)
{
    g64 start_größe = ((merkmale & BIS_SPEICHER_MERKMAL_FESTE_GRÖẞE) != 0)
        ? BIS_SPEICHER_BLOCK_GRÖSSE
        : BIS_SPEICHER_BLOCK_START_GRÖSSE;
    bis_speicher_arena_init_mit_größe(speicher, merkmale, start_größe);
}

void
bis_speicher_arena_init_mit_größe(BIS_speicher_t* speicher, g64 merkmale, g64 block_größe)
{
    if (speicher == NULL)
    {
        return;
    }

    memset(speicher, 0, sizeof(BIS_speicher_t));
    speicher->bs = bis_bs();
    speicher->merkmale = merkmale;

    g64 anfang_größe = block_größe > 0 ? block_größe : BIS_SPEICHER_BLOCK_START_GRÖSSE;
    speicher->ende = bis_speicher_block_arena(&speicher->bs, anfang_größe);
    speicher->anfang = speicher->ende;
    speicher->anzahl_blöcke = speicher->anfang != NULL ? 1 : 0;
    speicher->gesamt_reserviert = speicher->anfang != NULL ? speicher->anfang->verfügbar : 0;

    g64 nächste = anfang_größe * 2;
    if (nächste > BIS_SPEICHER_BLOCK_GRÖSSE)
    {
        nächste = BIS_SPEICHER_BLOCK_GRÖSSE;
    }
    speicher->nächste_block_größe = nächste;

    speicher->Anfordern = BIS_speicher_anfordern_arena;
    speicher->Freigeben = BIS_speicher_freigeben_arena;
    speicher->Zurücksetzen = BIS_speicher_zurücksetzen_arena;
    speicher->generation = 1;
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
            BIS_ASAN_ENTGIFTEN(block->daten, block->verfügbar);
            speicher->bs.Freigeben(block->daten);
        }
        speicher->bs.Freigeben(block);
        block = nächster;
    }

    speicher->anfang = NULL;
    speicher->ende = NULL;
    speicher->anzahl_blöcke = 0;
    speicher->gesamt_reserviert = 0;
    speicher->aktuell_verwendet = 0;
    speicher->generation += 1;
}

BIS_speicher_t
bis_speicher_scratch_erstellen(g64 anfangs_größe)
{
    g64 größe = anfangs_größe > 0 ? anfangs_größe : BIS_SPEICHER_BLOCK_START_GRÖSSE;
    return bis_speicher_arena_mit_größe(BIS_SPEICHER_MERKMAL_0, größe);
}

void
bis_speicher_scratch_zerstören(BIS_speicher_t* scratch)
{
    bis_speicher_arena_zerstören(scratch);
}

BIS_speicher_marke_t
bis_speicher_marke(BIS_speicher_t* speicher)
{
    BIS_speicher_marke_t erg = {0};
    if (speicher != NULL && speicher->ende != NULL)
    {
        erg.block = speicher->ende;
        erg.verwendet = speicher->ende->verwendet;
        erg.generation = speicher->generation;
    }
    return erg;
}

w32
bis_speicher_bis_marke_zurücksetzen(BIS_speicher_t* speicher, BIS_speicher_marke_t marke)
{
    if (speicher == NULL || marke.block == NULL)
    {
        return false;
    }

    // Veraltete Marke nach zwischenzeitlichem Zurücksetzen/Zerstören abweisen
    if (marke.generation != speicher->generation)
    {
        return false;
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
        return false;
    }

    // Zurueckgerollten Bereich in marke.block sofort unter ASan vergiften
    if (marke.block->verwendet > marke.verwendet)
    {
        BIS_ASAN_VERGIFTEN((g8*)marke.block->daten + marke.verwendet,
                           marke.block->verwendet - marke.verwendet);
    }
    marke.block->verwendet = marke.verwendet;

    BIS_speicher_block_t* danach = marke.block->nachfolger;
    while (danach != NULL)
    {
        if (danach->verwendet > 0)
        {
            BIS_ASAN_VERGIFTEN(danach->daten, danach->verwendet);
            danach->verwendet = 0;
        }
        danach = danach->nachfolger;
    }

    speicher->ende = marke.block;
    speicher->aktuell_verwendet = bis_speicher_verwendet_berechnen(speicher);
    return true;
}

w32
bis_speicher_abbild_erstellen(BIS_speicher_t* speicher, BIS_speicher_abbild_t* erg)
{
    *erg = (BIS_speicher_abbild_t){ .marke = bis_speicher_marke(speicher) };
    if (erg->marke.block == NULL)
    {
        return false;
    }
    BIS_speicher_block_t* ende = erg->marke.block->nachfolger;
    for (BIS_speicher_block_t* b = speicher->anfang; b != ende; b = b->nachfolger)
    {
        erg->größe += b->verwendet;
    }
    erg->daten = (g8*)speicher->bs.Anfordern(erg->größe > 0 ? erg->größe : 1);
    if (erg->daten == NULL)
    {
        return false;
    }
    g64 stelle = 0;
    for (BIS_speicher_block_t* b = speicher->anfang; b != ende; b = b->nachfolger)
    {
        BIS_ASAN_ENTGIFTEN(b->daten, b->verwendet); // auch die Lücken zwischen den Stücken
        memcpy(erg->daten + stelle, b->daten, (size_t)b->verwendet);
        stelle += b->verwendet;
    }
    return true;
}

w32
bis_speicher_abbild_zurückspielen(BIS_speicher_t* speicher, const BIS_speicher_abbild_t* abbild)
{
    if (abbild->daten == NULL || !bis_speicher_bis_marke_zurücksetzen(speicher, abbild->marke))
    {
        return false;
    }
    g64 stelle = 0;
    for (BIS_speicher_block_t* b = speicher->anfang; b != abbild->marke.block->nachfolger; b = b->nachfolger)
    {
        memcpy(b->daten, abbild->daten + stelle, (size_t)b->verwendet);
        stelle += b->verwendet;
    }
    return true;
}

void
bis_speicher_abbild_freigeben(BIS_speicher_t* speicher, BIS_speicher_abbild_t* abbild)
{
    if (abbild->daten != NULL)
    {
        speicher->bs.Freigeben(abbild->daten);
    }
    *abbild = (BIS_speicher_abbild_t){0};
}

g64
bis_speicher_größe_seit(const BIS_speicher_t* speicher, BIS_speicher_marke_t von)
{
    if (von.block == NULL || von.generation != speicher->generation)
    {
        return 0;
    }
    g64 erg = -von.verwendet;
    for (const BIS_speicher_block_t* b = von.block; b != NULL; b = b->nachfolger)
    {
        erg += b->verwendet;
    }
    return erg;
}

w32
bis_speicher_ausschnitt_merken(BIS_speicher_t* speicher, BIS_speicher_marke_t von, BIS_speicher_ausschnitt_t* erg)
{
    *erg = (BIS_speicher_ausschnitt_t){ .generation = speicher->generation };
    BIS_speicher_marke_t bis = bis_speicher_marke(speicher);
    if (von.block == NULL || von.generation != speicher->generation)
    {
        return false;
    }
    // Die Stücke kommen hinter `bis` in dieselbe Arena
    BIS_speicher_stück_t** ende = &erg->stücke;
    for (BIS_speicher_block_t* b = von.block; b != NULL; b = b == bis.block ? NULL : b->nachfolger)
    {
        g64 stelle = b == von.block ? von.verwendet : 0;
        g64 grenze = b == bis.block ? bis.verwendet : b->verwendet;
        while (stelle < grenze)
        {
            g64 größe = grenze - stelle < BIS_SPEICHER_STÜCK_MAX_GRÖSSE ? grenze - stelle : BIS_SPEICHER_STÜCK_MAX_GRÖSSE;
            BIS_speicher_stück_t* stück = speicher->Anfordern(speicher, (g64)sizeof(BIS_speicher_stück_t) + größe);
            if (stück == NULL)
            {
                return false;
            }
            *stück = (BIS_speicher_stück_t){ .ort = (g8*)b->daten + stelle, .größe = größe };
            BIS_ASAN_ENTGIFTEN(stück->ort, größe); // auch die Lücken zwischen den Anforderungen
            memcpy(stück + 1, stück->ort, (size_t)größe);
            *ende = stück;
            ende = &stück->nächstes;
            erg->größe += größe;
            stelle += größe;
        }
    }
    return true;
}

w32
bis_speicher_ausschnitt_zurückspielen(BIS_speicher_t* speicher, const BIS_speicher_ausschnitt_t* ausschnitt)
{
    if (ausschnitt->generation != speicher->generation)
    {
        return false;
    }
    for (const BIS_speicher_stück_t* s = ausschnitt->stücke; s != NULL; s = s->nächstes)
    {
        memcpy(s->ort, s + 1, (size_t)s->größe);
    }
    return true;
}

BIS_speicher_statistik_t
bis_speicher_statistik(const BIS_speicher_t* speicher)
{
    BIS_speicher_statistik_t erg = {0};
    if (speicher == NULL)
    {
        return erg;
    }

    erg.gesamt_reserviert = speicher->gesamt_reserviert;
    erg.aktuell_verwendet = speicher->aktuell_verwendet;
    erg.spitze_verwendet = speicher->spitze_verwendet;
    erg.anzahl_allokationen = speicher->anzahl_allokationen;
    erg.anzahl_blöcke = speicher->anzahl_blöcke;
    erg.anzahl_zurücksetzungen = speicher->anzahl_zurücksetzungen;
    erg.generation = speicher->generation;
    return erg;
}

w32
bis_speicher_datei_einlesen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    BIS_text_t dateiname,
    BIS_datei_t* erg)
{
    if (speicher == NULL || bs == NULL || bs->DateiEinlesen == NULL || erg == NULL)
    {
        return false;
    }

    BIS_datei_t roh = {0};
    if (!bs->DateiEinlesen(dateiname, &roh))
    {
        return false;
    }

    g64 größe = roh.inhalt.größe >= 0 ? roh.inhalt.größe : 0;
    char* kopie = (char*)speicher->Anfordern(speicher, größe + 1);
    if (kopie == NULL)
    {
        bis_bs_datei_freigeben(bs, &roh);
        return false;
    }

    if (größe > 0 && roh.inhalt.daten != NULL)
    {
        memcpy(kopie, roh.inhalt.daten, (size_t)größe);
    }
    kopie[größe] = '\0';

    // Rohpuffer (z. B. VirtualAlloc) sofort freigeben -> 0 OS-Leaks!
    bis_bs_datei_freigeben(bs, &roh);

    erg->name = dateiname;
    erg->größe = größe;
    erg->inhalt.daten = kopie;
    erg->inhalt.größe = größe;
    erg->inhalt.länge = bis_text_länge(erg->inhalt);
    erg->ist_besitzer = false; // Besitz liegt jetzt sauber in der Arena

    return true;
}

BIS_SPEICHER_ANFORDERN_FN(BIS_speicher_anfordern_arena)
{
    return bis_speicher_block_anfordern_arena(speicher, größe);
}

BIS_SPEICHER_FREIGEBEN_FN(BIS_speicher_freigeben_arena)
{
    // INFO: arena gibt einzelne allokationen nicht frei
    (void)speicher;
    (void)zgr;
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
        if (block->daten != NULL && block->verfügbar > 0)
        {
            BIS_ASAN_VERGIFTEN(block->daten, block->verfügbar);
        }
        block->verwendet = 0;
        block = block->nachfolger;
    }

    speicher->ende = speicher->anfang;
    speicher->aktuell_verwendet = 0;
    speicher->anzahl_zurücksetzungen += 1;
    speicher->generation += 1;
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
    if (größe <= 0 || größe > (INT64_MAX - (BIS_SPEICHER_AUSRICHTUNG - 1)))
    {
        return 0;
    }

    g64 erg = (größe + (BIS_SPEICHER_AUSRICHTUNG - 1)) & ~((g64)BIS_SPEICHER_AUSRICHTUNG - 1);
    return erg;
}
