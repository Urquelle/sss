#include "bis/pool.h"

#include <string.h>

static void
bis_pool_arbeiter_schleife(void* parameter)
{
    BIS_pool_arbeiter_kontext_t* ak = (BIS_pool_arbeiter_kontext_t*)parameter;
    if (ak == NULL || ak->pool == NULL)
    {
        return;
    }

    BIS_pool_t* pool = ak->pool;
    g32 arbeiter_index = ak->arbeiter_index;
    n64 letzte_runde = 0;

    for (;;)
    {
        bis_bs_sperre_sperren(&pool->sperre);
        while (!pool->beenden && pool->runde == letzte_runde)
        {
            bis_bs_bedingung_warten(&pool->arbeit_bereit, &pool->sperre);
        }

        if (pool->beenden)
        {
            bis_bs_sperre_entsperren(&pool->sperre);
            return;
        }

        letzte_runde = pool->runde;
        g32 gesamt = pool->aufgaben_anzahl;
        BIS_pool_aufgabe_fn fn = pool->aufgabe;
        void* ctx = pool->kontext;
        bis_bs_sperre_entsperren(&pool->sperre);

        for (;;)
        {
            bis_bs_sperre_sperren(&pool->sperre);
            g32 idx = pool->nächster_index;
            if (idx < gesamt)
            {
                pool->nächster_index += 1;
            }
            bis_bs_sperre_entsperren(&pool->sperre);

            if (idx >= gesamt)
            {
                break;
            }

            if (fn != NULL)
            {
                fn(idx, arbeiter_index, ctx);
            }
        }

        bis_bs_sperre_sperren(&pool->sperre);
        pool->offene_arbeiter -= 1;
        if (pool->offene_arbeiter <= 0)
        {
            bis_bs_bedingung_wecken_einen(&pool->runde_fertig);
        }
        bis_bs_sperre_entsperren(&pool->sperre);
    }
}

BIS_pool_t*
bis_pool_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }

    BIS_pool_t* pool = (BIS_pool_t*)speicher->Anfordern(speicher, (g64)sizeof(BIS_pool_t));
    if (pool != NULL)
    {
        memset(pool, 0, sizeof(BIS_pool_t));
    }
    return pool;
}

w32
bis_pool_init(BIS_speicher_t* speicher, BIS_pool_t* pool, g32 fäden)
{
    if (speicher == NULL || pool == NULL)
    {
        return false;
    }

    memset(pool, 0, sizeof(BIS_pool_t));

    if (fäden <= 0)
    {
        n32 kerne = bis_bs_cpu_kerne();
        fäden = kerne > 0 ? (g32)kerne : 1;
    }
    if (fäden > BIS_POOL_MAX_FÄDEN)
    {
        fäden = BIS_POOL_MAX_FÄDEN;
    }

    pool->fäden = fäden;
    pool->hintergrund_anzahl = fäden > 1 ? (fäden - 1) : 0;

    bis_bs_sperre_init(&pool->sperre);
    bis_bs_bedingung_init(&pool->arbeit_bereit);
    bis_bs_bedingung_init(&pool->runde_fertig);

    if (pool->hintergrund_anzahl > 0)
    {
        pool->arbeiter_fäden = (BIS_faden_t*)speicher->Anfordern(
            speicher, (g64)pool->hintergrund_anzahl * (g64)sizeof(BIS_faden_t));
        pool->arbeiter_kontexte = (BIS_pool_arbeiter_kontext_t*)speicher->Anfordern(
            speicher, (g64)pool->hintergrund_anzahl * (g64)sizeof(BIS_pool_arbeiter_kontext_t));

        if (pool->arbeiter_fäden == NULL || pool->arbeiter_kontexte == NULL)
        {
            pool->hintergrund_anzahl = 0;
            pool->fäden = 1;
            pool->initialisiert = true;
            return false;
        }

        g32 gestartet = 0;
        for (g32 i = 0; i < pool->hintergrund_anzahl; ++i)
        {
            pool->arbeiter_kontexte[i].pool = pool;
            pool->arbeiter_kontexte[i].arbeiter_index = i + 1;
            if (!bis_bs_faden_starten(&pool->arbeiter_fäden[i], bis_pool_arbeiter_schleife, &pool->arbeiter_kontexte[i]))
            {
                break;
            }
            gestartet += 1;
        }

        pool->hintergrund_anzahl = gestartet;
        pool->fäden = gestartet + 1;
    }

    pool->initialisiert = true;
    return true;
}

void
bis_pool_zerstören(BIS_pool_t* pool)
{
    if (pool == NULL || !pool->initialisiert)
    {
        return;
    }

    if (pool->hintergrund_anzahl > 0 && pool->arbeiter_fäden != NULL)
    {
        bis_bs_sperre_sperren(&pool->sperre);
        pool->beenden = true;
        bis_bs_bedingung_wecken_alle(&pool->arbeit_bereit);
        bis_bs_sperre_entsperren(&pool->sperre);

        for (g32 i = 0; i < pool->hintergrund_anzahl; ++i)
        {
            bis_bs_faden_warten(&pool->arbeiter_fäden[i]);
        }
    }

    bis_bs_bedingung_zerstören(&pool->runde_fertig);
    bis_bs_bedingung_zerstören(&pool->arbeit_bereit);
    bis_bs_sperre_zerstören(&pool->sperre);

    pool->hintergrund_anzahl = 0;
    pool->initialisiert = false;
}

g32
bis_pool_fäden_anzahl(const BIS_pool_t* pool)
{
    if (pool == NULL || !pool->initialisiert || pool->fäden <= 0)
    {
        return 1;
    }
    return pool->fäden;
}

void
bis_pool_parallel_für(
    BIS_pool_t* pool,
    g32 anzahl,
    BIS_pool_aufgabe_fn funktion,
    void* kontext)
{
    if (anzahl <= 0 || funktion == NULL)
    {
        return;
    }

    if (pool == NULL || !pool->initialisiert || pool->hintergrund_anzahl <= 0 || anzahl == 1)
    {
        for (g32 i = 0; i < anzahl; ++i)
        {
            funktion(i, 0, kontext);
        }
        return;
    }

    bis_bs_sperre_sperren(&pool->sperre);
    pool->aufgaben_anzahl = anzahl;
    pool->nächster_index = 0;
    pool->aufgabe = funktion;
    pool->kontext = kontext;
    pool->offene_arbeiter = pool->hintergrund_anzahl;
    pool->runde += 1;
    bis_bs_bedingung_wecken_alle(&pool->arbeit_bereit);
    bis_bs_sperre_entsperren(&pool->sperre);

    // Aufrufer-Faden arbeitet deterministisch als Arbeiter 0 mit
    for (;;)
    {
        bis_bs_sperre_sperren(&pool->sperre);
        g32 idx = pool->nächster_index;
        if (idx < anzahl)
        {
            pool->nächster_index += 1;
        }
        bis_bs_sperre_entsperren(&pool->sperre);

        if (idx >= anzahl)
        {
            break;
        }

        funktion(idx, 0, kontext);
    }

    bis_bs_sperre_sperren(&pool->sperre);
    while (pool->offene_arbeiter > 0)
    {
        bis_bs_bedingung_warten(&pool->runde_fertig, &pool->sperre);
    }
    bis_bs_sperre_entsperren(&pool->sperre);
}

static BIS_SPEICHER_ANFORDERN_FN(bis_sperre_speicher_anfordern)
{
    BIS_sperre_speicher_t* hülle = (BIS_sperre_speicher_t*)speicher;
    if (hülle == NULL || hülle->ziel == NULL || hülle->ziel->Anfordern == NULL)
    {
        return NULL;
    }

    bis_bs_sperre_sperren(&hülle->sperre);
    void* erg = hülle->ziel->Anfordern(hülle->ziel, größe);
    bis_bs_sperre_entsperren(&hülle->sperre);
    return erg;
}

static BIS_SPEICHER_FREIGEBEN_FN(bis_sperre_speicher_freigeben)
{
    BIS_sperre_speicher_t* hülle = (BIS_sperre_speicher_t*)speicher;
    if (hülle == NULL || hülle->ziel == NULL || hülle->ziel->Freigeben == NULL)
    {
        return;
    }

    bis_bs_sperre_sperren(&hülle->sperre);
    hülle->ziel->Freigeben(hülle->ziel, zgr);
    bis_bs_sperre_entsperren(&hülle->sperre);
}

static BIS_SPEICHER_ZURÜCKSETZEN_FN(bis_sperre_speicher_zurücksetzen)
{
    BIS_sperre_speicher_t* hülle = (BIS_sperre_speicher_t*)speicher;
    if (hülle == NULL || hülle->ziel == NULL || hülle->ziel->Zurücksetzen == NULL)
    {
        return;
    }

    bis_bs_sperre_sperren(&hülle->sperre);
    hülle->ziel->Zurücksetzen(hülle->ziel);
    bis_bs_sperre_entsperren(&hülle->sperre);
}

void
bis_sperre_speicher_init(BIS_sperre_speicher_t* hülle, BIS_speicher_t* ziel)
{
    if (hülle == NULL)
    {
        return;
    }

    memset(hülle, 0, sizeof(BIS_sperre_speicher_t));
    hülle->ziel = ziel;
    bis_bs_sperre_init(&hülle->sperre);
    hülle->speicher.Anfordern = bis_sperre_speicher_anfordern;
    hülle->speicher.Freigeben = bis_sperre_speicher_freigeben;
    hülle->speicher.Zurücksetzen = bis_sperre_speicher_zurücksetzen;
    if (ziel != NULL)
    {
        hülle->speicher.bs = ziel->bs;
        hülle->speicher.merkmale = ziel->merkmale;
    }
}

void
bis_sperre_speicher_zerstören(BIS_sperre_speicher_t* hülle)
{
    if (hülle == NULL)
    {
        return;
    }

    bis_bs_sperre_zerstören(&hülle->sperre);
    hülle->ziel = NULL;
}
