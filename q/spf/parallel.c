#include "spf/parallel.h"

#include "spf/lexer.h"
#include "spf/syntax.h"

#include <string.h>

typedef struct SPF_parallel_parse_kontext_t
{
    SPF_schöpfer_t* haupt_schöpfer;
    const SPF_datei_eingabe_t* dateien;
    SPF_datei_ergebnis_t* ergebnisse;
    g32 anzahl;
} SPF_parallel_parse_kontext_t;

static BIS_text_t
spf_parallel_text_kopieren(BIS_speicher_t* speicher, BIS_text_t t)
{
    if (speicher == NULL || t.daten == NULL || t.größe <= 0)
    {
        return bis_text("");
    }

    char* kopie = (char*)speicher->Anfordern(speicher, t.größe + 1);
    if (kopie == NULL)
    {
        return bis_text("");
    }

    memcpy(kopie, t.daten, (size_t)t.größe);
    kopie[t.größe] = '\0';

    BIS_text_t erg = {
        .daten = kopie,
        .größe = t.größe,
        .länge = t.länge,
    };
    return erg;
}

static SPF_spanne_t
spf_parallel_spanne_klonen(BIS_speicher_t* ziel, SPF_spanne_t spanne)
{
    const SPF_quelle_t* alt = spanne.von.quelle;
    if (alt == NULL)
    {
        return spanne;
    }
    SPF_quelle_t* neu = spf_quelle(
        ziel, spf_parallel_text_kopieren(ziel, alt->name), spf_parallel_text_kopieren(ziel, alt->inhalt));
    if (neu != NULL && alt->eingefügt != NULL)
    {
        SPF_spanne_t* eingefügt = ziel->Anfordern(ziel, sizeof(SPF_spanne_t));
        *eingefügt = spf_parallel_spanne_klonen(ziel, *alt->eingefügt);
        neu->eingefügt = eingefügt;
    }
    spanne.von.quelle = neu;
    return spanne;
}

static SPF_meldung_t*
spf_parallel_meldung_klonen(BIS_speicher_t* ziel, const SPF_meldung_t* quelle)
{
    if (ziel == NULL || quelle == NULL || quelle->fehler == NULL)
    {
        return NULL;
    }

    SPF_spanne_t sp = spf_parallel_spanne_klonen(ziel, quelle->spanne);

    BIS_text_t fehler_text = spf_parallel_text_kopieren(ziel, quelle->fehler->text);
    SPF_fehler_t* f = spf_fehler_mit_schwere(ziel, fehler_text, quelle->fehler->kennung, quelle->fehler->schwere);
    return spf_meldung(ziel, sp, f);
}

static void
spf_parallel_datei_aufgabe(g32 aufgabe_index, g32 arbeiter_index, void* kontext)
{
    SPF_parallel_parse_kontext_t* ctx = (SPF_parallel_parse_kontext_t*)kontext;
    if (ctx == NULL || aufgabe_index < 0 || aufgabe_index >= ctx->anzahl)
    {
        return;
    }

    const SPF_datei_eingabe_t* eingabe = &ctx->dateien[aufgabe_index];
    SPF_datei_ergebnis_t* erg = &ctx->ergebnisse[aufgabe_index];
    memset(erg, 0, sizeof(SPF_datei_ergebnis_t));
    erg->arbeiter_index = arbeiter_index;
    erg->arena = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    erg->arena_aktiv = true;

    BIS_speicher_t* lokal_sp = &erg->arena;
    erg->dateiname = spf_parallel_text_kopieren(lokal_sp, eingabe->dateiname);
    erg->diagnostik = spf_diagnostik(lokal_sp);
    spf_ereignis_puffer_init(&erg->ereignisse);

    BIS_betriebssystem_t bs = ctx->haupt_schöpfer != NULL ? ctx->haupt_schöpfer->bs : bis_bs();
    SPF_schöpfer_t lokal_schöpfer = spf_schöpfer(lokal_sp, lokal_sp, bs);
    if (ctx->haupt_schöpfer != NULL)
    {
        lokal_schöpfer.ziel_sysv = ctx->haupt_schöpfer->ziel_sysv;
        lokal_schöpfer.ziel_web = ctx->haupt_schöpfer->ziel_web;
        lokal_schöpfer.ohne_sw = ctx->haupt_schöpfer->ohne_sw;
        lokal_schöpfer.sicherheits_modus = ctx->haupt_schöpfer->sicherheits_modus;
        lokal_schöpfer.erweiterungen = ctx->haupt_schöpfer->erweiterungen;
        lokal_schöpfer.datei_leser = ctx->haupt_schöpfer->datei_leser;
        lokal_schöpfer.datei_leser_kontext = ctx->haupt_schöpfer->datei_leser_kontext;
    }

    BIS_text_t quelltext = bis_text("");
    if (eingabe->hat_inhalt)
    {
        quelltext = spf_parallel_text_kopieren(lokal_sp, eingabe->inhalt);
    }
    else
    {
        BIS_datei_t datei = {0};
        if (!spf_schöpfer_datei_einlesen(&lokal_schöpfer, lokal_sp, erg->dateiname, &datei))
        {
            spf_diagnostik_melden_fehler_datei_einlesen(lokal_sp, erg->diagnostik, erg->dateiname);
            erg->erfolgreich = false;
            return;
        }
        quelltext = datei.inhalt;
    }

    SPF_ereignis_t ev_lex_start = {
        .art = SPF_EREIGNIS_ART_LEX_ANALYSE_BEGONNEN,
        .quelle = erg->dateiname,
        .zeitstempel_ns = spf_schöpfer_zeit_ns(ctx->haupt_schöpfer),
        .faden = arbeiter_index,
    };
    spf_ereignis_puffer_hinzufügen(lokal_sp, &erg->ereignisse, ev_lex_start);

    SPF_lexer_t* lexer = spf_lexer(lokal_sp, erg->dateiname, quelltext);
    erg->glieder = spf_lexer_starten(&lokal_schöpfer, lexer, 0);
    spf_diagnostik_übernehmen(lokal_sp, erg->diagnostik, &lexer->diagnostik);

    SPF_ereignis_t ev_lex_ende = {
        .art = SPF_EREIGNIS_ART_LEX_ANALYSE_BEENDET,
        .quelle = erg->dateiname,
        .zeitstempel_ns = spf_schöpfer_zeit_ns(ctx->haupt_schöpfer),
        .faden = arbeiter_index,
    };
    spf_ereignis_puffer_hinzufügen(lokal_sp, &erg->ereignisse, ev_lex_ende);

    SPF_ereignis_t ev_syn_start = {
        .art = SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEGONNEN,
        .quelle = erg->dateiname,
        .zeitstempel_ns = spf_schöpfer_zeit_ns(ctx->haupt_schöpfer),
        .faden = arbeiter_index,
    };
    spf_ereignis_puffer_hinzufügen(lokal_sp, &erg->ereignisse, ev_syn_start);

    SPF_syntax_t* syntax = spf_syntax(&lokal_schöpfer, erg->dateiname, erg->glieder);
    erg->asb = spf_syn_starten(syntax, 0);
    spf_diagnostik_übernehmen(lokal_sp, erg->diagnostik, &syntax->diagnostik);

    SPF_ereignis_t ev_syn_ende = {
        .art = SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEENDET,
        .quelle = erg->dateiname,
        .diagnostik = erg->diagnostik,
        .zeitstempel_ns = spf_schöpfer_zeit_ns(ctx->haupt_schöpfer),
        .faden = arbeiter_index,
        .syntax = { .asb = erg->asb },
    };
    spf_ereignis_puffer_hinzufügen(lokal_sp, &erg->ereignisse, ev_syn_ende);

    spf_diagnostik_sortieren(erg->diagnostik);
    erg->erfolgreich = !spf_diagnostik_hat_fehler(*erg->diagnostik);
}

w32
spf_parallel_dateien_parsen(
    BIS_speicher_t* ziel_speicher,
    SPF_schöpfer_t* schöpfer,
    BIS_pool_t* pool,
    const SPF_datei_eingabe_t* dateien,
    g32 anzahl,
    SPF_datei_ergebnis_t* ergebnisse_erg,
    SPF_diagnostik_t* gesamt_diagnostik)
{
    if (ziel_speicher == NULL || dateien == NULL || ergebnisse_erg == NULL || anzahl <= 0)
    {
        return false;
    }

    BIS_pool_t* effektiver_pool = pool != NULL ? pool : (schöpfer != NULL ? schöpfer->pool : NULL);

    SPF_parallel_parse_kontext_t ctx = {
        .haupt_schöpfer = schöpfer,
        .dateien = dateien,
        .ergebnisse = ergebnisse_erg,
        .anzahl = anzahl,
    };

    bis_pool_parallel_für(effektiver_pool, anzahl, spf_parallel_datei_aufgabe, &ctx);

    // Deterministische Zusammenführung auf dem Haupt-Faden in Dateireihenfolge 0..anzahl-1
    w32 alle_ok = true;
    for (g32 i = 0; i < anzahl; ++i)
    {
        SPF_datei_ergebnis_t* erg = &ergebnisse_erg[i];
        if (!erg->erfolgreich)
        {
            alle_ok = false;
        }

        if (gesamt_diagnostik != NULL && erg->diagnostik != NULL)
        {
            g32 anz_m = bis_feld_anzahl(erg->diagnostik->meldungen);
            for (g32 m = 0; m < anz_m; ++m)
            {
                SPF_meldung_t* quelle_m = bis_feld_zgr_element(erg->diagnostik->meldungen, m);
                SPF_meldung_t* klon = spf_parallel_meldung_klonen(ziel_speicher, quelle_m);
                if (klon != NULL)
                {
                    spf_diagnostik_melden(ziel_speicher, gesamt_diagnostik, klon);
                }
            }
        }

        if (schöpfer != NULL && !bis_sf_leer(&erg->ereignisse.ereignisse))
        {
            spf_ereignis_puffer_ausliefern(schöpfer, &erg->ereignisse);
        }
    }

    if (gesamt_diagnostik != NULL)
    {
        spf_diagnostik_sortieren(gesamt_diagnostik);
    }

    return alle_ok;
}

void
spf_parallel_datei_ergebnisse_freigeben(
    SPF_datei_ergebnis_t* ergebnisse,
    g32 anzahl)
{
    if (ergebnisse == NULL || anzahl <= 0)
    {
        return;
    }

    for (g32 i = 0; i < anzahl; ++i)
    {
        if (ergebnisse[i].arena_aktiv)
        {
            bis_speicher_arena_zerstören(&ergebnisse[i].arena);
            ergebnisse[i].arena_aktiv = false;
        }
    }
}
