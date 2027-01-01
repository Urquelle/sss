#include "spf/lsp.h"
#include "spf/dokumentation.h"

#include "spf/asb_kinder.h"
#include "spf/bedingt.h"
#include "spf/comptime.h"
#include "spf/erweiterung.h"
#include "spf/lexer.h"
#include "spf/modul.h"
#include "spf/schlüsselwörter.h"
#include "spf/senker.h"
#include "spf/syntax.h"

#include <ctype.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

// --- URI / Pfad & UTF-16 Hilfsfunktionen ---

static g32
lsp_hex_ziffer(char z)
{
    if (z >= '0' && z <= '9') return z - '0';
    if (z >= 'a' && z <= 'f') return 10 + (z - 'a');
    if (z >= 'A' && z <= 'F') return 10 + (z - 'A');
    return -1;
}

static char*
lsp_puffer_kopieren(BIS_betriebssystem_t* bs, BIS_text_t text)
{
    if (bs == NULL || bs->Anfordern == NULL)
    {
        return NULL;
    }

    g64 len = (text.daten != NULL && text.größe > 0) ? text.größe : 0;
    char* p = (char*)bs->Anfordern(len + 1);
    if (p == NULL)
    {
        return NULL;
    }
    if (len > 0)
    {
        memcpy(p, text.daten, (size_t)len);
    }
    p[len] = '\0';
    return p;
}

static w32
lsp_pfade_gleich(BIS_text_t a, BIS_text_t b)
{
    if (a.daten == NULL || b.daten == NULL)
    {
        return false;
    }
    if (a.größe != b.größe)
    {
        return false;
    }
    for (g64 i = 0; i < a.größe; ++i)
    {
        char ca = a.daten[i];
        char cb = b.daten[i];
        if (ca == '\\') ca = '/';
        if (cb == '\\') cb = '/';
        // Laufwerksbuchstaben unter Windows unabhängig von Groß-/Kleinschreibung vergleichen
        if (i == 0 && a.größe >= 2 && a.daten[1] == ':' && b.daten[1] == ':')
        {
            ca = (char)tolower((unsigned char)ca);
            cb = (char)tolower((unsigned char)cb);
        }
        if (ca != cb)
        {
            return false;
        }
    }
    return true;
}

w32
spf_lsp_uri_zu_pfad(BIS_text_t uri, char* ziel, g64 ziel_größe, g64* länge_erg)
{
    if (ziel == NULL || ziel_größe <= 1 || uri.daten == NULL || uri.größe <= 0)
    {
        return false;
    }

    const char* s = uri.daten;
    g64 len = uri.größe;
    g64 pos = 0;

    if (len >= 7 && memcmp(s, "file://", 7) == 0)
    {
        pos = 7;
        // Optionalen Host ("localhost") überspringen
        if (pos < len && s[pos] != '/')
        {
            while (pos < len && s[pos] != '/')
            {
                pos += 1;
            }
        }
    }

    // Prozent-Dekodierung in temporären Puffer
    char dekodiert[4096];
    g64 out = 0;
    while (pos < len && out + 1 < (g64)sizeof(dekodiert))
    {
        if (s[pos] == '%' && pos + 2 < len)
        {
            g32 hi = lsp_hex_ziffer(s[pos + 1]);
            g32 lo = lsp_hex_ziffer(s[pos + 2]);
            if (hi >= 0 && lo >= 0)
            {
                dekodiert[out++] = (char)((hi << 4) | lo);
                pos += 3;
                continue;
            }
        }
        dekodiert[out++] = s[pos++];
    }
    dekodiert[out] = '\0';

    // Windows-Form "/C:/..." -> "C:/..."
    const char* roh = dekodiert;
    g64 roh_len = out;
    if (roh_len >= 3 && roh[0] == '/' &&
        ((roh[1] >= 'A' && roh[1] <= 'Z') || (roh[1] >= 'a' && roh[1] <= 'z')) &&
        roh[2] == ':')
    {
        roh += 1;
        roh_len -= 1;
    }

    BIS_text_t roh_t = { .daten = (char*)roh, .größe = roh_len, .länge = 0 };
    return bis_bs_pfad_normalisieren(roh_t, ziel, ziel_größe, länge_erg);
}

w32
spf_lsp_pfad_zu_uri(BIS_text_t pfad, char* ziel, g64 ziel_größe, g64* länge_erg)
{
    if (ziel == NULL || ziel_größe <= 10 || pfad.daten == NULL || pfad.größe <= 0)
    {
        return false;
    }

    char norm[4096];
    g64 norm_len = 0;
    if (!bis_bs_pfad_normalisieren(pfad, norm, (g64)sizeof(norm), &norm_len))
    {
        return false;
    }

    g64 out = 0;
    const char* präfix = "file://";
    memcpy(ziel, präfix, 7);
    out = 7;

    // Absoluter Windows-Pfad "C:/..." braucht führendes "/" -> "file:///C:/..."
    if (norm_len >= 2 &&
        ((norm[0] >= 'A' && norm[0] <= 'Z') || (norm[0] >= 'a' && norm[0] <= 'z')) &&
        norm[1] == ':')
    {
        ziel[out++] = '/';
    }
    else if (norm_len > 0 && norm[0] != '/')
    {
        // Relativen Pfad auf vollständigen Pfad erweitern
        char voll[4096];
        if (bis_bs_vollständiger_pfad(norm, voll, (g64)sizeof(voll)))
        {
            BIS_text_t vt = bis_text(voll);
            if (bis_bs_pfad_normalisieren(vt, norm, (g64)sizeof(norm), &norm_len))
            {
                if (norm_len >= 2 &&
                    ((norm[0] >= 'A' && norm[0] <= 'Z') || (norm[0] >= 'a' && norm[0] <= 'z')) &&
                    norm[1] == ':')
                {
                    ziel[out++] = '/';
                }
            }
        }
        else
        {
            ziel[out++] = '/';
        }
    }

    static const char hex[] = "0123456789ABCDEF";
    for (g64 i = 0; i < norm_len; ++i)
    {
        unsigned char c = (unsigned char)norm[i];
        w32 sicher =
            (c >= 'A' && c <= 'Z') ||
            (c >= 'a' && c <= 'z') ||
            (c >= '0' && c <= '9') ||
            c == '/' || c == '-' || c == '_' || c == '.' || c == '~' || c == ':';
        if (sicher)
        {
            if (out + 2 >= ziel_größe) return false;
            ziel[out++] = (char)c;
        }
        else
        {
            if (out + 4 >= ziel_größe) return false;
            ziel[out++] = '%';
            ziel[out++] = hex[(c >> 4) & 0x0F];
            ziel[out++] = hex[c & 0x0F];
        }
    }

    ziel[out] = '\0';
    if (länge_erg != NULL)
    {
        *länge_erg = out;
    }
    return true;
}

g32
spf_lsp_position_zu_byte(const SPF_quelle_t* quelle, g32 zeile_0, g32 zeichen_utf16_0)
{
    if (quelle == NULL || quelle->inhalt.daten == NULL ||
        quelle->zeilen_anfänge == NULL || quelle->anzahl_zeilen <= 0)
    {
        return 0;
    }

    if (zeile_0 < 0)
    {
        return 0;
    }
    if (zeile_0 >= quelle->anzahl_zeilen)
    {
        return (g32)quelle->inhalt.größe;
    }

    g32 pos = quelle->zeilen_anfänge[zeile_0];
    g32 gesamt = (g32)quelle->inhalt.größe;
    g32 utf16 = 0;

    while (pos < gesamt && utf16 < zeichen_utf16_0)
    {
        char z = quelle->inhalt.daten[pos];
        if (z == '\n' || z == '\r')
        {
            break;
        }
        BIS_text_t slice = {
            .daten = quelle->inhalt.daten + pos,
            .größe = gesamt - pos,
            .länge = 1,
        };
        g8 schritt = 1;
        g32 cp = bis_text_utf8_dekodieren(slice, &schritt);
        if (schritt <= 0)
        {
            schritt = 1;
        }
        utf16 += (cp > 0xFFFF) ? 2 : 1;
        pos += schritt;
    }

    return pos;
}

// --- Dokument- und Overlay-Verwaltung ---

static void
lsp_dokument_analyse_freigeben(SPF_lsp_dokument_t* dok)
{
    if (dok == NULL)
    {
        return;
    }
    if (dok->hat_analyse)
    {
        bis_speicher_arena_zerstören(&dok->analyse_arena);
        dok->hat_analyse = false;
    }
    dok->quelle = NULL;
    dok->asb = NULL;
    dok->semantik = NULL;
    dok->diagnostik = NULL;
    dok->verzeichnis = NULL;
}

static void
lsp_dokument_puffer_freigeben(BIS_betriebssystem_t* bs, SPF_lsp_dokument_t* dok)
{
    if (dok == NULL || bs == NULL || bs->Freigeben == NULL)
    {
        return;
    }
    lsp_dokument_analyse_freigeben(dok);
    if (dok->uri_puffer != NULL) { bs->Freigeben(dok->uri_puffer); dok->uri_puffer = NULL; }
    if (dok->pfad_puffer != NULL) { bs->Freigeben(dok->pfad_puffer); dok->pfad_puffer = NULL; }
    if (dok->text_puffer != NULL) { bs->Freigeben(dok->text_puffer); dok->text_puffer = NULL; }
    dok->uri_länge = 0;
    dok->pfad_länge = 0;
    dok->text_länge = 0;
    dok->aktiv = false;
}

SPF_lsp_dokument_t*
spf_lsp_dokument_suchen_uri(SPF_lsp_server_t* server, BIS_text_t uri)
{
    if (server == NULL || uri.daten == NULL || uri.größe <= 0)
    {
        return NULL;
    }

    n64 anz = bis_sf_anzahl(&server->dokumente);
    for (n64 i = 0; i < anz; ++i)
    {
        SPF_lsp_dokument_t* dok = bis_sf_element(&server->dokumente, i);
        if (dok != NULL && dok->aktiv && dok->uri_puffer != NULL &&
            dok->uri_länge == uri.größe &&
            memcmp(dok->uri_puffer, uri.daten, (size_t)uri.größe) == 0)
        {
            return dok;
        }
    }
    return NULL;
}

SPF_lsp_dokument_t*
spf_lsp_dokument_suchen_pfad(SPF_lsp_server_t* server, BIS_text_t pfad)
{
    if (server == NULL || pfad.daten == NULL || pfad.größe <= 0)
    {
        return NULL;
    }

    char norm[4096];
    g64 norm_len = 0;
    if (!bis_bs_pfad_normalisieren(pfad, norm, (g64)sizeof(norm), &norm_len))
    {
        return NULL;
    }
    BIS_text_t ziel = { .daten = norm, .größe = norm_len, .länge = 0 };

    n64 anz = bis_sf_anzahl(&server->dokumente);
    for (n64 i = 0; i < anz; ++i)
    {
        SPF_lsp_dokument_t* dok = bis_sf_element(&server->dokumente, i);
        if (dok != NULL && dok->aktiv && dok->pfad_puffer != NULL)
        {
            BIS_text_t dp = { .daten = dok->pfad_puffer, .größe = dok->pfad_länge, .länge = 0 };
            if (lsp_pfade_gleich(dp, ziel))
            {
                return dok;
            }
        }
    }
    return NULL;
}

// Overlay-Dateileser: liefert geöffnete In-Memory-Dokumente vor Festplattendateien
static BIS_text_t lsp_pfad_schlüssel(BIS_speicher_t* speicher, BIS_text_t pfad);

static w32
lsp_overlay_datei_lesen(
    BIS_speicher_t* speicher,
    BIS_text_t dateiname,
    BIS_datei_t* erg,
    void* kontext)
{
    SPF_lsp_server_t* server = (SPF_lsp_server_t*)kontext;
    if (server == NULL || speicher == NULL || erg == NULL)
    {
        return false;
    }

    // Konfliktprüfung beim Umbenennen: der geänderte Inhalt geht allem vor
    if (server->ersatz != NULL)
    {
        BIS_text_t* neu = bis_tabelle_suchen(server->ersatz, lsp_pfad_schlüssel(speicher, dateiname));
        if (neu != NULL)
        {
            char* kopie = (char*)speicher->Anfordern(speicher, neu->größe + 1);
            if (kopie == NULL)
            {
                return false;
            }
            memcpy(kopie, neu->daten, (size_t)neu->größe);
            kopie[neu->größe] = '\0';
            erg->name = dateiname;
            erg->größe = neu->größe;
            erg->inhalt = *neu;
            erg->inhalt.daten = kopie;
            erg->ist_besitzer = false;
            return true;
        }
    }

    SPF_lsp_dokument_t* dok = spf_lsp_dokument_suchen_pfad(server, dateiname);
    if (dok == NULL)
    {
        // Auch mit absolutem Pfad probieren, falls dateiname relativ war
        char voll[4096];
        char tmp_name[4096];
        if (dateiname.daten != NULL && dateiname.größe > 0 && dateiname.größe < (g64)sizeof(tmp_name))
        {
            memcpy(tmp_name, dateiname.daten, (size_t)dateiname.größe);
            tmp_name[dateiname.größe] = '\0';
            if (bis_bs_vollständiger_pfad(tmp_name, voll, (g64)sizeof(voll)))
            {
                dok = spf_lsp_dokument_suchen_pfad(server, bis_text(voll));
            }
        }
    }

    if (dok == NULL || dok->text_puffer == NULL)
    {
        return false;
    }

    char* kopie = (char*)speicher->Anfordern(speicher, dok->text_länge + 1);
    if (kopie == NULL)
    {
        return false;
    }
    if (dok->text_länge > 0)
    {
        memcpy(kopie, dok->text_puffer, (size_t)dok->text_länge);
    }
    kopie[dok->text_länge] = '\0';

    erg->name = dateiname;
    erg->größe = dok->text_länge;
    erg->inhalt.daten = kopie;
    erg->inhalt.größe = dok->text_länge;
    erg->inhalt.länge = bis_text_länge(erg->inhalt);
    erg->ist_besitzer = false;
    return true;
}

static SPF_lsp_dokument_t*
lsp_dokument_öffnen_oder_aktualisieren(
    SPF_lsp_server_t* server,
    BIS_text_t uri,
    BIS_text_t text,
    g64 version)
{
    if (server == NULL || uri.daten == NULL || uri.größe <= 0)
    {
        return NULL;
    }

    SPF_lsp_dokument_t* dok = spf_lsp_dokument_suchen_uri(server, uri);
    if (dok == NULL)
    {
        // Freien Slot recyceln, sonst neu anfügen
        n64 anz = bis_sf_anzahl(&server->dokumente);
        for (n64 i = 0; i < anz; ++i)
        {
            SPF_lsp_dokument_t* kandidat = bis_sf_element(&server->dokumente, i);
            if (kandidat != NULL && !kandidat->aktiv)
            {
                dok = kandidat;
                break;
            }
        }
        if (dok == NULL)
        {
            dok = bis_sf_anfügen(&server->dauer_speicher, &server->dokumente);
            if (dok == NULL)
            {
                return NULL;
            }
        }
        memset(dok, 0, sizeof(SPF_lsp_dokument_t));
        dok->uri_puffer = lsp_puffer_kopieren(&server->bs, uri);
        dok->uri_länge = uri.größe;

        char pfad_buf[4096];
        g64 pfad_len = 0;
        if (spf_lsp_uri_zu_pfad(uri, pfad_buf, (g64)sizeof(pfad_buf), &pfad_len))
        {
            BIS_text_t pt = { .daten = pfad_buf, .größe = pfad_len, .länge = 0 };
            dok->pfad_puffer = lsp_puffer_kopieren(&server->bs, pt);
            dok->pfad_länge = pfad_len;
        }
        else
        {
            dok->pfad_puffer = lsp_puffer_kopieren(&server->bs, uri);
            dok->pfad_länge = uri.größe;
        }
        dok->aktiv = true;
    }

    if (dok->text_puffer != NULL)
    {
        server->bs.Freigeben(dok->text_puffer);
    }
    dok->text_puffer = lsp_puffer_kopieren(&server->bs, text);
    dok->text_länge = (text.daten != NULL && text.größe > 0) ? text.größe : 0;
    dok->version = version;
    return dok;
}

#include "spf/lsp_kreise.c"

static void
lsp_dokument_analysieren(SPF_lsp_server_t* server, SPF_lsp_dokument_t* dok, w32 mit_comptime)
{
    if (server == NULL || dok == NULL || !dok->aktiv)
    {
        return;
    }

    lsp_dokument_analyse_freigeben(dok);
    dok->analyse_arena = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    dok->hat_analyse = true;

    BIS_speicher_t* sp = &dok->analyse_arena;
    BIS_text_t pfad_orig = {
        .daten = dok->pfad_puffer != NULL ? dok->pfad_puffer : "",
        .größe = dok->pfad_länge,
        .länge = 0,
    };
    BIS_text_t text_orig = {
        .daten = dok->text_puffer != NULL ? dok->text_puffer : "",
        .größe = dok->text_länge,
        .länge = 0,
    };

    // Pfad und Inhalt in die Analyse-Arena kopieren, damit alle Spans stabil bleiben
    char* pfad_kopie = (char*)sp->Anfordern(sp, pfad_orig.größe + 1);
    if (pfad_kopie != NULL)
    {
        if (pfad_orig.größe > 0) memcpy(pfad_kopie, pfad_orig.daten, (size_t)pfad_orig.größe);
        pfad_kopie[pfad_orig.größe] = '\0';
    }
    BIS_text_t pfad = {
        .daten = pfad_kopie != NULL ? pfad_kopie : "",
        .größe = pfad_orig.größe,
        .länge = bis_text_länge((BIS_text_t){ .daten = pfad_kopie != NULL ? pfad_kopie : "", .größe = pfad_orig.größe, .länge = 0 }),
    };

    char* text_kopie = (char*)sp->Anfordern(sp, text_orig.größe + 1);
    if (text_kopie != NULL)
    {
        if (text_orig.größe > 0) memcpy(text_kopie, text_orig.daten, (size_t)text_orig.größe);
        text_kopie[text_orig.größe] = '\0';
    }
    BIS_text_t inhalt = {
        .daten = text_kopie != NULL ? text_kopie : "",
        .größe = text_orig.größe,
        .länge = bis_text_länge((BIS_text_t){ .daten = text_kopie != NULL ? text_kopie : "", .größe = text_orig.größe, .länge = 0 }),
    };

    dok->quelle = spf_quelle_erstellen(sp);
    spf_quelle_init(sp, dok->quelle, 1, pfad, inhalt);

    dok->schöpfer = spf_schöpfer(sp, sp, server->bs);
    dok->schöpfer.erweiterungen = server->erweiterungen;
    spf_schöpfer_datei_leser_setzen(&dok->schöpfer, lsp_overlay_datei_lesen, server);

    dok->diagnostik = spf_diagnostik(sp);

    // 1. Lexer
    SPF_lexer_t* lexer = spf_lexer(sp, pfad, inhalt);
    dok->lexer = lexer;
    dok->glieder = spf_lexer_starten(&dok->schöpfer, lexer, 0);
    spf_diagnostik_übernehmen(sp, dok->diagnostik, &lexer->diagnostik);

    dok->schöpfer.max_schritte = server->comptime_fuel > 0 ? server->comptime_fuel : SPF_LSP_COMPTIME_FUEL;

    // 2. Parser (inkl. #lade über In-Memory-Overlay)
    SPF_syntax_t* syntax = spf_syntax(&dok->schöpfer, pfad, dok->glieder);
    dok->asb = spf_syn_starten(syntax, 0);
    spf_diagnostik_übernehmen(sp, dok->diagnostik, &syntax->diagnostik);

    // 3. Semantik (ohne erzwungene Ausführen-Routine, da Bibliotheks-/Moduldateien editiert werden)
    SEM_zone_t* system = spf_sem_zone(sp, bis_text("system"), NULL);
    SEM_zone_t* global = spf_sem_zone(sp, bis_text("global"), system);
    sem_system_zone_init(sp, system);

    dok->semantik = sem_neu(sp, dok->asb, system, global);
    dok->verzeichnis = spf_verzeichnis(sp);
    dok->semantik->verzeichnis = dok->verzeichnis;
    sem_starten(&dok->schöpfer, dok->semantik, false);
    if (!spf_diagnostik_hat_fehler(*dok->diagnostik) || dok->schöpfer.datei_erweiterungen->fehlt)
    {
        spf_erweiterungen_ausführen(&dok->schöpfer, dok->semantik);
    }
    spf_diagnostik_übernehmen(sp, dok->diagnostik, dok->semantik->diagnostik);

    // 4. Sandboxed #! Erstellungszeit-Ausführung (Fuel-Limit 10.000, Ausgabe gepuffert, nie auf stdout!)
    if (mit_comptime && !spf_diagnostik_hat_fehler(*dok->diagnostik))
    {
        SPF_ausgabe_puffer_t ausgabe_puffer;
        bis_sf_init(&ausgabe_puffer);
        SPF_comptime_optionen_t ct_opt = {
            .max_schritte = server->comptime_fuel > 0 ? server->comptime_fuel : SPF_LSP_COMPTIME_FUEL,
            .ausgabe = NULL,
            .ausgabe_puffer = &ausgabe_puffer,
            .ohne_module = true,
        };
        SPF_diagnostik_t* vorher_diag = dok->semantik->diagnostik;
        SPF_diagnostik_t* ct_diag = spf_diagnostik(sp);
        dok->semantik->diagnostik = ct_diag;
        spf_comptime_ausführen(sp, &dok->schöpfer, dok->asb, dok->semantik, ct_opt);
        spf_diagnostik_übernehmen(sp, dok->diagnostik, ct_diag);
        dok->semantik->diagnostik = vorher_diag;
    }

    // Auch nach `#!`: dort werden weitere Routinen analysiert
    dok->semantik->verzeichnis = NULL;
    spf_verzeichnis_abschließen(dok->verzeichnis, &dok->schöpfer, pfad, inhalt);

    // 5. Kreise globaler Variablen über Routinen; braucht die Werte der `#!`
    if (mit_comptime && !spf_diagnostik_hat_fehler(*dok->diagnostik))
    {
        lsp_kreise_melden(dok);
    }

    spf_diagnostik_sortieren(dok->diagnostik);
}

// --- JSON-RPC Framing & Schreib-Hilfsfunktionen ---

static void
lsp_frame_anhängen(BIS_json_schreiber_t* ziel, const BIS_json_schreiber_t* körper)
{
    if (ziel == NULL || körper == NULL || körper->größe <= 0)
    {
        return;
    }

    char kopf[64];
    int n = snprintf(kopf, sizeof(kopf), "Content-Length: %lld\r\n\r\n", (long long)körper->größe);
    if (n > 0)
    {
        bis_json_schreiber_roh(ziel, kopf, (g64)n);
        bis_json_schreiber_roh(ziel, körper->daten, körper->größe);
    }
}

static void
lsp_id_schreiben(BIS_json_schreiber_t* s, const BIS_json_wert_t* id)
{
    if (id == NULL || id->art == BIS_JSON_NULL)
    {
        bis_json_schreiber_null(s);
    }
    else if (id->art == BIS_JSON_ZAHL)
    {
        bis_json_schreiber_ganz(s, id->ganz);
    }
    else if (id->art == BIS_JSON_TEXT)
    {
        bis_json_schreiber_str(s, id->text);
    }
    else
    {
        bis_json_schreiber_null(s);
    }
}

static void
lsp_bereich_schreiben(
    BIS_json_schreiber_t* s,
    g32 start_zeile,
    g32 start_zeichen,
    g32 ende_zeile,
    g32 ende_zeichen)
{
    if (start_zeile < 0) start_zeile = 0;
    if (start_zeichen < 0) start_zeichen = 0;
    if (ende_zeile < start_zeile) ende_zeile = start_zeile;
    if (ende_zeile == start_zeile && ende_zeichen < start_zeichen) ende_zeichen = start_zeichen;

    bis_json_schreiber_cstr(s, "{\"start\":{\"line\":");
    bis_json_schreiber_ganz(s, start_zeile);
    bis_json_schreiber_cstr(s, ",\"character\":");
    bis_json_schreiber_ganz(s, start_zeichen);
    bis_json_schreiber_cstr(s, "},\"end\":{\"line\":");
    bis_json_schreiber_ganz(s, ende_zeile);
    bis_json_schreiber_cstr(s, ",\"character\":");
    bis_json_schreiber_ganz(s, ende_zeichen);
    bis_json_schreiber_cstr(s, "}}");
}

static void
lsp_spanne_als_bereich_schreiben(
    BIS_json_schreiber_t* s,
    const SPF_quelle_t* quelle,
    SPF_spanne_t spanne)
{
    g32 start_byte = spanne.von.versatz;
    g32 ende_byte = spanne.bis.versatz;
    if (ende_byte < start_byte)
    {
        ende_byte = start_byte;
    }

    SPF_quelle_position_t p_von = { .zeile = 1, .spalte_utf16 = 1 };
    SPF_quelle_position_t p_bis = { .zeile = 1, .spalte_utf16 = 1 };

    if (quelle != NULL && quelle->inhalt.daten != NULL &&
        (spf_stelle_datei(&spanne.von).größe <= 0 || lsp_pfade_gleich(spf_stelle_datei(&spanne.von), quelle->name)))
    {
        p_von = spf_quelle_position(quelle, start_byte);
        p_bis = spf_quelle_position(quelle, ende_byte);
    }
    else if (spf_stelle_text(&spanne.von).daten != NULL && spf_stelle_text(&spanne.von).größe > 0)
    {
        p_von = spf_quelle_position_aus_text(spf_stelle_text(&spanne.von), start_byte);
        p_bis = spf_quelle_position_aus_text(spf_stelle_text(&spanne.von), ende_byte);
    }

    lsp_bereich_schreiben(s, p_von.zeile - 1, p_von.spalte_utf16 - 1, p_bis.zeile - 1, p_bis.spalte_utf16 - 1);
}

// --- Typ-Formatierer für Hover & Completion ---

static void
lsp_datentyp_formatieren(BIS_json_schreiber_t* buf, SEM_datentyp_t* dt, g32 tiefe)
{
    if (buf == NULL || dt == NULL || tiefe > 16)
    {
        bis_json_schreiber_cstr(buf, "unbekannt");
        return;
    }

    switch (dt->art)
    {
        case SPF_DATENTYP_ART_GANZE_ZAHL:
        {
            w32 vz = (dt->merkmale & SPF_DATENTYP_MERKMAL_VORZEICHENLOS) != 0;
            g64 bits = dt->größe > 0 ? dt->größe * 8 : 32;
            char tmp[32];
            snprintf(tmp, sizeof(tmp), "%c%lld", vz ? 'N' : 'G', (long long)bits);
            bis_json_schreiber_cstr(buf, tmp);
            break;
        }
        case SPF_DATENTYP_ART_DEZIMAL_ZAHL:
        {
            g64 bits = dt->größe > 0 ? dt->größe * 8 : 64;
            char tmp[32];
            snprintf(tmp, sizeof(tmp), "D%lld", (long long)bits);
            bis_json_schreiber_cstr(buf, tmp);
            break;
        }
        case SPF_DATENTYP_ART_TEXT:
            bis_json_schreiber_cstr(buf, "Text");
            break;
        case SPF_DATENTYP_ART_CODE:
            bis_json_schreiber_cstr(buf, "Code");
            break;
        case SPF_DATENTYP_ART_BOOL:
            bis_json_schreiber_cstr(buf, "Bool");
            break;
        case SPF_DATENTYP_ART_EINHEIT:
            bis_json_schreiber_cstr(buf, "Einheit");
            break;
        case SPF_DATENTYP_ART_ZEIGER:
            bis_json_schreiber_cstr(buf, dt->zeiger.ist_mehrfach ? "[*]" : "*");
            lsp_datentyp_formatieren(buf, dt->zeiger.basis, tiefe + 1);
            break;
        case SPF_DATENTYP_ART_FELD:
            if (dt->feld.anzahl >= 0)
            {
                bis_json_schreiber_zeichen(buf, '[');
                bis_json_schreiber_ganz(buf, dt->feld.anzahl);
                bis_json_schreiber_zeichen(buf, ']');
            }
            else
            {
                bis_json_schreiber_cstr(buf, "[]");
            }
            lsp_datentyp_formatieren(buf, dt->feld.basis, tiefe + 1);
            break;
        case SPF_DATENTYP_ART_DYN:
            bis_json_schreiber_cstr(buf, "dyn ");
            if (dt->dyn.vertrag != NULL && dt->dyn.vertrag->symbol != NULL)
            {
                bis_json_schreiber_roh(buf, dt->dyn.vertrag->symbol->name.daten, dt->dyn.vertrag->symbol->name.größe);
            }
            else
            {
                bis_json_schreiber_cstr(buf, "Vertrag");
            }
            break;
        case SPF_DATENTYP_ART_SCHABLONE:
        case SPF_DATENTYP_ART_VEREINIGUNG:
        case SPF_DATENTYP_ART_BÜNDEL:
        case SPF_DATENTYP_ART_VARIANTE:
        case SPF_DATENTYP_ART_VERTRAG:
            if (dt->monomorph_name.daten != NULL && dt->monomorph_name.größe > 0)
            {
                bis_json_schreiber_roh(buf, dt->monomorph_name.daten, dt->monomorph_name.größe);
            }
            else if (dt->symbol != NULL && dt->symbol->name.daten != NULL && dt->symbol->name.größe > 0)
            {
                bis_json_schreiber_roh(buf, dt->symbol->name.daten, dt->symbol->name.größe);
            }
            else if (dt->art == SPF_DATENTYP_ART_SCHABLONE)
            {
                bis_json_schreiber_cstr(buf, "schablone");
            }
            else if (dt->art == SPF_DATENTYP_ART_VEREINIGUNG)
            {
                bis_json_schreiber_cstr(buf, "vereinigung");
            }
            else if (dt->art == SPF_DATENTYP_ART_VARIANTE)
            {
                bis_json_schreiber_cstr(buf, "variante");
            }
            else
            {
                bis_json_schreiber_cstr(buf, "vertrag");
            }
            break;
        case SPF_DATENTYP_ART_ROUTINE:
        {
            if (dt->routine.ist_c)
            {
                bis_json_schreiber_cstr(buf, "fremd ");
            }
            bis_json_schreiber_zeichen(buf, '(');
            g32 p_anz = bis_feld_anzahl(dt->routine.parameter);
            for (g32 i = 0; i < p_anz; ++i)
            {
                if (i > 0) bis_json_schreiber_cstr(buf, "; ");
                SEM_datentyp_t* pt = *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.parameter, i);
                lsp_datentyp_formatieren(buf, pt, tiefe + 1);
            }
            bis_json_schreiber_zeichen(buf, ')');
            g32 r_anz = bis_feld_anzahl(dt->routine.rückgaben);
            if (r_anz > 1)
            {
                bis_json_schreiber_cstr(buf, " -> (");
                for (g32 i = 0; i < r_anz; ++i)
                {
                    if (i > 0) bis_json_schreiber_cstr(buf, "; ");
                    SEM_datentyp_t* rt = *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.rückgaben, i);
                    lsp_datentyp_formatieren(buf, rt, tiefe + 1);
                }
                bis_json_schreiber_zeichen(buf, ')');
            }
            else if (dt->routine.rückgabe != NULL && dt->routine.rückgabe->art != SPF_DATENTYP_ART_EINHEIT)
            {
                bis_json_schreiber_cstr(buf, " -> ");
                lsp_datentyp_formatieren(buf, dt->routine.rückgabe, tiefe + 1);
            }
            break;
        }
        case SPF_DATENTYP_ART_GENERIK_PARAM:
            if (dt->generik_param.name.daten != NULL && dt->generik_param.name.größe > 0)
            {
                bis_json_schreiber_roh(buf, dt->generik_param.name.daten, dt->generik_param.name.größe);
            }
            else
            {
                bis_json_schreiber_cstr(buf, "T");
            }
            break;
        default:
            bis_json_schreiber_cstr(buf, "ungültig");
            break;
    }
}

// --- publishDiagnostics ---

// Der Text einer Meldung. Eingefügten Code sieht der Editor nicht, darum steht die Zeile dabei
static void
lsp_meldungstext_schreiben(BIS_json_schreiber_t* body, const SPF_meldung_t* m)
{
    const SPF_stelle_t* stelle = &m->spanne.von;
    if (spf_stelle_eingefügt(stelle) == NULL)
    {
        bis_json_schreiber_str(body, m->fehler->text);
        return;
    }
    SPF_quelle_position_t ort = spf_quelle_position_aus_text(spf_stelle_text(stelle), stelle->versatz);
    char puffer[2048];
    int n = snprintf(puffer, sizeof(puffer), "%.*s (im eingefügten Code: %.*s)",
        (int)m->fehler->text.größe, m->fehler->text.daten,
        (int)(ort.zeilen_ende_byte - ort.zeilen_anfang_byte), spf_stelle_text(stelle).daten + ort.zeilen_anfang_byte);
    if (n < 0 || n >= (int)sizeof(puffer))
    {
        bis_json_schreiber_str(body, m->fehler->text);
        return;
    }
    bis_json_schreiber_str(body, (BIS_text_t){ .daten = puffer, .größe = n });
}

// Inaktive `#wenn`-Zweige als Hinweis (severity 4) mit DiagnosticTag.Unnecessary (1) ausgrauen.
// Nur echt entschiedene `#wenn` dieser Datei: fehlerhafte, zyklische, in verworfenen Zweigen
// verschachtelte und von Typparametern abhängige Bedingungen haben nicht den Zustand FERTIG.
static void
lsp_inaktive_zweige_schreiben(
    BIS_json_schreiber_t* body,
    const SPF_lsp_dokument_t* dok,
    w32* erstes)
{
    if (body == NULL || dok == NULL || dok->asb == NULL || dok->asb->auflösung == NULL || dok->quelle == NULL)
    {
        return;
    }

    const SPF_auflösung_t* auflösung = dok->asb->auflösung;
    n64 anzahl = bis_sf_anzahl(&auflösung->bedingte);
    for (n64 i = 0; i < anzahl; ++i)
    {
        const SPF_auflösung_eintrag_t* e = bis_sf_element(&auflösung->bedingte, i);
        if (e == NULL || e->zustand != SPF_AUFLÖSUNG_FERTIG)
        {
            continue;
        }
        SYN_knoten_t* k = e->knoten;
        if (k == NULL || k->anweisung == NULL || k->herkunft == NULL || k->anweisung->bedingt.abhängig)
        {
            continue;
        }
        if (!lsp_pfade_gleich(k->herkunft->quelle, dok->quelle->name))
        {
            continue;
        }

        BIS_Feld(SPF_glied_t*) glieder = k->herkunft->glieder;
        g32 glied_anz = bis_feld_anzahl(glieder);
        g32 von_idx = 0;
        g32 bis_idx = 0;
        if (!k->anweisung->bedingt.wahr)
        {
            von_idx = k->anweisung->bedingt.dann_anfang;
            bis_idx = k->anweisung->bedingt.dann_ende;
        }
        else if (k->anweisung->bedingt.sonst_ende > k->anweisung->bedingt.sonst_anfang)
        {
            von_idx = k->anweisung->bedingt.sonst_anfang;
            if (von_idx > 0 && von_idx - 1 < glied_anz)
            {
                SPF_glied_t* davor = bis_feld_zgr_element(glieder, von_idx - 1);
                if (davor != NULL && davor->art == SPF_GLIED_BEZEICHNER &&
                    bis_text_ist_gleich(davor->text, bis_text(SCHLÜSSELWORT_SONST)))
                {
                    von_idx -= 1;
                }
            }
            bis_idx = k->anweisung->bedingt.sonst_ende;
        }
        else
        {
            continue;
        }

        if (von_idx < 0 || von_idx >= glied_anz || bis_idx <= von_idx)
        {
            continue;
        }
        if (bis_idx > glied_anz)
        {
            bis_idx = glied_anz;
        }
        while (bis_idx > von_idx)
        {
            SPF_glied_t* ende_g = bis_feld_zgr_element(glieder, bis_idx - 1);
            if (ende_g == NULL || ende_g->art == SPF_GLIED_ENDE)
            {
                bis_idx -= 1;
            }
            else
            {
                break;
            }
        }
        if (bis_idx <= von_idx)
        {
            continue;
        }

        SPF_glied_t* start_g = bis_feld_zgr_element(glieder, von_idx);
        SPF_glied_t* ende_g = bis_feld_zgr_element(glieder, bis_idx - 1);
        if (start_g == NULL || ende_g == NULL)
        {
            continue;
        }

        SPF_spanne_t spanne = spf_spanne_bereich(start_g->spanne, ende_g->spanne);
        if (spanne.bis.versatz <= spanne.von.versatz)
        {
            continue;
        }

        if (!*erstes) bis_json_schreiber_zeichen(body, ',');
        *erstes = false;

        bis_json_schreiber_cstr(body, "{\"range\":");
        lsp_spanne_als_bereich_schreiben(body, dok->quelle, spanne);
        bis_json_schreiber_cstr(
            body,
            ",\"severity\":4,\"code\":\"inaktiver-zweig\",\"source\":\"sss\","
            "\"message\":\"Inaktiver #wenn-Zweig\",\"tags\":[1]}");
    }
}

static void
lsp_diagnosen_senden(
    SPF_lsp_server_t* server,
    BIS_text_t uri,
    const SPF_lsp_dokument_t* dok,
    BIS_json_schreiber_t* ausgabe)
{
    BIS_json_schreiber_t body;
    bis_json_schreiber_init(&body, server->bs);

    bis_json_schreiber_cstr(&body, "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/publishDiagnostics\",\"params\":{\"uri\":");
    bis_json_schreiber_str(&body, uri);
    bis_json_schreiber_cstr(&body, ",\"diagnostics\":[");

    if (dok != NULL && dok->hat_analyse)
    {
        w32 erstes = true;
        if (dok->diagnostik != NULL)
        {
            g32 anz = bis_feld_anzahl(dok->diagnostik->meldungen);
            for (g32 i = 0; i < anz; ++i)
            {
                SPF_meldung_t* m = (SPF_meldung_t*)bis_feld_zgr_element(dok->diagnostik->meldungen, i);
                if (m == NULL || m->fehler == NULL)
                {
                    continue;
                }

                if (!erstes) bis_json_schreiber_zeichen(&body, ',');
                erstes = false;

                // Was in eingefügtem Code steht, zeigt der Editor am `#einfügen`
                const SPF_spanne_t* sichtbar = &m->spanne;
                while (spf_stelle_eingefügt(&sichtbar->von) != NULL)
                {
                    sichtbar = spf_stelle_eingefügt(&sichtbar->von);
                }
                bis_json_schreiber_cstr(&body, "{\"range\":");
                lsp_spanne_als_bereich_schreiben(&body, dok->quelle, *sichtbar);

                g64 sev = 1; // Error
                if (m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_WARNUNG) sev = 2;
                else if (m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_HINWEIS) sev = 3;

                bis_json_schreiber_cstr(&body, ",\"severity\":");
                bis_json_schreiber_ganz(&body, sev);
                bis_json_schreiber_cstr(&body, ",\"code\":");
                bis_json_schreiber_ganz(&body, (g64)m->fehler->kennung);
                bis_json_schreiber_cstr(&body, ",\"source\":\"sss\",\"message\":");
                lsp_meldungstext_schreiben(&body, m);
                bis_json_schreiber_zeichen(&body, '}');
            }
        }
        lsp_inaktive_zweige_schreiben(&body, dok, &erstes);
    }

    bis_json_schreiber_cstr(&body, "]}}");
    lsp_frame_anhängen(ausgabe, &body);
    bis_json_schreiber_zerstören(&body);
}

// --- AST- & Symbol-Auflösung für Hover, Definition, Completion & DocumentSymbol ---

typedef struct LSP_fund_t
{
    w32 gefunden;
    BIS_text_t name;
    BIS_text_t art_bezeichnung;
    SEM_datentyp_t* datentyp;
    SPF_spanne_t ziel_spanne;
    const SPF_name_stelle_t* stelle; // Vorkommen aus dem Namensverzeichnis, sonst NULL
    BIS_text_t ziel_datei;
    w32 hat_ziel_datei;
} LSP_fund_t;

static w32
lsp_spanne_enthält_byte(SPF_spanne_t sp, g32 byte_pos)
{
    g32 start = sp.von.versatz;
    g32 ende = sp.bis.versatz;
    return byte_pos >= start && byte_pos <= ende;
}

static w32
lsp_knoten_in_dokument(const SPF_lsp_dokument_t* dok, SPF_spanne_t sp)
{
    if (dok == NULL || dok->quelle == NULL)
    {
        return false;
    }
    if (spf_stelle_datei(&sp.von).daten == NULL || spf_stelle_datei(&sp.von).größe <= 0)
    {
        return true;
    }
    return lsp_pfade_gleich(spf_stelle_datei(&sp.von), dok->quelle->name);
}

static const char*
lsp_symbol_art_bezeichnung(const SEM_symbol_t* sym)
{
    if (sym == NULL) return "Symbol";
    switch (sym->art)
    {
        case SYM_ROUTINE:   return "routine";
        case SYM_VARIABLE:  return sym->ist_parameter ? "parameter" : "variable";
        case SYM_KONSTANTE: return "konstante";
        case SYM_MODUL:     return "modul";
        case SYM_BIBLIOTHEK: return "bibliothek";
        case SYM_DATENTYP:
            if (sym->datentyp != NULL)
            {
                if (sym->datentyp->art == SPF_DATENTYP_ART_SCHABLONE)   return "schablone";
                if (sym->datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG) return "vereinigung";
                if (sym->datentyp->art == SPF_DATENTYP_ART_VARIANTE)    return "variante";
                if (sym->datentyp->art == SPF_DATENTYP_ART_VERTRAG)     return "vertrag";
            }
            return "typ";
        default:
            return "symbol";
    }
}

static g32
lsp_glied_bei_byte(const SPF_lsp_dokument_t* dok, g32 byte_pos)
{
    if (dok == NULL || !dok->hat_analyse)
    {
        return -1;
    }

    g32 anz = bis_feld_anzahl(dok->glieder);
    // 1. Exakter Treffer innerhalb [start, ende)
    for (g32 i = 0; i < anz; ++i)
    {
        SPF_glied_t* g = (SPF_glied_t*)bis_feld_zgr_element(dok->glieder, i);
        if (g == NULL || g->art == SPF_GLIED_ENDE)
        {
            continue;
        }
        g32 start = g->spanne.von.versatz;
        g32 ende = g->spanne.bis.versatz;
        if (byte_pos >= start && byte_pos < ende)
        {
            return i;
        }
    }

    // 2. Fallback: Cursor unmittelbar hinter einem Bezeichner (byte_pos == ende)
    for (g32 i = 0; i < anz; ++i)
    {
        SPF_glied_t* g = (SPF_glied_t*)bis_feld_zgr_element(dok->glieder, i);
        if (g == NULL || g->art != SPF_GLIED_BEZEICHNER)
        {
            continue;
        }
        g32 ende = g->spanne.bis.versatz;
        if (byte_pos == ende)
        {
            return i;
        }
    }
    return -1;
}

static void
lsp_lokale_symbole_in_block_suchen(
    SYN_knoten_t* knoten,
    g32 cursor_byte,
    BIS_text_t such_name,
    LSP_fund_t* fund,
    g32 tiefe)
{
    if (knoten == NULL || tiefe > 48)
    {
        return;
    }

    switch (knoten->art)
    {
        case AST_KNOTEN_ANWEISUNG_BLOCK:
        {
            g32 anz = bis_feld_anzahl(knoten->anweisung->block.anweisungen);
            for (g32 i = 0; i < anz; ++i)
            {
                SYN_knoten_t* a = (SYN_knoten_t*)bis_feld_zgr_element(knoten->anweisung->block.anweisungen, i);
                lsp_lokale_symbole_in_block_suchen(a, cursor_byte, such_name, fund, tiefe + 1);
            }
            break;
        }
        case AST_KNOTEN_ANWEISUNG_DEKLARATION:
        {
            SYN_knoten_t* dekl = knoten->anweisung->deklaration.deklaration;
            if (dekl != NULL && dekl->deklaration != NULL && dekl->spanne.von.versatz <= cursor_byte)
            {
                g32 n_anz = bis_feld_anzahl(dekl->deklaration->namen);
                for (g32 i = 0; i < n_anz; ++i)
                {
                    SYN_knoten_t* nk = (SYN_knoten_t*)bis_feld_zgr_element(dekl->deklaration->namen, i);
                    if (nk != NULL && nk->ausdruck != NULL &&
                        bis_text_ist_gleich(nk->ausdruck->bezeichner.wert, such_name))
                    {
                        fund->gefunden = true;
                        fund->name = nk->ausdruck->bezeichner.wert;
                        fund->art_bezeichnung = bis_text(
                            dekl->deklaration->symbol != NULL
                                ? (char*)lsp_symbol_art_bezeichnung(dekl->deklaration->symbol)
                                : "variable");
                        fund->datentyp = dekl->datentyp != NULL
                            ? dekl->datentyp
                            : (dekl->deklaration->symbol != NULL ? dekl->deklaration->symbol->datentyp : NULL);
                        fund->ziel_spanne = nk->spanne;
                    }
                }
            }
            break;
        }
        case AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG:
        {
            if (knoten->spanne.von.versatz <= cursor_byte)
            {
                g32 z_anz = bis_feld_anzahl(knoten->anweisung->mehrfach_bindung.ziele);
                for (g32 i = 0; i < z_anz; ++i)
                {
                    SYN_bindung_ziel_t* z = (SYN_bindung_ziel_t*)bis_feld_zgr_element(
                        knoten->anweisung->mehrfach_bindung.ziele, i);
                    if (z != NULL && z->ist_deklaration && bis_text_ist_gleich(z->name, such_name))
                    {
                        fund->gefunden = true;
                        fund->name = z->name;
                        fund->art_bezeichnung = bis_text("variable");
                        fund->datentyp = z->datentyp != NULL ? z->datentyp : (z->symbol != NULL ? z->symbol->datentyp : NULL);
                        fund->ziel_spanne = z->spanne;
                    }
                }
            }
            break;
        }
        case AST_KNOTEN_ANWEISUNG_WENN:
            if (lsp_spanne_enthält_byte(knoten->spanne, cursor_byte))
            {
                lsp_lokale_symbole_in_block_suchen(knoten->anweisung->wenn.rumpf, cursor_byte, such_name, fund, tiefe + 1);
                lsp_lokale_symbole_in_block_suchen(knoten->anweisung->wenn.alternative, cursor_byte, such_name, fund, tiefe + 1);
            }
            break;
        case AST_KNOTEN_ANWEISUNG_SOLANGE:
            if (lsp_spanne_enthält_byte(knoten->spanne, cursor_byte))
            {
                lsp_lokale_symbole_in_block_suchen(knoten->anweisung->solange.rumpf, cursor_byte, such_name, fund, tiefe + 1);
            }
            break;
        case AST_KNOTEN_ANWEISUNG_FÜR:
            if (lsp_spanne_enthält_byte(knoten->spanne, cursor_byte))
            {
                SYN_knoten_t* idx = knoten->anweisung->für.index;
                if (idx != NULL && idx->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER &&
                    idx->ausdruck != NULL && bis_text_ist_gleich(idx->ausdruck->bezeichner.wert, such_name))
                {
                    fund->gefunden = true;
                    fund->name = idx->ausdruck->bezeichner.wert;
                    fund->art_bezeichnung = bis_text("schleifenindex");
                    fund->datentyp = idx->datentyp;
                    fund->ziel_spanne = idx->spanne;
                }
                lsp_lokale_symbole_in_block_suchen(knoten->anweisung->für.rumpf, cursor_byte, such_name, fund, tiefe + 1);
            }
            break;
        case AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG:
            if (lsp_spanne_enthält_byte(knoten->spanne, cursor_byte))
            {
                lsp_lokale_symbole_in_block_suchen(knoten->anweisung->schiebe_umgebung.rumpf, cursor_byte, such_name, fund, tiefe + 1);
            }
            break;
        case AST_KNOTEN_ANWEISUNG_MIT_RAHMEN:
            if (lsp_spanne_enthält_byte(knoten->spanne, cursor_byte))
            {
                SYN_knoten_t* nm = knoten->anweisung->mit_rahmen.name;
                if (nm != NULL && nm->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER &&
                    nm->ausdruck != NULL && bis_text_ist_gleich(nm->ausdruck->bezeichner.wert, such_name))
                {
                    fund->gefunden = true;
                    fund->name = nm->ausdruck->bezeichner.wert;
                    fund->art_bezeichnung = bis_text("variable");
                    fund->datentyp = nm->datentyp != NULL ? nm->datentyp : knoten->anweisung->mit_rahmen.rahmen_typ;
                    fund->ziel_spanne = nm->spanne;
                }
                lsp_lokale_symbole_in_block_suchen(knoten->anweisung->mit_rahmen.rumpf, cursor_byte, such_name, fund, tiefe + 1);
            }
            break;
        default:
            break;
    }
}

static w32
lsp_routine_enthält_byte(SYN_knoten_t* dekl, g32 cursor_byte)
{
    if (dekl == NULL)
    {
        return false;
    }
    if (lsp_spanne_enthält_byte(dekl->spanne, cursor_byte))
    {
        return true;
    }
    if (dekl->deklaration != NULL && dekl->deklaration->routine.ausdruck != NULL)
    {
        SYN_knoten_t* ra = dekl->deklaration->routine.ausdruck;
        if (lsp_spanne_enthält_byte(ra->spanne, cursor_byte))
        {
            return true;
        }
        if (ra->ausdruck != NULL && ra->ausdruck->routine.rumpf != NULL &&
            lsp_spanne_enthält_byte(ra->ausdruck->routine.rumpf->spanne, cursor_byte))
        {
            return true;
        }
    }
    return false;
}

static SYN_knoten_t*
lsp_umgebende_routine_finden(const SPF_lsp_dokument_t* dok, g32 cursor_byte)
{
    if (dok == NULL || dok->asb == NULL)
    {
        return NULL;
    }

    g32 anz = bis_feld_anzahl(dok->asb->anweisungen);
    for (g32 i = 0; i < anz; ++i)
    {
        SYN_knoten_t* a = (SYN_knoten_t*)bis_feld_zgr_element(dok->asb->anweisungen, i);
        if (a == NULL || a->art != AST_KNOTEN_ANWEISUNG_DEKLARATION || a->anweisung == NULL)
        {
            continue;
        }
        SYN_knoten_t* dekl = a->anweisung->deklaration.deklaration;
        if (dekl == NULL || !lsp_knoten_in_dokument(dok, dekl->spanne))
        {
            continue;
        }
        if (dekl->art == AST_KNOTEN_DEKLARATION_ROUTINE && lsp_routine_enthält_byte(dekl, cursor_byte))
        {
            return dekl;
        }
        if (dekl->art == AST_KNOTEN_DEKLARATION_IMPL && dekl->deklaration != NULL)
        {
            g32 m_anz = bis_feld_anzahl(dekl->deklaration->impl.methoden);
            for (g32 j = 0; j < m_anz; ++j)
            {
                SYN_knoten_t* m = (SYN_knoten_t*)bis_feld_zgr_element(dekl->deklaration->impl.methoden, j);
                if (m != NULL && lsp_routine_enthält_byte(m, cursor_byte))
                {
                    return m;
                }
            }
        }
    }
    return NULL;
}

static w32
lsp_lokal_suchen(const SPF_lsp_dokument_t* dok, g32 cursor_byte, BIS_text_t name, LSP_fund_t* fund)
{
    SYN_knoten_t* rdekl = lsp_umgebende_routine_finden(dok, cursor_byte);
    if (rdekl == NULL || rdekl->deklaration == NULL || rdekl->deklaration->routine.ausdruck == NULL)
    {
        return false;
    }

    SYN_knoten_t* rausdr = rdekl->deklaration->routine.ausdruck;
    if (rausdr->ausdruck == NULL)
    {
        return false;
    }

    // 1. Parameter der umschließenden Routine prüfen
    g32 p_anz = bis_feld_anzahl(rausdr->ausdruck->routine.parameter);
    for (g32 i = 0; i < p_anz; ++i)
    {
        SYN_knoten_t* p = (SYN_knoten_t*)bis_feld_zgr_element(rausdr->ausdruck->routine.parameter, i);
        if (p == NULL || p->deklaration == NULL)
        {
            continue;
        }
        g32 n_anz = bis_feld_anzahl(p->deklaration->namen);
        for (g32 k = 0; k < n_anz; ++k)
        {
            SYN_knoten_t* nk = (SYN_knoten_t*)bis_feld_zgr_element(p->deklaration->namen, k);
            if (nk != NULL && nk->ausdruck != NULL && bis_text_ist_gleich(nk->ausdruck->bezeichner.wert, name))
            {
                fund->gefunden = true;
                fund->name = nk->ausdruck->bezeichner.wert;
                fund->art_bezeichnung = bis_text("parameter");
                fund->datentyp = p->datentyp != NULL
                    ? p->datentyp
                    : (p->deklaration->symbol != NULL ? p->deklaration->symbol->datentyp : NULL);
                fund->ziel_spanne = nk->spanne;
                return true;
            }
        }
    }

    // 2. Lokale Deklarationen im Rumpf bis cursor_byte prüfen
    lsp_lokale_symbole_in_block_suchen(rausdr->ausdruck->routine.rumpf, cursor_byte, name, fund, 0);
    return fund->gefunden;
}

#define LSP_KETTE_MAX 32

// Füllt `kette` mit `datentyp` und allen darin per »mit« eingebetteten Schablonen
static g32
lsp_schablonen_kette(SEM_datentyp_t* datentyp, SEM_datentyp_t** kette)
{
    g32 anzahl = 0;
    if (datentyp != NULL)
    {
        kette[anzahl++] = datentyp;
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        if (kette[i]->art != SPF_DATENTYP_ART_SCHABLONE && kette[i]->art != SPF_DATENTYP_ART_VEREINIGUNG)
        {
            continue;
        }
        g32 f_anz = bis_feld_anzahl(kette[i]->schablone.eigenschaften);
        for (g32 f = 0; f < f_anz && anzahl < LSP_KETTE_MAX; ++f)
        {
            SEM_datentyp_schablone_eigenschaft_t* e =
                (SEM_datentyp_schablone_eigenschaft_t*)bis_feld_zgr_element(kette[i]->schablone.eigenschaften, f);
            if (e != NULL && e->ist_eingebettet && e->datentyp != NULL)
            {
                kette[anzahl++] = e->datentyp;
            }
        }
    }
    return anzahl;
}

static w32
lsp_hat_mitglied(const SPF_lsp_dokument_t* dok, SEM_datentyp_t* datentyp, BIS_text_t name)
{
    if (datentyp->art == SPF_DATENTYP_ART_SCHABLONE || datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG)
    {
        g32 f_anz = bis_feld_anzahl(datentyp->schablone.eigenschaften);
        for (g32 f = 0; f < f_anz; ++f)
        {
            SEM_datentyp_schablone_eigenschaft_t* e =
                (SEM_datentyp_schablone_eigenschaft_t*)bis_feld_zgr_element(datentyp->schablone.eigenschaften, f);
            if (e != NULL && bis_text_ist_gleich(e->name, name))
            {
                return true;
            }
        }
    }
    if (dok->semantik == NULL)
    {
        return false;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&dok->semantik->impls); ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&dok->semantik->impls, i);
        if (imp == NULL || imp->ziel_typ != datentyp || imp->geerbt_feld.größe > 0) continue;
        for (n64 j = 0; j < bis_sf_anzahl(&imp->methoden); ++j)
        {
            SEM_impl_methode_t* m = bis_sf_element(&imp->methoden, j);
            if (m != NULL && bis_text_ist_gleich(m->name, name))
            {
                return true;
            }
        }
    }
    return false;
}

// Eine Methode ist überdeckt, wenn ein Typ weiter vorne in der Kette den Namen besitzt
static w32
lsp_ist_überdeckt(const SPF_lsp_dokument_t* dok, SEM_datentyp_t** kette, g32 index, BIS_text_t name)
{
    for (g32 i = 0; i < index; ++i)
    {
        if (lsp_hat_mitglied(dok, kette[i], name))
        {
            return true;
        }
    }
    return false;
}

static const char*
lsp_stelle_art_bezeichnung(const SPF_name_stelle_t* stelle)
{
    // Typen genauer benennen
    if (stelle->art == SPF_NAME_TYP && stelle->datentyp != NULL)
    {
        if (stelle->datentyp->art == SPF_DATENTYP_ART_SCHABLONE)   return "schablone";
        if (stelle->datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG) return "vereinigung";
        if (stelle->datentyp->art == SPF_DATENTYP_ART_VARIANTE)    return "variante";
        if (stelle->datentyp->art == SPF_DATENTYP_ART_VERTRAG)     return "vertrag";
    }
    return spf_name_art_bezeichnung(stelle->art);
}

static w32
lsp_symbol_an_position_auflösen(
    SPF_lsp_dokument_t* dok,
    g32 byte_pos,
    LSP_fund_t* fund)
{
    memset(fund, 0, sizeof(LSP_fund_t));
    if (dok == NULL || !dok->hat_analyse || dok->semantik == NULL)
    {
        return false;
    }

    g32 idx = lsp_glied_bei_byte(dok, byte_pos);
    if (idx < 0)
    {
        return false;
    }

    SPF_glied_t* g = (SPF_glied_t*)bis_feld_zgr_element(dok->glieder, idx);
    if (g == NULL)
    {
        return false;
    }

    // Sonderfall: #import "datei.sss" / #lade "datei.sss" -> Sprung zur Zieldatei!
    if (g->art == SPF_GLIED_TEXT && idx >= 2)
    {
        SPF_glied_t* davor1 = (SPF_glied_t*)bis_feld_zgr_element(dok->glieder, idx - 1);
        SPF_glied_t* davor2 = (SPF_glied_t*)bis_feld_zgr_element(dok->glieder, idx - 2);
        if (davor2 != NULL && davor2->art == SPF_GLIED_RAUTE &&
            davor1 != NULL && davor1->art == SPF_GLIED_BEZEICHNER &&
            (bis_text_ist_gleich(davor1->text, bis_text("import")) ||
             bis_text_ist_gleich(davor1->text, bis_text("lade"))))
        {
            BIS_text_t roh_pfad = g->text;
            // Umgebende Anführungszeichen ("..." oder »...«) entfernen, falls vorhanden
            if (roh_pfad.größe >= 2 && roh_pfad.daten[0] == '"' && roh_pfad.daten[roh_pfad.größe - 1] == '"')
            {
                roh_pfad.daten += 1;
                roh_pfad.größe -= 2;
                roh_pfad.länge = bis_text_länge(roh_pfad);
            }
            else if (roh_pfad.größe >= 4 &&
                     (n8)roh_pfad.daten[0] == 0xC2 && (n8)roh_pfad.daten[1] == 0xBB &&
                     (n8)roh_pfad.daten[roh_pfad.größe - 2] == 0xC2 && (n8)roh_pfad.daten[roh_pfad.größe - 1] == 0xAB)
            {
                roh_pfad.daten += 2;
                roh_pfad.größe -= 4;
                roh_pfad.länge = bis_text_länge(roh_pfad);
            }
            BIS_text_t aufgelöst = spf_modul_pfad_auflösen(&dok->schöpfer, dok->quelle->name, roh_pfad);
            if (aufgelöst.größe > 0)
            {
                fund->gefunden = true;
                fund->name = roh_pfad;
                fund->art_bezeichnung = bis_text(
                    bis_text_ist_gleich(davor1->text, bis_text("import")) ? "import" : "lade");
                fund->ziel_datei = aufgelöst;
                fund->hat_ziel_datei = true;
                fund->ziel_spanne = spf_spanne();
                return true;
            }
        }
    }

    if (g->art != SPF_GLIED_BEZEICHNER)
    {
        return false;
    }

    // Alles Weitere hat die Semantik beim Auflösen im Namensverzeichnis festgehalten
    const SPF_name_stelle_t* stelle = spf_verzeichnis_stelle_bei(dok->verzeichnis, dok->quelle->name, byte_pos);
    if (stelle == NULL)
    {
        return false;
    }

    fund->gefunden = true;
    fund->name = stelle->name;
    fund->stelle = stelle;
    fund->datentyp = stelle->datentyp;
    fund->art_bezeichnung = bis_text((char*)lsp_stelle_art_bezeichnung(stelle));
    if (stelle->dekl_datei.daten != NULL)
    {
        fund->ziel_datei = stelle->dekl_datei;
        fund->hat_ziel_datei = true;
    }
    return true;
}

// --- Dokumentationskommentare ---

typedef struct LSP_dok_datei_t
{
    BIS_text_t name;
    SPF_dok_datei_t kommentare;
} LSP_dok_datei_t;

// Je Anfrage: jede Datei wird höchstens einmal gelesen
typedef struct LSP_dok_t
{
    SPF_lsp_dokument_t* dok;
    BIS_speicher_t speicher;
    BIS_SegmentFeld(LSP_dok_datei_t) dateien;
} LSP_dok_t;

static void
lsp_dok_öffnen(LSP_dok_t* doku, SPF_lsp_dokument_t* dok)
{
    doku->dok = dok;
    doku->speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    bis_sf_init(&doku->dateien);
}

static void
lsp_dok_schließen(LSP_dok_t* doku)
{
    bis_speicher_arena_zerstören(&doku->speicher);
}

// Dokumentation der Deklaration, deren Name in `datei` bei `name_von` steht
static BIS_text_t
lsp_dok_text(LSP_dok_t* doku, BIS_text_t datei, g32 name_von)
{
    LSP_dok_datei_t* gelesen = NULL;
    for (n64 i = 0; gelesen == NULL && i < bis_sf_anzahl(&doku->dateien); ++i)
    {
        LSP_dok_datei_t* d = bis_sf_element(&doku->dateien, i);
        if (lsp_pfade_gleich(d->name, datei))
        {
            gelesen = d;
        }
    }
    if (gelesen == NULL)
    {
        BIS_datei_t quelle = {0};
        if (lsp_pfade_gleich(datei, doku->dok->quelle->name))
        {
            quelle.inhalt = doku->dok->quelle->inhalt;
        }
        else if (!spf_schöpfer_datei_einlesen(&doku->dok->schöpfer, &doku->speicher, datei, &quelle))
        {
            return (BIS_text_t){0};
        }
        LSP_dok_datei_t neu = { .name = datei };
        spf_dokumentation_lesen(&doku->speicher, &neu.kommentare, quelle.inhalt);
        bis_sf_hinzufügen(&doku->speicher, &doku->dateien, neu);
        gelesen = bis_sf_letztes(&doku->dateien);
    }
    return spf_dokumentation_zu(&doku->speicher, &gelesen->kommentare, name_von);
}

// Dokumentation zu `name`: erste Deklaration dieses Namens ab `anker`; `art` 0 lässt jede zu
static BIS_text_t
lsp_dok_ab(LSP_dok_t* doku, BIS_text_t name, SPF_spanne_t anker, g32 art)
{
    const SPF_verzeichnis_t* verzeichnis = doku->dok->verzeichnis;
    if (verzeichnis == NULL || spf_stelle_datei(&anker.von).daten == NULL)
    {
        return (BIS_text_t){0};
    }

    const SPF_name_stelle_t* dekl = NULL;
    for (n64 i = 0; i < bis_sf_anzahl(&verzeichnis->stellen); ++i)
    {
        const SPF_name_stelle_t* s = bis_sf_element(&verzeichnis->stellen, i);
        if (s->ist_deklaration && s->von >= anker.von.versatz && (dekl == NULL || s->von < dekl->von) &&
            (art == 0 || s->art == art) && bis_text_ist_gleich(s->name, name) &&
            lsp_pfade_gleich(s->datei, spf_stelle_datei(&anker.von)))
        {
            dekl = s;
        }
    }
    return dekl != NULL ? lsp_dok_text(doku, dekl->datei, dekl->von) : (BIS_text_t){0};
}

static BIS_text_t
lsp_dok_symbol(LSP_dok_t* doku, const SEM_symbol_t* sym)
{
    return sym != NULL ? lsp_dok_ab(doku, sym->name, sym->spanne, 0) : (BIS_text_t){0};
}

// Feld oder Variantenfall von `datentyp`
static BIS_text_t
lsp_dok_mitglied(LSP_dok_t* doku, const SEM_datentyp_t* datentyp, BIS_text_t name, g32 art)
{
    if (datentyp->generik_vorlage != NULL)
    {
        datentyp = datentyp->generik_vorlage;
    }
    if (datentyp->deklaration != NULL)
    {
        return lsp_dok_ab(doku, name, datentyp->deklaration->spanne, art);
    }
    if (datentyp->symbol != NULL)
    {
        return lsp_dok_ab(doku, name, datentyp->symbol->spanne, art);
    }
    return (BIS_text_t){0};
}

// --- Erweiterungen -----------------------------------------------------------------------------------

static w32
lsp_erweiterung_fragen(
    SPF_lsp_dokument_t* dok, n32 dienst, g32 byte_pos, BIS_speicher_t* speicher, SPF_editor_antwort_t* antwort)
{
    return dok->hat_analyse && dok->lexer != NULL && spf_erweiterung_editor_fragen(
        &dok->schöpfer, dok->semantik, dok->lexer, dok->glieder, dienst, byte_pos, speicher, antwort);
}

// Steht der Name nur in einer Vorlage, hat ihn die Erweiterung erfunden, und er geht niemanden etwas an
static w32
lsp_ist_erfunden(const SEM_symbol_t* sym)
{
    return sem_symbol_anker(sym).von.erzeugt;
}

// --- LSP Handler: hover, definition, completion, documentSymbol ---

static void
lsp_hover_behandeln(
    SPF_lsp_server_t* server,
    const BIS_json_wert_t* id,
    const BIS_json_wert_t* params,
    BIS_json_schreiber_t* ausgabe)
{
    BIS_json_schreiber_t body;
    bis_json_schreiber_init(&body, server->bs);
    bis_json_schreiber_cstr(&body, "{\"jsonrpc\":\"2.0\",\"id\":");
    lsp_id_schreiben(&body, id);
    bis_json_schreiber_cstr(&body, ",\"result\":");

    const BIS_json_wert_t* td = bis_json_objekt_feld(params, "textDocument");
    const BIS_json_wert_t* pos = bis_json_objekt_feld(params, "position");
    BIS_text_t uri = bis_json_text_wert(bis_json_objekt_feld(td, "uri"));
    g32 zeile = (g32)bis_json_ganz_wert(bis_json_objekt_feld(pos, "line"), -1);
    g32 zeichen = (g32)bis_json_ganz_wert(bis_json_objekt_feld(pos, "character"), -1);

    SPF_lsp_dokument_t* dok = spf_lsp_dokument_suchen_uri(server, uri);
    LSP_fund_t fund = {0};
    BIS_speicher_t speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_editor_antwort_t antwort = {0};
    w32 eigen = false; // Die Stelle gehört einer Erweiterung
    if (dok != NULL && dok->hat_analyse && zeile >= 0 && zeichen >= 0)
    {
        g32 byte_pos = spf_lsp_position_zu_byte(dok->quelle, zeile, zeichen);
        eigen = lsp_erweiterung_fragen(dok, SSS_DIENST_HOVER, byte_pos, &speicher, &antwort);
        if (!eigen)
        {
            lsp_symbol_an_position_auflösen(dok, byte_pos, &fund);
        }
    }

    if (eigen && antwort.hover.größe > 0)
    {
        bis_json_schreiber_cstr(&body, "{\"contents\":{\"kind\":\"markdown\",\"value\":");
        bis_json_schreiber_str(&body, antwort.hover);
        bis_json_schreiber_cstr(&body, "}}");
    }
    else if (!fund.gefunden)
    {
        bis_json_schreiber_null(&body);
    }
    else
    {
        BIS_json_schreiber_t md;
        bis_json_schreiber_init(&md, server->bs);
        bis_json_schreiber_cstr(&md, "```sss\n");
        if (fund.art_bezeichnung.größe > 0)
        {
            bis_json_schreiber_roh(&md, fund.art_bezeichnung.daten, fund.art_bezeichnung.größe);
            bis_json_schreiber_zeichen(&md, ' ');
        }
        bis_json_schreiber_roh(&md, fund.name.daten, fund.name.größe);
        if (fund.datentyp != NULL)
        {
            bis_json_schreiber_cstr(&md, " | ");
            lsp_datentyp_formatieren(&md, fund.datentyp, 0);
        }
        bis_json_schreiber_cstr(&md, "\n```");

        LSP_dok_t doku;
        lsp_dok_öffnen(&doku, dok);
        if (fund.stelle != NULL && fund.stelle->dekl_datei.daten != NULL)
        {
            BIS_text_t text = lsp_dok_text(&doku, fund.stelle->dekl_datei, fund.stelle->dekl_von);
            // Eine Umsetzung ohne eigenen Text erbt den der Vertragsmethode
            if (text.größe == 0 && fund.stelle->gruppe_datei.daten != NULL)
            {
                text = lsp_dok_text(&doku, fund.stelle->gruppe_datei, fund.stelle->gruppe_von);
            }
            if (text.größe > 0)
            {
                bis_json_schreiber_cstr(&md, "\n\n");
                bis_json_schreiber_roh(&md, text.daten, text.größe);
            }
        }
        lsp_dok_schließen(&doku);

        bis_json_schreiber_cstr(&body, "{\"contents\":{\"kind\":\"markdown\",\"value\":");
        bis_json_schreiber_str(&body, bis_json_schreiber_text(&md));
        bis_json_schreiber_cstr(&body, "}}");
        bis_json_schreiber_zerstören(&md);
    }

    bis_json_schreiber_zeichen(&body, '}');
    lsp_frame_anhängen(ausgabe, &body);
    bis_json_schreiber_zerstören(&body);
    bis_speicher_arena_zerstören(&speicher);
}

// Eine Erweiterung darf jede Zahl nennen; ans Ende der Datei bringt sie erst spf_quelle_position_aus_text
static g32
lsp_byte_begrenzen(g64 byte)
{
    return byte < 0 ? 0 : byte > INT32_MAX ? INT32_MAX : (g32)byte;
}

static void
lsp_definition_behandeln(
    SPF_lsp_server_t* server,
    const BIS_json_wert_t* id,
    const BIS_json_wert_t* params,
    BIS_json_schreiber_t* ausgabe)
{
    BIS_json_schreiber_t body;
    bis_json_schreiber_init(&body, server->bs);
    bis_json_schreiber_cstr(&body, "{\"jsonrpc\":\"2.0\",\"id\":");
    lsp_id_schreiben(&body, id);
    bis_json_schreiber_cstr(&body, ",\"result\":");

    const BIS_json_wert_t* td = bis_json_objekt_feld(params, "textDocument");
    const BIS_json_wert_t* pos = bis_json_objekt_feld(params, "position");
    BIS_text_t uri = bis_json_text_wert(bis_json_objekt_feld(td, "uri"));
    g32 zeile = (g32)bis_json_ganz_wert(bis_json_objekt_feld(pos, "line"), -1);
    g32 zeichen = (g32)bis_json_ganz_wert(bis_json_objekt_feld(pos, "character"), -1);

    SPF_lsp_dokument_t* dok = spf_lsp_dokument_suchen_uri(server, uri);
    LSP_fund_t fund = {0};
    BIS_speicher_t ziel_speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_editor_antwort_t antwort = {0};
    g32 von_byte = 0;
    g32 bis_byte = 0;
    if (dok != NULL && dok->hat_analyse && zeile >= 0 && zeichen >= 0)
    {
        g32 byte_pos = spf_lsp_position_zu_byte(dok->quelle, zeile, zeichen);
        if (lsp_erweiterung_fragen(dok, SSS_DIENST_SPRUNGZIEL, byte_pos, &ziel_speicher, &antwort))
        {
            fund.gefunden = fund.hat_ziel_datei = antwort.hat_ziel;
            fund.ziel_datei = antwort.ziel_datei;
            von_byte = lsp_byte_begrenzen(antwort.ziel_anfang);
            bis_byte = lsp_byte_begrenzen(antwort.ziel_ende);
        }
        else
        {
            lsp_symbol_an_position_auflösen(dok, byte_pos, &fund);
            von_byte = fund.stelle != NULL ? fund.stelle->dekl_von : 0;
            bis_byte = fund.stelle != NULL ? fund.stelle->dekl_bis : 0;
        }
    }

    w32 hat_ort = fund.gefunden &&
        (fund.hat_ziel_datei || !spf_spanne_ist_leer(fund.ziel_spanne));
    // Der Name an der Deklaration, in deren Datei
    BIS_datei_t ziel = {0};
    w32 hat_stelle = hat_ort && (fund.stelle != NULL || antwort.hat_ziel);
    if (hat_stelle)
    {
        if (lsp_pfade_gleich(fund.ziel_datei, dok->quelle->name))
        {
            ziel.inhalt = dok->quelle->inhalt;
        }
        else
        {
            hat_ort = spf_schöpfer_datei_einlesen(&dok->schöpfer, &ziel_speicher, fund.ziel_datei, &ziel);
        }
    }

    if (!hat_ort)
    {
        bis_json_schreiber_null(&body);
    }
    else
    {
        char ziel_uri_buf[4096];
        g64 ziel_uri_len = 0;
        BIS_text_t ziel_uri = uri;
        if (fund.hat_ziel_datei && fund.ziel_datei.größe > 0 &&
            spf_lsp_pfad_zu_uri(fund.ziel_datei, ziel_uri_buf, (g64)sizeof(ziel_uri_buf), &ziel_uri_len))
        {
            ziel_uri.daten = ziel_uri_buf;
            ziel_uri.größe = ziel_uri_len;
            ziel_uri.länge = ziel_uri_len;
        }

        bis_json_schreiber_cstr(&body, "{\"uri\":");
        bis_json_schreiber_str(&body, ziel_uri);
        bis_json_schreiber_cstr(&body, ",\"range\":");
        if (hat_stelle)
        {
            SPF_quelle_position_t von = spf_quelle_position_aus_text(ziel.inhalt, von_byte);
            SPF_quelle_position_t bis = spf_quelle_position_aus_text(ziel.inhalt, bis_byte);
            lsp_bereich_schreiben(
                &body, von.zeile - 1, von.spalte_utf16 - 1, bis.zeile - 1, bis.spalte_utf16 - 1);
        }
        else if (spf_spanne_ist_leer(fund.ziel_spanne))
        {
            lsp_bereich_schreiben(&body, 0, 0, 0, 0);
        }
        else
        {
            lsp_spanne_als_bereich_schreiben(&body, dok->quelle, fund.ziel_spanne);
        }
        bis_json_schreiber_zeichen(&body, '}');
    }

    bis_json_schreiber_zeichen(&body, '}');
    lsp_frame_anhängen(ausgabe, &body);
    bis_json_schreiber_zerstören(&body);
    bis_speicher_arena_zerstören(&ziel_speicher);
}

static w32
lsp_präfix_passt(BIS_text_t name, BIS_text_t präfix)
{
    if (präfix.daten == NULL || präfix.größe <= 0)
    {
        return true;
    }
    if (name.daten == NULL || name.größe < präfix.größe)
    {
        return false;
    }
    for (g64 i = 0; i < präfix.größe; ++i)
    {
        unsigned char a = (unsigned char)name.daten[i];
        unsigned char b = (unsigned char)präfix.daten[i];
        if (a < 128 && b < 128)
        {
            if (tolower(a) != tolower(b)) return false;
        }
        else if (a != b)
        {
            return false;
        }
    }
    return true;
}

static void
lsp_completion_eintrag_schreiben(
    BIS_json_schreiber_t* body,
    w32* erstes,
    BIS_text_t label,
    g32 kind,
    BIS_text_t detail,
    BIS_text_t doku)
{
    if (!(*erstes)) bis_json_schreiber_zeichen(body, ',');
    *erstes = false;

    bis_json_schreiber_cstr(body, "{\"label\":");
    bis_json_schreiber_str(body, label);
    bis_json_schreiber_cstr(body, ",\"kind\":");
    bis_json_schreiber_ganz(body, kind);
    if (detail.daten != NULL && detail.größe > 0)
    {
        bis_json_schreiber_cstr(body, ",\"detail\":");
        bis_json_schreiber_str(body, detail);
    }
    if (doku.größe > 0)
    {
        bis_json_schreiber_cstr(body, ",\"documentation\":{\"kind\":\"markdown\",\"value\":");
        bis_json_schreiber_str(body, doku);
        bis_json_schreiber_zeichen(body, '}');
    }
    bis_json_schreiber_zeichen(body, '}');
}

static g32
lsp_completion_kind_für_symbol(const SEM_symbol_t* sym)
{
    if (sym == NULL) return 1; // Text
    switch (sym->art)
    {
        case SYM_ROUTINE:   return 3;  // Function
        case SYM_VARIABLE:  return 6;  // Variable
        case SYM_KONSTANTE: return 21; // Constant
        case SYM_MODUL:     return 9;  // Module
        case SYM_BIBLIOTHEK: return 9; // Module
        case SYM_DATENTYP:
            if (sym->datentyp != NULL)
            {
                if (sym->datentyp->art == SPF_DATENTYP_ART_SCHABLONE || sym->datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG) return 22; // Struct
                if (sym->datentyp->art == SPF_DATENTYP_ART_VARIANTE)  return 13; // Enum
                if (sym->datentyp->art == SPF_DATENTYP_ART_VERTRAG)   return 8;  // Interface
            }
            return 25; // TypeParameter / Type
        default:
            return 1;
    }
}

static g32
lsp_completion_kind_für_farbe(n32 farbe)
{
    switch (farbe)
    {
        case SSS_FARBE_SCHLÜSSELWORT: return 14; // Keyword
        case SSS_FARBE_TEXT:
        case SSS_FARBE_ZAHL:          return 12; // Value
        case SSS_FARBE_OPERATOR:      return 24; // Operator
        case SSS_FARBE_VARIABLE:      return 6;  // Variable
        case SSS_FARBE_FELD:          return 5;  // Field
        case SSS_FARBE_TYP:           return 22; // Struct
        case SSS_FARBE_ROUTINE:       return 3;  // Function
        default:                      return 1;  // Text
    }
}

// Schlägt die Namen vor, die vor dem Cursor in umschließenden Blöcken per »mit« sichtbar wurden
static void
lsp_completion_mit_namen(
    SPF_lsp_server_t* server,
    SYN_knoten_t* knoten,
    g32 cursor_byte,
    BIS_text_t präfix,
    BIS_json_schreiber_t* body,
    w32* erstes,
    LSP_dok_t* doku,
    g32 tiefe)
{
    if (knoten == NULL || knoten->anweisung == NULL || tiefe > 64 ||
        !lsp_spanne_enthält_byte(knoten->spanne, cursor_byte))
    {
        return;
    }

    switch (knoten->art)
    {
        case AST_KNOTEN_ANWEISUNG_BLOCK:
        {
            g32 anz = bis_feld_anzahl(knoten->anweisung->block.anweisungen);
            for (g32 i = 0; i < anz; ++i)
            {
                SYN_knoten_t* a = (SYN_knoten_t*)bis_feld_zgr_element(knoten->anweisung->block.anweisungen, i);
                if (a != NULL && a->art == AST_KNOTEN_ANWEISUNG_MIT && a->spanne.von.versatz < cursor_byte)
                {
                    g32 s_anz = bis_feld_anzahl(a->anweisung->mit.symbole);
                    for (g32 s = 0; s < s_anz; ++s)
                    {
                        SEM_symbol_t* sym = (SEM_symbol_t*)bis_feld_zgr_element(a->anweisung->mit.symbole, s);
                        if (!lsp_präfix_passt(sym->name, präfix))
                        {
                            continue;
                        }
                        BIS_json_schreiber_t det;
                        bis_json_schreiber_init(&det, server->bs);
                        if (sym->datentyp != NULL) lsp_datentyp_formatieren(&det, sym->datentyp, 0);
                        lsp_completion_eintrag_schreiben(
                            body, erstes, sym->name, lsp_completion_kind_für_symbol(sym), bis_json_schreiber_text(&det),
                            lsp_dok_symbol(doku, sym));
                        bis_json_schreiber_zerstören(&det);
                    }
                }
                lsp_completion_mit_namen(server, a, cursor_byte, präfix, body, erstes, doku, tiefe + 1);
            }
        } break;
        case AST_KNOTEN_ANWEISUNG_WENN:
            lsp_completion_mit_namen(server, knoten->anweisung->wenn.rumpf, cursor_byte, präfix, body, erstes, doku, tiefe + 1);
            lsp_completion_mit_namen(server, knoten->anweisung->wenn.alternative, cursor_byte, präfix, body, erstes, doku, tiefe + 1);
            break;
        case AST_KNOTEN_ANWEISUNG_SOLANGE:
            lsp_completion_mit_namen(server, knoten->anweisung->solange.rumpf, cursor_byte, präfix, body, erstes, doku, tiefe + 1);
            break;
        case AST_KNOTEN_ANWEISUNG_FÜR:
            lsp_completion_mit_namen(server, knoten->anweisung->für.rumpf, cursor_byte, präfix, body, erstes, doku, tiefe + 1);
            break;
        case AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG:
            lsp_completion_mit_namen(server, knoten->anweisung->schiebe_umgebung.rumpf, cursor_byte, präfix, body, erstes, doku, tiefe + 1);
            break;
        case AST_KNOTEN_ANWEISUNG_MIT_RAHMEN:
        {
            SYN_knoten_t* nm = knoten->anweisung->mit_rahmen.name;
            SYN_knoten_t* rumpf = knoten->anweisung->mit_rahmen.rumpf;
            if (nm != NULL && nm->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER && nm->ausdruck != NULL &&
                rumpf != NULL && lsp_spanne_enthält_byte(rumpf->spanne, cursor_byte) &&
                lsp_präfix_passt(nm->ausdruck->bezeichner.wert, präfix))
            {
                SEM_datentyp_t* dt = nm->datentyp != NULL ? nm->datentyp : knoten->anweisung->mit_rahmen.rahmen_typ;
                BIS_json_schreiber_t det;
                bis_json_schreiber_init(&det, server->bs);
                if (dt != NULL) lsp_datentyp_formatieren(&det, dt, 0);
                lsp_completion_eintrag_schreiben(
                    body, erstes, nm->ausdruck->bezeichner.wert, 6, bis_json_schreiber_text(&det),
                    (BIS_text_t){0});
                bis_json_schreiber_zerstören(&det);
            }
            lsp_completion_mit_namen(server, rumpf, cursor_byte, präfix, body, erstes, doku, tiefe + 1);
        } break;
        default:
            break;
    }
}

// Steht der Cursor hinter dem `/` in `#import "…" { /Name = …; /` ? Dann das importierte Modul, sonst NULL
static SPF_modul_t*
lsp_import_argument_modul(SPF_lsp_dokument_t* dok, g32 schrägstrich)
{
    if (dok->glieder.anfang == NULL || dok->semantik == NULL || dok->schöpfer.module == NULL)
    {
        return NULL;
    }
    g32 i = bis_feld_anzahl(dok->glieder) - 1;
    while (i >= 0 && ((SPF_glied_t*)bis_feld_zgr_element(dok->glieder, i))->spanne.von.versatz >= schrägstrich)
    {
        i -= 1;
    }
    for (g32 tiefe = 0, erstes = i; i >= 3; --i)
    {
        SPF_glied_art_e art = ((SPF_glied_t*)bis_feld_zgr_element(dok->glieder, i))->art;
        if (i == erstes && art != SPF_GLIED_GKLAMMER_AUF && art != SPF_GLIED_STRICHPUNKT)
        {
            return NULL; // `/Name = /Eintrag`: ein Wert, kein Parameter
        }
        if (art == SPF_GLIED_GKLAMMER_ZU || art == SPF_GLIED_RKLAMMER_ZU || art == SPF_GLIED_EKLAMMER_ZU)
        {
            tiefe += 1;
        }
        else if (art == SPF_GLIED_GKLAMMER_AUF || art == SPF_GLIED_RKLAMMER_AUF || art == SPF_GLIED_EKLAMMER_AUF)
        {
            tiefe -= 1;
        }
        if (tiefe < 0)
        {
            break;
        }
    }
    if (i < 3)
    {
        return NULL;
    }
    SPF_glied_t* text = bis_feld_zgr_element(dok->glieder, i - 1);
    SPF_glied_t* wort = bis_feld_zgr_element(dok->glieder, i - 2);
    SPF_glied_t* raute = bis_feld_zgr_element(dok->glieder, i - 3);
    if (text->art != SPF_GLIED_TEXT || wort->art != SPF_GLIED_BEZEICHNER || raute->art != SPF_GLIED_RAUTE ||
        !bis_text_ist_gleich(wort->text, bis_text(SCHLÜSSELWORT_IMPORT)))
    {
        return NULL;
    }
    BIS_text_t pfad = spf_modul_pfad_auflösen(&dok->schöpfer, dok->quelle->name, text->text);
    for (n64 m = 0; m < bis_sf_anzahl(&dok->schöpfer.module->module); ++m)
    {
        SPF_modul_t* modul = bis_sf_element(&dok->schöpfer.module->module, m);
        if (modul->asb != NULL && modul->zone != NULL &&
            (bis_text_ist_gleich(modul->pfad, pfad) || bis_text_ist_gleich(modul->dateiname, text->text)))
        {
            return modul;
        }
    }
    return NULL;
}

static void
lsp_completion_behandeln(
    SPF_lsp_server_t* server,
    const BIS_json_wert_t* id,
    const BIS_json_wert_t* params,
    BIS_json_schreiber_t* ausgabe)
{
    BIS_json_schreiber_t body;
    bis_json_schreiber_init(&body, server->bs);
    bis_json_schreiber_cstr(&body, "{\"jsonrpc\":\"2.0\",\"id\":");
    lsp_id_schreiben(&body, id);
    bis_json_schreiber_cstr(&body, ",\"result\":{\"isIncomplete\":false,\"items\":[");

    const BIS_json_wert_t* td = bis_json_objekt_feld(params, "textDocument");
    const BIS_json_wert_t* pos = bis_json_objekt_feld(params, "position");
    BIS_text_t uri = bis_json_text_wert(bis_json_objekt_feld(td, "uri"));
    g32 zeile = (g32)bis_json_ganz_wert(bis_json_objekt_feld(pos, "line"), -1);
    g32 zeichen = (g32)bis_json_ganz_wert(bis_json_objekt_feld(pos, "character"), -1);

    SPF_lsp_dokument_t* dok = spf_lsp_dokument_suchen_uri(server, uri);
    w32 erstes = true;

    if (dok != NULL && dok->hat_analyse && dok->quelle != NULL && zeile >= 0 && zeichen >= 0)
    {
        g32 byte_pos = spf_lsp_position_zu_byte(dok->quelle, zeile, zeichen);
        const char* src = dok->quelle->inhalt.daten;
        g32 src_len = (g32)dok->quelle->inhalt.größe;
        if (byte_pos > src_len) byte_pos = src_len;

        // Präfix unmittelbar vor dem Cursor bestimmen
        g32 p_start = byte_pos;
        while (p_start > 0)
        {
            unsigned char c = (unsigned char)src[p_start - 1];
            if ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') ||
                (c >= '0' && c <= '9') || c == '_' || c >= 0x80)
            {
                p_start -= 1;
            }
            else
            {
                break;
            }
        }
        BIS_text_t präfix = {
            .daten = (char*)(src + p_start),
            .größe = byte_pos - p_start,
            .länge = 0,
        };

        LSP_dok_t doku;
        lsp_dok_öffnen(&doku, dok);

        SPF_editor_antwort_t eigene = {0};
        if (lsp_erweiterung_fragen(dok, SSS_DIENST_VERVOLLSTÄNDIGUNG, byte_pos, &doku.speicher, &eigene))
        {
            for (n64 i = 0; i < bis_sf_anzahl(&eigene.vorschläge); ++i)
            {
                const SPF_vorschlag_t* v = bis_sf_element(&eigene.vorschläge, i);
                if (lsp_präfix_passt(v->text, präfix))
                {
                    lsp_completion_eintrag_schreiben(
                        &body, &erstes, v->text, lsp_completion_kind_für_farbe(v->farbe), v->einzelheit, (BIS_text_t){0});
                }
            }
        }
        // Direktiven-Vervollständigung nach '#'
        else if (p_start > 0 && src[p_start - 1] == '#')
        {
            static const char* direktiven[] = { "import", "lade", "parameter", "programmparameter", "lokal", "umgebung", "wenn", "annahme", "einfügen", "fehler",
                "erweiterung", "!" };
            for (g32 i = 0; i < (g32)(sizeof(direktiven) / sizeof(direktiven[0])); ++i)
            {
                BIS_text_t d = bis_text((char*)direktiven[i]);
                if (lsp_präfix_passt(d, präfix))
                {
                    lsp_completion_eintrag_schreiben(&body, &erstes, d, 14, bis_text("Direktive"), (BIS_text_t){0});
                }
            }
        }
        // Parameter eines Moduls in `#import "…" { /`
        else if (p_start > 0 && src[p_start - 1] == '/' && lsp_import_argument_modul(dok, p_start - 1) != NULL)
        {
            SPF_modul_t* modul = lsp_import_argument_modul(dok, p_start - 1);
            SPF_auflösung_t* auflösung = modul->asb->auflösung;
            for (n64 i = 0; auflösung != NULL && i < bis_sf_anzahl(&auflösung->konstanten); ++i)
            {
                SYN_knoten_t* dekl = bis_sf_element(&auflösung->konstanten, i)->knoten;
                SEM_symbol_t* symbol = modul_ist_parameter(modul->asb, dekl)
                    ? spf_sem_zone_symbol_suchen(modul->zone, modul_parameter_name(dekl), false) : NULL;
                if (symbol == NULL || !lsp_präfix_passt(symbol->name, präfix))
                {
                    continue;
                }
                BIS_json_schreiber_t det;
                bis_json_schreiber_init(&det, server->bs);
                if (symbol->datentyp != NULL) lsp_datentyp_formatieren(&det, symbol->datentyp, 0);
                lsp_completion_eintrag_schreiben(
                    &body, &erstes, symbol->name, lsp_completion_kind_für_symbol(symbol),
                    bis_json_schreiber_text(&det), lsp_dok_symbol(&doku, symbol));
                bis_json_schreiber_zerstören(&det);
            }
        }
        // Mitglieds-Vervollständigung nach '<basis>/'
        else if (p_start > 0 && src[p_start - 1] == '/')
        {
            g32 b_ende = p_start - 1;
            g32 b_start = b_ende;
            while (b_start > 0)
            {
                unsigned char c = (unsigned char)src[b_start - 1];
                if ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') ||
                    (c >= '0' && c <= '9') || c == '_' || c >= 0x80)
                {
                    b_start -= 1;
                }
                else
                {
                    break;
                }
            }
            BIS_text_t basis_name = {
                .daten = (char*)(src + b_start),
                .größe = b_ende - b_start,
                .länge = 0,
            };

            LSP_fund_t basis = {0};
            SEM_symbol_t* basis_sym = NULL;
            if (!lsp_lokal_suchen(dok, byte_pos, basis_name, &basis) && dok->semantik != NULL)
            {
                basis_sym = spf_sem_zone_symbol_suchen(dok->semantik->global, basis_name, true);
                if (basis_sym != NULL)
                {
                    basis.gefunden = true;
                    basis.datentyp = basis_sym->datentyp;
                }
            }

            if (basis_sym != NULL && basis_sym->art == SYM_MODUL && basis_sym->zone != NULL)
            {
                g32 s_anz = bis_feld_anzahl(basis_sym->zone->symbole);
                for (g32 i = 0; i < s_anz; ++i)
                {
                    SEM_symbol_t* ms = spf_sem_symbol_eigenes(spf_sem_zone_symbol(basis_sym->zone, i));
                    if (ms != NULL && !ms->ist_lokal && !lsp_ist_erfunden(ms) && lsp_präfix_passt(ms->name, präfix))
                    {
                        BIS_json_schreiber_t det;
                        bis_json_schreiber_init(&det, server->bs);
                        if (ms->datentyp != NULL) lsp_datentyp_formatieren(&det, ms->datentyp, 0);
                        lsp_completion_eintrag_schreiben(
                            &body, &erstes, ms->name, lsp_completion_kind_für_symbol(ms), bis_json_schreiber_text(&det),
                            lsp_dok_symbol(&doku, ms));
                        bis_json_schreiber_zerstören(&det);
                    }
                }
            }
            else if (basis.gefunden && basis.datentyp != NULL)
            {
                SEM_datentyp_t* dt = basis.datentyp;
                if (dt->art == SPF_DATENTYP_ART_ZEIGER) dt = dt->zeiger.basis;

                SEM_datentyp_t* kette[LSP_KETTE_MAX];
                g32 k_anz = lsp_schablonen_kette(dt, kette);
                for (g32 k = 0; k < k_anz; ++k)
                {
                    dt = kette[k];
                    if (dt != NULL && (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG))
                    {
                        g32 e_anz = bis_feld_anzahl(dt->schablone.eigenschaften);
                        for (g32 i = 0; i < e_anz; ++i)
                        {
                            SEM_datentyp_schablone_eigenschaft_t* e =
                                (SEM_datentyp_schablone_eigenschaft_t*)bis_feld_zgr_element(dt->schablone.eigenschaften, i);
                            if (e != NULL && lsp_präfix_passt(e->name, präfix))
                            {
                                BIS_json_schreiber_t det;
                                bis_json_schreiber_init(&det, server->bs);
                                if (e->datentyp != NULL) lsp_datentyp_formatieren(&det, e->datentyp, 0);
                                lsp_completion_eintrag_schreiben(
                                    &body, &erstes, e->name, 5, bis_json_schreiber_text(&det),
                                    lsp_dok_mitglied(&doku, dt, e->name, SPF_NAME_FELD));
                                bis_json_schreiber_zerstören(&det);
                            }
                        }
                    }
                    else if (dt != NULL && dt->art == SPF_DATENTYP_ART_VARIANTE)
                    {
                        g32 v_anz = bis_feld_anzahl(dt->variante.einträge);
                        for (g32 i = 0; i < v_anz; ++i)
                        {
                            SEM_datentyp_variante_eintrag_t* ve =
                                (SEM_datentyp_variante_eintrag_t*)bis_feld_zgr_element(dt->variante.einträge, i);
                            if (ve != NULL && lsp_präfix_passt(ve->name, präfix))
                            {
                                lsp_completion_eintrag_schreiben(
                                    &body, &erstes, ve->name, 20, bis_text("Variante"),
                                    lsp_dok_mitglied(&doku, dt, ve->name, SPF_NAME_VARIANTENFALL));
                            }
                        }
                    }

                    // Eingebaute Typkonstanten (z. B. G32/MIN, N64/MAX, D64/EPSILON)
                    if (k == 0 && basis_sym != NULL && basis_sym->art == SYM_DATENTYP && dt != NULL)
                    {
                        SEM_typkonst_t tk_liste[16];
                        g32 tk_anz = sem_typkonstanten_auflisten(dt, tk_liste, 16);
                        for (g32 ti = 0; ti < tk_anz; ++ti)
                        {
                            if (lsp_präfix_passt(tk_liste[ti].name, präfix))
                            {
                                BIS_json_schreiber_t det;
                                bis_json_schreiber_init(&det, server->bs);
                                SEM_datentyp_t* tk_dt = (tk_liste[ti].typ_ist_n64 && dok->semantik != NULL)
                                    ? dok->semantik->typen.n64
                                    : dt;
                                if (tk_dt != NULL) lsp_datentyp_formatieren(&det, tk_dt, 0);
                                BIS_text_t dok_txt = tk_liste[ti].beschreibung != NULL
                                    ? bis_text((char*)tk_liste[ti].beschreibung)
                                    : bis_text("");
                                lsp_completion_eintrag_schreiben(
                                    &body, &erstes, tk_liste[ti].name, 21, bis_json_schreiber_text(&det), dok_txt);
                                bis_json_schreiber_zerstören(&det);
                            }
                        }
                    }

                    // impl-Methoden und assoziierte Konstanten des Zieltyps
                    if (dt != NULL && dok->semantik != NULL)
                    {
                        n64 imp_anz = bis_sf_anzahl(&dok->semantik->impls);
                        for (n64 i = 0; i < imp_anz; ++i)
                        {
                            SEM_impl_eintrag_t* imp = bis_sf_element(&dok->semantik->impls, i);
                            if (imp == NULL || imp->ziel_typ != dt || imp->geerbt_feld.größe > 0) continue;
                            if (basis_sym != NULL && basis_sym->art == SYM_DATENTYP)
                            {
                                n64 ak_anz = bis_sf_anzahl(&imp->assoziierte_konstanten);
                                for (n64 j = 0; j < ak_anz; ++j)
                                {
                                    SEM_impl_assoz_konst_t* ak = bis_sf_element(&imp->assoziierte_konstanten, j);
                                    if (ak != NULL && lsp_präfix_passt(ak->name, präfix))
                                    {
                                        BIS_json_schreiber_t det;
                                        bis_json_schreiber_init(&det, server->bs);
                                        if (ak->datentyp != NULL) lsp_datentyp_formatieren(&det, ak->datentyp, 0);
                                        lsp_completion_eintrag_schreiben(
                                            &body, &erstes, ak->name, 21, bis_json_schreiber_text(&det),
                                            lsp_dok_ab(&doku, ak->name, ak->spanne, 0));
                                        bis_json_schreiber_zerstören(&det);
                                    }
                                }
                            }
                            n64 m_anz = bis_sf_anzahl(&imp->methoden);
                            for (n64 j = 0; j < m_anz; ++j)
                            {
                                SEM_impl_methode_t* m = bis_sf_element(&imp->methoden, j);
                                if (m != NULL && lsp_präfix_passt(m->name, präfix) && !lsp_ist_überdeckt(dok, kette, k, m->name))
                                {
                                    BIS_json_schreiber_t det;
                                    bis_json_schreiber_init(&det, server->bs);
                                    if (m->symbol != NULL && m->symbol->datentyp != NULL)
                                    {
                                        lsp_datentyp_formatieren(&det, m->symbol->datentyp, 0);
                                    }
                                    lsp_completion_eintrag_schreiben(
                                        &body, &erstes, m->name, 2, bis_json_schreiber_text(&det),
                                        m->deklaration != NULL
                                            ? lsp_dok_ab(&doku, m->name, m->deklaration->spanne, 0)
                                            : lsp_dok_symbol(&doku, m->symbol));
                                    bis_json_schreiber_zerstören(&det);
                                }
                            }
                        }
                    }
                }
            }
        }
        else
        {
            // 1. Parameter der umschließenden Routine
            SYN_knoten_t* rdekl = lsp_umgebende_routine_finden(dok, byte_pos);
            if (rdekl != NULL && rdekl->deklaration != NULL &&
                rdekl->deklaration->routine.ausdruck != NULL &&
                rdekl->deklaration->routine.ausdruck->ausdruck != NULL)
            {
                SYN_knoten_t* rausdr = rdekl->deklaration->routine.ausdruck;
                g32 p_anz = bis_feld_anzahl(rausdr->ausdruck->routine.parameter);
                for (g32 i = 0; i < p_anz; ++i)
                {
                    SYN_knoten_t* p = (SYN_knoten_t*)bis_feld_zgr_element(rausdr->ausdruck->routine.parameter, i);
                    if (p == NULL || p->deklaration == NULL) continue;
                    g32 n_anz = bis_feld_anzahl(p->deklaration->namen);
                    for (g32 k = 0; k < n_anz; ++k)
                    {
                        SYN_knoten_t* nk = (SYN_knoten_t*)bis_feld_zgr_element(p->deklaration->namen, k);
                        if (nk != NULL && nk->ausdruck != NULL &&
                            lsp_präfix_passt(nk->ausdruck->bezeichner.wert, präfix))
                        {
                            BIS_json_schreiber_t det;
                            bis_json_schreiber_init(&det, server->bs);
                            if (p->datentyp != NULL) lsp_datentyp_formatieren(&det, p->datentyp, 0);
                            lsp_completion_eintrag_schreiben(
                                &body, &erstes, nk->ausdruck->bezeichner.wert, 6, bis_json_schreiber_text(&det),
                                lsp_dok_ab(&doku, nk->ausdruck->bezeichner.wert, nk->spanne, 0));
                            bis_json_schreiber_zerstören(&det);
                        }
                    }
                }

                // 1b. Durch »mit« sichtbare Namen
                lsp_completion_mit_namen(
                    server, rausdr->ausdruck->routine.rumpf, byte_pos, präfix, &body, &erstes, &doku, 0);
            }

            // 2. Globale & System-Symbole
            if (dok->semantik != NULL)
            {
                SEM_zone_t* zonen[2] = { dok->semantik->global, dok->semantik->system };
                for (g32 zi = 0; zi < 2; ++zi)
                {
                    SEM_zone_t* z = zonen[zi];
                    if (z == NULL) continue;
                    g32 s_anz = bis_feld_anzahl(z->symbole);
                    for (g32 i = 0; i < s_anz; ++i)
                    {
                        SEM_symbol_t* sym = spf_sem_zone_symbol(z, i);
                        if (sym == NULL || sym->name.größe <= 0 || lsp_ist_erfunden(sym) || !lsp_präfix_passt(sym->name, präfix))
                        {
                            continue;
                        }
                        BIS_json_schreiber_t det;
                        bis_json_schreiber_init(&det, server->bs);
                        if (sym->datentyp != NULL) lsp_datentyp_formatieren(&det, sym->datentyp, 0);
                        lsp_completion_eintrag_schreiben(
                            &body, &erstes, sym->name, lsp_completion_kind_für_symbol(sym), bis_json_schreiber_text(&det),
                            lsp_dok_symbol(&doku, sym));
                        bis_json_schreiber_zerstören(&det);
                    }
                }
            }

            // 3. SSS-Schlüsselwörter
            static const char* schlüsselwörter[] = {
                "schablone", "variante", "vertrag", "impl", "typ",
                "weiche", "wenn", "sonst", "für", "solange",
                "ergo", "oder_ergo", "wert", "raus", "weiter", "final", "mit",
                "undefiniert", "umgebung",
                "ausgabe", "annahme", "unerreichbar", "wahr", "unwahr", "nichts",
            };
            g32 kw_anz = (g32)(sizeof(schlüsselwörter) / sizeof(schlüsselwörter[0]));
            for (g32 i = 0; i < kw_anz; ++i)
            {
                BIS_text_t kw = bis_text((char*)schlüsselwörter[i]);
                if (lsp_präfix_passt(kw, präfix))
                {
                    lsp_completion_eintrag_schreiben(&body, &erstes, kw, 14, bis_text("Schlüsselwort"), (BIS_text_t){0});
                }
            }
        }

        lsp_dok_schließen(&doku);
    }

    bis_json_schreiber_cstr(&body, "]}}");
    lsp_frame_anhängen(ausgabe, &body);
    bis_json_schreiber_zerstören(&body);
}

static void
lsp_doc_symbol_schreiben(
    BIS_json_schreiber_t* body,
    w32* erstes,
    const SPF_quelle_t* quelle,
    BIS_text_t name,
    BIS_text_t detail,
    g32 kind,
    SPF_spanne_t range_spanne,
    SPF_spanne_t sel_spanne,
    const BIS_json_schreiber_t* kinder)
{
    if (!(*erstes)) bis_json_schreiber_zeichen(body, ',');
    *erstes = false;

    bis_json_schreiber_cstr(body, "{\"name\":");
    bis_json_schreiber_str(body, name.größe > 0 ? name : bis_text("<anonym>"));
    if (detail.daten != NULL && detail.größe > 0)
    {
        bis_json_schreiber_cstr(body, ",\"detail\":");
        bis_json_schreiber_str(body, detail);
    }
    bis_json_schreiber_cstr(body, ",\"kind\":");
    bis_json_schreiber_ganz(body, kind);
    bis_json_schreiber_cstr(body, ",\"range\":");
    lsp_spanne_als_bereich_schreiben(body, quelle, range_spanne);
    bis_json_schreiber_cstr(body, ",\"selectionRange\":");
    lsp_spanne_als_bereich_schreiben(body, quelle, spf_spanne_ist_leer(sel_spanne) ? range_spanne : sel_spanne);
    if (kinder != NULL && kinder->größe > 0)
    {
        bis_json_schreiber_cstr(body, ",\"children\":[");
        bis_json_schreiber_roh(body, kinder->daten, kinder->größe);
        bis_json_schreiber_zeichen(body, ']');
    }
    bis_json_schreiber_zeichen(body, '}');
}

static void
lsp_document_symbol_behandeln(
    SPF_lsp_server_t* server,
    const BIS_json_wert_t* id,
    const BIS_json_wert_t* params,
    BIS_json_schreiber_t* ausgabe)
{
    BIS_json_schreiber_t body;
    bis_json_schreiber_init(&body, server->bs);
    bis_json_schreiber_cstr(&body, "{\"jsonrpc\":\"2.0\",\"id\":");
    lsp_id_schreiben(&body, id);
    bis_json_schreiber_cstr(&body, ",\"result\":[");

    const BIS_json_wert_t* td = bis_json_objekt_feld(params, "textDocument");
    BIS_text_t uri = bis_json_text_wert(bis_json_objekt_feld(td, "uri"));
    SPF_lsp_dokument_t* dok = spf_lsp_dokument_suchen_uri(server, uri);

    if (dok != NULL && dok->hat_analyse && dok->asb != NULL)
    {
        g32 anz = bis_feld_anzahl(dok->asb->anweisungen);
        w32 erstes = true;
        for (g32 i = 0; i < anz; ++i)
        {
            SYN_knoten_t* a = (SYN_knoten_t*)bis_feld_zgr_element(dok->asb->anweisungen, i);
            if (a == NULL || a->art != AST_KNOTEN_ANWEISUNG_DEKLARATION || a->anweisung == NULL)
            {
                continue;
            }
            SYN_knoten_t* dekl = a->anweisung->deklaration.deklaration;
            if (dekl == NULL || dekl->deklaration == NULL || !lsp_knoten_in_dokument(dok, dekl->spanne))
            {
                continue;
            }

            BIS_text_t name = bis_text("");
            SPF_spanne_t sel_spanne = dekl->spanne;
            if (bis_feld_anzahl(dekl->deklaration->namen) > 0)
            {
                SYN_knoten_t* nk = (SYN_knoten_t*)bis_feld_zgr_element(dekl->deklaration->namen, 0);
                if (nk != NULL && nk->ausdruck != NULL)
                {
                    if (nk->spanne.von.erzeugt)
                    {
                        continue; // ein Name, den nur eine Erweiterung kennt
                    }
                    name = nk->ausdruck->bezeichner.wert;
                    sel_spanne = nk->spanne;
                }
            }

            BIS_json_schreiber_t det;
            bis_json_schreiber_init(&det, server->bs);
            BIS_json_schreiber_t kinder;
            bis_json_schreiber_init(&kinder, server->bs);
            w32 kind_erstes = true;
            g32 kind = 13; // Variable

            switch (dekl->art)
            {
                case AST_KNOTEN_DEKLARATION_ROUTINE:
                    kind = 12; // Function
                    if (dekl->datentyp != NULL) lsp_datentyp_formatieren(&det, dekl->datentyp, 0);
                    break;
                case AST_KNOTEN_DEKLARATION_SCHABLONE:
                case AST_KNOTEN_DEKLARATION_VEREINIGUNG:
                {
                    kind = 23; // Struct
                    w32 ist_ver = dekl->art == AST_KNOTEN_DEKLARATION_VEREINIGUNG;
                    bis_json_schreiber_cstr(&det, ist_ver ? "vereinigung" : "schablone");
                    BIS_feld_t eig = ist_ver ? dekl->deklaration->vereinigung.eigenschaften : dekl->deklaration->schablone.eigenschaften;
                    g32 f_anz = bis_feld_anzahl(eig);
                    for (g32 f = 0; f < f_anz; ++f)
                    {
                        SYN_knoten_t* fk = (SYN_knoten_t*)bis_feld_zgr_element(eig, f);
                        if (fk != NULL && fk->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION && bis_feld_anzahl(fk->deklaration->namen) > 0)
                        {
                            SYN_knoten_t* fn = (SYN_knoten_t*)bis_feld_zgr_element(fk->deklaration->namen, 0);
                            if (fn != NULL && fn->ausdruck != NULL)
                            {
                                lsp_doc_symbol_schreiben(
                                    &kinder, &kind_erstes, dok->quelle,
                                    fn->ausdruck->bezeichner.wert, bis_text(""),
                                    8, fk->spanne, fn->spanne, NULL);
                            }
                        }
                    }
                    break;
                }
                case AST_KNOTEN_DEKLARATION_VARIANTE:
                {
                    kind = 10; // Enum
                    bis_json_schreiber_cstr(&det, "variante");
                    SYN_knoten_t* va = dekl->deklaration->variante.ausdruck;
                    if (va != NULL && va->ausdruck != NULL)
                    {
                        g32 v_anz = bis_feld_anzahl(va->ausdruck->variante.einträge);
                        for (g32 v = 0; v < v_anz; ++v)
                        {
                            SYN_variante_eintrag_t* ve =
                                (SYN_variante_eintrag_t*)bis_feld_zgr_element(va->ausdruck->variante.einträge, v);
                            if (ve != NULL && ve->art != SYN_VARIANTE_EINTRAG_BEDINGT)
                            {
                                lsp_doc_symbol_schreiben(
                                    &kinder, &kind_erstes, dok->quelle,
                                    ve->name, bis_text(""),
                                    22, ve->spanne, ve->spanne, NULL);
                            }
                        }
                    }
                    break;
                }
                case AST_KNOTEN_DEKLARATION_VERTRAG:
                {
                    kind = 11; // Interface
                    bis_json_schreiber_cstr(&det, "vertrag");
                    SYN_knoten_t* va = dekl->deklaration->vertrag.ausdruck;
                    if (va != NULL && va->ausdruck != NULL)
                    {
                        g32 m_anz = bis_feld_anzahl(va->ausdruck->vertrag.methoden);
                        for (g32 m = 0; m < m_anz; ++m)
                        {
                            SYN_knoten_t* mk = (SYN_knoten_t*)bis_feld_zgr_element(va->ausdruck->vertrag.methoden, m);
                            if (mk != NULL && mk->deklaration != NULL && bis_feld_anzahl(mk->deklaration->namen) > 0)
                            {
                                SYN_knoten_t* mn = (SYN_knoten_t*)bis_feld_zgr_element(mk->deklaration->namen, 0);
                                if (mn != NULL && mn->ausdruck != NULL)
                                {
                                    lsp_doc_symbol_schreiben(
                                        &kinder, &kind_erstes, dok->quelle,
                                        mn->ausdruck->bezeichner.wert, bis_text(""),
                                        6, mk->spanne, mn->spanne, NULL);
                                }
                            }
                        }
                    }
                    break;
                }
                case AST_KNOTEN_DEKLARATION_IMPL:
                {
                    kind = 5; // Class / Impl
                    name = bis_text("impl");
                    g32 m_anz = bis_feld_anzahl(dekl->deklaration->impl.methoden);
                    for (g32 m = 0; m < m_anz; ++m)
                    {
                        SYN_knoten_t* mk = (SYN_knoten_t*)bis_feld_zgr_element(dekl->deklaration->impl.methoden, m);
                        if (mk != NULL && mk->deklaration != NULL && bis_feld_anzahl(mk->deklaration->namen) > 0)
                        {
                            SYN_knoten_t* mn = (SYN_knoten_t*)bis_feld_zgr_element(mk->deklaration->namen, 0);
                            if (mn != NULL && mn->ausdruck != NULL)
                            {
                                lsp_doc_symbol_schreiben(
                                    &kinder, &kind_erstes, dok->quelle,
                                    mn->ausdruck->bezeichner.wert, bis_text(""),
                                    6, mk->spanne, mn->spanne, NULL);
                            }
                        }
                    }
                    break;
                }
                case AST_KNOTEN_DEKLARATION_BIBLIOTHEK:
                case AST_KNOTEN_DEKLARATION_IMPORT:
                    kind = 2; // Module
                    bis_json_schreiber_cstr(&det, dekl->deklaration->ist_fremd_bereich ? "fremd" : "#import");
                    break;
                case AST_KNOTEN_DEKLARATION_TYP_ALIAS:
                    kind = 26; // TypeParameter / Alias
                    bis_json_schreiber_cstr(&det, "typ");
                    break;
                case AST_KNOTEN_DEKLARATION_FREMD_TYP:
                    kind = 23; // Struct
                    break;

                case AST_KNOTEN_DEKLARATION_UMGEBUNG_FELD:
                    kind = 8; // Field
                    bis_json_schreiber_cstr(&det, "#umgebung");
                    break;
                default:
                    kind = (dekl->deklaration->symbol != NULL && dekl->deklaration->symbol->art == SYM_KONSTANTE)
                        ? 14 : 13;
                    if (dekl->datentyp != NULL) lsp_datentyp_formatieren(&det, dekl->datentyp, 0);
                    break;
            }

            lsp_doc_symbol_schreiben(
                &body, &erstes, dok->quelle,
                name, bis_json_schreiber_text(&det),
                kind, dekl->spanne, sel_spanne, &kinder);

            bis_json_schreiber_zerstören(&kinder);
            bis_json_schreiber_zerstören(&det);
        }
    }

    bis_json_schreiber_cstr(&body, "]}");
    lsp_frame_anhängen(ausgabe, &body);
    bis_json_schreiber_zerstören(&body);
}

// --- Inkrementelle Text-Änderung anwenden (für didChange mit Range) ---

static w32
lsp_text_bereich_ersetzen(
    SPF_lsp_server_t* server,
    SPF_lsp_dokument_t* dok,
    g32 start_zeile,
    g32 start_zeichen,
    g32 ende_zeile,
    g32 ende_zeichen,
    BIS_text_t ersatz)
{
    if (server == NULL || dok == NULL || dok->text_puffer == NULL)
    {
        return false;
    }

    BIS_speicher_t tmp_sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_quelle_t* q = spf_quelle_erstellen(&tmp_sp);
    BIS_text_t alt = { .daten = dok->text_puffer, .größe = dok->text_länge, .länge = 0 };
    spf_quelle_init(&tmp_sp, q, 1, bis_text(""), alt);

    g32 von = spf_lsp_position_zu_byte(q, start_zeile, start_zeichen);
    g32 bis = spf_lsp_position_zu_byte(q, ende_zeile, ende_zeichen);
    bis_speicher_arena_zerstören(&tmp_sp);

    if (von < 0) von = 0;
    if (bis < von) bis = von;
    if (bis > (g32)dok->text_länge) bis = (g32)dok->text_länge;

    g64 ersatz_len = (ersatz.daten != NULL && ersatz.größe > 0) ? ersatz.größe : 0;
    g64 neu_len = (g64)von + ersatz_len + (dok->text_länge - (g64)bis);
    char* neu = (char*)server->bs.Anfordern(neu_len + 1);
    if (neu == NULL)
    {
        return false;
    }

    if (von > 0) memcpy(neu, dok->text_puffer, (size_t)von);
    if (ersatz_len > 0) memcpy(neu + von, ersatz.daten, (size_t)ersatz_len);
    g64 rest = dok->text_länge - (g64)bis;
    if (rest > 0) memcpy(neu + von + ersatz_len, dok->text_puffer + bis, (size_t)rest);
    neu[neu_len] = '\0';

    server->bs.Freigeben(dok->text_puffer);
    dok->text_puffer = neu;
    dok->text_länge = neu_len;
    return true;
}

// --- Öffentliche Server-API ---

SPF_lsp_server_t*
spf_lsp_server_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }

    SPF_lsp_server_t* s = (SPF_lsp_server_t*)speicher->Anfordern(speicher, (g64)sizeof(SPF_lsp_server_t));
    if (s != NULL)
    {
        memset(s, 0, sizeof(SPF_lsp_server_t));
    }
    return s;
}

void
spf_lsp_server_init(SPF_lsp_server_t* server, BIS_betriebssystem_t bs, g32 fäden)
{
    if (server == NULL)
    {
        return;
    }

    memset(server, 0, sizeof(SPF_lsp_server_t));
    server->bs = bs;
    server->dauer_speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    server->arena_aktiv = true;
    bis_sf_init(&server->dokumente);
    bis_sf_init(&server->ordner);
    server->ersatz = NULL;
    server->kann_annotationen = false;
    server->fäden = fäden > 0 ? fäden : 1;
    server->comptime_fuel = SPF_LSP_COMPTIME_FUEL;
    server->exit_code = 1; // LSP-Spec: exit ohne vorheriges shutdown -> 1
}

void
spf_lsp_server_zerstören(SPF_lsp_server_t* server)
{
    if (server == NULL)
    {
        return;
    }

    n64 anz = bis_sf_anzahl(&server->dokumente);
    for (n64 i = 0; i < anz; ++i)
    {
        SPF_lsp_dokument_t* dok = bis_sf_element(&server->dokumente, i);
        lsp_dokument_puffer_freigeben(&server->bs, dok);
    }

    if (server->arena_aktiv)
    {
        bis_speicher_arena_zerstören(&server->dauer_speicher);
        server->arena_aktiv = false;
    }
}

#include "spf/lsp_verweise.c"
#include "spf/lsp_umbenennen.c"
#include "spf/lsp_hervorhebung.c"
#include "spf/lsp_korrekturen.c"
#include "spf/lsp_umbauten.c"

w32
spf_lsp_nachricht_verarbeiten(
    SPF_lsp_server_t* server,
    BIS_text_t json_nachricht,
    BIS_json_schreiber_t* ausgabe)
{
    if (server == NULL || ausgabe == NULL)
    {
        return false;
    }

    BIS_speicher_t anfrage_sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    w32 ok = false;
    BIS_json_wert_t* wurzel = bis_json_parsen(&anfrage_sp, json_nachricht, &ok);
    if (!ok || wurzel == NULL || wurzel->art != BIS_JSON_OBJEKT)
    {
        BIS_json_schreiber_t err;
        bis_json_schreiber_init(&err, server->bs);
        bis_json_schreiber_cstr(
            &err,
            "{\"jsonrpc\":\"2.0\",\"id\":null,\"error\":{\"code\":-32700,\"message\":\"Ungültiges JSON\"}}");
        lsp_frame_anhängen(ausgabe, &err);
        bis_json_schreiber_zerstören(&err);
        bis_speicher_arena_zerstören(&anfrage_sp);
        return false;
    }

    const BIS_json_wert_t* id = bis_json_objekt_feld(wurzel, "id");
    const BIS_json_wert_t* methode_w = bis_json_objekt_feld(wurzel, "method");
    const BIS_json_wert_t* params = bis_json_objekt_feld(wurzel, "params");
    BIS_text_t methode = bis_json_text_wert(methode_w);

    if (bis_text_ist_gleich(methode, bis_text("initialize")))
    {
        server->initialisiert = true;
        lsp_arbeitsordner_übernehmen(server, params);
        lsp_editor_fähigkeiten_übernehmen(server, params);
        BIS_json_schreiber_t body;
        bis_json_schreiber_init(&body, server->bs);
        bis_json_schreiber_cstr(&body, "{\"jsonrpc\":\"2.0\",\"id\":");
        lsp_id_schreiben(&body, id);
        bis_json_schreiber_cstr(
            &body,
            ",\"result\":{"
            "\"serverInfo\":{\"name\":\"sss-lsp\",\"version\":\"0.2.0\"},"
            "\"capabilities\":{"
              "\"textDocumentSync\":{\"openClose\":true,\"change\":1,\"save\":{\"includeText\":true}},"
              "\"hoverProvider\":true,"
              "\"definitionProvider\":true,"
              "\"referencesProvider\":true,"
              "\"renameProvider\":{\"prepareProvider\":true},"
              "\"codeActionProvider\":{\"codeActionKinds\":[\"quickfix\",\"refactor.extract\",\"refactor.inline\"]},"
              "\"semanticTokensProvider\":{\"legend\":{\"tokenTypes\":[" LSP_TOKEN_ARTEN "],"
                "\"tokenModifiers\":[" LSP_TOKEN_MERKMALE "]},\"full\":true},"
              "\"completionProvider\":{\"triggerCharacters\":[\"/\",\"#\"]},"
              "\"documentSymbolProvider\":true"
            "}}}");
        lsp_frame_anhängen(ausgabe, &body);
        bis_json_schreiber_zerstören(&body);
    }
    else if (bis_text_ist_gleich(methode, bis_text("initialized")))
    {
        // Benachrichtigung ohne Antwort
    }
    else if (bis_text_ist_gleich(methode, bis_text("shutdown")))
    {
        server->heruntergefahren = true;
        server->exit_code = 0;
        BIS_json_schreiber_t body;
        bis_json_schreiber_init(&body, server->bs);
        bis_json_schreiber_cstr(&body, "{\"jsonrpc\":\"2.0\",\"id\":");
        lsp_id_schreiben(&body, id);
        bis_json_schreiber_cstr(&body, ",\"result\":null}");
        lsp_frame_anhängen(ausgabe, &body);
        bis_json_schreiber_zerstören(&body);
    }
    else if (bis_text_ist_gleich(methode, bis_text("exit")))
    {
        server->beenden = true;
        server->exit_code = server->heruntergefahren ? 0 : 1;
    }
    else if (bis_text_ist_gleich(methode, bis_text("textDocument/didOpen")))
    {
        const BIS_json_wert_t* td = bis_json_objekt_feld(params, "textDocument");
        BIS_text_t uri = bis_json_text_wert(bis_json_objekt_feld(td, "uri"));
        BIS_text_t text = bis_json_text_wert(bis_json_objekt_feld(td, "text"));
        g64 version = bis_json_ganz_wert(bis_json_objekt_feld(td, "version"), 0);
        SPF_lsp_dokument_t* dok = lsp_dokument_öffnen_oder_aktualisieren(server, uri, text, version);
        if (dok != NULL)
        {
            lsp_dokument_analysieren(server, dok, true);
            lsp_diagnosen_senden(server, uri, dok, ausgabe);
        }
    }
    else if (bis_text_ist_gleich(methode, bis_text("textDocument/didChange")))
    {
        const BIS_json_wert_t* td = bis_json_objekt_feld(params, "textDocument");
        BIS_text_t uri = bis_json_text_wert(bis_json_objekt_feld(td, "uri"));
        g64 version = bis_json_ganz_wert(bis_json_objekt_feld(td, "version"), 0);
        const BIS_json_wert_t* änderungen = bis_json_objekt_feld(params, "contentChanges");
        SPF_lsp_dokument_t* dok = spf_lsp_dokument_suchen_uri(server, uri);

        g64 c_anz = bis_json_feld_anzahl(änderungen);
        for (g64 i = 0; i < c_anz; ++i)
        {
            const BIS_json_wert_t* c = bis_json_feld_element(änderungen, i);
            const BIS_json_wert_t* bereich = bis_json_objekt_feld(c, "range");
            BIS_text_t text = bis_json_text_wert(bis_json_objekt_feld(c, "text"));
            if (bereich == NULL || dok == NULL)
            {
                dok = lsp_dokument_öffnen_oder_aktualisieren(server, uri, text, version);
            }
            else
            {
                const BIS_json_wert_t* st = bis_json_objekt_feld(bereich, "start");
                const BIS_json_wert_t* en = bis_json_objekt_feld(bereich, "end");
                lsp_text_bereich_ersetzen(
                    server, dok,
                    (g32)bis_json_ganz_wert(bis_json_objekt_feld(st, "line"), 0),
                    (g32)bis_json_ganz_wert(bis_json_objekt_feld(st, "character"), 0),
                    (g32)bis_json_ganz_wert(bis_json_objekt_feld(en, "line"), 0),
                    (g32)bis_json_ganz_wert(bis_json_objekt_feld(en, "character"), 0),
                    text);
                dok->version = version;
            }
        }

        if (dok != NULL)
        {
            lsp_dokument_analysieren(server, dok, true);
            lsp_diagnosen_senden(server, uri, dok, ausgabe);
        }
    }
    else if (bis_text_ist_gleich(methode, bis_text("textDocument/didSave")))
    {
        const BIS_json_wert_t* td = bis_json_objekt_feld(params, "textDocument");
        BIS_text_t uri = bis_json_text_wert(bis_json_objekt_feld(td, "uri"));
        const BIS_json_wert_t* text_w = bis_json_objekt_feld(params, "text");
        SPF_lsp_dokument_t* dok = spf_lsp_dokument_suchen_uri(server, uri);
        if (text_w != NULL && text_w->art == BIS_JSON_TEXT)
        {
            dok = lsp_dokument_öffnen_oder_aktualisieren(server, uri, text_w->text, dok != NULL ? dok->version : 0);
        }
        if (dok != NULL)
        {
            lsp_dokument_analysieren(server, dok, true);
            lsp_diagnosen_senden(server, uri, dok, ausgabe);
        }
    }
    else if (bis_text_ist_gleich(methode, bis_text("textDocument/didClose")))
    {
        const BIS_json_wert_t* td = bis_json_objekt_feld(params, "textDocument");
        BIS_text_t uri = bis_json_text_wert(bis_json_objekt_feld(td, "uri"));
        SPF_lsp_dokument_t* dok = spf_lsp_dokument_suchen_uri(server, uri);
        if (dok != NULL)
        {
            lsp_dokument_puffer_freigeben(&server->bs, dok);
        }
        lsp_diagnosen_senden(server, uri, NULL, ausgabe);
    }
    else if (bis_text_ist_gleich(methode, bis_text("textDocument/hover")))
    {
        lsp_hover_behandeln(server, id, params, ausgabe);
    }
    else if (bis_text_ist_gleich(methode, bis_text("textDocument/definition")))
    {
        lsp_definition_behandeln(server, id, params, ausgabe);
    }
    else if (bis_text_ist_gleich(methode, bis_text("textDocument/references")))
    {
        lsp_references_behandeln(server, id, params, ausgabe);
    }
    else if (bis_text_ist_gleich(methode, bis_text("textDocument/codeAction")))
    {
        lsp_code_action_behandeln(server, id, params, ausgabe);
    }
    else if (bis_text_ist_gleich(methode, bis_text("textDocument/semanticTokens/full")))
    {
        lsp_semantic_tokens_behandeln(server, id, params, ausgabe);
    }
    else if (bis_text_ist_gleich(methode, bis_text("textDocument/prepareRename")))
    {
        lsp_prepare_rename_behandeln(server, id, params, ausgabe);
    }
    else if (bis_text_ist_gleich(methode, bis_text("textDocument/rename")))
    {
        lsp_rename_behandeln(server, id, params, ausgabe);
    }
    else if (bis_text_ist_gleich(methode, bis_text("textDocument/completion")))
    {
        lsp_completion_behandeln(server, id, params, ausgabe);
    }
    else if (bis_text_ist_gleich(methode, bis_text("textDocument/documentSymbol")))
    {
        lsp_document_symbol_behandeln(server, id, params, ausgabe);
    }
    else if (id != NULL)
    {
        // Unbekannte Anfrage mit id -> JSON-RPC MethodNotFound (-32601)
        BIS_json_schreiber_t body;
        bis_json_schreiber_init(&body, server->bs);
        bis_json_schreiber_cstr(&body, "{\"jsonrpc\":\"2.0\",\"id\":");
        lsp_id_schreiben(&body, id);
        bis_json_schreiber_cstr(&body, ",\"error\":{\"code\":-32601,\"message\":\"Unbekannte Methode\"}}");
        lsp_frame_anhängen(ausgabe, &body);
        bis_json_schreiber_zerstören(&body);
    }

    bis_speicher_arena_zerstören(&anfrage_sp);
    return true;
}

// --- JSON-RPC / stdio Transport ---

static w32
lsp_eingabe_füllen(SPF_lsp_eingabe_t* e)
{
    if (e->stelle == e->ende)
    {
        e->stelle = 0;
        e->ende = (g32)bis_bs_leitung_lesen(e->leitung, e->puffer, (g64)sizeof(e->puffer));
    }
    return e->ende > 0;
}

static w32
lsp_header_zeile_lesen(SPF_lsp_eingabe_t* eingabe, char* puffer, g64 kapazität)
{
    g64 pos = 0;
    while (lsp_eingabe_füllen(eingabe))
    {
        char ch = eingabe->puffer[eingabe->stelle++];
        if (ch == '\n')
        {
            if (pos > 0 && puffer[pos - 1] == '\r')
            {
                pos -= 1;
            }
            puffer[pos] = '\0';
            return true;
        }
        if (pos + 1 < kapazität)
        {
            puffer[pos++] = ch;
        }
    }
    if (pos > 0)
    {
        puffer[pos] = '\0';
        return true;
    }
    return false;
}

w32
spf_lsp_nachricht_lesen(BIS_betriebssystem_t* bs, SPF_lsp_eingabe_t* eingabe, BIS_text_t* nachricht)
{
    char zeile[1024];
    for (;;)
    {
        g64 inhalt_länge = -1;
        w32 hat_header = false;
        while (lsp_header_zeile_lesen(eingabe, zeile, (g64)sizeof(zeile)))
        {
            hat_header = true;
            if (zeile[0] == '\0')
            {
                break;
            }
            if (strncmp(zeile, "Content-Length:", 15) == 0 || strncmp(zeile, "content-length:", 15) == 0)
            {
                const char* v = zeile + 15;
                while (*v == ' ' || *v == '\t') v += 1;
                inhalt_länge = (g64)strtoll(v, NULL, 10);
            }
        }
        if (!hat_header)
        {
            return false; // Ende der Eingabe
        }
        if (inhalt_länge <= 0 || inhalt_länge > (64LL * 1024LL * 1024LL))
        {
            continue;
        }

        char* körper = (char*)bs->Anfordern(inhalt_länge + 1);
        if (körper == NULL)
        {
            return false;
        }
        for (g64 da = 0; da < inhalt_länge;)
        {
            if (!lsp_eingabe_füllen(eingabe))
            {
                bs->Freigeben(körper);
                return false;
            }
            g64 n = eingabe->ende - eingabe->stelle;
            n = n < inhalt_länge - da ? n : inhalt_länge - da;
            memcpy(körper + da, eingabe->puffer + eingabe->stelle, (size_t)n);
            eingabe->stelle += (g32)n;
            da += n;
        }
        körper[inhalt_länge] = '\0';
        *nachricht = (BIS_text_t){ .daten = körper, .größe = inhalt_länge, .länge = 0 };
        return true;
    }
}

int
spf_lsp_stdio_schleife(SPF_lsp_server_t* server, FILE* eingabe, FILE* ausgabe)
{
    if (server == NULL || eingabe == NULL || ausgabe == NULL)
    {
        return 1;
    }

    if (eingabe == stdin && ausgabe == stdout)
    {
        bis_bs_konsole_binär_modus();
    }

    BIS_json_schreiber_t antwort;
    bis_json_schreiber_init(&antwort, server->bs);
    SPF_lsp_eingabe_t leser = { .leitung = eingabe };

    while (!server->beenden)
    {
        BIS_text_t msg;
        if (!spf_lsp_nachricht_lesen(&server->bs, &leser, &msg))
        {
            break;
        }
        bis_json_schreiber_leeren(&antwort);
        spf_lsp_nachricht_verarbeiten(server, msg, &antwort);
        server->bs.Freigeben(msg.daten);

        if (antwort.größe > 0)
        {
            fwrite(antwort.daten, 1, (size_t)antwort.größe, ausgabe);
            fflush(ausgabe);
        }
    }

    bis_json_schreiber_zerstören(&antwort);
    return (int)server->exit_code;
}
