#include "spf/modul.h"

#include "bis/bs.h"
#include "bis/intern.h"
#include "spf/asb.h"
#include "spf/bedingt.h"
#include "spf/erweiterung.h"
#include "spf/lexer.h"
#include "spf/schlüsselwörter.h"
#include "spf/schöpfer.h"
#include "spf/semantik.h"
#include "spf/syntax.h"
#include "spf/zone.h"

#include <stdarg.h>
#include <stdio.h>
#include <string.h>

#include "spf/modul_parameter.c"

SPF_modul_speicher_t*
spf_modul_speicher_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }

    SPF_modul_speicher_t* erg = (SPF_modul_speicher_t*)speicher->Anfordern(
        speicher, (g64)sizeof(SPF_modul_speicher_t));
    if (erg != NULL)
    {
        memset(erg, 0, sizeof(SPF_modul_speicher_t));
    }
    return erg;
}

void
spf_modul_speicher_init(BIS_speicher_t* speicher, SPF_modul_speicher_t* modul_speicher)
{
    if (speicher == NULL || modul_speicher == NULL)
    {
        return;
    }

    memset(modul_speicher, 0, sizeof(SPF_modul_speicher_t));
    modul_speicher->nach_pfad = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, modul_speicher->nach_pfad, 32);
    bis_sf_init(&modul_speicher->module);
    bis_sf_init(&modul_speicher->lade_stapel);
    bis_sf_init(&modul_speicher->import_stapel);
}

BIS_text_t
spf_modul_pfad_normalisieren(BIS_speicher_t* speicher, BIS_text_t pfad)
{
    if (speicher == NULL || pfad.daten == NULL || pfad.größe <= 0)
    {
        return bis_text("");
    }

    g64 kapazität = (g64)pfad.größe + 4;
    char* puffer = (char*)speicher->Anfordern(speicher, kapazität);
    if (puffer == NULL)
    {
        return bis_text("");
    }

    if (!bis_bs_pfad_normalisieren(pfad, puffer, kapazität, NULL))
    {
        return bis_text("");
    }

    return bis_text(puffer);
}

static w32 modul_bibliothek_vorziehen(
    SPF_schöpfer_t* schöpfer, BIS_text_t aufgelöst, BIS_text_t ziel_pfad, BIS_text_t* erg);

BIS_text_t
spf_modul_pfad_auflösen(
    SPF_schöpfer_t* schöpfer,
    BIS_text_t basis_datei,
    BIS_text_t ziel_pfad)
{
    if (schöpfer == NULL || ziel_pfad.daten == NULL || ziel_pfad.größe <= 0)
    {
        return bis_text("");
    }

    BIS_speicher_t* speicher = schöpfer->pspeicher;
    g64 basis_größe = (basis_datei.daten != NULL && basis_datei.größe > 0) ? (g64)basis_datei.größe : 0;
    g64 kapazität = basis_größe + (g64)ziel_pfad.größe + 4;
    char* puffer = (char*)speicher->Anfordern(speicher, kapazität);
    if (puffer == NULL)
    {
        return bis_text("");
    }

    if (!bis_bs_pfad_auflösen(basis_datei, ziel_pfad, puffer, kapazität, NULL))
    {
        return bis_text("");
    }

    BIS_text_t norm = bis_text(puffer);
    BIS_text_t bibliothek = bis_text("");
    if (modul_bibliothek_vorziehen(schöpfer, norm, ziel_pfad, &bibliothek))
    {
        norm = bibliothek;
    }
    if (schöpfer->intern != NULL)
    {
        return bis_intern_text(speicher, schöpfer->intern, norm);
    }
    return norm;
}

// »std/…« meint die mitgelieferte Bibliothek. Liegt neben dem Programm eine andere Kopie (d/std unter
// einem installierten Ersteller oder im WebAssembly-Wirt), fände ein Modul aus d/ die Kopie, eines aus
// der Bibliothek aber die Bibliothek: dasselbe Modul käme unter zwei Pfaden zweimal herein. Dann gilt
// die Bibliothek. Ist die gefundene Datei die Bibliothek selbst (Ersteller in e/, Bibliothek in d/std),
// bleibt der Pfad, wie er ist.
static w32
modul_bibliothek_vorziehen(SPF_schöpfer_t* schöpfer, BIS_text_t aufgelöst, BIS_text_t ziel_pfad, BIS_text_t* erg)
{
    // Auch in anderer Schreibweise (»./std/../std/zeit.sss«)
    ziel_pfad = spf_modul_pfad_normalisieren(schöpfer->pspeicher, ziel_pfad);
    if (ziel_pfad.größe < 4 || memcmp(ziel_pfad.daten, "std", 3) != 0
        || (ziel_pfad.daten[3] != '/' && ziel_pfad.daten[3] != '\\'))
    {
        return false;
    }
    BIS_text_t bibliothek = bis_text("");
    if (!spf_syn_bibliothek_pfad(schöpfer, ziel_pfad, &bibliothek))
    {
        return false;
    }
    BIS_text_t bib_schlüssel = spf_modul_pfad_kanonisieren(schöpfer, bibliothek);
    if (bis_text_ist_gleich(bib_schlüssel, spf_modul_pfad_kanonisieren(schöpfer, aufgelöst)))
    {
        return false;
    }
    // Der Rückgriff auf den Pfad vom Arbeitsverzeichnis aus trifft womöglich die Bibliothek selbst
    if (bis_text_ist_gleich(bib_schlüssel, spf_modul_pfad_kanonisieren(schöpfer, ziel_pfad)))
    {
        return false;
    }
    *erg = bibliothek;
    return true;
}

w32
spf_modul_stapel_enthält(
    const BIS_segment_feld_basis_t* stapel,
    BIS_text_t schlüssel)
{
    if (stapel == NULL || schlüssel.daten == NULL)
    {
        return false;
    }

    for (n64 i = 0; i < stapel->anzahl; ++i)
    {
        BIS_text_t* eintrag = (BIS_text_t*)bis_segment_feld_basis_element(stapel, i);
        if (eintrag != NULL && bis_text_ist_gleich(*eintrag, schlüssel))
        {
            return true;
        }
    }

    return false;
}

w32
spf_modul_wurzel_lade_beginnen(SPF_schöpfer_t* schöpfer, BIS_text_t dateiname)
{
    if (schöpfer == NULL || schöpfer->module == NULL || dateiname.daten == NULL || dateiname.größe <= 0)
    {
        return false;
    }

    if (!bis_sf_leer(&schöpfer->module->lade_stapel))
    {
        return false;
    }

    BIS_text_t norm = spf_modul_pfad_normalisieren(schöpfer->pspeicher, dateiname);
    if (schöpfer->intern != NULL)
    {
        norm = bis_intern_text(schöpfer->pspeicher, schöpfer->intern, norm);
    }

    bis_sf_hinzufügen(schöpfer->pspeicher, &schöpfer->module->lade_stapel, norm);
    return true;
}

w32
spf_modul_lade_beginnen(
    SPF_schöpfer_t* schöpfer,
    BIS_text_t basis_datei,
    BIS_text_t dateiname,
    BIS_text_t* aufgelöster_pfad_erg)
{
    if (schöpfer == NULL || schöpfer->module == NULL)
    {
        return false;
    }

    BIS_text_t norm_basis = bis_text("");
    if (basis_datei.daten != NULL && basis_datei.größe > 0)
    {
        norm_basis = spf_modul_pfad_normalisieren(schöpfer->pspeicher, basis_datei);
        if (schöpfer->intern != NULL)
        {
            norm_basis = bis_intern_text(schöpfer->pspeicher, schöpfer->intern, norm_basis);
        }
    }

    BIS_text_t aufgelöst = spf_modul_pfad_auflösen(schöpfer, basis_datei, dateiname);
    if (aufgelöster_pfad_erg != NULL)
    {
        *aufgelöster_pfad_erg = aufgelöst;
    }

    if (norm_basis.größe > 0 && bis_text_ist_gleich(norm_basis, aufgelöst))
    {
        return false;
    }

    if (spf_modul_stapel_enthält(&schöpfer->module->lade_stapel.basis, aufgelöst))
    {
        return false;
    }

    bis_sf_hinzufügen(schöpfer->pspeicher, &schöpfer->module->lade_stapel, aufgelöst);
    return true;
}

void
spf_modul_lade_beenden(SPF_schöpfer_t* schöpfer)
{
    if (schöpfer == NULL || schöpfer->module == NULL)
    {
        return;
    }

    bis_sf_entfernen_ende(&schöpfer->module->lade_stapel);
}

// Kanonischer Pfadschlüssel für Cache und Zyklenprüfung: löst relative und Bibliotheks-Pfade
// auf denselben vollständigen Pfad auf (wie `#lade` in syntax.c).
BIS_text_t
spf_modul_pfad_kanonisieren(SPF_schöpfer_t* schöpfer, BIS_text_t pfad)
{
    if (schöpfer == NULL || pfad.daten == NULL || pfad.größe <= 0)
    {
        return pfad;
    }
    BIS_speicher_t* speicher = schöpfer->pspeicher;
    char roh[4096];
    char voll[4096];
    int n = snprintf(roh, sizeof(roh), "%.*s", (int)pfad.größe, pfad.daten);
    if (n <= 0 || n >= (int)sizeof(roh))
    {
        return pfad;
    }
    const char* quelle = bis_bs_vollständiger_pfad(roh, voll, (g64)sizeof(voll)) ? voll : roh;
    size_t länge = strlen(quelle);
    char* erg = (char*)speicher->Anfordern(speicher, (g64)länge + 1);
    for (size_t i = 0; i <= länge; ++i)
    {
        char z = quelle[i];
#if defined(_WIN32) || defined(WIN32)
        z = (z >= 'A' && z <= 'Z') ? (char)(z - 'A' + 'a') : z;
        z = (z == '\\') ? '/' : z;
#endif
        erg[i] = z;
    }
    BIS_text_t t = bis_text(erg);
    if (schöpfer->intern != NULL)
    {
        return bis_intern_text(speicher, schöpfer->intern, t);
    }
    return t;
}

w32
spf_modul_wurzel_import_beginnen(SPF_schöpfer_t* schöpfer, BIS_text_t dateiname)
{
    if (schöpfer == NULL || schöpfer->module == NULL || dateiname.daten == NULL || dateiname.größe <= 0)
    {
        return false;
    }

    if (!bis_sf_leer(&schöpfer->module->import_stapel))
    {
        return false;
    }

    BIS_text_t norm = spf_modul_pfad_normalisieren(schöpfer->pspeicher, dateiname);
    norm = spf_modul_pfad_kanonisieren(schöpfer, norm);

    bis_sf_hinzufügen(schöpfer->pspeicher, &schöpfer->module->import_stapel, norm);
    return true;
}

void
spf_modul_wurzel_import_beenden(SPF_schöpfer_t* schöpfer)
{
    if (schöpfer == NULL || schöpfer->module == NULL)
    {
        return;
    }

    bis_sf_entfernen_ende(&schöpfer->module->import_stapel);
}

SPF_modul_t*
spf_modul_suchen(SPF_modul_speicher_t* modul_speicher, BIS_text_t schlüssel)
{
    if (modul_speicher == NULL || modul_speicher->nach_pfad == NULL || schlüssel.daten == NULL)
    {
        return NULL;
    }

    return (SPF_modul_t*)bis_tabelle_suchen(modul_speicher->nach_pfad, schlüssel);
}

// Schlüssel im Modulspeicher: der Pfad, bei einem Import mit Argumenten samt deren Werten
static BIS_text_t
modul_schlüssel_bilden(SPF_schöpfer_t* schöpfer, BIS_text_t pfad, BIS_text_t argumente)
{
    if (argumente.größe == 0)
    {
        return pfad;
    }
    g64 größe = (g64)pfad.größe + (g64)argumente.größe + 1;
    char* puffer = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, größe);
    snprintf(puffer, (size_t)größe, "%.*s%.*s",
        (int)pfad.größe, pfad.daten, (int)argumente.größe, argumente.daten);
    BIS_text_t erg = bis_text(puffer);
    return schöpfer->intern != NULL ? bis_intern_text(schöpfer->pspeicher, schöpfer->intern, erg) : erg;
}

// Verschiedene Typen gleichen Namens bekommen `~2`, `~3` angehängt, denn der Schlüssel steht in den
// Namen der IR und soll bei jedem Lauf derselbe sein
static BIS_text_t
modul_schlüssel(SPF_schöpfer_t* schöpfer, BIS_text_t pfad, BIS_text_t argumente, BIS_text_t typargumente)
{
    BIS_text_t erg = modul_schlüssel_bilden(schöpfer, pfad, argumente);
    for (g32 nummer = 2; typargumente.größe > 0; ++nummer)
    {
        const SPF_modul_t* vorhanden = spf_modul_suchen(schöpfer->module, erg);
        if (vorhanden == NULL || bis_text_ist_gleich(vorhanden->typargumente, typargumente))
        {
            break;
        }
        char ende[16];
        snprintf(ende, sizeof(ende), "~%d", (int)nummer);
        erg = modul_schlüssel_bilden(
            schöpfer, pfad, sem_texte_verbinden(schöpfer->pspeicher, argumente, bis_text(ende)));
    }
    return erg;
}

SPF_modul_t*
spf_modul_importieren(
    SPF_schöpfer_t* schöpfer,
    SEM_t* aufrufer,
    BIS_text_t dateiname,
    SYN_knoten_t* argumente,
    SPF_spanne_t spanne)
{
    if (schöpfer == NULL || aufrufer == NULL)
    {
        return NULL;
    }

    BIS_speicher_t* speicher = schöpfer->pspeicher;
    if (schöpfer->module == NULL)
    {
        schöpfer->module = spf_modul_speicher_erstellen(speicher);
        spf_modul_speicher_init(speicher, schöpfer->module);
    }

    SPF_modul_speicher_t* ms = schöpfer->module;
    BIS_text_t basis_datei = (aufrufer->asb != NULL) ? aufrufer->asb->dateiname : bis_text("");
    BIS_text_t aufgelöst = spf_modul_pfad_auflösen(schöpfer, basis_datei, dateiname);
    BIS_text_t schlüssel = spf_modul_pfad_kanonisieren(schöpfer, aufgelöst);
    BIS_text_t zusatz = modul_argumente_text(speicher, argumente);
    BIS_text_t typargumente = modul_typargumente_identität(speicher, argumente);

    // 1. Zyklenpruefung gegen aktiven Import-Stapel (inkl. Wurzeldatei)
    if (spf_modul_stapel_enthält(&ms->import_stapel.basis, schlüssel))
    {
        spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, aufrufer->diagnostik, spanne);
        return spf_modul_suchen(ms, schlüssel);
    }

    // 2. Cache-Abfrage fuer relativ aufgeloesten Pfad
    SPF_modul_t* vorhanden = spf_modul_suchen(ms, modul_schlüssel(schöpfer, schlüssel, zusatz, typargumente));
    if (vorhanden != NULL)
    {
        if (vorhanden->status == SPF_MODUL_STATUS_WIRD_GELADEN)
        {
            spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, aufrufer->diagnostik, spanne);
            return vorhanden;
        }
        if (vorhanden->status == SPF_MODUL_STATUS_GELADEN)
        {
            ms->cache_treffer += 1;
            return vorhanden;
        }
        return vorhanden;
    }

    // 3. Datei einlesen: zuerst relativ aufgelöster Pfad, sonst Fallback auf Originalpfad
    BIS_datei_t datei = {0};
    BIS_text_t geladener_pfad = aufgelöst;
    w32 gelesen = spf_schöpfer_datei_einlesen(schöpfer, speicher, aufgelöst, &datei);

    if (!gelesen && !bis_text_ist_gleich(aufgelöst, dateiname))
    {
        BIS_text_t fallback_pfad = spf_modul_pfad_normalisieren(speicher, dateiname);
        if (schöpfer->intern != NULL)
        {
            fallback_pfad = bis_intern_text(speicher, schöpfer->intern, fallback_pfad);
        }
        BIS_text_t fallback_schlüssel = spf_modul_pfad_kanonisieren(schöpfer, fallback_pfad);

        if (spf_modul_stapel_enthält(&ms->import_stapel.basis, fallback_schlüssel))
        {
            spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, aufrufer->diagnostik, spanne);
            return spf_modul_suchen(ms, fallback_schlüssel);
        }

        SPF_modul_t* fallback_vorhanden = spf_modul_suchen(
            ms, modul_schlüssel(schöpfer, fallback_schlüssel, zusatz, typargumente));
        if (fallback_vorhanden != NULL)
        {
            if (fallback_vorhanden->status == SPF_MODUL_STATUS_WIRD_GELADEN)
            {
                spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, aufrufer->diagnostik, spanne);
                return fallback_vorhanden;
            }
            if (fallback_vorhanden->status == SPF_MODUL_STATUS_GELADEN)
            {
                ms->cache_treffer += 1;
                return fallback_vorhanden;
            }
            return fallback_vorhanden;
        }

        gelesen = spf_schöpfer_datei_einlesen(schöpfer, speicher, dateiname, &datei);
        if (gelesen)
        {
            schlüssel = fallback_schlüssel;
            geladener_pfad = fallback_pfad;
        }
    }

    if (!gelesen)
    {
        BIS_text_t bibliothek_pfad = aufgelöst;
        gelesen = spf_syn_aus_bibliothek_einlesen(schöpfer, dateiname, &datei, &bibliothek_pfad);
        if (gelesen)
        {
            if (schöpfer->intern != NULL)
            {
                bibliothek_pfad = bis_intern_text(speicher, schöpfer->intern, bibliothek_pfad);
            }
            BIS_text_t bib_schlüssel = spf_modul_pfad_kanonisieren(schöpfer, bibliothek_pfad);
            // Dasselbe Bibliotheksmodul wird nur einmal geladen
            if (spf_modul_stapel_enthält(&ms->import_stapel.basis, bib_schlüssel))
            {
                spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, aufrufer->diagnostik, spanne);
                return spf_modul_suchen(ms, bib_schlüssel);
            }
            SPF_modul_t* geladen = spf_modul_suchen(
                ms, modul_schlüssel(schöpfer, bib_schlüssel, zusatz, typargumente));
            if (geladen != NULL)
            {
                ms->cache_treffer += 1;
                return geladen;
            }
            schlüssel = bib_schlüssel;
            geladener_pfad = bibliothek_pfad;
        }
    }

    if (!gelesen)
    {
        spf_diagnostik_melden_fehler_datei_einlesen(speicher, aufrufer->diagnostik, dateiname);
        return NULL;
    }

    // 4. Modul-Eintrag stabil im SegmentFeld anlegen und sofort als WIRD_GELADEN markieren
    SPF_modul_t* modul = bis_sf_anfügen(speicher, &ms->module);
    if (modul == NULL)
    {
        return NULL;
    }

    modul->schlüssel = modul_schlüssel(schöpfer, schlüssel, zusatz, typargumente);
    modul->angaben = (BIS_text_t){ .daten = modul->schlüssel.daten + schlüssel.größe,
        .größe = modul->schlüssel.größe - schlüssel.größe, .länge = modul->schlüssel.länge - schlüssel.länge };
    modul->typargumente = typargumente;
    modul->pfad = schlüssel;
    modul->dateiname = dateiname;
    modul->parameterwerte = bis_text("");
    modul->ersatz = NULL;
    modul->status = SPF_MODUL_STATUS_WIRD_GELADEN;
    modul->prägung = schöpfer->fortsetzung != NULL ? spf_fortsetzung_prägung(datei.inhalt) : 0;
    modul->rang = 0;
    modul->asb = NULL;
    modul->zone = NULL;
    modul->semantik = NULL;

    bis_tabelle_setzen(speicher, ms->nach_pfad, modul->schlüssel, modul);
    bis_sf_hinzufügen(speicher, &ms->import_stapel, schlüssel);
    ms->lade_zugriffe += 1;
    spf_schöpfer_modul_geladen(
        schöpfer, modul_schlüssel_bilden(schöpfer, dateiname, zusatz), geladener_pfad, basis_datei, true);

    // 5. Lexer -> Syntax -> Semantik ausfuehren und Diagnosen uebernehmen
    g32 meldungen_vorher = bis_feld_anzahl(aufrufer->diagnostik->meldungen);
    SPF_lexer_t* lexer = spf_lexer(speicher, geladener_pfad, datei.inhalt);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);

    SPF_syntax_t* syntax_neu = spf_syntax(schöpfer, geladener_pfad, glieder);
    SYN_asb_t* asb = spf_syn_starten(syntax_neu, 0);
    w32 alle_bekannt = modul_argumente_einsetzen(speicher, aufrufer->diagnostik, asb, argumente);

    SEM_zone_t* global_neu = spf_sem_zone(speicher, geladener_pfad, aufrufer->system);
    global_neu->modulkennung = sem_texte_verbinden(speicher, bis_text("|"), schlüssel);
    SEM_t* semantik_neu = sem_neu(speicher, asb, aufrufer->system, global_neu);
    semantik_neu->umgebung_plan = aufrufer->umgebung_plan;
    semantik_neu->monomorph_typen_cache = aufrufer->monomorph_typen_cache;
    semantik_neu->ist_modul = true;
    semantik_neu->modul = modul;
    semantik_neu->typgeber = typargumente.größe > 0 ? aufrufer : NULL;
    semantik_neu->typgeber_argumente = argumente;
    semantik_neu->geber_tiefe = aufrufer->geber_tiefe;
    sem_starten(schöpfer, semantik_neu, false);

    if (!spf_diagnostik_hat_fehler(lexer->diagnostik) && !spf_diagnostik_hat_fehler(syntax_neu->diagnostik))
    {
        spf_erweiterungen_ausführen(schöpfer, semantik_neu);
    }

    if (modul->ersatz != NULL)
    {
        // Dieselben Werte wie bei einer vorhandenen Ausprägung; ihre Meldungen stehen schon da
        modul->status = SPF_MODUL_STATUS_FEHLER;
        bis_tabelle_setzen(speicher, ms->nach_pfad, modul->schlüssel, modul->ersatz);
        bis_sf_entfernen_ende(&ms->import_stapel);
        return modul->ersatz;
    }

    spf_diagnostik_übernehmen(speicher, aufrufer->diagnostik, &lexer->diagnostik);
    spf_diagnostik_übernehmen(speicher, aufrufer->diagnostik, &syntax_neu->diagnostik);
    // Passt ein Typ nicht auf seine Schranke, sind die Fehler im Rumpf nur Folgen davon
    spf_diagnostik_übernehmen(speicher, aufrufer->diagnostik, semantik_neu->schranken_diagnostik != NULL
        ? semantik_neu->schranken_diagnostik : semantik_neu->diagnostik);
    modul_ausprägung_hinweisen(
        speicher, aufrufer->diagnostik, meldungen_vorher, spanne, dateiname, zusatz);
    if (!alle_bekannt || semantik_neu->schranken_diagnostik != NULL)
    {
        // Ein zweiter Import mit demselben falschen Namen oder Typ soll ihn wieder melden
        bis_tabelle_setzen(speicher, ms->nach_pfad, modul->schlüssel, NULL);
    }

    modul->asb = asb;
    modul->zone = global_neu;
    modul->semantik = semantik_neu;
    modul->status = SPF_MODUL_STATUS_GELADEN;
    modul->rang = ms->geladen_anzahl++;

    bis_sf_entfernen_ende(&ms->import_stapel);

    return modul;
}
