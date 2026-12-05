#include "spf/modul.h"

#include "bis/intern.h"
#include "spf/asb.h"
#include "spf/lexer.h"
#include "spf/schöpfer.h"
#include "spf/semantik.h"
#include "spf/syntax.h"
#include "spf/zone.h"

#include <string.h>

static w32
spf_pfad_ist_trenner(char z)
{
    return z == '/' || z == '\\';
}

static w32
spf_pfad_ist_absolut(BIS_text_t pfad)
{
    if (pfad.daten == NULL || pfad.größe <= 0)
    {
        return false;
    }

    if (spf_pfad_ist_trenner(pfad.daten[0]))
    {
        return true;
    }

    if (pfad.größe >= 2 &&
        ((pfad.daten[0] >= 'A' && pfad.daten[0] <= 'Z') ||
         (pfad.daten[0] >= 'a' && pfad.daten[0] <= 'z')) &&
        pfad.daten[1] == ':')
    {
        return true;
    }

    return false;
}

static BIS_text_t
spf_pfad_verzeichnis(BIS_text_t pfad)
{
    if (pfad.daten == NULL || pfad.größe <= 0)
    {
        return bis_text("");
    }

    g32 letzter_trenner = -1;
    for (g32 i = 0; i < pfad.größe; ++i)
    {
        if (spf_pfad_ist_trenner(pfad.daten[i]))
        {
            letzter_trenner = i;
        }
    }

    if (letzter_trenner < 0)
    {
        return bis_text("");
    }

    BIS_text_t erg = {
        .daten = pfad.daten,
        .größe = letzter_trenner + 1,
        .länge = letzter_trenner + 1,
    };
    return erg;
}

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

    // Praefix bestimmen: Windows-Laufwerk ("C:/") oder fuehrendes "/"
    g32 start = 0;
    char präfix[4] = {0};
    g32 präfix_länge = 0;
    w32 hat_wurzel = false;

    if (pfad.größe >= 2 &&
        ((pfad.daten[0] >= 'A' && pfad.daten[0] <= 'Z') ||
         (pfad.daten[0] >= 'a' && pfad.daten[0] <= 'z')) &&
        pfad.daten[1] == ':')
    {
        präfix[0] = pfad.daten[0];
        präfix[1] = ':';
        präfix_länge = 2;
        start = 2;
        if (start < pfad.größe && spf_pfad_ist_trenner(pfad.daten[start]))
        {
            präfix[2] = '/';
            präfix_länge = 3;
            hat_wurzel = true;
            while (start < pfad.größe && spf_pfad_ist_trenner(pfad.daten[start]))
            {
                start += 1;
            }
        }
    }
    else if (spf_pfad_ist_trenner(pfad.daten[0]))
    {
        präfix[0] = '/';
        präfix_länge = 1;
        hat_wurzel = true;
        while (start < pfad.größe && spf_pfad_ist_trenner(pfad.daten[start]))
        {
            start += 1;
        }
    }

    BIS_SegmentFeld(BIS_text_t) segmente = {0};
    bis_sf_init(&segmente);

    g32 i = start;
    while (i < pfad.größe)
    {
        while (i < pfad.größe && spf_pfad_ist_trenner(pfad.daten[i]))
        {
            i += 1;
        }
        if (i >= pfad.größe)
        {
            break;
        }

        g32 seg_start = i;
        while (i < pfad.größe && !spf_pfad_ist_trenner(pfad.daten[i]))
        {
            i += 1;
        }
        g32 seg_länge = i - seg_start;

        if (seg_länge == 1 && pfad.daten[seg_start] == '.')
        {
            continue;
        }

        if (seg_länge == 2 && pfad.daten[seg_start] == '.' && pfad.daten[seg_start + 1] == '.')
        {
            if (bis_sf_anzahl(&segmente) > 0)
            {
                BIS_text_t* letztes = bis_sf_letztes(&segmente);
                w32 ist_eltern = (letztes->größe == 2 &&
                                  letztes->daten[0] == '.' &&
                                  letztes->daten[1] == '.');
                if (!ist_eltern)
                {
                    bis_sf_entfernen_ende(&segmente);
                    continue;
                }
            }
            if (hat_wurzel)
            {
                continue;
            }
        }

        BIS_text_t seg = {
            .daten = pfad.daten + seg_start,
            .größe = seg_länge,
            .länge = seg_länge,
        };
        bis_sf_hinzufügen(speicher, &segmente, seg);
    }

    g64 gesamt_bytes = präfix_länge;
    n64 seg_anzahl = bis_sf_anzahl(&segmente);
    for (n64 s = 0; s < seg_anzahl; ++s)
    {
        if (s > 0)
        {
            gesamt_bytes += 1;
        }
        gesamt_bytes += bis_sf_element(&segmente, s)->größe;
    }

    char* puffer = (char*)speicher->Anfordern(speicher, gesamt_bytes + 1);
    g64 pos = 0;
    if (präfix_länge > 0)
    {
        memcpy(puffer, präfix, (size_t)präfix_länge);
        pos += präfix_länge;
    }

    for (n64 s = 0; s < seg_anzahl; ++s)
    {
        if (s > 0)
        {
            puffer[pos++] = '/';
        }
        BIS_text_t* seg = bis_sf_element(&segmente, s);
        memcpy(puffer + pos, seg->daten, (size_t)seg->größe);
        pos += seg->größe;
    }
    puffer[pos] = '\0';

    return bis_text(puffer);
}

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
    BIS_text_t kombiniert = ziel_pfad;

    if (!spf_pfad_ist_absolut(ziel_pfad))
    {
        BIS_text_t verz = spf_pfad_verzeichnis(basis_datei);
        if (verz.größe > 0)
        {
            g64 gesamt = (g64)verz.größe + (g64)ziel_pfad.größe;
            char* puffer = (char*)speicher->Anfordern(speicher, gesamt + 1);
            memcpy(puffer, verz.daten, (size_t)verz.größe);
            memcpy(puffer + verz.größe, ziel_pfad.daten, (size_t)ziel_pfad.größe);
            puffer[gesamt] = '\0';
            kombiniert = bis_text(puffer);
        }
    }

    BIS_text_t norm = spf_modul_pfad_normalisieren(speicher, kombiniert);
    if (schöpfer->intern != NULL)
    {
        return bis_intern_text(speicher, schöpfer->intern, norm);
    }
    return norm;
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
    if (schöpfer->intern != NULL)
    {
        norm = bis_intern_text(schöpfer->pspeicher, schöpfer->intern, norm);
    }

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

SPF_modul_t*
spf_modul_importieren(
    SPF_schöpfer_t* schöpfer,
    SEM_t* aufrufer,
    BIS_text_t dateiname,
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
    BIS_text_t schlüssel = spf_modul_pfad_auflösen(schöpfer, basis_datei, dateiname);

    // 1. Zyklenpruefung gegen aktiven Import-Stapel (inkl. Wurzeldatei)
    if (spf_modul_stapel_enthält(&ms->import_stapel.basis, schlüssel))
    {
        spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, aufrufer->diagnostik, spanne);
        return spf_modul_suchen(ms, schlüssel);
    }

    // 2. Cache-Abfrage fuer relativ aufgeloesten Pfad
    SPF_modul_t* vorhanden = spf_modul_suchen(ms, schlüssel);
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

    // 3. Datei einlesen: zuerst relativ aufgeloester Pfad, sonst Fallback auf Originalpfad
    BIS_datei_t datei = {0};
    BIS_text_t geladener_pfad = schlüssel;
    w32 gelesen = bis_speicher_datei_einlesen(speicher, &schöpfer->bs, schlüssel, &datei);

    if (!gelesen && !bis_text_ist_gleich(schlüssel, dateiname))
    {
        BIS_text_t fallback_schlüssel = spf_modul_pfad_normalisieren(speicher, dateiname);
        if (schöpfer->intern != NULL)
        {
            fallback_schlüssel = bis_intern_text(speicher, schöpfer->intern, fallback_schlüssel);
        }

        if (spf_modul_stapel_enthält(&ms->import_stapel.basis, fallback_schlüssel))
        {
            spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, aufrufer->diagnostik, spanne);
            return spf_modul_suchen(ms, fallback_schlüssel);
        }

        SPF_modul_t* fallback_vorhanden = spf_modul_suchen(ms, fallback_schlüssel);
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

        gelesen = bis_speicher_datei_einlesen(speicher, &schöpfer->bs, dateiname, &datei);
        if (gelesen)
        {
            schlüssel = fallback_schlüssel;
            geladener_pfad = fallback_schlüssel;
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

    modul->schlüssel = schlüssel;
    modul->dateiname = dateiname;
    modul->status = SPF_MODUL_STATUS_WIRD_GELADEN;
    modul->asb = NULL;
    modul->zone = NULL;

    bis_tabelle_setzen(speicher, ms->nach_pfad, schlüssel, modul);
    bis_sf_hinzufügen(speicher, &ms->import_stapel, schlüssel);
    ms->lade_zugriffe += 1;

    // 5. Lexer -> Syntax -> Semantik ausfuehren und Diagnosen uebernehmen
    SPF_lexer_t* lexer = spf_lexer(speicher, geladener_pfad, datei.inhalt);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
    spf_diagnostik_übernehmen(speicher, aufrufer->diagnostik, &lexer->diagnostik);

    SPF_syntax_t* syntax_neu = spf_syntax(schöpfer, geladener_pfad, glieder);
    SYN_asb_t* asb = spf_syn_starten(syntax_neu, 0);
    spf_diagnostik_übernehmen(speicher, aufrufer->diagnostik, &syntax_neu->diagnostik);

    SEM_zone_t* global_neu = spf_sem_zone(speicher, geladener_pfad, aufrufer->system);
    SEM_t* semantik_neu = sem_neu(speicher, asb, aufrufer->system, global_neu);
    sem_starten(schöpfer, semantik_neu, false);
    spf_diagnostik_übernehmen(speicher, aufrufer->diagnostik, semantik_neu->diagnostik);

    modul->asb = asb;
    modul->zone = global_neu;
    modul->status = SPF_MODUL_STATUS_GELADEN;

    bis_sf_entfernen_ende(&ms->import_stapel);

    return modul;
}
