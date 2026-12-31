#include "spf/bau.h"
#include "spf/einfügung.h"

#include "bis/bs.h"
#include "spf/asb.h"
#include "spf/bedingt.h"
#include "spf/c_dekl.h"
#include "spf/comptime.h"
#include "spf/erweiterung.h"
#include "spf/lexer.h"
#include "spf/opt.h"
#include "spf/semantik.h"
#include "spf/senker.h"
#include "spf/syntax.h"
#include "spf/vm.h"
#include "spf/vm_fremd.h"
#include "spf/x64.h"

#include <stdarg.h>
#include <string.h>

// Je übersetzter Routine ein Ereignis; die Backends messen in SPF_ir_routine_t (k/workbench.md)
static void
bau_routinen_übersetzt(SPF_schöpfer_t* schöpfer, SPF_ir_modul_t* modul, g32 backend)
{
    if (!spf_schöpfer_hat_empfänger(schöpfer))
    {
        return;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&modul->routinen); ++i)
    {
        SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, i);
        if (r->ist_fremd)
        {
            continue;
        }
        SPF_ereignis_t ereignis = {
            .art = SPF_EREIGNIS_ART_ROUTINE_ÜBERSETZT,
            .quelle = bis_text(""),
            .routine = {
                .name = r->name,
                .backend = backend,
                .bytes = r->backend_bytes,
                .dauer_ns = r->backend_ns,
            },
        };
        if (spf_schöpfer_ereignis_melden(schöpfer, &ereignis) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
            spf_schöpfer_ist_abgebrochen(schöpfer))
        {
            return;
        }
    }
}

static void
bau_melden(const SPF_bau_einstellungen_t* e, SPF_diagnostik_t* diag, w32 mit_warnungen)
{
    if (diag == NULL || e->Melden == NULL)
    {
        return;
    }
    spf_diagnostik_sortieren(diag);
    for (g32 i = 0; i < bis_feld_anzahl(diag->meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(diag->meldungen, i);
        if (mit_warnungen || m->fehler == NULL || m->fehler->schwere != SPF_DIAGNOSTIK_SCHWERE_WARNUNG)
        {
            e->Melden(e->melden_kontext, m);
        }
    }
}

static SPF_bau_ergebnis_t
bau_gescheitert(void)
{
    SPF_bau_ergebnis_t erg = { .art = SPF_BAU_FEHLER };
    return erg;
}

// Ein Fehler ohne Quellstelle
static SPF_bau_ergebnis_t
bau_fehler(SPF_schöpfer_t* schöpfer, const char* format, ...)
{
    SPF_bau_ergebnis_t erg = { .art = SPF_BAU_FEHLER };
    char puffer[1024];
    va_list liste;
    va_start(liste, format);
    int n = vsnprintf(puffer, sizeof(puffer), format, liste);
    va_end(liste);
    if (n > 0)
    {
        g64 länge = n < (int)sizeof(puffer) ? n : (int)sizeof(puffer) - 1;
        char* kopie = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, länge + 1);
        memcpy(kopie, puffer, (size_t)länge);
        kopie[länge] = '\0';
        erg.meldung = bis_text(kopie);
    }
    return erg;
}

// Die Diagnosen ausgeben und abbrechen
static SPF_bau_ergebnis_t
bau_abbruch(const SPF_bau_einstellungen_t* e, SPF_diagnostik_t* diag)
{
    bau_melden(e, diag, true);
    return bau_gescheitert();
}

static w32
bau_dekl_schreiben(
    SPF_schöpfer_t* schöpfer, const SPF_bau_einstellungen_t* e, SEM_t* semantik, SPF_diagnostik_t* diag,
    SPF_bau_ergebnis_t* fehler)
{
    BIS_text_t header = {0};
    if (!spf_c_dekl_erzeugen(schöpfer->pspeicher, semantik, bis_text((char*)e->dekl), &header, diag))
    {
        *fehler = bau_abbruch(e, diag);
        return false;
    }
    if (!bis_bs_datei_schreiben(&schöpfer->bs, bis_text((char*)e->dekl), header))
    {
        *fehler = bau_fehler(schöpfer, "C-Header '%s' konnte nicht geschrieben werden.", e->dekl);
        return false;
    }
    return true;
}

typedef enum BAU_liefert_e
{
    BAU_LIEFERT_LAUF = 0, // Bytecode, den die VM gleich ausführt
    BAU_LIEFERT_OBJEKT,
    BAU_LIEFERT_DATEI,
} BAU_liefert_e;

typedef struct BAU_backend_t
{
    const char* name;
    BAU_liefert_e liefert;
    SPF_erweiterung_t* erweiterung; // NULL: eingebaut
} BAU_backend_t;

static const BAU_backend_t bau_eingebaute[] = {
    { "vm", BAU_LIEFERT_LAUF, NULL },
    { "x64", BAU_LIEFERT_OBJEKT, NULL },
};

// Eingebaute gehen vor: Eine Erweiterung kann `vm` und `x64` nicht ersetzen
static w32
bau_backend_wählen(SPF_schöpfer_t* schöpfer, const char* name, BAU_backend_t* erg, BIS_text_t* meldung)
{
    if (name == NULL)
    {
        name = "vm";
    }
    else if (strcmp(name, "x86_64") == 0 || strcmp(name, "nativ") == 0)
    {
        name = "x64";
    }
    for (size_t i = 0; i < sizeof(bau_eingebaute) / sizeof(bau_eingebaute[0]); ++i)
    {
        if (strcmp(bau_eingebaute[i].name, name) == 0)
        {
            *erg = bau_eingebaute[i];
            return true;
        }
    }
    SPF_erweiterung_t* erweiterung = spf_erweiterung_backend_laden(schöpfer, bis_text((char*)name), meldung);
    if (erweiterung == NULL)
    {
        return false;
    }
    *erg = (BAU_backend_t){
        .name = erweiterung->name.daten,
        .liefert = erweiterung->liefert == SSS_LIEFERT_OBJEKT ? BAU_LIEFERT_OBJEKT : BAU_LIEFERT_DATEI,
        .erweiterung = erweiterung,
    };
    return true;
}

static n32
bau_ziel(const SPF_schöpfer_t* schöpfer)
{
    return schöpfer->ziel_web ? SSS_ZIEL_WEB : schöpfer->ziel_sysv ? SSS_ZIEL_LINUX : SSS_ZIEL_WINDOWS;
}

// Lässt jede Erweiterung aus »--durchlauf« die IR ändern, die sich für `zeitpunkt` angemeldet hat
static w32
bau_durchlaufen(
    SPF_schöpfer_t* schöpfer, const SPF_bau_einstellungen_t* e, SPF_erweiterung_t* const* durchläufe,
    SPF_ir_modul_t* modul, const char* start, n32 zeitpunkt)
{
    SPF_ir_routine_t* start_r = spf_ir_routine_suchen(modul, bis_text((char*)start));
    SPF_backend_auftrag_t auftrag = {
        .modul = modul,
        .start = start_r != NULL ? start_r->id : modul->haupt_routine_id,
        .ausgabe = bis_text(""),
        .ziel = bau_ziel(schöpfer),
        .bib = e->bib,
        .diagnostik = spf_diagnostik(schöpfer->pspeicher),
    };
    w32 gut = e->durchläufe_anzahl == 0 || spf_ir_modul_prüfen(schöpfer->pspeicher, modul, auftrag.diagnostik);
    for (g32 i = 0; i < e->durchläufe_anzahl && gut; ++i)
    {
        gut = spf_erweiterung_durchlaufen(schöpfer, durchläufe[i], &auftrag, zeitpunkt) &&
            !spf_schöpfer_ist_abgebrochen(schöpfer);
    }
    bau_melden(e, auftrag.diagnostik, true);
    return gut;
}

// Übersetzt mit einer Erweiterung. Ihre Objektdatei geht danach denselben Weg wie die von x64
static SPF_x64_artefakt_t*
bau_erweiterung_übersetzen(
    SPF_schöpfer_t* schöpfer, const SPF_bau_einstellungen_t* e, const BAU_backend_t* backend, SPF_ir_modul_t* modul,
    SPF_x64_ziel_e ziel, SPF_diagnostik_t* diag)
{
    SPF_backend_auftrag_t auftrag = {
        .modul = modul,
        .start = modul->haupt_routine_id,
        .ausgabe = bis_text(e->nur_prüfen || e->ausgabe == NULL ? "" : (char*)e->ausgabe),
        .ziel = bau_ziel(schöpfer),
        .bib = e->bib,
        .diagnostik = diag,
    };
    BIS_text_t bytes = {0};
    if (!spf_erweiterung_übersetzen(schöpfer, backend->erweiterung, &auftrag, &bytes))
    {
        return NULL;
    }
    SPF_x64_artefakt_t* erg = spf_x64_artefakt_erstellen(schöpfer->pspeicher);
    spf_x64_artefakt_init(erg, ziel);
    erg->objekt = (SPF_x64_objekt_puffer_t){ .daten = (n8*)bytes.daten, .größe = (n64)bytes.größe };
    erg->statistik.code_bytes = (n32)bytes.größe;
    erg->haupt_routine_id = modul->haupt_routine_id;
    erg->hat_einstieg = modul->haupt_routine_id >= 0 && (n64)modul->haupt_routine_id < bis_sf_anzahl(&modul->routinen);
    erg->modul = modul;
    for (n64 i = 0; i < bis_sf_anzahl(&modul->routinen); ++i)
    {
        erg->export_anzahl += bis_sf_element(&modul->routinen, i)->ist_export ? 1U : 0U;
    }
    return erg;
}

// Alle Backends außer der VM: Sie schreiben eine Datei
static SPF_bau_ergebnis_t
bau_datei(
    SPF_schöpfer_t* schöpfer, const SPF_bau_einstellungen_t* e, const BAU_backend_t* wahl, SEM_t* semantik,
    SPF_ir_modul_t* modul, SPF_diagnostik_t* diag, BIS_text_t dateiname, const char* start)
{
    SPF_bau_ergebnis_t erg = { .backend = wahl->name };
    w32 objekt = wahl->liefert == BAU_LIEFERT_OBJEKT;
    w32 hat_ausgabe = e->ausgabe != NULL && e->ausgabe[0] != '\0';
    if (e->bib && e->nur_objekt)
    {
        return bau_fehler(schöpfer, "--bib und -c schließen sich aus.");
    }
    if (!e->nur_prüfen && !hat_ausgabe)
    {
        return bau_fehler(schöpfer, "--backend %s erfordert eine Ausgabedatei über -o <datei>.", wahl->name);
    }
    if (e->nur_objekt && !objekt)
    {
        return bau_fehler(schöpfer, "Das Backend »%s« liefert keine Objektdatei; -c geht damit nicht.", wahl->name);
    }
    if (start[0] != '\0')
    {
        SPF_ir_routine_t* start_r = spf_ir_routine_suchen(modul, bis_text((char*)start));
        if (start_r != NULL)
        {
            modul->haupt_routine_id = start_r->id;
        }
        else if (!e->nur_objekt && !e->nur_prüfen && !e->bib)
        {
            return bau_fehler(schöpfer, "Startroutine '%s' wurde nicht gefunden.", start);
        }
    }
    if (spf_ir_werkbank_erreichbar(schöpfer->pspeicher, modul, modul->haupt_routine_id, true) != NULL)
    {
        return bau_fehler(schöpfer,
            "Das Programm benutzt eine Werkbank oder ihre Syntaxknoten. Die gibt es nur in »#!« und im VM-Lauf, nicht in nativ "
            "gebauten Programmen.");
    }

    SPF_x64_ziel_e ziel = spf_x64_ziel_host();
    if (schöpfer->ziel_web && objekt)
    {
        return bau_fehler(schöpfer,
            "Für das Ziel web gibt es kein natives Backend; dort laufen Programme in der VM (Playground).");
    }
    if (e->ziel_gesetzt)
    {
        ziel = schöpfer->ziel_sysv ? SPF_X64_ZIEL_SYSV : SPF_X64_ZIEL_WIN64;
    }
    BIS_text_t skript_pfad = {0};
    if (modul->inspektion && ziel == SPF_X64_ZIEL_SYSV &&
        spf_syn_bibliothek_pfad(schöpfer, bis_text("std/inspektion/darstellung.py"), &skript_pfad))
    {
        BIS_datei_t skript = {0};
        if (schöpfer->bs.DateiEinlesen(skript_pfad, &skript) && skript.inhalt.größe > 0)
        {
            char* kopie = (char*)schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, skript.inhalt.größe);
            memcpy(kopie, skript.inhalt.daten, (size_t)skript.inhalt.größe);
            modul->inspektion_skript = (BIS_text_t){ .daten = kopie, .größe = skript.inhalt.größe };
            bis_bs_datei_freigeben(&schöpfer->bs, &skript);
        }
    }
    spf_schöpfer_phase(schöpfer, SPF_EREIGNIS_ART_BACKEND_BEGONNEN, dateiname);
    // Was bisher in `diag` steht, ist schon ausgegeben
    diag = spf_diagnostik(schöpfer->pspeicher);
    SPF_x64_artefakt_t* art = wahl->erweiterung != NULL
        ? bau_erweiterung_übersetzen(schöpfer, e, wahl, modul, ziel, diag)
        : spf_x64_backend_für_ziel(ziel).Übersetzen(schöpfer->pspeicher, modul, diag);
    if (art != NULL && wahl->erweiterung == NULL)
    {
        bau_routinen_übersetzt(schöpfer, modul, 1);
    }
    spf_schöpfer_phase(schöpfer, SPF_EREIGNIS_ART_BACKEND_BEENDET, dateiname);
    if (art == NULL)
    {
        return bau_abbruch(e, diag);
    }
    bau_melden(e, diag, true);
    diag = spf_diagnostik(schöpfer->pspeicher);
    if (spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return bau_gescheitert();
    }

    if (e->dekl != NULL)
    {
        SPF_bau_ergebnis_t fehler;
        if (!bau_dekl_schreiben(schöpfer, e, semantik, diag, &fehler))
        {
            return fehler;
        }
        erg.dekl_geschrieben = true;
    }
    if (e->nur_prüfen)
    {
        erg.art = SPF_BAU_GEPRÜFT;
        erg.bytes = art->statistik.code_bytes;
        return erg;
    }
    if (!objekt)
    {
        if (!bis_bs_datei_schreiben(&schöpfer->bs, bis_text((char*)e->ausgabe),
                (BIS_text_t){ .daten = (char*)art->objekt.daten, .größe = (g64)art->objekt.größe }))
        {
            return bau_fehler(schöpfer, "Datei '%s' konnte nicht geschrieben werden.", e->ausgabe);
        }
        erg.art = SPF_BAU_DATEI;
        erg.bytes = art->objekt.größe;
        return erg;
    }
    if (e->nur_objekt)
    {
        if (!spf_x64_objekt_schreiben(&schöpfer->bs, art, bis_text((char*)e->ausgabe)))
        {
            return bau_fehler(schöpfer, "Objektdatei '%s' konnte nicht geschrieben werden.", e->ausgabe);
        }
        erg.art = SPF_BAU_OBJEKT;
        erg.bytes = art->objekt.größe;
        return erg;
    }

    spf_schöpfer_phase(schöpfer, SPF_EREIGNIS_ART_LINKEN_BEGONNEN, dateiname);
    if (spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return bau_gescheitert();
    }
    BIS_text_t ausgabe = bis_text((char*)e->ausgabe);
    w32 gelungen = e->bib
        ? spf_x64_bibliothek_verknüpfen(schöpfer->pspeicher, &schöpfer->bs, art, ausgabe, diag)
        : spf_x64_verknüpfen(schöpfer->pspeicher, &schöpfer->bs, art, ausgabe, diag);
    spf_schöpfer_phase(schöpfer, SPF_EREIGNIS_ART_LINKEN_BEENDET, dateiname);
    if (!gelungen)
    {
        return bau_abbruch(e, diag);
    }
    erg.art = e->bib ? SPF_BAU_BIBLIOTHEK : SPF_BAU_PROGRAMM;
    return erg;
}

SPF_bau_ergebnis_t
spf_bau_übersetzen(
    SPF_schöpfer_t* schöpfer,
    const SPF_bau_einstellungen_t* e,
    BIS_text_t dateiname,
    const BIS_text_t* inhalt)
{
    SPF_bau_quelle_t quelle = { .name = dateiname, .inhalt = inhalt };
    return spf_bau_übersetzen_quellen(schöpfer, e, &quelle, 1);
}

static SPF_bau_ergebnis_t
bau_übersetzen_quellen(
    SPF_schöpfer_t* schöpfer,
    const SPF_bau_einstellungen_t* e,
    const SPF_bau_quelle_t* quellen,
    g32 quellen_anzahl)
{
    const char* start = e->start != NULL ? e->start : "Ausführen";
    BAU_backend_t backend = {0};
    BIS_text_t backend_meldung = {0};
    if (!bau_backend_wählen(schöpfer, e->backend, &backend, &backend_meldung))
    {
        return bau_fehler(schöpfer, "%s", backend_meldung.daten);
    }
    if (e->profil != NULL)
    {
        *e->profil = (SPF_profil_t){0};
        if (backend.liefert != BAU_LIEFERT_LAUF)
        {
            return bau_fehler(schöpfer, "Ein Profil gibt es nur für die VM, nicht mit dem Backend »%s«.", e->backend);
        }
        if (e->datenrennen)
        {
            return bau_fehler(schöpfer, "Ein Profil geht nicht zusammen mit der Suche nach Datenrennen: "
                "Sie bremst jeden Zugriff und verfälscht die Zeiten.");
        }
        if (!bis_bs_hat_fäden())
        {
            return bau_fehler(schöpfer, "Ein Profil gibt es auf dieser Plattform (WebAssembly) nicht.");
        }
    }
    SPF_erweiterung_t** durchläufe = schöpfer->pspeicher->Anfordern(
        schöpfer->pspeicher, ((g64)e->durchläufe_anzahl + 1) * (g64)sizeof(SPF_erweiterung_t*));
    for (g32 i = 0; i < e->durchläufe_anzahl; ++i)
    {
        BIS_text_t meldung = {0};
        durchläufe[i] = spf_erweiterung_durchlauf_laden(schöpfer, bis_text((char*)e->durchläufe[i]), &meldung);
        if (durchläufe[i] == NULL)
        {
            return bau_fehler(schöpfer, "%s", meldung.daten);
        }
    }
    if (quellen == NULL || quellen_anzahl <= 0)
    {
        return bau_fehler(schöpfer, "Keine Eingabequelle vorhanden.");
    }

    SPF_diagnostik_t* diag = spf_diagnostik(schöpfer->pspeicher);
    BIS_text_t dateiname = quellen[0].name;
    SYN_asb_t** teil_asbs = schöpfer->pspeicher->Anfordern(
        schöpfer->pspeicher, (g64)quellen_anzahl * (g64)sizeof(SYN_asb_t*));
    memset(teil_asbs, 0, (size_t)quellen_anzahl * sizeof(SYN_asb_t*));
    SYN_asb_t* stamm_asb = NULL;

    for (g32 q = 0; q < quellen_anzahl; ++q)
    {
        BIS_datei_t datei = {0};
        if (quellen[q].inhalt != NULL)
        {
            datei.inhalt = *quellen[q].inhalt;
        }
        else if (!bis_speicher_datei_einlesen(schöpfer->pspeicher, &schöpfer->bs, quellen[q].name, &datei))
        {
            return bau_fehler(schöpfer, "Datei '%s' konnte nicht eingelesen werden.", quellen[q].name.daten);
        }

        SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, quellen[q].name, datei.inhalt);
        BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
        spf_diagnostik_übernehmen(schöpfer->pspeicher, diag, &lexer->diagnostik);
        if (spf_schöpfer_ist_abgebrochen(schöpfer))
        {
            return bau_gescheitert();
        }

        SPF_syntax_t* syntax = spf_syntax(schöpfer, quellen[q].name, glieder);
        if (stamm_asb != NULL)
        {
            syntax->geladene = stamm_asb->geladene;
            syntax->auflösung = stamm_asb->auflösung;
        }
        SYN_asb_t* teil_asb = spf_syn_starten(syntax, 0);
        spf_diagnostik_übernehmen(schöpfer->pspeicher, diag, &syntax->diagnostik);
        if (spf_schöpfer_ist_abgebrochen(schöpfer))
        {
            return bau_gescheitert();
        }

        teil_asbs[q] = teil_asb;
        if (stamm_asb == NULL)
        {
            stamm_asb = teil_asb;
        }
    }

    // Erst nach dem Parsen aller Quellen zusammenführen, damit Abonnenten jeden Teil-ASB bis zur Semantik ändern können
    if (stamm_asb != NULL)
    {
        for (g32 q = 1; q < quellen_anzahl; ++q)
        {
            SYN_asb_t* teil_asb = teil_asbs[q];
            if (teil_asb == NULL)
            {
                continue;
            }
            g32 anz = bis_feld_anzahl(teil_asb->anweisungen);
            for (g32 k = 0; k < anz; ++k)
            {
                SYN_knoten_t* anw = bis_feld_zgr_element(teil_asb->anweisungen, k);
                if (anw != NULL)
                {
                    bis_feld_zgr_hinzufügen(schöpfer->pspeicher, &stamm_asb->anweisungen, anw);
                }
            }
        }
    }

    if (stamm_asb != NULL && spf_schöpfer_hat_offene_einspeisungen(schöpfer))
    {
        spf_schöpfer_eingespeiste_quelltexte_verarbeiten(schöpfer, stamm_asb, diag);
    }

    for (g32 i = 0; i < e->programmparameter_anzahl; ++i)
    {
        BIS_text_t meldung = spf_programmparameter_vorgeben(schöpfer, dateiname, &e->programmparameter[i], diag);
        if (meldung.größe > 0)
        {
            bau_melden(e, diag, true);
            return bau_fehler(schöpfer, "%s", meldung.daten);
        }
    }

    if (e->asb_ausgabe != NULL)
    {
        fprintf(e->asb_ausgabe, "Ausgabe des ASB:\n\n");
        syn_asb_ausgeben(schöpfer->fspeicher, stamm_asb, e->asb_ausgabe);
        schöpfer->fspeicher->Zurücksetzen(schöpfer->fspeicher);
    }
    if (spf_diagnostik_hat_abbruchgrund(*diag))
    {
        return bau_abbruch(e, diag);
    }
    if (spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return bau_gescheitert();
    }

    // Semantik, ggf. in mehreren Runden, wenn ein Abonnent Quelltext einspeist (k/workbench.md, 2b).
    // Mit Empfängern bleibt `stamm_asb` für Folge-Runden unberührt; ohne Empfänger wird nichts geklont.
    w32 klonen = spf_schöpfer_hat_empfänger(schöpfer);
    schöpfer->stamm_asb = klonen ? stamm_asb : NULL;
    schöpfer->semantik_quelle = bis_text("");
    SYN_asb_t* asb = NULL;
    SEM_t* semantik = NULL;
    w32 braucht_haupt = !e->bib && !e->nur_objekt && e->dekl == NULL;
    for (;;)
    {
        SEM_zone_t* system = spf_sem_zone(schöpfer->pspeicher, bis_text("system"), NULL);
        sem_system_zone_init(schöpfer->pspeicher, system);
        SEM_zone_t* global = spf_sem_zone(schöpfer->pspeicher, bis_text("global"), system);

        if (klonen)
        {
            // `#wenn` und Konstanten am Stamm-ASB auflösen, bevor die Runde einen frischen Klon bekommt
            sem_vorspann_registrieren(schöpfer, system);
            SEM_t* bed_sem = sem_neu(schöpfer->pspeicher, stamm_asb, system, global);
            bed_sem->schöpfer = schöpfer;
            spf_bedingt_auflösen(schöpfer, bed_sem);
            asb = syn_asb_klonen(schöpfer->pspeicher, stamm_asb);
            semantik = sem_neu(schöpfer->pspeicher, asb, system, global);
            spf_diagnostik_übernehmen(schöpfer->pspeicher, semantik->diagnostik, bed_sem->diagnostik);
            // Schon geladene Module haben ihre `#umgebung` und Ausprägungen hier eingetragen
            semantik->umgebung_plan = bed_sem->umgebung_plan;
            semantik->monomorph_typen_cache = bed_sem->monomorph_typen_cache;
        }
        else
        {
            asb = stamm_asb;
            semantik = sem_neu(schöpfer->pspeicher, asb, system, global);
        }

        sem_starten(schöpfer, semantik, braucht_haupt);

        if (spf_schöpfer_ist_abgebrochen(schöpfer))
        {
            schöpfer->stamm_asb = NULL;
            if (e->SemantikFertig != NULL)
            {
                e->SemantikFertig(e->melden_kontext, semantik, asb);
            }
            return bau_gescheitert();
        }
        if (!spf_schöpfer_hat_offene_einspeisungen(schöpfer))
        {
            break;
        }
        SPF_diagnostik_t* einspeis_diag = spf_diagnostik(schöpfer->pspeicher);
        w32 ok = spf_schöpfer_eingespeiste_quelltexte_verarbeiten(schöpfer, stamm_asb, einspeis_diag);
        if (spf_schöpfer_ist_abgebrochen(schöpfer))
        {
            schöpfer->stamm_asb = NULL;
            if (e->SemantikFertig != NULL)
            {
                e->SemantikFertig(e->melden_kontext, semantik, asb);
            }
            return bau_gescheitert();
        }
        if (!ok || spf_diagnostik_hat_abbruchgrund(*einspeis_diag))
        {
            schöpfer->stamm_asb = NULL;
            spf_diagnostik_übernehmen(schöpfer->pspeicher, diag, einspeis_diag);
            if (e->SemantikFertig != NULL)
            {
                e->SemantikFertig(e->melden_kontext, semantik, asb);
            }
            return bau_abbruch(e, diag);
        }
        // Die nächste Runde baut `system`, `umgebung_plan` und `monomorph_typen_cache` neu auf;
        // die Modul-Zwischenablage wird an Ort und Stelle geleert, damit Zeiger darauf gültig bleiben.
        if (schöpfer->module != NULL)
        {
            spf_modul_speicher_init(schöpfer->pspeicher, schöpfer->module);
            for (n64 i = 0; i < bis_sf_anzahl(&schöpfer->programmparameter); ++i)
            {
                SPF_programmparameter_t* p = bis_sf_element(&schöpfer->programmparameter, i);
                p->gelesen = false;
            }
        }
    }
    schöpfer->stamm_asb = NULL;
    schöpfer->semantik_quelle = bis_text("");
    if (e->SemantikFertig != NULL)
    {
        e->SemantikFertig(e->melden_kontext, semantik, asb);
    }
    spf_erweiterungen_ausführen(schöpfer, semantik);
    spf_diagnostik_übernehmen(schöpfer->pspeicher, diag, semantik->diagnostik);

    if (spf_diagnostik_hat_abbruchgrund(*diag))
    {
        return bau_abbruch(e, diag);
    }
    BIS_text_t vorgabe = spf_programmparameter_vorgaben_prüfen(schöpfer);
    if (vorgabe.größe > 0)
    {
        return bau_fehler(schöpfer, "%s", vorgabe.daten);
    }
    // nur Warnungen: ausgeben und weitermachen
    if (spf_diagnostik_hat_meldungen(*diag))
    {
        bau_melden(e, diag, true);
    }
    if (spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return bau_gescheitert();
    }

    // Erstellungszeit-Ausführung (#!)
    n64 übersprungen = 0;
    SPF_comptime_optionen_t ct_opt = {
        .max_schritte = SPF_COMPTIME_STANDARD_FUEL,
        .ausgabe = e->programm_ausgabe,
        .fremd = e->nur_prüfen ? NULL : e->fremd,
        .werkbank = e->nur_prüfen ? NULL : e->werkbank,
        .übersprungen = &übersprungen,
    };
    if (!spf_comptime_ausführen(schöpfer->pspeicher, schöpfer, asb, semantik, ct_opt))
    {
        bau_melden(e, semantik->diagnostik, false);
        return bau_gescheitert();
    }
    if (übersprungen > 0)
    {
        bau_melden(e, semantik->diagnostik, false);
        // Ohne den Wert würde der Ausdruck erst zur Laufzeit gerechnet
        if (!e->nur_prüfen)
        {
            return bau_fehler(schöpfer, "Zum Bauen oder Ausführen fehlt der Wert eines »#!«; "
                "ohne »--ohne-fremd« wird es ausgewertet.");
        }
    }
    if (spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return bau_gescheitert();
    }

    // AST -> typisierte SSA-IR
    SPF_senker_t* senker = spf_senker_erstellen(schöpfer->pspeicher);
    spf_senker_init(schöpfer->pspeicher, senker, schöpfer, asb, semantik);
    senker->sicherheits_modus = (SPF_sicherheits_modus_e)schöpfer->sicherheits_modus;

    SPF_ir_modul_t* modul = spf_senker_ausführen(senker);
    // Vor der Optimierung: das Einbetten verschiebt Aufrufe in andere Routinen
    spf_senker_selbst_prüfen(senker, bis_text((char*)start));
    if (modul != NULL)
    {
        SPF_ir_routine_t* start_r = spf_ir_routine_suchen(modul, bis_text((char*)start));
        spf_senker_code_prüfen(senker, start_r != NULL ? start_r->id : modul->haupt_routine_id);
    }
    // Fehler des Senkers (z. B. noch nicht umgesetzte Konstrukte) beenden den Lauf, bevor die IR verwendet wird
    if (spf_diagnostik_hat_fehler(*senker->diagnostik))
    {
        return bau_abbruch(e, senker->diagnostik);
    }

    // SSA-IR-Optimierungspipeline (gekoppelt an den Sicherheitsmodus, überschreibbar)
    SPF_opt_stufe_e opt_stufe = e->inspektion ? SPF_OPT_STUFE_O0 : e->opt >= 0
        ? (SPF_opt_stufe_e)e->opt
        : spf_opt_stufe_von_modus(senker->sicherheits_modus);
    if (modul != NULL)
    {
        modul->inspektion = e->inspektion;
        if (!bau_durchlaufen(schöpfer, e, durchläufe, modul, start, SSS_VOR_OPTIMIERUNG))
        {
            return bau_gescheitert();
        }
    }
    if (modul != NULL && e->profil != NULL && !e->nur_prüfen)
    {
        spf_ir_profil_vorbereiten(schöpfer->pspeicher, modul);
    }
    if (modul == NULL || !spf_opt_modul_ausführen(schöpfer->pspeicher, schöpfer, modul, opt_stufe, diag, NULL))
    {
        return bau_abbruch(e, diag);
    }
    if (!bau_durchlaufen(schöpfer, e, durchläufe, modul, start, SSS_NACH_OPTIMIERUNG))
    {
        return bau_gescheitert();
    }
    if (e->ir_ausgabe != NULL)
    {
        fprintf(e->ir_ausgabe, "--- SSA-IR ---\n");
        spf_ir_modul_ausgeben(modul, e->ir_ausgabe);
    }
    if (spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return bau_gescheitert();
    }

    if (backend.liefert != BAU_LIEFERT_LAUF)
    {
        return bau_datei(schöpfer, e, &backend, semantik, modul, diag, dateiname, start);
    }
    if (e->bib)
    {
        return bau_fehler(schöpfer, "--bib erfordert --backend x64.");
    }

    SPF_bau_ergebnis_t erg = { .dateiname = dateiname, .start = start };
    if (e->dekl != NULL)
    {
        SPF_bau_ergebnis_t fehler;
        if (!bau_dekl_schreiben(schöpfer, e, semantik, diag, &fehler))
        {
            return fehler;
        }
        erg.art = SPF_BAU_DEKL;
        erg.dekl_geschrieben = true;
        return erg;
    }

    // IR-Verifier & Bytecode-Übersetzung über SPF_backend_t
    spf_schöpfer_phase(schöpfer, SPF_EREIGNIS_ART_BACKEND_BEGONNEN, dateiname);
    erg.artefakt = spf_vm_backend().Übersetzen(schöpfer->pspeicher, modul, diag);
    erg.senker = e->inspektion ? senker : NULL;
    if (erg.artefakt != NULL)
    {
        bau_routinen_übersetzt(schöpfer, modul, 0);
    }
    spf_schöpfer_phase(schöpfer, SPF_EREIGNIS_ART_BACKEND_BEENDET, dateiname);
    if (erg.artefakt == NULL)
    {
        return bau_abbruch(e, diag);
    }
    if (e->nur_prüfen)
    {
        erg.art = SPF_BAU_GEPRÜFT;
        return erg;
    }

    SPF_ir_routine_t* start_r = spf_ir_routine_suchen(modul, bis_text((char*)start));
    g32 start_id = start_r != NULL ? start_r->id : modul->haupt_routine_id;
    // Vor den fremden Routinen prüfen: die Fadenbibliothek ruft selbst fremden Code
    if (!bis_bs_hat_fäden() && spf_ir_fäden_erreichbar(schöpfer->pspeicher, modul, start_id))
    {
        return bau_fehler(schöpfer,
            "Das Programm startet Fäden. Fäden gibt es auf dieser Plattform (WebAssembly) nicht.");
    }
    SPF_ir_routine_t* fremd = spf_ir_fremd_ausdrücklich_erreichbar(schöpfer->pspeicher, modul, start_id);
    SPF_ir_routine_t* fehlend = fremd != NULL
        ? spf_ir_fremd_fehlend(schöpfer->pspeicher, modul, start_id, spf_fremd_vorhanden)
        : NULL;
    if (fehlend != NULL)
    {
        return bau_fehler(schöpfer,
            "Die fremde Routine »%.*s« ist von '%s' aus erreichbar, aber es gibt sie "
            "auf dieser Plattform (WebAssembly) nicht.",
            (int)fehlend->fremd_symbol.größe, fehlend->fremd_symbol.daten, start);
    }
    if (fremd != NULL && !spf_schöpfer_ziel_ist_host(schöpfer))
    {
        return bau_fehler(schöpfer,
            "Die fremde Routine »%.*s« ist erreichbar, aber das Ziel (--ziel %s) weicht vom Host (%s) ab. "
            "In der VM laufen fremde Aufrufe nur für den Host.",
            (int)fremd->fremd_symbol.größe, fremd->fremd_symbol.daten,
            spf_schöpfer_ziel_name(schöpfer), spf_schöpfer_host_name());
    }
    if (fremd != NULL && e->fremd == NULL)
    {
        return bau_fehler(schöpfer,
            "Die fremde Routine »%.*s« ist von '%s' aus erreichbar, aber »--ohne-fremd« verbietet fremden Code.",
            (int)fremd->fremd_symbol.größe, fremd->fremd_symbol.daten, start);
    }
    erg.art = SPF_BAU_BEREIT;
    return erg;
}

SPF_bau_ergebnis_t
spf_bau_übersetzen_quellen(
    SPF_schöpfer_t* schöpfer,
    const SPF_bau_einstellungen_t* e,
    const SPF_bau_quelle_t* quellen,
    g32 quellen_anzahl)
{
#ifndef __wasm__
    // Neben einem Hauptprogramm, das nur im Speicher steht, gibt es keinen Ordner
    if (quellen != NULL && quellen_anzahl > 0 && quellen[0].inhalt == NULL)
    {
        schöpfer->einfügen_haupt = quellen[0].name;
    }
#endif
    SPF_bau_ergebnis_t erg = bau_übersetzen_quellen(schöpfer, e, quellen, quellen_anzahl);

    // Auch nach Fehlern: Die Meldungen zeigen in diese Dateien
    SPF_diagnostik_t* diag = spf_diagnostik(schöpfer->pspeicher);
    spf_einfügungen_ablegen(schöpfer, erg.art != SPF_BAU_FEHLER, diag);
    for (g32 i = 0; e->Melden != NULL && i < bis_feld_anzahl(diag->meldungen); ++i)
    {
        e->Melden(e->melden_kontext, bis_feld_zgr_element(diag->meldungen, i));
    }
    return erg;
}

SPF_backend_ergebnis_t
spf_bau_ausführen(
    SPF_schöpfer_t* schöpfer,
    const SPF_bau_einstellungen_t* e,
    const SPF_bau_ergebnis_t* ergebnis,
    w32 beende_prozess)
{
    SPF_backend_ergebnis_t erg = {0};
    BIS_text_t start = bis_text((char*)ergebnis->start);
    if (spf_schöpfer_ausführung_begonnen(schöpfer, ergebnis->dateiname, start) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
        spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return erg;
    }
    // Ein Programm läuft so lange, wie es will; Grenzen gelten nur für `#!`, LSP und REPL
    SPF_backend_optionen_t vm_opt = {
        .max_schritte = SPF_VM_OHNE_SCHRITTGRENZE,
        .ausgabe = e->programm_ausgabe,
        .fremd = e->fremd,
        .werkbank = e->werkbank,
        .beende_prozess = beende_prozess,
        .argumente = e->argumente,
        .ohne_jit = e->ohne_jit,
        .datenrennen = e->datenrennen,
        .profil = e->profil,
        .anhaltbar = beende_prozess,
        .inspektion = e->zuschauer,
    };
    erg = spf_vm_backend().Ausführen(schöpfer->pspeicher, ergebnis->artefakt, start, vm_opt);
    if (erg.halt == NULL)
    {
        spf_schöpfer_ausführung_beendet(schöpfer, ergebnis->dateiname, start, erg.erfolgreich, erg.rückgabe_ganz);
    }
    return erg;
}

SPF_backend_ergebnis_t
spf_bau_fortsetzen(
    SPF_schöpfer_t* schöpfer,
    const SPF_bau_ergebnis_t* ergebnis,
    struct SPF_vm_halt_t* halt,
    n64 wert)
{
    SPF_backend_ergebnis_t erg = spf_vm_fortsetzen(halt, wert);
    if (erg.halt == NULL)
    {
        spf_schöpfer_ausführung_beendet(
            schöpfer, ergebnis->dateiname, bis_text((char*)ergebnis->start), erg.erfolgreich, erg.rückgabe_ganz);
    }
    return erg;
}
