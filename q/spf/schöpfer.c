#include "spf/schöpfer.h"

#include "spf/erweiterung.h"
#include "spf/lexer.h"
#include "spf/syntax.h"

#include <stdio.h>
#include <string.h>

SPF_schöpfer_t
spf_schöpfer(BIS_speicher_t* pspeicher, BIS_speicher_t* fspeicher, BIS_betriebssystem_t bs)
{
    BIS_intern_t* intern = bis_intern_erstellen(pspeicher);
    bis_intern_init(pspeicher, intern, 256);

    SPF_modul_speicher_t* module = spf_modul_speicher_erstellen(pspeicher);
    spf_modul_speicher_init(pspeicher, module);

    SPF_diagnostik_t* ereignis_diag = spf_diagnostik(pspeicher);

    SPF_schöpfer_t erg = {
        .pspeicher = pspeicher,
        .fspeicher = fspeicher,
        .bs = bs,
        .empfänger = {0},
        .nächste_empfänger_id = 1,
        .ereignis_diagnostik = ereignis_diag,
        .abbruch_angefordert = 0,
        .intern = intern,
        .module = module,
        .eingespeiste_quelltexte = {0},
        .nächste_generiert_id = 1,
        .einspeisung_runden = 0,
        .nächste_glied_id = 0,
        .nächste_knoten_id = 0,
        .pool = NULL,
        .fäden = 1,
        .max_schritte = 0,
        .auflösung_tiefe = 0,
#if defined(_WIN32) || defined(WIN32)
        .ziel_sysv = false,
#else
        .ziel_sysv = true,
#endif
#if defined(__wasm__)
        .ziel_web = true,
#endif
        .datei_leser = NULL,
        .datei_leser_kontext = NULL,
        .erweiterungen = NULL,
        .datei_erweiterungen = spf_datei_erweiterungen(pspeicher),
        .wachsende_quelle = { .daten = "" },
        .einfügen_haupt = { .daten = "" },
    };
    bis_sf_init(&erg.eingefügte);
    bis_sf_init(&erg.eingespeiste_quelltexte);
    bis_sf_init(&erg.programmparameter);

    return erg;
}

static const char*
schöpfer_zielname(w32 sysv, w32 web)
{
    return web ? "web" : sysv ? "sysv" : "win64";
}

const char*
spf_schöpfer_ziel_name(const SPF_schöpfer_t* schöpfer)
{
    return schöpfer_zielname(schöpfer->ziel_sysv, schöpfer->ziel_web);
}

const char*
spf_schöpfer_host_name(void)
{
#if defined(__wasm__)
    return schöpfer_zielname(true, true);
#elif defined(_WIN32) || defined(WIN32)
    return schöpfer_zielname(false, false);
#else
    return schöpfer_zielname(true, false);
#endif
}

w32
spf_schöpfer_ziel_ist_host(const SPF_schöpfer_t* schöpfer)
{
    return strcmp(spf_schöpfer_ziel_name(schöpfer), spf_schöpfer_host_name()) == 0;
}

n64
spf_fortsetzung_prägung(BIS_text_t inhalt)
{
    return bis_tabelle_hash_text(inhalt);
}

w32
spf_schöpfer_schon_gelaufen(const SPF_schöpfer_t* schöpfer, const SPF_modul_t* modul, const SPF_stelle_t* stelle)
{
    const SPF_fortsetzung_t* f = schöpfer != NULL ? schöpfer->fortsetzung : NULL;
    if (f == NULL)
    {
        return false;
    }
    if (modul != NULL)
    {
        const n64* prägung = (const n64*)bis_tabelle_suchen(f->module, modul->schlüssel);
        return prägung != NULL && *prägung == modul->prägung;
    }
    stelle = spf_stelle_ursprung(stelle);
    if (bis_text_ist_gleich(spf_stelle_datei(stelle), f->quelle))
    {
        return stelle->versatz < f->bis;
    }
    const n64* prägung = (const n64*)bis_tabelle_suchen(f->geladene, spf_stelle_datei(stelle));
    return prägung != NULL && *prägung == spf_fortsetzung_prägung(spf_stelle_text(stelle));
}

void
spf_schöpfer_pool_setzen(SPF_schöpfer_t* schöpfer, BIS_pool_t* pool)
{
    if (schöpfer == NULL)
    {
        return;
    }

    schöpfer->pool = pool;
    schöpfer->fäden = bis_pool_fäden_anzahl(pool);
}

void
spf_schöpfer_datei_leser_setzen(SPF_schöpfer_t* schöpfer, SPF_datei_leser_fn leser, void* kontext)
{
    if (schöpfer == NULL)
    {
        return;
    }

    schöpfer->datei_leser = leser;
    schöpfer->datei_leser_kontext = kontext;
}

w32
spf_schöpfer_datei_einlesen(
    SPF_schöpfer_t* schöpfer,
    BIS_speicher_t* speicher,
    BIS_text_t dateiname,
    BIS_datei_t* erg)
{
    if (schöpfer == NULL || speicher == NULL || erg == NULL)
    {
        return false;
    }

    if (schöpfer->datei_leser != NULL)
    {
        if (schöpfer->datei_leser(speicher, dateiname, erg, schöpfer->datei_leser_kontext))
        {
            return true;
        }
    }

    w32 gelesen = bis_speicher_datei_einlesen(speicher, &schöpfer->bs, dateiname, erg);
    spf_schöpfer_datei_merken(schöpfer, dateiname, gelesen ? SPF_GELESEN_INHALT : SPF_GELESEN_FEHLT, erg->inhalt);
    return gelesen;
}

void
spf_schöpfer_datei_merken(SPF_schöpfer_t* schöpfer, BIS_text_t pfad, SPF_gelesen_e art, BIS_text_t inhalt)
{
    if (schöpfer->gelesene == NULL)
    {
        return;
    }
    SPF_gelesene_datei_t neu = { .art = art, .prägung = art == SPF_GELESEN_INHALT ? spf_fortsetzung_prägung(inhalt) : 0 };
    for (n64 i = 0; i < bis_sf_anzahl(schöpfer->gelesene); ++i)
    {
        const SPF_gelesene_datei_t* alt = bis_sf_element(schöpfer->gelesene, i);
        if (alt->art == neu.art && alt->prägung == neu.prägung && bis_text_ist_gleich(alt->pfad, pfad))
        {
            return;
        }
    }
    char* kopie = (char*)schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, pfad.größe + 1);
    if (pfad.größe > 0)
    {
        memcpy(kopie, pfad.daten, (size_t)pfad.größe);
    }
    kopie[pfad.größe] = '\0';
    neu.pfad = bis_text(kopie);
    bis_sf_hinzufügen(schöpfer->pspeicher, schöpfer->gelesene, neu);
}

w32
spf_gelesene_dateien_unverändert(BIS_betriebssystem_t* bs, SPF_gelesene_dateien_t* dateien)
{
    for (n64 i = 0; i < bis_sf_anzahl(dateien); ++i)
    {
        const SPF_gelesene_datei_t* d = bis_sf_element(dateien, i);
        if (d->art != SPF_GELESEN_INHALT)
        {
            if (bis_bs_datei_existiert(bs, d->pfad) != (d->art == SPF_GELESEN_VORHANDEN))
            {
                return false;
            }
            continue;
        }
        BIS_datei_t datei = {0};
        if (!bs->DateiEinlesen(d->pfad, &datei))
        {
            return false;
        }
        w32 gleich = spf_fortsetzung_prägung(datei.inhalt) == d->prägung;
        bis_bs_datei_freigeben(bs, &datei);
        if (!gleich)
        {
            return false;
        }
    }
    return true;
}

void
spf_schöpfer_abbruch_anfordern(SPF_schöpfer_t* schöpfer)
{
    if (schöpfer == NULL)
    {
        return;
    }

    __atomic_store_n(&schöpfer->abbruch_angefordert, 1, __ATOMIC_RELEASE);
}

w32
spf_schöpfer_ist_abgebrochen(const SPF_schöpfer_t* schöpfer)
{
    if (schöpfer == NULL)
    {
        return false;
    }

    return __atomic_load_n(&schöpfer->abbruch_angefordert, __ATOMIC_ACQUIRE) != 0;
}

void
spf_schöpfer_abbruch_zurücksetzen(SPF_schöpfer_t* schöpfer)
{
    if (schöpfer == NULL)
    {
        return;
    }

    __atomic_store_n(&schöpfer->abbruch_angefordert, 0, __ATOMIC_RELEASE);
}

n32
spf_ereignis_empfänger_abo(
    BIS_speicher_t* speicher,
    SPF_schöpfer_t* schöpfer,
    SPF_ereignis_empfänger_t* empfänger)
{
    if (speicher == NULL || schöpfer == NULL || empfänger == NULL)
    {
        return 0;
    }

    // ADR 0004: NULL-Callback als Warnung diagnostizieren statt still zu ignorieren
    if (empfänger->EreignisVerarbeiten == NULL)
    {
        if (schöpfer->ereignis_diagnostik != NULL)
        {
            spf_diagnostik_melden_warnung(
                schöpfer->pspeicher,
                schöpfer->ereignis_diagnostik,
                spf_spanne(),
                bis_text("Ereignis-Empfänger ohne Callback (NULL) wurde nicht registriert."),
                SPF_FEHLER_KENNUNG_EREIGNIS_WARNUNG);
        }
        return 0;
    }

    n32 id = schöpfer->nächste_empfänger_id;
    if (id == 0)
    {
        id = 1;
    }
    schöpfer->nächste_empfänger_id = id + 1;
    empfänger->id = id;

    bis_kette_element_hinzufügen(speicher, &schöpfer->empfänger, empfänger);
    return id;
}

w32
spf_ereignis_empfänger_abmelden(SPF_schöpfer_t* schöpfer, n32 id)
{
    if (schöpfer == NULL || id == 0)
    {
        return false;
    }

    BIS_kette_eintrag_t* element = schöpfer->empfänger.stamm;
    while (element != NULL)
    {
        SPF_ereignis_empfänger_t* empfänger = (SPF_ereignis_empfänger_t*)element->daten;
        if (empfänger != NULL && empfänger->id == id)
        {
            if (element->vorgänger != NULL)
            {
                element->vorgänger->nachfolger = element->nachfolger;
            }
            else
            {
                schöpfer->empfänger.stamm = element->nachfolger;
            }

            if (element->nachfolger != NULL)
            {
                element->nachfolger->vorgänger = element->vorgänger;
            }
            else
            {
                schöpfer->empfänger.ende = element->vorgänger;
            }

            if (schöpfer->empfänger.anzahl_elemente > 0)
            {
                schöpfer->empfänger.anzahl_elemente -= 1;
            }
            return true;
        }
        element = element->nachfolger;
    }

    return false;
}

static SPF_ereignis_antwort_e schöpfer_empfänger_rufen(SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ereignis);

SPF_ereignis_antwort_e
spf_schöpfer_alle_benachrichtigen(SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ereignis)
{
    if (schöpfer == NULL || ereignis == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }

    if (schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    // Die Zeit in den Empfängern gehört nicht zum Bau (spf_schöpfer_zeit_ns)
    n64 anfang = bis_bs_zeit_ns(NULL);
    if (ereignis->zeitstempel_ns == 0)
    {
        ereignis->zeitstempel_ns = anfang - schöpfer->empfänger_ns;
    }
    SPF_ereignis_antwort_e antwort = schöpfer_empfänger_rufen(schöpfer, ereignis);
    schöpfer->empfänger_ns += bis_bs_zeit_ns(NULL) - anfang;
    return antwort;
}

static SPF_ereignis_antwort_e
schöpfer_empfänger_rufen(SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ereignis)
{
    BIS_kette_eintrag_t* element = schöpfer->empfänger.stamm;
    while (element != NULL)
    {
        // Nachfolger vor dem Aufruf merken, falls ein Hook sich selbst abmeldet
        BIS_kette_eintrag_t* nächstes = element->nachfolger;
        SPF_ereignis_empfänger_t* empfänger = (SPF_ereignis_empfänger_t*)element->daten;

        if (empfänger != NULL)
        {
            if (empfänger->EreignisVerarbeiten == NULL)
            {
                if (schöpfer->ereignis_diagnostik != NULL)
                {
                    spf_diagnostik_melden_warnung(
                        schöpfer->pspeicher,
                        schöpfer->ereignis_diagnostik,
                        spf_spanne(),
                        bis_text("Ereignis-Empfänger besitzt keinen gültigen Callback (NULL)."),
                        SPF_FEHLER_KENNUNG_EREIGNIS_WARNUNG);
                }
            }
            else
            {
                SPF_ereignis_antwort_e antwort = empfänger->EreignisVerarbeiten(
                    schöpfer->pspeicher,
                    schöpfer,
                    ereignis,
                    empfänger->kontext);

                if (antwort == SPF_EREIGNIS_ANTWORT_ABBRECHEN)
                {
                    spf_schöpfer_abbruch_anfordern(schöpfer);
                    return SPF_EREIGNIS_ANTWORT_ABBRECHEN;
                }
                if (antwort == SPF_EREIGNIS_ANTWORT_VERBRAUCHT)
                {
                    return SPF_EREIGNIS_ANTWORT_VERBRAUCHT;
                }
            }
        }

        element = nächstes;
    }

    return SPF_EREIGNIS_ANTWORT_WEITER;
}

SPF_ereignis_antwort_e
spf_ereignis_puffer_ausliefern(SPF_schöpfer_t* schöpfer, SPF_ereignis_puffer_t* puffer)
{
    if (schöpfer == NULL || puffer == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }

    n64 anzahl = bis_sf_anzahl(&puffer->ereignisse);
    for (n64 i = 0; i < anzahl; ++i)
    {
        SPF_ereignis_t* ev = bis_sf_element(&puffer->ereignisse, i);
        SPF_ereignis_antwort_e antwort = spf_schöpfer_alle_benachrichtigen(schöpfer, ev);
        if (antwort == SPF_EREIGNIS_ANTWORT_ABBRECHEN || spf_schöpfer_ist_abgebrochen(schöpfer))
        {
            return SPF_EREIGNIS_ANTWORT_ABBRECHEN;
        }
    }

    return SPF_EREIGNIS_ANTWORT_WEITER;
}

w32
spf_schöpfer_quelltext_einspeisen(SPF_schöpfer_t* schöpfer, BIS_text_t name, BIS_text_t quelltext)
{
    if (schöpfer == NULL || schöpfer->pspeicher == NULL || quelltext.daten == NULL || quelltext.größe <= 0)
    {
        return false;
    }

    BIS_text_t end_name = name;
    if (end_name.daten == NULL || end_name.größe <= 0)
    {
        char namenspuffer[64];
        int geschrieben = snprintf(
            namenspuffer,
            sizeof(namenspuffer),
            "<generiert:%d>",
            (int)schöpfer->nächste_generiert_id);
        schöpfer->nächste_generiert_id += 1;

        char* name_kopie = (char*)schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, (g64)geschrieben + 1);
        if (name_kopie == NULL)
        {
            return false;
        }
        memcpy(name_kopie, namenspuffer, (size_t)geschrieben + 1);
        end_name = bis_text(name_kopie);
    }
    else
    {
        char* name_kopie = (char*)schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, (g64)end_name.größe + 1);
        if (name_kopie == NULL)
        {
            return false;
        }
        memcpy(name_kopie, end_name.daten, (size_t)end_name.größe);
        name_kopie[end_name.größe] = '\0';
        end_name = bis_text(name_kopie);
    }

    char* quell_kopie = (char*)schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, (g64)quelltext.größe + 1);
    if (quell_kopie == NULL)
    {
        return false;
    }
    memcpy(quell_kopie, quelltext.daten, (size_t)quelltext.größe);
    quell_kopie[quelltext.größe] = '\0';

    BIS_text_t gespeicherter_text = {
        .daten = quell_kopie,
        .größe = quelltext.größe,
        .länge = 0,
    };
    gespeicherter_text.länge = bis_text_länge(gespeicherter_text);

    SPF_eingespeister_quelltext_t eintrag = {
        .name = end_name,
        .quelltext = gespeicherter_text,
        .verarbeitet = false,
    };

    bis_sf_hinzufügen(schöpfer->pspeicher, &schöpfer->eingespeiste_quelltexte, eintrag);
    return true;
}

w32
spf_schöpfer_hat_offene_einspeisungen(const SPF_schöpfer_t* schöpfer)
{
    if (schöpfer == NULL)
    {
        return false;
    }

    n64 anzahl = bis_sf_anzahl(&schöpfer->eingespeiste_quelltexte);
    for (n64 i = 0; i < anzahl; ++i)
    {
        const SPF_eingespeister_quelltext_t* e = bis_sf_element(&schöpfer->eingespeiste_quelltexte, i);
        if (e != NULL && !e->verarbeitet)
        {
            return true;
        }
    }

    return false;
}

w32
spf_schöpfer_eingespeiste_quelltexte_verarbeiten(
    SPF_schöpfer_t* schöpfer,
    SYN_asb_t* ziel_asb,
    SPF_diagnostik_t* diagnostik)
{
    if (schöpfer == NULL || ziel_asb == NULL)
    {
        return false;
    }

    while (spf_schöpfer_hat_offene_einspeisungen(schöpfer))
    {
        if (spf_schöpfer_ist_abgebrochen(schöpfer))
        {
            return false;
        }

        if (schöpfer->einspeisung_runden >= SPF_MAX_EINSPEISUNG_RUNDEN)
        {
            if (diagnostik != NULL)
            {
                SPF_fehler_t* f = spf_fehler(
                    schöpfer->pspeicher,
                    bis_text("Maximale Rundenanzahl (64) für dynamische Quelltext-Einspeisung überschritten."),
                    SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT);
                spf_diagnostik_melden_fehler(schöpfer->pspeicher, diagnostik, spf_spanne(), f);
            }
            return false;
        }

        schöpfer->einspeisung_runden += 1;
        g32 runde = schöpfer->einspeisung_runden;

        n64 aktueller_stand = bis_sf_anzahl(&schöpfer->eingespeiste_quelltexte);
        for (n64 i = 0; i < aktueller_stand; ++i)
        {
            SPF_eingespeister_quelltext_t* eintrag = bis_sf_element(&schöpfer->eingespeiste_quelltexte, i);
            if (eintrag == NULL || eintrag->verarbeitet)
            {
                continue;
            }
            eintrag->verarbeitet = true;

            if (schöpfer->empfänger.stamm != NULL)
            {
                SPF_ereignis_t* ev = spf_ereignis_quelltext_eingespeist(
                    schöpfer->fspeicher, eintrag->name, eintrag->quelltext, runde);
                if (ev != NULL)
                {
                    ev->diagnostik = diagnostik;
                    if (spf_schöpfer_alle_benachrichtigen(schöpfer, ev) == SPF_EREIGNIS_ANTWORT_ABBRECHEN)
                    {
                        return false;
                    }
                }
            }

            SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, eintrag->name, eintrag->quelltext);
            BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
            if (diagnostik != NULL)
            {
                spf_diagnostik_übernehmen(schöpfer->pspeicher, diagnostik, &lexer->diagnostik);
            }

            if (spf_schöpfer_ist_abgebrochen(schöpfer))
            {
                return false;
            }

            SPF_syntax_t* syntax = spf_syntax(schöpfer, eintrag->name, glieder);
            syntax->geladene = ziel_asb->geladene;
            syntax->auflösung = ziel_asb->auflösung;
            SYN_asb_t* zusatz_asb = spf_syn_starten(syntax, 0);
            if (diagnostik != NULL)
            {
                spf_diagnostik_übernehmen(schöpfer->pspeicher, diagnostik, &syntax->diagnostik);
            }

            if (zusatz_asb != NULL)
            {
                if (ziel_asb->auflösung == NULL && zusatz_asb->auflösung != NULL)
                {
                    ziel_asb->auflösung = zusatz_asb->auflösung;
                }
                g32 anz = bis_feld_anzahl(zusatz_asb->anweisungen);
                for (g32 k = 0; k < anz; ++k)
                {
                    SYN_knoten_t* anw = (SYN_knoten_t*)bis_feld_zgr_element(zusatz_asb->anweisungen, k);
                    if (anw != NULL)
                    {
                        bis_feld_zgr_hinzufügen(schöpfer->pspeicher, &ziel_asb->anweisungen, anw);
                        if (schöpfer->stamm_asb != NULL && ziel_asb != schöpfer->stamm_asb)
                        {
                            bis_feld_zgr_hinzufügen(
                                schöpfer->pspeicher, &schöpfer->stamm_asb->anweisungen,
                                syn_knoten_klonen(schöpfer->pspeicher, anw));
                        }
                    }
                }
            }
            schöpfer->semantik_quelle = eintrag->name;
        }
    }

    return true;
}

SPF_ereignis_antwort_e
spf_schöpfer_lexen_begonnen(SPF_schöpfer_t* schöpfer, BIS_text_t quelle)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_lex_analyse_begonnen(schöpfer->fspeicher, quelle);
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_lexen_beendet(SPF_schöpfer_t* schöpfer, BIS_text_t quelle)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_lex_analyse_beendet(schöpfer->fspeicher, quelle);
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_glied_erstellt(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, SPF_glied_t* glied)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_glied_erstellt(schöpfer->fspeicher, quelle, glied);
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_syntax_analyse_begonnen(SPF_schöpfer_t* schöpfer, BIS_text_t quelle)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_syntax_analyse_begonnen(schöpfer->fspeicher, quelle);
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_syntax_analyse_beendet(
    SPF_schöpfer_t* schöpfer,
    BIS_text_t quelle,
    SYN_asb_t* asb,
    SPF_diagnostik_t* diagnostik)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_syntax_analyse_beendet(schöpfer->fspeicher, quelle, asb);
    if (ereignis != NULL)
    {
        ereignis->diagnostik = diagnostik;
    }
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_syntax_knoten_erstellt(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, SYN_knoten_t* knoten)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_syntax_knoten_erstellt(schöpfer->fspeicher, quelle, knoten);
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_semantik_begonnen(
    SPF_schöpfer_t* schöpfer,
    BIS_text_t quelle,
    struct SEM_t* semantik,
    SYN_asb_t* asb,
    SPF_diagnostik_t* diagnostik)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_semantik_analyse_begonnen(schöpfer->fspeicher, quelle, semantik, asb);
    if (ereignis != NULL)
    {
        ereignis->diagnostik = diagnostik;
    }
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_semantik_beendet(
    SPF_schöpfer_t* schöpfer,
    BIS_text_t quelle,
    struct SEM_t* semantik,
    SYN_asb_t* asb,
    SPF_diagnostik_t* diagnostik)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_semantik_analyse_beendet(schöpfer->fspeicher, quelle, semantik, asb);
    if (ereignis != NULL)
    {
        ereignis->diagnostik = diagnostik;
    }
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_comptime_begonnen(
    SPF_schöpfer_t* schöpfer,
    BIS_text_t quelle,
    SYN_asb_t* asb,
    struct SEM_t* semantik,
    SPF_diagnostik_t* diagnostik)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_comptime_begonnen(schöpfer->fspeicher, quelle, asb, semantik);
    if (ereignis != NULL)
    {
        ereignis->diagnostik = diagnostik;
    }
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_comptime_beendet(
    SPF_schöpfer_t* schöpfer,
    BIS_text_t quelle,
    SYN_asb_t* asb,
    struct SEM_t* semantik,
    w32 erfolgreich,
    SPF_diagnostik_t* diagnostik)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_comptime_beendet(schöpfer->fspeicher, quelle, asb, semantik, erfolgreich);
    if (ereignis != NULL)
    {
        ereignis->diagnostik = diagnostik;
    }
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_ir_generierung_begonnen(
    SPF_schöpfer_t* schöpfer,
    BIS_text_t quelle,
    struct SPF_ir_modul_t* modul,
    SPF_diagnostik_t* diagnostik)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_ir_generierung_begonnen(schöpfer->fspeicher, quelle, modul);
    if (ereignis != NULL)
    {
        ereignis->diagnostik = diagnostik;
    }
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_ir_generierung_beendet(
    SPF_schöpfer_t* schöpfer,
    BIS_text_t quelle,
    struct SPF_ir_modul_t* modul,
    SPF_diagnostik_t* diagnostik)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_ir_generierung_beendet(schöpfer->fspeicher, quelle, modul);
    if (ereignis != NULL)
    {
        ereignis->diagnostik = diagnostik;
    }
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_phase(SPF_schöpfer_t* schöpfer, n32 art, BIS_text_t quelle)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_erstellen(schöpfer->fspeicher);
    if (ereignis == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    spf_ereignis_init(ereignis, art, quelle);
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_ir_optimierung_begonnen(
    SPF_schöpfer_t* schöpfer,
    BIS_text_t quelle,
    struct SPF_ir_modul_t* modul,
    BIS_text_t pass_name,
    SPF_diagnostik_t* diagnostik)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_ir_optimierung_begonnen(schöpfer->fspeicher, quelle, modul, pass_name);
    if (ereignis != NULL)
    {
        ereignis->diagnostik = diagnostik;
    }
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_ir_optimierung_beendet(
    SPF_schöpfer_t* schöpfer,
    BIS_text_t quelle,
    struct SPF_ir_modul_t* modul,
    BIS_text_t pass_name,
    SPF_diagnostik_t* diagnostik)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_ir_optimierung_beendet(schöpfer->fspeicher, quelle, modul, pass_name);
    if (ereignis != NULL)
    {
        ereignis->diagnostik = diagnostik;
    }
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_ausführung_begonnen(
    SPF_schöpfer_t* schöpfer,
    BIS_text_t quelle,
    BIS_text_t routine_name)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_ausführung_begonnen(schöpfer->fspeicher, quelle, routine_name);
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_ausführung_beendet(
    SPF_schöpfer_t* schöpfer,
    BIS_text_t quelle,
    BIS_text_t routine_name,
    w32 erfolgreich,
    g64 rückgabe_ganz)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_ausführung_beendet(
        schöpfer->fspeicher, quelle, routine_name, erfolgreich, rückgabe_ganz);
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

n64
spf_schöpfer_zeit_ns(const SPF_schöpfer_t* schöpfer)
{
    n64 jetzt = bis_bs_zeit_ns(NULL);
    return schöpfer != NULL ? jetzt - schöpfer->empfänger_ns : jetzt;
}

w32
spf_schöpfer_hat_empfänger(const SPF_schöpfer_t* schöpfer)
{
    return schöpfer != NULL && schöpfer->empfänger.stamm != NULL;
}

SPF_ereignis_antwort_e
spf_schöpfer_ereignis_melden(SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ereignis)
{
    if (!spf_schöpfer_hat_empfänger(schöpfer) || ereignis == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    return spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_modul_geladen(
    SPF_schöpfer_t* schöpfer, BIS_text_t name, BIS_text_t pfad, BIS_text_t verursacher, w32 importiert)
{
    SPF_ereignis_t ereignis = {
        .art = SPF_EREIGNIS_ART_MODUL_GELADEN,
        .quelle = name,
        .modul = { .pfad = pfad, .verursacher = verursacher, .importiert = importiert },
    };
    return spf_schöpfer_ereignis_melden(schöpfer, &ereignis);
}

SPF_ereignis_antwort_e
spf_schöpfer_diagnose_melden(
    SPF_schöpfer_t* schöpfer,
    SPF_diagnostik_t* diagnostik,
    SPF_meldung_t* meldung)
{
    if (meldung == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }

    if (schöpfer != NULL && schöpfer->empfänger.stamm != NULL)
    {
        BIS_text_t quelle = spf_stelle_datei(&meldung->spanne.von).daten != NULL
            ? spf_stelle_datei(&meldung->spanne.von)
            : bis_text("");
        SPF_ereignis_t* ev = spf_ereignis_diagnose_gemeldet(schöpfer->fspeicher, quelle, meldung);
        if (ev != NULL)
        {
            ev->diagnostik = diagnostik;
            SPF_ereignis_antwort_e antwort = spf_schöpfer_alle_benachrichtigen(schöpfer, ev);
            if (antwort == SPF_EREIGNIS_ANTWORT_VERBRAUCHT || antwort == SPF_EREIGNIS_ANTWORT_ABBRECHEN)
            {
                return antwort;
            }
        }
    }

    if (schöpfer != NULL && diagnostik != NULL)
    {
        spf_diagnostik_melden(schöpfer->pspeicher, diagnostik, meldung);
    }

    return SPF_EREIGNIS_ANTWORT_WEITER;
}
