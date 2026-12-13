#include "spf/werkbank.h"

#include "bis/pool.h"
#include "spf/bau.h"
#include "spf/fehler.h"
#include "spf/opt.h"
#include "spf/quelle.h"
#include "spf/schöpfer.h"
#include "spf/vm_fremd.h"

#include <string.h>

// Felder der Einstellungen; die Nummern vergibt std/ersteller.sss
enum
{
    WB_TEXT_START,
    WB_TEXT_AUSGABE,
    WB_TEXT_DEKL,
    WB_TEXT_ARBEITSVERZEICHNIS,
    WB_TEXT_ANZAHL,
};

enum
{
    WB_ZAHL_BACKEND,
    WB_ZAHL_ZIEL,
    WB_ZAHL_MODUS,
    WB_ZAHL_OPT,
    WB_ZAHL_FÄDEN,
    WB_ZAHL_NUR_OBJEKT,
    WB_ZAHL_BIB,
    WB_ZAHL_OHNE_FREMD,
    WB_ZAHL_OHNE_SW,
    WB_ZAHL_NUR_PRÜFEN,
    WB_ZAHL_ASB,
    WB_ZAHL_IR,
    WB_ZAHL_ANZAHL,
};

// Ereignisarten, wie std/ersteller.sss sie liest
enum
{
    WB_EREIGNIS_PHASE_BEGONNEN,
    WB_EREIGNIS_PHASE_BEENDET,
    WB_EREIGNIS_DIAGNOSE,
    WB_EREIGNIS_FERTIG,
};

// Reihenfolge wie `Phase` in std/ersteller.sss
enum
{
    WB_PHASE_LEXEN,
    WB_PHASE_PARSEN,
    WB_PHASE_SEMANTIK,
    WB_PHASE_ERSTELLUNGSZEIT,
    WB_PHASE_IR,
    WB_PHASE_OPTIMIERUNG,
    WB_PHASE_AUSFÜHRUNG,
    WB_PHASE_BACKEND,
    WB_PHASE_LINKEN,
};

// Wie `Antwort` in std/ersteller.sss
enum
{
    WB_ANTWORT_WEITER,
    WB_ANTWORT_VERBRAUCHT,
    WB_ANTWORT_ABBRECHEN,
};

#define WB_ZAHL_FELDER 7

typedef struct
{
    g64 zahl[WB_ZAHL_FELDER]; // wie die Felder von »WerkbankEreignisZahl«; zahl[0] ist die Art
    BIS_text_t datei;
    BIS_text_t text; // Meldung bzw. Ausgabepfad
} wb_ereignis_t;

typedef struct
{
    n64 routine;
    n64 zustand;
} wb_abo_t;

struct SPF_werkbank_t
{
    SPF_werkbank_dienst_t* dienst;
    n64 kennung;
    BIS_speicher_t speicher; // Name, Dateien, Abos und Einstellungen
    BIS_text_t name;
    BIS_text_t texte[WB_TEXT_ANZAHL];
    g64 zahlen[WB_ZAHL_ANZAHL];
    BIS_SegmentFeld(BIS_text_t) dateien;
    BIS_SegmentFeld(wb_abo_t) abos;

    // Nur während »Baue«
    w32 läuft;
    w32 abgebrochen;
    SPF_vm_sicht_t* sicht;
    n64 fülle;
    n64 platz;
    wb_ereignis_t ereignis;
    BIS_text_t laufzeit_fehler; // aus einem Rückruf: beendet den äußeren Lauf
    BIS_SegmentFeld(const void*) gemeldet;
    BIS_speicher_t* bau_speicher;
    SPF_schöpfer_t* schöpfer;
};

static w32 werkbank_ausführen(
    void* kontext, SPF_vm_sicht_t* sicht, g32 ruf, const n64* argumente, g32 anzahl, n64* ergebnis,
    BIS_text_t* fehler);

SPF_werkbank_dienst_t*
spf_werkbank_dienst_erstellen(BIS_speicher_t* speicher)
{
    return speicher->Anfordern(speicher, sizeof(SPF_werkbank_dienst_t));
}

void
spf_werkbank_dienst_init(
    BIS_speicher_t* speicher, SPF_werkbank_dienst_t* dienst, BIS_betriebssystem_t bs, FILE* ausgabe,
    FILE* fehler_ausgabe)
{
    memset(dienst, 0, sizeof(*dienst));
    dienst->speicher = speicher;
    dienst->bs = bs;
    dienst->ausgabe = ausgabe;
    dienst->fehler_ausgabe = fehler_ausgabe;
    dienst->dienst.kontext = dienst;
    dienst->dienst.Ausführen = werkbank_ausführen;
    bis_sf_init(&dienst->bänke);
}

static void
werkbank_zerstören(SPF_werkbank_t* bank)
{
    bis_speicher_arena_zerstören(&bank->speicher);
}

void
spf_werkbank_dienst_freigeben(SPF_werkbank_dienst_t* dienst)
{
    if (dienst == NULL)
    {
        return;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&dienst->bänke); ++i)
    {
        SPF_werkbank_t* bank = bis_sf_wert(&dienst->bänke, i);
        if (bank != NULL)
        {
            werkbank_zerstören(bank);
        }
    }
    bis_sf_init(&dienst->bänke);
}

static BIS_text_t
werkbank_kopie(BIS_speicher_t* speicher, BIS_text_t text)
{
    char* kopie = speicher->Anfordern(speicher, (g64)text.größe + 1);
    if (text.größe > 0)
    {
        memcpy(kopie, text.daten, (size_t)text.größe);
    }
    kopie[text.größe] = '\0';
    return bis_text(kopie);
}

// Ein Rückruf ist gescheitert: nichts mehr zustellen, der Bau bricht ab
static void
werkbank_rückruf_gescheitert(SPF_werkbank_t* bank, BIS_text_t fehler)
{
    bank->laufzeit_fehler = werkbank_kopie(&bank->speicher, fehler);
    bank->abgebrochen = true;
}

// Das Ereignis an alle Abonnenten; liefert die Antwort, die zählt
static g32
werkbank_liefern(SPF_werkbank_t* bank, const wb_ereignis_t* ereignis)
{
    if (bank->laufzeit_fehler.größe > 0)
    {
        return WB_ANTWORT_ABBRECHEN;
    }
    bank->ereignis = *ereignis;
    BIS_text_t fehler = bis_text("");
    for (n64 i = 0; i < bis_sf_anzahl(&bank->abos); ++i)
    {
        // Je Abonnent neu füllen: keiner sieht, was ein früherer am Ereignis geändert hat
        n64 füllen[2] = { bank->platz, bank->kennung };
        if (!bank->sicht->Rufen(bank->sicht, bank->fülle, füllen, 2, NULL, &fehler))
        {
            werkbank_rückruf_gescheitert(bank, fehler);
            return WB_ANTWORT_ABBRECHEN;
        }
        wb_abo_t abo = bis_sf_wert(&bank->abos, i);
        n64 argumente[2] = { abo.zustand, bank->platz };
        n64 antwort = WB_ANTWORT_WEITER;
        if (!bank->sicht->Rufen(bank->sicht, abo.routine, argumente, 2, &antwort, &fehler))
        {
            werkbank_rückruf_gescheitert(bank, fehler);
            return WB_ANTWORT_ABBRECHEN;
        }
        if (antwort == WB_ANTWORT_ABBRECHEN)
        {
            bank->abgebrochen = true;
            // Auch nach einer Diagnose sofort, nicht erst beim nächsten Phasen-Ereignis
            if (bank->schöpfer != NULL)
            {
                spf_schöpfer_abbruch_anfordern(bank->schöpfer);
            }
            return WB_ANTWORT_ABBRECHEN;
        }
        if (antwort == WB_ANTWORT_VERBRAUCHT)
        {
            return WB_ANTWORT_VERBRAUCHT;
        }
    }
    return WB_ANTWORT_WEITER;
}

// Die Ereignisse des Schöpfers der Werkbank
static SPF_ereignis_antwort_e
werkbank_ereignis(BIS_speicher_t* speicher, SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ereignis, void* kontext)
{
    (void)speicher;
    (void)schöpfer;
    SPF_werkbank_t* bank = kontext;
    if (bank->abgebrochen)
    {
        return SPF_EREIGNIS_ANTWORT_ABBRECHEN;
    }
    static const struct
    {
        n32 art;
        g32 phase;
        w32 begonnen;
    } phasen[] = {
        { SPF_EREIGNIS_ART_LEX_ANALYSE_BEGONNEN, WB_PHASE_LEXEN, true },
        { SPF_EREIGNIS_ART_LEX_ANALYSE_BEENDET, WB_PHASE_LEXEN, false },
        { SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEGONNEN, WB_PHASE_PARSEN, true },
        { SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEENDET, WB_PHASE_PARSEN, false },
        { SPF_EREIGNIS_ART_SEMANTIK_ANALYSE_BEGONNEN, WB_PHASE_SEMANTIK, true },
        { SPF_EREIGNIS_ART_SEMANTIK_ANALYSE_BEENDET, WB_PHASE_SEMANTIK, false },
        { SPF_EREIGNIS_ART_COMPTIME_BEGONNEN, WB_PHASE_ERSTELLUNGSZEIT, true },
        { SPF_EREIGNIS_ART_COMPTIME_BEENDET, WB_PHASE_ERSTELLUNGSZEIT, false },
        { SPF_EREIGNIS_ART_IR_GENERIERUNG_BEGONNEN, WB_PHASE_IR, true },
        { SPF_EREIGNIS_ART_IR_GENERIERUNG_BEENDET, WB_PHASE_IR, false },
        { SPF_EREIGNIS_ART_IR_OPTIMIERUNG_BEGONNEN, WB_PHASE_OPTIMIERUNG, true },
        { SPF_EREIGNIS_ART_IR_OPTIMIERUNG_BEENDET, WB_PHASE_OPTIMIERUNG, false },
        { SPF_EREIGNIS_ART_AUSFÜHRUNG_BEGONNEN, WB_PHASE_AUSFÜHRUNG, true },
        { SPF_EREIGNIS_ART_AUSFÜHRUNG_BEENDET, WB_PHASE_AUSFÜHRUNG, false },
        { SPF_EREIGNIS_ART_BACKEND_BEGONNEN, WB_PHASE_BACKEND, true },
        { SPF_EREIGNIS_ART_BACKEND_BEENDET, WB_PHASE_BACKEND, false },
        { SPF_EREIGNIS_ART_LINKEN_BEGONNEN, WB_PHASE_LINKEN, true },
        { SPF_EREIGNIS_ART_LINKEN_BEENDET, WB_PHASE_LINKEN, false },
    };
    for (g32 i = 0; i < (g32)(sizeof(phasen) / sizeof(phasen[0])); ++i)
    {
        if (phasen[i].art == ereignis->art)
        {
            wb_ereignis_t e = { .datei = ereignis->quelle };
            e.zahl[0] = phasen[i].begonnen ? WB_EREIGNIS_PHASE_BEGONNEN : WB_EREIGNIS_PHASE_BEENDET;
            e.zahl[1] = phasen[i].phase;
            if (werkbank_liefern(bank, &e) == WB_ANTWORT_ABBRECHEN)
            {
                return SPF_EREIGNIS_ANTWORT_ABBRECHEN;
            }
            break;
        }
    }
    return SPF_EREIGNIS_ANTWORT_WEITER;
}

// Vor dem Schreiben auf die Fehlerausgabe: Ausgaben der Programme davor erscheinen lassen
static FILE*
werkbank_fehler_ausgabe(SPF_werkbank_t* bank)
{
    if (bank->dienst->ausgabe != NULL)
    {
        fflush(bank->dienst->ausgabe);
    }
    return bank->dienst->fehler_ausgabe;
}

static void
werkbank_diagnose(void* kontext, SPF_meldung_t* meldung)
{
    SPF_werkbank_t* bank = kontext;
    // Warnungen der Semantik legt der Bau bei einem späteren Fehler noch einmal vor
    const void* schlüssel = meldung->fehler;
    for (n64 i = 0; i < bis_sf_anzahl(&bank->gemeldet); ++i)
    {
        if (bis_sf_wert(&bank->gemeldet, i) == schlüssel)
        {
            return;
        }
    }
    bis_sf_hinzufügen(bank->bau_speicher, &bank->gemeldet, schlüssel);

    wb_ereignis_t e = { .text = bis_text("unbekannter Fehler") };
    e.zahl[0] = WB_EREIGNIS_DIAGNOSE;
    e.zahl[1] = SPF_DIAGNOSTIK_SCHWERE_FEHLER;
    if (meldung->fehler != NULL)
    {
        e.zahl[1] = meldung->fehler->schwere;
        e.text = meldung->fehler->text;
    }
    e.datei = meldung->spanne.von.quelldatei;
    if (meldung->spanne.von.text.daten != NULL && meldung->spanne.von.text.größe > 0)
    {
        SPF_quelle_position_t pos =
            spf_quelle_position_aus_text(meldung->spanne.von.text, meldung->spanne.von.versatz);
        e.zahl[2] = pos.zeile;
        e.zahl[3] = pos.spalte_utf8;
    }
    if (werkbank_liefern(bank, &e) != WB_ANTWORT_VERBRAUCHT && bank->dienst->fehler_ausgabe != NULL)
    {
        spf_diagnostik_meldung_ausgeben(*meldung, werkbank_fehler_ausgabe(bank));
    }
}

// Ein Fehler ohne Quellstelle, z. B. eine fehlende Datei
static void
werkbank_fehler(SPF_werkbank_t* bank, const char* art, BIS_text_t meldung)
{
    wb_ereignis_t e = { .text = meldung };
    e.zahl[0] = WB_EREIGNIS_DIAGNOSE;
    e.zahl[1] = SPF_DIAGNOSTIK_SCHWERE_FEHLER;
    if (werkbank_liefern(bank, &e) != WB_ANTWORT_VERBRAUCHT && bank->dienst->fehler_ausgabe != NULL)
    {
        fprintf(werkbank_fehler_ausgabe(bank), "%s: %.*s\n", art, (int)meldung.größe, meldung.daten);
    }
}

// Relative Pfade gelten ab dem eingestellten Arbeitsverzeichnis; der Prozess wechselt es nicht
static BIS_text_t
werkbank_pfad(SPF_werkbank_t* bank, BIS_speicher_t* speicher, BIS_text_t pfad)
{
    BIS_text_t basis = bank->texte[WB_TEXT_ARBEITSVERZEICHNIS];
    if (pfad.größe == 0 || basis.größe == 0 || bis_bs_pfad_ist_absolut(pfad))
    {
        return werkbank_kopie(speicher, pfad);
    }
    g64 länge = (g64)basis.größe + 1 + (g64)pfad.größe;
    char* ziel = speicher->Anfordern(speicher, länge + 1);
    snprintf(ziel, (size_t)länge + 1, "%.*s/%.*s",
        (int)basis.größe, basis.daten, (int)pfad.größe, pfad.daten);
    return bis_text(ziel);
}

// Mehrere Dateien werden eine Übersetzung: eine gedachte Wurzeldatei lädt sie nacheinander
static w32
werkbank_wurzel(SPF_werkbank_t* bank, BIS_speicher_t* speicher, BIS_text_t* name, BIS_text_t* inhalt)
{
    enum { ZEILE = 4096 + 16 };
    n64 anzahl = bis_sf_anzahl(&bank->dateien);
    char* quelle = speicher->Anfordern(speicher, (g64)anzahl * ZEILE + 1);
    g64 länge = 0;
    for (n64 i = 0; i < anzahl; ++i)
    {
        BIS_text_t pfad = werkbank_pfad(bank, speicher, bis_sf_wert(&bank->dateien, i));
        char voll[4096];
        if (!bis_bs_vollständiger_pfad(pfad.daten, voll, (g64)sizeof(voll)))
        {
            return false;
        }
        for (char* z = voll; *z != '\0'; ++z)
        {
            *z = *z == '\\' ? '/' : *z;
        }
        länge += snprintf(quelle + länge, ZEILE, "#lade \"%s\"\n", voll);
    }
    *inhalt = bis_text(quelle);
    *name = werkbank_pfad(bank, speicher, bis_text("werkbank.sss"));
    return true;
}

typedef struct
{
    w32 erfolg;
    w32 hat_rückgabe;
    g64 rückgabe;
    BIS_text_t ausgabe;
} wb_abschluss_t;

static wb_abschluss_t
werkbank_übersetzen(SPF_werkbank_t* bank, BIS_speicher_t* pspeicher, BIS_speicher_t* fspeicher)
{
    SPF_werkbank_dienst_t* dienst = bank->dienst;
    wb_abschluss_t ab = { .ausgabe = bis_text("") };

    SPF_schöpfer_t schöpfer = spf_schöpfer(pspeicher, fspeicher, dienst->bs);
    schöpfer.ohne_sw = bank->zahlen[WB_ZAHL_OHNE_SW] != 0;
    g64 modus = bank->zahlen[WB_ZAHL_MODUS];
    schöpfer.sicherheits_modus = modus == 1 ? SPF_SICHERHEIT_RELEASE_SICHER
        : modus == 2 ? SPF_SICHERHEIT_RELEASE_SCHNELL
        : modus == 3 ? SPF_SICHERHEIT_RELEASE_KLEIN
        : SPF_SICHERHEIT_DEBUG;
    if (bank->zahlen[WB_ZAHL_ZIEL] != 0)
    {
        schöpfer.ziel_sysv = bank->zahlen[WB_ZAHL_ZIEL] == 2;
    }
    BIS_pool_t* pool = NULL;
    g64 fäden = bank->zahlen[WB_ZAHL_FÄDEN];
    if (fäden != 1 && fäden >= 0 && fäden <= 256)
    {
        pool = bis_pool_erstellen(pspeicher);
        bis_pool_init(pspeicher, pool, (g32)fäden);
        spf_schöpfer_pool_setzen(&schöpfer, pool);
    }
    SPF_ereignis_empfänger_t empfänger = {
        .name = bank->name,
        .EreignisVerarbeiten = werkbank_ereignis,
        .kontext = bank,
    };
    spf_ereignis_empfänger_abo(pspeicher, &schöpfer, &empfänger);
    bank->schöpfer = &schöpfer;

    BIS_text_t start = bank->texte[WB_TEXT_START];
    BIS_text_t ausgabe = werkbank_pfad(bank, pspeicher, bank->texte[WB_TEXT_AUSGABE]);
    BIS_text_t dekl = werkbank_pfad(bank, pspeicher, bank->texte[WB_TEXT_DEKL]);
    w32 nur_prüfen = bank->zahlen[WB_ZAHL_NUR_PRÜFEN] != 0;

    // Rechte: die Werkbank hat ihre eigenen, unabhängig vom äußeren Lauf
    struct SPF_fremd_t* fremd = NULL;
    if (!nur_prüfen && bank->zahlen[WB_ZAHL_OHNE_FREMD] == 0 && bis_bs_hat_fremden_code())
    {
        fremd = spf_fremd_erstellen(pspeicher);
    }
    SPF_werkbank_dienst_t* innen = spf_werkbank_dienst_erstellen(pspeicher);
    spf_werkbank_dienst_init(pspeicher, innen, dienst->bs, dienst->ausgabe, dienst->fehler_ausgabe);
    innen->tiefe = dienst->tiefe + 1;

    static const g32 stufen[] = { -1, SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O1, SPF_OPT_STUFE_O2, SPF_OPT_STUFE_OS };
    g64 opt = bank->zahlen[WB_ZAHL_OPT];
    SPF_bau_einstellungen_t einstellungen = {
        .start = start.größe > 0 ? start.daten : NULL,
        .x64 = bank->zahlen[WB_ZAHL_BACKEND] == 1,
        .ziel_gesetzt = bank->zahlen[WB_ZAHL_ZIEL] != 0,
        .ausgabe = ausgabe.größe > 0 ? ausgabe.daten : NULL,
        .nur_objekt = bank->zahlen[WB_ZAHL_NUR_OBJEKT] != 0,
        .bib = bank->zahlen[WB_ZAHL_BIB] != 0,
        .dekl = dekl.größe > 0 ? dekl.daten : NULL,
        .nur_prüfen = nur_prüfen,
        .opt = opt >= 0 && opt < 5 ? stufen[opt] : -1,
        .asb_ausgabe = bank->zahlen[WB_ZAHL_ASB] != 0 ? dienst->ausgabe : NULL,
        .ir_ausgabe = bank->zahlen[WB_ZAHL_IR] != 0 ? dienst->ausgabe : NULL,
        .programm_ausgabe = dienst->ausgabe,
        .fremd = fremd,
        .werkbank = &innen->dienst,
        .Melden = werkbank_diagnose,
        .melden_kontext = bank,
    };

    BIS_text_t dateiname = bis_text("");
    BIS_text_t inhalt = bis_text("");
    n64 anzahl = bis_sf_anzahl(&bank->dateien);
    w32 bereit = anzahl > 0;
    if (anzahl == 0)
    {
        werkbank_fehler(bank, "Fehler", bis_text("Der Werkbank fehlt eine Datei (»FügeDateiHinzu«)."));
    }
    else if (anzahl == 1)
    {
        dateiname = werkbank_pfad(bank, pspeicher, bis_sf_wert(&bank->dateien, 0));
    }
    else if (!werkbank_wurzel(bank, pspeicher, &dateiname, &inhalt))
    {
        bereit = false;
        werkbank_fehler(bank, "Fehler", bis_text("Ein Dateipfad der Werkbank lässt sich nicht auflösen."));
    }

    if (bereit && !bank->abgebrochen)
    {
        SPF_bau_ergebnis_t erg = spf_bau_übersetzen(
            &schöpfer, &einstellungen, dateiname, anzahl > 1 ? &inhalt : NULL);
        if (erg.meldung.größe > 0)
        {
            werkbank_fehler(bank, "Fehler", erg.meldung);
        }
        ab.erfolg = erg.art != SPF_BAU_FEHLER;
        if (erg.art == SPF_BAU_OBJEKT || erg.art == SPF_BAU_BIBLIOTHEK || erg.art == SPF_BAU_PROGRAMM)
        {
            ab.ausgabe = ausgabe;
        }
        else if (erg.art == SPF_BAU_DEKL)
        {
            ab.ausgabe = dekl;
        }
        else if (erg.art == SPF_BAU_BEREIT && !bank->abgebrochen)
        {
            SPF_backend_ergebnis_t lauf = spf_bau_ausführen(&schöpfer, &einstellungen, &erg, false);
            ab.erfolg = lauf.erfolgreich;
            ab.hat_rückgabe = lauf.erfolgreich;
            ab.rückgabe = lauf.rückgabe_ganz;
            if (!lauf.erfolgreich && lauf.fehler_text.größe > 0)
            {
                werkbank_fehler(bank, "Laufzeitfehler", lauf.fehler_text);
            }
        }
    }
    ab.erfolg = ab.erfolg && !bank->abgebrochen;
    bank->schöpfer = NULL;
    // Der Pfad überlebt die Speicher dieses Baus
    ab.ausgabe = werkbank_kopie(&bank->speicher, ab.ausgabe);

    spf_werkbank_dienst_freigeben(innen);
    spf_fremd_freigeben(fremd);
    if (pool != NULL)
    {
        bis_pool_zerstören(pool);
    }
    return ab;
}

// `unwahr` mit `fehler`: ein Rückruf ist gescheitert und beendet den äußeren Lauf
static w32
werkbank_bauen(
    SPF_werkbank_t* bank, SPF_vm_sicht_t* sicht, n64 fülle, n64 platz, n64* erfolg, BIS_text_t* fehler)
{
    bank->läuft = true;
    bank->abgebrochen = false;
    bank->sicht = sicht;
    bank->fülle = fülle;
    bank->platz = platz;
    bank->laufzeit_fehler = bis_text("");
    bis_sf_init(&bank->gemeldet);

    BIS_speicher_t pspeicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t fspeicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    bank->bau_speicher = &pspeicher;
    wb_abschluss_t ab = werkbank_übersetzen(bank, &pspeicher, &fspeicher);
    bis_speicher_arena_zerstören(&fspeicher);
    bis_speicher_arena_zerstören(&pspeicher);
    bis_sf_init(&bank->gemeldet);
    bank->bau_speicher = NULL;

    // »Fertig« kommt auch nach einem Abbruch durch einen Abonnenten
    wb_ereignis_t e = { .text = ab.ausgabe };
    e.zahl[0] = WB_EREIGNIS_FERTIG;
    e.zahl[4] = ab.erfolg ? 1 : 0;
    e.zahl[5] = ab.rückgabe;
    e.zahl[6] = ab.hat_rückgabe ? 1 : 0;
    if (werkbank_liefern(bank, &e) == WB_ANTWORT_ABBRECHEN)
    {
        ab.erfolg = false;
    }

    bank->läuft = false;
    bank->sicht = NULL;
    if (bank->laufzeit_fehler.größe > 0)
    {
        *fehler = bank->laufzeit_fehler;
        return false;
    }
    *erfolg = ab.erfolg ? 1 : 0;
    return true;
}

static SPF_werkbank_t*
werkbank_suchen(SPF_werkbank_dienst_t* dienst, n64 kennung)
{
    if (kennung == 0 || kennung > (n64)bis_sf_anzahl(&dienst->bänke))
    {
        return NULL;
    }
    return bis_sf_wert(&dienst->bänke, (n64)(kennung - 1));
}

static w32
werkbank_neu(
    SPF_werkbank_dienst_t* dienst, SPF_vm_sicht_t* sicht, n64 name, n64* ergebnis, BIS_text_t* fehler)
{
    if (dienst->tiefe >= SPF_WERKBANK_MAX_TIEFE)
    {
        *fehler = bis_text("Werkbänke liegen höchstens 8 Ebenen ineinander");
        return false;
    }
    SPF_werkbank_t* bank = dienst->speicher->Anfordern(dienst->speicher, sizeof(SPF_werkbank_t));
    memset(bank, 0, sizeof(*bank));
    bank->dienst = dienst;
    bank->speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    bank->name = werkbank_kopie(&bank->speicher, sicht->TextLesen(sicht, name));
    for (g32 i = 0; i < WB_TEXT_ANZAHL; ++i)
    {
        bank->texte[i] = bis_text("");
    }
    bank->zahlen[WB_ZAHL_FÄDEN] = 1;
    bis_sf_init(&bank->dateien);
    bis_sf_init(&bank->abos);
    bank->kennung = (n64)bis_sf_anzahl(&dienst->bänke) + 1;
    bis_sf_hinzufügen(dienst->speicher, &dienst->bänke, bank);
    *ergebnis = bank->kennung;
    return true;
}

static w32
werkbank_ausführen(
    void* kontext, SPF_vm_sicht_t* sicht, g32 ruf, const n64* argumente, g32 anzahl, n64* ergebnis,
    BIS_text_t* fehler)
{
    (void)anzahl;
    SPF_werkbank_dienst_t* dienst = kontext;
    if (ruf == SPF_WERKBANK_NEU)
    {
        return werkbank_neu(dienst, sicht, argumente[0], ergebnis, fehler);
    }

    SPF_werkbank_t* bank = werkbank_suchen(dienst, argumente[0]);
    if (bank == NULL)
    {
        *fehler = bis_text("Diese Werkbank gibt es nicht (mehr)");
        return false;
    }
    if (ruf == SPF_WERKBANK_EREIGNIS_ZAHL)
    {
        g64 feld = (g64)argumente[1];
        *ergebnis = feld >= 0 && feld < WB_ZAHL_FELDER ? (n64)bank->ereignis.zahl[feld] : 0;
        return true;
    }
    if (ruf == SPF_WERKBANK_EREIGNIS_TEXT)
    {
        // Die Texte eines Ereignisses gibt es nur, solange gebaut wird
        BIS_text_t text = !bank->läuft ? bis_text("")
            : argumente[1] == 0 ? bank->ereignis.datei : bank->ereignis.text;
        if (!sicht->TextAnlegen(sicht, text, ergebnis))
        {
            *fehler = bis_text("Werkbank: der Platz für Texte aus Ereignissen ist erschöpft");
            return false;
        }
        return true;
    }

    if (bank->läuft)
    {
        *fehler = bis_text("Während »Baue« läuft, ist die Werkbank gesperrt");
        return false;
    }
    switch (ruf)
    {
        case SPF_WERKBANK_ZERSTÖREN:
            werkbank_zerstören(bank);
            *(SPF_werkbank_t**)bis_sf_element(&dienst->bänke, (n64)(argumente[0] - 1)) = NULL;
            return true;
        case SPF_WERKBANK_DATEI:
            bis_sf_hinzufügen(&bank->speicher, &bank->dateien,
                werkbank_kopie(&bank->speicher, sicht->TextLesen(sicht, argumente[1])));
            return true;
        case SPF_WERKBANK_TEXT:
            if (argumente[1] < WB_TEXT_ANZAHL)
            {
                bank->texte[argumente[1]] = werkbank_kopie(&bank->speicher, sicht->TextLesen(sicht, argumente[2]));
            }
            return true;
        case SPF_WERKBANK_ZAHL:
            if (argumente[1] < WB_ZAHL_ANZAHL)
            {
                bank->zahlen[argumente[1]] = (g64)argumente[2];
            }
            return true;
        case SPF_WERKBANK_ABONNIERE:
        {
            wb_abo_t abo = { .routine = argumente[1], .zustand = argumente[2] };
            bis_sf_hinzufügen(&bank->speicher, &bank->abos, abo);
            return true;
        }
        case SPF_WERKBANK_BAUEN:
            return werkbank_bauen(bank, sicht, argumente[1], argumente[2], ergebnis, fehler);
        default:
            *fehler = bis_text("VM: Unbekannter Ruf in den Ersteller");
            return false;
    }
}
