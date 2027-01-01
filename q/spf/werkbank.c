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
    WB_TEXT_BACKEND, // Name der Erweiterung, wenn WB_ZAHL_BACKEND 2 ist
    WB_TEXT_DURCHLAUF, // jeder hängt einen an, WB_ZAHL_DURCHLÄUFE leert die Liste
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
    WB_ZAHL_DURCHLÄUFE,
    WB_ZAHL_PROFIL,
    WB_ZAHL_ANZAHL,
};

// Ereignisarten, wie std/ersteller.sss sie liest
enum
{
    WB_EREIGNIS_PHASE_BEGONNEN,
    WB_EREIGNIS_PHASE_BEENDET,
    WB_EREIGNIS_DIAGNOSE,
    WB_EREIGNIS_FERTIG,
    WB_EREIGNIS_MODUL_GELADEN,
    WB_EREIGNIS_ROUTINE_GEPRÜFT,
    WB_EREIGNIS_ROUTINE_ERZEUGT,
    WB_EREIGNIS_DURCHLAUF,
    WB_EREIGNIS_ROUTINE_ÜBERSETZT,
    WB_EREIGNIS_DEKLARATION,
    WB_EREIGNIS_ROUTINE_AUSGEFÜHRT,
};

// Zahlfelder eines Ereignisses, wie »WerkbankEreignisZahl« sie liest. Eine Nummer kann je Art etwas
// anderes tragen; die Namen sagen, wofür.
enum
{
    WB_FELD_ART,
    WB_FELD_PHASE_SCHWERE_BACKEND, // Phase, Schwere, Backend; ModulGeladen: über `#import`; RoutineAusgeführt: fremd
    WB_FELD_ZEILE,
    WB_FELD_SPALTE,
    WB_FELD_ERFOLG_BLÖCKE,
    WB_FELD_RÜCKGABE_BEFEHLE,      // Fertig: Rückgabe; RoutineAusgeführt: Proben; sonst Befehle (nachher)
    WB_FELD_HAT_RÜCKGABE_KOMPLEXITÄT,
    WB_FELD_ZEIT,
    WB_FELD_FADEN,
    WB_FELD_DAUER,
    WB_FELD_BEFEHLE_VORHER,
    WB_FELD_BYTES,
    WB_FELD_GESAMT, // RoutineAusgeführt: mit allem, was sie ruft
    WB_ZAHL_FELDER,
};

// Textfelder, wie »WerkbankEreignisText« sie liest
enum
{
    WB_TEXTFELD_DATEI, // ModulGeladen: der aufgelöste Pfad
    WB_TEXTFELD_TEXT,  // Meldung, Ausgabepfad; ModulGeladen: Verursacher; Durchlauf: Pass
    WB_TEXTFELD_NAME,  // Routine; ModulGeladen: der Name wie im Quelltext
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

typedef struct
{
    g64 zahl[WB_ZAHL_FELDER]; // wie die Felder von »WerkbankEreignisZahl«; zahl[0] ist die Art
    BIS_text_t datei;
    BIS_text_t text;
    BIS_text_t name;
    n64 symbol;               // VM-Adresse von `*Selbst/Symbol` bei WB_EREIGNIS_DEKLARATION
} wb_ereignis_t;

typedef struct
{
    w32 ist_quelltext;
    BIS_text_t name;
    BIS_text_t inhalt;
} wb_eingabe_t;

typedef struct
{
    n64 routine;
    n64 zustand;
} wb_abo_t;

typedef struct
{
    BIS_text_t dateiname;
    BIS_text_t norm_pfad;
    BIS_text_t quelltext;
    SYN_asb_t* asb;
    struct SEM_t* semantik;
    n64 wurzel_idx;
    w32 änderbar;
    w32 nach_semantik;
    w32 ist_modul;
    BIS_SegmentFeld(n64) top_level_handles;
} wb_asb_datei_t;

typedef struct
{
    w32 ist_wurzel;
    w32 entfernt;
    g32 datei_idx;
    g64 knoten_id;
    SYN_knoten_t* knoten;
    n64 eltern_idx;
    g32 rolle;
} wb_asb_knoten_t;

// Typschlüssel des Ziels eines `impl`; `ziel` ist der Typ, für den er berechnet ist
typedef struct wb_impl_schlüssel_t
{
    const SEM_datentyp_t* ziel;
    BIS_text_t text;
} wb_impl_schlüssel_t;

struct SPF_werkbank_t
{
    SPF_werkbank_dienst_t* dienst;
    n64 kennung;
    BIS_speicher_t speicher; // Name, Eingaben, Abos und Einstellungen
    BIS_text_t name;
    BIS_text_t texte[WB_TEXT_ANZAHL];
    g64 zahlen[WB_ZAHL_ANZAHL];
    BIS_SegmentFeld(const char*) durchläufe;
    BIS_SegmentFeld(wb_eingabe_t) eingaben;
    BIS_SegmentFeld(wb_abo_t) abos;
    BIS_SegmentFeld(SPF_programmparameter_angabe_t) programmparameter;

    // Überlebt »Baue« bis »Zerstöre« (für Deklarationen, Module, Syntaxbaum, später IR)
    BIS_speicher_t bau_arena;
    w32 hat_bau_arena;
    BIS_speicher_t* bau_speicher;
    struct SEM_t* haupt_semantik;
    SPF_modul_speicher_t* module_speicher;
    g32 semantik_runde;
    BIS_tabelle_t* symbole;
    BIS_tabelle_t* symbole_nach_adresse; // dieselben Einträge nach der Adresse im VM-Speicher
    BIS_tabelle_t* symbol_texte;
    BIS_SegmentFeld(wb_impl_schlüssel_t) impl_schlüssel; // nach der Nummer des `impl` im Hauptprogramm, je Runde
    BIS_tabelle_t* gemeldete_deklarationen;
    BIS_SegmentFeld(n64) deklarationen;
    BIS_SegmentFeld(wb_asb_datei_t) asb_dateien;
    BIS_SegmentFeld(wb_asb_knoten_t) asb_knoten;
    BIS_tabelle_t* asb_id_zu_handle;
    g32 asb_umbau_nr;

    // Nur während »Baue«
    w32 läuft;
    w32 einspeisen_erlaubt;
    w32 abgebrochen;
    SPF_vm_sicht_t* sicht;
    n64 fülle;
    n64 platz;
    wb_ereignis_t ereignis;
    BIS_text_t laufzeit_fehler; // aus einem Rückruf: beendet den äußeren Lauf
    BIS_SegmentFeld(const void*) gemeldet;
    SPF_schöpfer_t* schöpfer;
    n64 empfänger_ns; // Zeit in Abonnenten, wenn kein Schöpfer mehr läuft (»Fertig«)
};

static SPF_werkbank_t* werkbank_suchen(SPF_werkbank_dienst_t* dienst, n64 kennung);
static BIS_text_t werkbank_kopie(BIS_speicher_t* speicher, BIS_text_t text);
static BIS_text_t werkbank_pfad(SPF_werkbank_t* bank, BIS_speicher_t* speicher, BIS_text_t pfad);
static FILE* werkbank_fehler_ausgabe(SPF_werkbank_t* bank);
static void werkbank_diagnose(void* kontext, SPF_meldung_t* meldung);

#include "spf/werkbank_selbst.c"
#include "spf/werkbank_asb.c"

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
werkbank_bau_speicher_freigeben(SPF_werkbank_t* bank, SPF_vm_sicht_t* sicht)
{
    if (sicht != NULL && sicht->BereichFreigeben != NULL)
    {
        sicht->BereichFreigeben(sicht, bank->kennung);
    }
    if (bank->hat_bau_arena)
    {
        bis_speicher_arena_zerstören(&bank->bau_arena);
        bank->hat_bau_arena = false;
    }
    bank->bau_speicher = NULL;
    bank->haupt_semantik = NULL;
    bank->module_speicher = NULL;
    bank->semantik_runde = 0;
    bank->symbole = NULL;
    bank->symbole_nach_adresse = NULL;
    bank->symbol_texte = NULL;
    bis_sf_init(&bank->impl_schlüssel);
    bank->gemeldete_deklarationen = NULL;
    bis_sf_init(&bank->deklarationen);
    wb_asb_zustand_zurücksetzen(bank);
}

static void
werkbank_zerstören(SPF_werkbank_t* bank, SPF_vm_sicht_t* sicht)
{
    werkbank_bau_speicher_freigeben(bank, sicht);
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
            werkbank_zerstören(bank, NULL);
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

// Die Uhr des Erstellers (spf_schöpfer_zeit_ns), auch vor und nach dem Schöpfer eines Baus
static n64
werkbank_zeit(SPF_werkbank_t* bank)
{
    return bank->schöpfer != NULL ? spf_schöpfer_zeit_ns(bank->schöpfer)
                                  : bis_bs_zeit_ns(NULL) - bank->empfänger_ns;
}

// Diagnosen kommen nicht über die Empfänger des Schöpfers: ihre Zeit in Abonnenten selbst abziehen
static void
werkbank_abonnentenzeit(SPF_werkbank_t* bank, n64 anfang)
{
    n64 dauer = bis_bs_zeit_ns(NULL) - anfang;
    if (bank->schöpfer != NULL)
    {
        bank->schöpfer->empfänger_ns += dauer;
    }
    else
    {
        bank->empfänger_ns += dauer;
    }
}

// Das Ereignis an alle Abonnenten; liefert die Antwort, die zählt
static g32
werkbank_liefern(SPF_werkbank_t* bank, const wb_ereignis_t* ereignis)
{
    if (bank->laufzeit_fehler.größe > 0)
    {
        return WB_ANTWORT_ABBRECHEN;
    }
    wb_ereignis_t vorher = bank->ereignis;
    bank->ereignis = *ereignis;
    if (bank->ereignis.zahl[WB_FELD_ZEIT] == 0)
    {
        bank->ereignis.zahl[WB_FELD_ZEIT] = (g64)werkbank_zeit(bank);
    }
    g32 ergebnis = WB_ANTWORT_WEITER;
    BIS_text_t fehler = bis_text("");
    for (n64 i = 0; i < bis_sf_anzahl(&bank->abos); ++i)
    {
        // Je Abonnent neu füllen: keiner sieht, was ein früherer am Ereignis geändert hat
        n64 füllen[2] = { bank->platz, bank->kennung };
        if (!bank->sicht->Rufen(bank->sicht, bank->fülle, füllen, 2, NULL, &fehler))
        {
            werkbank_rückruf_gescheitert(bank, fehler);
            ergebnis = WB_ANTWORT_ABBRECHEN;
            break;
        }
        wb_abo_t abo = bis_sf_wert(&bank->abos, i);
        n64 argumente[2] = { abo.zustand, bank->platz };
        n64 antwort = WB_ANTWORT_WEITER;
        if (!bank->sicht->Rufen(bank->sicht, abo.routine, argumente, 2, &antwort, &fehler))
        {
            werkbank_rückruf_gescheitert(bank, fehler);
            ergebnis = WB_ANTWORT_ABBRECHEN;
            break;
        }
        if (antwort == WB_ANTWORT_ABBRECHEN)
        {
            bank->abgebrochen = true;
            // Auch nach einer Diagnose sofort, nicht erst beim nächsten Phasen-Ereignis
            if (bank->schöpfer != NULL)
            {
                spf_schöpfer_abbruch_anfordern(bank->schöpfer);
            }
            ergebnis = WB_ANTWORT_ABBRECHEN;
            break;
        }
        if (antwort == WB_ANTWORT_VERBRAUCHT)
        {
            ergebnis = WB_ANTWORT_VERBRAUCHT;
            break;
        }
    }
    bank->ereignis = vorher;
    return ergebnis;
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
    if (ereignis->art == SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEENDET && ereignis->syntax.asb != NULL)
    {
        wb_asb_datei_registrieren(bank, ereignis->quelle, ereignis->syntax.asb);
    }
    if (ereignis->art == SPF_EREIGNIS_ART_SEMANTIK_ANALYSE_BEGONNEN &&
        ereignis->semantik.semantik != NULL)
    {
        wb_asb_semantik_begonnen(bank, ereignis->semantik.semantik);
        if (!ereignis->semantik.semantik->ist_modul)
        {
            bank->semantik_runde += 1;
            bis_sf_leeren(&bank->impl_schlüssel);
            bank->haupt_semantik = ereignis->semantik.semantik;
        }
    }
    if (ereignis->art == SPF_EREIGNIS_ART_SEMANTIK_ANALYSE_BEENDET &&
        ereignis->semantik.semantik != NULL && ereignis->semantik.asb != NULL)
    {
        wb_asb_semantik_beendet(bank, ereignis->semantik.semantik, ereignis->semantik.asb);
    }
    if (ereignis->art == SPF_EREIGNIS_ART_DEKLARATION)
    {
        w32 bereits_gemeldet = false;
        n64 sym_adr = wb_selbst_deklaration_bauen(bank, ereignis, &bereits_gemeldet);
        if (sym_adr == 0 || bereits_gemeldet)
        {
            return SPF_EREIGNIS_ANTWORT_WEITER;
        }
        wb_ereignis_t e = {
            .datei = ereignis->quelle,
            .text = bis_text(""),
            .name = bis_text(""),
            .symbol = sym_adr,
        };
        e.zahl[WB_FELD_ART] = WB_EREIGNIS_DEKLARATION;
        e.zahl[WB_FELD_ZEILE] = ereignis->deklaration.zeile;
        e.zahl[WB_FELD_ZEIT] = (g64)ereignis->zeitstempel_ns;
        e.zahl[WB_FELD_FADEN] = ereignis->faden;
        return werkbank_liefern(bank, &e) == WB_ANTWORT_ABBRECHEN
            ? SPF_EREIGNIS_ANTWORT_ABBRECHEN
            : SPF_EREIGNIS_ANTWORT_WEITER;
    }

    for (g32 i = 0; i < (g32)(sizeof(phasen) / sizeof(phasen[0])); ++i)
    {
        if (phasen[i].art == ereignis->art)
        {
            wb_ereignis_t e = { .datei = ereignis->quelle };
            e.zahl[WB_FELD_ART] = phasen[i].begonnen ? WB_EREIGNIS_PHASE_BEGONNEN : WB_EREIGNIS_PHASE_BEENDET;
            e.zahl[WB_FELD_PHASE_SCHWERE_BACKEND] = phasen[i].phase;
            e.zahl[WB_FELD_ZEIT] = (g64)ereignis->zeitstempel_ns;
            e.zahl[WB_FELD_FADEN] = ereignis->faden;
            return werkbank_liefern(bank, &e) == WB_ANTWORT_ABBRECHEN
                ? SPF_EREIGNIS_ANTWORT_ABBRECHEN
                : SPF_EREIGNIS_ANTWORT_WEITER;
        }
    }

    wb_ereignis_t e = { .datei = ereignis->quelle, .text = bis_text(""), .name = bis_text("") };
    e.zahl[WB_FELD_ZEIT] = (g64)ereignis->zeitstempel_ns;
    e.zahl[WB_FELD_FADEN] = ereignis->faden;
    switch (ereignis->art)
    {
        case SPF_EREIGNIS_ART_MODUL_GELADEN:
            e.zahl[WB_FELD_ART] = WB_EREIGNIS_MODUL_GELADEN;
            e.zahl[WB_FELD_PHASE_SCHWERE_BACKEND] = ereignis->modul.importiert ? 1 : 0;
            e.datei = ereignis->modul.pfad;
            e.text = ereignis->modul.verursacher;
            e.name = ereignis->quelle;
            break;
        case SPF_EREIGNIS_ART_ROUTINE_GEPRÜFT:
            e.zahl[WB_FELD_ART] = WB_EREIGNIS_ROUTINE_GEPRÜFT;
            e.zahl[WB_FELD_ZEILE] = ereignis->routine.zeile;
            break;
        case SPF_EREIGNIS_ART_ROUTINE_ERZEUGT:
            e.zahl[WB_FELD_ART] = WB_EREIGNIS_ROUTINE_ERZEUGT;
            e.zahl[WB_FELD_ERFOLG_BLÖCKE] = ereignis->routine.blöcke;
            e.zahl[WB_FELD_RÜCKGABE_BEFEHLE] = ereignis->routine.befehle;
            e.zahl[WB_FELD_HAT_RÜCKGABE_KOMPLEXITÄT] = ereignis->routine.komplexität;
            break;
        case SPF_EREIGNIS_ART_DURCHLAUF:
            e.zahl[WB_FELD_ART] = WB_EREIGNIS_DURCHLAUF;
            e.zahl[WB_FELD_BEFEHLE_VORHER] = ereignis->routine.befehle_vorher;
            e.zahl[WB_FELD_RÜCKGABE_BEFEHLE] = ereignis->routine.befehle;
            e.text = ereignis->routine.pass;
            break;
        case SPF_EREIGNIS_ART_ROUTINE_ÜBERSETZT:
            e.zahl[WB_FELD_ART] = WB_EREIGNIS_ROUTINE_ÜBERSETZT;
            e.zahl[WB_FELD_PHASE_SCHWERE_BACKEND] = ereignis->routine.backend;
            e.zahl[WB_FELD_BYTES] = (g64)ereignis->routine.bytes;
            break;
        default:
            return SPF_EREIGNIS_ANTWORT_WEITER;
    }
    if (ereignis->art != SPF_EREIGNIS_ART_MODUL_GELADEN)
    {
        e.name = ereignis->routine.name;
        e.zahl[WB_FELD_DAUER] = (g64)ereignis->routine.dauer_ns;
    }
    return werkbank_liefern(bank, &e) == WB_ANTWORT_ABBRECHEN
        ? SPF_EREIGNIS_ANTWORT_ABBRECHEN
        : SPF_EREIGNIS_ANTWORT_WEITER;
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
    e.zahl[WB_FELD_ART] = WB_EREIGNIS_DIAGNOSE;
    e.zahl[WB_FELD_PHASE_SCHWERE_BACKEND] = SPF_DIAGNOSTIK_SCHWERE_FEHLER;
    if (meldung->fehler != NULL)
    {
        e.zahl[WB_FELD_PHASE_SCHWERE_BACKEND] = meldung->fehler->schwere;
        e.text = meldung->fehler->text;
    }
    e.datei = spf_stelle_datei(&meldung->spanne.von);
    if (spf_stelle_text(&meldung->spanne.von).daten != NULL && spf_stelle_text(&meldung->spanne.von).größe > 0)
    {
        SPF_quelle_position_t pos =
            spf_quelle_position_aus_text(spf_stelle_text(&meldung->spanne.von), meldung->spanne.von.versatz);
        e.zahl[WB_FELD_ZEILE] = pos.zeile;
        e.zahl[WB_FELD_SPALTE] = pos.spalte_utf8;
    }
    e.zahl[WB_FELD_ZEIT] = (g64)werkbank_zeit(bank);
    n64 anfang = bis_bs_zeit_ns(NULL);
    g32 antwort = werkbank_liefern(bank, &e);
    werkbank_abonnentenzeit(bank, anfang);
    if (antwort != WB_ANTWORT_VERBRAUCHT && bank->dienst->fehler_ausgabe != NULL)
    {
        spf_diagnostik_meldung_ausgeben(*meldung, werkbank_fehler_ausgabe(bank));
    }
}

// Ein Fehler ohne Quellstelle, z. B. eine fehlende Datei
static void
werkbank_fehler(SPF_werkbank_t* bank, const char* art, BIS_text_t meldung)
{
    wb_ereignis_t e = { .text = meldung };
    e.zahl[WB_FELD_ART] = WB_EREIGNIS_DIAGNOSE;
    e.zahl[WB_FELD_PHASE_SCHWERE_BACKEND] = SPF_DIAGNOSTIK_SCHWERE_FEHLER;
    e.zahl[WB_FELD_ZEIT] = (g64)werkbank_zeit(bank);
    n64 anfang = bis_bs_zeit_ns(NULL);
    g32 antwort = werkbank_liefern(bank, &e);
    werkbank_abonnentenzeit(bank, anfang);
    if (antwort != WB_ANTWORT_VERBRAUCHT && bank->dienst->fehler_ausgabe != NULL)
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

static void
werkbank_semantik_fertig(void* kontext, SEM_t* semantik, SYN_asb_t* asb)
{
    SPF_werkbank_t* bank = kontext;
    bank->einspeisen_erlaubt = false;
    if (semantik != NULL && !semantik->ist_modul)
    {
        bank->haupt_semantik = semantik;
    }
    if (semantik != NULL && asb != NULL)
    {
        wb_asb_semantik_beendet(bank, semantik, asb);
    }
}

// Die Ausführungszeit je Routine, die längste Eigenzeit zuerst
static void
werkbank_profil_liefern(SPF_werkbank_t* bank, const SPF_profil_t* profil)
{
    g64 zeit = (g64)werkbank_zeit(bank);
    for (g32 i = 0; i < profil->anzahl && !bank->abgebrochen; ++i)
    {
        const SPF_profil_eintrag_t* eintrag = &profil->einträge[i];
        wb_ereignis_t e = { .datei = eintrag->datei, .text = bis_text(""), .name = eintrag->name };
        e.zahl[WB_FELD_ART] = WB_EREIGNIS_ROUTINE_AUSGEFÜHRT;
        e.zahl[WB_FELD_PHASE_SCHWERE_BACKEND] = eintrag->ist_fremd ? 1 : 0;
        e.zahl[WB_FELD_ZEILE] = eintrag->zeile;
        e.zahl[WB_FELD_RÜCKGABE_BEFEHLE] = (g64)eintrag->proben;
        e.zahl[WB_FELD_DAUER] = (g64)eintrag->eigen_ns;
        e.zahl[WB_FELD_GESAMT] = (g64)eintrag->gesamt_ns;
        e.zahl[WB_FELD_ZEIT] = zeit;
        werkbank_liefern(bank, &e);
    }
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
    schöpfer.erweiterungen = dienst->erweiterungen;
    bank->module_speicher = schöpfer.module;
    bank->einspeisen_erlaubt = true;
    schöpfer.ohne_sw = bank->zahlen[WB_ZAHL_OHNE_SW] != 0;
    g64 modus = bank->zahlen[WB_ZAHL_MODUS];
    schöpfer.sicherheits_modus = modus == 1 ? SPF_SICHERHEIT_RELEASE_SICHER
        : modus == 2 ? SPF_SICHERHEIT_RELEASE_SCHNELL
        : modus == 3 ? SPF_SICHERHEIT_RELEASE_KLEIN
        : SPF_SICHERHEIT_DEBUG;
    if (bank->zahlen[WB_ZAHL_ZIEL] != 0)
    {
        schöpfer.ziel_sysv = bank->zahlen[WB_ZAHL_ZIEL] >= 2;
        schöpfer.ziel_web = bank->zahlen[WB_ZAHL_ZIEL] == 3;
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
    if (!nur_prüfen && bank->zahlen[WB_ZAHL_OHNE_FREMD] == 0)
    {
        fremd = spf_fremd_erstellen(pspeicher);
    }
    SPF_werkbank_dienst_t* innen = spf_werkbank_dienst_erstellen(pspeicher);
    spf_werkbank_dienst_init(pspeicher, innen, dienst->bs, dienst->ausgabe, dienst->fehler_ausgabe);
    innen->tiefe = dienst->tiefe + 1;
    innen->erweiterungen = dienst->erweiterungen;

    n64 parameter_anzahl = bis_sf_anzahl(&bank->programmparameter);
    SPF_programmparameter_angabe_t* parameter = pspeicher->Anfordern(
        pspeicher, (g64)(parameter_anzahl + 1) * (g64)sizeof(SPF_programmparameter_angabe_t));
    for (n64 i = 0; i < parameter_anzahl; ++i)
    {
        parameter[i] = bis_sf_wert(&bank->programmparameter, i);
        parameter[i].arbeitspfad = werkbank_pfad(bank, pspeicher, parameter[i].datei);
    }

    n64 durchläufe_anzahl = bis_sf_anzahl(&bank->durchläufe);
    const char** durchläufe = pspeicher->Anfordern(pspeicher, (g64)(durchläufe_anzahl + 1) * (g64)sizeof(const char*));
    for (n64 i = 0; i < durchläufe_anzahl; ++i)
    {
        durchläufe[i] = bis_sf_wert(&bank->durchläufe, i);
    }

    SPF_profil_t profil = {0};
    static const g32 stufen[] = { -1, SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O1, SPF_OPT_STUFE_O2, SPF_OPT_STUFE_OS };
    g64 opt = bank->zahlen[WB_ZAHL_OPT];
    SPF_bau_einstellungen_t einstellungen = {
        .start = start.größe > 0 ? start.daten : NULL,
        .backend = bank->zahlen[WB_ZAHL_BACKEND] == 1 ? "x64"
            : bank->zahlen[WB_ZAHL_BACKEND] == 2 ? werkbank_kopie(pspeicher, bank->texte[WB_TEXT_BACKEND]).daten : NULL,
        .durchläufe = durchläufe,
        .durchläufe_anzahl = (g32)durchläufe_anzahl,
        .ziel_gesetzt = bank->zahlen[WB_ZAHL_ZIEL] != 0,
        .ausgabe = ausgabe.größe > 0 ? ausgabe.daten : NULL,
        .nur_objekt = bank->zahlen[WB_ZAHL_NUR_OBJEKT] != 0,
        .profil = bank->zahlen[WB_ZAHL_PROFIL] != 0 ? &profil : NULL,
        .bib = bank->zahlen[WB_ZAHL_BIB] != 0,
        .dekl = dekl.größe > 0 ? dekl.daten : NULL,
        .nur_prüfen = nur_prüfen,
        .programmparameter = parameter,
        .programmparameter_anzahl = (g32)parameter_anzahl,
        .opt = opt >= 0 && opt < 5 ? stufen[opt] : -1,
        .asb_ausgabe = bank->zahlen[WB_ZAHL_ASB] != 0 ? dienst->ausgabe : NULL,
        .ir_ausgabe = bank->zahlen[WB_ZAHL_IR] != 0 ? dienst->ausgabe : NULL,
        .programm_ausgabe = dienst->ausgabe,
        .fremd = fremd,
        .werkbank = &innen->dienst,
        .Melden = werkbank_diagnose,
        .melden_kontext = bank,
        .SemantikFertig = werkbank_semantik_fertig,
    };

    n64 anzahl = bis_sf_anzahl(&bank->eingaben);
    SPF_bau_quelle_t* quellen = NULL;
    w32 bereit = anzahl > 0;
    if (anzahl == 0)
    {
        werkbank_fehler(bank, "Fehler",
            bis_text("Der Werkbank fehlt eine Datei oder ein Quelltext (»FügeDateiHinzu«, »FügeQuelltextHinzu«)."));
    }
    else
    {
        quellen = pspeicher->Anfordern(pspeicher, (g64)anzahl * (g64)sizeof(SPF_bau_quelle_t));
        for (n64 i = 0; i < anzahl; ++i)
        {
            wb_eingabe_t* ein = bis_sf_element(&bank->eingaben, i);
            if (ein->ist_quelltext)
            {
                BIS_text_t qname = ein->name;
                if (qname.größe == 0)
                {
                    char puffer[64];
                    int n = snprintf(puffer, sizeof(puffer), "<generiert:%d>", (int)schöpfer.nächste_generiert_id);
                    schöpfer.nächste_generiert_id += 1;
                    qname = wb_selbst_arena_text(pspeicher, puffer, n);
                }
                else
                {
                    qname = werkbank_kopie(pspeicher, qname);
                }
                quellen[i] = (SPF_bau_quelle_t){ .name = qname, .inhalt = &ein->inhalt };
            }
            else
            {
                quellen[i] = (SPF_bau_quelle_t){
                    .name = werkbank_pfad(bank, pspeicher, ein->name),
                    .inhalt = NULL,
                };
            }
        }
    }

    if (bereit && !bank->abgebrochen)
    {
        SPF_bau_ergebnis_t erg = spf_bau_übersetzen_quellen(&schöpfer, &einstellungen, quellen, (g32)anzahl);
        bank->einspeisen_erlaubt = false;
        if (erg.meldung.größe > 0)
        {
            werkbank_fehler(bank, "Fehler", erg.meldung);
        }
        ab.erfolg = erg.art != SPF_BAU_FEHLER;
        if (erg.art == SPF_BAU_OBJEKT || erg.art == SPF_BAU_BIBLIOTHEK || erg.art == SPF_BAU_PROGRAMM ||
            erg.art == SPF_BAU_DATEI)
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
            werkbank_profil_liefern(bank, &profil);
        }
    }
    ab.erfolg = ab.erfolg && !bank->abgebrochen;
    bank->einspeisen_erlaubt = false;
    bank->empfänger_ns = schöpfer.empfänger_ns;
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
    bank->empfänger_ns = 0;

    werkbank_bau_speicher_freigeben(bank, sicht);
    bank->bau_arena = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    bank->hat_bau_arena = true;
    bank->bau_speicher = &bank->bau_arena;

    BIS_speicher_t fspeicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    wb_abschluss_t ab = werkbank_übersetzen(bank, &bank->bau_arena, &fspeicher);
    bis_speicher_arena_zerstören(&fspeicher);
    bis_sf_init(&bank->gemeldet);

    // »Fertig« kommt auch nach einem Abbruch durch einen Abonnenten
    wb_ereignis_t e = { .text = ab.ausgabe };
    e.zahl[WB_FELD_ART] = WB_EREIGNIS_FERTIG;
    e.zahl[WB_FELD_ERFOLG_BLÖCKE] = ab.erfolg ? 1 : 0;
    e.zahl[WB_FELD_RÜCKGABE_BEFEHLE] = ab.rückgabe;
    e.zahl[WB_FELD_HAT_RÜCKGABE_KOMPLEXITÄT] = ab.hat_rückgabe ? 1 : 0;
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
    bis_sf_init(&bank->durchläufe);
    bis_sf_init(&bank->eingaben);
    bis_sf_init(&bank->abos);
    bis_sf_init(&bank->programmparameter);
    bis_sf_init(&bank->deklarationen);
    wb_asb_zustand_zurücksetzen(bank);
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
    if (spf_werkbank_ruf_ist_knoten(ruf))
    {
        return wb_asb_knoten_ruf(dienst, sicht, ruf, argumente, ergebnis, fehler);
    }
    if (ruf == SPF_WERKBANK_SYMBOL_RUMPF)
    {
        return wb_asb_rumpf_abfragen(dienst, argumente[0], ergebnis, fehler);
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
            : argumente[1] == WB_TEXTFELD_DATEI ? bank->ereignis.datei
            : argumente[1] == WB_TEXTFELD_TEXT ? bank->ereignis.text
            : argumente[1] == WB_TEXTFELD_NAME ? bank->ereignis.name
            : bis_text("");
        if (!sicht->TextAnlegen(sicht, text, ergebnis))
        {
            *fehler = bis_text("Werkbank: der Platz für Texte aus Ereignissen ist erschöpft");
            return false;
        }
        return true;
    }

    if (ruf == SPF_WERKBANK_EREIGNIS_SYMBOL)
    {
        if (!bank->läuft || bank->ereignis.symbol == 0)
        {
            *fehler = bis_text("Werkbank: kein Symbol im laufenden Ereignis");
            return false;
        }
        *ergebnis = bank->ereignis.symbol;
        return true;
    }
    if (ruf == SPF_WERKBANK_DEKLARATIONEN)
    {
        if (!wb_selbst_deklarationen_abfragen(bank, sicht, ergebnis))
        {
            *fehler = bis_text("Werkbank: Speicher für Deklarationen ist erschöpft");
            return false;
        }
        return true;
    }
    if (ruf == SPF_WERKBANK_MODULE)
    {
        if (!wb_selbst_module_abfragen(bank, sicht, ergebnis))
        {
            *fehler = bis_text("Werkbank: Speicher für Module ist erschöpft");
            return false;
        }
        return true;
    }
    if (ruf == SPF_WERKBANK_WURZELKNOTEN)
    {
        return wb_asb_wurzelknoten_abfragen(bank, sicht, argumente[1], ergebnis);
    }
    if (ruf == SPF_WERKBANK_SPEISE_EIN)
    {
        if (!bank->läuft || !bank->einspeisen_erlaubt || bank->schöpfer == NULL)
        {
            *fehler = bis_text("»SpeiseEin« ist nur während »Baue« bis zum Ende der Semantik erlaubt");
            return false;
        }
        BIS_text_t name = sicht->TextLesen(sicht, argumente[1]);
        BIS_text_t quelltext = sicht->TextLesen(sicht, argumente[2]);
        if (quelltext.größe > 0)
        {
            spf_schöpfer_quelltext_einspeisen(bank->schöpfer, name, quelltext);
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
            werkbank_zerstören(bank, sicht);
            *(SPF_werkbank_t**)bis_sf_element(&dienst->bänke, (n64)(argumente[0] - 1)) = NULL;
            return true;
        case SPF_WERKBANK_DATEI:
        {
            wb_eingabe_t ein = {
                .ist_quelltext = false,
                .name = werkbank_kopie(&bank->speicher, sicht->TextLesen(sicht, argumente[1])),
                .inhalt = bis_text(""),
            };
            bis_sf_hinzufügen(&bank->speicher, &bank->eingaben, ein);
            return true;
        }
        case SPF_WERKBANK_QUELLTEXT:
        {
            wb_eingabe_t ein = {
                .ist_quelltext = true,
                .name = werkbank_kopie(&bank->speicher, sicht->TextLesen(sicht, argumente[1])),
                .inhalt = werkbank_kopie(&bank->speicher, sicht->TextLesen(sicht, argumente[2])),
            };
            bis_sf_hinzufügen(&bank->speicher, &bank->eingaben, ein);
            return true;
        }
        case SPF_WERKBANK_TEXT:
            if (argumente[1] == WB_TEXT_DURCHLAUF)
            {
                BIS_text_t name = werkbank_kopie(&bank->speicher, sicht->TextLesen(sicht, argumente[2]));
                bis_sf_hinzufügen(&bank->speicher, &bank->durchläufe, name.daten);
            }
            else if (argumente[1] < WB_TEXT_ANZAHL)
            {
                bank->texte[argumente[1]] = werkbank_kopie(&bank->speicher, sicht->TextLesen(sicht, argumente[2]));
            }
            return true;
        case SPF_WERKBANK_ZAHL:
            if (argumente[1] == WB_ZAHL_DURCHLÄUFE)
            {
                bis_sf_init(&bank->durchläufe);
            }
            else if (argumente[1] < WB_ZAHL_ANZAHL)
            {
                bank->zahlen[argumente[1]] = (g64)argumente[2];
            }
            return true;
        case SPF_WERKBANK_PROGRAMMPARAMETER:
        {
            SPF_programmparameter_angabe_t neu = {
                .datei = werkbank_kopie(&bank->speicher, sicht->TextLesen(sicht, argumente[1])),
                .arbeitspfad = bis_text(""),
                .name = werkbank_kopie(&bank->speicher, sicht->TextLesen(sicht, argumente[2])),
                .wert = werkbank_kopie(&bank->speicher, sicht->TextLesen(sicht, argumente[3])),
            };
            bis_sf_hinzufügen(&bank->speicher, &bank->programmparameter, neu);
            return true;
        }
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
