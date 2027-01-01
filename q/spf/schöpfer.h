#ifndef __SSS_SCHÖPFER_H__
#define __SSS_SCHÖPFER_H__

#include "bis/bs.h"
#include "bis/intern.h"
#include "bis/kette.h"
#include "bis/pool.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "spf/diagnostik.h"
#include "spf/ereignis.h"
#include "spf/modul.h"

#define SPF_MAX_EINSPEISUNG_RUNDEN 64

typedef struct SPF_eingespeister_quelltext_t SPF_eingespeister_quelltext_t;
typedef struct SPF_schöpfer_t                SPF_schöpfer_t;

// Der Text eines `#einfügen` (spf/einfügung.c)
typedef struct SPF_eingefügter_text_t
{
    BIS_text_t name; // Pfad der Datei in `.sss/`; `<…>`, wenn der Text im Speicher bleibt
    BIS_text_t inhalt;
    BIS_text_t ursprung; // Quelldatei und Stelle des `#einfügen`
    g32 versatz;
} SPF_eingefügter_text_t;

typedef w32 (*SPF_datei_leser_fn)(
    BIS_speicher_t* speicher,
    BIS_text_t dateiname,
    BIS_datei_t* erg,
    void* kontext);

// Welche Dateien ein Ergebnis bestimmt haben: auch solche, die gesucht wurden und fehlten
typedef enum SPF_gelesen_e
{
    SPF_GELESEN_INHALT = 0,
    SPF_GELESEN_VORHANDEN, // nur danach gefragt
    SPF_GELESEN_FEHLT,
} SPF_gelesen_e;

typedef struct SPF_gelesene_datei_t
{
    BIS_text_t pfad;
    n64 prägung;
    SPF_gelesen_e art;
} SPF_gelesene_datei_t;

typedef BIS_SegmentFeld(SPF_gelesene_datei_t) SPF_gelesene_dateien_t;

// Ein `#umgebung`-Feld behält seinen Platz, wenn das Programm wächst
typedef struct SPF_fortsetzung_platz_t
{
    BIS_text_t name;
    g64 versatz;
    g64 größe;
} SPF_fortsetzung_platz_t;

// Ein Programm, das stückweise wächst und dabei weiterläuft (REPL). Jedes Stück wird mit allen früheren zusammen
// übersetzt, aber nur das neue wird ausgeführt: Hier steht, was schon gelaufen ist.
typedef struct SPF_fortsetzung_t
{
    BIS_text_t quelle;       // Name des wachsenden Quelltexts
    g32 bis;                 // was darin vor dieser Stelle beginnt, ist gelaufen
    // Dateien, deren Anfangswerte stehen, je mit ihrer Prägung: Wurde eine seither geändert, beginnt sie neu
    BIS_tabelle_t* module;   // Schlüssel des Moduls -> n64
    BIS_tabelle_t* geladene; // mit `#lade` eingebundene Dateien, ebenso
    w32 speicherwirt_steht;  // umgebung/speicherwirt hat seinen Anfangswert
    BIS_SegmentFeld(SPF_fortsetzung_platz_t) umgebung;
    g64 umgebung_größe;      // neue Felder kommen dahinter
} SPF_fortsetzung_t;

struct SPF_eingespeister_quelltext_t
{
    BIS_text_t name;
    BIS_text_t quelltext;
    w32 verarbeitet;
};

struct SPF_schöpfer_t
{
    BIS_speicher_t* pspeicher; // INFO: permanent
    BIS_speicher_t* fspeicher; // INFO: flüchtig
    BIS_betriebssystem_t bs;
    BIS_kette_t empfänger;
    n32 nächste_empfänger_id;
    SPF_diagnostik_t* ereignis_diagnostik;
    volatile g32 abbruch_angefordert;
    BIS_intern_t* intern;
    SPF_modul_speicher_t* module;
    struct SPF_modulvorrat_t* modulvorrat; // Module, die sich Teilprogramme teilen (bedingt_vorrat.c), oder NULL
    SPF_programmparameter_liste_t programmparameter; // gilt für alle Module, auch die der Teilprogramme
    BIS_SegmentFeld(SPF_eingespeister_quelltext_t) eingespeiste_quelltexte;
    BIS_SegmentFeld(SPF_eingefügter_text_t) eingefügte;
    w32 einfügen_im_ausdruck;  // irgendwo steht ein `#einfügen` in einem Ausdruck
    BIS_text_t einfügen_haupt; // das Hauptprogramm, neben dem eingefügter Code abgelegt wird; leer: nirgends
    g32 nächste_generiert_id;
    g32 einspeisung_runden;
    g64 nächste_glied_id;
    g64 nächste_knoten_id;
    BIS_pool_t* pool;
    g32 fäden;
    n64 max_schritte;    // Schrittgrenze für Konstanten und `#wenn` (0: Standard, siehe bedingt.c)
    g32 auflösung_tiefe; // verschachtelte Auflösung (Module in Teilprogrammen)
    w32 ohne_sw;   // »--ohne-sw«: keine Selbstwahrnehmung zur Laufzeit (k/introspection.md)
    w32 ziel_sysv; // Ziel (sysv = Linux): bestimmt BETRIEBSSYSTEM in `#wenn` und die Aufrufkonvention
    w32 ziel_web;  // Ziel Erkunder: BETRIEBSSYSTEM ist /Web; `ziel_sysv` gilt dann auch
    g32 sicherheits_modus; // SPF_sicherheits_modus_e aus »--modus«: bestimmt SICHERHEITSMODUS
    SPF_datei_leser_fn datei_leser;
    void* datei_leser_kontext;
    // NULL: keine laden. Gehört dem Aufrufer und gilt für alle Schöpfer eines Prozesses (spf/erweiterung.h)
    struct SPF_erweiterungen_t* erweiterungen;
    struct SPF_datei_erweiterungen_t* datei_erweiterungen;
    BIS_text_t wachsende_quelle; // der Name der REPL-Eingaben: darin gilt `#erweiterung` überall; sonst leer
    SPF_gelesene_dateien_t* gelesene; // NULL: nicht mitschreiben
    SPF_fortsetzung_t* fortsetzung; // NULL: ein gewöhnliches Programm, alles läuft
    n64 routine_innen_ns; // Semantik: Zeit der in einer Routine geprüften anderen Routinen (Ereignisse)
    n64 empfänger_ns;     // Zeit, die Ereignis-Empfänger bisher gebraucht haben
    SYN_asb_t* stamm_asb; // unveränderter ASB über mehrere Einspeisungsrunden (Werkbank 2b)
    BIS_text_t semantik_quelle; // Dateiname für PhaseBegonnen/Beendet(/Semantik) in Folge-Runden
    BIS_tabelle_t* geprüfte_routinen; // Schlüssel bereits gemeldeter RoutineGeprüft-Ereignisse
};

SPF_schöpfer_t spf_schöpfer(BIS_speicher_t* pspeicher, BIS_speicher_t* fspeicher, BIS_betriebssystem_t bs);

// Name des Ziels für Meldungen, und ob es der Rechner ist, auf dem der Ersteller läuft
const char* spf_schöpfer_ziel_name(const SPF_schöpfer_t* schöpfer);
const char* spf_schöpfer_host_name(void);
w32 spf_schöpfer_ziel_ist_host(const SPF_schöpfer_t* schöpfer);

// Ist gelaufen, was in `modul` (NULL: Hauptprogramm) an dieser Stelle auf Dateiebene steht?
w32 spf_schöpfer_schon_gelaufen(const SPF_schöpfer_t* schöpfer, const SPF_modul_t* modul, const SPF_stelle_t* stelle);
n64 spf_fortsetzung_prägung(BIS_text_t inhalt);

void spf_schöpfer_pool_setzen(SPF_schöpfer_t* schöpfer, BIS_pool_t* pool);
void spf_schöpfer_datei_leser_setzen(SPF_schöpfer_t* schöpfer, SPF_datei_leser_fn leser, void* kontext);
w32 spf_schöpfer_datei_einlesen(
    SPF_schöpfer_t* schöpfer,
    BIS_speicher_t* speicher,
    BIS_text_t dateiname,
    BIS_datei_t* erg);

// Für `gelesene`: Die Analyse hat nach dieser Datei gesehen. `inhalt` nur bei SPF_GELESEN_INHALT
void spf_schöpfer_datei_merken(SPF_schöpfer_t* schöpfer, BIS_text_t pfad, SPF_gelesen_e art, BIS_text_t inhalt);
w32 spf_gelesene_dateien_unverändert(BIS_betriebssystem_t* bs, SPF_gelesene_dateien_t* dateien);

// Abonnement & Abbruchsteuerung
n32 spf_ereignis_empfänger_abo(BIS_speicher_t* speicher, SPF_schöpfer_t* schöpfer, SPF_ereignis_empfänger_t* empfänger);
w32 spf_ereignis_empfänger_abmelden(SPF_schöpfer_t* schöpfer, n32 id);
SPF_ereignis_antwort_e spf_schöpfer_alle_benachrichtigen(SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ereignis);
SPF_ereignis_antwort_e spf_ereignis_puffer_ausliefern(SPF_schöpfer_t* schöpfer, SPF_ereignis_puffer_t* puffer);

void spf_schöpfer_abbruch_anfordern(SPF_schöpfer_t* schöpfer);
w32 spf_schöpfer_ist_abgebrochen(const SPF_schöpfer_t* schöpfer);
void spf_schöpfer_abbruch_zurücksetzen(SPF_schöpfer_t* schöpfer);

// Dynamische Quelltext-Einspeisung
w32 spf_schöpfer_quelltext_einspeisen(SPF_schöpfer_t* schöpfer, BIS_text_t name, BIS_text_t quelltext);
w32 spf_schöpfer_hat_offene_einspeisungen(const SPF_schöpfer_t* schöpfer);
w32 spf_schöpfer_eingespeiste_quelltexte_verarbeiten(
    SPF_schöpfer_t* schöpfer,
    SYN_asb_t* ziel_asb,
    SPF_diagnostik_t* diagnostik);

// Phasen-Ereignisse
SPF_ereignis_antwort_e spf_schöpfer_lexen_begonnen(SPF_schöpfer_t* schöpfer, BIS_text_t quelle);
SPF_ereignis_antwort_e spf_schöpfer_lexen_beendet(SPF_schöpfer_t* schöpfer, BIS_text_t quelle);
SPF_ereignis_antwort_e spf_schöpfer_glied_erstellt(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, SPF_glied_t* glied);

SPF_ereignis_antwort_e spf_schöpfer_syntax_analyse_begonnen(SPF_schöpfer_t* schöpfer, BIS_text_t quelle);
SPF_ereignis_antwort_e spf_schöpfer_syntax_analyse_beendet(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, SYN_asb_t* asb, SPF_diagnostik_t* diagnostik);
SPF_ereignis_antwort_e spf_schöpfer_syntax_knoten_erstellt(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, SYN_knoten_t* knoten);

SPF_ereignis_antwort_e spf_schöpfer_semantik_begonnen(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, struct SEM_t* semantik, SYN_asb_t* asb, SPF_diagnostik_t* diagnostik);
SPF_ereignis_antwort_e spf_schöpfer_semantik_beendet(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, struct SEM_t* semantik, SYN_asb_t* asb, SPF_diagnostik_t* diagnostik);

SPF_ereignis_antwort_e spf_schöpfer_comptime_begonnen(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, SYN_asb_t* asb, struct SEM_t* semantik, SPF_diagnostik_t* diagnostik);
SPF_ereignis_antwort_e spf_schöpfer_comptime_beendet(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, SYN_asb_t* asb, struct SEM_t* semantik, w32 erfolgreich, SPF_diagnostik_t* diagnostik);

SPF_ereignis_antwort_e spf_schöpfer_ir_generierung_begonnen(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, struct SPF_ir_modul_t* modul, SPF_diagnostik_t* diagnostik);
SPF_ereignis_antwort_e spf_schöpfer_ir_generierung_beendet(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, struct SPF_ir_modul_t* modul, SPF_diagnostik_t* diagnostik);

SPF_ereignis_antwort_e spf_schöpfer_ir_optimierung_begonnen(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, struct SPF_ir_modul_t* modul, BIS_text_t pass_name, SPF_diagnostik_t* diagnostik);
SPF_ereignis_antwort_e spf_schöpfer_ir_optimierung_beendet(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, struct SPF_ir_modul_t* modul, BIS_text_t pass_name, SPF_diagnostik_t* diagnostik);

SPF_ereignis_antwort_e spf_schöpfer_ausführung_begonnen(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, BIS_text_t routine_name);
SPF_ereignis_antwort_e spf_schöpfer_ausführung_beendet(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, BIS_text_t routine_name, w32 erfolgreich, g64 rückgabe_ganz);

// Phase ohne eigene Nutzdaten (Backend, Linken)
SPF_ereignis_antwort_e spf_schöpfer_phase(SPF_schöpfer_t* schöpfer, n32 art, BIS_text_t quelle);

// Statistik (k/workbench.md, Stufe 2a). Ohne Empfänger lohnt es nicht, Ereignisse vorzubereiten.
w32 spf_schöpfer_hat_empfänger(const SPF_schöpfer_t* schöpfer);
// Uhr des Erstellers: monotone Nanosekunden ohne die Zeit in Empfängern. Zeitstempel der Ereignisse und
// gemessene Dauern laufen nach ihr, damit ein Abonnent die Statistik nicht verfälscht.
n64 spf_schöpfer_zeit_ns(const SPF_schöpfer_t* schöpfer);
SPF_ereignis_antwort_e spf_schöpfer_modul_geladen(
    SPF_schöpfer_t* schöpfer, BIS_text_t name, BIS_text_t pfad, BIS_text_t verursacher, w32 importiert);
// `ereignis` gehört dem Rufer (meist auf dem Stapel); ohne Zeitstempel bekommt es den jetzigen der Ersteller-Uhr
SPF_ereignis_antwort_e spf_schöpfer_ereignis_melden(SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ereignis);

SPF_ereignis_antwort_e spf_schöpfer_diagnose_melden(SPF_schöpfer_t* schöpfer, SPF_diagnostik_t* diagnostik, SPF_meldung_t* meldung);

#endif
