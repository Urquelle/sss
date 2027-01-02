#ifndef __SPF_SENKER_H__
#define __SPF_SENKER_H__

#include "spf/hlsl.h"
#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "spf/asb.h"
#include "spf/diagnostik.h"
#include "spf/ir.h"
#include "spf/schöpfer.h"
#include "spf/semantik.h"

typedef struct SPF_senker_t SPF_senker_t;

// Hält ein Teilprogramm damit an, braucht es die Methodenrümpfe des Importeurs (bedingt_geber.c). Zu lesen ist sie nur,
// wenn sich der nicht aufbauen lässt. Dahinter kann stehen, welche fehlt
#define SENKER_MELDUNG_OHNE_RUMPF \
    "Diese Methode des übergebenen Typs lässt sich hier nicht aufrufen, weil beim Importeur noch etwas dafür fehlt; " \
    "»#!« in einer Routine kann es."

typedef struct SPF_senker_symbol_eintrag_t SPF_senker_symbol_eintrag_t;
struct SPF_senker_symbol_eintrag_t
{
    SEM_symbol_t* symbol;
    BIS_text_t name;
    g32 wert_id;       // ALLOKA-Zeiger-Wert-ID für lokale Variablen/Parameter
    g32 global_id;     // Global-ID für globale Variablen (-1 falls lokal)
    g32 routine_id;    // Routine-ID für Routinen (-1 falls keine Routine)
    SEM_datentyp_t* datentyp;
    g32 variable;      // lokal: Index in SPF_ir_routine_t.variablen + 1
};

typedef struct SPF_senker_schleife_t SPF_senker_schleife_t;
struct SPF_senker_schleife_t
{
    g32 weiter_block;
    g32 raus_block;
    n64 final_tiefe;
};

typedef struct SPF_senker_weiche_kontext_t SPF_senker_weiche_kontext_t;
struct SPF_senker_weiche_kontext_t
{
    g32 ergebnis_adr;
    SEM_datentyp_t* ergebnis_dt;
    g32 ende_block;
    n64 final_tiefe;
};

typedef struct SPF_senker_markierung_t SPF_senker_markierung_t;
struct SPF_senker_markierung_t
{
    BIS_text_t name;
    g32 block_id;
};

typedef struct SPF_senker_abschluss_t SPF_senker_abschluss_t;
struct SPF_senker_abschluss_t
{
    SYN_knoten_t* final_anweisung;
    g32 umgebung_wiederherstellen_adr;
    w32 ruft_abschluss; // `StandardWirtAbschluss` am Ende der Startroutine
    // Für `mit`-Block (`MitRahmen`): Beende(*ego) beim Verlassen
    w32 ist_mit_rahmen;
    w32 rahmen_ist_dyn;
    w32 rahmen_ist_zeiger;
    g32 rahmen_slot;
    g32 rahmen_beende_rid;
    g32 rahmen_dyn_vtable_index;
    g32 rahmen_dyn_ober_platz; // Tabelle von MitRahmen in der des Untervertrags; -1: `*dyn MitRahmen` selbst
};

typedef struct SPF_senker_ausgabe_helfer_t SPF_senker_ausgabe_helfer_t;
struct SPF_senker_ausgabe_helfer_t
{
    SEM_datentyp_t* datentyp;
    g32 routine_id;
    w32 gesenkt;
};

// Eine Tabelle der Selbstwahrnehmung: Was beschrieben wird, samt dem globalen `Selbst/Symbol`.
// Genau eines von `typ`, `signatur`, `modul` und `generisch` ist gesetzt.
typedef struct SPF_senker_selbst_t SPF_senker_selbst_t;
struct SPF_senker_selbst_t
{
    BIS_text_t schlüssel;
    g32 global_id;
    SEM_datentyp_t* typ;
    SEM_datentyp_t* signatur; // Routine, Methode oder Vertragsmethode
    SEM_zone_t* modul;
    const SEM_zone_t* zone;   // liegt im Modul der Deklaration; außer bei Typ und Modul
    w32 generisch;
    BIS_text_t name;          // Routine und generisches Symbol
    SYN_knoten_t* dekl;       // für Marken und Parameternamen
    SEM_symbol_t* routine;    // Routine oder Methode mit Rumpf: `Selbst/Rufe` kann sie rufen
};

// Schale für `Selbst/Rufe`, eine je Signatur
typedef struct SPF_senker_selbst_schale_t
{
    BIS_text_t schlüssel; // Schreibweise der Signatur
    g32 routine_id;
} SPF_senker_selbst_schale_t;

// Eine Stelle, die Metadaten braucht (`Info`, `Beliebig`, `Dahinter`), für die Prüfung von `--ohne-sw`
typedef struct SPF_senker_selbst_verwendung_t SPF_senker_selbst_verwendung_t;
struct SPF_senker_selbst_verwendung_t
{
    g32 routine_id;
    SPF_spanne_t spanne;
    const char* was; // so heißt die Stelle in der Meldung
};

typedef struct SPF_senker_code_verwendung_t
{
    g32 routine_id;
    SPF_spanne_t spanne;
} SPF_senker_code_verwendung_t;

// Schale für Aufrufe über einen Wert vom Typ `fremd (…) -> R`; ihr erster Parameter ist die Adresse
typedef struct SPF_senker_c_hülle_t
{
    SEM_datentyp_t* datentyp;
    g32 routine_id;
} SPF_senker_c_hülle_t;

// Eine Deklaration globaler Variablen in `__init`, vom Anfang bis zum Anfang des nächsten Abschnitts
// (q/spf/senker_reihenfolge.c)
typedef struct SPF_senker_abschnitt_t
{
    const SYN_knoten_t* knoten; // NULL: Ende der Datei
    g32 block;       // hier beginnt er,
    n64 stelle;      // vor dieser Anweisung
    g32 neue_blöcke; // seine weiteren Blöcke zählen ab hier
    n64 globale;     // seine Variablen in `abschnitt_globale` ebenso
} SPF_senker_abschnitt_t;

// Ein `#!`, das beim Senken noch kein Ergebnis hatte: sein Ausdruck steht im Code und liefe mit
typedef struct SPF_senker_offen_t
{
    SYN_knoten_t* knoten;
    g32 routine_id;
    g32 abschnitt; // in `abschnitte`, wenn es in `__init` steht, sonst -1
    w32 gebraucht; // die Auswertung von `ausführen` erreicht es
} SPF_senker_offen_t;

struct SPF_senker_t
{
    BIS_speicher_t* speicher;
    SPF_schöpfer_t* schöpfer;
    SYN_asb_t* asb;
    SEM_t* semantik;
    SPF_diagnostik_t* diagnostik;
    SPF_ir_modul_t* modul;
    g32 standard_umgebung; // Global-ID + 1 der gemerkten Standard-umgebung, 0 = keine
    w32 senkt_standard_wirt; // markiert die vtable des Standard-Speicherwirts
    w32 zugriff_getypt;      // setzt `typ_trennt` an LADEN und SPEICHERN
    g32 abschluss_routine; // Routine-ID + 1 von `StandardWirtAbschluss` aus std/speicher, 0 = keine

    // Zuordnungen auf Modulebene (Routinen & Globale ueber alle Module hinweg)
    BIS_SegmentFeld(SPF_senker_symbol_eintrag_t) modul_symbole;
    // Streutabelle über modul_symbole: 0 ist frei, sonst Nummer * 3 + SENKER_symbol_schlüssel_e + 1
    g32* modul_symbol_index;
    g32 modul_symbol_index_kapazität; // Zweierpotenz
    BIS_SegmentFeld(SPF_senker_ausgabe_helfer_t) ausgabe_helfer;
    BIS_SegmentFeld(SPF_senker_abschnitt_t) abschnitte;
    BIS_SegmentFeld(g32) abschnitt_globale; // Global-IDs

    // Selbstwahrnehmung (q/spf/senker_selbst.c)
    BIS_SegmentFeld(SPF_senker_selbst_t) selbst;
    BIS_SegmentFeld(SPF_senker_selbst_verwendung_t) selbst_verwendungen;
    // Wo Werte vom Typ `Code` entstehen oder liegen, für spf_senker_code_prüfen
    BIS_SegmentFeld(SPF_senker_code_verwendung_t) code_verwendungen;
    w32 hat_symbol_rumpf; // SPF_WERKBANK_SYMBOL_RUMPF kommt vor, ebenso
    SEM_datentyp_t* selbst_symbol; // die Schablone `Selbst/Symbol`
    n64 selbst_gefüllt;
    w32 in_sitzung; // `nur_anfangswerte`, aber im laufenden Programm (REPL): was schon gelaufen ist, gilt
    BIS_text_t selbst_eintrag; // nur mit SPF_schöpfer_t.fortsetzung: wessen Tabellen gerade entstehen
    // Typschlüssel des Ziels je `impl` (gleiche Stelle wie in SEM_t.impls), gilt für ein Abschließen
    BIS_SegmentFeld(BIS_text_t) selbst_impl_schlüssel;
    g32 selbst_init_id;
    n64 selbst_füller; // Nummer der nächsten Füllroutine
    // Aufruf über Metadaten: Routine-IDs + 1 aus std/selbst, 0 = nicht geladen
    g32 selbst_rufe;
    g32 selbst_kann_rufen;
    g32 selbst_aufrufstelle;
    SEM_datentyp_t* selbst_beliebig; // der Typ `Selbst/Beliebig`
    w32 selbst_aufrufbar; // das Programm ruft über Metadaten: die Tabellen nennen Adresse und Schale
    BIS_SegmentFeld(SPF_senker_selbst_schale_t) selbst_schalen;

    // Zustand der aktuell gesenkten Routine
    SPF_ir_routine_t* aktuelle_routine;
    SEM_datentyp_t* aktuelle_routine_dt;
    g32 aktueller_block;
    BIS_SegmentFeld(SPF_senker_symbol_eintrag_t) lokale_symbole;
    BIS_SegmentFeld(SPF_senker_schleife_t) schleifen;
    BIS_SegmentFeld(SPF_senker_weiche_kontext_t) weichen;
    BIS_SegmentFeld(SPF_senker_abschluss_t) final_stapel;
    BIS_SegmentFeld(SPF_senker_markierung_t) markierungen;
    w32 final_aktiv;
    w32 hat_rückrufe; // eine fremde Routine nimmt einen Callback: jeder fremde Aufruf merkt die umgebung (k/ffi.md 5.5)
    BIS_SegmentFeld(SPF_senker_c_hülle_t) c_hüllen; // Schalen für Aufrufe über `fremd (…)`, Rümpfe folgen am Ende
    w32 hlsl_aktiv; // std/grafik/hlsl.sss ist geladen: jedes `impl Shader` wird nach HLSL übersetzt
    SPF_hlsl_routinen_t hlsl_routinen;
    SPF_hlsl_aufrufe_t hlsl_aufrufe;
    SPF_sicherheits_modus_e sicherheits_modus;
    w32 nur_anfangswerte; // für `#!`: die Anweisungen der Module laufen erst mit dem Programm
    // Mit `nur_anfangswerte`: Dieses `#!` wird ausgewertet, seinen Ausdruck senkt `ausführen_name`. `__init` setzt
    // dann nur, was es braucht
    SYN_knoten_t* ausführen;
    BIS_text_t ausführen_name;
    g32 ausführen_id;
    BIS_text_t ausführen_kreis; // nicht leer: Es liest diese Variable, deren Anfangswert es selbst ist
    BIS_SegmentFeld(SPF_senker_offen_t) offene;

    // umgebung/panik_steuerung: Routine-IDs + 1 aus std/kern, 0 = keine
    g32 panik_builtin;
    g32 panik_melden;
    g32 panik_grund_melden;
    g32 stapelverlauf;
    w32 hat_fasern; // das Programm bindet std/faser ein
    w32 in_ortsroutine;     // senkt gerade eine Routine von senker_panik_ortsroutine
    g32 rufstelle;          // zuletzt angelegte, gilt für `rufstelle_routine` und `rufstelle_ort`
    g32 rufstelle_routine;
    SPF_ir_ort_t rufstelle_ort;
    SPF_stelle_t ort;          // Quellstelle des gerade gesenkten Ausdrucks
    SPF_quelle_zeiger_t ort_zeiger; // Zwischenspeicher der Zeilensuche
    const char* ort_quelle_daten;   // zuletzt eingetragener Quelltext
    g32 ort_quelle;                 // und seine Nummer in modul->quellen
    g32 ort_routine;            // zuletzt erzeugte Ortsroutine + 1
    g32 ort_routine_versatz;    // und ihre Stelle
    const n8* ort_routine_text;
};

SPF_senker_t* spf_senker_erstellen(BIS_speicher_t* speicher);
void spf_senker_init(
    BIS_speicher_t* speicher,
    SPF_senker_t* senker,
    SPF_schöpfer_t* schöpfer,
    SYN_asb_t* asb,
    SEM_t* semantik);

SPF_ir_modul_t* spf_senker_ausführen(SPF_senker_t* senker);

// Meldet Werte vom Typ `Code` (k/code-generation.md) in dem, was das fertige Programm von `start_id` aus erreicht
w32 spf_senker_code_prüfen(SPF_senker_t* senker, g32 start_id);

// Mit »--ohne-sw«: meldet jedes `Selbst/Info`, das von `start_name`, `__init` oder einem Export aus
// erreichbar ist, und liefert dann falsch
w32 spf_senker_selbst_prüfen(SPF_senker_t* senker, BIS_text_t start_name);

// Für den Inspektor: senkt `ausdruck` nach dem Übersetzen als eigene Routine, samt allem, was die Semantik dafür
// neu ausgeprägt hat. Die Routine nimmt je Variable in `variablen` deren Adresse und liefert die Adresse des
// Ergebnisses (nichts bei `Einheit`). `vorher_id`: diese Routine muss einmal davor laufen, sonst UNGÜLTIG.
// Schon übersetzte Routinen bleiben unverändert
SPF_ir_routine_t* spf_senker_ausdruck_nachreichen(
    SPF_senker_t* senker,
    BIS_text_t routine_name,
    SYN_knoten_t* ausdruck,
    SEM_symbol_t* const* variablen,
    g32 variablen_anzahl,
    g32* vorher_id);

#endif
