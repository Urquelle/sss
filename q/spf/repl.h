#ifndef __SPF_REPL_H__
#define __SPF_REPL_H__

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/backend.h"
#include "spf/comptime.h"
#include "spf/schöpfer.h"

#include <stdio.h>

typedef struct SPF_repl_t SPF_repl_t;
typedef struct SPF_repl_ergebnis_t SPF_repl_ergebnis_t;
typedef struct SPF_repl_vorspann_t SPF_repl_vorspann_t;

struct SPF_repl_t
{
    BIS_speicher_t* pspeicher;
    BIS_speicher_t* fspeicher;
    BIS_betriebssystem_t bs;
    BIS_SegmentFeld(char) verlauf;
    BIS_SegmentFeld(char) offen; // angefangene mehrzeilige Eingabe
    w32 wartet_auf_rumpf;        // die offene Eingabe ist ein Kopf ohne '{ ... }'
    w32 zeige_ir;
    w32 beenden;
    n64 max_schritte;
    w32 ziel_sysv; // Ziel für `#wenn`; Standard: Host
    w32 ziel_web;
    // NULL (Standard): fremder Code ist verboten. Der Aufrufer legt das Objekt an und gibt es frei;
    // es bleibt über alle Zeilen bestehen, damit Bibliotheken nur einmal geladen werden.
    struct SPF_fremd_t* fremd;
    struct SPF_erweiterungen_t* erweiterungen; // NULL: keine laden; gehört ebenso dem Aufrufer
    BIS_SegmentFeld(BIS_text_t) eingeschaltet; // Namen aus `#erweiterung` im Verlauf

    // Was von einer Zeile zur nächsten bleibt, ab der ersten, die etwas ausführt; `:leeren` verwirft es
    struct SPF_vm_sitzung_t* sitzung;
    SPF_fortsetzung_t fortsetzung;
    SPF_comptime_gedächtnis_t gedächtnis; // Ergebnisse von `#!` in gespeicherten Zeilen
    SPF_repl_vorspann_t* vorspann;        // die analysierten Module, oder NULL
    w32 vorspann_zu_groß;
};

struct SPF_repl_ergebnis_t
{
    w32 erfolgreich;
    w32 beenden;
    w32 ist_befehl;
    g32 fehler_anzahl;
    w32 unvollständig; // die Eingabe wartet auf Folgezeilen
};

SPF_repl_t* spf_repl_erstellen(BIS_speicher_t* pspeicher);
void spf_repl_init(
    BIS_speicher_t* pspeicher,
    BIS_speicher_t* fspeicher,
    BIS_betriebssystem_t bs,
    SPF_repl_t* repl);

// Verwirft Variablen, Routinen und den Speicher des laufenden Programms, nicht `fremd`
void spf_repl_freigeben(SPF_repl_t* repl);

SPF_repl_ergebnis_t spf_repl_zeile_ausführen(
    SPF_repl_t* repl,
    BIS_text_t zeile,
    FILE* ausgabe,
    SPF_ausgabe_puffer_t* ausgabe_puffer);

// Führt eine noch offene Eingabe aus, so wie sie ist (Ende der Eingabe).
SPF_repl_ergebnis_t spf_repl_abschließen(
    SPF_repl_t* repl,
    FILE* ausgabe,
    SPF_ausgabe_puffer_t* ausgabe_puffer);

// Führt eine ganze, auch mehrzeilige Eingabe aus. Nach fertigen Anweisungen darf ein Ausdruck folgen, der ausgegeben wird
SPF_repl_ergebnis_t spf_repl_block_ausführen(
    SPF_repl_t* repl,
    BIS_text_t block,
    FILE* ausgabe,
    SPF_ausgabe_puffer_t* ausgabe_puffer);

// Sitzung im Terminal mit Zeileneditor, Farben und Verlauf. Unwahr, ohne etwas zu lesen, wenn das Terminal dafür nicht
// taugt oder keines da ist. `mit_verlauf`: den Verlauf in der Datei des Benutzers fortsetzen
w32 spf_repl_terminal(SPF_repl_t* repl, w32 mit_verlauf);

#endif
