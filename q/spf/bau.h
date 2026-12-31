#ifndef __SPF_BAU_H__
#define __SPF_BAU_H__

#include "bis/definitionen.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/backend.h"
#include "spf/diagnostik.h"
#include "spf/schöpfer.h"

#include <stdio.h>

// Der Ablauf vom Quelltext bis zum Ergebnis. Die Kommandozeile und jede Werkbank laufen hierüber
// (k/workbench.md). Ziel, Sicherheitsmodus, »--ohne-sw« und der Arbeiterpool stehen im Schöpfer.

typedef struct SPF_bau_einstellungen_t SPF_bau_einstellungen_t;
struct SPF_bau_einstellungen_t
{
    BIS_text_t argumente;   // für den VM-Lauf, Format wie in SPF_backend_optionen_t
    w32 ohne_jit;           // die VM übersetzt nichts in Maschinencode
    w32 datenrennen;        // die VM sucht Datenrennen zwischen Fäden
    SPF_profil_t* profil;   // NULL: nicht messen. Sonst legt `spf_bau_ausführen` die Zeit je Routine hier ab; nur VM
    w32 inspektion;         // Optimierung aus: jede Variable behält ihren Platz; geht vor »opt«
    const char* start;   // NULL: Ausführen
    const char* backend; // NULL: vm. Sonst x64 oder der Name einer Erweiterung
    const char* const* durchläufe; // Erweiterungen, die die IR ändern, in dieser Reihenfolge
    g32 durchläufe_anzahl;
    w32 ziel_gesetzt;    // »--ziel«: das Ziel folgt dem Schöpfer statt dem Rechner
    const char* ausgabe; // NULL oder leer: keine
    w32 nur_objekt;
    w32 bib;
    const char* dekl;    // NULL: kein C-Header
    w32 nur_prüfen;
    const SPF_programmparameter_angabe_t* programmparameter; // gehen denen des Hauptprogramms vor
    g32 programmparameter_anzahl;
    g32 opt;             // SPF_opt_stufe_e; -1: aus dem Sicherheitsmodus
    FILE* asb_ausgabe;   // NULL: nicht ausgeben
    FILE* ir_ausgabe;
    FILE* programm_ausgabe; // Ausgaben von »#!« und des VM-Laufs
    struct SPF_fremd_t* fremd; // Erlaubnis für fremden Code; NULL: keiner
    SPF_vm_inspektion_t* zuschauer; // NULL: niemand sieht dem VM-Lauf zu (spf/inspektor.c)
    SPF_vm_dienst_t* werkbank; // NULL: keine Werkbank. »nur_prüfen« benutzt sie nie
    // Jede Meldung, die der Anwender sehen soll
    void (*Melden)(void* kontext, SPF_meldung_t* meldung);
    void* melden_kontext;
    // Optional: wird nach Abschluss aller Semantikrunden gerufen (Werkbank: Einspeisen sperren)
    void (*SemantikFertig)(void* kontext, struct SEM_t* semantik, struct SYN_asb_t* asb);
};

// Eine Eingabequelle für `spf_bau_übersetzen_quellen`: Datei (`inhalt == NULL`) oder Quelltext im Speicher
typedef struct SPF_bau_quelle_t
{
    BIS_text_t name;
    const BIS_text_t* inhalt;
} SPF_bau_quelle_t;

typedef enum SPF_bau_art_e
{
    SPF_BAU_FEHLER = 0,
    SPF_BAU_GEPRÜFT,
    SPF_BAU_DEKL, // nur der C-Header
    SPF_BAU_OBJEKT,
    SPF_BAU_BIBLIOTHEK,
    SPF_BAU_PROGRAMM,
    SPF_BAU_DATEI, // Ergebnis eines Backends aus einer Erweiterung
    SPF_BAU_BEREIT, // für die VM übersetzt; `spf_bau_ausführen` startet es
} SPF_bau_art_e;

typedef struct SPF_bau_ergebnis_t SPF_bau_ergebnis_t;
struct SPF_bau_ergebnis_t
{
    SPF_bau_art_e art;
    BIS_text_t meldung; // Fehler ohne Diagnose, sonst leer
    w32 dekl_geschrieben;
    const char* backend; // bei GEPRÜFT: dieses hat übersetzt; NULL: die VM
    n64 bytes;          // Codegröße (x64, GEPRÜFT), sonst Größe des Ergebnisses
    void* artefakt;     // nur BEREIT
    struct SPF_senker_t* senker; // nur BEREIT mit `inspektion`: reicht der Inspektor Aufrufe nach
    BIS_text_t dateiname;
    const char* start;
};

// `inhalt` NULL: die Datei `dateiname` lesen
SPF_bau_ergebnis_t spf_bau_übersetzen(
    SPF_schöpfer_t* schöpfer,
    const SPF_bau_einstellungen_t* einstellungen,
    BIS_text_t dateiname,
    const BIS_text_t* inhalt);

// Mehrere Dateien und/oder Quelltexte im Speicher als eine Übersetzung
SPF_bau_ergebnis_t spf_bau_übersetzen_quellen(
    SPF_schöpfer_t* schöpfer,
    const SPF_bau_einstellungen_t* einstellungen,
    const SPF_bau_quelle_t* quellen,
    g32 quellen_anzahl);

// Nur nach SPF_BAU_BEREIT
SPF_backend_ergebnis_t spf_bau_ausführen(
    SPF_schöpfer_t* schöpfer,
    const SPF_bau_einstellungen_t* einstellungen,
    const SPF_bau_ergebnis_t* ergebnis,
    w32 beende_prozess);

// Setzt einen angehaltenen Lauf (`halt` aus dem Ergebnis davor) mit dem Ergebnis des wartenden Rufs fort
SPF_backend_ergebnis_t spf_bau_fortsetzen(
    SPF_schöpfer_t* schöpfer,
    const SPF_bau_ergebnis_t* ergebnis,
    struct SPF_vm_halt_t* halt,
    n64 wert);

#endif
