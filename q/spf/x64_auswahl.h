#ifndef __SPF_X64_AUSWAHL_H__
#define __SPF_X64_AUSWAHL_H__

#include "bis/definitionen.h"
#include "bis/speicher.h"
#include "spf/ir.h"

// Befehlsauswahl für das x64-Backend: Welche SSA-Werte brauchen einen eigenen Ort, und welche gehen
// in dem Befehl auf, der sie benutzt? Registervergabe (x64_regalloc.c) und Ausgabe (x64.c) lesen
// dasselbe Ergebnis, deshalb steht es fest, bevor beide anfangen.
typedef enum SPF_x64_wert_art_e
{
    SPF_X64_WERT_EIGEN = 0,      // eigener Ort, die Anweisung wird ausgegeben
    SPF_X64_WERT_KONST_GANZ,     // steht als Konstante im Befehl
    SPF_X64_WERT_KONST_DEZIMAL,  // wird aus den Festdaten gelesen
    SPF_X64_WERT_ADRESSE,        // geht in der Adresse der Lade- und Speicherbefehle auf
    SPF_X64_WERT_BEDINGUNG,      // Vergleich, ¬ oder geladener Bool, den der Sprung am Blockende selbst ausrechnet
    SPF_X64_WERT_RAHMEN,         // feste Adresse im Rahmen: ALLOKA oder ein fester Abstand davon
    SPF_X64_WERT_TOT,            // niemand liest ihn, und die Berechnung hat keine Wirkung
} SPF_x64_wert_art_e;

typedef struct SPF_x64_auswahl_t
{
    SPF_ir_modul_t* modul;
    SPF_ir_routine_t* routine;
    g32 wert_anzahl;
    SPF_ir_anweisung_t** herkunft; // Anweisung, die den Wert liefert; NULL bei Blockparametern
    g32* wurzel;                   // Kopien-Verschmelzung: derselbe Wert unter seiner ersten ID
    g32* nutzungen;                // je Wurzel, mit denen aller verschmolzenen Kopien
    n8* art;                       // je Wurzel: SPF_x64_wert_art_e
    w32 falten;                    // wie beim Aufruf von spf_x64_auswahl_berechnen
    w32 parameter_direkt;          // alle PARAMETER stehen im ersten Block: sie kommen ohne Umweg an ihren Ort
    g32* alloka_versatz;           // je Wert: Platz einer ALLOKA im Rahmen, ab dem Anfang des Bereichs; -1: aus der Arena
    n8* alloka_nullen;             // je Wert: Die ALLOKA muss nullen, weil jemand die Bytes vor dem ersten Schreiben sähe
    g32 rahmen_bytes;              // Größe des Bereichs für ALLOKA im Rahmen
    w32 hat_arena_alloka;          // mindestens eine kommt aus der Arena
    g32* rückgabe_versatz;         // je Ergebnis eines Aufrufs: Platz im Rahmen, in den die Routine ihren Verbund schreibt; -1: keiner
    n8* rückgabe_arena;            // je Ergebnis eines Aufrufs: Der Verbund muss danach in die Arena, weil ihn die Routine weitergibt
    g32 rückgabe_geteilt;          // Platz für Ergebnisse, die niemand liest oder gleich der nächste Befehl kopiert
    n8* schleifentiefe;            // je Block
    g32* innerste_schleife;        // je Block: Kopf der Schleife, wenn sie keine weitere enthält; sonst -1
} SPF_x64_auswahl_t;

// Adresse aus Basis, Index und Abstand; index ist UNGÜLTIG, wenn es keinen gibt
typedef struct SPF_x64_adress_teile_t
{
    g32 basis;
    g32 index;
    g32 skala;
    g32 disp;
} SPF_x64_adress_teile_t;

// `falten` = unwahr (--inspektion): jeder Wert behält seinen Ort und jede Anweisung ihren Code
SPF_x64_auswahl_t* spf_x64_auswahl_berechnen(
    BIS_speicher_t* speicher, SPF_ir_modul_t* modul, SPF_ir_routine_t* routine, w32 falten);

// So viele Bytes schreibt die gerufene Routine in den Platz des Aufrufers; 0: Sie bekommt keinen
g32 spf_x64_auswahl_rückgabe_platz(const SPF_ir_modul_t* modul, const SPF_ir_anweisung_t* aufruf);
g32 spf_x64_auswahl_rückgabe_platz_von(const SPF_ir_routine_t* routine);

// Ob KOPIEREN entfällt, weil der Aufruf davor schon an sein Ziel geschrieben hat
w32 spf_x64_auswahl_kopie_entfällt(const SPF_x64_auswahl_t* aw, const SPF_ir_anweisung_t* ia);

// Ob KOPIEREN ausgeschrieben wird statt die Laufzeit zu rufen
w32 spf_x64_auswahl_kopiert_direkt(const SPF_x64_auswahl_t* aw, const SPF_ir_anweisung_t* ia);

// Ob für die Anweisung selbst kein Code entsteht
w32 spf_x64_auswahl_entfällt(const SPF_x64_auswahl_t* aw, const SPF_ir_anweisung_t* ia);

// Meldet jeden Wert mit eigenem Ort, der beim Lesen von `wert` gebraucht wird
typedef void (*SPF_x64_nutzung_fn)(void* kontext, g32 wert);
void spf_x64_auswahl_nutzung(const SPF_x64_auswahl_t* aw, g32 wert, SPF_x64_nutzung_fn melden, void* kontext);

SPF_x64_adress_teile_t spf_x64_auswahl_adresse(const SPF_x64_auswahl_t* aw, g32 wert);

// Ganzzahlkonstante hinter `wert`
w32 spf_x64_auswahl_konstante(const SPF_x64_auswahl_t* aw, g32 wert, g64* zahl);

// Ob das 64-Bit-Register sicher die Vorzeichen- bzw. Nullerweiterung des schmalen Typs enthält.
// Bitbefehle und Schieben nach rechts sind es nur, wenn ihre Operanden es sind
w32 spf_x64_auswahl_kanonisch(const SPF_x64_auswahl_t* aw, g32 wert);

// KOPIEREN und NULLEN bis zu dieser Größe werden ausgeschrieben statt die Laufzeit zu rufen
// So viel Platz für ALLOKA nimmt eine Routine höchstens in ihren Rahmen; der Rest kommt aus der Arena. Tiefe
// Rekursion soll den Systemstapel nicht schneller füllen als bisher (Größe siehe x64_verknüpfen_kern)
#define SPF_X64_RAHMEN_ALLOKA 4096
// Verbunde bis zu dieser Größe schreibt eine Routine beim Beenden in einen Platz des Aufrufers, dessen Adresse in
// RAX ankommt. Größere und mehrere Rückgaben liegen in der Arena, und der Aufrufer kopiert sie nach der Rückkehr
#define SPF_X64_RÜCKGABE_PLATZ 128
#define SPF_X64_KOPIEREN_DIREKT 32
// Bis hierhin auch, wenn sich Quelle und Ziel nicht teilweise überlappen können: Es kopiert dann in mehreren Stücken
#define SPF_X64_KOPIEREN_GETRENNT 128
#define SPF_X64_NULLEN_DIREKT   64

#endif
