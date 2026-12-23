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
    w32 hat_alloka;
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
#define SPF_X64_KOPIEREN_DIREKT 32
#define SPF_X64_NULLEN_DIREKT   64

#endif
