#ifndef __SPF_X64_VEKTOR_H__
#define __SPF_X64_VEKTOR_H__

#include "bis/definitionen.h"
#include "spf/ir.h"
#include "spf/x64_kodierer.h"

// Rechnen mit Bündeln in SSE4.2, also x86-64-v2, und zu 32 Byte in AVX2 (k/bündel.md 6). Das native Backend (x64_bündel.c) und der JIT der VM
// (vm_jit.c) legen beide nur fest, wo die Operanden stehen und wohin das Ergebnis kommt; welche Befehle eine Rechnung
// braucht, steht einmal hier.

// Wo ein 8-Byte-Teil eines Werts oder ein ganzes Bündel steht
typedef enum SPF_x64_platz_art_e
{
    SPF_X64_PLATZ_KEINER = 0, // gelesen: 0; geschrieben: nichts
    SPF_X64_PLATZ_GPR,
    SPF_X64_PLATZ_XMM,
    SPF_X64_PLATZ_RAHMEN,     // [rbp + zahl]; im JIT [r14 + zahl], also ein VM-Register
    SPF_X64_PLATZ_KONST,      // die Zahl selbst
    SPF_X64_PLATZ_DEZIMAL,    // die Bits einer Kommakonstante
    SPF_X64_PLATZ_ADRESSE,    // gefaltete Adresse des Werts `zahl`; bei Kopien nur eine feste im Rahmen
    SPF_X64_PLATZ_BÜNDEL,     // die 16 Byte in `zahl` und `hoch`; bei 32 Byte in beiden Hälften
} SPF_x64_platz_art_e;

typedef struct SPF_x64_platz_t
{
    SPF_x64_platz_art_e art;
    g32 reg;
    g64 zahl;
    g64 hoch;
    w32 bündel; // 16 oder 32 Byte statt 8
    w32 breit;  // 32 Byte
} SPF_x64_platz_t;

typedef struct SPF_x64_vek_bau_t
{
    SPF_x64_kodierer_t* kod;
    SPF_x64_reg_e rahmen; // Basis von SPF_X64_PLATZ_RAHMEN; Bündel liegen dort auf durch 16 teilbaren Adressen
    void* wirt;           // für die beiden Rückrufe
    // Gibt `op` mit 16 Byte Festdaten als zweitem Operanden aus, mit `kod->breit` zweimal hintereinander; `imm` -1: der
    // Befehl hat keins
    void (*festdaten)(void* wirt, SPF_x64_vek_e op, SPF_x64_xmm_e a, n64 unten, n64 oben, g32 imm);
    // Marke, zu der eine gescheiterte Rechnung springt. `grund`: 1 Überlauf, 2 Teilen durch 0. Bis dahin sind nur
    // Hilfsregister verändert
    g32 (*falle)(void* wirt, g32 grund);
} SPF_x64_vek_bau_t;

typedef struct SPF_x64_vek_befehl_t
{
    SPF_ir_op_e op;
    SPF_ir_typ_e typ;    // des Ergebnisses
    SPF_ir_typ_e quelle; // des ersten Operanden
    g64 zahl;            // wie ganz_wert und ganz_hoch der Anweisung
    g64 hoch;
    // Operanden: Bündel in einem XMM-Register, im Rahmen oder in den Festdaten. Einzelne Zahlen sind KONST oder DEZIMAL
    // (nur BÜNDEL_ALLE und Schieben), sonst in einem Register; Kommazahlen haben dort schon die Breite der Bahn
    SPF_x64_platz_t a;
    SPF_x64_platz_t b; // die Weite beim Schieben steht in einem Hilfsregister und wird überschrieben
    SPF_x64_platz_t c; // BÜNDEL_WÄHLEN: wo die Maske unwahr ist
    SPF_x64_platz_t ablage; // Schieben um eine Weite im Register: 16 freie Byte im Rahmen
    g32 ziel;   // Register, in dem das Ergebnis am besten entsteht, oder -1. Es darf zugleich ein Operand sein
    w32 prüfen; // + - * auf Überlauf
} SPF_x64_vek_befehl_t;

// Rechnet dieser Befehl mit Bündeln, wenn sein Ergebnis oder (bei Vergleichen) sein Operand eines ist? Laden, Speichern,
// Kopien und Aufrufe bewegen sie nur
w32 spf_x64_vek_rechnet(SPF_ir_op_e op);
// Ergebnis in einem Bündel oder einer Kommazahl; liefert das Register, in dem es steht: `ziel`, XMM0 oder XMM1.
// Benutzt außerdem nur RAX
SPF_x64_xmm_e spf_x64_vek_ausgeben(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef);
// BÜNDEL_BITS und BÜNDEL_BAHN_LESEN einer Ganzzahl, mit Nullen erweitert; das Ergebnis steht in `ziel` oder RAX
SPF_x64_reg_e spf_x64_vek_auslesen(const SPF_x64_vek_bau_t* bau, const SPF_x64_vek_befehl_t* bef);
// Ein ganzes Bündel in ein XMM-Register
void spf_x64_vek_laden(const SPF_x64_vek_bau_t* bau, SPF_x64_xmm_e ziel, SPF_x64_platz_t quelle);

#endif
