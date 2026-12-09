#ifndef __SPF_VM_FREMD_H__
#define __SPF_VM_FREMD_H__

#include "bis/definitionen.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/ir.h"

// Fremde Aufrufe in der VM (k/ffi.md, 5.2). Wer ein solches Objekt in die Backend-Optionen
// legt, erlaubt damit die Ausführung fremden Codes; ohne Objekt ruft die VM nie nach außen.
typedef struct SPF_fremd_t SPF_fremd_t;

// Stapelplätze unter einer Seite (sonst bräuchte Win64 Stapelproben), dazu die Registerargumente
#define SPF_FREMD_MAX_STAPEL     256
#define SPF_FREMD_MAX_ARGUMENTE  (SPF_FREMD_MAX_STAPEL + 14)

// `speicher` muss mindestens so lange leben wie das Objekt
SPF_fremd_t* spf_fremd_erstellen(BIS_speicher_t* speicher);
// Entlädt alle Bibliotheken und gibt das Trampolin frei
void spf_fremd_freigeben(SPF_fremd_t* fremd);

// Legt das Trampolin vorab an; nötig, bevor mehrere Fäden zugleich rufen
void spf_fremd_vorbereiten(SPF_fremd_t* fremd);
// Ein aufgegebener Faden steckt noch in fremdem Code: nichts mehr entladen oder freigeben
void spf_fremd_behalten(SPF_fremd_t* fremd);

// Adresse von `symbol` in der Bibliothek; lädt sie beim ersten Mal. NULL mit Meldung in `fehler`.
void* spf_fremd_symbol(
    SPF_fremd_t* fremd,
    const SPF_ir_bibliothek_t* bibliothek,
    BIS_text_t symbol,
    BIS_text_t* fehler);

// Ergebnisregister eines fremden Aufrufs: RAX, XMM0, RDX, XMM1 (die beiden letzten für Schablonen bis 16 Byte)
typedef struct SPF_fremd_ergebnis_t
{
    n64 ganz;
    n64 gleit;
    n64 ganz2;
    n64 gleit2;
} SPF_fremd_ergebnis_t;

// Ruft `ziel` nach der C-ABI des Hosts. `argumente[i]` sind die Bits des i-ten Werts
// (D32 als float in den unteren 4 Byte), `ist_gleit[i]` wählt die Registerklasse. `zwang_stapel`
// (oder NULL): `zwang_stapel[i]` legt das Argument auf den Stapel, ohne ein Register zu belegen
// (SysV: eine Schablone, die nicht in die freien Register passt).
w32 spf_fremd_aufrufen(
    SPF_fremd_t* fremd,
    void* ziel,
    const n64* argumente,
    const n8* ist_gleit,
    const n8* zwang_stapel,
    g32 anzahl,
    SPF_fremd_ergebnis_t* ergebnis,
    BIS_text_t* fehler);

#endif
