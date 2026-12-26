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

// Ob es `symbol` auf dieser Plattform geben kann: im WebAssembly-Modul steht das vor dem Lauf fest
// (vm_fremd_web.c), sonst zeigt es sich erst beim Laden der Bibliothek. `bibliothek` NULL: Aufruf über einen
// C-Funktionszeiger.
w32 spf_fremd_vorhanden(const SPF_ir_bibliothek_t* bibliothek, BIS_text_t symbol);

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
    w32 anhalten; // nur WebAssembly: das Ergebnis kommt erst später, die VM hält an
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

// Callbacks (k/ffi.md 5.5): C ruft einen Einstieg, der die Argumentregister in `args` legt, `fn` ruft und
// `erg_ganz` nach RAX, `erg_gleit` nach XMM0 lädt. `ganz`/`gleit` enthalten die Register in ABI-Reihenfolge
// (Win64: Platz k belegt `ganz[k]` und `gleit[k]`; SysV: je Klasse gezählt). Was nicht in Register passt, steht in
// der Reihenfolge der Parameter ab `stapel`.
#define SPF_FREMD_RÜCKRUF_MAX_PARAMETER 32
typedef struct SPF_fremd_rückruf_args_t
{
    n64 ganz[6];
    n64 gleit[8];
    n64 erg_ganz;
    n64 erg_gleit;
    const n64* stapel;
} SPF_fremd_rückruf_args_t;

typedef void (*SPF_fremd_rückruf_fn)(void* prog, g32 routine_id, SPF_fremd_rückruf_args_t* args);

// Zur Laufzeit erzeugter C-Funktionszeiger, der `fn(prog, routine_id, …)` ruft; gilt, bis `fremd` freigegeben
// wird. NULL mit Meldung in `fehler`, wenn kein ausführbarer Speicher zu bekommen ist.
void* spf_fremd_rückruf_einstieg(
    SPF_fremd_t* fremd, SPF_fremd_rückruf_fn fn, void* prog, g32 routine_id, BIS_text_t* fehler);

#endif
