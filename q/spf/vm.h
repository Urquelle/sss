#ifndef __SPF_VM_H__
#define __SPF_VM_H__

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/tabelle.h"
#include "bis/text.h"
#include "spf/backend.h"
#include "spf/diagnostik.h"
#include "spf/ir.h"

typedef struct SPF_vm_befehl_t   SPF_vm_befehl_t;
typedef struct SPF_vm_routine_t  SPF_vm_routine_t;
typedef struct SPF_vm_programm_t SPF_vm_programm_t;

struct SPF_vm_befehl_t
{
    SPF_ir_op_e op;
    SPF_ir_typ_e typ;
    g32 ziel;
    g32 a;
    g32 b;
    g64 imm_ganz;
    g64 imm_hoch;
    d64 imm_dezimal;
    g32 arg_start;
    g32 arg_anzahl;
    g32 panik_routine; // wie in SPF_ir_anweisung_t
};

struct SPF_vm_routine_t
{
    g32 id;
    BIS_text_t name;
    SPF_ir_typ_e rückgabe_typ;
    g32 code_start;
    g32 code_anzahl;
    g32 register_anzahl;
    g32 parameter_anzahl;
    g32 arg_pool_start;
    w32 ist_fremd; // C-Routine
    w32 ist_c_variadisch; // C-Routine mit `...`: Aufrufe haben mehr Argumente als parameter_typen
    w32 liefert_fehlerstelle; // C-Routine, die die Adresse von `errno` nennt; die gilt nur auf diesem Faden
    w32 ist_c_zeiger;     // `fremd (…)`: ohne Symbol, die Adresse steht im Register `a` des Aufrufs
    n8* parameter_stapel; // nur bei C-Routinen mit zerlegter Schablone: Parameter geht immer auf den Stapel
    g32 rückgabe_anzahl;  // Schablone in Registern: so viele Achtbyte; das letzte Aufrufargument ist der Puffer
    n8 rückgabe_klassen[2]; // 1 = INTEGER (RAX, RDX), 2 = SSE (XMM0, XMM1)
    BIS_text_t fremd_symbol;
    g32 fremd_bibliothek;
    SPF_ir_typ_e* parameter_typen;
    n32 parameter_nischen;    // für Callbacks, ein Bit je Parameter: Option[*T] (SSS: Adresse des Platzes, C: der Zeiger)
    w32 rückgabe_ist_nische;
    SPF_ir_routine_t* ir;          // für den JIT; NULL: nur interpretieren
};

// Befehl mit einer Rufstelle (SPF_ir_anweisung_t.rufstelle)
typedef struct SPF_vm_rufort_t
{
    g32 pc;
    g32 rufstelle;
} SPF_vm_rufort_t;

typedef struct SPF_vm_vtable_init_t
{
    n64 versatz;
    g64 id;
    w32 ist_tabelle; // `id` ist eine Tabelle, im Speicher steht ihre Adresse; sonst eine Routine
} SPF_vm_vtable_init_t;

struct SPF_vm_programm_t
{
    BIS_SegmentFeld(SPF_vm_befehl_t) befehle;
    BIS_SegmentFeld(SPF_vm_rufort_t) rufstellen; // aufsteigend nach pc; leer ohne Stapelverlauf
    BIS_SegmentFeld(SPF_ir_ort_t) orte; // zu befehle: woraus jeder entstand
    BIS_SegmentFeld(g32) herkunft; // zu befehle: Rufstelle oder 0; leer, wenn das Modul nicht für ein Profil ist
    BIS_SegmentFeld(SPF_vm_routine_t) routinen;
    BIS_tabelle_t* routinen_nach_name;
    BIS_SegmentFeld(g32) aufruf_argumente;
    BIS_SegmentFeld(SPF_ir_typ_e) aufruf_argument_typen; // zu aufruf_argumente: IR-Typ jedes Arguments
    BIS_SegmentFeld(n64) global_versätze;
    BIS_SegmentFeld(n64) vtable_versätze;
    BIS_SegmentFeld(n64) text_versätze;
    n64 text_verbunde; // je Text im Pool ein Verbund { daten; länge } ab diesem Versatz
    // Je Text im Pool die Nummer seines Verbunds ab dort. Nur nachgereichte haben eine andere als im Pool
    BIS_SegmentFeld(g64) text_plätze;
    n64 nachreichen_frei; // Bereich für `spf_vm_nachreichen` im Speicher des Laufs
    n64 nachreichen_ende;
    BIS_SegmentFeld(SPF_vm_vtable_init_t) vtable_einträge;
    BIS_SegmentFeld(BIS_text_t) texte;
    n64 globale_bytes;
    n64 text_bereich; // so viele Bytes dahinter gehören Texten, die im Lauf entstehen (Werkbank, `#code`)
    BIS_tabelle_t* bereich_texte; // Text -> Versatz: was dieser Lauf dort angelegt hat, ohne Code; NULL: noch nichts
    const struct SPF_vm_programm_t* symbole_aus; // hat die Globalen des laufenden Stücks (spf/vm_sitzung.c); NULL: dieses
    struct VM_codebaum_t* code_bäume; // gelesene Werte vom Typ `Code` dieses Laufs (spf/vm_code.c)
    g32 haupt_routine_id;
    g32 init_routine_id;
    SPF_sicherheits_modus_e sicherheits_modus;
    g64 umgebung_größe;
    SPF_ir_modul_t* modul; // für die Erreichbarkeit fremder Aufrufe; lebt so lange wie das Programm
    BIS_SegmentFeld(SPF_ir_bibliothek_t) bibliotheken;
};

SPF_vm_programm_t* spf_vm_programm_erstellen(BIS_speicher_t* speicher);
void spf_vm_programm_init(BIS_speicher_t* speicher, SPF_vm_programm_t* programm);

void* spf_vm_übersetzen(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, SPF_diagnostik_t* diagnostik);

SPF_backend_ergebnis_t spf_vm_ausführen(
    BIS_speicher_t* speicher,
    void* artefakt,
    BIS_text_t start_routine,
    SPF_backend_optionen_t optionen);

// Setzt einen angehaltenen Lauf fort; `wert` ist das Ergebnis des fremden Aufrufs, der ihn angehalten hat
SPF_backend_ergebnis_t spf_vm_fortsetzen(SPF_vm_halt_t* halt, n64 wert);

// Was im IR-Modul seit dem Übersetzen dazugekommen ist (Routinen, Texte, Globale, VTables), auch dem laufenden
// Programm geben. Nur, solange es an `ebene` für den Zuschauer steht. Nach `unwahr` nicht noch einmal versuchen:
// das Modul passt dann nicht mehr zum Programm
struct SPF_vm_ebene_t;
w32 spf_vm_nachreichen(
    BIS_speicher_t* speicher, const struct SPF_vm_ebene_t* ebene, SPF_diagnostik_t* diagnostik, BIS_text_t* fehler);

typedef struct SPF_vm_ruf_t
{
    g32 routine_id;
    const n64* argumente;
    g32 argument_anzahl;
    n64 umgebung_adr;
    n64 ergebnis_bytes;              // wie in SPF_backend_optionen_t
    SPF_vm_inspektion_t* zuschauer;  // mit `verschachtelt`
    struct SPF_fremd_t* fremd;       // falls dem Lauf selbst keiner erlaubt ist, weil er keinen erreicht
} SPF_vm_ruf_t;

// Führt eine Routine im angehaltenen Programm aus, über dem Aufrufstapel von `ebene`; danach steht es wie zuvor.
// Das Ergebnis liegt in `speicher`
SPF_backend_ergebnis_t spf_vm_ebene_rufen(
    BIS_speicher_t* speicher, const struct SPF_vm_ebene_t* ebene, const SPF_vm_ruf_t* ruf);

// Beendet den Lauf, zu dem `ebene` gehört, auch wenn alle seine Fäden warten; darf jeder Faden rufen, solange es die Ebene
// gibt. Ohne Wirkung, wenn das Programm keine Fäden starten kann: Dann wartet es in C
void spf_vm_ebene_abbrechen(const struct SPF_vm_ebene_t* ebene);

// Ein Programm, das stückweise wächst und dabei weiterläuft (REPL; SPF_schöpfer_t.fortsetzung). Jedes Stück bringt
// das ganze Programm neu übersetzt mit. Was die Sitzung schon kennt, behält Adresse und Nummer, damit Zeiger,
// Routinenwerte und `dyn` in Variablen und auf der Halde gültig bleiben.
typedef struct SPF_vm_sitzung_t SPF_vm_sitzung_t;

SPF_vm_sitzung_t* spf_vm_sitzung_erstellen(void);
void spf_vm_sitzung_freigeben(SPF_vm_sitzung_t* sitzung);
// Lebt bis zum Freigeben der Sitzung
BIS_speicher_t* spf_vm_sitzung_speicher(SPF_vm_sitzung_t* sitzung);

// Nimmt das nächste Stück auf, übersetzt mit `spf_vm_übersetzen`, und führt dessen `__init` und die Routine
// `start_id` aus. Das Ergebnis liegt in `speicher`. In `artefakt` stehen danach die Plätze der Globalen in der Sitzung
SPF_backend_ergebnis_t spf_vm_sitzung_ausführen(
    BIS_speicher_t* speicher, SPF_vm_sitzung_t* sitzung, void* artefakt, g32 start_id, SPF_backend_optionen_t optionen);
// Nach einem Lauf für `#!`: Die neuen Globalen legt der eigentliche Lauf noch einmal an, mit leerem Speicher
void spf_vm_sitzung_globale_vergessen(SPF_vm_sitzung_t* sitzung);
// Danach: Gehört das Stück ab jetzt zum Programm? Sonst vergisst die Sitzung die Namen daraus, denn das nächste darf
// sie neu vergeben. Was schon darauf zeigt, bleibt gültig
void spf_vm_sitzung_abschließen(SPF_vm_sitzung_t* sitzung, w32 behalten);

#define SPF_VM_DEZIMAL_TEXT 128 // Platz für den längsten Text samt Endzeichen

// Kürzester Text, der wieder dieselbe Kommazahl ergibt, in der Schreibweise von `#ausgabe` (`10,0`)
void spf_vm_dezimal_text(char* b, d64 w, w32 einfach);

void spf_vm_fehler_ausgeben(BIS_text_t text, SPF_backend_stelle_t stelle, FILE* ausgabe);

SPF_backend_t spf_vm_backend(void);

#endif
