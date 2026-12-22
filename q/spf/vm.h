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
    w32 ist_c_zeiger;     // `fremd (…)`: ohne Symbol, die Adresse steht im Register `a` des Aufrufs
    n8* parameter_stapel; // nur bei C-Routinen mit zerlegter Schablone: Parameter geht immer auf den Stapel
    g32 rückgabe_anzahl;  // Schablone in Registern: so viele Achtbyte; das letzte Aufrufargument ist der Puffer
    n8 rückgabe_klassen[2]; // 1 = INTEGER (RAX, RDX), 2 = SSE (XMM0, XMM1)
    BIS_text_t fremd_symbol;
    g32 fremd_bibliothek;
    SPF_ir_typ_e* parameter_typen; // nur bei C-Routinen
};

typedef struct SPF_vm_vtable_init_t
{
    n64 versatz;
    g64 routine_id;
} SPF_vm_vtable_init_t;

struct SPF_vm_programm_t
{
    BIS_SegmentFeld(SPF_vm_befehl_t) befehle;
    BIS_SegmentFeld(SPF_ir_ort_t) orte; // zu befehle: woraus jeder entstand
    BIS_SegmentFeld(SPF_vm_routine_t) routinen;
    BIS_tabelle_t* routinen_nach_name;
    BIS_SegmentFeld(g32) aufruf_argumente;
    BIS_SegmentFeld(SPF_ir_typ_e) aufruf_argument_typen; // zu aufruf_argumente: IR-Typ jedes Arguments
    BIS_SegmentFeld(n64) global_versätze;
    BIS_SegmentFeld(n64) vtable_versätze;
    BIS_SegmentFeld(n64) text_versätze;
    n64 text_verbunde; // je Text im Pool ein Verbund { daten; länge } ab diesem Versatz
    BIS_SegmentFeld(SPF_vm_vtable_init_t) vtable_einträge;
    BIS_SegmentFeld(BIS_text_t) texte;
    n64 globale_bytes;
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

void spf_vm_fehler_ausgeben(BIS_text_t text, SPF_backend_stelle_t stelle, FILE* ausgabe);

SPF_backend_t spf_vm_backend(void);

#endif
