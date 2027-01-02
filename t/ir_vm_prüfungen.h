#ifndef __QS_IR_VM_PRÜFUNGEN_H__
#define __QS_IR_VM_PRÜFUNGEN_H__

#include "spf/schöpfer.h"
#include "makros.h"

#include <stdio.h>

typedef struct IR_VM_Prüfer IR_VM_Prüfer;
typedef Prüfung_Ergebnis (IR_VM_Prüfung)(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);

struct IR_VM_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

IR_VM_Prüfer ir_vm_prüfer(void);
void ir_vm_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer, FILE* ausgabe);

Prüfung_Ergebnis ir_vm_prüfer_mit_felder_methoden_parameter_und_module_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_mit_fehlerfälle_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_einbettung_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_einbettung_fehlerfälle_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_text_bytes_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_variadisch_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_formatierung_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_zahlliterale_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_literaltyp_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_128_bit_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_debug_ausgabe_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_verifier_gültig_und_fehler_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_arithmetik_und_dezimal_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_short_circuit_logik_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_kontrollfluss_und_weiche_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_rekursion_fakultät_und_fibonacci_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_schablonen_kompositum_und_mutation_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_felder_und_zeiger_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_final_defer_lifo_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_modul_übergreifend_ausführen_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_comptime_ausführen_und_fuel_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_comptime_anfangswerte_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_comptime_ohne_ergebnis_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_comptime_module_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_einheit_als_argument_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_laufzeit_sicherheit_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_repl_sitzung_und_fehler_reset_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_repl_fasern_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_repl_ein_faden_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_repl_zustand_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_repl_vorspann_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_variante_tagged_union_und_weiche_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_weiche_bereiche_text_schablone_und_kurzformen_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_mehrfach_rückgabe_register_und_bindung_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_benamte_rückgabe_und_oder_ergo_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_rückgabe_standards_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_anfangswert_variante_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_bereich_typ_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_impl_vertrag_und_dyn_dispatch_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_generiks_monomorph_und_typ_alias_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_speicher_sicherheit_und_modi_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_ausgabe_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_schleifen_speicher_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_hauptfaden_speicher_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_feldstandards_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_umgebung_und_mit_umgebung_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_speicherwirt_und_ea_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_h1_speicher_intrinsics_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_h2_mit_index_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_h3_iterator_für_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_h5_oder_ergo_erweitert_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_stdlib_stufe1_kern_speicher_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_mit_block_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_mit_block_fehlerfälle_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_vereinigung_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_vereinigung_fehlerfälle_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_typkonstanten_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_globale_kreise_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_variante_ganzzahl_umwandlung_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);
Prüfung_Ergebnis ir_vm_prüfer_jit_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer);

#endif
