#include "bis/speicher.c"
#include "bis/text.c"
#include "bis/tabelle.c"
#include "bis/intern.c"
#include "bis/feld.c"
#include "bis/segment_feld.c"
#include "bis/kette.c"
#include "bis/wert.c"
#include "bis/paar.c"
#include "bis/stapel.c"
#include "bis/bs.c"
#include "bis/pool.c"
#include "bis/json.c"
#include "dst/eingabe.c"
#include "spf/quelle.c"
#include "spf/spanne.c"
#include "spf/fehler.c"
#include "spf/ereignis.c"
#include "spf/diagnostik.c"
#include "spf/zeichen.c"
#include "spf/glied.c"
#include "spf/lexer.c"
#include "spf/syntax.c"
#include "spf/asb.c"
#include "spf/asb_kinder.c"
#include "spf/semantik.c"
#include "spf/erweiterung.c"
#include "spf/datentyp.c"
#include "spf/symbol.c"
#include "spf/zone.c"
#include "spf/schöpfer.c"
#include "spf/modul.c"
#include "spf/ir.c"
#include "spf/ir_streng.c"
#include "spf/opt.c"
#include "spf/hlsl.c"
#include "spf/senker.c"
#include "spf/vm.c"
#include "spf/x64_kodierer.c"
#include "spf/x64_vektor.c"
#include "spf/vm_fremd.c"
#include "spf/x64_auswahl.c"
#include "spf/x64_regalloc.c"
#include "spf/x64_objekt.c"
#include "spf/x64.c"
#include "spf/comptime.c"
#include "spf/einfügung.c"
#include "spf/bedingt.c"
#include "spf/anpassen.c"
#include "spf/parallel.c"
#include "spf/verzeichnis.c"
#include "spf/dokumentation.c"
#include "spf/lsp.c"
#include "spf/x64_inspektion.c"
#include "spf/syntaxdatei.c"
#include "spf/c_dekl.c"
#include "spf/repl.c"
#include "spf/bau.c"
#include "spf/werkbank.c"
#include "spf/inspektor.c"

#include "speicher_prüfungen.c"
#include "bs_prüfungen.c"
#include "text_prüfungen.c"
#include "feld_prüfungen.c"
#include "segment_feld_prüfungen.c"
#include "stapel_prüfungen.c"
#include "tabelle_prüfungen.c"
#include "lexer_prüfungen.c"
#include "syntax_prüfungen.c"
#include "semantik_prüfungen.c"
#include "modul_prüfungen.c"
#include "ereignis_prüfungen.c"
#include "ir_vm_prüfungen.c"
#include "x64_prüfungen.c"
#include "fremd_prüfungen.c"
#include "routinenwert_prüfungen.c"
#include "polymorphie_prüfungen.c"
#include "überladung_prüfungen.c"
#include "bündel_prüfungen.c"
#include "selbst_prüfungen.c"
#include "erstellungszeit_prüfungen.c"
#include "stdlib_prüfungen.c"
#include "namen_prüfungen.c"
#include "bedingt_prüfungen.c"
#include "atomar_prüfungen.c"
#include "opt_prüfungen.c"
#include "parallel_prüfungen.c"
#include "lsp_prüfungen.c"
#include "einfügen_prüfungen.c"
#include "fuzz_prüfungen.c"
#include "werkbank_prüfungen.c"
#include "erweiterung_prüfungen.c"
#include "inspektion_prüfungen.c"
#include "eingabe_prüfungen.c"

// Jeder Abschnitt baut seinen Prüfer selbst und zählt in `erg`
typedef struct QS_abschnitt_kontext_t QS_abschnitt_kontext_t;
struct QS_abschnitt_kontext_t
{
    BIS_betriebssystem_t bs;
    BIS_speicher_t speicher;
    SPF_schöpfer_t schöpfer;
    int ausgeführt;
    int bestanden;
};

#define QS_ABSCHNITT(Typ, prüfer_name, ...) \
    static void \
    qs_abschnitt_##prüfer_name(QS_abschnitt_kontext_t* k) \
    { \
        Typ p = prüfer_name(); \
        prüfer_name##_alle_prüfungen_ausführen(__VA_ARGS__, &p, stdout); \
        k->ausgeführt += p.prüfungen_ausgeführt; \
        k->bestanden += p.prüfungen_bestanden; \
    }

QS_ABSCHNITT(Speicher_Prüfer, speicher_prüfer, &k->speicher)
QS_ABSCHNITT(BS_Prüfer, bs_prüfer, &k->speicher, &k->bs)
QS_ABSCHNITT(Text_Prüfer, text_prüfer, &k->speicher)
QS_ABSCHNITT(Feld_Prüfer, feld_prüfer, &k->speicher)
QS_ABSCHNITT(SegmentFeld_Prüfer, segment_feld_prüfer, &k->speicher)
QS_ABSCHNITT(Stapel_Prüfer, stapel_prüfer, &k->speicher)
QS_ABSCHNITT(Tabelle_Prüfer, tabelle_prüfer, &k->schöpfer)
QS_ABSCHNITT(Lexer_Prüfer, lexer_prüfer, &k->schöpfer)
QS_ABSCHNITT(Syntax_Prüfer, syntax_prüfer, &k->schöpfer)
QS_ABSCHNITT(Semantik_Prüfer, semantik_prüfer, &k->schöpfer)
QS_ABSCHNITT(Modul_Prüfer, modul_prüfer, &k->schöpfer)
QS_ABSCHNITT(Ereignis_Prüfer, ereignis_prüfer, &k->schöpfer)
QS_ABSCHNITT(IR_VM_Prüfer, ir_vm_prüfer, &k->schöpfer)
QS_ABSCHNITT(X64_Prüfer, x64_prüfer, &k->schöpfer)
QS_ABSCHNITT(Fremd_Prüfer, fremd_prüfer, &k->schöpfer)
QS_ABSCHNITT(Routinenwert_Prüfer, routinenwert_prüfer, &k->schöpfer)
QS_ABSCHNITT(Polymorphie_Prüfer, polymorphie_prüfer, &k->schöpfer)
QS_ABSCHNITT(Überladung_Prüfer, überladung_prüfer, &k->schöpfer)
QS_ABSCHNITT(Bündel_Prüfer, bündel_prüfer, &k->schöpfer)
QS_ABSCHNITT(Selbst_Prüfer, selbst_prüfer, &k->schöpfer)
QS_ABSCHNITT(Erstellungszeit_Prüfer, erstellungszeit_prüfer, &k->schöpfer)
QS_ABSCHNITT(Stdlib_Prüfer, stdlib_prüfer, &k->schöpfer)
QS_ABSCHNITT(Namen_Prüfer, namen_prüfer, &k->schöpfer)
QS_ABSCHNITT(Bedingt_Prüfer, bedingt_prüfer, &k->schöpfer)
QS_ABSCHNITT(Einfügen_Prüfer, einfügen_prüfer, &k->schöpfer)
QS_ABSCHNITT(Atomar_Prüfer, atomar_prüfer, &k->schöpfer)
QS_ABSCHNITT(Opt_Prüfer, opt_prüfer, &k->schöpfer)
QS_ABSCHNITT(Parallel_Prüfer, parallel_prüfer, &k->schöpfer)
QS_ABSCHNITT(LSP_Prüfer, lsp_prüfer, &k->schöpfer)
QS_ABSCHNITT(Fuzz_Prüfer, fuzz_prüfer, &k->speicher, &k->bs)
QS_ABSCHNITT(Werkbank_Prüfer, werkbank_prüfer, &k->bs)
QS_ABSCHNITT(Erweiterung_Prüfer, erweiterung_prüfer, &k->bs)
QS_ABSCHNITT(Inspektion_Prüfer, inspektion_prüfer, &k->schöpfer)
QS_ABSCHNITT(Eingabe_Prüfer, eingabe_prüfer, &k->bs)

typedef struct QS_abschnitt_t QS_abschnitt_t;
struct QS_abschnitt_t
{
    const char* titel;
    void (*Ausführen)(QS_abschnitt_kontext_t* kontext);
    // Je Prüfung ein Prozess; das verlangt eigene Dateinamen je Prüfung. Sonst läuft der Abschnitt am Stück
    w32 einzeln;
    int anspruch; // QS_anspruch_e, für den Abschnitt am Stück
};

// Abschnitte laufen nebeneinander: keine zwei dürfen dieselbe Datei in e/ schreiben
static const QS_abschnitt_t qs_abschnitte[] = {
    { "Speicher Prüfungen", qs_abschnitt_speicher_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Betriebssystem (OS-Abstraktion) Prüfungen", qs_abschnitt_bs_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Text Prüfungen", qs_abschnitt_text_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Feld Prüfungen", qs_abschnitt_feld_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "SegmentFeld Prüfungen", qs_abschnitt_segment_feld_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Stapel & Kette Prüfungen", qs_abschnitt_stapel_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Tabelle, Interning, Quelle & Diagnostik Prüfungen", qs_abschnitt_tabelle_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Lexer Prüfungen", qs_abschnitt_lexer_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Syntax Prüfungen", qs_abschnitt_syntax_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Semantik Prüfungen", qs_abschnitt_semantik_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Modulsystem Prüfungen", qs_abschnitt_modul_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Ereignis- & Hook-System Prüfungen", qs_abschnitt_ereignis_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "SSA-IR, Bytecode-VM, Comptime (#!) & REPL Prüfungen", qs_abschnitt_ir_vm_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Natives x86-64-Backend (Kodierer, Linear-Scan, COFF/ELF64 & E2E-Parität)", qs_abschnitt_x64_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Fremdschnittstelle (FFI) Prüfungen", qs_abschnitt_fremd_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Routinenwert-Prüfungen", qs_abschnitt_routinenwert_prüfer, false, QS_ANSPRUCH_MITTEL },
    { "Prüfungen der ?-Parameter", qs_abschnitt_polymorphie_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Überladungs-Prüfungen", qs_abschnitt_überladung_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Bündel-Prüfungen (SIMD)", qs_abschnitt_bündel_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Selbstwahrnehmung-Prüfungen", qs_abschnitt_selbst_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Erstellungszeit-Werte (#!) Prüfungen", qs_abschnitt_erstellungszeit_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Standardbibliothek-Prüfungen", qs_abschnitt_stdlib_prüfer, true, QS_ANSPRUCH_NORMAL },
    { "Namen-Prüfungen", qs_abschnitt_namen_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Bedingte Übersetzung (#wenn) Prüfungen", qs_abschnitt_bedingt_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Eingefügter Code (#einfügen) Prüfungen", qs_abschnitt_einfügen_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Atomare Operationen & #eingebaut Prüfungen", qs_abschnitt_atomar_prüfer, true, QS_ANSPRUCH_NORMAL },
    { "SSA-IR Optimierungs-Prüfungen (Block-Parameter, Mem2Reg, Folding, DCE, Inlining)", qs_abschnitt_opt_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Nebenläufigkeit, Parallele Pipeline & JSON Prüfungen", qs_abschnitt_parallel_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Language-Server (LSP) Prüfungen", qs_abschnitt_lsp_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Fuzzing & Robustheits-Prüfungen", qs_abschnitt_fuzz_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Werkbank", qs_abschnitt_werkbank_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Erweiterungen", qs_abschnitt_erweiterung_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Inspektion", qs_abschnitt_inspektion_prüfer, false, QS_ANSPRUCH_NORMAL },
    { "Zeileneditor & Farben der REPL", qs_abschnitt_eingabe_prüfer, false, QS_ANSPRUCH_NORMAL },
};

#include "verteiler.c"

#if defined(BIS_HAT_ASAN)
// ASan gibt jeder Faser einen zweiten Stapel, um Zugriffe auf verlassene Rahmen zu finden. In voller Größe (2^20) belegt die
// Prüfung von std/faser damit über 12 GiB; der CI ging der Speicher aus, und das System beendete auch mal Clang. So sind es
// unter 1 GiB, gefunden werden die Zugriffe trotzdem
const char* __asan_default_options(void);
const char*
__asan_default_options(void)
{
    return "max_uar_stack_size_log=16";
}
#endif

int main(int argc, char** argv)
{
    return qs_verteiler_starten(argc, argv);
}
