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
#include "spf/semantik.c"
#include "spf/datentyp.c"
#include "spf/symbol.c"
#include "spf/zone.c"
#include "spf/schöpfer.c"
#include "spf/modul.c"
#include "spf/ir.c"
#include "spf/senker.c"
#include "spf/vm.c"
#include "spf/comptime.c"
#include "spf/repl.c"

#include "speicher_prüfungen.c"
#include "text_prüfungen.c"
#include "feld_prüfungen.c"
#include "segment_feld_prüfungen.c"
#include "stapel_prüfungen.c"
#include "tabelle_prüfungen.c"
#include "lexer_prüfungen.c"
#include "syntax_prüfungen.c"
#include "semantik_prüfungen.c"
#include "modul_prüfungen.c"
#include "ir_vm_prüfungen.c"

#if defined(_WIN32)
#include <windows.h>
#endif

int main(void)
{
#if defined(_WIN32)
    SetConsoleOutputCP(CP_UTF8);
#endif

    BIS_speicher_t speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
    SPF_schöpfer_t schöpfer = spf_schöpfer(&speicher, &speicher, bs);

    fprintf(stdout, "\n--- Speicher Prüfungen ---\n");
    Speicher_Prüfer sp_prüfer = speicher_prüfer();
    speicher_prüfer_alle_prüfungen_ausführen(&speicher, &sp_prüfer, stdout);

    fprintf(stdout, "\n--- Text Prüfungen ---\n");
    Text_Prüfer txt_prüfer = text_prüfer();
    text_prüfer_alle_prüfungen_ausführen(&speicher, &txt_prüfer, stdout);

    fprintf(stdout, "\n--- Feld Prüfungen ---\n");
    Feld_Prüfer fld_prüfer = feld_prüfer();
    feld_prüfer_alle_prüfungen_ausführen(&speicher, &fld_prüfer, stdout);

    fprintf(stdout, "\n--- SegmentFeld Prüfungen ---\n");
    SegmentFeld_Prüfer sf_prüfer = segment_feld_prüfer();
    segment_feld_prüfer_alle_prüfungen_ausführen(&speicher, &sf_prüfer, stdout);

    fprintf(stdout, "\n--- Stapel & Kette Prüfungen ---\n");
    Stapel_Prüfer stp_prüfer = stapel_prüfer();
    stapel_prüfer_alle_prüfungen_ausführen(&speicher, &stp_prüfer, stdout);

    fprintf(stdout, "\n--- Tabelle, Interning, Quelle & Diagnostik Prüfungen ---\n");
    Tabelle_Prüfer tab_prüfer = tabelle_prüfer();
    tabelle_prüfer_alle_prüfungen_ausführen(&schöpfer, &tab_prüfer, stdout);

    fprintf(stdout, "\n--- Lexer Prüfungen ---\n");
    Lexer_Prüfer lex_prüfer = lexer_prüfer();
    lexer_prüfer_alle_prüfungen_ausführen(&schöpfer, &lex_prüfer, stdout);

    fprintf(stdout, "\n--- Syntax Prüfungen ---\n");
    Syntax_Prüfer syn_prüfer = syntax_prüfer();
    syntax_prüfer_alle_prüfungen_ausführen(&schöpfer, &syn_prüfer, stdout);

    fprintf(stdout, "\n--- Semantik Prüfungen ---\n");
    Semantik_Prüfer sem_prüfer = semantik_prüfer();
    semantik_prüfer_alle_prüfungen_ausführen(&schöpfer, &sem_prüfer, stdout);

    fprintf(stdout, "\n--- Modulsystem Prüfungen ---\n");
    Modul_Prüfer mod_prüfer = modul_prüfer();
    modul_prüfer_alle_prüfungen_ausführen(&schöpfer, &mod_prüfer, stdout);

    fprintf(stdout, "\n--- SSA-IR, Bytecode-VM, Comptime (#!) & REPL Prüfungen ---\n");
    IR_VM_Prüfer vm_prüfer = ir_vm_prüfer();
    ir_vm_prüfer_alle_prüfungen_ausführen(&schöpfer, &vm_prüfer, stdout);

    int gesamt_ausgeführt =
        sp_prüfer.prüfungen_ausgeführt +
        txt_prüfer.prüfungen_ausgeführt +
        fld_prüfer.prüfungen_ausgeführt +
        sf_prüfer.prüfungen_ausgeführt +
        stp_prüfer.prüfungen_ausgeführt +
        tab_prüfer.prüfungen_ausgeführt +
        lex_prüfer.prüfungen_ausgeführt +
        syn_prüfer.prüfungen_ausgeführt +
        sem_prüfer.prüfungen_ausgeführt +
        mod_prüfer.prüfungen_ausgeführt +
        vm_prüfer.prüfungen_ausgeführt;

    int gesamt_bestanden =
        sp_prüfer.prüfungen_bestanden +
        txt_prüfer.prüfungen_bestanden +
        fld_prüfer.prüfungen_bestanden +
        sf_prüfer.prüfungen_bestanden +
        stp_prüfer.prüfungen_bestanden +
        tab_prüfer.prüfungen_bestanden +
        lex_prüfer.prüfungen_bestanden +
        syn_prüfer.prüfungen_bestanden +
        sem_prüfer.prüfungen_bestanden +
        mod_prüfer.prüfungen_bestanden +
        vm_prüfer.prüfungen_bestanden;

    fprintf(stdout, "\n========================================\n");
    fprintf(stdout, "Gesamtergebnis: %d/%d Prüfungen bestanden\n", gesamt_bestanden, gesamt_ausgeführt);
    fprintf(stdout, "========================================\n");

    bis_speicher_arena_zerstören(&speicher);

    return gesamt_bestanden == gesamt_ausgeführt ? 0 : 1;
}
