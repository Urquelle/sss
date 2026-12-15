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
#include "spf/opt.c"
#include "spf/hlsl.c"
#include "spf/senker.c"
#include "spf/vm.c"
#include "spf/x64_kodierer.c"
#include "spf/vm_fremd.c"
#include "spf/x64_regalloc.c"
#include "spf/x64_objekt.c"
#include "spf/x64.c"
#include "spf/comptime.c"
#include "spf/bedingt.c"
#include "spf/parallel.c"
#include "spf/verzeichnis.c"
#include "spf/dokumentation.c"
#include "spf/lsp.c"
#include "spf/syntaxdatei.c"
#include "spf/c_dekl.c"
#include "spf/repl.c"
#include "spf/bau.c"
#include "spf/werkbank.c"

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
#include "selbst_prüfungen.c"
#include "erstellungszeit_prüfungen.c"
#include "stdlib_prüfungen.c"
#include "namen_prüfungen.c"
#include "bedingt_prüfungen.c"
#include "atomar_prüfungen.c"
#include "opt_prüfungen.c"
#include "parallel_prüfungen.c"
#include "lsp_prüfungen.c"
#include "fuzz_prüfungen.c"
#include "werkbank_prüfungen.c"

int main(void)
{
    BIS_betriebssystem_t bs = bis_bs();
    bis_bs_konsole_init(&bs);

    n64 start_ns = bis_bs_zeit_ns(&bs);

    BIS_speicher_t speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t schöpfer = spf_schöpfer(&speicher, &speicher, bs);

    fprintf(stdout, "\n--- Speicher Prüfungen ---\n");
    Speicher_Prüfer sp_prüfer = speicher_prüfer();
    speicher_prüfer_alle_prüfungen_ausführen(&speicher, &sp_prüfer, stdout);

    fprintf(stdout, "\n--- Betriebssystem (OS-Abstraktion) Prüfungen ---\n");
    BS_Prüfer os_prüfer = bs_prüfer();
    bs_prüfer_alle_prüfungen_ausführen(&speicher, &bs, &os_prüfer, stdout);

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

    fprintf(stdout, "\n--- Ereignis- & Hook-System Prüfungen ---\n");
    Ereignis_Prüfer ev_prüfer = ereignis_prüfer();
    ereignis_prüfer_alle_prüfungen_ausführen(&schöpfer, &ev_prüfer, stdout);

    fprintf(stdout, "\n--- SSA-IR, Bytecode-VM, Comptime (#!) & REPL Prüfungen ---\n");
    IR_VM_Prüfer vm_prüfer = ir_vm_prüfer();
    ir_vm_prüfer_alle_prüfungen_ausführen(&schöpfer, &vm_prüfer, stdout);

    fprintf(stdout, "\n--- Natives x86-64-Backend (Kodierer, Linear-Scan, COFF/ELF64 & E2E-Parität) ---\n");
    X64_Prüfer x64_pr = x64_prüfer();
    x64_prüfer_alle_prüfungen_ausführen(&schöpfer, &x64_pr, stdout);

    fprintf(stdout, "\n--- Fremdschnittstelle (FFI) Prüfungen ---\n");
    Fremd_Prüfer fremd_pr = fremd_prüfer();
    fremd_prüfer_alle_prüfungen_ausführen(&schöpfer, &fremd_pr, stdout);

    fprintf(stdout, "\n--- Routinenwert-Prüfungen ---\n");
    Routinenwert_Prüfer rw_pr = routinenwert_prüfer();
    routinenwert_prüfer_alle_prüfungen_ausführen(&schöpfer, &rw_pr, stdout);

    fprintf(stdout, "\n--- Prüfungen der ?-Parameter ---\n");
    Polymorphie_Prüfer poly_pr = polymorphie_prüfer();
    polymorphie_prüfer_alle_prüfungen_ausführen(&schöpfer, &poly_pr, stdout);

    fprintf(stdout, "\n--- Überladungs-Prüfungen ---\n");
    Überladung_Prüfer überladung_pr = überladung_prüfer();
    überladung_prüfer_alle_prüfungen_ausführen(&schöpfer, &überladung_pr, stdout);

    fprintf(stdout, "\n--- Selbstwahrnehmung-Prüfungen ---\n");
    Selbst_Prüfer selbst_pr = selbst_prüfer();
    selbst_prüfer_alle_prüfungen_ausführen(&schöpfer, &selbst_pr, stdout);

    fprintf(stdout, "\n--- Erstellungszeit-Werte (#!) Prüfungen ---\n");
    Erstellungszeit_Prüfer ez_pr = erstellungszeit_prüfer();
    erstellungszeit_prüfer_alle_prüfungen_ausführen(&schöpfer, &ez_pr, stdout);

    fprintf(stdout, "\n--- Standardbibliothek-Prüfungen ---\n");
    Stdlib_Prüfer sl_pr = stdlib_prüfer();
    stdlib_prüfer_alle_prüfungen_ausführen(&schöpfer, &sl_pr, stdout);

    fprintf(stdout, "\n--- Namen-Prüfungen ---\n");
    Namen_Prüfer namen_pr = namen_prüfer();
    namen_prüfer_alle_prüfungen_ausführen(&schöpfer, &namen_pr, stdout);

    fprintf(stdout, "\n--- Bedingte Übersetzung (#wenn) Prüfungen ---\n");
    Bedingt_Prüfer bed_pr = bedingt_prüfer();
    bedingt_prüfer_alle_prüfungen_ausführen(&schöpfer, &bed_pr, stdout);

    fprintf(stdout, "\n--- Atomare Operationen & #eingebaut Prüfungen ---\n");
    Atomar_Prüfer atom_pr = atomar_prüfer();
    atomar_prüfer_alle_prüfungen_ausführen(&schöpfer, &atom_pr, stdout);

    fprintf(stdout, "\n--- SSA-IR Optimierungs-Prüfungen (Block-Parameter, Mem2Reg, Folding, DCE, Inlining) ---\n");
    Opt_Prüfer op_prüfer = opt_prüfer();
    opt_prüfer_alle_prüfungen_ausführen(&schöpfer, &op_prüfer, stdout);

    fprintf(stdout, "\n--- Nebenläufigkeit, Parallele Pipeline & JSON Prüfungen ---\n");
    Parallel_Prüfer par_prüfer = parallel_prüfer();
    parallel_prüfer_alle_prüfungen_ausführen(&schöpfer, &par_prüfer, stdout);

    fprintf(stdout, "\n--- Language-Server (LSP) Prüfungen ---\n");
    LSP_Prüfer ls_prüfer = lsp_prüfer();
    lsp_prüfer_alle_prüfungen_ausführen(&schöpfer, &ls_prüfer, stdout);

    fprintf(stdout, "\n--- Fuzzing & Robustheits-Prüfungen ---\n");
    Fuzz_Prüfer fz_prüfer = fuzz_prüfer();
    fuzz_prüfer_alle_prüfungen_ausführen(&speicher, &bs, &fz_prüfer, stdout);

    fprintf(stdout, "\n--- Werkbank ---\n");
    Werkbank_Prüfer wb_pr = werkbank_prüfer();
    werkbank_prüfer_alle_prüfungen_ausführen(&bs, &wb_pr, stdout);

    int gesamt_ausgeführt =
        sp_prüfer.prüfungen_ausgeführt +
        os_prüfer.prüfungen_ausgeführt +
        txt_prüfer.prüfungen_ausgeführt +
        fld_prüfer.prüfungen_ausgeführt +
        sf_prüfer.prüfungen_ausgeführt +
        stp_prüfer.prüfungen_ausgeführt +
        tab_prüfer.prüfungen_ausgeführt +
        lex_prüfer.prüfungen_ausgeführt +
        syn_prüfer.prüfungen_ausgeführt +
        sem_prüfer.prüfungen_ausgeführt +
        mod_prüfer.prüfungen_ausgeführt +
        ev_prüfer.prüfungen_ausgeführt +
        vm_prüfer.prüfungen_ausgeführt +
        x64_pr.prüfungen_ausgeführt +
        fremd_pr.prüfungen_ausgeführt +
        rw_pr.prüfungen_ausgeführt +
        poly_pr.prüfungen_ausgeführt +
        überladung_pr.prüfungen_ausgeführt +
        selbst_pr.prüfungen_ausgeführt +
        ez_pr.prüfungen_ausgeführt +
        sl_pr.prüfungen_ausgeführt +
        namen_pr.prüfungen_ausgeführt +
        bed_pr.prüfungen_ausgeführt +
        atom_pr.prüfungen_ausgeführt +
        op_prüfer.prüfungen_ausgeführt +
        par_prüfer.prüfungen_ausgeführt +
        ls_prüfer.prüfungen_ausgeführt +
        fz_prüfer.prüfungen_ausgeführt +
        wb_pr.prüfungen_ausgeführt;

    int gesamt_bestanden =
        sp_prüfer.prüfungen_bestanden +
        os_prüfer.prüfungen_bestanden +
        txt_prüfer.prüfungen_bestanden +
        fld_prüfer.prüfungen_bestanden +
        sf_prüfer.prüfungen_bestanden +
        stp_prüfer.prüfungen_bestanden +
        tab_prüfer.prüfungen_bestanden +
        lex_prüfer.prüfungen_bestanden +
        syn_prüfer.prüfungen_bestanden +
        sem_prüfer.prüfungen_bestanden +
        mod_prüfer.prüfungen_bestanden +
        ev_prüfer.prüfungen_bestanden +
        vm_prüfer.prüfungen_bestanden +
        x64_pr.prüfungen_bestanden +
        fremd_pr.prüfungen_bestanden +
        rw_pr.prüfungen_bestanden +
        poly_pr.prüfungen_bestanden +
        überladung_pr.prüfungen_bestanden +
        selbst_pr.prüfungen_bestanden +
        ez_pr.prüfungen_bestanden +
        sl_pr.prüfungen_bestanden +
        namen_pr.prüfungen_bestanden +
        bed_pr.prüfungen_bestanden +
        atom_pr.prüfungen_bestanden +
        op_prüfer.prüfungen_bestanden +
        par_prüfer.prüfungen_bestanden +
        ls_prüfer.prüfungen_bestanden +
        fz_prüfer.prüfungen_bestanden +
        wb_pr.prüfungen_bestanden;

    n64 ende_ns = bis_bs_zeit_ns(&bs);
    fprintf(stdout, "\n========================================\n");
    fprintf(stdout, "Gesamtergebnis: %d/%d Prüfungen bestanden (%.2f ms)\n",
        gesamt_bestanden, gesamt_ausgeführt, bis_bs_zeit_differenz_ms(start_ns, ende_ns));
    fprintf(stdout, "========================================\n");

    bis_speicher_arena_zerstören(&speicher);

    return gesamt_bestanden == gesamt_ausgeführt ? 0 : 1;
}
