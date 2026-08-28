#include "bis/speicher.c"
#include "bis/text.c"
#include "bis/feld.c"
#include "bis/kette.c"
#include "bis/wert.c"
#include "bis/paar.c"
#include "bis/stapel.c"
#include "bis/bs.c"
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
#include "spf/transformator.c"

#include "speicher_prüfungen.c"
#include "text_prüfungen.c"
#include "feld_prüfungen.c"
#include "lexer_prüfungen.c"
#include "syntax_prüfungen.c"
#include "semantik_prüfungen.c"

#include <windows.h>

int main()
{
    SetConsoleOutputCP(CP_UTF8);

    BIS_speicher_t speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebisystem_t bs = bis_bs();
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

    fprintf(stdout, "\n--- Lexer Prüfungen ---\n");
    Lexer_Prüfer lex_prüfer = lexer_prüfer();
    lexer_prüfer_alle_prüfungen_ausführen(&schöpfer, &lex_prüfer, stdout);

    fprintf(stdout, "\n--- Syntax Prüfungen ---\n");
    Syntax_Prüfer syn_prüfer = syntax_prüfer();
    syntax_prüfer_alle_prüfungen_ausführen(&schöpfer, &syn_prüfer, stdout);

    fprintf(stderr, "\n--- Vor Semantik Prüfungen ---\n");
    fprintf(stdout, "\n--- Semantik Prüfungen ---\n");
    fflush(stdout);
    Semantik_Prüfer sem_prüfer = semantik_prüfer();
    fprintf(stderr, "--- Prüfer erstellt ---\n");
    semantik_prüfer_alle_prüfungen_ausführen(&schöpfer, &sem_prüfer, stdout);

    return 0;
}
