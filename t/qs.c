#include "basis/speicher.c"
#include "basis/text.c"
#include "basis/feld.c"
#include "kmp/spanne.c"
#include "kmp/fehler.c"
#include "kmp/diagnostik.c"
#include "kmp/zeichen.c"
#include "kmp/glied.c"
#include "kmp/lexer.c"
#include "kmp/syntax.c"
#include "kmp/asb.c"
#include "kmp/datentyp.c"
#include "kmp/symbol.c"
#include "kmp/zone.c"

#include "text_prüfungen.c"
#include "feld_prüfungen.c"
#include "lexer_prüfungen.c"
#include "syntax_prüfungen.c"

#include <windows.h>

int main()
{
    SetConsoleOutputCP(CP_UTF8);

    BSS_speicher_t speicher = bss_speicher_arena();

    fprintf(stdout, "\n--- Text Prüfungen ---\n");
    Text_Prüfer txt_prüfer = text_prüfer();
    text_prüfer_alle_prüfungen_ausführen(&speicher, &txt_prüfer, stdout);

    fprintf(stdout, "\n--- Feld Prüfungen ---\n");
    Feld_Prüfer fld_prüfer = feld_prüfer();
    feld_prüfer_alle_prüfungen_ausführen(&speicher, &fld_prüfer, stdout);

    fprintf(stdout, "\n--- Lexer Prüfungen ---\n");
    Lexer_Prüfer lex_prüfer = lexer_prüfer();
    lexer_prüfer_alle_prüfungen_ausführen(&speicher, &lex_prüfer, stdout);

    fprintf(stdout, "\n--- Syntax Prüfungen ---\n");
    Syntax_Prüfer syn_prüfer = syntax_prüfer();
    syntax_prüfer_alle_prüfungen_ausführen(&speicher, &syn_prüfer, stdout);

    return 0;
}
