#include "basis/speicher.h"
#include "basis/text.h"
#include "basis/feld.h"
#include "kmp/glied.h"

#include "makros.h"

#include <stdio.h>

typedef struct Lexer_Prüfer Lexer_Prüfer;
typedef Prüfung_Ergebnis (Lexer_Prüfung)(BSS_speicher_t* speicher, Lexer_Prüfer* lp);

struct Lexer_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Lexer_Prüfer lexer_prüfer(void);
BSS_Feld(KMP_glied_t) lexer_prüfer_lex(BSS_speicher_t* speicher, Lexer_Prüfer* lp, BSS_text_t eingabe);
void lexer_prüfer_aufräumen(Lexer_Prüfer* lp, BSS_Feld(KMP_glied_t)* erg);
void lexer_prüfer_ausführen(BSS_speicher_t* speicher, Lexer_Prüfer* prüfer, BSS_text_t name, Lexer_Prüfung* prüfung, FILE* ausgabe);

Prüfung_Ergebnis lexer_prüfer_einfache_glieder_prüfen(BSS_speicher_t* speicher, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_zusammengesetzte_glieder_prüfen(BSS_speicher_t* speicher, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_nummern_prüfen(BSS_speicher_t* speicher, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_bezeichner_prüfen(BSS_speicher_t* speicher, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_text_prüfen(BSS_speicher_t* speicher, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_kommentare_prüfen(BSS_speicher_t* speicher, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_dateiende_prüfen(BSS_speicher_t* speicher, Lexer_Prüfer* lp);
void lexer_prüfer_alle_prüfungen_ausführen(BSS_speicher_t* speicher, Lexer_Prüfer* prüfer, FILE* ausgabe);

