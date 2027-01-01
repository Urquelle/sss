#include "bis/speicher.h"
#include "bis/text.h"
#include "bis/feld.h"
#include "spf/glied.h"
#include "spf/schöpfer.h"

#include "makros.h"

#include <stdio.h>

typedef struct Lexer_Prüfer Lexer_Prüfer;
typedef Prüfung_Ergebnis (Lexer_Prüfung)(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp);

struct Lexer_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Lexer_Prüfer lexer_prüfer(void);
BIS_Feld(SPF_glied_t) lexer_prüfer_lex(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp, BIS_text_t eingabe);
void lexer_prüfer_aufräumen(Lexer_Prüfer* lp, BIS_Feld(SPF_glied_t)* erg);
void lexer_prüfer_ausführen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer, BIS_text_t name, Lexer_Prüfung* prüfung, FILE* ausgabe);

Prüfung_Ergebnis lexer_prüfer_einfache_glieder_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_zusammengesetzte_glieder_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_nummern_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_bezeichner_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_text_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_syntaxdatei_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_syntaxdatei_json_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_kommentare_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_dateiende_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_exakte_spannen_und_operatoren_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_zahlen_unterstriche_und_escapes_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_diagnosen_und_interning_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_bereich_und_eskapiert_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_läufe_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp);
Prüfung_Ergebnis lexer_prüfer_glied_an_stelle_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp);

void lexer_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer, FILE* ausgabe);

