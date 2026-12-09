#ifndef __SPF_SYNTAXDATEI_H__
#define __SPF_SYNTAXDATEI_H__

#include "bis/json.h"

// Schreibt die Neovim/Vim-Syntaxdatei (syntax/sss.vim) in den Textpuffer.
// Die Wortlisten stammen aus spf/schlüsselwörter.h und spf/datentypen.h.
void spf_syntaxdatei_vim(BIS_json_schreiber_t* ziel);

// Schreibt eine strukturierte JSON-Beschreibung der SSS-Syntax in den Textpuffer.
// Enthält Schlüsselwörter nach Kategorie, Datentypen, Direktiven, Operatoren,
// Kommentare, Texte, Zahlen und Präfixe aus derselben Quelle.
void spf_syntaxdatei_json(BIS_json_schreiber_t* ziel);

#endif
