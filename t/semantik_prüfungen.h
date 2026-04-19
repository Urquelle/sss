#ifndef __QS_SYNTAX_H__
#define __QS_SYNTAX_H__

#include "spf/glied.h"
#include "spf/lexer.h"
#include "spf/syntax.h"
#include "spf/semantik.h"
#include "spf/asb.h"

#include "makros.h"

typedef struct Semantik_Prüfer Semantik_Prüfer;
typedef Prüfung_Ergebnis (Semantik_Prüfung)(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);

struct Semantik_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

Semantik_Prüfer semantik_prüfer(void);
BIS_Feld(SPF_glied_t) semantik_prüfer_lex(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe);

#endif
