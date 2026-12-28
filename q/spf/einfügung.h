#ifndef __SPF_EINFÜGUNG_H__
#define __SPF_EINFÜGUNG_H__

// Eingefügter Code (k/code-generation.md): der Text eines `#einfügen` als Quelltext mit eigenem Namen und seine
// Ablage in `.sss/`

#include "bis/definitionen.h"
#include "bis/text.h"
#include "spf/asb.h"
#include "spf/diagnostik.h"
#include "spf/schöpfer.h"
#include "spf/syntax.h"

// So viele `#einfügen` dürfen ineinander stecken
#define SPF_EINFÜGEN_MAX_TIEFE 16

// Bereitet den Text für `spf_syn_einfügung_einlesen` vor und liefert seine Syntaxanalyse; NULL, wenn die Schachtelung
// zu tief ist (gemeldet). `ausprägung`: Name der Ausprägung bei einem abhängigen `#einfügen`, sonst leer
SPF_syntax_t* spf_einfügung_vorbereiten(
    SPF_schöpfer_t* schöpfer, SYN_knoten_t* knoten, BIS_text_t text, BIS_text_t ausprägung, SPF_diagnostik_t* diagnostik);

// Schreibt die eingefügten Texte neben das Hauptprogramm, wenn sich etwas geändert hat. `aufräumen`: Dateien von
// `#einfügen`, die es nicht mehr gibt, entfallen; gelöscht wird nur, was der Ersteller selbst geschrieben hat
void spf_einfügungen_ablegen(SPF_schöpfer_t* schöpfer, w32 aufräumen, SPF_diagnostik_t* diagnostik);

#endif
