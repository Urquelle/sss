#ifndef __SPF_QUELLE_H__
#define __SPF_QUELLE_H__

#include "bis/definitionen.h"
#include "bis/speicher.h"
#include "bis/text.h"

typedef struct SPF_quelle_position_t SPF_quelle_position_t;
typedef struct SPF_quelle_t          SPF_quelle_t;

struct SPF_quelle_position_t
{
    g32 zeile;              // 1-basiert
    g32 spalte_utf8;        // 1-basiert (Codepoints)
    g32 spalte_utf16;       // 1-basiert (UTF-16 Code-Units fuer LSP)
    g32 zeilen_anfang_byte; // 0-basiert
    g32 zeilen_ende_byte;   // 0-basiert (exklusiv, ohne \r/\n)
};

struct SPF_quelle_t
{
    n32 datei_id;
    BIS_text_t name;
    BIS_text_t inhalt;
    g32* zeilen_anfänge;
    g32 anzahl_zeilen;
};

SPF_quelle_t* spf_quelle_erstellen(BIS_speicher_t* speicher);
void spf_quelle_init(BIS_speicher_t* speicher, SPF_quelle_t* quelle, n32 datei_id, BIS_text_t name, BIS_text_t inhalt);

SPF_quelle_position_t spf_quelle_position(const SPF_quelle_t* quelle, g32 byte_versatz);
SPF_quelle_position_t spf_quelle_position_aus_text(BIS_text_t inhalt, g32 byte_versatz);
BIS_text_t spf_quelle_zeile(const SPF_quelle_t* quelle, g32 zeile);

#endif
