#ifndef __BIS_JSON_H__
#define __BIS_JSON_H__

#include "bis/bs.h"
#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/text.h"

#define BIS_JSON_MAX_TIEFE 64

typedef enum BIS_json_art_e
{
    BIS_JSON_NULL = 0,
    BIS_JSON_BOOL = 1,
    BIS_JSON_ZAHL = 2,
    BIS_JSON_TEXT = 3,
    BIS_JSON_FELD = 4,
    BIS_JSON_OBJEKT = 5,
} BIS_json_art_e;

typedef struct BIS_json_wert_t         BIS_json_wert_t;
typedef struct BIS_json_objekt_paar_t  BIS_json_objekt_paar_t;
typedef struct BIS_json_schreiber_t    BIS_json_schreiber_t;

struct BIS_json_objekt_paar_t
{
    BIS_text_t schlüssel;
    BIS_json_wert_t* wert;
};

struct BIS_json_wert_t
{
    BIS_json_art_e art;
    w32 wahrheit;
    g64 ganz;
    d64 dezimal;
    w32 ist_dezimal;
    BIS_text_t text;
    BIS_SegmentFeld(BIS_json_wert_t*) elemente;
    BIS_SegmentFeld(BIS_json_objekt_paar_t) paare;
};

struct BIS_json_schreiber_t
{
    BIS_betriebssystem_t bs;
    char* daten;
    g64 größe;
    g64 kapazität;
};

// JSON-Parser (UTF-8, arena-basiert, absturzfrei)
BIS_json_wert_t* bis_json_parsen(BIS_speicher_t* speicher, BIS_text_t eingabe, w32* ok_erg);
BIS_json_wert_t* bis_json_objekt_feld(const BIS_json_wert_t* objekt, const char* schlüssel);
g64 bis_json_feld_anzahl(const BIS_json_wert_t* feld);
BIS_json_wert_t* bis_json_feld_element(const BIS_json_wert_t* feld, g64 index);
BIS_text_t bis_json_text_wert(const BIS_json_wert_t* wert);
g64 bis_json_ganz_wert(const BIS_json_wert_t* wert, g64 standard);
w32 bis_json_bool_wert(const BIS_json_wert_t* wert, w32 standard);

// JSON-Schreiber (dynamischer Puffer mit UTF-8-Escaping)
void bis_json_schreiber_init(BIS_json_schreiber_t* schreiber, BIS_betriebssystem_t bs);
void bis_json_schreiber_zerstören(BIS_json_schreiber_t* schreiber);
void bis_json_schreiber_leeren(BIS_json_schreiber_t* schreiber);
BIS_text_t bis_json_schreiber_text(const BIS_json_schreiber_t* schreiber);
void bis_json_schreiber_roh(BIS_json_schreiber_t* schreiber, const char* text, g64 länge);
void bis_json_schreiber_cstr(BIS_json_schreiber_t* schreiber, const char* text);
void bis_json_schreiber_zeichen(BIS_json_schreiber_t* schreiber, char z);
void bis_json_schreiber_str(BIS_json_schreiber_t* schreiber, BIS_text_t text);
void bis_json_schreiber_schlüssel(BIS_json_schreiber_t* schreiber, const char* schlüssel);
void bis_json_schreiber_ganz(BIS_json_schreiber_t* schreiber, g64 wert);
void bis_json_schreiber_bool(BIS_json_schreiber_t* schreiber, w32 wert);
void bis_json_schreiber_null(BIS_json_schreiber_t* schreiber);

#endif
