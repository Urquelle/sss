#ifndef __SPF_GLIED_H__
#define __SPF_GLIED_H__

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/text.h"
#include "spf/spanne.h"

typedef struct SPF_glied_t     SPF_glied_t;

#define Glied_Art \
    X(SPF_GLIED_ENDE,               0, "<EOF>") \
    X(SPF_GLIED_GANZZAHL,           1, "Ganzzahl") \
    X(SPF_GLIED_DEZIMALZAHL,        2, "Dezimalzahl") \
    X(SPF_GLIED_BEZEICHNER,         3, "Bezeichner") \
    X(SPF_GLIED_TEXT,               4, "Text") \
    X(SPF_GLIED_RKLAMMER_AUF,       5, "Runde Klammer auf") \
    X(SPF_GLIED_RKLAMMER_ZU,        6, "Runde Klammer zu") \
    X(SPF_GLIED_EKLAMMER_AUF,       7, "Eckige Klammer auf") \
    X(SPF_GLIED_EKLAMMER_ZU,        8, "Eckige Klammer zu") \
    X(SPF_GLIED_GKLAMMER_AUF,       9, "Geschweifte Klammer auf") \
    X(SPF_GLIED_GKLAMMER_ZU,       10, "Geschweifte Klammer zu") \
    X(SPF_GLIED_KLAMMERAFFE,       11, "Klammeraffe") \
    X(SPF_GLIED_PUNKT,             12, "Punkt") \
    X(SPF_GLIED_KOMMA,             13, "Komma") \
    X(SPF_GLIED_STRICHPUNKT,       14, "Strichpunkt") \
    X(SPF_GLIED_DOPPELPUNKT,       15, "Doppelpunkt") \
    X(SPF_GLIED_PLUS,              16, "Plus") \
    X(SPF_GLIED_MINUS,             17, "Minus") \
    X(SPF_GLIED_STERN,             18, "Stern") \
    X(SPF_GLIED_PISA,              19, "Pisa") \
    X(SPF_GLIED_RAUTE,             20, "Raute") \
    X(SPF_GLIED_AUSRUFEZEICHEN,    21, "Ausrufezeichen") \
    X(SPF_GLIED_PROZENT,           22, "Prozent") \
    X(SPF_GLIED_KAUFMANNSUND,      23, "Kaufmannsund") \
    X(SPF_GLIED_PFEIL,             24, "Pfeil") \
    X(SPF_GLIED_TILDE,             25, "Tilde") \
    X(SPF_GLIED_BALKEN,            26, "Balken") \
    X(SPF_GLIED_FOLGERUNG,         27, "Folgerung") \
    X(SPF_GLIED_DREIECK_RECHTS,    28, "Dreieck Rechts") \
    X(SPF_GLIED_DREIECK_LINKS,     29, "Dreieck Links") \
    X(SPF_GLIED_FRAGEZEICHEN,      36, "Fragezeichen") \
    \
    X(SPF_GLIED_KLEINER,           30, "Kleiner") \
    X(SPF_GLIED_KLEINER_GLEICH,    31, "Kleinergleich") \
    X(SPF_GLIED_GLEICH,            32, "Gleich") \
    X(SPF_GLIED_UNGLEICH,          33, "Ungleich") \
    X(SPF_GLIED_GRÖẞER_GLEICH,     34, "Größergleich") \
    X(SPF_GLIED_GRÖẞER,            35, "Größer") \
    \
    X(SPF_GLIED_PUNKT_PUNKT,       40, "PunktPunkt") \
    X(SPF_GLIED_PUNKT_PUNKT_GLEICH, 41, "PunktPunktGleich") \
    \
    X(SPF_GLIED_ZUWEISUNG,         50, "Zuweisung") \
    X(SPF_GLIED_ZUWEISUNG_PLUS,        51, "Zuweisung Plus") \
    X(SPF_GLIED_ZUWEISUNG_MINUS,       52, "Zuweisung Minus") \
    X(SPF_GLIED_ZUWEISUNG_STERN,       53, "Zuweisung Stern") \
    X(SPF_GLIED_ZUWEISUNG_PISA,        54, "Zuweisung Pisa") \
    X(SPF_GLIED_ZUWEISUNG_PROZENT,     55, "Zuweisung Prozent") \
    X(SPF_GLIED_ZUWEISUNG_DOPPELPUNKT, 56, "Zuweisung Doppelpunkt") \
    \
    X(SPF_GLIED_LODER,             60, "Logisches Oder") \
    X(SPF_GLIED_LUND,              61, "Logisches Und") \
    X(SPF_GLIED_NEGATION,         62, "Logische Negation") \
    \
    X(SPF_GLIED_PLUS_PROZENT,     65, "PlusProzent") \
    X(SPF_GLIED_MINUS_PROZENT,    66, "MinusProzent") \
    X(SPF_GLIED_STERN_PROZENT,    67, "SternProzent") \
    \
    X(SPF_GLIED_EIGEN,            70, "Glied einer Erweiterung") \
    X(SPF_GLIED_EINSATZ,          71, "Platzhalter") \
    \
    X(SPF_GLIED_ILLEGAL,           100, "Illegal")
typedef enum SPF_glied_art_e
{
#define X(N, W, ...) N = W,
    Glied_Art
#undef X
} SPF_glied_art_e;

// Was ein Glied einer Erweiterung trägt (spf/erweiterung_syntax.c)
typedef struct SPF_eigenes_glied_t
{
    struct SPF_datei_erweiterung_t* von;
    n32 nummer;
    n32 farbe;  // SSS_farbe_e
    n32 stärke; // als zweistelliger Operator, sonst 0
    // Namen der Datei, die der Ersatz benutzt. Am ersten Glied des gelesenen Stücks, für bed_namen_sammeln
    BIS_SegmentFeld(BIS_text_t) namen;
} SPF_eigenes_glied_t;

struct SPF_glied_t
{
    // Ein Programm mit Wieland hat Hunderttausende Glieder: Die Reihenfolge lässt keine Lücken
    g64 id;
    SPF_glied_art_e art;
    w32 ist_eskapiert;
    SPF_spanne_t spanne;
    BIS_text_t text;
    // Steht das Glied in `#code`, aber nicht in einer Lücke (spf/syntax_code.c)? Dann sein neutraler Ersatz für
    // spf/bedingt.c, sonst NULL
    SPF_glied_t* im_code;
    // Lokaler Name: 1 + Index des Glieds, das ihn einführt (setzt spf/bedingt.c), sonst 0
    g32 lokal_ab;

    union {
        struct {
            g32 basis;
            g64 wert; // Bitmuster der unteren 64 Bit
            g64 hoch; // obere 64 Bit
        } gz;

        struct {
            d64 wert;
        } dz;

        SPF_eigenes_glied_t* eigen; // SPF_GLIED_EIGEN
        g32 einsatz;                // SPF_GLIED_EINSATZ: `$1` ist 1
    };
};

SPF_glied_t spf_glied(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne);
SPF_glied_t spf_glied_mit_text(g64 id, g32 art, SPF_spanne_t spanne, BIS_text_t text);
SPF_glied_t spf_glied_bezeichner(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SPF_glied_t spf_glied_ganzzahl(BIS_speicher_t* speicher, SPF_spanne_t spanne, g64 zahl, g32 basis);
SPF_glied_t spf_glied_dezimalzahl(BIS_speicher_t* speicher, SPF_spanne_t spanne, d64 wert);

const char* spf_glied_art_name(g32 art);
void spf_glied_ausgeben(SPF_glied_t glied, FILE* ausgabe);

#endif

