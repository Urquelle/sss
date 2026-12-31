#ifndef __SPF_ASB_KINDER_H__
#define __SPF_ASB_KINDER_H__

#include "bis/feld.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/asb.h"

// Einheitlicher Zugriff auf den Syntaxbaum von außen: für Werkbänke (spf/werkbank_asb.c) und Erweiterungen
// (spf/erweiterung.c)

// Was an der Stelle eines Kindes stehen darf
typedef enum SYN_kontext_e
{
    SYN_KONTEXT_KEINER = 0,
    SYN_KONTEXT_ANWEISUNG_DATEI,
    SYN_KONTEXT_ANWEISUNG_BLOCK,
    SYN_KONTEXT_AUSDRUCK,
    SYN_KONTEXT_SPEZIFIZIERUNG,
    SYN_KONTEXT_DEKLARATION,
    SYN_KONTEXT_PARAMETER,
    SYN_KONTEXT_FELD,
    SYN_KONTEXT_IMPL_MITGLIED,
} SYN_kontext_e;

// Stelle eines Kindes: ein eigenes Feld des Elternknotens oder ein Platz in einer seiner Listen
typedef struct SYN_platz_t
{
    SYN_knoten_t* kind;
    w32 ist_liste;
    w32 optional;
    BIS_feld_t* liste;
    g32 listen_idx;
    SYN_knoten_t** einzelfeld;
    SYN_kontext_e kontext;
} SYN_platz_t;

// Einzige Quelle der Wahrheit dafür, welche Kinder ein Knoten hat
BIS_Feld(SYN_platz_t) syn_kinder_sammeln(BIS_speicher_t* sp, SYN_knoten_t* k);
void syn_platz_liste(BIS_speicher_t* sp, BIS_Feld(SYN_platz_t)* aus, BIS_feld_t* liste, SYN_kontext_e kontext);

// Name, den ein Knoten nennt oder einführt; leer, wenn er keinen hat
BIS_text_t syn_knoten_name(const SYN_knoten_t* k);
// Das Zeichen von BINÄR, UNÄR und ZUWEISUNG, etwa `+`, `∧` oder `+=`; sonst leer
BIS_text_t syn_knoten_zeichen(const SYN_knoten_t* k);
BIS_text_t syn_knoten_quelltext(const SYN_knoten_t* k);

// Zeilen und Spalten ab 1, Versätze in Bytes ab 0; ohne Quelltext ist alles 0
typedef struct SYN_ort_t
{
    BIS_text_t datei;
    g32 zeile;
    g32 spalte;
    g32 end_zeile;
    g32 end_spalte;
    g32 anfang;
    g32 ende;
} SYN_ort_t;

SYN_ort_t syn_knoten_ort(const SYN_knoten_t* k);
// Der Ort eines ganzen Texts
SYN_ort_t syn_text_ort(BIS_text_t datei, BIS_text_t text);
// Ein Zahlfeld von »WerkbankKnotenZahl« (SPF_KNOTEN_ZAHL_ZEILE bis SPF_KNOTEN_ZAHL_ENDE), sonst 0
g32 syn_ort_zahl(const SYN_ort_t* ort, g32 feld);
// 1:1-Mapping von AST_knoten_art_e auf den Tag in `variante Knotenart` (std/ersteller.sss)
g32 syn_knotenart_nummer(AST_knoten_art_e art);

#endif
