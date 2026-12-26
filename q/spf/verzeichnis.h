#ifndef __SPF_VERZEICHNIS_H__
#define __SPF_VERZEICHNIS_H__

// Namensverzeichnis für den Language-Server: welcher Name an welcher Stelle welche Deklaration meint.
// Die Semantik meldet jede Auflösung mit einem Anker (Anfang des Knotens, in dem der Name steht);
// beim Abschließen wird daraus die genaue Lage des Bezeichner-Glieds. Ohne Verzeichnis
// (`SEM_t.verzeichnis == NULL`, der Normalfall) wird nichts gesammelt.

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/schöpfer.h"
#include "spf/spanne.h"

struct SEM_datentyp_t;
struct SEM_symbol_t;

// Aufsteigend nach Genauigkeit: werden zu einer Stelle mehrere Arten gemeldet, gilt die höchste
typedef enum SPF_name_art_e
{
    SPF_NAME_UNBEKANNT = 0,
    SPF_NAME_VARIABLE,
    SPF_NAME_KONSTANTE,
    SPF_NAME_ROUTINE,
    SPF_NAME_TYP,
    SPF_NAME_MODUL,
    SPF_NAME_BIBLIOTHEK,
    SPF_NAME_PARAMETER,
    SPF_NAME_TYPPARAMETER,
    SPF_NAME_FELD,
    SPF_NAME_VARIANTENFALL,
    SPF_NAME_METHODE,
    SPF_NAME_MARKE,
} SPF_name_art_e;

typedef struct SPF_name_meldung_t
{
    BIS_text_t name;
    SPF_spanne_t anker;
    SPF_spanne_t dekl_anker; // leer: eingebauter Name ohne Quelltext
    g32 art;
    struct SEM_datentyp_t* datentyp;
    SPF_spanne_t gruppe_anker; // Vertragsmethode, zu der die Deklaration gehört
} SPF_name_meldung_t;

// Ein Vorkommen eines Namens; `von`/`bis` sind Bytes in `datei`
typedef struct SPF_name_stelle_t
{
    BIS_text_t name;
    BIS_text_t datei;
    g32 von, bis;
    BIS_text_t dekl_datei; // leer: eingebauter Name
    g32 dekl_von, dekl_bis;
    g32 art;
    struct SEM_datentyp_t* datentyp;
    w32 ist_deklaration;
    // Gemeinsam umzubenennende Namen: Vertragsmethode; leer, wenn die Deklaration für sich steht
    BIS_text_t gruppe_datei;
    g32 gruppe_von;
} SPF_name_stelle_t;

// Der erzeugte Quelltext um den Block eines `#anpassen` (anpassen.c); seine Namen gehen niemanden etwas an
#define SPF_QUELLE_ANPASSEN "<anpassen>"

typedef struct SPF_verzeichnis_t SPF_verzeichnis_t;
struct SPF_verzeichnis_t
{
    BIS_speicher_t* speicher;
    BIS_SegmentFeld(SPF_name_meldung_t) meldungen;
    BIS_SegmentFeld(SPF_name_stelle_t) stellen; // nach dem Abschließen, ohne Doppelte
};

SPF_verzeichnis_t* spf_verzeichnis(BIS_speicher_t* speicher);

void spf_verzeichnis_melden(
    SPF_verzeichnis_t* verzeichnis,
    BIS_text_t name,
    SPF_spanne_t anker,
    SPF_spanne_t dekl_anker,
    g32 art,
    struct SEM_datentyp_t* datentyp);

void spf_verzeichnis_gruppe(
    SPF_verzeichnis_t* verzeichnis,
    BIS_text_t name,
    SPF_spanne_t anker,
    SPF_spanne_t gruppe_anker);

// Bestimmt zu jeder Meldung die Bezeichner-Glieder; liest dazu die beteiligten Dateien über `schöpfer`.
// `haupt_datei`/`haupt_inhalt` ersetzen für die analysierte Datei das Lesen.
void spf_verzeichnis_abschließen(
    SPF_verzeichnis_t* verzeichnis,
    SPF_schöpfer_t* schöpfer,
    BIS_text_t haupt_datei,
    BIS_text_t haupt_inhalt);

// Vorkommen, dessen Name `byte` überdeckt (oder unmittelbar davor endet); NULL, wenn keines
const SPF_name_stelle_t* spf_verzeichnis_stelle_bei(
    const SPF_verzeichnis_t* verzeichnis,
    BIS_text_t datei,
    g32 byte);

const char* spf_name_art_bezeichnung(g32 art);

#endif
