#ifndef __SPF_MODUL_H__
#define __SPF_MODUL_H__

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/tabelle.h"
#include "bis/text.h"
#include "spf/diagnostik.h"
#include "spf/spanne.h"

struct SPF_schöpfer_t;
struct SYN_asb_t;
struct SEM_zone_t;
struct SEM_t;

typedef enum SPF_modul_status_e
{
    SPF_MODUL_STATUS_NEU = 0,
    SPF_MODUL_STATUS_WIRD_GELADEN,
    SPF_MODUL_STATUS_GELADEN,
    SPF_MODUL_STATUS_FEHLER,
} SPF_modul_status_e;

typedef struct SPF_modul_t SPF_modul_t;
struct SPF_modul_t
{
    BIS_text_t schlüssel; // Pfad, bei einer Ausprägung mit Argumenten dahinter `{Name=Wert;…}`
    BIS_text_t pfad;
    BIS_text_t dateiname;
    BIS_text_t typargumente;   // Identität der übergebenen Typen: im Schlüssel steht nur ihr Name
    BIS_text_t parameterwerte; // alle Werte aus `#parameter`, auch die Standardwerte; sonst leer
    SPF_modul_t* ersatz;       // eine andere Ausprägung hat dieselben Werte: sie gilt statt dieser
    SPF_modul_status_e status;
    n64 rang; // fertig geladen als wievieltes: nach allen Modulen, die es selbst importiert
    struct SYN_asb_t* asb;
    struct SEM_zone_t* zone;
    struct SEM_t* semantik; // für impl-Blöcke und Ausprägungen, die Importeure brauchen
};

typedef struct SPF_modul_speicher_t SPF_modul_speicher_t;
struct SPF_modul_speicher_t
{
    BIS_tabelle_t* nach_pfad;
    BIS_SegmentFeld(SPF_modul_t) module;
    BIS_SegmentFeld(BIS_text_t) lade_stapel;
    BIS_SegmentFeld(BIS_text_t) import_stapel;
    n64 geladen_anzahl;
    g64 lade_zugriffe;
    g64 cache_treffer;
};

SPF_modul_speicher_t* spf_modul_speicher_erstellen(BIS_speicher_t* speicher);
void spf_modul_speicher_init(BIS_speicher_t* speicher, SPF_modul_speicher_t* modul_speicher);

BIS_text_t spf_modul_pfad_normalisieren(BIS_speicher_t* speicher, BIS_text_t pfad);
// Derselbe Text für jede Schreibweise desselben Pfads
BIS_text_t spf_modul_pfad_kanonisieren(struct SPF_schöpfer_t* schöpfer, BIS_text_t pfad);
BIS_text_t spf_modul_pfad_auflösen(
    struct SPF_schöpfer_t* schöpfer,
    BIS_text_t basis_datei,
    BIS_text_t ziel_pfad);

w32 spf_modul_stapel_enthält(
    const BIS_segment_feld_basis_t* stapel,
    BIS_text_t schlüssel);

w32 spf_modul_wurzel_lade_beginnen(struct SPF_schöpfer_t* schöpfer, BIS_text_t dateiname);
w32 spf_modul_lade_beginnen(
    struct SPF_schöpfer_t* schöpfer,
    BIS_text_t basis_datei,
    BIS_text_t dateiname,
    BIS_text_t* aufgelöster_pfad_erg);
void spf_modul_lade_beenden(struct SPF_schöpfer_t* schöpfer);

w32 spf_modul_wurzel_import_beginnen(struct SPF_schöpfer_t* schöpfer, BIS_text_t dateiname);
void spf_modul_wurzel_import_beenden(struct SPF_schöpfer_t* schöpfer);

SPF_modul_t* spf_modul_suchen(SPF_modul_speicher_t* modul_speicher, BIS_text_t schlüssel);
SPF_modul_t* spf_modul_importieren(
    struct SPF_schöpfer_t* schöpfer,
    struct SEM_t* aufrufer,
    BIS_text_t dateiname,
    struct SYN_knoten_t* argumente, // `{ /Name = Wert }`, schon ausgewertet, oder NULL
    SPF_spanne_t spanne);
// Welche Argumente setzen einen Typparameter (`ist_typ`)? Das entscheidet die Parameterliste der Datei
void spf_modul_typargumente_kennzeichnen(
    struct SPF_schöpfer_t* schöpfer, BIS_text_t basis_datei, BIS_text_t dateiname, struct SYN_knoten_t* argumente);
w32 spf_modul_ausprägung_eintragen(struct SPF_schöpfer_t* schöpfer, struct SEM_t* semantik);

#endif
