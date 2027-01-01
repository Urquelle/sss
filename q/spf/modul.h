#ifndef __SPF_MODUL_H__
#define __SPF_MODUL_H__

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/tabelle.h"
#include "bis/text.h"
#include "spf/diagnostik.h"
#include "spf/spanne.h"

#define SPF_MODUL_BIT "std/bit.sss" // ersetzt die Operatoren zum Schieben

struct SPF_schöpfer_t;
struct SYN_asb_t;
struct SEM_zone_t;
struct SEM_t;
struct SYN_knoten_t;
struct SYN_ausdruck_kompositum_eigenschaft_t;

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
    BIS_text_t angaben; // nur `{Name=Wert;…}`, für Meldungen und Metadaten; leer bei einem Import ohne Argumente
    BIS_text_t pfad;
    BIS_text_t dateiname;
    BIS_text_t typargumente;   // Identität der übergebenen Typen: im Schlüssel steht nur ihr Name
    BIS_text_t parameterwerte; // alle Werte aus `#parameter`, auch die Standardwerte; sonst leer
    SPF_modul_t* ersatz;       // eine andere Ausprägung hat dieselben Werte: sie gilt statt dieser
    SPF_modul_status_e status;
    n64 prägung; // aus dem Inhalt der Datei, nur mit SPF_schöpfer_t.fortsetzung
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
    struct SPF_teilprogramm_t* teilprogramm; // NULL: die Module des Hauptprogramms
    BIS_tabelle_t* geber_werte; // gemeinsam mit allen Teilprogrammen darin (bedingt_geber.c)
    struct BED_vorratsstand_t* vorratsstand; // daher kommen die ersten Module, oder NULL (bedingt_vorrat.c)
};

// Eine Bedingung oder ein `#anpassen` läuft als eigenes kleines Programm (bedingt.c). Was es nennt, legt es neu an;
// hineingereichte Typen gehören dem Programm darum herum
typedef struct SPF_teilprogramm_t
{
    struct SEM_t* semantik;
    SPF_modul_speicher_t* module;
    struct SEM_t* haupt;
    SPF_modul_speicher_t* haupt_module;
    struct SEM_t* aufrufer; // wer die Routine mit der Bedingung ausprägt, oder NULL
    SPF_spanne_t spanne;
    w32 mit_typgebern; // auch Typen aus den Importeuren von `semantik` gehören dazu
} SPF_teilprogramm_t;

// Ein `#programmparameter` (k/module-parameters.md, Abschnitt 3). Der Wert gehört zur Datei mit der Deklaration
// und gilt überall, wo sie vorkommt; darum steht er im Schöpfer und nicht am Modul.
typedef struct SPF_programmparameter_t
{
    BIS_text_t pfad; // kanonisch
    BIS_text_t name;
    // Aus Werkbank oder Kommandozeile; geht dem Hauptprogramm vor
    struct SYN_knoten_t* außen;
    // Aus einem `#import` des Hauptprogramms
    struct SYN_knoten_t* haupt;
    BIS_text_t haupt_text; // der Wert, zum Vergleichen
    SPF_spanne_t haupt_spanne;
    // Mit welchem Wert rechnet das Programm schon?
    w32 gelesen;
    w32 endgültig;            // davon hängt eine getroffene Entscheidung ab
    BIS_text_t gelesen_angabe; // `haupt_text` zu diesem Zeitpunkt, leer beim Standardwert
    BIS_text_t gelesen_text;
} SPF_programmparameter_t;

typedef BIS_SegmentFeld(SPF_programmparameter_t) SPF_programmparameter_liste_t;

// Eine Angabe von außen, wie sie Werkbank und Kommandozeile entgegennehmen
typedef struct SPF_programmparameter_angabe_t
{
    BIS_text_t datei;       // wie hinter `#import`
    BIS_text_t arbeitspfad; // dieselbe Datei ab dem Arbeitsverzeichnis
    BIS_text_t name;
    BIS_text_t wert;        // Quelltext
} SPF_programmparameter_angabe_t;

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
// Welche Argumente setzen einen Typparameter (`ist_typ`) oder ein `#programmparameter` (`ist_programmweit`)? Das
// entscheiden die Parameterlisten der Datei. Liefert deren kanonischen Pfad, leer ohne Datei
BIS_text_t spf_modul_argumente_kennzeichnen(
    struct SPF_schöpfer_t* schöpfer, BIS_text_t basis_datei, BIS_text_t dateiname, struct SYN_knoten_t* argumente);
// Um die Auswertung einer Deklaration aus `#programmparameter` herum
void spf_programmparameter_anwenden(struct SPF_schöpfer_t* schöpfer, struct SYN_knoten_t* dekl);
void spf_programmparameter_gelesen(struct SPF_schöpfer_t* schöpfer, const struct SYN_knoten_t* dekl);
w32 spf_programmparameter_setzen(
    struct SPF_schöpfer_t* schöpfer, SPF_diagnostik_t* diagnostik, BIS_text_t pfad,
    const struct SYN_ausdruck_kompositum_eigenschaft_t* argument, w32 vorläufig);
// Setzt einen Programmparameter von außen, vor der Semantik. Liefert eine Fehlermeldung, sonst einen leeren Text
BIS_text_t spf_programmparameter_vorgeben(
    struct SPF_schöpfer_t* schöpfer, BIS_text_t hauptdatei, const SPF_programmparameter_angabe_t* angabe,
    SPF_diagnostik_t* diagnostik);
// Nach der Semantik: gehört jede Vorgabe zu einer Datei des Programms? Sonst die Fehlermeldung
BIS_text_t spf_programmparameter_vorgaben_prüfen(struct SPF_schöpfer_t* schöpfer);
w32 spf_modul_ausprägung_eintragen(struct SPF_schöpfer_t* schöpfer, struct SEM_t* semantik);

#endif
