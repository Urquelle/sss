#ifndef __SPF_ERWEITERUNG_H__
#define __SPF_ERWEITERUNG_H__

#include "bis/bs.h"
#include "bis/feld.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "erw/sss_erweiterung.h"
#include "spf/spanne.h"

// Erweiterungen des Erstellers (k/extensions.md): laden und an einer Datei ausführen

struct SPF_schöpfer_t;
struct SEM_t;
struct SPF_lexer_t;
struct SPF_glied_t;
struct SPF_syntax_t;
struct SYN_knoten_t;

#if defined(_WIN32) || defined(WIN32)
#define SPF_ERWEITERUNG_ENDUNG ".dll"
#else
#define SPF_ERWEITERUNG_ENDUNG ".so"
#endif

typedef enum ERW_auslöser_art_e
{
    ERW_AUSLÖSER_TEXT = 0,
    ERW_AUSLÖSER_KLASSE,
    ERW_AUSLÖSER_ROHBLOCK,
} ERW_auslöser_art_e;

typedef struct SPF_auslöser_t
{
    ERW_auslöser_art_e art;
    n32 nummer;
    n32 klasse; // SSS_klasse_e
    BIS_text_t text;
} SPF_auslöser_t;

typedef struct SPF_eigener_operator_t
{
    n32 nummer;
    n32 stärke;
} SPF_eigener_operator_t;

// Die Funktionen heißen wie die Exporte in erw/sss_erweiterung.h; jede kann fehlen
typedef struct SPF_erweiterung_t
{
    BIS_text_t name;
    void (*Anmelden)(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf);
    int64_t (*Lexen)(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, uint32_t nummer, SSS_text_t text);
    SSS_knoten_t* (*Lesen)(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, uint32_t ort, SSS_knoten_t* links);
    SSS_knoten_t* (*Ersetzen)(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, SSS_knoten_t* eigener);
    void (*Datei)(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, SSS_knoten_t* datei);
    BIS_SegmentFeld(SPF_auslöser_t) auslöser;
    BIS_SegmentFeld(SPF_eigener_operator_t) operatoren;
} SPF_erweiterung_t;

// Was der Prozess geladen hat und woher. Alle Schöpfer eines Prozesses teilen es sich, auch über Fäden hinweg.
// Eine geladene Bibliothek bleibt bis zum Ende des Prozesses: Ihre Fäden könnten noch laufen
typedef struct SPF_erweiterungen_t
{
    BIS_betriebssystem_t bs;
    BIS_speicher_t speicher; // eigene Arena, nur unter `sperre`
    BIS_sperre_t sperre;
    BIS_SegmentFeld(BIS_text_t) ordner; // in dieser Reihenfolge
    BIS_SegmentFeld(SPF_erweiterung_t*) geladene;
    w32 abgeschaltet; // »--ohne-erweiterungen«
    // Gehalten, während eine Erweiterung läuft; ein Faden darf mehrmals (spf/erweiterung_syntax.c)
    BIS_sperre_t lauf_sperre;
    const void* besitzer;
    g32 lauf_tiefe;
} SPF_erweiterungen_t;

// Die Erweiterungen der Dateien einer Übersetzung. Jeder Lauf des Lexers über eine Datei legt eigene Einträge an
typedef struct SPF_datei_erweiterung_t
{
    BIS_text_t quelle;
    SPF_erweiterung_t* erweiterung; // NULL: ließ sich nicht laden oder verträgt sich nicht, ist gemeldet
    w32 überholt;                   // die Datei wurde noch einmal eingelesen
    void* merken;                   // `Speicher` der Schnittstelle
    g64 merken_größe;
} SPF_datei_erweiterung_t;

typedef struct SPF_datei_erweiterungen_t
{
    BIS_SegmentFeld(SPF_datei_erweiterung_t) liste;
    w32 fehlt; // mindestens eine Datei hat ihre Erweiterung nicht
} SPF_datei_erweiterungen_t;

SPF_erweiterungen_t* spf_erweiterungen_erstellen(BIS_speicher_t* speicher);
void spf_erweiterungen_init(SPF_erweiterungen_t* e, BIS_betriebssystem_t bs);
// Ein relativer Pfad gilt ab dem jetzigen Arbeitsverzeichnis
void spf_erweiterungen_ordner_hinzufügen(SPF_erweiterungen_t* e, BIS_text_t ordner);
// Der Ordner des Benutzers und der neben dem Ersteller
void spf_erweiterungen_standardordner_hinzufügen(SPF_erweiterungen_t* e);
void spf_erweiterungen_freigeben(SPF_erweiterungen_t* e);

SPF_datei_erweiterungen_t* spf_datei_erweiterungen(BIS_speicher_t* speicher);

// `#erweiterung "name"` im Kopf von `quelle`: lädt sie, falls nötig, und merkt sie für die Datei vor.
// Leer, wenn alles gut ging, sonst der Text der Meldung
BIS_text_t spf_erweiterung_einschalten(struct SPF_schöpfer_t* schöpfer, struct SPF_lexer_t* lexer, BIS_text_t name);
// Der Lexer beginnt mit `quelle`: Was sie bisher eingeschaltet hatte, gilt nicht mehr
void spf_erweiterungen_datei_beginnen(struct SPF_schöpfer_t* schöpfer, BIS_text_t quelle);
// Ein Bruchstück, das in `quelle` eingesetzt wird, folgt deren Erweiterungen
void spf_erweiterungen_übernehmen(struct SPF_schöpfer_t* schöpfer, struct SPF_lexer_t* lexer, BIS_text_t quelle);
w32 spf_erweiterung_fehlt(const struct SPF_schöpfer_t* schöpfer, BIS_text_t quelle);

// Nach der Semantik eines Programms oder Moduls: Jede Datei darin geht an ihre Erweiterungen. Hat eine Datei die
// ihre nicht, bleibt von den Meldungen nur diese übrig, denn alles andere wären meist Folgefehler
void spf_erweiterungen_ausführen(struct SPF_schöpfer_t* schöpfer, struct SEM_t* semantik);

// Eigene Syntax. Lexer: Hat an dieser Stelle eine Erweiterung Glieder geliefert?
w32 spf_erweiterung_auslösen(struct SPF_schöpfer_t* schöpfer, struct SPF_lexer_t* lexer, BIS_feld_t* glieder);
// Parser: An einem Glied einer Erweiterung. `ort` aus SSS_ort_e; NULL nur bei SSS_ORT_ANWEISUNG, dann folgt ein Ausdruck
struct SYN_knoten_t* spf_erweiterung_lesen(struct SPF_syntax_t* syntax, g32 ort, struct SYN_knoten_t* links);
// Parser: `$1` in einer Vorlage. NULL, wenn das Kind keins von dieser Kategorie ist
struct SYN_knoten_t* spf_erweiterung_einsatz(struct SPF_syntax_t* syntax, g32 kategorie);
// Semantik: aus dem eigenen Knoten wird an Ort und Stelle ein gewöhnlicher
void spf_erweiterung_knoten_ersetzen(struct SEM_t* semantik, struct SYN_knoten_t* knoten);

// Feste Nummer aus erw/sss_erweiterung.h zu einer inneren Knotenart
g32 spf_erweiterung_knotenart(g32 art);

#endif
