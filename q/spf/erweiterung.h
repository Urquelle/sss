#ifndef __SPF_ERWEITERUNG_H__
#define __SPF_ERWEITERUNG_H__

#include "bis/bs.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "erw/sss_erweiterung.h"
#include "spf/spanne.h"

// Erweiterungen des Erstellers (k/extensions.md): laden und an einer Datei ausführen

struct SPF_schöpfer_t;
struct SEM_t;

#if defined(_WIN32) || defined(WIN32)
#define SPF_ERWEITERUNG_ENDUNG ".dll"
#else
#define SPF_ERWEITERUNG_ENDUNG ".so"
#endif

typedef struct SPF_erweiterung_t
{
    BIS_text_t name;
    void (*Datei)(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, SSS_knoten_t* datei);
    BIS_sperre_t sperre; // eine Erweiterung läuft nie in zwei Fäden zugleich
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
} SPF_erweiterungen_t;

// Die Erweiterungen der Dateien einer Übersetzung
typedef struct SPF_datei_erweiterung_t
{
    BIS_text_t quelle;
    SPF_erweiterung_t* erweiterung; // NULL: ließ sich nicht laden, ist gemeldet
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
BIS_text_t spf_erweiterung_einschalten(struct SPF_schöpfer_t* schöpfer, BIS_text_t quelle, BIS_text_t name);
w32 spf_erweiterung_fehlt(const struct SPF_schöpfer_t* schöpfer, BIS_text_t quelle);

// Nach der Semantik eines Programms oder Moduls: Jede Datei darin geht an ihre Erweiterungen. Hat eine Datei die
// ihre nicht, bleibt von den Meldungen nur diese übrig, denn alles andere wären meist Folgefehler
void spf_erweiterungen_ausführen(struct SPF_schöpfer_t* schöpfer, struct SEM_t* semantik);

// Feste Nummer aus erw/sss_erweiterung.h zu einer inneren Knotenart
g32 spf_erweiterung_knotenart(g32 art);

#endif
