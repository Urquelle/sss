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
struct SEM_datentyp_t;
struct SPF_ir_modul_t;
struct SPF_diagnostik_t;

#if defined(_WIN32) || defined(WIN32)
#define SPF_ERWEITERUNG_ENDUNG ".dll"
#else
#define SPF_ERWEITERUNG_ENDUNG ".so"
#endif

#define SPF_ERWEITERUNG_BEFEHLE 512 // größer als jede Nummer in SSS_befehl_art_e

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

typedef struct SPF_eingriff_t
{
    n32 zeitpunkt; // SSS_zeitpunkt_e
    n32 art;       // SSS_knoten_art_e, bei SSS_STATT_FEHLER SSS_fehler_e
} SPF_eingriff_t;

// Was eine Erweiterung exportieren kann, mit den Typen aus std/erweiterung.sss (qs vergleicht mit der Kopfdatei)
typedef struct SPF_erweiterung_rückruf_t
{
    const char* name;
    const char* rückgabe;     // NULL: keine
    const char* parameter[6]; // endet mit NULL
} SPF_erweiterung_rückruf_t;

extern const SPF_erweiterung_rückruf_t spf_erweiterung_rückrufe[]; // endet mit `name` NULL
const SPF_erweiterung_rückruf_t* spf_erweiterung_rückruf(BIS_text_t name); // NULL: gibt es nicht

// Die Funktionen heißen wie die Exporte in erw/sss_erweiterung.h; jede kann fehlen
typedef struct SPF_erweiterung_t
{
    BIS_text_t name;
    void (*Anmelden)(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf);
    int64_t (*Lexen)(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, uint32_t nummer, const SSS_text_t* text);
    SSS_knoten_t* (*Lesen)(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, uint32_t ort, SSS_knoten_t* links);
    SSS_knoten_t* (*Ersetzen)(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, SSS_knoten_t* eigener);
    SSS_knoten_t* (*Eingreifen)(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, uint32_t zeitpunkt, uint32_t fehler,
        SSS_knoten_t* knoten);
    void (*Datei)(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, SSS_knoten_t* datei);
    void (*Übersetzen)(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf); // »erweiterung_backend«
    void (*Durchlaufen)(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, uint32_t zeitpunkt); // »erweiterung_durchlauf«
    void (*Editor)(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, uint32_t dienst, int64_t stelle, SSS_knoten_t* datei);
    BIS_SegmentFeld(SPF_auslöser_t) auslöser;
    BIS_SegmentFeld(SPF_eigener_operator_t) operatoren;
    BIS_SegmentFeld(SPF_eingriff_t) eingriffe;
    BIS_SegmentFeld(BIS_text_t) namen; // `Benutzt` beim Anmelden: für jede Konstante und jedes `#wenn` der Datei
    n32 liefert; // SSS_liefert_e; 0: kein Backend
    n32 kann;    // Bit k: SSS_kann_e k
    n8 befehle[SPF_ERWEITERUNG_BEFEHLE]; // je SSS_befehl_art_e
    n32 durchlauf; // Bit k: läuft zum Zeitpunkt SSS_durchlauf_e k; 0: kein Durchlauf
    n32 frontend;  // Nummer, unter der sie die Dateien mit ihrer Endung bekommt; 0: kein Frontend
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

// Wem ein Stück der Datei gehört, für den Editor
typedef struct SPF_eigener_bereich_t
{
    g32 von, bis;
    g32 tiefe; // von mehreren gilt der tiefste
    w32 sss;   // die Erweiterung hat ihn mit `Sss` an den Ersteller weitergegeben
    w32 offen; // Rohblock oder ganze Datei: Auch wer an seinem Rand schreibt, schreibt darin
} SPF_eigener_bereich_t;

// Die Erweiterungen der Dateien einer Übersetzung. Jeder Lauf des Lexers über eine Datei legt eigene Einträge an
typedef struct SPF_datei_erweiterung_t
{
    BIS_text_t quelle;
    SPF_erweiterung_t* erweiterung; // NULL: ließ sich nicht laden oder verträgt sich nicht, ist gemeldet
    w32 überholt;                   // die Datei wurde noch einmal eingelesen
    n32 ab;                         // gilt für Knoten ab hier; nur in der REPL nicht der Kopf
    // `quelle` ist ein Bruchstück, das in die Datei dieses Eintrags eingesetzt wird, sonst NULL
    struct SPF_datei_erweiterung_t* für;
    void* merken;                   // `Speicher` der Schnittstelle
    g64 merken_größe;
    BIS_SegmentFeld(SPF_eigener_bereich_t) bereiche;
} SPF_datei_erweiterung_t;

typedef struct SPF_datei_erweiterungen_t
{
    BIS_SegmentFeld(SPF_datei_erweiterung_t) liste;
    w32 fehlt; // mindestens eine Datei hat ihre Erweiterung nicht
    w32 eingriffe; // mindestens eine greift in gewöhnliche Knoten ein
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
// Der Lexer beginnt mit seiner Quelle: Was sie bisher eingeschaltet hatte, gilt nicht mehr. Was er von einer anderen
// übernommen hat, gilt ab jetzt auch für sie
void spf_erweiterungen_datei_beginnen(struct SPF_schöpfer_t* schöpfer, struct SPF_lexer_t* lexer);
// Vor dem Lexen: Ein Bruchstück, das bei `versatz` in `quelle` eingesetzt wird, folgt den Erweiterungen, die dort gelten.
// `quelle` kann selbst ein Bruchstück sein
void spf_erweiterungen_übernehmen(
    struct SPF_schöpfer_t* schöpfer, struct SPF_lexer_t* lexer, BIS_text_t quelle, g32 versatz);
// Dasselbe für einen Schöpfer, der nur ein Bruchstück liest und bald wieder verschwindet: Er bekommt Kopien der Einträge
// von `woher`, in denen nichts zurückbleibt
void spf_erweiterungen_ausleihen(struct SPF_schöpfer_t* schöpfer, struct SPF_lexer_t* lexer,
    const struct SPF_schöpfer_t* woher, const SPF_stelle_t* stelle);
w32 spf_erweiterung_fehlt(const struct SPF_schöpfer_t* schöpfer, BIS_text_t quelle);

// Nach der Semantik eines Programms oder Moduls: Jede Datei darin geht an ihre Erweiterungen. Hat eine Datei die
// ihre nicht, bleibt von den Meldungen nur diese übrig, denn alles andere wären meist Folgefehler
void spf_erweiterungen_ausführen(struct SPF_schöpfer_t* schöpfer, struct SEM_t* semantik);

// Frontends. Die Endung von `quelle` in Kleinbuchstaben, wenn ein Frontend die Datei liest; leer bei SSS: keine Endung,
// »sss« oder keine Datei
BIS_text_t spf_erweiterung_endung(BIS_speicher_t* speicher, BIS_text_t quelle);
// Lexer: Die Glieder der ganzen Datei. Leer, wenn es ihr Frontend gibt, sonst der Text der Meldung an `spanne`
BIS_text_t spf_erweiterung_datei_lexen(
    struct SPF_schöpfer_t* schöpfer, struct SPF_lexer_t* lexer, BIS_text_t endung, BIS_feld_t* glieder, SPF_spanne_t* spanne);
// Hat ein schon geladenes Frontend diese Endung?
w32 spf_erweiterungen_lesen_datei(SPF_erweiterungen_t* e, BIS_text_t dateiname);

// Eigene Syntax. Lexer: Hat an dieser Stelle eine Erweiterung Glieder geliefert?
w32 spf_erweiterung_auslösen(struct SPF_schöpfer_t* schöpfer, struct SPF_lexer_t* lexer, BIS_feld_t* glieder);
// Parser: An einem Glied einer Erweiterung. `ort` aus SSS_ort_e; NULL nur bei SSS_ORT_ANWEISUNG, dann folgt ein Ausdruck
struct SYN_knoten_t* spf_erweiterung_lesen(struct SPF_syntax_t* syntax, g32 ort, struct SYN_knoten_t* links);
// Parser: `$1` in einer Vorlage. NULL, wenn das Kind keins von dieser Kategorie ist
struct SYN_knoten_t* spf_erweiterung_einsatz(struct SPF_syntax_t* syntax, g32 kategorie);
// Semantik: aus dem eigenen Knoten wird an Ort und Stelle ein gewöhnlicher
void spf_erweiterung_knoten_ersetzen(struct SEM_t* semantik, struct SYN_knoten_t* knoten);

// Editor (spf/erweiterung_editor.c)
typedef struct SPF_vorschlag_t
{
    BIS_text_t text, einzelheit;
    n32 farbe; // SSS_farbe_e
} SPF_vorschlag_t;

typedef struct SPF_editor_antwort_t
{
    BIS_text_t hover; // leer: keiner
    w32 hat_ziel;
    BIS_text_t ziel_datei;
    g64 ziel_anfang, ziel_ende;
    BIS_SegmentFeld(SPF_vorschlag_t) vorschläge;
} SPF_editor_antwort_t;

// Gehört `stelle` einer Erweiterung? Dann ist die Antwort allein ihre, auch wenn sie keine hat, und liegt in `speicher`.
// `glieder` stammen von `lexer`; später kann die Datei noch einmal eingelesen worden sein
w32 spf_erweiterung_editor_fragen(struct SPF_schöpfer_t* schöpfer, struct SEM_t* semantik, const struct SPF_lexer_t* lexer,
    BIS_feld_t glieder, n32 dienst, g32 stelle, BIS_speicher_t* speicher, SPF_editor_antwort_t* antwort);

// Eingriffe in gewöhnliche Knoten (spf/erweiterung_eingriff.c). Je Knoten zählt SYN_knoten_t.eingriffe, wie viele
// Erweiterungen seiner Datei schon gefragt sind
typedef enum SPF_eingriff_zähler_e
{
    SPF_EINGRIFF_VOR = 0,
    SPF_EINGRIFF_NACH,
    SPF_EINGRIFF_STATT,
    SPF_EINGRIFF_UMWANDLUNG,
} SPF_eingriff_zähler_e;

// Wie lang die Listen der Semantik waren, bevor ein Knoten geprüft wurde
typedef struct SPF_eingriff_stand_t
{
    g32 meldungen, annahmen, sprünge, marken;
} SPF_eingriff_stand_t;

w32 spf_erweiterung_hat_eingriffe(const struct SEM_t* semantik);
SPF_eingriff_stand_t spf_erweiterung_stand(const struct SEM_t* semantik);
// Alle: wahr, wenn an Ort und Stelle ein Ersatz steht, der noch zu prüfen ist
w32 spf_erweiterung_vorher(struct SEM_t* semantik, struct SYN_knoten_t* knoten);
w32 spf_erweiterung_nachher(struct SEM_t* semantik, struct SYN_knoten_t* knoten, const SPF_eingriff_stand_t* stand);
// Für den Fehler in SEM_t.fehlt
w32 spf_erweiterung_statt_fehler(struct SEM_t* semantik, struct SYN_knoten_t* knoten, const SPF_eingriff_stand_t* stand);
w32 spf_erweiterung_umwandeln(struct SEM_t* semantik, struct SYN_knoten_t* knoten, struct SEM_datentyp_t* ziel);
// Die Erweiterung mit Nummer `index` für Knoten von `quelle` ab `versatz`, sonst NULL
SPF_datei_erweiterung_t* spf_erweiterung_der_datei(
    const struct SPF_schöpfer_t* schöpfer, BIS_text_t quelle, g32 versatz, g32 index);

// Feste Nummer aus erw/sss_erweiterung.h zu einer inneren Knotenart
g32 spf_erweiterung_knotenart(g32 art);

// Backends (spf/erweiterung_backend.c) und Durchläufe (spf/erweiterung_durchlauf.c)
typedef struct SPF_backend_auftrag_t
{
    struct SPF_ir_modul_t* modul; // für ein Backend optimiert
    g32 start;                    // Nummer der Startroutine, sonst -1
    BIS_text_t ausgabe;           // leer: nur prüfen
    n32 ziel;                     // SSS_ziel_e
    w32 bib;
    struct SPF_diagnostik_t* diagnostik;
} SPF_backend_auftrag_t;

// NULL mit `meldung`, wenn es keins mit diesem Namen gibt
SPF_erweiterung_t* spf_erweiterung_backend_laden(struct SPF_schöpfer_t* schöpfer, BIS_text_t name, BIS_text_t* meldung);
// `unwahr`: Der Grund steht in der Diagnostik
w32 spf_erweiterung_übersetzen(struct SPF_schöpfer_t* schöpfer, SPF_erweiterung_t* erweiterung,
    const SPF_backend_auftrag_t* auftrag, BIS_text_t* ergebnis);

// NULL mit `meldung`, wenn es keinen mit diesem Namen gibt
SPF_erweiterung_t* spf_erweiterung_durchlauf_laden(struct SPF_schöpfer_t* schöpfer, BIS_text_t name, BIS_text_t* meldung);
// Tut nichts, wenn sie sich für `zeitpunkt` (SSS_durchlauf_e) nicht angemeldet hat. Danach ist das Modul geprüft.
// `unwahr`: Der Grund steht in der Diagnostik
w32 spf_erweiterung_durchlaufen(struct SPF_schöpfer_t* schöpfer, SPF_erweiterung_t* erweiterung,
    const SPF_backend_auftrag_t* auftrag, n32 zeitpunkt);

#endif
