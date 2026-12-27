// Schnittstelle für Erweiterungen des SSS-Erstellers (k/extensions.md)
//
// Eine Erweiterung ist eine gemeinsame C-Bibliothek (.dll oder .so). Eine Quelldatei schaltet sie in ihrem Kopf ein:
//
//     #erweiterung "namen".
//
// Der Ersteller sucht dann `namen.dll` (Windows) oder `namen.so` in den Ordnern hinter `--erweiterungen`, im
// Erweiterungsordner des Benutzers und im Ordner `erweiterungen` neben dem Ersteller, aber nie im Projekt.
//
// Diese Datei hängt von keiner anderen des Erstellers ab. Texte sind UTF-8 und enden nicht mit einer Null.
#ifndef SSS_ERWEITERUNG_H
#define SSS_ERWEITERUNG_H

#include <stddef.h> // NULL
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

// Fassung der Schnittstelle. Jede Ergänzung erhöht sie; sie steht immer am Ende, darum lädt ein Ersteller auch
// Erweiterungen für frühere Fassungen. Eine für eine spätere lehnt er ab.
#define SSS_ERWEITERUNG_VERSION 3

#if defined(_WIN32)
#define SSS_ERWEITERUNG_EXPORT __declspec(dllexport)
#else
#define SSS_ERWEITERUNG_EXPORT __attribute__((visibility("default")))
#endif

typedef struct SSS_text_t
{
    const char* daten;
    int64_t größe; // in Bytes
} SSS_text_t;

// Undurchsichtige Kennungen. Sie und alle Texte aus der Tabelle gelten, bis der laufende Rückruf zurückkehrt
typedef struct SSS_lauf_t SSS_lauf_t;     // eine Datei, an der die Erweiterung gerade arbeitet
typedef struct SSS_knoten_t SSS_knoten_t; // ein Knoten ihres Syntaxbaums; NULL ist überall erlaubt

typedef struct SSS_stelle_t
{
    SSS_text_t datei;
    int64_t anfang, ende; // Bytes in der Datei; `ende` gehört nicht mehr dazu
    int32_t zeile, spalte; // ab 1; 0: unbekannt
} SSS_stelle_t;

typedef enum SSS_schwere_e
{
    SSS_SCHWERE_FEHLER = 0, // beendet die Übersetzung
    SSS_SCHWERE_WARNUNG = 1,
} SSS_schwere_e;

// Arten der Knoten. Eine Nummer bleibt für immer dieselbe, neue kommen hinter die letzte ihrer Gruppe.
// Eine Erweiterung muss mit Nummern rechnen, die sie nicht kennt
typedef enum SSS_knoten_art_e
{
    SSS_KNOTEN_DATEI = 1, // Wurzel; ihre Kinder sind die Anweisungen der Datei
    // Ausdrücke
    SSS_KNOTEN_AUSDRUCK_UNGÜLTIG = 100,
    SSS_KNOTEN_AUSDRUCK_GANZZAHL = 101,
    SSS_KNOTEN_AUSDRUCK_DEZIMALZAHL = 102,
    SSS_KNOTEN_AUSDRUCK_TEXT = 103,
    SSS_KNOTEN_AUSDRUCK_BEZEICHNER = 104,
    SSS_KNOTEN_AUSDRUCK_KLAMMER = 105,
    SSS_KNOTEN_AUSDRUCK_BINÄR = 106,
    SSS_KNOTEN_AUSDRUCK_UNÄR = 107,
    SSS_KNOTEN_AUSDRUCK_EIGENSCHAFT = 108,
    SSS_KNOTEN_AUSDRUCK_INDEX = 109,
    SSS_KNOTEN_AUSDRUCK_AUFRUF = 110,
    SSS_KNOTEN_AUSDRUCK_REIHE = 111,
    SSS_KNOTEN_AUSDRUCK_IMPORT = 112,
    SSS_KNOTEN_AUSDRUCK_KOMPOSITUM = 113,
    SSS_KNOTEN_AUSDRUCK_AUSFÜHREN = 114,
    SSS_KNOTEN_AUSDRUCK_ROUTINE = 115,
    SSS_KNOTEN_AUSDRUCK_VARIANTE = 116,
    SSS_KNOTEN_AUSDRUCK_SCHABLONE = 117,
    SSS_KNOTEN_AUSDRUCK_ZERLEGEN = 118,
    SSS_KNOTEN_AUSDRUCK_WEICHE = 119,
    SSS_KNOTEN_AUSDRUCK_VARIANTE_KURZ = 120,
    SSS_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT = 121,
    SSS_KNOTEN_AUSDRUCK_ODER_ERGO = 122,
    SSS_KNOTEN_AUSDRUCK_VERTRAG = 123,
    SSS_KNOTEN_AUSDRUCK_TYP_ALIAS = 124,
    SSS_KNOTEN_AUSDRUCK_GENERIK_INSTANZ = 125,
    SSS_KNOTEN_AUSDRUCK_TYP_ALS = 126,
    SSS_KNOTEN_AUSDRUCK_UNDEFINIERT = 127,
    SSS_KNOTEN_AUSDRUCK_VARIADISCH = 128,
    SSS_KNOTEN_AUSDRUCK_TYP = 129,
    SSS_KNOTEN_AUSDRUCK_EINBETTEN = 130,
    SSS_KNOTEN_AUSDRUCK_VEREINIGUNG = 131,
    SSS_KNOTEN_AUSDRUCK_ERWEITERUNG = 132, // eigener Knoten einer Erweiterung, nur bis zu seinem Ersatz

    // Spezifizierungen: ein geschriebener Typ
    SSS_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG = 200,
    SSS_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER = 201,
    SSS_KNOTEN_SPEZIFIZIERUNG_FELD = 202,
    SSS_KNOTEN_SPEZIFIZIERUNG_ZEIGER = 203,
    SSS_KNOTEN_SPEZIFIZIERUNG_ROUTINE = 204,
    SSS_KNOTEN_SPEZIFIZIERUNG_DYN = 205,
    SSS_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT = 206,

    // Deklarationen
    SSS_KNOTEN_DEKLARATION_UNGÜLTIG = 300,
    SSS_KNOTEN_DEKLARATION_VARIABLE = 301,
    SSS_KNOTEN_DEKLARATION_SCHABLONE = 302,
    SSS_KNOTEN_DEKLARATION_ROUTINE = 303,
    SSS_KNOTEN_DEKLARATION_IMPORT = 304,
    SSS_KNOTEN_DEKLARATION_VARIANTE = 305,
    SSS_KNOTEN_DEKLARATION_VERTRAG = 306,
    SSS_KNOTEN_DEKLARATION_TYP_ALIAS = 307,
    SSS_KNOTEN_DEKLARATION_IMPL = 308,
    SSS_KNOTEN_DEKLARATION_UMGEBUNG_FELD = 309,
    SSS_KNOTEN_DEKLARATION_BIBLIOTHEK = 310,
    SSS_KNOTEN_DEKLARATION_FREMD_TYP = 311,
    SSS_KNOTEN_DEKLARATION_KONSTANTE = 312,
    SSS_KNOTEN_DEKLARATION_VEREINIGUNG = 313,

    // Anweisungen
    SSS_KNOTEN_ANWEISUNG_UNGÜLTIG = 400,
    SSS_KNOTEN_ANWEISUNG_ZUWEISUNG = 401,
    SSS_KNOTEN_ANWEISUNG_WENN = 402,
    SSS_KNOTEN_ANWEISUNG_FÜR = 403,
    SSS_KNOTEN_ANWEISUNG_BLOCK = 404,
    SSS_KNOTEN_ANWEISUNG_DEKLARATION = 405,
    SSS_KNOTEN_ANWEISUNG_IMPORT = 406,
    SSS_KNOTEN_ANWEISUNG_LADE = 407,
    SSS_KNOTEN_ANWEISUNG_AUSDRUCK = 408,
    SSS_KNOTEN_ANWEISUNG_FINAL = 409,
    SSS_KNOTEN_ANWEISUNG_WEICHE = 410,
    SSS_KNOTEN_ANWEISUNG_ERGO = 411,
    SSS_KNOTEN_ANWEISUNG_SOLANGE = 412,
    SSS_KNOTEN_ANWEISUNG_WEITER = 413,
    SSS_KNOTEN_ANWEISUNG_SPRUNG = 414,
    SSS_KNOTEN_ANWEISUNG_RAUS = 415,
    SSS_KNOTEN_ANWEISUNG_MARKIERUNG = 416,
    SSS_KNOTEN_ANWEISUNG_AUSGABE = 417,
    SSS_KNOTEN_ANWEISUNG_WERT = 418,
    SSS_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG = 419,
    SSS_KNOTEN_ANWEISUNG_ANNAHME = 420,
    SSS_KNOTEN_ANWEISUNG_UNERREICHBAR = 421,
    SSS_KNOTEN_ANWEISUNG_MIT_UMGEBUNG = 422,
    SSS_KNOTEN_ANWEISUNG_MIT = 423,
    SSS_KNOTEN_ANWEISUNG_BEDINGT = 424,
    SSS_KNOTEN_ANWEISUNG_FEHLER = 425,
    SSS_KNOTEN_ANWEISUNG_MIT_RAHMEN = 426,
    SSS_KNOTEN_ANWEISUNG_ERWEITERUNG = 427, // eigener Knoten einer Erweiterung, nur bis zu seinem Ersatz
} SSS_knoten_art_e;

// --- Eigene Syntax ---

// Wo ein Stück Quelltext steht
typedef enum SSS_ort_e
{
    SSS_ORT_AUSDRUCK = 1,
    SSS_ORT_ANWEISUNG = 2, // auch Deklarationen
    SSS_ORT_TYP = 3,
    SSS_ORT_OPERATOR = 4, // hinter einem Ausdruck, nur für Glieder, die `Operator` angemeldet hat
} SSS_ort_e;

typedef enum SSS_klasse_e
{
    SSS_KLASSE_ZIFFERN = 1, // ein Glied, das mit 0 bis 9 beginnt
    SSS_KLASSE_WÖRTER = 2,  // ein Glied, das wie ein Bezeichner beginnt
} SSS_klasse_e;

// Farbe eines eigenen Glieds im Editor
typedef enum SSS_farbe_e
{
    SSS_FARBE_KEINE = 0,
    SSS_FARBE_SCHLÜSSELWORT = 1,
    SSS_FARBE_TEXT = 2,
    SSS_FARBE_ZAHL = 3,
    SSS_FARBE_KOMMENTAR = 4,
    SSS_FARBE_OPERATOR = 5,
    SSS_FARBE_VARIABLE = 6,
    SSS_FARBE_FELD = 7,
    SSS_FARBE_TYP = 8,
    SSS_FARBE_ROUTINE = 9,
} SSS_farbe_e;

// Nummer des Glieds, mit dem ein Rohblock endet
#define SSS_GLIED_BLOCKENDE 0xFFFFFFFFu

typedef struct SSS_glied_t
{
    uint32_t nummer; // die eigene Nummer; 0: ein Glied von SSS oder einer anderen Erweiterung
    SSS_text_t text;
    SSS_stelle_t stelle;
} SSS_glied_t;

// --- Eingriffe in gewöhnliche Knoten ---

typedef enum SSS_zeitpunkt_e
{
    SSS_VOR_PRÜFUNG = 1,  // der Knoten hat noch keinen Typ
    SSS_NACH_PRÜFUNG = 2, // er ist ohne Fehler geprüft
    SSS_STATT_FEHLER = 3, // er hat genau einen der Fehler aus SSS_fehler_e
} SSS_zeitpunkt_e;

typedef enum SSS_fehler_e
{
    SSS_FEHLER_NAME = 1,        // der Name ist unbekannt. Knoten: BEZEICHNER, bei `Modul/Name` EIGENSCHAFT
    SSS_FEHLER_EIGENSCHAFT = 2, // weder Feld noch Methode. Knoten: bei `x/M(…)` der AUFRUF, sonst die EIGENSCHAFT
    SSS_FEHLER_OPERATOR = 3,    // geht mit diesen Typen nicht. Knoten: BINÄR, UNÄR oder INDEX
    SSS_FEHLER_UMWANDLUNG = 4,  // der Wert hat nicht den Typ, den die Stelle verlangt (`Zieltyp`). Knoten: der Wert
} SSS_fehler_e;

// Die Tabelle, die jeder Rückruf bekommt; sie gilt, solange der Prozess läuft. Neue Funktionen kommen ans Ende
typedef struct SSS_ersteller_t
{
    uint32_t version; // SSS_ERWEITERUNG_VERSION des Erstellers

    // Syntaxbaum lesen
    uint32_t (*Art)(SSS_lauf_t* lauf, SSS_knoten_t* knoten); // SSS_knoten_art_e; 0 bei NULL
    SSS_knoten_t* (*Eltern)(SSS_lauf_t* lauf, SSS_knoten_t* knoten); // NULL bei der Datei
    int64_t (*Kinderzahl)(SSS_lauf_t* lauf, SSS_knoten_t* knoten);
    SSS_knoten_t* (*Kind)(SSS_lauf_t* lauf, SSS_knoten_t* knoten, int64_t index); // NULL außerhalb
    // Was der Knoten nennt oder einführt, bei der Datei ihr Pfad; leer, wenn er keinen Namen hat
    SSS_text_t (*Name)(SSS_lauf_t* lauf, SSS_knoten_t* knoten);
    // Wie es in der Datei steht. Was eine Erweiterung eingesetzt hat, steht dort nicht: Es nennt die Stelle, die es ersetzt.
    // Ein Text am Rand kommt ohne sein Anführungszeichen
    SSS_text_t (*Quelltext)(SSS_lauf_t* lauf, SSS_knoten_t* knoten);
    void (*Stelle)(SSS_lauf_t* lauf, SSS_knoten_t* knoten, SSS_stelle_t* erg);
    // Der Typ, den der Ersteller bestimmt hat, z. B. `G32` oder `*Punkt`. Leer, wenn der Knoten keinen hat oder er
    // von den Typparametern einer generischen Routine abhängt
    SSS_text_t (*Typname)(SSS_lauf_t* lauf, SSS_knoten_t* knoten);

    // Meldet eine Diagnose am Knoten (SSS_schwere_e). Der Ersteller kopiert den Text und nennt die Erweiterung dazu
    void (*Melden)(SSS_lauf_t* lauf, uint32_t schwere, SSS_knoten_t* knoten, SSS_text_t text);

    // --- Ab Version 2. Jede Funktion wirkt nur in den Rückrufen, die dahinter stehen; sonst geschieht nichts, und sie
    // liefert 0 oder NULL. `Melden` geht in allen außer erweiterung_anmelden; mit NULL trifft es die laufende Stelle ---

    // Null Bytes, die für diese Datei bleiben: beim ersten Aufruf angelegt und genullt, danach dieselben. Der Lexer
    // beginnt mit neuen. (alle außer erweiterung_anmelden)
    void* (*Speicher)(SSS_lauf_t* lauf, int64_t größe);

    // Auslöser: Dort fragt der Lexer erweiterung_lexen, bevor er selbst liest. `nummer` ist nicht 0. Von mehreren gilt der
    // längste Text, eine Klasse zuletzt. Belegen zwei Erweiterungen einer Datei denselben, ist das ein Fehler.
    // (erweiterung_anmelden)
    void (*Auslöser)(SSS_lauf_t* lauf, uint32_t nummer, SSS_text_t text);
    void (*Klasse)(SSS_lauf_t* lauf, uint32_t nummer, uint32_t klasse); // SSS_klasse_e
    // `wort { … }`: Den Inhalt liest nicht SSS. Er endet an der passenden Klammer, bei `wort {{ … }}` am nächsten `}}`.
    // Daraus werden ein Glied `nummer` für den Anfang, die Glieder aus erweiterung_lexen (oder eins mit `nummer` und dem
    // ganzen Inhalt) und eins mit SSS_GLIED_BLOCKENDE
    void (*Rohblock)(SSS_lauf_t* lauf, uint32_t nummer, SSS_text_t wort);
    // Eigene Glieder mit dieser Nummer sind zweistellige Operatoren. Stärken von SSS: `∨` 20, `∧` 30, `==` 40, `<` 50,
    // `+` 70, `*` 80
    void (*Operator)(SSS_lauf_t* lauf, uint32_t nummer, uint32_t stärke);

    // Glieder für den Bereich [anfang, ende) des Texts, der Reihe nach und ohne Überlappung. (erweiterung_lexen)
    void (*Glied)(SSS_lauf_t* lauf, int64_t anfang, int64_t ende, uint32_t nummer, uint32_t farbe); // SSS_farbe_e
    // Ab `anfang` steht gewöhnliches SSS, höchstens bis `ende`. Es hört früher auf vor einer schließenden Klammer, die darin
    // nicht aufgeht; Klammern in Texten und Kommentaren zählen nicht. Liefert, wo es aufgehört hat
    int64_t (*Sss)(SSS_lauf_t* lauf, int64_t anfang, int64_t ende);
    // statt des Bereichs gewöhnliche Glieder aus `text`
    void (*Stattdessen)(SSS_lauf_t* lauf, int64_t anfang, int64_t ende, SSS_text_t text);

    // Die Glieder ab der laufenden Stelle; `versatz` 0 ist das nächste. Liefert 0 am Ende der Datei. (erweiterung_lesen)
    uint32_t (*Vorschau)(SSS_lauf_t* lauf, int64_t versatz, SSS_glied_t* erg);
    void (*Weiter)(SSS_lauf_t* lauf);
    // Überspringt das nächste Glied, wenn es diesen Text hat; sonst eine Meldung und 0
    uint32_t (*Erwarte)(SSS_lauf_t* lauf, SSS_text_t text);
    // Liest ab hier gewöhnliches SSS. NULL, wenn das misslingt; das ist dann gemeldet
    SSS_knoten_t* (*Lesen)(SSS_lauf_t* lauf, uint32_t ort);

    // Ein eigener Knoten: ein Ausdruck oder eine Anweisung. erweiterung_ersetzen macht daraus später gewöhnliche; bis
    // dahin trägt er `nummer`, `text` (über `Name`) und Kinder. (erweiterung_lesen)
    SSS_knoten_t* (*Eigener)(SSS_lauf_t* lauf, uint32_t ort, uint32_t nummer, SSS_text_t text);
    void (*Anhängen)(SSS_lauf_t* lauf, SSS_knoten_t* eigener, SSS_knoten_t* kind);
    uint32_t (*Nummer)(SSS_lauf_t* lauf, SSS_knoten_t* eigener); // auch in erweiterung_ersetzen
    // Diesen Namen der Datei benutzt der spätere Ersatz. Nur nötig, wenn der Knoten in einer Konstante, einem `#wenn` oder
    // `#!` stehen kann: Dort entscheidet sich vor der Semantik, was gebraucht wird. (erweiterung_lesen; in
    // erweiterung_anmelden gilt es für jede solche Stelle der Datei, für die Eingriffe)
    void (*Benutzt)(SSS_lauf_t* lauf, SSS_text_t name);

    // Gewöhnliche Knoten aus SSS-Text. `$1` ist das erste Kind von `eigener`, `$2` das zweite; ohne Platzhalter darf er
    // NULL sein. Namen gelten wie an der Stelle des eigenen Knotens. (erweiterung_lesen, erweiterung_ersetzen,
    // erweiterung_eingreifen; dort darf `eigener` auch ein gewöhnlicher Knoten sein)
    SSS_knoten_t* (*Vorlage)(SSS_lauf_t* lauf, uint32_t ort, SSS_text_t text, SSS_knoten_t* eigener);

    // --- Ab Version 3 ---

    // Meldet einen Eingriff an. `art` ist die Art der Knoten (SSS_knoten_art_e), bei SSS_STATT_FEHLER der Fehler
    // (SSS_fehler_e). Es gehen Ausdrücke mit einem Wert und Anweisungen, nicht aber UNGÜLTIG, KLAMMER, REIHE, VARIADISCH,
    // TYP, Deklarationen von Typen, IMPORT, LADE, BEDINGT, FEHLER und ERWEITERUNG. (erweiterung_anmelden)
    void (*Eingriff)(SSS_lauf_t* lauf, uint32_t zeitpunkt, uint32_t art);
    // Bei SSS_FEHLER_UMWANDLUNG der Typ, den die Stelle verlangt, geschrieben wie bei `Typname`; sonst leer
    SSS_text_t (*Zieltyp)(SSS_lauf_t* lauf);
    // Das Zeichen von BINÄR, UNÄR und ZUWEISUNG, etwa `+`, `∧` oder `+=`; sonst leer. (überall)
    SSS_text_t (*Zeichen)(SSS_lauf_t* lauf, SSS_knoten_t* knoten);
} SSS_ersteller_t;

// --- Was eine Erweiterung exportiert: je Aufgabe eine Funktion ---
//
// Keine Funktionszeiger zum Eintragen, damit sich eine Erweiterung in jeder Sprache schreiben lässt, die C-Funktionen
// exportiert, auch in SSS mit `#export` und d/std/erweiterung.sss. Darum bekommt keine eine
// Schablone per Wert: Das kann `#export` nicht

// Liefert SSS_ERWEITERUNG_VERSION. Wird zuerst gerufen: passt sie nicht, geschieht nichts weiter
SSS_ERWEITERUNG_EXPORT uint32_t erweiterung_version(void);

// Die folgenden Funktionen sind einzeln freiwillig, eine davon muss da sein. Sie laufen nie in zwei Fäden zugleich

// Läuft einmal nach dem Laden und nennt Auslöser, Operatoren und Eingriffe
SSS_ERWEITERUNG_EXPORT void erweiterung_anmelden(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf);

// An einem Auslöser: `text` ist der Rest der Datei ab dort, bei einem Rohblock sein Inhalt. Liefert, wie viele Bytes davon
// gelesen sind; 0 lehnt ab, dann liest der Lexer selbst. Ein Rohblock ist immer ganz gelesen
SSS_ERWEITERUNG_EXPORT int64_t erweiterung_lexen(
    const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, uint32_t nummer, const SSS_text_t* text);

// Der Parser steht vor einem Glied dieser Erweiterung, bei SSS_ORT_OPERATOR hinter dem Ausdruck `links`. Liefert einen
// Knoten aus `Eigener`, `Vorlage` oder `Lesen`. NULL an SSS_ORT_ANWEISUNG, ohne etwas zu lesen: Hier beginnt ein Ausdruck.
// An SSS_ORT_TYP gibt es keine eigenen Knoten
SSS_ERWEITERUNG_EXPORT SSS_knoten_t* erweiterung_lesen(
    const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, uint32_t ort, SSS_knoten_t* links);

// Während der Prüfung: Liefert mit `Vorlage`, was an die Stelle des eigenen Knotens tritt. `Typname` nennt hier die Typen
// der Kinder, die Ausdrücke sind; leer, wenn ein Kind einen Fehler hat oder sein Typ noch offen ist
SSS_ERWEITERUNG_EXPORT SSS_knoten_t* erweiterung_ersetzen(
    const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, SSS_knoten_t* eigener);

// Während der Prüfung an jedem Knoten, für den `Eingriff` angemeldet ist; `fehler` ist 0 oder aus SSS_fehler_e. Liefert mit
// `Vorlage`, was an seine Stelle tritt, oder eines seiner Kinder. NULL: Er bleibt. Der Ersatz wird geprüft wie jeder
// andere Knoten; zum selben Zeitpunkt kommt er nicht noch einmal an diese Erweiterung, wohl aber an die nächsten im Kopf
// der Datei.
//
// - `$1`, `$2` in der Vorlage sind die Kinder von `knoten`. Für andere Knoten oder ihn selbst sammelt sie `Eigener` mit
//   `Anhängen`; der eigene Knoten ist dann nur die Liste und nie der Ersatz
// - Vor der Prüfung bestimmt `Typname` den Typ eines Kindes an einer Kopie
// - SSS_STATT_FEHLER: Mit einem Ersatz entfällt der Fehler. Meldet die Erweiterung ohne Ersatz selbst einen, gilt ihrer
// - Derselbe Quelltext kann mehrmals drankommen: in Kopien für `Typname` und in jeder Ausprägung einer generischen
//   Routine. In deren Definition, wo die Typen offen sind, geschieht nichts
// - Ein Ersatz, der erst nach der Prüfung oder statt eines Fehlers kommt, geht nicht mehr an SSS_VOR_PRÜFUNG dieser
//   Erweiterung und der vor ihr
// - Nicht angeboten werden Feldnamen hinter `/`, das `x/M` in `x/M(…)`, unbekannte Typen und die Wahl einer Überladung
// - Die Eltern des Knotens sind nicht zu sehen
SSS_ERWEITERUNG_EXPORT SSS_knoten_t* erweiterung_eingreifen(
    const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, uint32_t zeitpunkt, uint32_t fehler, SSS_knoten_t* knoten);

// Läuft für jede Datei, die die Erweiterung einschaltet, sobald sie ohne Fehler geprüft ist. `datei` ist die Wurzel ihres
// Syntaxbaums
SSS_ERWEITERUNG_EXPORT void erweiterung_datei(
    const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, SSS_knoten_t* datei);

#ifdef __cplusplus
}
#endif

#endif
