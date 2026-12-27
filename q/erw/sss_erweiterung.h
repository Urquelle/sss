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

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

// Fassung der Schnittstelle. Jede Ergänzung erhöht sie; sie steht immer am Ende, darum lädt ein Ersteller auch
// Erweiterungen für frühere Fassungen. Eine für eine spätere lehnt er ab.
#define SSS_ERWEITERUNG_VERSION 1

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
typedef struct SSS_lauf_t SSS_lauf_t;     // eine Datei, die gerade geprüft wird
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
} SSS_knoten_art_e;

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
    SSS_text_t (*Quelltext)(SSS_lauf_t* lauf, SSS_knoten_t* knoten);
    void (*Stelle)(SSS_lauf_t* lauf, SSS_knoten_t* knoten, SSS_stelle_t* erg);
    // Der Typ, den der Ersteller bestimmt hat, z. B. `G32` oder `*Punkt`. Leer, wenn der Knoten keinen hat oder er
    // von den Typparametern einer generischen Routine abhängt
    SSS_text_t (*Typname)(SSS_lauf_t* lauf, SSS_knoten_t* knoten);

    // Meldet eine Diagnose am Knoten (SSS_schwere_e). Der Ersteller kopiert den Text und nennt die Erweiterung dazu
    void (*Melden)(SSS_lauf_t* lauf, uint32_t schwere, SSS_knoten_t* knoten, SSS_text_t text);
} SSS_ersteller_t;

// --- Was eine Erweiterung exportiert: je Aufgabe eine Funktion ---
//
// Keine Funktionszeiger zum Eintragen, damit sich eine Erweiterung in jeder Sprache schreiben lässt, die C-Funktionen
// exportiert, auch in SSS mit `#export` (dort sind Namen mit »sss_« vergeben)

// Liefert SSS_ERWEITERUNG_VERSION. Wird zuerst gerufen: passt sie nicht, geschieht nichts weiter
SSS_ERWEITERUNG_EXPORT uint32_t erweiterung_version(void);

// Läuft für jede Datei, die die Erweiterung einschaltet, sobald sie ohne Fehler geprüft ist. `datei` ist die Wurzel ihres
// Syntaxbaums. Nie von zwei Fäden zugleich, aber auch nicht immer vom selben
SSS_ERWEITERUNG_EXPORT void erweiterung_datei(
    const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, SSS_knoten_t* datei);

#ifdef __cplusplus
}
#endif

#endif
