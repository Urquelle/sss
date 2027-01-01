// Schnittstelle für Erweiterungen des SSS-Erstellers (k/extensions.md)
//
// Eine Erweiterung ist eine gemeinsame C-Bibliothek (.dll oder .so). Eine Quelldatei schaltet sie in ihrem Kopf ein:
//
//     #erweiterung "namen".
//
// Ein Frontend braucht das nicht: Es liest die Dateien mit seiner Endung (`Frontend`).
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
#define SSS_ERWEITERUNG_VERSION 8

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
    SSS_KNOTEN_AUSDRUCK_CODE = 133, // `#code { … }`; seine Kinder sind die Ausdrücke der Lücken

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

// --- Editor ---

// Wonach der Editor an einer Stelle fragt
typedef enum SSS_dienst_e
{
    SSS_DIENST_HOVER = 1,             // was steht hier? Antwort: `Zeige`
    SSS_DIENST_SPRUNGZIEL = 2,        // wo ist es deklariert? Antwort: `Sprungziel`
    SSS_DIENST_VERVOLLSTÄNDIGUNG = 3, // was kann hier stehen? Antwort: je Eintrag ein `Vorschlag`
} SSS_dienst_e;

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

// --- Backends ---
//
// Ein Backend übersetzt das fertige Programm: `--backend name` ruft erweiterung_backend. Es liest die optimierte
// Zwischensprache (IR) über Nummern, ab 0 gezählt, und kann sie nicht ändern. Was es liefert und kann, nennt es in
// erweiterung_anmelden; braucht ein Programm mehr, meldet der Ersteller das vorher mit der Stelle im Quelltext.

// Was ein Backend liefert
typedef enum SSS_liefert_e
{
    SSS_LIEFERT_OBJEKT = 1, // eine Objektdatei; der Ersteller bindet sie mit seiner Laufzeit (sss_laufzeit.h)
    SSS_LIEFERT_DATEI = 2, // das fertige Ergebnis für `-o`
} SSS_liefert_e;

// Was es über die Befehle hinaus kann
typedef enum SSS_kann_e
{
    SSS_KANN_BIBLIOTHEK = 1, // --bib
    SSS_KANN_INSPEKTION = 2, // --inspektion: Zeilen und Variablen für Debugger
    SSS_KANN_FREMD = 3, // Routinen aus C rufen
    SSS_KANN_FREMD_SCHABLONE = 4, // dabei Schablonen als Wert: SSS_PARAMETER_STAPEL und `register1`
    SSS_KANN_GANZ128 = 5, // G128 und N128
    SSS_KANN_BÜNDEL = 6, // die Typen ab SSS_TYP_G8X16
} SSS_kann_e;

// --- Durchläufe ---
//
// Ein Durchlauf ändert die IR: `--durchlauf name` ruft erweiterung_durchlauf. Er liest sie mit denselben Funktionen wie ein
// Backend und sieht dabei alle Routinen, auch die, die das Programm nie erreicht. Auf `#!` wirkt er nicht. Danach prüft der
// Ersteller die IR. Findet er etwas, endet der Bau mit einem Fehler, der die Erweiterung nennt. Ob sie noch richtig rechnet,
// prüft niemand

// Wann ein Durchlauf läuft
typedef enum SSS_durchlauf_e
{
    SSS_VOR_OPTIMIERUNG = 1,  // jeder Aufruf aus dem Quelltext steht noch da, Variablen liegen in ALLOKA
    SSS_NACH_OPTIMIERUNG = 2, // so geht die IR an das Backend
} SSS_durchlauf_e;

// Wofür die IR gemacht ist. Zeiger haben immer 64 Bit
typedef enum SSS_ziel_e
{
    SSS_ZIEL_WINDOWS = 1, // x86-64
    SSS_ZIEL_LINUX = 2, // x86-64
    SSS_ZIEL_WEB = 3, // nur mit SSS_LIEFERT_DATEI
} SSS_ziel_e;

// Merkmale einer Routine, zusammengezählt
typedef enum SSS_routine_merkmal_e
{
    SSS_ROUTINE_FREMD = 1, // aus C, ohne Blöcke; `symbol` ist ihr Name
    SSS_ROUTINE_VARIADISCH = 2, // aus C mit `...`: Aufrufe haben oft mehr Argumente als Parameter
    SSS_ROUTINE_ZEIGER = 4, // nur die Signatur eines Funktionszeigers aus C
    SSS_ROUTINE_EXPORT = 8, // C ruft sie unter `symbol`
    SSS_ROUTINE_RÜCKGABE_NISCHE = 16, // nach C geht statt der gelieferten Adresse der Zeiger, der dort steht
} SSS_routine_merkmal_e;

// Merkmale eines Parameters, zusammengezählt
typedef enum SSS_parameter_merkmal_e
{
    SSS_PARAMETER_NISCHE = 1, // C übergibt einen Zeiger, die Routine erwartet die Adresse, an der er steht
    SSS_PARAMETER_STAPEL = 2, // ein Stück einer Schablone, das unter Linux immer auf dem Stapel liegt
} SSS_parameter_merkmal_e;

// Typen der IR. Schmale ganze Zahlen gelten als auf 64 Bit erweitert, mit oder ohne Vorzeichen
typedef enum SSS_typ_e
{
    SSS_TYP_EINHEIT = 1, // kein Wert
    SSS_TYP_BOOL = 2, // 0 oder 1, ein Byte
    SSS_TYP_G8 = 3,
    SSS_TYP_G16 = 4,
    SSS_TYP_G32 = 5,
    SSS_TYP_G64 = 6,
    SSS_TYP_N8 = 7,
    SSS_TYP_N16 = 8,
    SSS_TYP_N32 = 9,
    SSS_TYP_N64 = 10,
    SSS_TYP_D32 = 11,
    SSS_TYP_D64 = 12,
    SSS_TYP_ZEIGER = 13, // 8 Bytes, verglichen ohne Vorzeichen
    SSS_TYP_TEXT = 14, // Adresse eines Verbunds { Adresse; Bytes | N64 }
    SSS_TYP_G128 = 15, // mit SSS_KANN_GANZ128
    SSS_TYP_N128 = 16,
    SSS_TYP_G8X16 = 20, // Bündel zu 16 Bytes, mit SSS_KANN_BÜNDEL; größere teilt der Ersteller vorher
    SSS_TYP_G16X8 = 21,
    SSS_TYP_G32X4 = 22,
    SSS_TYP_G64X2 = 23,
    SSS_TYP_N8X16 = 24,
    SSS_TYP_N16X8 = 25,
    SSS_TYP_N32X4 = 26,
    SSS_TYP_N64X2 = 27,
    SSS_TYP_D32X4 = 28,
    SSS_TYP_D64X2 = 29,
    SSS_TYP_G8X32 = 30, // Bündel zu 32 Bytes, nur in erweiterung_durchlauf
    SSS_TYP_G16X16 = 31,
    SSS_TYP_G32X8 = 32,
    SSS_TYP_G64X4 = 33,
    SSS_TYP_N8X32 = 34,
    SSS_TYP_N16X16 = 35,
    SSS_TYP_N32X8 = 36,
    SSS_TYP_N64X4 = 37,
    SSS_TYP_D32X8 = 38,
    SSS_TYP_D64X4 = 39,
} SSS_typ_e;

// Funktionen von SSS_BEFEHL_MATHE
typedef enum SSS_mathe_e
{
    SSS_MATHE_WURZEL = 0,
    SSS_MATHE_SIN = 1,
    SSS_MATHE_KOS = 2,
    SSS_MATHE_TAN = 3,
    SSS_MATHE_ASIN = 4,
    SSS_MATHE_AKOS = 5,
    SSS_MATHE_ATAN = 6,
    SSS_MATHE_EXP = 7,
    SSS_MATHE_LOG = 8,
    SSS_MATHE_LOG2 = 9,
    SSS_MATHE_LOG10 = 10,
    SSS_MATHE_BODEN = 11,
    SSS_MATHE_DECKE = 12,
    SSS_MATHE_RUNDE = 13, // halbe weg von der Null
    SSS_MATHE_ABS = 14,
    SSS_MATHE_ATAN2 = 15, // atan2(links, rechts)
    SSS_MATHE_POTENZ = 16, // links hoch rechts
} SSS_mathe_e;

// Arten von SSS_BEFEHL_AUSGABE
typedef enum SSS_ausgabe_e
{
    SSS_AUSGABE_WERT = 0, // links in der Schreibweise von #ausgabe, mit Zeilenende
    SSS_AUSGABE_ROH = 1, // links ist die Adresse eines Verbunds { Adresse; Bytes }
    SSS_AUSGABE_DEZIMAL_BYTES = 2, // wandelt eine Kommazahl im Puffer links (sss_rt_dezimal_bytes)
    SSS_AUSGABE_ANFANG = 3, // Beginn einer zusammengesetzten Zeile
    SSS_AUSGABE_ENDE = 4, // ihr Ende
    SSS_AUSGABE_ROH_TEXT = 5, // TEXT links ohne »«
    SSS_AUSGABE_TEIL = 6, // wie WERT, ohne Zeilenende
} SSS_ausgabe_e;

// Rechnungen von SSS_BEFEHL_BÜNDEL_RECHNEN
typedef enum SSS_bündel_e
{
    SSS_BÜNDEL_MIN = 0,
    SSS_BÜNDEL_MAX = 1,
    SSS_BÜNDEL_ADDIERE_GESÄTTIGT = 2,
    SSS_BÜNDEL_SUBTRAHIERE_GESÄTTIGT = 3,
    SSS_BÜNDEL_MITTEL = 4,
    SSS_BÜNDEL_MAL_HOCH = 5,
    SSS_BÜNDEL_MAL_PAARE = 6,
    SSS_BÜNDEL_VERZAHNEN_UNTEN = 7,
    SSS_BÜNDEL_VERZAHNEN_OBEN = 8,
    SSS_BÜNDEL_TAFEL = 9,
    SSS_BÜNDEL_VERENGEN = 10,
    SSS_BÜNDEL_BETRAG = 11, // ab hier nur links
    SSS_BÜNDEL_ERWEITERN_UNTEN = 12,
    SSS_BÜNDEL_ERWEITERN_OBEN = 13,
    SSS_BÜNDEL_UMDEUTEN = 14,
} SSS_bündel_e;

// Befehle der IR. `ziel`, `links` und `rechts` sind Nummern von Werten; jeder Wert entsteht genau einmal, durch einen
// Befehl oder als Parameter eines Blocks. Eine Falle ruft `panik_routine` mit ihrer Nummer als G64, ohne eine
// sss_rt_panik_grund. Neue Befehle kommen dazu; der Ersteller gibt einem Backend nur, was es mit `KannBefehl` nennt
typedef enum SSS_befehl_art_e
{
    // Werte
    SSS_BEFEHL_KONST_GANZ = 1, // ziel = zahl; bei 128 Bit ist `hoch` die obere Hälfte
    SSS_BEFEHL_KONST_DEZIMAL = 2, // ziel = dezimal
    SSS_BEFEHL_KONST_BOOL = 3, // ziel = zahl != 0
    SSS_BEFEHL_KONST_TEXT = 4, // ziel = Adresse eines Verbunds { Adresse; Bytes } zu Text Nummer `zahl`
    SSS_BEFEHL_KONST_NICHTS = 5, // ziel = 0
    SSS_BEFEHL_PARAMETER = 6, // ziel = Parameter Nummer `zahl`
    SSS_BEFEHL_KOPIE = 7, // ziel = links
    // ziel = links; `zahl` ist der Typ, als der links gilt. Kommazahlen runden zur Null hin; was in 64 Bit nicht
    // passt, wird G64s kleinste Zahl. Danach zählen die unteren Bits
    SSS_BEFEHL_WANDELN = 8,
    // Rechnen. Läuft es über und `prüft_überlauf` ist gesetzt: Falle 1
    SSS_BEFEHL_ADD = 20,
    SSS_BEFEHL_SUB = 21,
    SSS_BEFEHL_MUL = 22,
    SSS_BEFEHL_DIV = 23, // durch 0: Falle 2, auch bei Kommazahlen. Kleinste Zahl : -1 bricht immer um
    SSS_BEFEHL_MOD = 24, // durch 0: Falle 3. Vorzeichen wie links
    SSS_BEFEHL_NEG = 25, // ziel = -links, bricht immer um
    SSS_BEFEHL_ADD_UMBRUCH = 26, // bricht immer um
    SSS_BEFEHL_SUB_UMBRUCH = 27,
    SSS_BEFEHL_MUL_UMBRUCH = 28,
    SSS_BEFEHL_NICHT = 29, // ziel = links == 0
    SSS_BEFEHL_BIT_NICHT = 30,
    SSS_BEFEHL_BIT_UND = 31,
    SSS_BEFEHL_BIT_ODER = 32,
    SSS_BEFEHL_BIT_XOR = 33,
    SSS_BEFEHL_SCHIEBEN_LINKS = 34, // Weite in rechts, davon zählen die unteren 6 Bits, bei 128 Bit 7
    SSS_BEFEHL_SCHIEBEN_RECHTS = 35, // ebenso; mit Vorzeichen, wenn der Typ eins hat
    SSS_BEFEHL_MATHE = 36, // ziel = Funktion `zahl` (SSS_mathe_e) von links und rechts
    // Vergleiche liefern BOOL; wie verglichen wird, sagt der Typ von links
    SSS_BEFEHL_GLEICH = 40,
    SSS_BEFEHL_UNGLEICH = 41, // mit NaN wahr, alle anderen mit NaN unwahr
    SSS_BEFEHL_KLEINER = 42,
    SSS_BEFEHL_KLEINER_GLEICH = 43,
    SSS_BEFEHL_GRÖSSER = 44,
    SSS_BEFEHL_GRÖSSER_GLEICH = 45,
    SSS_BEFEHL_TEXT_VERGLEICHEN = 46, // ziel = -1, 0 oder 1 nach Bytes; links und rechts sind TEXT
    // Speicher. Ein Zugriff auf Adresse 0 ist Falle 5; ausgerichtet sind Adressen nicht immer
    SSS_BEFEHL_ALLOKA = 60, // ziel = Adresse von `zahl` genullten Bytes, auf 8 ausgerichtet. Sie gehören der Routine
    SSS_BEFEHL_GLOBAL_ADRESSE = 61, // von Global Nummer `zahl`
    SSS_BEFEHL_VTABLE_ADRESSE = 62, // von Vtable Nummer `zahl`: einem Feld von Routinenadressen, ab Version 8 auch von
                                   // Adressen anderer Vtables (`Vtabletafel`)
    SSS_BEFEHL_ROUTINE_ADRESSE = 63, // von Routine Nummer `zahl`, nie 0
    SSS_BEFEHL_RÜCKRUF_ADRESSE = 64, // eines Einstiegs, über den C die Routine `zahl` ruft
    SSS_BEFEHL_ADRESSE_VERSATZ = 65, // ziel = links + zahl
    SSS_BEFEHL_ADRESSE_INDEX = 66, // ziel = links + rechts * zahl
    SSS_BEFEHL_LADEN = 67, // ziel = *links
    SSS_BEFEHL_SPEICHERN = 68, // *links = rechts, beide vom Typ `typ`
    SSS_BEFEHL_KOPIEREN = 69, // `zahl` Bytes von rechts nach links; dürfen sich überlappen
    SSS_BEFEHL_NULLEN = 70, // `zahl` Bytes ab links
    SSS_BEFEHL_SPEICHER_KOPIEREN = 71, // wie KOPIEREN, Bytes in Argument 0
    SSS_BEFEHL_SPEICHER_SETZEN = 72, // ab links Byte rechts, Bytes in Argument 0
    SSS_BEFEHL_SPEICHER_VERGLEICHEN = 73, // ziel = -1, 0 oder 1, Bytes in Argument 0
    // Atomar und sequentiell konsistent; links ist die Adresse
    SSS_BEFEHL_ATOMAR_LADEN = 80,
    SSS_BEFEHL_ATOMAR_SPEICHERN = 81,
    SSS_BEFEHL_ATOMAR_ADDIEREN = 82, // liefert den alten Wert
    SSS_BEFEHL_ATOMAR_TAUSCHEN = 83, // liefert den alten Wert
    SSS_BEFEHL_ATOMAR_TAUSCHEN_WENN = 84, // rechts wird erwartet, Argument 0 ist der neue Wert; liefert den alten
    // Fäden
    // ziel = Kennung; links Routine, rechts Daten, Argument 0 Stapelgröße. Die umgebung wird kopiert
    SSS_BEFEHL_FADEN_STARTEN = 90,
    SSS_BEFEHL_FADEN_WARTEN = 91, // auf Kennung links
    SSS_BEFEHL_FADEN_LOSLÖSEN = 92,
    // Fasern (std/faser) und die Sperren, die mit ihnen gelten: je ein Ruf von sss_rt_faser_… und sss_rt_adresse_…
    SSS_BEFEHL_FASER_STARTEN = 93, // wie FADEN_STARTEN; ziel = 0, wenn es nicht geht
    SSS_BEFEHL_FASER_NACHGEBEN = 94,
    SSS_BEFEHL_ADRESSE_WARTEN = 95, // links Adresse, rechts erwarteter Wert, Argument 0 Nanosekunden; ziel = 0: Zeit um
    SSS_BEFEHL_ADRESSE_WECKEN = 96, // links Adresse, rechts höchstens so viele
    SSS_BEFEHL_FASER_DIENST = 97, // ziel = sss_rt_faser_dienst(links, rechts)
    // Aufrufe. Die umgebung der Routine geht an jede gerufene mit. Kennt eine Routine `rückgabe_bytes` oder liefert
    // Adressen eigener ALLOKA, müssen diese Bytes nur bis zur nächsten ALLOKA oder dem nächsten Aufruf des Rufers
    // halten
    SSS_BEFEHL_AUFRUF = 100, // Routine Nummer `zahl` mit Argumenten; bei SSS_ROUTINE_ZEIGER steht ihre Adresse in links
    // links ist die Adresse; 0 ist Falle 5. `hoch`: `rückgabe_bytes` aller möglichen Ziele
    SSS_BEFEHL_AUFRUF_INDIREKT = 101,
    SSS_BEFEHL_ERGEBNIS = 102, // ziel = Ergebnis Nummer `zahl` des Aufrufs davor
    // Umgebung: ein Verbund, den jede Routine geerbt bekommt
    SSS_BEFEHL_UMGEBUNG_LADEN = 110, // ziel = ihre Adresse
    SSS_BEFEHL_UMGEBUNG_SETZEN = 111, // = links, bis diese Routine endet
    SSS_BEFEHL_UMGEBUNG_MERKEN = 112, // links gilt für Rückrufe aus C
    // Ausgabe und Betriebssystem
    SSS_BEFEHL_AUSGABE = 120, // links nach SSS_ausgabe_e in `zahl`
    SSS_BEFEHL_PROTOKOLL_ZEILE = 121, // Stufe links, Nachricht rechts
    SSS_BEFEHL_LECK_MELDEN = 122, // offene Blöcke links, doppelte Freigaben rechts
    SSS_BEFEHL_PROGRAMM_ARGUMENTE = 123, // ziel = 0: Das Programm fragt das Betriebssystem selbst
    SSS_BEFEHL_PROZESSOR_KANN = 124, // ziel = Stufe `zahl` vorhanden? 0 immer, 1 ist AVX2
    SSS_BEFEHL_WERKBANK = 125, // ruft den Ersteller (`#!` und VM); nur in erweiterung_durchlauf, dort nicht anzulegen
    // Schreibt laufende Aufrufe ab links, höchstens rechts Stück; ziel = Anzahl. Ein Backend, das seine Rahmen nicht kennt,
    // liefert 0
    SSS_BEFEHL_STAPELVERLAUF = 126,
    // Enden: genau einer als letzter Befehl eines Blocks
    SSS_BEFEHL_SPRUNG = 200, // nach `dann_block`; die Argumente werden dessen Parameter, alle zugleich
    SSS_BEFEHL_VERZWEIGUNG = 201, // links wahr: `dann_block` mit `argumente`, sonst `sonst_block` mit `sonst_argumente`
    SSS_BEFEHL_RÜCKGABE = 202, // die Argumente; ohne sie links, wenn es eins gibt
    SSS_BEFEHL_PANIK = 203, // Meldung ist TEXT links oder Text Nummer `zahl`. hoch != 0: schon gemeldet, nur beenden
    // Bündel. Auch Rechnen, Vergleiche, LADEN, SPEICHERN, MATHE und WANDELN gelten je Bahn. Eine Maske hat Bahnen aus
    // lauter Einsen oder Nullen
    SSS_BEFEHL_KONST_BÜNDEL = 300, // die 16 Bytes in `zahl` und `hoch`
    SSS_BEFEHL_BÜNDEL_ALLE = 301, // links in jede Bahn
    SSS_BEFEHL_BÜNDEL_BAHN_LESEN = 302, // Bahn `zahl`
    SSS_BEFEHL_BÜNDEL_BAHN_SETZEN = 303, // links, mit rechts in Bahn `zahl`
    SSS_BEFEHL_BÜNDEL_WÄHLEN = 304, // wo Maske links wahr ist rechts, sonst Argument 0
    // von Maske links; `zahl` 0: Bit i ist Bahn i, 1: Anzahl, 2: die erste, ohne eine die Zahl der Bahnen
    SSS_BEFEHL_BÜNDEL_BITS = 305,
    SSS_BEFEHL_BÜNDEL_ORDNEN = 306, // je Byte die Quellstelle in `zahl` und `hoch`, über 15 wird 0
    SSS_BEFEHL_BÜNDEL_RECHNEN = 307, // SSS_bündel_e in `zahl`
    SSS_BEFEHL_BÜNDEL_FÜGEN = 308, // links und rechts sind die Hälften von 32 Bytes; nur in erweiterung_durchlauf
    SSS_BEFEHL_BÜNDEL_HÄLFTE = 309, // die untere (`zahl` 0) oder obere (1) davon; ebenso
} SSS_befehl_art_e;

typedef struct SSS_programm_t
{
    int64_t routinen, globale, vtables, texte, bibliotheken; // Anzahlen
    int64_t start;           // Nummer der Startroutine; -1: keine. Parameter vom Typ ZEIGER bekommen 64 genullte Bytes
    int64_t vorbereitung;    // läuft einmal davor; -1: keine
    int64_t umgebung_bytes;
    uint32_t ziel;           // SSS_ziel_e
    uint32_t prüft_überlauf; // siehe SSS_BEFEHL_ADD
    uint32_t als_bibliothek; // `--bib`: Einstiege sind die Routinen mit SSS_ROUTINE_EXPORT
    uint32_t inspektion;
} SSS_programm_t;

typedef struct SSS_routine_t
{
    SSS_text_t name;
    SSS_text_t symbol;      // Name in C, sonst leer
    uint32_t merkmale;      // SSS_routine_merkmal_e
    uint32_t rückgabe;      // SSS_typ_e, bei mehreren Werten der erste
    int64_t rückgabe_bytes; // so groß ist der Verbund, dessen Adresse sie liefert; 0: keiner oder unbekannt
    int64_t parameter, rückgaben, blöcke, werte; // Anzahlen; `rückgaben` ist nur bei mehreren nicht 0
    int64_t bibliothek;     // aus der sie kommt; -1: keine
    // SSS_KANN_FREMD_SCHABLONE: Eine Schablone kommt in diesen Registern zurück (1: ganze Zahl, 2: Kommazahl, 0: keins),
    // je 8 Bytes. Das letzte Argument des Aufrufs geht dann nicht an C, sondern ist die Adresse für sie
    uint32_t register1, register2;
} SSS_routine_t;

typedef struct SSS_befehl_t
{
    uint32_t art;           // SSS_befehl_art_e
    uint32_t typ;           // SSS_typ_e
    int64_t ziel, links, rechts; // -1: keiner
    int64_t zahl, hoch;
    double dezimal;
    int64_t dann_block, sonst_block; // -1: keiner
    int64_t argumente, sonst_argumente; // Anzahlen
    int64_t panik_routine;  // -1: keine
} SSS_befehl_t;

// Ein Befehl ohne Werte, Blöcke und Argumente, zum Ausfüllen: 0 wäre überall eine gültige Nummer
static inline SSS_befehl_t
sss_befehl(uint32_t art, uint32_t typ)
{
    SSS_befehl_t b;
    b.art = art;
    b.typ = typ;
    b.ziel = b.links = b.rechts = -1;
    b.zahl = b.hoch = 0;
    b.dezimal = 0;
    b.dann_block = b.sonst_block = -1;
    b.argumente = b.sonst_argumente = 0;
    b.panik_routine = -1;
    return b;
}

typedef struct SSS_global_t
{
    SSS_text_t name;
    int64_t bytes; // zu Beginn genullt
    int64_t ausrichtung;
} SSS_global_t;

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
    // beginnt mit neuen. (alle außer erweiterung_anmelden, erweiterung_backend und erweiterung_durchlauf)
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

    // Die Glieder ab der laufenden Stelle; `versatz` 0 ist das nächste. Liefert 0 am Ende der Datei. (erweiterung_lesen,
    // erweiterung_editor; dort geht es mit negativem `versatz` auch zurück)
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

    // --- Ab Version 4 ---

    // Meldet ein Backend an: SSS_liefert_e. (erweiterung_anmelden)
    void (*Backend)(SSS_lauf_t* lauf, uint32_t liefert);
    // SSS_kann_e. (erweiterung_anmelden)
    void (*Kann)(SSS_lauf_t* lauf, uint32_t fähigkeit);
    // SSS_befehl_art_e, je Befehl ein Aufruf. (erweiterung_anmelden)
    void (*KannBefehl)(SSS_lauf_t* lauf, uint32_t art);
    // Alles Folgende nur in erweiterung_backend und erweiterung_durchlauf. Eine Nummer außerhalb liefert 0, bei Nummern
    // als Ergebnis -1
    void (*Programm)(SSS_lauf_t* lauf, SSS_programm_t* erg);
    // In erweiterung_backend 0 auch für Routinen, die das Programm nie erreicht; auf sie zeigt höchstens eine Vtable
    uint32_t (*Routine)(SSS_lauf_t* lauf, int64_t routine, SSS_routine_t* erg);
    uint32_t (*ParameterTyp)(SSS_lauf_t* lauf, int64_t routine, int64_t index);
    // SSS_parameter_merkmal_e
    uint32_t (*ParameterMerkmale)(SSS_lauf_t* lauf, int64_t routine, int64_t index);
    // Bei mehreren Rückgabewerten der Typ von jedem
    uint32_t (*RückgabeTyp)(SSS_lauf_t* lauf, int64_t routine, int64_t index);
    uint32_t (*WertTyp)(SSS_lauf_t* lauf, int64_t routine, int64_t wert);
    // Block 0 ist der Einstieg
    int64_t (*Befehlszahl)(SSS_lauf_t* lauf, int64_t routine, int64_t block);
    // Der Wert, der Parameter `index` des Blocks ist; -1 hinter dem letzten
    int64_t (*Blockparameter)(SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index);
    uint32_t (*Befehl)(SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index, SSS_befehl_t* erg);
    // Der Wert von Argument `k`; hinter `argumente` folgen die für `sonst_block`
    int64_t (*Argument)(SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index, int64_t k);
    // Woher der Befehl stammt; index -1: die Routine
    void (*BefehlStelle)(SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index, SSS_stelle_t* erg);
    uint32_t (*Global)(SSS_lauf_t* lauf, int64_t index, SSS_global_t* erg);
    int64_t (*Vtablelänge)(SSS_lauf_t* lauf, int64_t vtable);
    // Nummer der Routine; -1: Hier steht keine. Ab Version 8 kann der Platz dann eine andere Vtable nennen (`Vtabletafel`)
    int64_t (*Vtableroutine)(SSS_lauf_t* lauf, int64_t vtable, int64_t index);
    // Ein fester Text. Im Programm liegt er auf 8 Bytes ausgerichtet, dahinter steht ein Nullbyte
    SSS_text_t (*Festtext)(SSS_lauf_t* lauf, int64_t index);
    // Bibliothek, die ein `fremd`-Block nennt; bei SSS_LIEFERT_OBJEKT bindet der Ersteller sie
    SSS_text_t (*Bibliothek)(SSS_lauf_t* lauf, int64_t index);
    // Was hinter `-o` steht; leer bei `--check`: Dann genügt es, alles bis auf das Ergebnis zu prüfen.
    // (erweiterung_backend)
    SSS_text_t (*Ausgabepfad)(SSS_lauf_t* lauf);
    // Hängt Bytes an das Ergebnis an. Der Ersteller schreibt es, wenn die Erweiterung keinen Fehler meldet.
    // (erweiterung_backend)
    void (*Ausgeben)(SSS_lauf_t* lauf, SSS_text_t bytes);
    // Wie `Melden`, an der Stelle des Befehls
    void (*MeldenBefehl)(SSS_lauf_t* lauf, uint32_t schwere, int64_t routine, int64_t block, int64_t index, SSS_text_t text);

    // --- Ab Version 5 ---

    // Meldet einen Durchlauf an: SSS_durchlauf_e, je Zeitpunkt ein Aufruf. (erweiterung_anmelden)
    void (*Durchlauf)(SSS_lauf_t* lauf, uint32_t zeitpunkt);
    // Alles Folgende nur in erweiterung_durchlauf. Eine Änderung, die nicht geht, liefert 0 oder -1, und der Bau endet mit
    // einem Fehler.
    //
    // - Hinter einem AUFRUF stehen seine ERGEBNIS und das KOPIEREN eines gelieferten Verbunds. Erst dahinter ist Platz für
    //   einen anderen AUFRUF oder eine ALLOKA
    // - `index` zählt die Befehle im Block; nach dem Einfügen und Entfernen gelten die neuen Stellen

    // Ein neuer Wert für `ziel` eines Befehls
    int64_t (*NeuerWert)(SSS_lauf_t* lauf, int64_t routine, uint32_t typ);
    // Ein leerer Block; er braucht noch ein Ende
    int64_t (*NeuerBlock)(SSS_lauf_t* lauf, int64_t routine);
    // Der Wert des neuen Parameters. Jeder Sprung zu diesem Block braucht dann ein Argument mehr; Block 0 kann keine haben
    int64_t (*NeuerBlockparameter)(SSS_lauf_t* lauf, int64_t routine, int64_t block, uint32_t typ);
    // Verschiebt die Befehle ab `index` in einen neuen Block und springt am Ende des alten dorthin. Liefert den neuen
    int64_t (*TeileBlock)(SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index);
    // Fügt vor `index` ein; `Befehlszahl` ist hinter dem letzten. Der Befehl gilt als an der Stelle geschrieben, an der er
    // jetzt steht. `werte` sind die Argumente, erst `argumente` viele, dann `sonst_argumente`; ohne sie NULL
    uint32_t (*FügeBefehlEin)(SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index, const SSS_befehl_t* b, const int64_t* werte);
    // Ebenso anstelle des Befehls `index`. Mit NULL bleiben dessen Argumente, wenn die Anzahlen gleich sind
    uint32_t (*ErsetzeBefehl)(SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index, const SSS_befehl_t* b, const int64_t* werte);
    uint32_t (*EntferneBefehl)(SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index);
    // Wer `alt` liest, liest jetzt `neu`; nur der Befehl nicht, der `neu` erzeugt. Liefert, wie oft
    int64_t (*ErsetzeWert)(SSS_lauf_t* lauf, int64_t routine, int64_t alt, int64_t neu);
    // Nummer eines festen Texts für KONST_TEXT und PANIK; gleiche Texte haben dieselbe
    int64_t (*NeuerText)(SSS_lauf_t* lauf, SSS_text_t text);
    // Genullter Speicher für das ganze Programm, für GLOBAL_ADRESSE. Unter demselben Namen liefert dieselbe Erweiterung
    // dieselbe Nummer. `ausrichtung` ist 1, 2, 4, 8 oder 16
    int64_t (*NeuesGlobal)(SSS_lauf_t* lauf, SSS_text_t name, int64_t bytes, int64_t ausrichtung);

    // --- Ab Version 6 ---

    // Meldet ein Frontend an: Dateien, deren Endung in Kleinbuchstaben so heißt wie die Erweiterung, liest sie statt SSS.
    // `#import "regeln.matrix"` lädt also `matrix` und bekommt ein gewöhnliches Modul. erweiterung_lexen bekommt die ganze
    // Datei unter `nummer` und liefert Glieder wie an einem Auslöser: eigene, für die der Parser je Anweisung
    // erweiterung_lesen ruft, und gewöhnliche aus `Sss` und `Stattdessen`, die der Ersteller selbst liest. Was dazwischen
    // liegt, zählt nicht. Fehlt erweiterung_lexen oder lehnt es ab, ist die Datei ein Glied `nummer`; eine leere hat keins.
    // Eingriffe und Auslöser der Erweiterung gelten auch in ihren Dateien. (erweiterung_anmelden)
    void (*Frontend)(SSS_lauf_t* lauf, uint32_t nummer);
    // Wie `Melden`, am Bereich [anfang, ende) des Texts, den erweiterung_lexen bekommen hat; in erweiterung_lesen des Glieds,
    // an dem es gerufen wurde
    void (*MeldenBereich)(SSS_lauf_t* lauf, uint32_t schwere, int64_t anfang, int64_t ende, SSS_text_t text);

    // --- Ab Version 7 ---

    // Antworten auf SSS_dienst_e, nur in erweiterung_editor; zu einem anderen Dienst tun sie nichts.
    // Markdown. Von mehreren gilt das letzte
    void (*Zeige)(SSS_lauf_t* lauf, SSS_text_t markdown);
    // Bytes [anfang, ende) in `datei`, wie sie `Stelle` nennt; eine leere `datei` ist diese. Von mehreren gilt das letzte
    void (*Sprungziel)(SSS_lauf_t* lauf, SSS_text_t datei, int64_t anfang, int64_t ende);
    // `text` ersetzt das Wort vor der Stelle; was nicht so beginnt, lässt der Ersteller weg. `einzelheit` steht daneben und
    // darf leer sein. `farbe` (SSS_farbe_e) wählt das Zeichen in der Liste
    void (*Vorschlag)(SSS_lauf_t* lauf, SSS_text_t text, SSS_text_t einzelheit, uint32_t farbe);

    // --- Ab Version 8 ---

    // Nummer der Vtable, deren Adresse an diesem Platz steht; -1: keine. Solche Plätze führen von einem Vertrag zu seinen
    // Oberverträgen. Es muss die Adresse sein, die auch SSS_BEFEHL_VTABLE_ADRESSE liefert, denn Programme vergleichen sie.
    // Lässt ein Backend den Platz leer, endet ein Aufruf über den Obervertrag mit Falle 5.
    // Nur in erweiterung_backend und erweiterung_durchlauf
    int64_t (*Vtabletafel)(SSS_lauf_t* lauf, int64_t vtable, int64_t index);
} SSS_ersteller_t;

// --- Was eine Erweiterung exportiert: je Aufgabe eine Funktion ---
//
// Keine Funktionszeiger zum Eintragen, damit sich eine Erweiterung in jeder Sprache schreiben lässt, die C-Funktionen
// exportiert, auch in SSS mit `#export` und d/std/erweiterung.sss. Darum bekommt keine eine
// Schablone per Wert: Das kann `#export` nicht

// Liefert SSS_ERWEITERUNG_VERSION. Wird zuerst gerufen: passt sie nicht, geschieht nichts weiter
SSS_ERWEITERUNG_EXPORT uint32_t erweiterung_version(void);

// Die folgenden Funktionen sind einzeln freiwillig, eine davon muss da sein. Sie laufen nie in zwei Fäden zugleich

// Läuft einmal nach dem Laden und nennt Auslöser, Operatoren, Eingriffe, das Frontend, das Backend und den Durchlauf
SSS_ERWEITERUNG_EXPORT void erweiterung_anmelden(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf);

// An einem Auslöser: `text` ist der Rest der Datei ab dort, bei einem Rohblock sein Inhalt, bei einem Frontend die ganze
// Datei. Liefert, wie viele Bytes davon gelesen sind; 0 lehnt ab, dann liest der Lexer selbst. Rohblock und Datei sind
// immer ganz gelesen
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

// `--backend name`: übersetzt das ganze Programm und gibt das Ergebnis mit `Ausgeben` ab. Fehler nennt sie mit `Melden`
// oder `MeldenBefehl`. Keine Datei muss die Erweiterung dafür einschalten
SSS_ERWEITERUNG_EXPORT void erweiterung_backend(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf);

// `--durchlauf name`: ändert die IR des ganzen Programms, zu jedem angemeldeten `zeitpunkt` (SSS_durchlauf_e) einmal.
// Mehrere Durchläufe kommen in der Reihenfolge der Befehlszeile dran. Nach einem Fehler aus `Melden` endet der Bau
SSS_ERWEITERUNG_EXPORT void erweiterung_durchlauf(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, uint32_t zeitpunkt);

// Der Editor fragt nach `dienst` (SSS_dienst_e) am Byte `stelle` der Datei, aber nur, wo der Text dieser Erweiterung gehört:
// auf ihren Gliedern, in ihren Rohblöcken und in den Dateien ihres Frontends. Was sie mit `Sss` weitergegeben hat, gehört
// dem Ersteller; dort antwortet er wie überall. Ohne Antwort zeigt der Editor nichts.
//
// - `Vorschau` 0 ist das Glied an der Stelle, bei SSS_DIENST_VERVOLLSTÄNDIGUNG das, dessen Wort dort gerade entsteht. Steht
//   dort keins, ist es das nächste
// - `datei` ist die Wurzel des Syntaxbaums wie in erweiterung_datei, hier aber auch mit Fehlern. Eigene Knoten sind darin
//   schon ersetzt. `Quelltext` von ihr ist der ganze Text
// - `Speicher` ist der, den erweiterung_lexen und erweiterung_lesen für diese Datei gefüllt haben
SSS_ERWEITERUNG_EXPORT void erweiterung_editor(
    const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, uint32_t dienst, int64_t stelle, SSS_knoten_t* datei);

#ifdef __cplusplus
}
#endif

#endif
