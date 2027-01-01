#ifndef __SPF_SYN_H__
#define __SPF_SYN_H__

#include "bis/feld.h"
#include "bis/wert.h"
#include "spf/glied.h"
#include "spf/spanne.h"
#include "spf/symbol.h"

#define Syn_Deklaration    SYN_knoten_t
#define Syn_Ausdruck       SYN_knoten_t
#define Syn_Anweisung      SYN_knoten_t
#define Syn_Spezifizierung SYN_knoten_t

#define SynAusdr(K)         ((K)->ausdruck)
#define SynAusdr_Text(K)    (SynAusdr(K)->text)
#define SynAusdr_Bez(K)     (SynAusdr(K)->bezeichner)
#define SynAusdr_Routine(K) (SynAusdr(K)->routine)
#define SynAusdr_Import(K)  (SynAusdr(K)->import)

#define SynAnw(K)          ((K)->anweisung)
#define SynAnw_Dekl(K)     (SynAnw(K)->deklaration)
#define SynAnw_Sprung(K)   (SynAnw(K)->sprung)

#define SynDekl(K)         ((K)->deklaration)
#define SynDekl_Import(K)  (SynDekl(K)->import)

#define SynSpez(K)         ((K)->spezifizierung)

#define Spezifizierung_Gültig(Spez) ((Spez) != NULL && (Spez)->art != AST_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG)
#define Ausdruck_Gültig(Ausdr)      ((Ausdr) != NULL && (Ausdr)->art != AST_KNOTEN_AUSDRUCK_UNGÜLTIG)
#define Anweisung_Gültig(Anw)       ((Anw) != NULL && (Anw)->art != AST_KNOTEN_ANWEISUNG_UNGÜLTIG)

typedef struct SYN_asb_t                             SYN_asb_t;
typedef struct SYN_marke_t                           SYN_marke_t;
typedef struct SYN_muster_t                          SYN_muster_t;
typedef struct SYN_muster_knoten_t                   SYN_muster_knoten_t;
typedef struct SYN_muster_feld_t                     SYN_muster_feld_t;
typedef struct SYN_variante_eintrag_t                SYN_variante_eintrag_t;
typedef struct SYN_rückgabe_eintrag_t                SYN_rückgabe_eintrag_t;
typedef struct SYN_ergo_eintrag_t                    SYN_ergo_eintrag_t;
typedef struct SYN_bindung_ziel_t                    SYN_bindung_ziel_t;
typedef struct SYN_generik_param_t                   SYN_generik_param_t;
typedef struct SYN_wobei_schranke_t                  SYN_wobei_schranke_t;
typedef struct SYN_vertrag_typ_t                     SYN_vertrag_typ_t;
typedef struct SYN_knoten_t                          SYN_knoten_t;
typedef struct SYN_ausdruck_t                        SYN_ausdruck_t;
typedef struct SYN_anweisung_t                       SYN_anweisung_t;
typedef struct SYN_spezifizierung_t                  SYN_spezifizierung_t;
typedef struct SYN_deklaration_t                     SYN_deklaration_t;

typedef struct SYN_ausdruck_kompositum_eigenschaft_t SYN_ausdruck_kompositum_eigenschaft_t;

// Knoten einer Erweiterung. Die Semantik ersetzt ihn durch gewöhnliche (spf/erweiterung_syntax.c)
typedef struct SYN_eigener_t
{
    struct SPF_datei_erweiterung_t* von;
    n32 nummer;
    BIS_text_t text;
    BIS_Feld(SYN_knoten_t) kinder;
} SYN_eigener_t;

// Wofür eine Lücke steht, sagt die Stelle im Code
typedef enum SYN_lücke_art_e
{
    SYN_LÜCKE_NAME = 0,
    SYN_LÜCKE_AUSDRUCK,
    SYN_LÜCKE_TYP,
    SYN_LÜCKE_LISTE, // allein als Anweisung oder Mitglied, ohne '.' dahinter
    SYN_LÜCKE_LISTE_PUNKT,
} SYN_lücke_art_e;

// Eine Lücke `#(ausdruck)` in `#code { … }`
typedef struct SYN_code_lücke_t
{
    SPF_spanne_t spanne;
    BIS_text_t davor;     // Quelltext seit der vorigen Lücke
    BIS_text_t quelltext; // `#(ausdruck)`, für Meldungen
    SYN_knoten_t* ausdruck;
    SYN_lücke_art_e art;
    g32 bis;              // Versatz, ab dem der Quelltext weitergeht: hinter der Lücke samt dem '.' einer Liste
} SYN_code_lücke_t;

typedef struct SYN_code_t
{
    BIS_Feld(SYN_code_lücke_t) lücken;
    BIS_text_t ende;  // Quelltext hinter der letzten Lücke; ohne Lücken der ganze
    w32 ist_ausdruck; // ein einzelner Ausdruck oder Typ, sonst eine Liste (spf/syntax_code.c)
} SYN_code_t;

#define Syn_Knoten_Art                                                   \
    X(AST_KNOTEN_AUSDRUCK_UNGÜLTIG, 0, "Ungültiger Ausdruck")            \
    X(AST_KNOTEN_ANWEISUNG_UNGÜLTIG, 1, "Ungültige Anweisung")           \
    X(AST_KNOTEN_DEKLARATION_UNGÜLTIG, 2, "Ungültige Deklaration")       \
    X(AST_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG, 3, "Ungültige Spezifizierung") \
                                                                         \
    X(AST_KNOTEN_AUSDRUCK_GANZZAHL, 11, "Ausdruck Ganzzahl")             \
    X(AST_KNOTEN_AUSDRUCK_DEZIMALZAHL, 12, "Ausdruck Dezimalzahl")       \
    X(AST_KNOTEN_AUSDRUCK_TEXT, 13, "Ausdruck Text")                     \
    X(AST_KNOTEN_AUSDRUCK_BEZEICHNER, 14, "Ausdruck Bezeichner")         \
    X(AST_KNOTEN_AUSDRUCK_KLAMMER, 15, "Ausdruck Klammer")               \
    X(AST_KNOTEN_AUSDRUCK_BINÄR, 16, "Ausdruck Binär")                   \
    X(AST_KNOTEN_AUSDRUCK_UNÄR, 17, "Ausdruck Unär")                     \
    X(AST_KNOTEN_AUSDRUCK_EIGENSCHAFT, 18, "Ausdruck Eigenschaft")       \
    X(AST_KNOTEN_AUSDRUCK_INDEX, 19, "Ausdruck Index")                   \
    X(AST_KNOTEN_AUSDRUCK_AUFRUF, 20, "Ausdruck Aufruf")                 \
    X(AST_KNOTEN_AUSDRUCK_REIHE, 21, "Ausdruck Reihe")                   \
    X(AST_KNOTEN_AUSDRUCK_IMPORT, 22, "Ausdruck Import")                 \
    X(AST_KNOTEN_AUSDRUCK_KOMPOSITUM, 23, "Ausdruck Kompositum")         \
    X(AST_KNOTEN_AUSDRUCK_AUSFÜHREN, 24, "Ausdruck Ausführen")           \
    X(AST_KNOTEN_AUSDRUCK_ROUTINE, 25, "Ausdruck Routine")               \
    X(AST_KNOTEN_AUSDRUCK_VARIANTE, 26, "Ausdruck Variante")             \
    X(AST_KNOTEN_AUSDRUCK_SCHABLONE, 27, "Ausdruck Schablone")           \
    X(AST_KNOTEN_AUSDRUCK_ZERLEGEN, 28, "Ausdruck Zerlegen")             \
    X(AST_KNOTEN_AUSDRUCK_WEICHE, 29, "Ausdruck Weiche")                 \
    X(AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ, 35, "Ausdruck Variante Kurz")   \
    X(AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT, 36, "Ausdruck Variante Konstrukt") \
    X(AST_KNOTEN_AUSDRUCK_ODER_ERGO, 37, "Ausdruck OderErgo")            \
    X(AST_KNOTEN_AUSDRUCK_VERTRAG, 38, "Ausdruck Vertrag")               \
    X(AST_KNOTEN_AUSDRUCK_TYP_ALIAS, 39, "Ausdruck TypAlias")            \
    X(AST_KNOTEN_AUSDRUCK_GENERIK_INSTANZ, 70, "Ausdruck GenerikInstanz") \
    X(AST_KNOTEN_AUSDRUCK_TYP_ALS, 71, "Ausdruck TypAls")                \
    X(AST_KNOTEN_AUSDRUCK_UNDEFINIERT, 73, "Ausdruck Undefiniert")       \
    X(AST_KNOTEN_AUSDRUCK_VARIADISCH, 86, "Ausdruck Variadisch")         \
    X(AST_KNOTEN_AUSDRUCK_TYP, 87, "Ausdruck Typ")                       \
    X(AST_KNOTEN_AUSDRUCK_EINBETTEN, 88, "Ausdruck Einbetten")           \
    X(AST_KNOTEN_AUSDRUCK_VEREINIGUNG, 77, "Ausdruck Vereinigung")       \
    X(AST_KNOTEN_AUSDRUCK_ERWEITERUNG, 90, "Ausdruck Erweiterung")       \
    X(AST_KNOTEN_AUSDRUCK_CODE, 92, "Ausdruck Code")                     \
                                                                         \
    X(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, 30, "Spezifizierung Name")   \
    X(AST_KNOTEN_SPEZIFIZIERUNG_FELD, 31, "Spezifizierung Feld")         \
    X(AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER, 32, "Spezifizierung Zeiger")     \
    X(AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE, 33, "Spezifizierung Routine")   \
    X(AST_KNOTEN_SPEZIFIZIERUNG_DYN, 34, "Spezifizierung Dyn")           \
    X(AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT, 72, "Spezifizierung Assoziiert") \
                                                                         \
    X(AST_KNOTEN_DEKLARATION_VARIABLE, 40, "Deklaration Variable")       \
    X(AST_KNOTEN_DEKLARATION_SCHABLONE, 41, "Deklaration Schablone")     \
    X(AST_KNOTEN_DEKLARATION_ROUTINE, 42, "Deklaration Routine")         \
    X(AST_KNOTEN_DEKLARATION_IMPORT, 43, "Deklaration Import")           \
    X(AST_KNOTEN_DEKLARATION_VARIANTE, 44, "Deklaration Variante")       \
    X(AST_KNOTEN_DEKLARATION_VERTRAG, 45, "Deklaration Vertrag")         \
    X(AST_KNOTEN_DEKLARATION_TYP_ALIAS, 46, "Deklaration TypAlias")      \
    X(AST_KNOTEN_DEKLARATION_IMPL, 47, "Deklaration Impl")               \
    X(AST_KNOTEN_DEKLARATION_UMGEBUNG_FELD, 48, "Deklaration UmgebungFeld") \
    X(AST_KNOTEN_DEKLARATION_BIBLIOTHEK, 49, "Deklaration Bibliothek")   \
    X(AST_KNOTEN_DEKLARATION_FREMD_TYP, 80, "Deklaration FremdTyp")      \
    X(AST_KNOTEN_DEKLARATION_KONSTANTE, 83, "Deklaration Konstante")     \
    X(AST_KNOTEN_DEKLARATION_VEREINIGUNG, 85, "Deklaration Vereinigung") \
                                                                         \
    X(AST_KNOTEN_ANWEISUNG_ZUWEISUNG, 50, "Anweisung Zuweisung")         \
    X(AST_KNOTEN_ANWEISUNG_WENN, 51, "Anweisung Wenn")                   \
    X(AST_KNOTEN_ANWEISUNG_FÜR, 52, "Anweisung Für")                     \
    X(AST_KNOTEN_ANWEISUNG_BLOCK, 53, "Anweisung Block")                 \
    X(AST_KNOTEN_ANWEISUNG_DEKLARATION, 54, "Anweisung Deklaration")     \
    X(AST_KNOTEN_ANWEISUNG_IMPORT, 55, "Anweisung Import")               \
    X(AST_KNOTEN_ANWEISUNG_LADE, 56, "Anweisung Lade")                   \
    X(AST_KNOTEN_ANWEISUNG_AUSDRUCK, 57, "Anweisung Ausdruck")           \
    X(AST_KNOTEN_ANWEISUNG_FINAL, 58, "Anweisung Final")                 \
    X(AST_KNOTEN_ANWEISUNG_WEICHE, 59, "Anweisung Weiche")               \
    X(AST_KNOTEN_ANWEISUNG_RES, 60, "Anweisung Res")                     \
    X(AST_KNOTEN_ANWEISUNG_SOLANGE, 61, "Anweisung Solange")             \
    X(AST_KNOTEN_ANWEISUNG_WEITER, 62, "Anweisung Weiter")               \
    X(AST_KNOTEN_ANWEISUNG_SPRUNG, 63, "Anweisung Sprung")               \
    X(AST_KNOTEN_ANWEISUNG_RAUS, 64, "Anweisung Raus")                   \
    X(AST_KNOTEN_ANWEISUNG_MARKIERUNG, 65, "Anweisung Markierung")       \
    X(AST_KNOTEN_ANWEISUNG_AUSGABE, 66, "Ausgabe")                       \
    X(AST_KNOTEN_ANWEISUNG_WERT, 67, "Anweisung Wert")                   \
    X(AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG, 68, "Anweisung MehrfachBindung") \
    X(AST_KNOTEN_ANWEISUNG_ANNAHME, 69, "Anweisung Annahme")             \
    X(AST_KNOTEN_ANWEISUNG_UNERREICHBAR, 74, "Anweisung Unerreichbar")   \
    X(AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG, 75, "Anweisung SchiebeUmgebung") \
    X(AST_KNOTEN_ANWEISUNG_MIT, 76, "Anweisung Mit")                     \
    X(AST_KNOTEN_ANWEISUNG_BEDINGT, 81, "Anweisung #wenn")               \
    X(AST_KNOTEN_ANWEISUNG_FEHLER, 82, "Anweisung #fehler")              \
    X(AST_KNOTEN_ANWEISUNG_MIT_RAHMEN, 84, "Anweisung MitRahmen")        \
    X(AST_KNOTEN_ANWEISUNG_ERWEITERUNG, 91, "Anweisung Erweiterung")     \
                                                                         \
    X(AST_KNOTEN_DATEI, 89, "Datei")

typedef enum AST_knoten_art_e
{
#define X(N, W, ...) N = W,
    Syn_Knoten_Art
#undef X
} AST_knoten_art_e;

#define Syn_Knoten_Kategorie                                    \
    X(AST_KNOTEN_KATEGORIE_UNBEKANNT, 0, "Unbekannt")           \
    X(AST_KNOTEN_KATEGORIE_AUSDRUCK, 1, "Ausdruck")             \
    X(AST_KNOTEN_KATEGORIE_DEKLARATION, 2, "Deklaration")       \
    X(AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG, 3, "Spezifizierung") \
    X(AST_KNOTEN_KATEGORIE_ANWEISUNG, 4, "Anweisung")

typedef enum AST_knoten_kategorie_e
{
#define X(N, W, ...) N = W,
    Syn_Knoten_Kategorie
#undef X
} AST_knoten_kategorie_e;

#define Operand_Merkmal_Liste \
    X(SPF_SEM_OPERAND_MERKMAL_0,            0, "Keins") \
    X(SPF_SEM_OPERAND_MERKMAL_LITERAL,      1, "Literal") \
    X(SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH, 2, "Arithmetisch")
enum
{
#define X(N, W, ...) N = W,
    Operand_Merkmal_Liste
#undef X
};

#define Bin_Op_Liste                                                  \
    X(AST_AUSDRUCK_BINÄR_UNBEKANNT, 0, "Unbekannt")                   \
    X(AST_AUSDRUCK_BINÄR_ADDITION, 1, "Addition")                     \
    X(AST_AUSDRUCK_BINÄR_SUBTRAKTION, 2, "Subtraktion")               \
    X(AST_AUSDRUCK_BINÄR_MULTIPLIKATION, 3, "Multiplikation")         \
    X(AST_AUSDRUCK_BINÄR_DIVISION, 4, "Division")                     \
    X(AST_AUSDRUCK_BINÄR_MODULO, 5, "Modulo")                         \
    X(AST_AUSDRUCK_BINÄR_GLEICH, 6, "Gleich")                         \
    X(AST_AUSDRUCK_BINÄR_UNGLEICH, 7, "Ungleich")                     \
    X(AST_AUSDRUCK_BINÄR_KLEINER, 8, "Kleiner")                       \
    X(AST_AUSDRUCK_BINÄR_KLEINER_GLEICH, 9, "Kleinergleich")          \
    X(AST_AUSDRUCK_BINÄR_GRÖẞER, 10, "Größer")                        \
    X(AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH, 11, "Größergleich")           \
    X(AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS, 12, "Bitversatz links")   \
    X(AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS, 13, "Bitversatz rechts") \
    X(AST_AUSDRUCK_BINÄR_LUND, 14, "Logisches Und")                   \
    X(AST_AUSDRUCK_BINÄR_LODER, 15, "Logisches Oder")                 \
    X(AST_AUSDRUCK_BINÄR_ADD_UMBRUCH, 16, "Addition Umbruch")         \
    X(AST_AUSDRUCK_BINÄR_SUB_UMBRUCH, 17, "Subtraktion Umbruch")      \
    X(AST_AUSDRUCK_BINÄR_MUL_UMBRUCH, 18, "Multiplikation Umbruch")   \
    X(AST_AUSDRUCK_BINÄR_ERFÜLLT, 19, "Erfüllt Vertrag")

typedef enum AST_ausdruck_binop_e
{
#define X(N, W, ...) N = W,
    Bin_Op_Liste
#undef X
} AST_ausdruck_binop_e;

#define Unär_Op_Liste                                    \
    X(AST_AUSDRUCK_UNÄR_UNBEKANNT, 0, "Unbekannt")       \
    X(AST_AUSDRUCK_UNÄR_MINUS, 1, "Minus")               \
    X(AST_AUSDRUCK_UNÄR_NEGIERUNG, 2, "Negierung")       \
    X(AST_AUSDRUCK_UNÄR_INVERTIERUNG, 3, "Invertierung") \
    X(AST_AUSDRUCK_UNÄR_ADRESSE, 4, "Adresse")           \
    X(AST_AUSDRUCK_UNÄR_DEREF, 5, "Dereferenzierung")

enum AST_ausdruck_unop_e
{
#define X(N, W, ...) N = W,
    Unär_Op_Liste
#undef X
};

struct SYN_marke_t
{
    SPF_spanne_t spanne;
    BIS_text_t   wert;
};

typedef enum SYN_variante_eintrag_art_e
{
    SYN_VARIANTE_EINTRAG_EINHEIT = 0,
    SYN_VARIANTE_EINTRAG_EINZEL  = 1,
    SYN_VARIANTE_EINTRAG_TUPEL   = 2,
    SYN_VARIANTE_EINTRAG_FELDER  = 3,
    SYN_VARIANTE_EINTRAG_BEDINGT = 4, // `#wenn` bzw. `#fehler` zwischen den Einträgen
} SYN_variante_eintrag_art_e;

struct SYN_variante_eintrag_t
{
    SYN_knoten_t* bedingt; // nur SYN_VARIANTE_EINTRAG_BEDINGT: der Knoten von `#wenn` bzw. `#fehler`
    SPF_spanne_t spanne;
    BIS_text_t name;
    SYN_variante_eintrag_art_e art;
    SYN_knoten_t* einzel_typ;
    BIS_Feld(SYN_knoten_t*) tupel_typen;
    BIS_Feld(SYN_knoten_t*) felder;
    SYN_knoten_t* diskriminante;
    w32 hat_ungültige_init;
    SEM_symbol_t* symbol;
    BIS_Feld(SYN_marke_t*) marken; // `#marke` vor dem Eintrag
};

typedef enum SYN_muster_art_e
{
    SYN_MUSTER_UNGÜLTIG = 0,
    SYN_MUSTER_SONST,
    SYN_MUSTER_PLATZHALTER,
    SYN_MUSTER_LITERAL,
    SYN_MUSTER_BEREICH,
    SYN_MUSTER_BINDUNG,
    SYN_MUSTER_VARIANTE,
    SYN_MUSTER_SCHABLONE,
    SYN_MUSTER_TUPEL,
    SYN_MUSTER_FELD,
    SYN_MUSTER_ODER,
    SYN_MUSTER_ALS,
} SYN_muster_art_e;

struct SYN_muster_feld_t
{
    SPF_spanne_t spanne;
    BIS_text_t name;
    SYN_muster_knoten_t* muster;
};

struct SYN_muster_knoten_t
{
    SYN_muster_art_e art;
    SPF_spanne_t spanne;
    struct SEM_datentyp_t* datentyp;
    SEM_symbol_t* symbol;
    w32 ist_einbettung; // Schablonen-Muster aus geerbten Feldern (semantik_erbe.c), steht so nicht im Quelltext

    union
    {
        struct
        {
            SYN_knoten_t* ausdruck;
        } literal;

        struct
        {
            SYN_knoten_t* min;
            SYN_knoten_t* max;
            w32 inklusiv;
        } bereich;

        struct
        {
            BIS_text_t name;
            w32 ist_eskapiert;
            w32 ist_feldname; // aus der Kurzform `{ /breite }`: der Name nennt zuerst das Feld
        } bindung;

        struct
        {
            BIS_text_t typ_name;
            BIS_text_t variante_name;
            w32 ist_kurzform;
            w32 hat_klammern;
            w32 hat_felder;
            w32 hat_rest;
            g32 aufgelöster_index;
            BIS_Feld(SYN_muster_knoten_t*) positionale;
            BIS_Feld(SYN_muster_feld_t*) felder;
        } variante;

        struct
        {
            BIS_text_t typ_name;
            w32 hat_rest;
            BIS_Feld(SYN_muster_feld_t*) felder;
        } schablone;

        struct
        {
            BIS_Feld(SYN_muster_knoten_t*) elemente;
            w32 hat_rest;
        } sammlung;

        struct
        {
            BIS_Feld(SYN_muster_knoten_t*) alternativen;
            BIS_Feld(SEM_symbol_t*) gemeinsame_symbole;
        } oder;

        struct
        {
            SYN_muster_knoten_t* innen;
            BIS_text_t name;
            w32 ist_eskapiert;
        } als;
    };
};

struct SYN_rückgabe_eintrag_t
{
    SPF_spanne_t spanne;
    BIS_text_t name;
    SYN_knoten_t* spezifizierung;
    SYN_knoten_t* standard; // `= wert` hinter dem Typ oder NULL
    SEM_symbol_t* symbol;
};

struct SYN_ergo_eintrag_t
{
    SPF_spanne_t spanne;
    BIS_text_t name;
    w32 ist_benamt;
    SYN_knoten_t* ausdruck;
};

// Wie ein Ziel einer Mehrfachbindung an seinen Wert kommt: durch die eigene Markierung (`x =`, `y |`, `y | T`),
// sonst durch den Operator am Ende (`=`, `|=`, `||=`)
typedef enum SYN_bindung_art_e
{
    SYN_BINDUNG_OFFEN, // nur beim Einlesen, bis der Operator am Ende bekannt ist
    SYN_BINDUNG_ZUWEISEN,
    SYN_BINDUNG_NEU,
    SYN_BINDUNG_AUTOMATISCH, // `||=`: sichtbare lokale Variable zuweisen, sonst neu
} SYN_bindung_art_e;

struct SYN_bindung_ziel_t
{
    SPF_spanne_t spanne;
    BIS_text_t name;
    w32 ist_platzhalter;
    SYN_bindung_art_e art;
    w32 ist_deklaration; // bei `||=` entscheidet erst die Semantik
    SYN_knoten_t* ort;   // Feld, Element oder `*zeiger` (`p/x`, `f[0]`), immer zugewiesen; NULL bei Namen und `*`
    SYN_knoten_t* spezifizierung;
    SEM_symbol_t* symbol;
    struct SEM_datentyp_t* datentyp;
};

struct SYN_generik_param_t
{
    SPF_spanne_t spanne;
    BIS_text_t name;
    w32 ist_konst;
    SYN_knoten_t* konst_typ;
    BIS_Feld(SYN_knoten_t*) schranken;
    SYN_knoten_t* standard_typ;
    // Nur Routinen (`?`-Markierungen, k/polymorphism.md)
    g32 argument_position;   // `?T | typ` und `?n | G32`: Stelle im Aufruf, sonst -1
    BIS_text_t vorlage_name; // `Name[?X]`: ob X Typ oder Konstante ist, sagt die Vorlage `Name`
    struct SYN_knoten_t* vorlage_spez; // `Name[?X]` bzw. `Modul/Name[?X]`: volle Vorlagen-Spezifizierung
    g32 vorlage_index;
};

struct SYN_wobei_schranke_t
{
    SPF_spanne_t spanne;
    SYN_knoten_t* ziel_spez;
    BIS_Feld(SYN_knoten_t*) schranken;
};

struct SYN_vertrag_typ_t
{
    SPF_spanne_t spanne;
    BIS_text_t name;
    BIS_Feld(SYN_knoten_t*) schranken;
};

struct SYN_muster_t
{
    SPF_spanne_t spanne;
    SYN_muster_knoten_t* muster;
    Syn_Ausdruck* wächter;
    Syn_Anweisung* anweisung;
};

struct SYN_asb_t
{
    BIS_text_t dateiname;
    BIS_Feld(Syn_Anweisung) anweisungen;
    struct BIS_tabelle_t* geladene; // per `#lade` eingebundene Dateien (auch für eingespeisten Quelltext)
    struct SPF_auflösung_t* auflösung; // `#wenn` und Konstanten der Übersetzungseinheit, sonst NULL
};

struct SYN_ausdruck_kompositum_eigenschaft_t
{
    SPF_spanne_t spanne;
    BIS_text_t name;
    Syn_Ausdruck* ausdruck;
    w32 ist_benamt;
    g32 glied_anfang, glied_ende; // der Wert in den Gliedern seiner Datei
    // Argument eines `#import` für einen Typparameter (k/module-parameters.md)
    w32 ist_typ;
    struct SEM_datentyp_t* typ; // beim Importeur aufgelöst; NULL: noch nicht oder fehlerhaft
    w32 ist_programmweit;       // Argument für ein `#programmparameter`
    w32 ist_unbekannt;          // das importierte Modul hat keinen Parameter dieses Namens
};

struct SYN_ausdruck_t
{
    union {
        struct
        {
            g64 wert;    // Bitmuster der unteren 64 Bit
            g64 hoch;    // obere 64 Bit (Literale bis 128 Bit)
            w32 negiert; // steht direkt hinter einem Minus (setzt die Semantik)
            w32 bitmuster; // Basis ungleich 10: darf die volle Breite des Zieltyps füllen
            g64 normiert;  // Wert im Zieltyp, Bitmuster vorzeichenerweitert (setzt die Semantik)
        } ganzzahl;

        struct
        {
            d64 wert;
        } dezimalzahl;

        struct
        {
            BIS_text_t wert;
            w32 ist_eskapiert;
        } bezeichner;

        struct
        {
            BIS_text_t wert;
        } text;

        struct
        {
            g32 op;
            Syn_Ausdruck* links;
            Syn_Ausdruck* rechts;
            SEM_symbol_t* operator_methode;
            BIS_text_t operator_methode_name;
            w32 operator_negieren;
            g32 operator_vergleich_op;
            // '=='/'!=' auf einer Variante mit Nutzdaten: nur die Marke der anderen Seite wird verglichen
            w32 marke_vergleichen;
            w32 marke_links_fest; // der Eintrag ohne Nutzdaten steht links
            g64 marke_wert;
            w32 weite_gibt_typ; // `Bit/SchiebeLinks(1; n)`: nur mangels eines anderen Typs rechnet die `1` in dem von n
        } binär;

        struct
        {
            g32 op;
            Syn_Ausdruck* ausdruck;
            SEM_symbol_t* operator_methode; // `-x` auf einer Schablone: `Negierbar/Negiere`
            BIS_text_t operator_methode_name;
        } unär;

        struct
        {
            Syn_Ausdruck* ausdruck;
            // `#einfügen` im Ausdruck: der ANWEISUNG_BEDINGT-Knoten dazu; `ausdruck` ist ungültig, bis der Text da ist
            SYN_knoten_t* einfügung;
        } klammer;

        struct
        {
            Syn_Ausdruck* basis;
            Syn_Ausdruck* index;
            SEM_symbol_t* index_methode;
            BIS_text_t index_methode_name;
            struct SEM_datentyp_t* index_param_typ;
        } index;

        struct
        {
            Syn_Ausdruck* basis;
            Syn_Ausdruck* eigenschaft;
        } eigenschaft;

        struct
        {
            Syn_Ausdruck* basis;
            BIS_Feld(Spf_Ausdruck) argumente;
            SEM_symbol_t* aufgelöste_routine;
            BIS_text_t monomorph_name;
            Syn_Ausdruck* empfänger;
            // `?T | typ` und `?n | G32`: aus `argumente` herausgelöste Argumente, je Generik-Parameter
            BIS_Feld(SYN_knoten_t*) erstellungszeit_argumente;
            w32 argumente_getrennt;
            struct SEM_symbol_t* überladung; // die gewählte; eine zweite Prüfung sieht andere Argumente
            // `Selbst/Info(…)`: der beschriebene Typ oder die beschriebene Routine bzw. das Modul
            w32 ist_info;
            struct SEM_datentyp_t* info_datentyp;
            struct SEM_symbol_t* info_symbol;
            w32 ist_dahinter; // `Selbst/Dahinter(d)`
            // 1 = `Selbst/IstDahinter(T; d)`, 2 = `Selbst/DahinterAls(T; d)`: `T` in `info_datentyp`, in
            // `argumente` nur noch `d`; verglichen wird allein die Methodentabelle, ohne Metadaten
            g32 dahinter_als;
            w32 ist_umdeuten; // `Umdeuten(T; adresse)` / `BytesAlsZeiger` / `BytesAlsMehrfach` / `ZeigerAlsBytes`
            // `Bit/SchiebeLinks(a; b)`: derselbe Rechenschritt als Knoten über den Argumenten; ihn lesen alle Stufen
            // statt des Aufrufs (`syn_rechenschritt`)
            SYN_knoten_t* rechenschritt;
            g32 typ_abfrage;  // 1 = `TypGröße(T)`, 2 = `TypAusrichtung(T)` (Konstante in `info_datentyp`)
            w32 ist_abonniere; // `bank/Abonniere(…)` (spf/semantik_werkbank.c)
            n8* bündel_muster; // `v/Ordne({ … })`: je Bahn die Nummer ihrer Quelle, 16 Byte (spf/semantik_bündel.c)
            w32 ist_methoden_aufruf;
            w32 auto_ref;
            w32 auto_deref;
            w32 ist_dyn_aufruf;
            g32 dyn_vtable_index;
            struct SEM_datentyp_t* dyn_vertrag_typ; // der Vertrag, der die Methode deklariert: der des Empfängers oder ein Obervertrag
            // Rumpf einer Vorlage (semantik_schranke.c): `vorlage` ist der Knoten, von dem dieser geklont ist. An ihm
            // merkt sich die Definitionsprüfung den Typparameter des Empfängers (leer: ein fester Typ)
            SYN_knoten_t* vorlage;
            w32 empfänger_geklärt;
            BIS_text_t empfänger_param;
        } aufruf;

        // Variadische Argumente: im Parser nur als `..folge`, in der Semantik gebündelt
        struct
        {
            BIS_Feld(SYN_knoten_t*) elemente;
            w32 ist_spreizung;  // genau ein Element: eine Folge, die weitergereicht wird
            w32 ist_gepackt;    // einem variadischen Parameter zugeordnet
            SYN_knoten_t* format; // zugehöriges Formattext-Argument oder NULL (setzt die Semantik)
        } variadisch;

        struct
        {
            Syn_Ausdruck* ausdruck;
        } ausführen;

        struct
        {
            // NULL nur in einer Teilsicht (`b[a..]`, `b[..c]`, `b[..]`)
            Syn_Ausdruck* min;
            Syn_Ausdruck* max;
            w32 inklusiv;
        } reihe;

        struct
        {
            SPF_glied_t* raute;
            BIS_text_t   dateiname;
            // `{ /Name = Wert }` dahinter (k/module-parameters.md) oder NULL. Die Auflösung legt Wert und
            // Typ jedes Arguments an dessen Ausdruck ab (spf/bedingt.c)
            SYN_knoten_t* argumente;
        } import;

        struct
        {
            BIS_text_t dateiname;
            BIS_text_t quellpfad;
            BIS_text_t aufgelöst;
            BIS_text_t inhalt;
            w32 geladen;
        } einbetten;

        SYN_eigener_t* eigener; // AST_KNOTEN_AUSDRUCK_ERWEITERUNG
        SYN_code_t* code;       // AST_KNOTEN_AUSDRUCK_CODE

        struct
        {
            w32 ist_benamt;
            SYN_knoten_t* spezifizierung;
            BIS_Feld(SYN_ausdruck_kompositum_eigenschaft_t) eigenschaften;
        } kompositum;

        struct
        {
            BIS_Feld(Syn_Deklaration) parameter;
            SYN_knoten_t* rückgabe;
            BIS_Feld(SYN_rückgabe_eintrag_t*) rückgaben;
            SYN_knoten_t* rumpf;
            BIS_Feld(SYN_generik_param_t*) generik_parameter;
            BIS_Feld(SYN_wobei_schranke_t*) wobei_schranken;
            w32 ist_methode;
            w32 ego_ist_zeiger;
            g32 eingebaut; // `#eingebaut`: SYN_eingebaut_e, sonst 0
            BIS_text_t ohne_rumpf; // nur bedingt_geber.c: warum der Rumpf hier fehlt; ein Aufruf hält damit an
            w32 ist_export;           // `#export` hinter der Signatur (k/ffi.md 5.6)
            BIS_text_t export_name;   // `#export »name«`; leer: der SSS-Name
            SPF_spanne_t export_spanne; // Ort von `#export`
            g32 prozessor;              // `#prozessor /Avx2`: SPF_prozessor_stufe_e, sonst 0
            SPF_spanne_t prozessor_spanne;
            // `#anpassen { … }` zwischen Signatur und Rumpf (spf/anpassen.c), sonst NULL. `T = X.` steht darin schon als
            // `__neu/T = __Setze_T(X).` und `ergo.` als `ergo »«.`; Herkunft und Glieder des Blocks sind gesetzt
            SYN_knoten_t* anpassen;
            struct SEM_monomorph_routine_t* lambda; // steht sie als Ausdruck: die namenlose Routine dazu
            w32 lambda_vorläufig; // nur zur Auswahl einer Überladung geprüft, die Meldungen fehlen noch
            // Closure (semantik_closure.c): `mit (n; &m; name = …)` als benamtes Kompositum, NULL ohne `mit`
            SYN_knoten_t* einfang;
            struct SEM_datentyp_t* closure_typ; // ihre namenlose Schablone, sobald der Vertrag feststeht
            w32 closure_als_zeiger;             // erwartet war ein Zeiger darauf, kein Wert
            w32 closure_gebunden;               // kommt direkt in eine Variable oder einen variadischen Aufruf
            BIS_feld_t closure_meldungen;       // vorab entstandene Meldungen (SPF_meldung_t), noch nicht gemeldet
            // `#prägen Ziel(name = wert)` (semantik_prägung.c): die Semantik füllt Parameter und Rumpf aus dem Ziel
            SYN_knoten_t* prägung_ziel;
            SYN_knoten_t* prägung_argumente; // benamtes Kompositum
            g32 prägung_zustand;             // SYN_prägung_e
            w32 prägung_benannt;             // `Name || #prägen …` statt eines Ausdrucks
            BIS_Feld(Syn_Deklaration) eingeprägt; // Parameter des Ziels mit festem Wert (`initialisierung`)
            struct SEM_zone_t* heimat_zone;  // Bereich, in dem Signatur und Rumpf des Ziels gelten; sonst NULL
        } routine;

        struct
        {
            BIS_Feld(SYN_knoten_t) eigenschaften;
        } schablone;

        struct
        {
            BIS_Feld(SYN_knoten_t) eigenschaften;
        } vereinigung;

        struct
        {
            SYN_knoten_t* tag_typ;
            BIS_Feld(SYN_variante_eintrag_t*) einträge;
        } variante;

        struct
        {
            BIS_text_t name;
            g32 aufgelöster_index;
        } variante_kurz;

        struct
        {
            Syn_Ausdruck* basis;
            Syn_Ausdruck* kompositum;
            g32 aufgelöster_index;
        } variante_konstrukt;

        struct
        {
            Syn_Ausdruck* ausdruck;
            BIS_Feld(SYN_muster_t*) muster;
        } weiche;

        struct
        {
            Syn_Ausdruck* ausdruck;
            w32 ist_option;
            w32 ist_einzelwert;
            struct SEM_datentyp_t* fehler_dt;
            SEM_symbol_t* wandle_sym;
            BIS_text_t wandle_name;
        } oder_ergo;

        struct
        {
            BIS_Feld(SYN_knoten_t*) super_verträge;
            BIS_Feld(SYN_knoten_t*) methoden;
            BIS_Feld(SYN_vertrag_typ_t*) assoziierte_typen;
            BIS_Feld(SYN_knoten_t*) assoziierte_konstanten;
            BIS_Feld(SYN_knoten_t*) annahmen; // `#annahme …`: gilt für `Ego`, geprüft an jedem `impl`
        } vertrag;

        struct
        {
            SYN_knoten_t* ziel;
        } typ_alias;

        struct
        {
            Syn_Ausdruck* basis;
            BIS_Feld(SYN_knoten_t*) typ_argumente;
        } generik_instanz;

        struct
        {
            SYN_knoten_t* typ_spez;
            SYN_knoten_t* vertrag_spez;
        } typ_als;

        // Typschreibweise als Argument, die kein Ausdruck ist (`[4]G32`, `*konst G32`)
        struct
        {
            SYN_knoten_t* spezifizierung;
        } typ;
#if 0
        struct
        {
            // AUFGABE: überlegen was hier hin soll und umsetzung!
        } zerlegen;
#endif
    };
};

struct SYN_spezifizierung_t
{
    g64 größe;
    w32 ist_variadisch; // Parameter `..T` (Typ ist dann `[]T`)
    w32 ist_c_variadisch; // Parameter `name | ...` einer fremden Routine (k/ffi.md 5.3); Typ bleibt ungültig
    w32 ist_bestimmend;    // mit `?` markiert: diese Stelle bindet den Namen
    w32 index_bestimmend;  // `[?N]T`: die Feldlänge ist markiert

    union {
        struct
        {
            BIS_text_t name;
            BIS_Feld(SYN_knoten_t*) typ_argumente;
        } bezeichner;

        struct
        {
            SYN_knoten_t* basis;
            SYN_knoten_t* index;
        } feld;

        struct
        {
            SYN_knoten_t* basis;
            w32 ist_mehrfach;
        } zeiger;

        struct
        {
            BIS_Feld(SYN_knoten_t) parameter;
            SYN_knoten_t* rückgabe;
            BIS_Feld(SYN_rückgabe_eintrag_t*) rückgaben;
            w32 ist_fremd; // `fremd (…) -> R`: ein C-Funktionszeiger
        } routine;

        struct
        {
            SYN_knoten_t* vertrag_spez;
        } dyn;

        struct
        {
            SYN_knoten_t* basis_spez;
            SYN_knoten_t* vertrag_spez;
            BIS_text_t name;
            BIS_Feld(SYN_knoten_t*) typ_argumente;
        } assoziiert;
    };
};

// Schablonen aus std/bündel, die der Ersteller selbst umsetzt
typedef enum SYN_eingebaute_schablone_e
{
    SYN_SCHABLONE_GEWÖHNLICH,
    SYN_SCHABLONE_BÜNDEL,
    SYN_SCHABLONE_MASKE,
} SYN_eingebaute_schablone_e;

struct SYN_deklaration_t
{
    BIS_Feld(Syn_Ausdruck) namen;
    SYN_knoten_t* spezifizierung;
    SYN_knoten_t* initialisierung;
    SYN_knoten_t* bindung; // globale Variable aus `a; b |= F().`: die Mehrfachbindung, die sie setzt
    SEM_symbol_t* symbol;
    w32 ist_eingebettet; // Schablonenfeld mit vorangestelltem »mit«
    BIS_Feld(SYN_marke_t*) marken; // `#marke` davor (k/introspection.md Abschnitt 6)
    w32 ist_weiterer_name; // Parameter aus `a, b | T` ab dem zweiten Namen: Typ und Standardwert wie beim vorigen
    w32 ist_lokal; // `#lokal` davor: Importeure des Moduls sehen den Namen nicht
    w32 ist_beliebig; // `schablone #eingebaut`: `Selbst/Beliebig`
    SYN_eingebaute_schablone_e bündel_art; // `schablone #eingebaut` in std/bündel
    // Aus `#parameter (Name | Typ = Standard; Name | typ | Vertrag = Standard)`: eine Konstante, deren Typ
    // `spezifizierung` trägt, oder ein Typ-Alias
    w32 ist_parameter;
    w32 ist_programmweit;    // steht in `#programmparameter`: ein Wert für das ganze Programm
    w32 parameter_gesetzt;   // der Importeur bestimmt den Wert (`initialisierung`) bzw. Typ (`parameter_typ`)
    g32 parameter_zuweisung; // Index des '=' in den Gliedern
    BIS_Feld(SYN_knoten_t*) parameter_schranken; // Typparameter: die Verträge
    struct SEM_datentyp_t* parameter_typ;
    SPF_spanne_t parameter_spanne; // Argument des Importeurs
    BIS_Feld(SYN_generik_param_t*) generik_parameter;
    BIS_Feld(SYN_wobei_schranke_t*) wobei_schranken;
    w32 aufrufe_geklärt; // Vorlage: `empfänger_param` steht an allen Aufrufen des Rumpfes

    // Fremdschnittstelle: Routine aus einem `fremd`-Block bzw. `#bibliothek`
    w32 ist_fremd;
    BIS_text_t fremd_bibliothek; // Routine: SSS-Name der Bibliothek; `#bibliothek`: Grundname oder Pfad
    BIS_text_t fremd_symbol;     // C-Name der Routine
    w32 fremd_symbol_ausdrücklich; // `= »…«` steht da; sonst ist der C-Name der SSS-Name
    SYN_knoten_t* fremd_bibliothek_knoten; // Routine: zugehörige `#bibliothek` (setzt die Semantik, beim Bereich der Parser)
    SPF_spanne_t fremd_bibliothek_spanne;  // Routine: Ort des Namens nach `fremd`
    w32 ist_fremd_bereich;       // `Name || fremd »…« { … }`: Bibliothek mit eigenem Namensbereich bzw. Routine darin

    union {
        struct
        {
            SYN_knoten_t* ausdruck;
        } routine;

        struct
        {
            BIS_Feld(SYN_knoten_t) eigenschaften;
        } schablone;

        struct
        {
            BIS_Feld(SYN_knoten_t) eigenschaften;
        } vereinigung;

        struct
        {
            SYN_knoten_t* ausdruck;
        } import;

        struct
        {
            SYN_knoten_t* ausdruck;
        } variante;

        struct
        {
            SYN_knoten_t* ausdruck;
        } vertrag;

        struct
        {
            SYN_knoten_t* ziel;
        } typ_alias;

        struct
        {
            SYN_knoten_t* vertrag_spez;
            SYN_knoten_t* ziel_spez;
            BIS_Feld(SYN_knoten_t*) methoden;
            BIS_Feld(SYN_knoten_t*) assoziierte_typen;
            BIS_Feld(SYN_knoten_t*) assoziierte_konstanten;
            // Nur mit `#wenn` im `impl`: alle Mitglieder in Quelltextreihenfolge
            BIS_Feld(SYN_knoten_t*) mitglieder;
            w32 hat_mitglieder;
        } impl;
    };
};

// Vom Ersteller selbst umgesetzte Routinen (`#eingebaut`)
typedef enum SYN_eingebaut_e
{
    SYN_EINGEBAUT_KEINE,
    SYN_EINGEBAUT_LADEN,
    SYN_EINGEBAUT_SPEICHERN,
    SYN_EINGEBAUT_ADDIEREN,
    SYN_EINGEBAUT_TAUSCHEN,
    SYN_EINGEBAUT_TAUSCHEN_WENN,
    SYN_EINGEBAUT_FADEN_ANLEGEN,
    SYN_EINGEBAUT_FADEN_ABWARTEN,
    SYN_EINGEBAUT_FADEN_LOSLÖSEN,
    SYN_EINGEBAUT_FASER_ANLEGEN,
    SYN_EINGEBAUT_FASER_NACHGEBEN,
    SYN_EINGEBAUT_FASERN_IM_PROGRAMM, // nur in std/parallel: Bindet das Programm std/faser ein?
    SYN_EINGEBAUT_ADRESSE_WARTEN,     // nur in std/parallel und std/netz
    SYN_EINGEBAUT_ADRESSE_WECKEN,     // nur in std/parallel und std/netz
    SYN_EINGEBAUT_FASER_DIENST,       // nur in std/netz: SSS_FASER_DIENST_… in rt/sss_faser.h
    SYN_EINGEBAUT_LECK_MELDEN, // nur in std/speicher: Warnung auf stderr
    SYN_EINGEBAUT_SPEICHER_KOPIEREN,
    SYN_EINGEBAUT_SPEICHER_VERSCHIEBEN,
    SYN_EINGEBAUT_SPEICHER_SETZEN,
    SYN_EINGEBAUT_SPEICHER_VERGLEICHEN,
    SYN_EINGEBAUT_PANIK, // hält in jedem Modus mit einer Meldung an
    SYN_EINGEBAUT_PANIK_ENDE,      // nur in std/kern: beendet ohne Meldung
    SYN_EINGEBAUT_PROTOKOLL_ZEILE, // nur in std/kern: Zeile auf die Fehlerausgabe
    SYN_EINGEBAUT_PROGRAMM_ARGUMENTE, // nur VM: die Argumente hinter »--« (std/system)
    SYN_EINGEBAUT_STAPEL_LESEN,       // nur in std/kern: die laufenden Aufrufe
    SYN_EINGEBAUT_BIT_XODER, // nur in std/zufall: exklusives Oder auf N64
    // Mathematik auf D32/D64 (std/mathe)
    SYN_EINGEBAUT_MISCHE, // a + (b - a) * anteil; ohne eigene IR-Operation
    // ab hier Reihenfolge wie SPF_mathe_e
    SYN_EINGEBAUT_WURZEL,
    SYN_EINGEBAUT_SIN,
    SYN_EINGEBAUT_KOS,
    SYN_EINGEBAUT_TAN,
    SYN_EINGEBAUT_ASIN,
    SYN_EINGEBAUT_AKOS,
    SYN_EINGEBAUT_ATAN,
    SYN_EINGEBAUT_EXP,
    SYN_EINGEBAUT_LOG,
    SYN_EINGEBAUT_LOG2,
    SYN_EINGEBAUT_LOG10,
    SYN_EINGEBAUT_BODEN,
    SYN_EINGEBAUT_DECKE,
    SYN_EINGEBAUT_RUNDE,
    SYN_EINGEBAUT_ABS,
    SYN_EINGEBAUT_ATAN2,
    SYN_EINGEBAUT_POTENZ,
    SYN_EINGEBAUT_INFO, // `Selbst/Info`: setzt die Semantik am Aufruf um (k/introspection.md)
    SYN_EINGEBAUT_DAHINTER, // `Selbst/Dahinter`: das Objekt hinter einem `*dyn`
    SYN_EINGEBAUT_UMDEUTEN, // nur in std/selbst: eine Adresse als `*T` lesen
    SYN_EINGEBAUT_EIGENES_MODUL, // `Selbst/EigenesModul()`
    SYN_EINGEBAUT_BYTES_ALS_ZEIGER,   // nur in std/speicher: `[*]N8` -> `*T`
    SYN_EINGEBAUT_BYTES_ALS_MEHRFACH, // nur in std/speicher: `[*]N8` -> `[*]T`
    SYN_EINGEBAUT_ZEIGER_ALS_BYTES,   // nur in std/speicher: `*T` / `[*]T` -> `[*]N8`
    SYN_EINGEBAUT_TYP_GRÖSSE,         // `TypGröße(T)` -> N64-Konstante
    SYN_EINGEBAUT_TYP_AUSRICHTUNG,    // `TypAusrichtung(T)` -> N64-Konstante
    SYN_EINGEBAUT_SCHIEBE_LINKS,      // `Bit/SchiebeLinks(zahl; weite)`
    SYN_EINGEBAUT_SCHIEBE_RECHTS,     // `Bit/SchiebeRechts(zahl; weite)`
    SYN_EINGEBAUT_IST_DAHINTER,       // `Selbst/IstDahinter(T; d)`: steht `T` hinter dem `*dyn`?
    SYN_EINGEBAUT_DAHINTER_ALS,       // `Selbst/DahinterAls(T; d)`: das Objekt hinter dem `*dyn` als `*T`
    // Nur in std/ersteller; Reihenfolge wie SPF_werkbank_ruf_e
    SYN_EINGEBAUT_WERKBANK_NEU,
    SYN_EINGEBAUT_WERKBANK_ZERSTÖREN,
    SYN_EINGEBAUT_WERKBANK_DATEI,
    SYN_EINGEBAUT_WERKBANK_QUELLTEXT,
    SYN_EINGEBAUT_WERKBANK_SPEISE_EIN,
    SYN_EINGEBAUT_WERKBANK_TEXT,
    SYN_EINGEBAUT_WERKBANK_ZAHL,
    SYN_EINGEBAUT_WERKBANK_BAUEN,
    SYN_EINGEBAUT_WERKBANK_EREIGNIS_ZAHL,
    SYN_EINGEBAUT_WERKBANK_EREIGNIS_TEXT,
    SYN_EINGEBAUT_WERKBANK_EREIGNIS_SYMBOL,
    SYN_EINGEBAUT_WERKBANK_DEKLARATIONEN,
    SYN_EINGEBAUT_WERKBANK_MODULE,
    SYN_EINGEBAUT_WERKBANK_WURZELKNOTEN,
    SYN_EINGEBAUT_WERKBANK_KNOTEN_TEXT,
    SYN_EINGEBAUT_WERKBANK_KNOTEN_ZAHL,
    SYN_EINGEBAUT_WERKBANK_KNOTEN_KINDER,
    SYN_EINGEBAUT_WERKBANK_KNOTEN_SYMBOL,
    SYN_EINGEBAUT_WERKBANK_KNOTEN_ÄNDERN,
    SYN_EINGEBAUT_WERKBANK_KNOTEN_VERSCHIEBE,
    SYN_EINGEBAUT_WERKBANK_PROGRAMMPARAMETER,
    SYN_EINGEBAUT_WERKBANK_CODE_KNOTEN,
    SYN_EINGEBAUT_WERKBANK_KNOTEN_CODE,
    SYN_EINGEBAUT_WERKBANK_SYMBOL_RUMPF,
    SYN_EINGEBAUT_WERKBANK_ABONNIERE, // `bank/Abonniere(…)`: setzt der Senker am Aufruf um
    // Nur in std/bündel (k/bündel.md): setzt der Senker am Aufruf um
    SYN_EINGEBAUT_BÜNDEL_ALLE,
    SYN_EINGEBAUT_BÜNDEL_LADE,
    SYN_EINGEBAUT_BÜNDEL_LADE_TEIL,
    SYN_EINGEBAUT_BÜNDEL_SPEICHERE,
    SYN_EINGEBAUT_BÜNDEL_SPEICHERE_TEIL,
    SYN_EINGEBAUT_BÜNDEL_MIN,
    SYN_EINGEBAUT_BÜNDEL_MAX,
    SYN_EINGEBAUT_BÜNDEL_BETRAG,
    SYN_EINGEBAUT_BÜNDEL_UND,
    SYN_EINGEBAUT_BÜNDEL_ODER,
    SYN_EINGEBAUT_BÜNDEL_XODER,
    SYN_EINGEBAUT_BÜNDEL_NICHT,
    SYN_EINGEBAUT_BÜNDEL_ADDIERE_GESÄTTIGT,
    SYN_EINGEBAUT_BÜNDEL_SUBTRAHIERE_GESÄTTIGT,
    SYN_EINGEBAUT_BÜNDEL_MITTEL,
    SYN_EINGEBAUT_BÜNDEL_MAL_HOCH,
    SYN_EINGEBAUT_BÜNDEL_MAL_PAARE,
    SYN_EINGEBAUT_BÜNDEL_SUMME,
    SYN_EINGEBAUT_BÜNDEL_KLEINSTE,
    SYN_EINGEBAUT_BÜNDEL_GRÖẞTE,
    SYN_EINGEBAUT_BÜNDEL_WÄHLE,
    SYN_EINGEBAUT_BÜNDEL_JEDE_WAHR,
    SYN_EINGEBAUT_BÜNDEL_EINE_WAHR,
    SYN_EINGEBAUT_BÜNDEL_ANZAHL,
    SYN_EINGEBAUT_BÜNDEL_ERSTE,
    SYN_EINGEBAUT_BÜNDEL_BITS,
    SYN_EINGEBAUT_BÜNDEL_ORDNE,
    SYN_EINGEBAUT_BÜNDEL_VERZAHNE_UNTEN,
    SYN_EINGEBAUT_BÜNDEL_VERZAHNE_OBEN,
    SYN_EINGEBAUT_BÜNDEL_TAFEL,
    SYN_EINGEBAUT_BÜNDEL_VON,
    SYN_EINGEBAUT_BÜNDEL_ERWEITERE_UNTEN,
    SYN_EINGEBAUT_BÜNDEL_ERWEITERE_OBEN,
    SYN_EINGEBAUT_BÜNDEL_VERENGE,
    SYN_EINGEBAUT_BÜNDEL_UMGEDEUTET,
    SYN_EINGEBAUT_BÜNDEL_ZUSAMMEN,
    SYN_EINGEBAUT_BÜNDEL_UNTERE_HÄLFTE,
    SYN_EINGEBAUT_BÜNDEL_OBERE_HÄLFTE,
    SYN_EINGEBAUT_PROZESSOR_KANN, // `Prozessor/Kann(/Avx2)`
} SYN_eingebaut_e;

typedef enum SYN_prägung_e
{
    SYN_PRÄGUNG_OFFEN,
    SYN_PRÄGUNG_LÄUFT,
    SYN_PRÄGUNG_FERTIG,
    SYN_PRÄGUNG_FEHLER, // gemeldet
} SYN_prägung_e;

struct SYN_anweisung_t
{
    union {
        // `#wenn`: wird vor der Semantik durch den gewählten Zweig ersetzt
        struct
        {
            SYN_knoten_t* bedingung;
            BIS_Feld(SYN_knoten_t*) dann;
            BIS_Feld(SYN_knoten_t*) sonst;
            w32 entschieden;
            w32 wahr;
            // Glieder der beiden Zweige (in der Datei `herkunft` des Knotens)
            g32 dann_anfang, dann_ende;
            g32 sonst_anfang, sonst_ende;
            w32 abhängig;  // von einem Typ- oder Wertparameter: erst je Ausprägung entschieden
            w32 varianten; // die Zweige enthalten Einträge einer `variante`, keine Knoten
            w32 ist_annahme; // `#annahme`: `dann` ist leer, `sonst` enthält nur die Meldung
            // `#einfügen`: `bedingung` liefert den Text, `dann` enthält danach, was er ergibt; sonst NULL
            struct SPF_einfügung_t* einfügung;
        } bedingt;

        struct
        {
            BIS_text_t meldung;
        } fehler;

        struct
        {
            SPF_glied_t*  op;
            SYN_knoten_t* links;
            SYN_knoten_t* rechts;
        } zuweisung;

        struct
        {
            SYN_muster_knoten_t* muster;
            SYN_knoten_t* bedingung;
            SYN_knoten_t* rumpf;
            SYN_knoten_t* alternative;
        } wenn;

        struct
        {
            SYN_knoten_t* index;
            SYN_knoten_t* bedingung; // Bereich, Feld, Sicht, Iterator oder MitIteration
            SYN_knoten_t* rumpf;
            SEM_symbol_t* laufsymbol; // setzt die Semantik: der Name bzw. das namenlose `es`
            SEM_symbol_t* iter_start_sym;
            BIS_text_t iter_start_name;
            struct SEM_datentyp_t* iter_typ;
            SEM_symbol_t* iter_nächstes_sym;
            BIS_text_t iter_nächstes_name;
            struct SEM_datentyp_t* iter_option_typ;
        } für;

        struct
        {
            SYN_muster_knoten_t* muster;
            SYN_knoten_t* bedingung;
            SYN_knoten_t* rumpf;
        } solange;

        struct
        {
            BIS_Feld(SYN_knoten_t) anweisungen;
        } block;

        struct
        {
            SYN_knoten_t* deklaration;
        } deklaration;

        struct
        {
            BIS_text_t dateiname;
            SYN_knoten_t* argumente; // wie beim Ausdruck
        } import;

        // FRAGE: wird das noch genutzt, oder ist das durch import ersetzt worden?
        struct
        {
            BIS_text_t dateiname;
        } lade;

        struct
        {
            SYN_knoten_t* ausdruck;
        } ausdruck;

        struct
        {
            SYN_knoten_t* anweisung;
        } final;

        struct
        {
            SYN_knoten_t* ausdruck;
            BIS_Feld(SYN_muster_t) muster;
        } weiche;

        struct
        {
            SYN_knoten_t* ausdruck;
            BIS_Feld(SYN_ergo_eintrag_t*) einträge;
            g32 weiterreichen; // Semantik: `ergo F().` reicht so viele Werte des Aufrufs weiter (sonst 0)
        } res;

        struct
        {
            SYN_knoten_t* markierung;
        } sprung;

        struct
        {
            BIS_text_t markierung;
        } markierung;

        struct
        {
            SYN_knoten_t* ausdruck;
            g32 art; // SYN_AUSGABE_*
        } ausgabe;

        struct
        {
            SYN_knoten_t* ausdruck;
        } wert;

        struct
        {
            BIS_Feld(SYN_bindung_ziel_t*) ziele;
            SYN_knoten_t* ausdruck;
            // Auf Dateiebene mit mindestens einem neuen Namen: Alle Ziele sind globale Variablen, gesetzt wie
            // andere vor dem Programm. Was zuzuweisen war, folgt als Zuweisung bei den übrigen Anweisungen.
            w32 ist_global;
            w32 ist_lokal; // `#lokal` davor, gilt für alle neuen Namen
            BIS_Feld(SYN_knoten_t*) zuweisungen;
        } mehrfach_bindung;

        struct
        {
            SYN_knoten_t* bedingung;
        } annahme;

        struct
        {
            SYN_knoten_t* ziel;                     // Name oder Pfad: `p`, `spieler/pos`
            BIS_Feld(SYN_knoten_t*) auswahl;        // `/{a; b}`; leer = alle Namen
            SYN_knoten_t* versteckte_deklaration;   // von der Semantik erzeugt: Zeiger auf das Ziel
            BIS_text_t versteckter_name;            // stabil über AST-Klone hinweg
            BIS_Feld(SEM_symbol_t) symbole;         // eingeführte Namen (für den Language-Server)
            w32 erledigt;                           // auf Dateiebene schon ausgeführt
        } mit;

        struct
        {
            w32 ist_einzelfeld;
            BIS_text_t feld_name;
            SYN_knoten_t* ausdruck;
            SYN_knoten_t* rumpf;
            struct SEM_datentyp_t* feld_typ; // setzt die Semantik
            g64 feld_versatz;
        } schiebe_umgebung;

        struct
        {
            SYN_knoten_t* name;                     // optionaler Bezeichner: `mit r |= ...` / `mit r | T = ...`
            SYN_knoten_t* spezifizierung;           // optionaler Typ: `mit r | T = ...`
            SYN_knoten_t* ausdruck;                 // `T | MitRahmen` oder `Option[T]`
            SYN_knoten_t* rumpf;                    // `{ ... }`
            w32 ist_option;                         // setzt die Semantik: ausdruck hat Typ Option[T]
            w32 ist_dyn;                            // setzt die Semantik: rahmen_typ ist `*dyn MitRahmen`
            w32 ist_zeiger;                         // setzt die Semantik: rahmen_typ ist `*T`
            g32 dyn_vtable_index;                   // setzt die Semantik: vtable-Slot für Beende bei *dyn
            struct SEM_datentyp_t* dyn_vertrag_typ; // setzt die Semantik: der Vertrag `MitRahmen` bei *dyn
            struct SEM_datentyp_t* rahmen_typ;      // setzt die Semantik: ausgepackter Typ T (oder *T / *dyn)
            struct SEM_datentyp_t* option_typ;      // setzt die Semantik: Option[T] bei ist_option
            struct SEM_symbol_t* rahmen_symbol;     // setzt die Semantik: gebundene Variable (bei name != NULL)
            struct SEM_symbol_t* beende_sym;        // setzt die Semantik: aufgelöste Methode Beende
            BIS_text_t beende_ir_name;              // setzt die Semantik: IR-Name von Beende
        } mit_rahmen;

        SYN_eigener_t* eigener; // AST_KNOTEN_ANWEISUNG_ERWEITERUNG
    };
};

// Ein skalarer Teil eines zur Erstellungszeit berechneten Wertes
typedef struct SYN_konstante_t
{
    g64 versatz;
    g32 ir_typ; // SPF_ir_typ_e
    g64 ganz;
    g64 hoch;   // obere 64 Bit bei G128/N128
    d64 dezimal;
    BIS_text_t text;
} SYN_konstante_t;

struct SYN_knoten_t
{
    g64 id;
    g64 merkmale;
    AST_knoten_art_e art;
    AST_knoten_kategorie_e kategorie;
    SPF_spanne_t spanne;

    // @INFO: semantik
    w32 ist_aufruf_ziel; // steht direkt als Aufgerufenes da (sonst wäre ein Routinenname ein Wert)
    w32 darf_name_sein; // hier darf auch ein Modul oder Typ stehen, etwa vor `/` (sonst ist nur ein Wert erlaubt)
    w32 fehler_gemeldet; // ungültiger Ausdruck, den schon der Parser gemeldet hat
    // Standardargument: Namensraum der Deklaration, in dem seine Namen gelten; sonst NULL
    struct SEM_zone_t* herkunft_zone;
    // Zusammengesetztes #!-Ergebnis: Wert aus Konstanten an festen Versätzen
    w32 ist_konstante_bekannt;
    g32 konstanten_anzahl;
    struct SYN_konstante_t* konstanten;
    SEM_symbol_t* symbol;
    struct SEM_datentyp_t* datentyp;
    BIS_wert_t* wert;

    // Quellstelle in Gliedern, um den Knoten erneut einzulesen (Auflösung von `#wenn` und Konstanten).
    // Bei `#wenn` ist es die Bedingung, sonst die ganze Anweisung.
    struct SPF_syntax_t* herkunft;
    g32 glied_anfang, glied_ende;
    w32 lokale_vermerkt; // SPF_glied_t.lokal_ab ist für die Glieder dieses Knotens gesetzt
    n8 eingriffe[4];     // SPF_eingriff_zähler_e: so viele Erweiterungen der Datei sind schon gefragt

    union
    {
        SYN_anweisung_t* anweisung;
        SYN_ausdruck_t* ausdruck;
        SYN_spezifizierung_t* spezifizierung;
        SYN_deklaration_t* deklaration;
    };
};

SYN_muster_t* syn_muster(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_muster_knoten_t* muster, Syn_Ausdruck* wächter, SYN_knoten_t* anweisung);
SYN_muster_knoten_t* syn_muster_knoten(BIS_speicher_t* speicher, SYN_muster_art_e art, SPF_spanne_t spanne);
SYN_muster_feld_t* syn_muster_feld(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name, SYN_muster_knoten_t* muster);
SYN_variante_eintrag_t* syn_variante_eintrag(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name, SYN_variante_eintrag_art_e art);
SYN_rückgabe_eintrag_t* syn_rückgabe_eintrag(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name, SYN_knoten_t* spezifizierung);
SYN_ergo_eintrag_t* syn_ergo_eintrag(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name, w32 ist_benamt, SYN_knoten_t* ausdruck);
SYN_bindung_ziel_t* syn_bindung_ziel(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name, w32 ist_platzhalter, SYN_bindung_art_e art, SYN_knoten_t* spezifizierung);
SYN_generik_param_t* syn_generik_param(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name, w32 ist_konst, SYN_knoten_t* konst_typ, BIS_Feld(SYN_knoten_t*) schranken, SYN_knoten_t* standard_typ);
SYN_wobei_schranke_t* syn_wobei_schranke(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ziel_spez, BIS_Feld(SYN_knoten_t*) schranken);
SYN_vertrag_typ_t* syn_vertrag_typ(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name, BIS_Feld(SYN_knoten_t*) schranken);
SYN_marke_t* syn_marke(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t wert);
SYN_knoten_t* syn_knoten(BIS_speicher_t* speicher, g32 art, g32 kategorie, SPF_spanne_t spanne);

SYN_knoten_t* syn_ausdruck(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne);
SYN_knoten_t* syn_ausdruck_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SYN_knoten_t* syn_ausdruck_ganzzahl(BIS_speicher_t* speicher, SPF_spanne_t spanne, g64 wert);
SYN_knoten_t* syn_ausdruck_dezimalzahl(BIS_speicher_t* speicher, SPF_spanne_t spanne, d64 wert);
SYN_knoten_t* syn_ausdruck_bezeichner(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t wert);
SYN_knoten_t* syn_ausdruck_text(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t wert);
SYN_knoten_t* syn_ausdruck_binär(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 op, SYN_knoten_t* links, SYN_knoten_t* rechts);
SYN_knoten_t* syn_ausdruck_unär(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 op, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_ausdruck_klammer(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_ausdruck_index(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis, SYN_knoten_t* index);
SYN_knoten_t* syn_ausdruck_eigenschaft(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis, SYN_knoten_t* eigenschaft);
SYN_knoten_t* syn_ausdruck_aufruf(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis, BIS_Feld(SYN_knoten_t*) argumente);
// Der Knoten, mit dem `Bit/SchiebeLinks(a; b)` rechnet; jeder andere Ausdruck ist sein eigener
SYN_knoten_t* syn_rechenschritt(SYN_knoten_t* knoten);
SYN_knoten_t* syn_ausdruck_ausführen(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_ausdruck_reihe(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* min, SYN_knoten_t* max);
// `b[a..c]`: ein Index-Knoten, dessen Index ein Bereich ist
w32 syn_ist_teilsicht(const SYN_knoten_t* knoten);
SYN_knoten_t* syn_ausdruck_import(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_glied_t* raute, BIS_text_t dateiname);
SYN_knoten_t* syn_ausdruck_code(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_code_t* code);
SYN_knoten_t* syn_ausdruck_einbetten(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t dateiname, BIS_text_t quellpfad);
SYN_knoten_t* syn_ausdruck_kompositum(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_ausdruck_kompositum_eigenschaft_t*) eigenschaften, w32 ist_benamt, SYN_knoten_t* spezifizierung);
SYN_knoten_t* syn_ausdruck_routine(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_knoten_t*) parameter, SYN_knoten_t* rückgabe, SYN_knoten_t* rumpf);
SYN_knoten_t* syn_ausdruck_schablone(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_knoten_t*) eigenschaften);
SYN_knoten_t* syn_ausdruck_vereinigung(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_knoten_t*) eigenschaften);
SYN_knoten_t* syn_ausdruck_variante(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* tag_typ, BIS_Feld(SYN_variante_eintrag_t*) einträge);
SYN_knoten_t* syn_ausdruck_variante_kurz(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name);
SYN_knoten_t* syn_ausdruck_variante_konstrukt(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis, SYN_knoten_t* kompositum);
SYN_knoten_t* syn_ausdruck_weiche(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck, BIS_Feld(SYN_muster_t*) muster);
SYN_knoten_t* syn_ausdruck_variadisch(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_knoten_t*) elemente, w32 ist_spreizung);
w32 syn_parameter_ist_variadisch(SYN_knoten_t* parameter);
w32 syn_parameter_ist_c_variadisch(SYN_knoten_t* parameter);
SYN_knoten_t* syn_ausdruck_oder_ergo(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_ausdruck_vertrag(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_knoten_t*) super_verträge, BIS_Feld(SYN_knoten_t*) methoden, BIS_Feld(SYN_vertrag_typ_t*) assoziierte_typen, BIS_Feld(SYN_knoten_t*) assoziierte_konstanten);
SYN_knoten_t* syn_ausdruck_typ_alias(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ziel);
SYN_knoten_t* syn_ausdruck_typ(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* spezifizierung);
SYN_knoten_t* syn_ausdruck_generik_instanz(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis, BIS_Feld(SYN_knoten_t*) typ_argumente);
SYN_knoten_t* syn_ausdruck_typ_als(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* typ_spez, SYN_knoten_t* vertrag_spez);
SYN_knoten_t* syn_ausdruck_undefiniert(BIS_speicher_t* speicher, SPF_spanne_t spanne);

SYN_knoten_t* syn_spezifizierung(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne);
SYN_knoten_t* syn_spezifizierung_bezeichner(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name);
SYN_knoten_t* syn_spezifizierung_feld(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis, SYN_knoten_t* index);
SYN_knoten_t* syn_spezifizierung_zeiger(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis);
SYN_knoten_t* syn_spezifizierung_routine(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_knoten_t*) parameter, SYN_knoten_t* rückgabe);
SYN_knoten_t* syn_spezifizierung_dyn(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* vertrag_spez);
SYN_knoten_t* syn_spezifizierung_assoziiert(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis_spez, SYN_knoten_t* vertrag_spez, BIS_text_t name);
SYN_knoten_t* syn_spezifizierung_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne);

SYN_knoten_t* syn_deklaration(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne, BIS_Feld(Syn_Ausdruck) namen, SYN_knoten_t* spezifizierung, SYN_knoten_t* initialisierung);
SYN_knoten_t* syn_deklaration_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SYN_knoten_t* syn_deklaration_variable(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SYN_knoten_t* spezifizierung, SYN_knoten_t* initialisierung);
SYN_knoten_t* syn_deklaration_routine(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SYN_knoten_t* spezifizierung, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_deklaration_schablone(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, BIS_Feld(SYN_knoten_t*) eigenschaften);
SYN_knoten_t* syn_deklaration_vereinigung(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, BIS_Feld(SYN_knoten_t*) eigenschaften);
SYN_knoten_t* syn_deklaration_import(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_deklaration_variante(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_deklaration_vertrag(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SYN_knoten_t* ausdruck);
Syn_Deklaration* syn_deklaration_fremd(BIS_speicher_t* speicher, AST_knoten_art_e art, SPF_spanne_t spanne, BIS_Feld(Syn_Ausdruck) namen);
SYN_knoten_t* syn_deklaration_typ_alias(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SYN_knoten_t* ziel);
SYN_knoten_t* syn_deklaration_impl(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* vertrag_spez, SYN_knoten_t* ziel_spez, BIS_Feld(SYN_knoten_t*) methoden, BIS_Feld(SYN_knoten_t*) assoziierte_typen, BIS_Feld(SYN_knoten_t*) assoziierte_konstanten);
SYN_knoten_t* syn_deklaration_umgebung_feld(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SYN_knoten_t* spezifizierung, SYN_knoten_t* initialisierung);

SYN_knoten_t* syn_knoten_klonen(BIS_speicher_t* speicher, SYN_knoten_t* knoten);
SYN_asb_t* syn_asb_klonen(BIS_speicher_t* speicher, SYN_asb_t* asb);

SYN_knoten_t* syn_anweisung(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne);
SYN_knoten_t* syn_anweisung_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SYN_knoten_t* syn_anweisung_zuweisung(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_glied_t* op, SYN_knoten_t* links, SYN_knoten_t* rechts);
SYN_knoten_t* syn_anweisung_wenn(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* bedingung, SYN_knoten_t* rumpf, SYN_knoten_t* alternative);
SYN_knoten_t* syn_anweisung_für(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* index, SYN_knoten_t* bedingung, SYN_knoten_t* rumpf);
SYN_knoten_t* syn_anweisung_solange(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* bedingung, SYN_knoten_t* rumpf);
SYN_knoten_t* syn_anweisung_block(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_knoten_t*) anweisungen);
SYN_knoten_t* syn_anweisung_deklaration(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* deklaration);
SYN_knoten_t* syn_anweisung_import(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t dateiname);
SYN_knoten_t* syn_anweisung_lade(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t dateiname);
SYN_knoten_t* syn_anweisung_bedingt(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SYN_knoten_t* syn_anweisung_fehler(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SYN_knoten_t* syn_anweisung_ausdruck(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_anweisung_final(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* anweisung);
SYN_knoten_t* syn_anweisung_weiche(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck, BIS_Feld(SYN_muster_t*) muster);
SYN_knoten_t* syn_anweisung_res(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_anweisung_weiter(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SYN_knoten_t* syn_anweisung_sprung(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* markierung);
SYN_knoten_t* syn_anweisung_raus(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SYN_knoten_t* syn_anweisung_markierung(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t markierung);
// `#ausgabe` (Fehlersuche) sowie die internen Operationen der Bibliothek std/ea.sss
#define SYN_AUSGABE_WERT          0 // Einzelwert in Debug-Quelltextschreibweise mit Zeilenumbruch
#define SYN_AUSGABE_ROH           1 // `#roh_ausgabe sicht`: Bytes unverändert auf die Standardausgabe
#define SYN_AUSGABE_DEZIMAL_BYTES 2 // `#dezimal_bytes puffer`: Dezimalzahl in Bytes wandeln
#define SYN_AUSGABE_ANFANG        3 // Ausgabesperre erwerben (Beginn eines zusammengesetzten `#ausgabe`)
#define SYN_AUSGABE_ENDE          4 // Zeilenumbruch schreiben und Ausgabesperre freigeben
#define SYN_AUSGABE_ROH_TEXT      5 // Internierten Text (`SPF_IR_TYP_TEXT`) roh ohne »« und ohne '\n' schreiben
#define SYN_AUSGABE_TEIL          6 // Skalaren Wert in Debug-Quelltextschreibweise ohne '\n' schreiben

SYN_knoten_t* syn_anweisung_ausgabe(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_anweisung_wert(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_anweisung_mehrfach_bindung(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_bindung_ziel_t*) ziele, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_anweisung_annahme(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* bedingung);
SYN_knoten_t* syn_anweisung_unerreichbar(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SYN_knoten_t* syn_anweisung_mit(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ziel, BIS_Feld(SYN_knoten_t*) auswahl);
SYN_knoten_t* syn_anweisung_schiebe_umgebung(BIS_speicher_t* speicher, SPF_spanne_t spanne, w32 ist_einzelfeld, BIS_text_t feld_name, SYN_knoten_t* ausdruck, SYN_knoten_t* rumpf);
SYN_knoten_t* syn_anweisung_mit_rahmen(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* name, SYN_knoten_t* spezifizierung, SYN_knoten_t* ausdruck, SYN_knoten_t* rumpf);
SYN_ausdruck_kompositum_eigenschaft_t* syn_ausdruck_kompositum_eigenschaft(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name, SYN_knoten_t* ausdruck, w32 ist_benamt);

#define syn_ausgabe(A, T, ...) fprintf((A), (T) __VA_OPT__(,) __VA_ARGS__)
void syn_asb_ausgeben(BIS_speicher_t* speicher, SYN_asb_t* asb, FILE* ausgabe);
void syn_knoten_ausgeben(BIS_speicher_t* speicher, SYN_knoten_t* knoten, g32 tiefe, FILE* ausgabe);
void syn_ausdruck_ausgeben(BIS_speicher_t* speicher, SYN_knoten_t* knoten, g32 tiefe, FILE* ausgabe);
void syn_anweisung_ausgeben(BIS_speicher_t* speicher, SYN_knoten_t* knoten, g32 tiefe, FILE* ausgabe);
void syn_deklaration_ausgeben(BIS_speicher_t* speicher, SYN_knoten_t* knoten, g32 tiefe, FILE* ausgabe);
void syn_spezifizierung_ausgeben(BIS_speicher_t* speicher, SYN_knoten_t* knoten, g32 tiefe, FILE* ausgabe);
void syn_einschub_ausgeben(BIS_speicher_t* speicher, g32 tiefe, FILE* ausgabe);

w32 syn_ausdruck_gültig(Syn_Ausdruck* ausdruck);

#endif
