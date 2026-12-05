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

typedef enum AST_knoten_art_e                        AST_knoten_art_e;
typedef enum AST_knoten_kategorie_e                  AST_knoten_kategorie_e;
typedef enum AST_ausdruck_binop_e                    AST_ausdruck_binop_e;
typedef struct SYN_asb_t                             SYN_asb_t;
typedef struct SYN_marke_t                           SYN_marke_t;
typedef struct SYN_muster_t                          SYN_muster_t;
typedef struct SYN_knoten_t                          SYN_knoten_t;
typedef struct SYN_ausdruck_t                        SYN_ausdruck_t;
typedef struct SYN_anweisung_t                       SYN_anweisung_t;
typedef struct SYN_spezifizierung_t                  SYN_spezifizierung_t;
typedef struct SYN_deklaration_t                     SYN_deklaration_t;

typedef struct SYN_ausdruck_kompositum_eigenschaft_t SYN_ausdruck_kompositum_eigenschaft_t;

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
    X(AST_KNOTEN_AUSDRUCK_OPTION, 26, "Ausdruck Option")                 \
    X(AST_KNOTEN_AUSDRUCK_SCHABLONE, 27, "Ausdruck Schablone")           \
    X(AST_KNOTEN_AUSDRUCK_ZERLEGEN, 28, "Ausdruck Zerlegen")             \
                                                                         \
    X(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, 30, "Spezifizierung Name")   \
    X(AST_KNOTEN_SPEZIFIZIERUNG_FELD, 31, "Spezifizierung Feld")         \
    X(AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER, 32, "Spezifizierung Zeiger")     \
    X(AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE, 33, "Spezifizierung Routine")   \
                                                                         \
    X(AST_KNOTEN_DEKLARATION_VARIABLE, 40, "Deklaration Variable")       \
    X(AST_KNOTEN_DEKLARATION_SCHABLONE, 41, "Deklaration Schablone")     \
    X(AST_KNOTEN_DEKLARATION_ROUTINE, 42, "Deklaration Routine")         \
    X(AST_KNOTEN_DEKLARATION_IMPORT, 43, "Deklaration Import")           \
    X(AST_KNOTEN_DEKLARATION_OPTION, 44, "Deklaration Option")           \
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
    X(AST_KNOTEN_ANWEISUNG_AUSGABE, 66, "Ausgabe")

enum AST_knoten_art_e
{
#define X(N, W, ...) N = W,
    Syn_Knoten_Art
#undef X
};

#define Syn_Knoten_Kategorie                                    \
    X(AST_KNOTEN_KATEGORIE_UNBEKANNT, 0, "Unbekannt")           \
    X(AST_KNOTEN_KATEGORIE_AUSDRUCK, 1, "Ausdruck")             \
    X(AST_KNOTEN_KATEGORIE_DEKLARATION, 2, "Deklaration")       \
    X(AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG, 3, "Spezifizierung") \
    X(AST_KNOTEN_KATEGORIE_ANWEISUNG, 4, "Anweisung")

enum AST_knoten_kategorie_e
{
#define X(N, W, ...) N = W,
    Syn_Knoten_Kategorie
#undef X
};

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
    X(AST_AUSDRUCK_BINÄR_LODER, 15, "Logisches Oder")

enum AST_ausdruck_binop_e
{
#define X(N, W, ...) N = W,
    Bin_Op_Liste
#undef X
};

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

struct SYN_muster_t
{
    SPF_spanne_t spanne;
    Syn_Ausdruck* muster;
    Syn_Anweisung* anweisung;
};

struct SYN_asb_t
{
    BIS_text_t dateiname;
    BIS_Feld(Syn_Anweisung) anweisungen;
};

struct SYN_ausdruck_kompositum_eigenschaft_t
{
    SPF_spanne_t spanne;
    BIS_text_t name;
    Syn_Ausdruck* ausdruck;
    w32 ist_benamt;
};

struct SYN_ausdruck_t
{
    union {
        struct
        {
            g32 wert;
        } ganzzahl;

        struct
        {
            d32 wert;
        } dezimalzahl;

        struct
        {
            BIS_text_t wert;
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
        } binär;

        struct
        {
            g32 op;
            Syn_Ausdruck* ausdruck;
        } unär;

        struct
        {
            Syn_Ausdruck* ausdruck;
        } klammer;

        struct
        {
            Syn_Ausdruck* basis;
            Syn_Ausdruck* index;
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
        } aufruf;

        struct
        {
            Syn_Ausdruck* ausdruck;
        } ausführen;

        struct
        {
            Syn_Ausdruck* min;
            Syn_Ausdruck* max;
        } reihe;

        struct
        {
            SPF_glied_t* raute;
            BIS_text_t   dateiname;
        } import;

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
            SYN_knoten_t* rumpf;
        } routine;

        struct
        {
            BIS_Feld(SYN_knoten_t) eigenschaften;
        } schablone;

        struct
        {
            BIS_Feld(SYN_knoten_t) eigenschaften;
        } option;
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

    union {
        struct
        {
            BIS_text_t name;
        } bezeichner;

        struct
        {
            SYN_knoten_t* basis;
            SYN_knoten_t* index;
        } feld;

        struct
        {
            SYN_knoten_t* basis;
        } zeiger;

        struct
        {
            BIS_Feld(SYN_knoten_t) parameter;
            SYN_knoten_t* rückgabe;
        } routine;
    };
};

struct SYN_deklaration_t
{
    BIS_Feld(Syn_Ausdruck) namen;
    SYN_knoten_t* spezifizierung;
    SYN_knoten_t* initialisierung;
    SEM_symbol_t* symbol;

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
            SYN_knoten_t* ausdruck;
        } import;

        struct
        {
            SYN_knoten_t* ausdruck;
        } option;
    };
};

struct SYN_anweisung_t
{
    BIS_Feld(SYN_marke_t) marken;

    union {
        struct
        {
            SPF_glied_t*  op;
            SYN_knoten_t* links;
            SYN_knoten_t* rechts;
        } zuweisung;

        struct
        {
            SYN_knoten_t* bedingung;
            SYN_knoten_t* rumpf;
            SYN_knoten_t* alternative;
        } wenn;

        struct
        {
            SYN_knoten_t* index;
            SYN_knoten_t* bedingung;
            SYN_knoten_t* rumpf;
        } für;

        struct
        {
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
        } ausgabe;
    };
};

struct SYN_knoten_t
{
    g64 id;
    g64 merkmale;
    AST_knoten_art_e art;
    AST_knoten_kategorie_e kategorie;
    SPF_spanne_t spanne;

    // @INFO: semantik
    SEM_symbol_t* symbol;
    struct SEM_datentyp_t* datentyp;
    BIS_wert_t* wert;

    union
    {
        SYN_anweisung_t* anweisung;
        SYN_ausdruck_t* ausdruck;
        SYN_spezifizierung_t* spezifizierung;
        SYN_deklaration_t* deklaration;
    };
};

SYN_muster_t* syn_muster(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* muster, SYN_knoten_t* anweisung);
SYN_marke_t* syn_marke(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t wert);
SYN_knoten_t* syn_knoten(BIS_speicher_t* speicher, g32 art, g32 kategorie, SPF_spanne_t spanne);

SYN_knoten_t* syn_ausdruck(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne);
SYN_knoten_t* syn_ausdruck_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SYN_knoten_t* syn_ausdruck_ganzzahl(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 wert);
SYN_knoten_t* syn_ausdruck_dezimalzahl(BIS_speicher_t* speicher, SPF_spanne_t spanne, d32 wert);
SYN_knoten_t* syn_ausdruck_bezeichner(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t wert);
SYN_knoten_t* syn_ausdruck_text(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t wert);
SYN_knoten_t* syn_ausdruck_binär(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 op, SYN_knoten_t* links, SYN_knoten_t* rechts);
SYN_knoten_t* syn_ausdruck_unär(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 op, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_ausdruck_klammer(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_ausdruck_index(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis, SYN_knoten_t* index);
SYN_knoten_t* syn_ausdruck_eigenschaft(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis, SYN_knoten_t* eigenschaft);
SYN_knoten_t* syn_ausdruck_aufruf(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis, BIS_Feld(SYN_knoten_t*) argumente);
SYN_knoten_t* syn_ausdruck_ausführen(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_ausdruck_reihe(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* min, SYN_knoten_t* max);
SYN_knoten_t* syn_ausdruck_import(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_glied_t* raute, BIS_text_t dateiname);
SYN_knoten_t* syn_ausdruck_kompositum(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_ausdruck_kompositum_eigenschaft_t*) eigenschaften, w32 ist_benamt, SYN_knoten_t* spezifizierung);
SYN_knoten_t* syn_ausdruck_routine(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_knoten_t*) parameter, SYN_knoten_t* rückgabe, SYN_knoten_t* rumpf);
SYN_knoten_t* syn_ausdruck_schablone(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_knoten_t*) eigenschaften);
SYN_knoten_t* syn_ausdruck_option(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_knoten_t*) eigenschaften);

SYN_knoten_t* syn_spezifizierung(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne);
SYN_knoten_t* syn_spezifizierung_bezeichner(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name);
SYN_knoten_t* syn_spezifizierung_feld(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis, SYN_knoten_t* index);
SYN_knoten_t* syn_spezifizierung_zeiger(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* basis);
SYN_knoten_t* syn_spezifizierung_routine(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SYN_knoten_t*) parameter, SYN_knoten_t* rückgabe);
SYN_knoten_t* syn_spezifizierung_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne);

SYN_knoten_t* syn_deklaration(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne, BIS_Feld(Syn_Ausdruck) namen, SYN_knoten_t* spezifizierung, SYN_knoten_t* initialisierung);
SYN_knoten_t* syn_deklaration_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SYN_knoten_t* syn_deklaration_variable(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SYN_knoten_t* spezifizierung, SYN_knoten_t* initialisierung);
SYN_knoten_t* syn_deklaration_routine(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SYN_knoten_t* spezifizierung, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_deklaration_schablone(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, BIS_Feld(SYN_knoten_t*) eigenschaften);
SYN_knoten_t* syn_deklaration_import(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_deklaration_option(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SYN_knoten_t* ausdruck);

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
SYN_knoten_t* syn_anweisung_ausdruck(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_anweisung_final(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* anweisung);
SYN_knoten_t* syn_anweisung_weiche(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck, BIS_Feld(SYN_muster_t*) muster);
SYN_knoten_t* syn_anweisung_res(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck);
SYN_knoten_t* syn_anweisung_weiter(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SYN_knoten_t* syn_anweisung_sprung(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* markierung);
SYN_knoten_t* syn_anweisung_raus(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SYN_knoten_t* syn_anweisung_markierung(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t markierung);
SYN_knoten_t* syn_anweisung_ausgabe(BIS_speicher_t* speicher, SPF_spanne_t spanne, SYN_knoten_t* ausdruck);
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
