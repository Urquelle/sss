#ifndef __SPF_SYN_H__
#define __SPF_SYN_H__

#include "bis/feld.h"
#include "spf/spanne.h"
#include "spf/glied.h"
#include "spf/symbol.h"

#define Spf_Deklaration SPF_syn_knoten_t
#define Spf_Ausdruck SPF_syn_knoten_t
#define Spf_Anweisung SPF_syn_knoten_t
#define Spf_Spezifizierung SPF_syn_knoten_t

#define SynAusdr(K) ((K)->ausdruck)
#define SynAnw(K) ((K)->anweisung)
#define SynDekl(K) ((K)->deklaration)
#define SynSpez(K) ((K)->spezifizierung)

typedef enum   SPF_syn_knoten_art_e        SPF_syn_knoten_art_e;
typedef enum   SPF_syn_ausdruck_binop_e    SPF_syn_ausdruck_binop_e;
typedef struct SPF_syn_asb_t               SPF_syn_asb_t;
typedef struct SPF_syn_marke_t             SPF_syn_marke_t;
typedef struct SPF_syn_muster_t            SPF_syn_muster_t;
typedef struct SPF_syn_knoten_t            SPF_syn_knoten_t;
typedef struct SPF_syn_ausdruck_t          SPF_syn_ausdruck_t;
typedef struct SPF_syn_anweisung_t         SPF_syn_anweisung_t;
typedef struct SPF_syn_spezifizierung_t    SPF_syn_spezifizierung_t;
typedef struct SPF_syn_deklaration_t       SPF_syn_deklaration_t;

typedef struct SPF_syn_ausdruck_kompositum_eigenschaft_t SPF_syn_ausdruck_kompositum_eigenschaft_t;

#define Syn_Knoten_Art \
    X(SPF_SYN_KNOTEN_AUSDRUCK_UNGÜLTIG,             0, "Ungültiger Ausdruck") \
    X(SPF_SYN_KNOTEN_ANWEISUNG_UNGÜLTIG,            1, "Ungültige Anweisung") \
    X(SPF_SYN_KNOTEN_DEKLARATION_UNGÜLTIG,          2, "Ungültige Deklaration") \
    X(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG,       3, "Ungültige Spezifizierung") \
    \
    X(SPF_SYN_KNOTEN_AUSDRUCK_GANZZAHL,            11, "Ausdruck Ganzzahl") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_DEZIMALZAHL,         12, "Ausdruck Dezimalzahl") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_TEXT,                13, "Ausdruck Text") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER,          14, "Ausdruck Bezeichner") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_KLAMMER,             15, "Ausdruck Klammer") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_BINÄR,               16, "Ausdruck Binär") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_UNÄR,                17, "Ausdruck Unär") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_EIGENSCHAFT,         18, "Ausdruck Eigenschaft") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_INDEX,               19, "Ausdruck Index") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_AUFRUF,              20, "Ausdruck Aufruf") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_REIHE,               21, "Ausdruck Reihe") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_IMPORT,             22, "Ausdruck Import") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_KOMPOSITUM,          23, "Ausdruck Kompositum") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_AUSFÜHREN,           24, "Ausdruck Ausführen") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_ROUTINE,             25, "Ausdruck Routine") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_OPTION,              26, "Ausdruck Option") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_SCHABLONE,           27, "Ausdruck Schablone") \
    X(SPF_SYN_KNOTEN_AUSDRUCK_ZERLEGEN,            28, "Ausdruck Zerlegen") \
    \
    X(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER,    30, "Spezifizierung Name") \
    X(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_FELD,          31, "Spezifizierung Feld") \
    X(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_ZEIGER,        32, "Spezifizierung Zeiger") \
    X(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_ROUTINE,       33, "Spezifizierung Routine") \
    \
    X(SPF_SYN_KNOTEN_DEKLARATION_VARIABLE,         40, "Deklaration Variable") \
    X(SPF_SYN_KNOTEN_DEKLARATION_SCHABLONE,        41, "Deklaration Schablone") \
    X(SPF_SYN_KNOTEN_DEKLARATION_ROUTINE,          42, "Deklaration Routine") \
    X(SPF_SYN_KNOTEN_DEKLARATION_IMPORT,          43, "Deklaration Import") \
    X(SPF_SYN_KNOTEN_DEKLARATION_OPTION,           44, "Deklaration Option") \
    \
    X(SPF_SYN_KNOTEN_ANWEISUNG_ZUWEISUNG,          50, "Anweisung Zuweisung") \
    X(SPF_SYN_KNOTEN_ANWEISUNG_WENN,               51, "Anweisung Wenn") \
    X(SPF_SYN_KNOTEN_ANWEISUNG_FÜR,                52, "Anweisung Für") \
    X(SPF_SYN_KNOTEN_ANWEISUNG_BLOCK,              53, "Anweisung Block") \
    X(SPF_SYN_KNOTEN_ANWEISUNG_DEKLARATION,        54, "Anweisung Deklaration") \
    X(SPF_SYN_KNOTEN_ANWEISUNG_IMPORT,            55, "Anweisung Import") \
    X(SPF_SYN_KNOTEN_ANWEISUNG_LADE,               56, "Anweisung Lade") \
    X(SPF_SYN_KNOTEN_ANWEISUNG_AUSDRUCK,           57, "Anweisung Ausdruck") \
    X(SPF_SYN_KNOTEN_ANWEISUNG_FINAL,              58, "Anweisung Final") \
    X(SPF_SYN_KNOTEN_ANWEISUNG_WEICHE,             59, "Anweisung Weiche") \
    X(SPF_SYN_KNOTEN_ANWEISUNG_RES,                60, "Anweisung Res") \
    X(SPF_SYN_KNOTEN_ANWEISUNG_SOLANGE,            61, "Anweisung Solange") \
    X(SPF_SYN_KNOTEN_ANWEISUNG_WEITER,             62, "Anweisung Weiter") \
    X(SPF_SYN_KNOTEN_ANWEISUNG_SPRUNG,             63, "Anweisung Sprung") \
    X(SPF_SYN_KNOTEN_ANWEISUNG_RAUS,               64, "Anweisung Raus") \
    X(SPF_SYN_KNOTEN_ANWEISUNG_MARKIERUNG,         65, "Anweisung Markierung")
enum SPF_syn_knoten_art_e
{
#define X(N, W, ...) N = W,
    Syn_Knoten_Art
#undef X
};

#define Syn_Knoten_Kategorie \
    X(SPF_SYN_KNOTEN_KATEGORIE_UNBEKANNT,          0, "Unbekannt") \
    X(SPF_SYN_KNOTEN_KATEGORIE_AUSDRUCK,           1, "Ausdruck") \
    X(SPF_SYN_KNOTEN_KATEGORIE_DEKLARATION,        2, "Deklaration") \
    X(SPF_SYN_KNOTEN_KATEGORIE_SPEZIFIZIERUNG,     3, "Spezifizierung") \
    X(SPF_SYN_KNOTEN_KATEGORIE_ANWEISUNG,          4, "Anweisung")
enum SPF_syn_knoten_kategorie_e
{
#define X(N, W, ...) N = W,
    Syn_Knoten_Kategorie
#undef X
};

#define Bin_Op_Liste \
    X(SPF_SYN_AUSDRUCK_BINÄR_UNBEKANNT,            0, "Unbekannt") \
    X(SPF_SYN_AUSDRUCK_BINÄR_ADDITION,             1, "Addition") \
    X(SPF_SYN_AUSDRUCK_BINÄR_SUBTRAKTION,          2, "Subtraktion") \
    X(SPF_SYN_AUSDRUCK_BINÄR_MULTIPLIKATION,       3, "Multiplikation") \
    X(SPF_SYN_AUSDRUCK_BINÄR_DIVISION,             4, "Division") \
    X(SPF_SYN_AUSDRUCK_BINÄR_MODULO,               5, "Modulo") \
    X(SPF_SYN_AUSDRUCK_BINÄR_GLEICH,               6, "Gleich") \
    X(SPF_SYN_AUSDRUCK_BINÄR_UNGLEICH,             7, "Ungleich") \
    X(SPF_SYN_AUSDRUCK_BINÄR_KLEINER,              8, "Kleiner") \
    X(SPF_SYN_AUSDRUCK_BINÄR_KLEINER_GLEICH,       9, "Kleinergleich") \
    X(SPF_SYN_AUSDRUCK_BINÄR_GRÖẞER,              10, "Größer") \
    X(SPF_SYN_AUSDRUCK_BINÄR_GRÖẞER_GLEICH,       11, "Größergleich") \
    X(SPF_SYN_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS,   12, "Bitversatz links") \
    X(SPF_SYN_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS,  13, "Bitversatz rechts")
enum SPF_syn_ausdruck_binop_e
{
#define X(N, W, ...) N = W,
    Bin_Op_Liste
#undef X
};

#define Unär_Op_Liste \
    X(SPF_SYN_AUSDRUCK_UNÄR_UNBEKANNT,    0, "Unbekannt") \
    X(SPF_SYN_AUSDRUCK_UNÄR_MINUS,        1, "Minus") \
    X(SPF_SYN_AUSDRUCK_UNÄR_NEGIERUNG,    2, "Negierung") \
    X(SPF_SYN_AUSDRUCK_UNÄR_INVERTIERUNG, 3, "Invertierung")
enum SPF_syn_ausdruck_unop_e
{
#define X(N, W, ...) N = W,
    Unär_Op_Liste
#undef X
};

struct SPF_syn_marke_t
{
    SPF_spanne_t spanne;
    BIS_text_t wert;
};

struct SPF_syn_muster_t
{
    SPF_spanne_t spanne;
    SPF_syn_knoten_t* muster;
    SPF_syn_knoten_t* anweisung;
};

struct SPF_syn_asb_t
{
    BIS_Feld(SPF_knoten_t) anweisungen;
};

struct SPF_syn_ausdruck_kompositum_eigenschaft_t
{
    SPF_spanne_t spanne;
    BIS_text_t name;
    SPF_syn_knoten_t* ausdruck;
    w32 ist_benamt;
};

struct SPF_syn_ausdruck_t
{
    union
    {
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
            Spf_Ausdruck* links;
            Spf_Ausdruck* rechts;
        } binär;

        struct
        {
            g32 op;
            Spf_Ausdruck* ausdruck;
        } unär;

        struct
        {
            Spf_Ausdruck* ausdruck;
        } klammer;

        struct
        {
            Spf_Ausdruck* basis;
            Spf_Ausdruck* index;
        } index;

        struct
        {
            Spf_Ausdruck* basis;
            Spf_Ausdruck* eigenschaft;
        } eigenschaft;

        struct
        {
            Spf_Ausdruck* basis;
            BIS_Feld(Spf_Ausdruck) argumente;
        } aufruf;

        struct
        {
            Spf_Ausdruck* ausdruck;
        } ausführen;

        struct
        {
            Spf_Ausdruck* min;
            Spf_Ausdruck* max;
        } reihe;

        struct
        {
            SPF_glied_t* raute;
            BIS_text_t dateiname;
        } import;

        struct
        {
            w32 ist_benamt;
            SPF_syn_knoten_t* spezifizierung;
            BIS_Feld(SPF_syn_ausdruck_kompositum_eigenschaft_t) eigenschaften;
        } kompositum;

        struct
        {
            BIS_Feld(SPF_syn_knoten_t) parameter;
            SPF_syn_knoten_t* rückgabe;
            SPF_syn_knoten_t* rumpf;
        } routine;

        struct
        {
            BIS_Feld(SPF_syn_knoten_t) eigenschaften;
        } schablone;

        struct
        {
            BIS_Feld(SPF_syn_knoten_t) eigenschaften;
        } option;
#if 0
        struct
        {
            // AUFGABE: überlegen was hier hin soll und umsetzung!
        } zerlegen;
#endif
    };
};

struct SPF_syn_spezifizierung_t
{
    g64 größe;

    union
    {
        struct
        {
            BIS_text_t name;
        } bezeichner;

        struct
        {
            SPF_syn_knoten_t* basis;
            SPF_syn_knoten_t* index;
        } feld;

        struct
        {
            SPF_syn_knoten_t* basis;
        } zeiger;

        struct
        {
            BIS_Feld(SPF_syn_knoten_t) parameter;
            SPF_syn_knoten_t *rückgabe;
        } routine;
    };
};

struct SPF_syn_deklaration_t
{
    BIS_Feld(BIS_text_t) namen;
    SPF_syn_knoten_t* spezifizierung;
    SPF_syn_knoten_t* initialisierung;
    SPF_sem_symbol_t* symbol;

    union
    {
        struct
        {
            SPF_syn_knoten_t* ausdruck;
        } routine;

        struct
        {
            BIS_Feld(SPF_syn_knoten_t) eigenschaften;
        } schablone;

        struct
        {
            SPF_syn_knoten_t* ausdruck;
        } import;

        struct
        {
            SPF_syn_knoten_t* ausdruck;
        } option;
    };
};

struct SPF_syn_anweisung_t
{
    BIS_Feld(SPF_syn_marke_t) marken;

    union
    {
        struct
        {
            SPF_glied_t* op;
            SPF_syn_knoten_t* links;
            SPF_syn_knoten_t* rechts;
        } zuweisung;

        struct
        {
            SPF_syn_knoten_t* bedingung;
            SPF_syn_knoten_t* rumpf;
            SPF_syn_knoten_t* alternative;
        } wenn;

        struct
        {
            SPF_syn_knoten_t* index;
            SPF_syn_knoten_t* bedingung;
            SPF_syn_knoten_t* rumpf;
        } für;

        struct
        {
            SPF_syn_knoten_t* bedingung;
            SPF_syn_knoten_t* rumpf;
        } solange;

        struct
        {
            BIS_Feld(SPF_syn_knoten_t) anweisungen;
        } block;

        struct
        {
            SPF_syn_knoten_t* deklaration;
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
            SPF_syn_knoten_t* ausdruck;
        } ausdruck;

        struct
        {
            SPF_syn_knoten_t* anweisung;
        } final;

        struct
        {
            SPF_syn_knoten_t* ausdruck;
            BIS_Feld(SPF_syn_muster_t) muster;
        } weiche;

        struct
        {
            SPF_syn_knoten_t* ausdruck;
        } res;

        struct
        {
            SPF_syn_knoten_t* markierung;
        } sprung;

        struct
        {
            BIS_text_t markierung;
        } markierung;
    };
};

struct SPF_syn_knoten_t
{
    g64 id;
    SPF_syn_knoten_art_e art;
    g32 kategorie;
    union
    {
        SPF_syn_anweisung_t* anweisung;
        SPF_syn_ausdruck_t* ausdruck;
        SPF_syn_spezifizierung_t* spezifizierung;
        SPF_syn_deklaration_t* deklaration;
    };
    
    SPF_spanne_t spanne;
};

SPF_syn_muster_t* spf_syn_muster(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t *muster, SPF_syn_knoten_t *anweisung);
SPF_syn_marke_t* spf_syn_marke(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t wert);
SPF_syn_knoten_t* spf_syn_knoten(BIS_speicher_t *speicher, g32 art, g32 kategorie, SPF_spanne_t spanne);

SPF_syn_knoten_t* spf_syn_ausdruck(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne);
SPF_syn_knoten_t* spf_syn_ausdruck_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SPF_syn_knoten_t* spf_syn_ausdruck_ganzzahl(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 wert);
SPF_syn_knoten_t* spf_syn_ausdruck_dezimalzahl(BIS_speicher_t* speicher, SPF_spanne_t spanne, d32 wert);
SPF_syn_knoten_t* spf_syn_ausdruck_bezeichner(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t wert);
SPF_syn_knoten_t* spf_syn_ausdruck_text(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t wert);
SPF_syn_knoten_t* spf_syn_ausdruck_binär(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 op, SPF_syn_knoten_t* links, SPF_syn_knoten_t* rechts);
SPF_syn_knoten_t* spf_syn_ausdruck_unär(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 op, SPF_syn_knoten_t* ausdruck);
SPF_syn_knoten_t* spf_syn_ausdruck_klammer(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* ausdruck);
SPF_syn_knoten_t* spf_syn_ausdruck_index(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* basis, SPF_syn_knoten_t* index);
SPF_syn_knoten_t* spf_syn_ausdruck_eigenschaft(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* basis, SPF_syn_knoten_t* eigenschaft);
SPF_syn_knoten_t* spf_syn_ausdruck_aufruf(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* basis, BIS_Feld(SPF_syn_knoten_t*) argumente);
SPF_syn_knoten_t* spf_syn_ausdruck_ausführen(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* ausdruck);
SPF_syn_knoten_t* spf_syn_ausdruck_reihe(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* min, SPF_syn_knoten_t* max);
SPF_syn_knoten_t* spf_syn_ausdruck_import(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_glied_t* raute, BIS_text_t dateiname);
SPF_syn_knoten_t* spf_syn_ausdruck_kompositum(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SPF_syn_ausdruck_kompositum_eigenschaft_t*) eigenschaften, w32 ist_benamt, SPF_syn_knoten_t* spezifizierung);
SPF_syn_knoten_t* spf_syn_ausdruck_routine(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SPF_syn_knoten_t*) parameter, SPF_syn_knoten_t* rückgabe, SPF_syn_knoten_t* rumpf);
SPF_syn_knoten_t* spf_syn_ausdruck_schablone(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SPF_syn_knoten_t*) eigenschaften);
SPF_syn_knoten_t* spf_syn_ausdruck_option(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SPF_syn_knoten_t*) eigenschaften);

SPF_syn_knoten_t* spf_syn_spezifizierung(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne);
SPF_syn_knoten_t* spf_syn_spezifizierung_bezeichner(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name);
SPF_syn_knoten_t* spf_syn_spezifizierung_feld(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* basis, SPF_syn_knoten_t* index);
SPF_syn_knoten_t* spf_syn_spezifizierung_zeiger(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* basis);
SPF_syn_knoten_t* spf_syn_spezifizierung_routine(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SPF_syn_knoten_t*) parameter, SPF_syn_knoten_t* rückgabe);
SPF_syn_knoten_t* spf_syn_spezifizierung_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne);

SPF_syn_knoten_t* spf_syn_deklaration(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SPF_syn_knoten_t* spezifizierung, SPF_syn_knoten_t* initialisierung);
SPF_syn_knoten_t* spf_syn_deklaration_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SPF_syn_knoten_t* spf_syn_deklaration_variable(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SPF_syn_knoten_t* spezifizierung, SPF_syn_knoten_t* initialisierung);
SPF_syn_knoten_t* spf_syn_deklaration_routine(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SPF_syn_knoten_t* spezifizierung, SPF_syn_knoten_t* ausdruck);
SPF_syn_knoten_t* spf_syn_deklaration_schablone(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, BIS_Feld(SPF_syn_knoten_t*) eigenschaften);
SPF_syn_knoten_t* spf_syn_deklaration_import(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SPF_syn_knoten_t* ausdruck);
SPF_syn_knoten_t* spf_syn_deklaration_option(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(BIS_text_t) namen, SPF_syn_knoten_t* ausdruck);

SPF_syn_knoten_t* spf_syn_anweisung(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne);
SPF_syn_knoten_t* spf_syn_anweisung_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SPF_syn_knoten_t* spf_syn_anweisung_zuweisung(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_glied_t* op, SPF_syn_knoten_t* links, SPF_syn_knoten_t* rechts);
SPF_syn_knoten_t* spf_syn_anweisung_wenn(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* bedingung, SPF_syn_knoten_t* rumpf, SPF_syn_knoten_t* alternative);
SPF_syn_knoten_t* spf_syn_anweisung_für(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* index, SPF_syn_knoten_t* bedingung, SPF_syn_knoten_t* rumpf);
SPF_syn_knoten_t* spf_syn_anweisung_solange(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* bedingung, SPF_syn_knoten_t* rumpf);
SPF_syn_knoten_t* spf_syn_anweisung_block(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_Feld(SPF_syn_knoten_t*) anweisungen);
SPF_syn_knoten_t* spf_syn_anweisung_deklaration(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* deklaration);
SPF_syn_knoten_t* spf_syn_anweisung_import(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t dateiname);
SPF_syn_knoten_t* spf_syn_anweisung_lade(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t dateiname);
SPF_syn_knoten_t* spf_syn_anweisung_ausdruck(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* ausdruck);
SPF_syn_knoten_t* spf_syn_anweisung_final(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* anweisung);
SPF_syn_knoten_t* spf_syn_anweisung_weiche(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* ausdruck, BIS_Feld(SPF_syn_muster_t*) muster);
SPF_syn_knoten_t* spf_syn_anweisung_res(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* ausdruck);
SPF_syn_knoten_t* spf_syn_anweisung_weiter(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SPF_syn_knoten_t* spf_syn_anweisung_sprung(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_syn_knoten_t* markierung);
SPF_syn_knoten_t* spf_syn_anweisung_raus(BIS_speicher_t* speicher, SPF_spanne_t spanne);
SPF_syn_knoten_t* spf_syn_anweisung_markierung(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t markierung);
SPF_syn_ausdruck_kompositum_eigenschaft_t* spf_syn_ausdruck_kompositum_eigenschaft(BIS_speicher_t* speicher, SPF_spanne_t spanne, BIS_text_t name, SPF_syn_knoten_t* ausdruck, w32 ist_benamt);

void spf_syn_asb_ausgeben(BIS_speicher_t* speicher, SPF_syn_asb_t* asb, FILE* ausgabe);
void spf_syn_knoten_ausgeben(BIS_speicher_t* speicher, SPF_syn_knoten_t* knoten, g32 tiefe, FILE* ausgabe);
void spf_syn_ausdruck_ausgeben(BIS_speicher_t* speicher, SPF_syn_knoten_t* knoten, g32 tiefe, FILE* ausgabe);
void spf_syn_anweisung_ausgeben(BIS_speicher_t* speicher, SPF_syn_knoten_t* knoten, g32 tiefe, FILE* ausgabe);
void spf_syn_deklaration_ausgeben(BIS_speicher_t* speicher, SPF_syn_knoten_t* knoten, g32 tiefe, FILE* ausgabe);
void spf_syn_spezifizierung_ausgeben(BIS_speicher_t* speicher, SPF_syn_knoten_t* knoten, g32 tiefe, FILE* ausgabe);

w32 spf_ausdruck_gültig(Spf_Ausdruck* ausdruck);

#endif

