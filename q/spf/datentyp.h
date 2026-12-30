#ifndef __SPF_DATENTYP_H__
#define __SPF_DATENTYP_H__

#include "bis/definitionen.h"
#include "bis/feld.h"
#include "bis/text.h"
#include "spf/asb.h"

#define Datentyp_Gültig(D) ((D) != NULL && (D)->art != SPF_DATENTYP_ART_UNGÜLTIG)

typedef struct SEM_datentyp_t SEM_datentyp_t;
typedef struct SEM_datentyp_schablone_eigenschaft_t SEM_datentyp_schablone_eigenschaft_t;
typedef struct SEM_datentyp_variante_eintrag_t SEM_datentyp_variante_eintrag_t;
typedef struct SEM_datentyp_vertrag_methode_t SEM_datentyp_vertrag_methode_t;
typedef struct SEM_datentyp_vertrag_typ_t SEM_datentyp_vertrag_typ_t;

struct SEM_t;

#define Datentyp_Status_Liste                                                  \
    X(SPF_DATENTYP_STATUS_UNBEHANDELT, 1, "Unbehandelt")                       \
    X(SPF_DATENTYP_STATUS_IN_BEHANDLUNG, 2, "In Behandlung")                   \
    X(SPF_DATENTYP_STATUS_BEHANDELT, 3, "Behandelt")
typedef enum SEM_datentyp_status_e
{
#define X(N, W, ...) N = W,
    Datentyp_Status_Liste
#undef X
} SEM_datentyp_status_e;

#define Datentyp_Art_Liste                                                     \
    X(SPF_DATENTYP_ART_UNGÜLTIG, 0, "Ungültig")                                \
    X(SPF_DATENTYP_ART_GANZE_ZAHL, 1, "Ganze Zahl")                            \
    X(SPF_DATENTYP_ART_DEZIMAL_ZAHL, 2, "Dezimal Zahl")                        \
    X(SPF_DATENTYP_ART_TEXT, 3, "Text")                                        \
    X(SPF_DATENTYP_ART_ZEIGER, 4, "Zeiger")                                    \
    X(SPF_DATENTYP_ART_SCHABLONE, 5, "Schablone")                              \
    X(SPF_DATENTYP_ART_ROUTINE, 6, "Routine")                                  \
    X(SPF_DATENTYP_ART_BOOL, 7, "Wahrheitswert")                               \
    X(SPF_DATENTYP_ART_AUFZÄHLUNG, 8, "Aufzählung")                            \
    X(SPF_DATENTYP_ART_FELD, 9, "Feld")                                        \
    X(SPF_DATENTYP_ART_EINHEIT, 10, "Einheit")                                 \
    X(SPF_DATENTYP_ART_VARIANTE, 11, "Variante")                               \
    X(SPF_DATENTYP_ART_VERTRAG, 12, "Vertrag")                                 \
    X(SPF_DATENTYP_ART_DYN, 13, "Dyn")                                         \
    X(SPF_DATENTYP_ART_GENERIK_PARAM, 14, "GenerikParam")                      \
    X(SPF_DATENTYP_ART_VEREINIGUNG, 15, "Vereinigung")                         \
    X(SPF_DATENTYP_ART_BÜNDEL, 16, "Bündel")                                    \
    X(SPF_DATENTYP_ART_CODE, 17, "Code") /* nur beim Erstellen; im Speicher wie Text: der Quelltext (k/code-generation.md) */
typedef enum SEM_datentyp_art_e
{
#define X(N, W, ...) N = W,
    Datentyp_Art_Liste
#undef X
} SEM_datentyp_art_e;

#define Kompatibilität_Liste                                                   \
    X(SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL, 0, "Inkompatibel")             \
    X(SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL, 1, "Kompatibel")                 \
    X(SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL_IMPLIZIT, 2, "Implizit")          \
    X(SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL_MIT_DATENVERLUST, 3,              \
      "Kompatibel mit Datenverlust")
typedef enum SEM_datentyp_kompatibilität_e
{
#define X(N, W, ...) N = W,
    Kompatibilität_Liste
#undef X
} SEM_datentyp_kompatibilität_e;

typedef enum SEM_datentyp_merkmale_e
{
    SPF_DATENTYP_MERKMAL_0             = 0,
    SPF_DATENTYP_MERKMAL_ARITHMETISCH  = 1,
    SPF_DATENTYP_MERKMAL_ANONYM        = 2,
    SPF_DATENTYP_MERKMAL_INTRINSISCH   = 4,
    SPF_DATENTYP_MERKMAL_VORZEICHENLOS = 8,
    SPF_DATENTYP_MERKMAL_UNTYPISIERT   = 16,
} SEM_datentyp_merkmale_e;

// Liegt in den Werten des Typs `Code`? (spf/senker_code.c)
typedef enum SEM_code_e
{
    SEM_CODE_UNBEKANNT = 0,
    SEM_CODE_NEIN,
    SEM_CODE_JA,
} SEM_code_e;

struct SEM_datentyp_t
{
    SEM_datentyp_art_e art;
    SEM_datentyp_status_e status;
    g32 merkmale;
    struct SEM_symbol_t* symbol;
    struct SYN_knoten_t* deklaration;
    g64 größe;
    g64 ausrichtung;
    w32 ist_abgeschlossen;
    w32 ist_generisch_vorlage;
    w32 ist_umgebung; // die (je Modul eigene Sicht auf die) Schablone `Umgebung`
    w32 ist_c_variadisch; // Routine: letzter Parameter `name | ...` (nur fremde Routinen), nicht in `routine.parameter`
    w32 ist_vorläufig; // Closure aus der Prüfung einer generischen Definition: wird nie übersetzt
    w32 ist_undurchsichtig; // `fremd typ`: Schablone ohne Inhalt, nur hinter '*' verwendbar
    w32 ist_c_sichtbar; // Schablone oder Vereinigung aus einer C-Signatur, auch hinter Zeigern: C kann sie beschreiben
    SEM_code_e enthält_code; // füllt der Senker bei Schablonen, Vereinigungen und Varianten
    SEM_datentyp_t* generik_vorlage;
    struct SEM_zone_t* modul_zone;    // Zone der Datei, in der diese Vorlage deklariert wurde
    struct SEM_zone_t* bindungs_zone; // Ausprägung: Zone der Typargumente für ein zurückgestelltes Layout
    BIS_text_t monomorph_name;
    BIS_Feld(SEM_datentyp_t*) generik_typ_args;
    BIS_Feld(g64) generik_konst_args;
    // Undurchsichtiger Platzhalter an der Grenze endloser Ausprägungen (nur hinter `*`): seine Vorlage
    // und wie oft sie bis dahin in sich selbst steckte
    SEM_datentyp_t* grenz_vorlage;
    g32 grenz_tiefe;

    union
    {
        struct
        {
            SEM_datentyp_t* basis;
            SEM_datentyp_t* index;
            g64 anzahl; // -1 fuer dynamisches Slice []T
        } feld;

        // `Bündel[T; N]` und `Maske[T; N]` (k/bündel.md): N Bahnen in einem Register, 16 Byte
        struct
        {
            SEM_datentyp_t* basis;
            g64 anzahl;
            w32 ist_maske;
        } bündel;

        struct
        {
            SEM_datentyp_t* basis;
            w32 ist_mehrfach;
        } zeiger;

        struct
        {
            BIS_Feld(SEM_datentyp_schablone_eigenschaft_t*) eigenschaften; // Schablone und Vereinigung
        } schablone;

        struct
        {
            BIS_Feld(SEM_datentyp_t*) parameter; // speichert SEM_datentyp_t* (Zeiger!)
            SEM_datentyp_t* rückgabe;
            BIS_Feld(SEM_datentyp_t*) rückgaben; // speichert SEM_datentyp_t* (Zeiger!)
            BIS_Feld(BIS_text_t) rückgabe_namen;
            BIS_Feld(SYN_knoten_t*) rückgabe_standards; // je Rückgabe der Standard oder NULL
            w32 ist_c; // `fremd (…) -> R`: ein C-Funktionszeiger (k/ffi.md 5.7), kein SSS-Routinenwert
        } routine;

        struct
        {
            SEM_datentyp_t* tag_typ;
            w32 hat_payload;
            g64 payload_versatz;
            // Nische: `{ Nichts. Etwas | *T. }` ist genau ein Zeiger, 0 bedeutet die leere Variante
            w32 ist_nische;
            SEM_datentyp_t* nische_typ;
            g64 nische_leer_tag;
            g64 nische_voll_tag;
            BIS_Feld(SEM_datentyp_variante_eintrag_t*) einträge;
        } variante;

        struct
        {
            BIS_Feld(SEM_datentyp_t*) super_verträge;
            // Alle objektsicheren Oberverträge jeder Stufe, jeder einmal. In dieser Reihenfolge stehen ihre Tabellen
            // in der Methodentabelle hinter den eigenen Methoden (sem_dyn_ober_platz)
            BIS_Feld(SEM_datentyp_t*) ober_tabellen;
            BIS_Feld(SEM_datentyp_vertrag_methode_t*) methoden;
            BIS_Feld(SEM_datentyp_vertrag_typ_t*) assoziierte_typen;
            BIS_Feld(SYN_knoten_t*) assoziierte_konstanten;
            w32 ist_objektsicher;
            w32 beschrieben; // Selbstwahrnehmung: Signaturen und Konstantentypen sind aufgelöst
            BIS_Feld(SEM_datentyp_t*) konstanten_typen;
            BIS_text_t objektsicher_grund;
        } vertrag;

        struct
        {
            SEM_datentyp_t* vertrag;
        } dyn;

        struct
        {
            BIS_text_t name;
            g32 index;
            BIS_Feld(SEM_datentyp_t*) schranken;
            BIS_text_t identität; // Name samt Schranken: `M | Maler` und `M | Leser` sind verschiedene Typen; leer = Name
        } generik_param;
    };
};

struct SEM_datentyp_vertrag_methode_t
{
    BIS_text_t name;
    SYN_knoten_t* deklaration;
    w32 hat_standard_rumpf;
    w32 ist_methode;
    w32 ego_ist_zeiger;
    g32 vtable_index;
    SEM_datentyp_t* signatur; // nur für die Selbstwahrnehmung: mit Platzhalter `Ego` aufgelöst
};

struct SEM_datentyp_vertrag_typ_t
{
    BIS_text_t name;
    BIS_Feld(SEM_datentyp_t*) schranken;
};

struct SEM_datentyp_schablone_eigenschaft_t
{
    SEM_datentyp_t* datentyp;
    g64 versatz;
    BIS_text_t name;
    w32 ist_eingebettet;
    struct SYN_knoten_t* standard; // Feldstandard (Erstellungszeit-Wert) oder NULL
    BIS_feld_t marken;             // `#marke` am Feld (SYN_marke_t*)
};

struct SEM_datentyp_variante_eintrag_t
{
    BIS_text_t name;
    SYN_variante_eintrag_art_e art;
    g64 tag;
    SEM_datentyp_t* einzel_typ;
    BIS_Feld(SEM_datentyp_t*) tupel_typen;
    BIS_Feld(g64) tupel_versätze;
    SEM_datentyp_t* felder_schablone;
    g64 payload_größe;
    g64 payload_ausrichtung;
    BIS_feld_t marken; // `#marke` am Eintrag (SYN_marke_t*)
};

SEM_datentyp_t* sem_datentyp(BIS_speicher_t* speicher, g32 art, g64 größe, w32 ist_abgeschlossen, g32 merkmale);
SEM_datentyp_t* sem_datentyp_routine(BIS_speicher_t* speicher, BIS_Feld(SEM_datentyp_t*) parameter, SEM_datentyp_t* rückgabe, SYN_knoten_t* deklaration);
void sem_routine_rückgaben_setzen(BIS_speicher_t* speicher, SEM_datentyp_t* routine, BIS_Feld(SEM_datentyp_t*) rückgaben); // ohne Namen und Standardwerte
g32 sem_routine_rückgaben_anzahl(const SEM_datentyp_t* routine); // mindestens 1: ohne Wert ist es `Einheit` (oder NULL)
SEM_datentyp_t* sem_routine_rückgabe(const SEM_datentyp_t* routine, g32 index);
SEM_datentyp_t* sem_datentyp_variante(BIS_speicher_t* speicher, SEM_datentyp_t* tag_typ, SYN_knoten_t* deklaration);
SEM_datentyp_t* sem_datentyp_feld(BIS_speicher_t* speicher, SEM_datentyp_t* basis, SEM_datentyp_t* index);
SEM_datentyp_t* sem_datentyp_zeiger(BIS_speicher_t* speicher, SEM_datentyp_t* basis);
SEM_datentyp_t* sem_datentyp_mehrfach_zeiger(BIS_speicher_t* speicher, SEM_datentyp_t* basis);
// Das vollständige `symbol->datentyp` zu einer während des Aufbaus entstandenen Kopie einer Schablone oder Variante
SEM_datentyp_t* sem_datentyp_voll(SEM_datentyp_t* datentyp);
// Ist null ein gültiger Wert von `datentyp`? Mit `standards` zählen die Feldstandards, wie sie eine
// Variable ohne Anfangswert bekommt. In den Nutzdaten einer inneren Variante gelten sie nicht.
w32 sem_datentyp_nullbar(SEM_datentyp_t* datentyp, w32 standards);
// Der Eintrag, der als Anfangswert einer Variante gilt, wenn keiner die Kennzahl 0 trägt: der erste
// deklarierte. NULL, wenn null gilt (Eintrag mit Kennzahl 0, Nische oder keine Einträge).
SEM_datentyp_variante_eintrag_t* sem_variante_standardeintrag(SEM_datentyp_t* variante);
SEM_datentyp_t* sem_datentyp_schablone(BIS_speicher_t* speicher, SYN_knoten_t* deklaration);
SEM_datentyp_t* sem_datentyp_vereinigung(BIS_speicher_t* speicher, SYN_knoten_t* deklaration);
SEM_datentyp_t* sem_datentyp_vertrag(BIS_speicher_t* speicher, SYN_knoten_t* deklaration);
SEM_datentyp_t* sem_datentyp_dyn(BIS_speicher_t* speicher, SEM_datentyp_t* vertrag);
SEM_datentyp_t* sem_datentyp_generik_param(BIS_speicher_t* speicher, BIS_text_t name, g32 index);
SEM_datentyp_t* sem_datentyp_ungültig(BIS_speicher_t* speicher, SYN_spezifizierung_t* spezifizierung);
w32 sem_datentyp_ist_dyn_zeiger(SEM_datentyp_t* datentyp);
w32 sem_datentyp_ist_beliebig(const SEM_datentyp_t* datentyp); // `Selbst/Beliebig`
w32 sem_datentyp_ist_bündel(const SEM_datentyp_t* datentyp); // `Bündel[T; N]`, keine Maske
w32 sem_datentyp_ist_maske(const SEM_datentyp_t* datentyp);  // `Maske[T; N]`

g64 sem_datentyp_ausrichten(g64 wert, g64 ausrichtung);
w32 sem_datentyp_ist_arithmetisch(SEM_datentyp_t* datentyp);
w32 sem_datentyp_ist_vorzeichenlos(SEM_datentyp_t* datentyp);
w32 sem_datentyp_ist_ganzzahl(SEM_datentyp_t* datentyp);
SEM_datentyp_kompatibilität_e sem_datentypen_kompatibel(SEM_datentyp_t* ziel, SEM_datentyp_t* quelle, w32 implizit);

SEM_datentyp_schablone_eigenschaft_t* sem_datentyp_schablone_eigenschaft(BIS_speicher_t* speicher, SEM_datentyp_t* datentyp, g64 versatz, BIS_text_t name);
w32 sem_datentyp_schablone_eigenschaft_hinzufügen(BIS_speicher_t* speicher, SEM_datentyp_t* schablone, SEM_datentyp_t* datentyp, g64 versatz, BIS_text_t name);
SEM_datentyp_variante_eintrag_t* sem_datentyp_variante_eintrag(BIS_speicher_t* speicher, BIS_text_t name, SYN_variante_eintrag_art_e art, g64 tag);
w32 sem_datentyp_variante_eintrag_hinzufügen(BIS_speicher_t* speicher, SEM_datentyp_t* variante, SEM_datentyp_variante_eintrag_t* eintrag);
g32 sem_datentyp_variante_suchen(SEM_datentyp_t* variante, BIS_text_t name);

typedef enum SEM_typkonst_art_e
{
    SPF_TYPKONST_KEINE = 0,
    SPF_TYPKONST_GANZ,
    SPF_TYPKONST_GANZ128,
    SPF_TYPKONST_DEZIMAL,
} SEM_typkonst_art_e;

typedef struct SEM_typkonst_t
{
    BIS_text_t name;
    SEM_typkonst_art_e art;
    w32 typ_ist_n64; // true: Typ ist N64 (BITS, MANTISSE_BITS, STELLEN); false: der Typ selbst
    g64 unten;
    g64 oben;
    d64 dezimal;
    const char* beschreibung;
} SEM_typkonst_t;

g32 sem_typkonstanten_auflisten(const SEM_datentyp_t* datentyp, SEM_typkonst_t* ausgabe, g32 kapazität);
w32 sem_typkonstante_suchen(const SEM_datentyp_t* datentyp, BIS_text_t name, SEM_typkonst_t* erg);

#endif
