#ifndef __SPF_SYMBOL_H__
#define __SPF_SYMBOL_H__

#include "bis/text.h"
#include "spf/spanne.h"
#include "spf/zone.h"

#define Symbol_Gültig(S) ((S) != NULL && (S)->art != SYM_UNGÜLTIG)

typedef struct SEM_symbol_t SEM_symbol_t;

struct SEM_datentyp_t;
struct SYN_knoten_t;

#define Symbol_Art_Liste \
    X(SYM_UNGÜLTIG,  0, "Ungültig") \
    X(SYM_VARIABLE,  1, "Variable") \
    X(SYM_KONSTANTE, 2, "Konstante") \
    X(SYM_ROUTINE,   3, "Routine") \
    X(SYM_DATENTYP,  4, "Datentyp") \
    X(SYM_MODUL,     5, "Modul") \
    X(SYM_BIBLIOTHEK, 6, "Bibliothek")

enum SEM_symbol_art_e
{
#define X(N, W, ...) N = W,
    Symbol_Art_Liste
#undef X
};

#define Symbol_Status_Liste \
    X(SYM_UNBEHANDELT,   0, "Unbehandelt") \
    X(SYM_IN_BEHANDLUNG, 1, "In Behandlung") \
    X(SYM_BEHANDELT,     2, "Behandelt")

enum SEM_symbol_status_e
{
#define X(N, W, ...) N = W,
    Symbol_Status_Liste
#undef X
};

struct SEM_symbol_t
{
    enum SEM_symbol_art_e art;
    enum SEM_symbol_status_e status;
    BIS_text_t name;
    struct SEM_datentyp_t* datentyp;
    SEM_zone_t* zone;
    SPF_spanne_t spanne;
    struct SYN_knoten_t* knoten; // zugehoerige AST-Deklaration (fuer On-Demand-Aufloesung)
    w32 hat_konst_wert;
    g64 konst_ganz_wert;
    w32 ist_parameter;
    w32 ist_umgebung;
    w32 ist_lokal; // `#lokal`: nur in seinem Modul sichtbar (semantik_lokal.c)
    w32 ist_lokal_eingebunden; // dazu: durch ein `#import` hierher gekommen, ist also anderswo sichtbar
    g32 format_rolle; // 1 = Formattext-Parameter, 2 = zugehörige Werte (`..*dyn Formatierbar`)
    w32 ist_mit_alias;              // durch »mit« sichtbar gemacht, wird nicht weitergereicht
    w32 ist_mit_fall;               // dazu: Fall einer `variante` aus `mit Farbe.`
    w32 ist_implizit;               // ohne Deklaration im Quelltext (`es` einer `für`-Schleife)
    w32 ist_laufelement;            // Element eines Feldes oder einer Sicht in einer `für`-Schleife
    w32 zeigt_unveränderlich;       // versteckter Zeiger eines »mit« auf einen unveränderlichen Wert
    struct SYN_knoten_t* mit_basis; // != NULL: Bezeichner steht für `mit_basis/name`
    w32 ist_platzhalter; // Wertparameter bei der Definitionsprüfung: der Wert ist nur angenommen
    struct SYN_knoten_t* konst_ausdruck; // `Name || …`: der ausgewertete Wert als »#!«-Knoten
    // Überladung: Routinen gleichen Namens im selben Bereich bilden eine Kette ab dem Symbol im Bereich
    // (`überladung_nächste`); nur dieses ist im Namensindex eingetragen, die übrigen nur über die Kette erreichbar.
    struct SEM_symbol_t* überladung_nächste;
    w32 ist_überladen; // es gibt mehrere dieses Namens; der IR-Name einer freien Routine trägt die Parametertypen
    struct SEM_impl_eintrag_t* methoden_impl; // Methode mit eigenen `?`-Parametern: ihr `impl` (`Ego` der Ausprägung)
};

// Das erste Glied einer Überladungskette, das nicht durch ein `#import` in die Zone kam: importierte stehen vor den
// eigenen. NULL, wenn das Modul den Namen nur importiert
SEM_symbol_t* spf_sem_symbol_eigenes(SEM_symbol_t* symbol);
SEM_symbol_t* sem_symbol_ungültig(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 art);
SEM_symbol_t  sem_symbol_datentyp(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 art, g32 status, BIS_text_t name, struct SEM_datentyp_t* datentyp);
SEM_symbol_t* sem_symbol_zone(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 art, g32 status, BIS_text_t name, SEM_zone_t* zone);

#endif
