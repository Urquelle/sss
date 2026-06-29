#ifndef __SPF_DATENTYP_H__
#define __SPF_DATENTYP_H__

#include "bis/definitionen.h"
#include "bis/feld.h"
#include "bis/text.h"
#include "spf/asb.h"
#include "spf/operand.h"

#define Datentyp_Gültig(D) ((D) != NULL && (D)->art != SPF_DATENTYP_ART_UNGÜLTIG)

typedef enum SEM_datentyp_status_e SEM_datentyp_status_e;
typedef enum SEM_datentyp_art_e SEM_datentyp_art_e;
typedef enum SEM_datentyp_kompatibilität_e SEM_datentyp_kompatibilität_e;
typedef enum SEM_datentyp_merkmale_e SEM_datentyp_merkmale_e;
typedef struct SEM_datentyp_t SEM_datentyp_t;
typedef struct SEM_datentyp_schablone_eigenschaft_t
SEM_datentyp_schablone_eigenschaft_t;
typedef struct SEM_datentyp_option_eigenschaft_t
SEM_datentyp_option_eigenschaft_t;

struct SEM_t;

#define Datentyp_Status_Liste                                                  \
    X(SPF_DATENTYP_STATUS_UNBEHANDELT, 1, "Unbehandelt")                         \
X(SPF_DATENTYP_STATUS_IN_BEHANDLUNG, 2, "In Behandlung")                     \
X(SPF_DATENTYP_STATUS_BEHANDELT, 3, "Behandelt")
enum SEM_datentyp_status_e {
#define X(N, W, ...) N = W,
    Datentyp_Status_Liste
#undef X
};

#define Datentyp_Art_Liste                                                     \
    X(SPF_DATENTYP_ART_UNGÜLTIG, 0, "Ungültig")                                  \
    X(SPF_DATENTYP_ART_GANZE_ZAHL, 1, "Ganze Zahl")                              \
    X(SPF_DATENTYP_ART_DEZIMAL_ZAHL, 2, "Dezimal Zahl")                          \
    X(SPF_DATENTYP_ART_TEXT, 3, "Text")                                          \
    X(SPF_DATENTYP_ART_ZEIGER, 4, "Zeiger")                                      \
    X(SPF_DATENTYP_ART_SCHABLONE, 5, "Schablone")                                \
    X(SPF_DATENTYP_ART_ROUTINE, 6, "Routine")                                    \
    X(SPF_DATENTYP_ART_BOOL, 7, "Wahrheitswert")                                 \
    X(SPF_DATENTYP_ART_AUFZÄHLUNG, 8, "Aufzählung")                              \
    X(SPF_DATENTYP_ART_FELD, 9, "Feld")                                          \
    X(SPF_DATENTYP_ART_EINHEIT, 10, "Einheit")                                       \
    X(SPF_DATENTYP_ART_OPTION, 11, "Option")
enum SEM_datentyp_art_e {
#define X(N, W, ...) N = W,
    Datentyp_Art_Liste
#undef X
};

#define Kompatibilität_Liste                                                   \
    X(SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL, 0, "Inkompatibel")               \
    X(SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL, 1, "Kompatibel")                   \
    X(SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL_IMPLIZIT, 2, "Implizit")            \
    X(SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL_MIT_DATENVERLUST, 3,                \
            "Kompatibel mit Datenverlust")
enum SEM_datentyp_kompatibilität_e {
#define X(N, W, ...) N = W,
    Kompatibilität_Liste
#undef X
};

enum SEM_datentyp_merkmale_e {
    SPF_DATENTYP_MERKMAL_0 = 0,
    SPF_DATENTYP_MERKMAL_ARITHMETISCH = 1,
    SPF_DATENTYP_MERKMAL_ANONYM = 2,
};

struct SEM_datentyp_t
{
    SEM_datentyp_art_e art;
    SEM_datentyp_status_e status;
    g32 merkmale;
    struct SEM_symbol_t* symbol;
    struct SYN_knoten_t* deklaration;
    g64 größe;
    w32 ist_abgeschlossen;

    union {
        struct {
            SEM_datentyp_t* basis;
            SEM_datentyp_t* index;
        } feld;

        struct {
            SEM_datentyp_t* basis;
        } zeiger;

        struct {
            BIS_Feld(SEM_datentyp_schablone_eigenschaft_t *) eigenschaften;
        } schablone;

        struct {
            BIS_Feld(SEM_datentyp_schablone_eigenschaft_t *) eigenschaften;
        } anon;

        struct {
            BIS_Feld(SEM_datentyp_t *) parameter;
            SEM_datentyp_t* rückgabe;
        } routine;

        struct {
            SEM_datentyp_t* basis;
            BIS_Feld(SEM_datentyp_option_eigenschaft_t *) eigenschaften;
        } option;
    };
};

struct SEM_datentyp_schablone_eigenschaft_t
{
    SEM_datentyp_t* datentyp;
    g64 versatz;
    BIS_text_t name;
};

struct SEM_datentyp_option_eigenschaft_t
{
    SEM_datentyp_t* datentyp;
    SPF_sem_operand_t* operand;
    BIS_text_t name;
};

SEM_datentyp_t* spf_sem_datentyp(BIS_speicher_t* speicher, g32 art, g64 größe, w32 ist_abgeschlossen, g32 merkmale);
SEM_datentyp_t* spf_sem_datentyp_routine(BIS_speicher_t* speicher, BIS_Feld(SEM_datentyp_t *) parameter, SEM_datentyp_t* rückgabe, SYN_knoten_t* deklaration);
SEM_datentyp_t* spf_sem_datentyp_option(BIS_speicher_t* speicher, SEM_datentyp_t* basis, SYN_knoten_t* deklaration);
SEM_datentyp_t* spf_sem_datentyp_feld(BIS_speicher_t* speicher, SEM_datentyp_t* basis, SEM_datentyp_t* index);
SEM_datentyp_t* spf_sem_datentyp_zeiger(BIS_speicher_t* speicher, SEM_datentyp_t* basis);
SEM_datentyp_t* spf_sem_datentyp_schablone(BIS_speicher_t* speicher, SYN_knoten_t* deklaration);
SEM_datentyp_t* spf_sem_datentyp_ungültig(BIS_speicher_t* speicher, SYN_spezifizierung_t* spezifizierung);

w32 spf_sem_datentyp_schablone_eigenschaft_hinzufügen(BIS_speicher_t* speicher, SEM_datentyp_t* schablone, SEM_datentyp_t* datentyp, g64 versatz, BIS_text_t name);
w32 spf_sem_datentyp_ist_arithmetisch(SEM_datentyp_t* datentyp);
SEM_datentyp_kompatibilität_e spf_sem_datentypen_kompatibel(SEM_datentyp_t* ziel, SEM_datentyp_t* quelle, w32 implizit);
SEM_datentyp_schablone_eigenschaft_t* spf_sem_datentyp_schablone_eigenschaft(BIS_speicher_t* speicher, SEM_datentyp_t* datentyp, g64 versatz, BIS_text_t name);
SEM_datentyp_option_eigenschaft_t* spf_sem_datentyp_option_eigenschaft(BIS_speicher_t* speicher, SEM_datentyp_t* datentyp, SPF_sem_operand_t* operand, BIS_text_t name);
w32 spf_sem_datentyp_option_eigenschaft_hinzufügen(BIS_speicher_t* speicher, SEM_datentyp_t* option, SEM_datentyp_t* datentyp, SPF_sem_operand_t* operand, BIS_text_t name);

SEM_datentyp_t* Datentyp_N8;
SEM_datentyp_t* Datentyp_N16;
SEM_datentyp_t* Datentyp_N32;
SEM_datentyp_t* Datentyp_N64;
SEM_datentyp_t* Datentyp_N128;

SEM_datentyp_t* Datentyp_G8;
SEM_datentyp_t* Datentyp_G16;
SEM_datentyp_t* Datentyp_G32;
SEM_datentyp_t* Datentyp_G64;
SEM_datentyp_t* Datentyp_G128;

SEM_datentyp_t* Datentyp_D32;
SEM_datentyp_t* Datentyp_D64;

SEM_datentyp_t* Datentyp_Text;
SEM_datentyp_t* Datentyp_Bool;
SEM_datentyp_t* Datentyp_Einheit;

#endif
