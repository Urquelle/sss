#ifndef __SPF_DATENTYP_H__
#define __SPF_DATENTYP_H__

#include "bis/definitionen.h"
#include "bis/feld.h"
#include "bis/text.h"
#include "spf/asb.h"
#include "spf/operand.h"

typedef enum   SPF_sem_datentyp_status_e         SPF_sem_datentyp_status_e;
typedef enum   SPF_sem_datentyp_art_e            SPF_sem_datentyp_art_e;
typedef enum   SPF_sem_datentyp_kompatibilität_e SPF_sem_datentyp_kompatibilität_e;
typedef enum   SPF_sem_datentyp_merkmale_e       SPF_sem_datentyp_merkmale_e;
typedef struct SPF_sem_datentyp_t                SPF_sem_datentyp_t;
typedef struct SPF_sem_datentyp_schablone_eigenschaft_t SPF_sem_datentyp_schablone_eigenschaft_t;
typedef struct SPF_sem_datentyp_option_eigenschaft_t SPF_sem_datentyp_option_eigenschaft_t;

struct SPF_semantik_t;

#define Datentyp_Status_Liste \
    X(SPF_DATENTYP_STATUS_UNBEHANDELT,       1, "Unbehandelt") \
    X(SPF_DATENTYP_STATUS_IN_BEHANDLUNG,     2, "In Behandlung") \
    X(SPF_DATENTYP_STATUS_BEHANDELT,         3, "Behandelt")
enum SPF_sem_datentyp_status_e
{
#define X(N, W, ...) N = W,
    Datentyp_Status_Liste
#undef X
};

#define Datentyp_Art_Liste \
    X(SPF_DATENTYP_ART_UNGÜLTIG,           0, "Ungültig") \
    X(SPF_DATENTYP_ART_GANZE_ZAHL,         1, "Ganze Zahl") \
    X(SPF_DATENTYP_ART_DEZIMAL_ZAHL,       2, "Dezimal Zahl") \
    X(SPF_DATENTYP_ART_TEXT,               3, "Text") \
    X(SPF_DATENTYP_ART_ZEIGER,             4, "Zeiger") \
    X(SPF_DATENTYP_ART_SCHABLONE,          5, "Schablone") \
    X(SPF_DATENTYP_ART_ROUTINE,            6, "Routine") \
    X(SPF_DATENTYP_ART_BOOL,               7, "Wahrheitswert") \
    X(SPF_DATENTYP_ART_AUFZÄHLUNG,         8, "Aufzählung") \
    X(SPF_DATENTYP_ART_FELD,               9, "Feld") \
    X(SPF_DATENTYP_ART_NIHIL,             10, "Nihil") \
    X(SPF_DATENTYP_ART_OPTION,            11, "Option")
enum SPF_sem_datentyp_art_e
{
#define X(N, W, ...) N = W,
    Datentyp_Art_Liste
#undef X
};

#define Kompatibilität_Liste \
    X(SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL,         0, "Inkompatibel") \
    X(SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL,           1, "Kompatibel") \
    X(SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL_IMPLIZIT,  2, "Implizit") \
    X(SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL_MIT_DATENVERLUST, 3, "Kompatibel mit Datenverlust")
enum SPF_sem_datentyp_kompatibilität_e
{
#define X(N, W, ...) N = W,
    Kompatibilität_Liste
#undef X
};

enum SPF_sem_datentyp_merkmale_e
{
    SPF_DATENTYP_MERKMAL_0            = 0,
    SPF_DATENTYP_MERKMAL_ARITHMETISCH = 1,
};

struct SPF_sem_datentyp_t
{
    SPF_sem_datentyp_art_e art;
    SPF_sem_datentyp_status_e status;
    g32 merkmale;
    struct SPF_sem_symbol_t* symbol;
    struct SPF_syn_knoten_t* deklaration;
    g64 größe;
    w32 ist_abgeschlossen;

    union
    {
        struct
        {
            SPF_sem_datentyp_t* basis;
            SPF_sem_datentyp_t* index;
        } feld;

        struct
        {
            SPF_sem_datentyp_t* basis;
        } zeiger;

        struct
        {
            BIS_Feld(SPF_sem_datentyp_schablone_eigenschaft_t*) eigenschaften;
        } schablone;

        struct
        {
            BIS_Feld(SPF_sem_datentyp_schablone_eigenschaft_t*) eigenschaften;
        } anon;

        struct
        {
            BIS_Feld(SPF_sem_datentyp_t*) parameter;
            SPF_sem_datentyp_t*           rückgabe;
        } routine;

        struct
        {
            SPF_sem_datentyp_t* basis;
            BIS_Feld(SPF_sem_datentyp_option_eigenschaft_t*) eigenschaften;
        } option;
    };
};

struct SPF_sem_datentyp_schablone_eigenschaft_t
{
    SPF_sem_datentyp_t* datentyp;
    g64 versatz;
    BIS_text_t name;
};

struct SPF_sem_datentyp_option_eigenschaft_t
{
    SPF_sem_datentyp_t* datentyp;
    SPF_sem_operand_t* operand;
    BIS_text_t name;
};

SPF_sem_datentyp_t* spf_sem_datentyp(BIS_speicher_t* speicher, g32 art, g64 größe, w32 ist_abgeschlossen, g32 merkmale);
SPF_sem_datentyp_t* spf_sem_datentyp_routine(BIS_speicher_t* speicher, BIS_Feld(SPF_sem_datentyp_t*) parameter, SPF_sem_datentyp_t* rückgabe, SPF_syn_knoten_t* deklaration);
SPF_sem_datentyp_t* spf_sem_datentyp_option(BIS_speicher_t* speicher, SPF_sem_datentyp_t* basis, SPF_syn_knoten_t* deklaration);
SPF_sem_datentyp_t* spf_sem_datentyp_feld(BIS_speicher_t* speicher, SPF_sem_datentyp_t* basis, SPF_sem_datentyp_t* index);
SPF_sem_datentyp_t* spf_sem_datentyp_zeiger(BIS_speicher_t* speicher, SPF_sem_datentyp_t* basis);
SPF_sem_datentyp_t* spf_sem_datentyp_schablone(BIS_speicher_t *speicher, SPF_syn_knoten_t* deklaration);
SPF_sem_datentyp_t* spf_sem_datentyp_ungültig(BIS_speicher_t* speicher, SPF_syn_spezifizierung_t* spezifizierung);

w32 spf_sem_datentyp_schablone_eigenschaft_hinzufügen(BIS_speicher_t* speicher, SPF_sem_datentyp_t* datentyp, g64 versatz, BIS_text_t name);
w32 spf_sem_datentyp_ist_arithmetisch(SPF_sem_datentyp_t *datentyp);
SPF_sem_datentyp_kompatibilität_e spf_sem_datentypen_kompatibel(SPF_sem_datentyp_t *ziel, SPF_sem_datentyp_t *quelle, w32 implizit);
SPF_sem_datentyp_schablone_eigenschaft_t* spf_sem_datentyp_schablone_eigenschaft(BIS_speicher_t* speicher, SPF_sem_datentyp_t* datentyp, g64 versatz, BIS_text_t name);
SPF_sem_datentyp_option_eigenschaft_t* spf_sem_datentyp_option_eigenschaft(BIS_speicher_t* speicher, SPF_sem_datentyp_t* datentyp, SPF_sem_operand_t* operand, BIS_text_t name);
w32 spf_sem_datentyp_option_eigenschaft_hinzufügen(BIS_speicher_t* speicher, SPF_sem_datentyp_t* option, SPF_sem_datentyp_t* datentyp, SPF_sem_operand_t* operand, BIS_text_t name);

SPF_sem_datentyp_t* Datentyp_N8;
SPF_sem_datentyp_t* Datentyp_N16;
SPF_sem_datentyp_t* Datentyp_N32;
SPF_sem_datentyp_t* Datentyp_N64;
SPF_sem_datentyp_t* Datentyp_N128;

SPF_sem_datentyp_t* Datentyp_G8;
SPF_sem_datentyp_t* Datentyp_G16;
SPF_sem_datentyp_t* Datentyp_G32;
SPF_sem_datentyp_t* Datentyp_G64;
SPF_sem_datentyp_t* Datentyp_G128;

SPF_sem_datentyp_t* Datentyp_D32;
SPF_sem_datentyp_t* Datentyp_D64;

SPF_sem_datentyp_t* Datentyp_Text;
SPF_sem_datentyp_t* Datentyp_Bool;
SPF_sem_datentyp_t* Datentyp_Nihil;

#endif

