#ifndef __SPF_SYMBOL_H__
#define __SPF_SYMBOL_H__

#include "bis/text.h"
#include "spf/spanne.h"
#include "spf/zone.h"

typedef enum SPF_sem_symbol_art_e    SPF_sem_symbol_art_e;
typedef enum SPF_sem_symbol_status_e SPF_sem_symbol_status_e;
typedef struct SPF_sem_symbol_t      SPF_sem_symbol_t;

struct SPF_sem_datentyp_t;
struct SPF_sem_deklaration_t;

#define Symbol_Art_Liste \
    X(SPF_SYM_VARIABLE,  1, "Variable") \
    X(SPF_SYM_ROUTINE,   2, "Routine") \
    X(SPF_SYM_DATENTYP,  3, "Datentyp") \
    X(SPF_SYM_MODUL,     4, "Modul")

enum SPF_sem_symbol_art_e
{
#define X(N, W, ...) N = W,
    Symbol_Art_Liste
#undef X
};

#define Symbol_Status_Liste \
    X(SPF_SYM_UNBEHANDELT,   0, "Unbehandelt") \
    X(SPF_SYM_IN_BEHANDLUNG, 1, "In Behandlung") \
    X(SPF_SYM_BEHANDELT,     2, "Behandelt")

enum SPF_sem_symbol_status_e
{
#define X(N, W, ...) N = W,
    Symbol_Status_Liste
#undef X
};

struct SPF_sem_symbol_t
{
    SPF_sem_symbol_art_e art;
    SPF_sem_symbol_status_e status;
    BIS_text_t name;
    struct SPF_sem_datentyp_t* datentyp;
    SPF_sem_zone_t* zone;
    SPF_spanne_t spanne;
    struct SPF_sem_deklaration_t* deklaration;
};

SPF_sem_symbol_t* spf_sem_symbol_datentyp(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 art, g32 status, BIS_text_t name, struct SPF_sem_datentyp_t* datentyp);
SPF_sem_symbol_t * spf_sem_symbol_zone(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 art, g32 status, BIS_text_t name, SPF_sem_zone_t* zone);

#endif

