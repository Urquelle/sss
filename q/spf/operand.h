#ifndef __SPF_OPERAND_H__
#define __SPF_OPERAND_H__

#include "bis/wert.h"
#include "spf/symbol.h"

typedef struct SEM_operand_t SEM_operand_t;

struct SEM_datentyp_t;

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

struct SEM_operand_t
{
    struct SEM_datentyp_t* datentyp;
    struct SEM_symbol_t* symbol;
    g32 merkmale;
    BIS_wert_t* wert;
};

SEM_operand_t* sem_operand_ungültig(BIS_speicher_t* speicher);
SEM_operand_t* sem_operand_mit_datentyp(BIS_speicher_t* speicher, struct SEM_datentyp_t* datentyp, g32 merkmale);
SEM_operand_t* sem_operand_mit_symbol(BIS_speicher_t* speicher, SEM_symbol_t* symbol, g32 merkmale);
w32 sem_operand_merkmal_gesetzt(SEM_operand_t* operand, g32 merkmal);

#endif

