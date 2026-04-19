#ifndef __SPF_OPERAND_H__
#define __SPF_OPERAND_H__

#include "bis/wert.h"
#include "spf/symbol.h"

typedef enum   SPF_sem_operand_merkmal_e  SPF_sem_operand_merkmal_e;
typedef struct SPF_sem_operand_t          SPF_sem_operand_t;

struct SPF_sem_datentyp_t;

#define Operand_Merkmal_Liste \
    X(SPF_SEM_OPERAND_MERKMAL_0,            0, "Keins") \
    X(SPF_SEM_OPERAND_MERKMAL_LITERAL,      1, "Literal") \
    X(SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH, 2, "Arithmetisch")
enum SPF_sem_operand_merkmal_e
{
#define X(N, W, ...) N = W,
    Operand_Merkmal_Liste
#undef X
};

struct SPF_sem_operand_t
{
    struct SPF_sem_datentyp_t* datentyp;
    struct SPF_sem_symbol_t* symbol;
    g32 merkmale;
    BIS_wert_t* wert;
};

SPF_sem_operand_t* spf_sem_operand_ungültig(BIS_speicher_t* speicher);
SPF_sem_operand_t* spf_sem_operand_mit_datentyp(BIS_speicher_t* speicher, struct SPF_sem_datentyp_t* datentyp, g32 merkmale);
SPF_sem_operand_t* spf_sem_operand_mit_symbol(BIS_speicher_t* speicher, SPF_sem_symbol_t* symbol, g32 merkmale);
w32 spf_sem_operand_merkmal_gesetzt(SPF_sem_operand_t* operand, g32 merkmal);

#endif

