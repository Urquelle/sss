#include "spf/operand.h"

SEM_operand_t*
sem_operand_ungültig(BIS_speicher_t* speicher)
{
    SEM_operand_t* erg = speicher->Anfordern(speicher, sizeof(SEM_operand_t));

    erg->datentyp = NULL;
    erg->merkmale = 0;
    erg->symbol   = NULL;
    erg->wert     = NULL;

    return erg;
}

SEM_operand_t*
sem_operand_mit_datentyp(BIS_speicher_t* speicher, struct SEM_datentyp_t* datentyp, g32 merkmale)
{
    SEM_operand_t* erg = speicher->Anfordern(speicher, sizeof(SEM_operand_t));

    erg->datentyp = datentyp;
    erg->merkmale = merkmale;
    erg->symbol   = NULL;
    erg->wert     = NULL;

    return erg;
}

SEM_operand_t*
sem_operand_mit_symbol(BIS_speicher_t* speicher, SEM_symbol_t* symbol, g32 merkmale)
{
    SEM_operand_t* erg = speicher->Anfordern(speicher, sizeof(SEM_operand_t));

    erg->datentyp = NULL;
    erg->merkmale = merkmale;
    erg->symbol   = symbol;
    erg->wert     = NULL;

    if (symbol != NULL)
    {
        erg->datentyp = symbol->datentyp;
    }

    return erg;
}

