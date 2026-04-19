#include "spf/operand.h"

SPF_sem_operand_t*
spf_sem_operand_ungültig(BIS_speicher_t* speicher)
{
    SPF_sem_operand_t* erg = speicher->Anfordern(speicher, sizeof(SPF_sem_operand_t));

    erg->datentyp = NULL;
    erg->merkmale = 0;
    erg->symbol   = NULL;
    erg->wert     = NULL;

    return erg;
}

SPF_sem_operand_t*
spf_sem_operand_mit_datentyp(BIS_speicher_t* speicher, struct SPF_sem_datentyp_t* datentyp, g32 merkmale)
{
    SPF_sem_operand_t* erg = speicher->Anfordern(speicher, sizeof(SPF_sem_operand_t));

    erg->datentyp = datentyp;
    erg->merkmale = merkmale;
    erg->symbol   = NULL;
    erg->wert     = NULL;

    return erg;
}

SPF_sem_operand_t*
spf_sem_operand_mit_symbol(BIS_speicher_t* speicher, SPF_sem_symbol_t* symbol, g32 merkmale)
{
    SPF_sem_operand_t* erg = speicher->Anfordern(speicher, sizeof(SPF_sem_operand_t));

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

