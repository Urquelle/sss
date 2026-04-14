#include "spf/transformator.h"

SPF_transformator_t*
spf_transformator(BIS_speicher_t* speicher, BIS_Feld(SPF_sem_anweisung_t*) anweisungen)
{
    SPF_transformator_t* erg = speicher->Anfordern(speicher, sizeof(SPF_transformator_t*));

    erg->sem_anweisungen = anweisungen;

    return erg;
}
