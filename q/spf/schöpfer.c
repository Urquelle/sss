#include "spf/schöpfer.h"

SPF_schöpfer_t
spf_schöpfer(BIS_speicher_t* pspeicher, BIS_speicher_t* fspeicher, BIS_betriebisystem_t bs)
{
    SPF_schöpfer_t erg = {
        .pspeicher = pspeicher,
        .fspeicher = fspeicher,
        .bs = bs,
        .empfänger = {},
        .anzahl_empfänger = 0
    };

    return erg;
}

n32
spf_ereignis_empfänger_abo(BIS_speicher_t* speicher, SPF_schöpfer_t* schöpfer, SPF_ereignis_empfänger_t* empfänger)
{
    n32 erg = bis_kette_anzahl_elemente(schöpfer->empfänger);
    bis_kette_element_hinzufügen(&schöpfer->empfänger, empfänger);
    return erg;
}

w32
spf_ereignis_empfänger_abmelden(SPF_schöpfer_t* schöpfer, n32 id)
{
    return 0;
}
