#include "spf/schöpfer.h"

SPF_schöpfer_t
spf_schöpfer(BIS_speicher_t* pspeicher, BIS_speicher_t* fspeicher, BIS_betriebisystem_t bs)
{
    SPF_schöpfer_t erg = {
        .pspeicher = pspeicher,
        .fspeicher = fspeicher,
        .bs = bs,
        .empfänger = {},
    };

    return erg;
}

n32
spf_ereignis_empfänger_abo(BIS_speicher_t* speicher, SPF_schöpfer_t* schöpfer, SPF_ereignis_empfänger_t* empfänger)
{
    n32 erg = bis_kette_anzahl_elemente(schöpfer->empfänger);
    bis_kette_element_hinzufügen(speicher, &schöpfer->empfänger, empfänger);
    return erg;
}

w32
spf_ereignis_empfänger_abmelden(SPF_schöpfer_t* schöpfer, n32 id)
{
    return 0;
}

void
spf_schöpfer_lexen_begonnen(SPF_schöpfer_t* schöpfer, BIS_text_t quelle)
{
    SPF_ereignis_t* ereignis = spf_ereignis_lex_analyse_begonnen(schöpfer->pspeicher, quelle);
    spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

void
spf_schöpfer_lexen_beendet(SPF_schöpfer_t* schöpfer, BIS_text_t quelle)
{
    SPF_ereignis_t* ereignis = spf_ereignis_lex_analyse_beendet(schöpfer->pspeicher, quelle);
    spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

void
spf_schöpfer_syntax_analyse_begonnen(SPF_schöpfer_t* schöpfer, BIS_text_t quelle)
{
    SPF_ereignis_t* ereignis = spf_ereignis_syntax_analyse_begonnen(schöpfer->pspeicher, quelle);
    spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

void
spf_schöpfer_syntax_analyse_beendet(SPF_schöpfer_t* schöpfer, BIS_text_t quelle)
{
    SPF_ereignis_t* ereignis = spf_ereignis_syntax_analyse_beendet(schöpfer->pspeicher, quelle);
    spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

void
spf_schöpfer_glied_erstellt(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, SPF_glied_t* glied)
{
    SPF_ereignis_t* ereignis = spf_ereignis_glied_erstellt(schöpfer->pspeicher, quelle, glied);
    spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

void
spf_schöpfer_syntax_knoten_erstellt(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, SPF_syn_knoten_t* knoten)
{
    SPF_ereignis_t* ereignis = spf_ereignis_syntax_knoten_erstellt(schöpfer->pspeicher, quelle, knoten);
    spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

void
spf_schöpfer_alle_benachrichtigen(SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ereignis)
{
    BIS_kette_eintrag_t* element = schöpfer->empfänger.stamm;

    while (element)
    {
        SPF_ereignis_empfänger_t* empfänger = element->daten;
        if (empfänger->EreignisVerarbeiten)
        {
            empfänger->EreignisVerarbeiten(schöpfer->pspeicher, ereignis);
        }
        else
        {
            // benachrichtigen, dass fn nicht gesetzt ist
        }

        element = element->nachfolger;
    }
}
