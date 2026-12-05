#include "spf/schöpfer.h"

SPF_schöpfer_t
spf_schöpfer(BIS_speicher_t* pspeicher, BIS_speicher_t* fspeicher, BIS_betriebssystem_t bs)
{
    BIS_intern_t* intern = bis_intern_erstellen(pspeicher);
    bis_intern_init(pspeicher, intern, 256);

    SPF_modul_speicher_t* module = spf_modul_speicher_erstellen(pspeicher);
    spf_modul_speicher_init(pspeicher, module);

    SPF_schöpfer_t erg = {
        .pspeicher = pspeicher,
        .fspeicher = fspeicher,
        .bs = bs,
        .empfänger = {0},
        .intern = intern,
        .module = module,
        .nächste_glied_id = 0,
        .nächste_knoten_id = 0,
    };

    return erg;
}

n32
spf_ereignis_empfänger_abo(BIS_speicher_t* speicher, SPF_schöpfer_t* schöpfer, SPF_ereignis_empfänger_t* empfänger)
{
    if (schöpfer == NULL || empfänger == NULL)
    {
        return 0;
    }

    n32 erg = bis_kette_anzahl_elemente(schöpfer->empfänger);
    bis_kette_element_hinzufügen(speicher, &schöpfer->empfänger, empfänger);
    return erg;
}

w32
spf_ereignis_empfänger_abmelden(SPF_schöpfer_t* schöpfer, n32 id)
{
    if (schöpfer == NULL)
    {
        return false;
    }

    BIS_kette_eintrag_t* element = schöpfer->empfänger.stamm;
    n32 index = 0;
    while (element != NULL)
    {
        if (index == id)
        {
            if (element->vorgänger != NULL)
            {
                element->vorgänger->nachfolger = element->nachfolger;
            }
            else
            {
                schöpfer->empfänger.stamm = element->nachfolger;
            }

            if (element->nachfolger != NULL)
            {
                element->nachfolger->vorgänger = element->vorgänger;
            }
            else
            {
                schöpfer->empfänger.ende = element->vorgänger;
            }

            if (schöpfer->empfänger.anzahl_elemente > 0)
            {
                schöpfer->empfänger.anzahl_elemente -= 1;
            }
            return true;
        }
        element = element->nachfolger;
        index += 1;
    }

    return false;
}

void
spf_schöpfer_lexen_begonnen(SPF_schöpfer_t* schöpfer, BIS_text_t quelle)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_lex_analyse_begonnen(schöpfer->fspeicher, quelle);
    spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

void
spf_schöpfer_lexen_beendet(SPF_schöpfer_t* schöpfer, BIS_text_t quelle)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_lex_analyse_beendet(schöpfer->fspeicher, quelle);
    spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

void
spf_schöpfer_syntax_analyse_begonnen(SPF_schöpfer_t* schöpfer, BIS_text_t quelle)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_syntax_analyse_begonnen(schöpfer->fspeicher, quelle);
    spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

void
spf_schöpfer_syntax_analyse_beendet(SPF_schöpfer_t* schöpfer, BIS_text_t quelle)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_syntax_analyse_beendet(schöpfer->fspeicher, quelle);
    spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

void
spf_schöpfer_glied_erstellt(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, SPF_glied_t* glied)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_glied_erstellt(schöpfer->fspeicher, quelle, glied);
    spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

void
spf_schöpfer_syntax_knoten_erstellt(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, SYN_knoten_t* knoten)
{
    if (schöpfer == NULL || schöpfer->empfänger.stamm == NULL)
    {
        return;
    }
    SPF_ereignis_t* ereignis = spf_ereignis_syntax_knoten_erstellt(schöpfer->fspeicher, quelle, knoten);
    spf_schöpfer_alle_benachrichtigen(schöpfer, ereignis);
}

void
spf_schöpfer_alle_benachrichtigen(SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ereignis)
{
    if (schöpfer == NULL || ereignis == NULL)
    {
        return;
    }

    BIS_kette_eintrag_t* element = schöpfer->empfänger.stamm;

    while (element != NULL)
    {
        SPF_ereignis_empfänger_t* empfänger = element->daten;
        if (empfänger != NULL && empfänger->EreignisVerarbeiten != NULL)
        {
            empfänger->EreignisVerarbeiten(schöpfer->pspeicher, ereignis);
        }

        element = element->nachfolger;
    }
}
