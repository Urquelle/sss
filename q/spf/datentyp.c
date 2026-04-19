#include "spf/datentyp.h"
#include "bis/feld.h"
#include "spf/symbol.h"
#include "spf/zone.h"

#include <assert.h>

SPF_sem_datentyp_t*
spf_sem_datentyp(BIS_speicher_t *speicher, g32 art, g64 größe, w32 ist_abgeschlossen, g32 merkmale)
{
    SPF_sem_datentyp_t* erg = speicher->Anfordern(speicher, sizeof(SPF_sem_datentyp_t));

    erg->art = art;
    erg->größe = größe;
    erg->ist_abgeschlossen = ist_abgeschlossen;
    erg->merkmale = merkmale;

    erg->symbol = NULL;
    erg->deklaration = NULL;

    return erg;
}

SPF_sem_datentyp_t*
spf_sem_datentyp_feld(BIS_speicher_t *speicher, SPF_sem_datentyp_t *basis, SPF_sem_datentyp_t *index)
{
    SPF_sem_datentyp_t* erg = spf_sem_datentyp(speicher, SPF_DATENTYP_ART_FELD, 8, false, SPF_DATENTYP_MERKMAL_0);

    erg->feld.basis = basis;
    erg->feld.index = index;

    return erg;
}

SPF_sem_datentyp_t*
spf_sem_datentyp_zeiger(BIS_speicher_t *speicher, SPF_sem_datentyp_t *basis)
{
    SPF_sem_datentyp_t* erg = spf_sem_datentyp(speicher, SPF_DATENTYP_ART_ZEIGER, 8, false, SPF_DATENTYP_MERKMAL_0);

    erg->zeiger.basis = basis;

    return erg;
}

SPF_sem_datentyp_t*
spf_sem_datentyp_schablone(BIS_speicher_t *speicher, SPF_syn_knoten_t *deklaration)
{
    SPF_sem_datentyp_t* erg = spf_sem_datentyp(speicher, SPF_DATENTYP_ART_SCHABLONE, 0, false, SPF_DATENTYP_MERKMAL_0);

    erg->deklaration = deklaration;
    erg->schablone.eigenschaften = bis_feld_zgr(speicher, sizeof(SPF_sem_datentyp_schablone_eigenschaft_t));

    return erg;
}

SPF_sem_datentyp_t*
spf_sem_datentyp_routine(BIS_speicher_t* speicher, BIS_Feld(SPF_sem_datentyp_t*) parameter,
    SPF_sem_datentyp_t* rückgabe, SPF_syn_knoten_t* deklaration)
{
    SPF_sem_datentyp_t* erg = spf_sem_datentyp(speicher, SPF_DATENTYP_ART_ROUTINE, 8, false, SPF_DATENTYP_MERKMAL_0);

    erg->deklaration = deklaration;
    erg->routine.parameter = parameter;
    erg->routine.rückgabe = rückgabe;

    return erg;
}

SPF_sem_datentyp_t*
spf_sem_datentyp_option(BIS_speicher_t* speicher, SPF_sem_datentyp_t *basis, SPF_syn_knoten_t* deklaration)
{
    SPF_sem_datentyp_t* erg = spf_sem_datentyp(speicher, SPF_DATENTYP_ART_OPTION, 8, false, SPF_DATENTYP_MERKMAL_0);

    erg->deklaration = deklaration;
    erg->option.basis = basis;

    return erg;
}

SPF_sem_datentyp_t*
spf_sem_datentyp_ungültig(BIS_speicher_t* speicher, SPF_syn_spezifizierung_t* spezifizierung)
{
    SPF_sem_datentyp_t* erg = spf_sem_datentyp(speicher, SPF_DATENTYP_ART_UNGÜLTIG, 0, false, SPF_DATENTYP_MERKMAL_0);
    return erg;
}

w32
spf_sem_datentyp_ist_arithmetisch(SPF_sem_datentyp_t *datentyp)
{
    w32 erg = (datentyp->merkmale & SPF_DATENTYP_MERKMAL_ARITHMETISCH) == SPF_DATENTYP_MERKMAL_ARITHMETISCH;

    return erg;
}

void
spf_sem_datentyp_ausgeben(SPF_sem_datentyp_t *datentyp, int32_t tiefe, FILE *ausgabe)
{
    switch (datentyp->art)
    {
    #define X(N, W, B) case (N): fprintf(ausgabe, "%s", B); break;
        Datentyp_Art_Liste
    #undef X
    }
}

w32
spf_sem_datentyp_schablone_eigenschaft_hinzufügen(BIS_speicher_t* speicher, SPF_sem_datentyp_t* datentyp, g64 versatz, BIS_text_t name)
{
    SPF_sem_datentyp_schablone_eigenschaft_t* eigenschaft = spf_sem_datentyp_schablone_eigenschaft(speicher, datentyp, versatz, name);

    g32 anzahl_elemente = bis_feld_anzahl(datentyp->schablone.eigenschaften);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SPF_sem_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(datentyp->schablone.eigenschaften, i);
        if (bis_text_ist_gleich(e->name, name))
        {
            return false;
        }
    }

    bis_feld_zgr_hinzufügen(speicher, &datentyp->schablone.eigenschaften, eigenschaft);

    return true;
}

w32
spf_sem_datentyp_option_eigenschaft_hinzufügen(BIS_speicher_t* speicher, SPF_sem_datentyp_t* option, SPF_sem_datentyp_t* datentyp, SPF_sem_operand_t* operand, BIS_text_t name)
{
    SPF_sem_datentyp_option_eigenschaft_t* eigenschaft = spf_sem_datentyp_option_eigenschaft(speicher, datentyp, operand, name);

    g32 anzahl_elemente = bis_feld_anzahl(datentyp->option.eigenschaften);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SPF_sem_datentyp_option_eigenschaft_t* e = bis_feld_zgr_element(datentyp->option.eigenschaften, i);
        if (bis_text_ist_gleich(e->name, name))
        {
            return false;
        }
    }

    bis_feld_zgr_hinzufügen(speicher, &datentyp->option.eigenschaften, eigenschaft);

    return true;
}

SPF_sem_datentyp_schablone_eigenschaft_t*
spf_sem_datentyp_schablone_eigenschaft(BIS_speicher_t* speicher, SPF_sem_datentyp_t *datentyp, g64 versatz, BIS_text_t name)
{
    SPF_sem_datentyp_schablone_eigenschaft_t* erg = speicher->Anfordern(speicher, sizeof(SPF_sem_datentyp_schablone_eigenschaft_t));

    erg->datentyp = datentyp;
    erg->versatz = versatz;
    erg->name = name;

    return erg;
}

SPF_sem_datentyp_option_eigenschaft_t*
spf_sem_datentyp_option_eigenschaft(BIS_speicher_t* speicher, SPF_sem_datentyp_t *datentyp, SPF_sem_operand_t* operand, BIS_text_t name)
{
    SPF_sem_datentyp_option_eigenschaft_t* erg = speicher->Anfordern(speicher, sizeof(SPF_sem_datentyp_option_eigenschaft_t));

    erg->datentyp = datentyp;
    erg->operand = operand;
    erg->name = name;

    return erg;
}

SPF_sem_datentyp_kompatibilität_e
spf_sem_datentypen_kompatibel(SPF_sem_datentyp_t *ziel, SPF_sem_datentyp_t *quelle, w32 implizit)
{
    // INFO: wenn einer davon null ist => ungültig
    if (ziel == NULL || quelle == NULL)
    {
        return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
    }

    // INFO: wenn beide vom gleichen typ sind => dann kompatibel
    if (ziel == quelle)
    {
        return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
    }

    // INFO: wenn die art gleich ist und der rechte datentyp in den linken
    //       reinpasst => dann kompatibel
    if (ziel->art == quelle->art && ziel->größe >= quelle->größe)
    {
        return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
    }

    switch (ziel->art)
    {
        case SPF_DATENTYP_ART_DEZIMAL_ZAHL:
        {
            // Implizite Konvertierung von ganzen Zahlen zu Dezimalzahlen erlauben
            if (quelle->art == SPF_DATENTYP_ART_GANZE_ZAHL)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
            }
        } break;

        case SPF_DATENTYP_ART_GANZE_ZAHL:
        {
            if (quelle->art == SPF_DATENTYP_ART_GANZE_ZAHL)
            {
                // INFO: Kleinere ganze Zahlen in größere konvertieren
                return (ziel->größe >= quelle->größe)
                    ? SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL
                    : SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
            }

            // INFO: Von bool nach ganzer Zahl nur wenn implizit erlaubt
            if (quelle->art == SPF_DATENTYP_ART_BOOL && implizit)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
            }

            if (quelle->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL && implizit)
            {
                printf("Bei einer Umwandlung einer Dezimalzahl in eine Ganzzahl gehen Daten verloren!\n");

                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL_MIT_DATENVERLUST;
            }
        } break;

        case SPF_DATENTYP_ART_BOOL:
        {
            // INFO: Ganze Zahlen nach bool nur wenn implizit erlaubt
            if (quelle->art == SPF_DATENTYP_ART_GANZE_ZAHL && implizit)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
            }

        } break;

        case SPF_DATENTYP_ART_ZEIGER:
        {
            if (quelle->art == SPF_DATENTYP_ART_ZEIGER)
            {
                SPF_sem_datentyp_t* ziel_basis   = ziel->zeiger.basis;
                SPF_sem_datentyp_t* quelle_basis = quelle->zeiger.basis;

                // Nullzeiger erlauben
                if (quelle_basis->art == SPF_DATENTYP_ART_NIHIL)
                {
                    return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
                }

                // Zeiger-Hierarchie prüfen
                return spf_sem_datentypen_kompatibel(ziel_basis, quelle_basis, false);
            }
        } break;

        case SPF_DATENTYP_ART_SCHABLONE:
        {
            if (quelle->art != SPF_DATENTYP_ART_SCHABLONE)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
            }

            if (quelle->symbol == ziel->symbol)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
            }

            g32 anzahl_elemente = bis_feld_anzahl(quelle->schablone.eigenschaften);
            for (g32 i = 0; i < anzahl_elemente; ++i)
            {
                SPF_sem_datentyp_schablone_eigenschaft_t *eigenschaft = bis_feld_zgr_element(quelle->schablone.eigenschaften, i);
                if (!spf_sem_zone_symbol_suchen(ziel->symbol->zone, eigenschaft->name, false))
                {
                    return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
                }
            }
        } break;
    }

    return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
}

